{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Aihc.Resolve.Types
  ( ResolutionNamespace (..),
    Identifier (..),
    displayIdentifier,
    PackageId (..),
    Package (..),
    unnamedPackage,
    ModuleUnit (..),
    modulesInPackage,
    GlobalName (..),
    exactNameText,
    decodeExactText,
    exactName,
    exactBinderName,
    exactInNamespace,
    exactTerm,
    exactBinderTerm,
    exactType,
    nameOccurrence,
    unqualifiedNameOccurrence,
    renderNameOccurrence,
    LocalId (..),
    Entity (.., GlobalTerm),
    globalTerm,
    Resolution (..),
    Resolved (..),
    RecKnotVariables (..),
    ResolutionResult (..),
    resolvedOf,
    ResolveError (..),
    resolveErrorAt,
    ResolveWarning (..),
    knownSourceSpan,
  )
where

import Aihc.Parser.Instances.NFData ()
import Aihc.Parser.Syntax
  ( Extension,
    Module (..),
    Name (..),
    SourceSpan,
    TupleFlavor (..),
    UnqualifiedName (..),
    noSourceSpan,
  )
import Aihc.Resolve.Location (ModuleSource)
import Control.DeepSeq (NFData (..), rwhnf)
import Data.Bits (complement, (.&.))
import Data.Set qualified as Set
import Data.String (IsString (..))
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..))
import GHC.Exts (Int (..), indexWord8ArrayAsWord64#)
import GHC.Generics (Generic)
import GHC.Word (Word64 (..))

-- | An opaque identity for one installed package instance.
newtype PackageId = PackageId {packageIdText :: Text}
  deriving (Eq, Ord, Show, Read, Generic)

instance IsString PackageId where
  fromString = PackageId . T.pack

-- | The user-visible package name used in imports and its opaque identity.
data Package = Package
  { packageName :: !Text,
    packageId :: !PackageId
  }
  deriving (Eq, Ord, Show, Generic)

unnamedPackage :: Package
unnamedPackage = Package "" (PackageId "main")

-- | One module as every phase after parsing sees it: the package it belongs
-- to, the language extensions in force for it, and its syntax tree.
--
-- Language pragmas are a source-level notion. Whoever reads the source folds
-- the language edition, the package's default extensions and the module's own
-- @LANGUAGE@ pragmas into one extension set and hands that set on. No later
-- phase reads 'moduleLanguagePragmas' again.
data ModuleUnit = ModuleUnit
  { moduleUnitPackage :: !Package,
    moduleUnitExtensions :: ![Extension],
    moduleUnitAst :: !Module,
    -- | The top-level entities that the Template Haskell splices of the
    -- module used before the compiler expanded them. The expanded module
    -- does not have the splice bodies, thus the warnings count these
    -- entities as used.
    moduleUnitSpliceUses :: !(Set.Set GlobalName),
    -- | The positions in the declarations of the module where a
    -- declaration group starts. A top-level declaration splice starts a
    -- group, and its results are the first declarations of that group. As
    -- in GHC, a declaration sees only the declarations of its own group
    -- and of the groups above it. An empty list gives one group.
    moduleUnitGroupStarts :: ![Int],
    -- | The source of the spans of 'moduleUnitAst'.
    moduleUnitSource :: !ModuleSource
  }
  deriving (Show)

-- | Attach one package to modules that already know their extensions.
modulesInPackage :: Package -> [(Module, ModuleSource, [Extension])] -> [ModuleUnit]
modulesInPackage package = map unitInPackage
  where
    unitInPackage (modu, source, extensions) = ModuleUnit package extensions modu mempty [] source

-- | The identity of one top-level entity: the package and the module that
-- define it, its name there, and the namespace it lives in. Every phase
-- after name resolution names a top-level entity by this record.
--
-- The derived 'Ord' compares the fields in the order they are declared, and
-- the name comes first deliberately: it is what discriminates, where a
-- package id is a long 'Text' that a whole package shares.
data GlobalName = GlobalName
  { globalNameText :: !Text,
    globalNamePackage :: !PackageId,
    globalNameModule :: !Text,
    globalNameNamespace :: !ResolutionNamespace
  }
  deriving (Eq, Ord, Show, Read, Generic)

-- | The text of a parser name that a Template Haskell splice binds to a
-- top-level definition. The resolver gives such a name that definition and
-- does not look in the scope. The result of a splice has such names: a
-- quote binds a name to its definition, and the scope at the splice can be
-- different.
--
-- The parser tree has no field for the definition. Thus, the text holds
-- the occurrence, the namespace, the package and the module, with a NUL
-- character between them. A source name cannot have a NUL character, so
-- this text is different from each source name. The resolver puts the
-- definition into an explicit field of its own tree, and the phases after
-- name resolution do not see this text.
exactNameText :: GlobalName -> Text
exactNameText global =
  T.intercalate
    exactSeparator
    [ globalNameText global,
      namespaceTag (globalNameNamespace global),
      packageIdText (globalNamePackage global),
      globalNameModule global
    ]
  where
    namespaceTag namespace =
      case namespace of
        ResolutionNamespaceTerm -> "term"
        ResolutionNamespaceType -> "type"
        ResolutionNamespaceModule -> "module"

-- | The definition that the text of a parser name gives, if the text comes
-- from 'exactNameText'.
--
-- The resolver reads each name with this function, and almost no name has
-- a definition. Thus, look for the separator before the split.
decodeExactText :: Text -> Maybe GlobalName
decodeExactText text
  | hasExactSeparator text = splitExactText text
  | otherwise = Nothing
{-# INLINE decodeExactText #-}

-- | The definition in a text with a separator.
splitExactText :: Text -> Maybe GlobalName
splitExactText text =
  case T.splitOn exactSeparator text of
    [occurrence, tag, package, home] -> (\namespace -> GlobalName occurrence (PackageId package) home namespace) <$> namespaceOfTag tag
    _ -> Nothing
  where
    namespaceOfTag tag =
      case tag of
        "term" -> Just ResolutionNamespaceTerm
        "type" -> Just ResolutionNamespaceType
        "module" -> Just ResolutionNamespaceModule
        _ -> Nothing

exactSeparator :: Text
exactSeparator = "\NUL"

-- | Whether a text has the separator. In UTF-8, only the NUL character has
-- a zero byte. Thus, the function reads the bytes and decodes no character.
--
-- An exact text has three separators, a tag of four bytes or more, and an
-- occurrence that is not empty. Thus, a text of less than eight bytes has no
-- separator. The function reads a longer text in steps of eight bytes. The
-- last step reads the last eight bytes, and can read some bytes again.
hasExactSeparator :: Text -> Bool
hasExactSeparator text@(Text _ _ size) = size >= 8 && longTextHasSeparator text
{-# INLINE hasExactSeparator #-}

-- | 'hasExactSeparator' for a text of eight bytes or more.
longTextHasSeparator :: Text -> Bool
longTextHasSeparator (Text (A.ByteArray array) offset size) = go offset
  where
    lastStep = offset + size - 8
    go index
      | index >= lastStep = zeroByteAt lastStep
      | otherwise = zeroByteAt index || go (index + 8)
    zeroByteAt (I# index) = hasZeroByte (W64# (indexWord8ArrayAsWord64# array index))

-- | Whether one of the eight bytes of a word is zero.
hasZeroByte :: Word64 -> Bool
hasZeroByte word = (word - 0x0101010101010101) .&. complement word .&. 0x8080808080808080 /= 0

-- | The definition that a Template Haskell splice binds a name occurrence
-- to, if the splice binds it.
exactName :: Name -> Maybe GlobalName
exactName name = let !text = nameText name in decodeExactText text

-- | The definition that a Template Haskell splice binds a binder to, if
-- the splice binds it.
exactBinderName :: UnqualifiedName -> Maybe GlobalName
exactBinderName name = let !text = unqualifiedNameText name in decodeExactText text

-- | The definition, if it is in the namespace.
exactInNamespace :: ResolutionNamespace -> Maybe GlobalName -> Maybe GlobalName
exactInNamespace namespace exact =
  case exact of
    Just global | globalNameNamespace global == namespace -> Just global
    _ -> Nothing

-- | The top-level term that a splice binds a name occurrence to.
exactTerm :: Name -> Maybe GlobalName
exactTerm = exactInNamespace ResolutionNamespaceTerm . exactName

-- | The top-level term that a splice binds a binder to.
exactBinderTerm :: UnqualifiedName -> Maybe GlobalName
exactBinderTerm = exactInNamespace ResolutionNamespaceTerm . exactBinderName

-- | The top-level type or class that a splice binds a name occurrence to.
exactType :: Name -> Maybe GlobalName
exactType = exactInNamespace ResolutionNamespaceType . exactName

-- | The text of a name occurrence without the definition that
-- 'exactNameText' puts into it. Name resolution reads a parser name with
-- this function, and it reads the definition with 'exactName'.
nameOccurrence :: Name -> Text
nameOccurrence name = let !text = nameText name in occurrenceOfText text

-- | The text of a binder without the definition that 'exactNameText' puts
-- into it.
unqualifiedNameOccurrence :: UnqualifiedName -> Text
unqualifiedNameOccurrence name = let !text = unqualifiedNameText name in occurrenceOfText text

occurrenceOfText :: Text -> Text
occurrenceOfText text
  | hasExactSeparator text = maybe text globalNameText (decodeExactText text)
  | otherwise = text

-- | The rendered name occurrence with its qualifier, as 'renderName' gives
-- it, without the definition that 'exactNameText' puts into it.
renderNameOccurrence :: Name -> Text
renderNameOccurrence name =
  case nameQualifier name of
    Just qualifier -> qualifier <> "." <> nameOccurrence name
    Nothing -> nameOccurrence name

-- | The identity of one local binder, unique within a compilation unit.
newtype LocalId = LocalId {localIdUnique :: Int}
  deriving (Eq, Ord, Show, Read, Generic)

-- | What a name stands for once it is resolved.
data Entity
  = -- | A top-level entity of some module.
    EntityGlobal !GlobalName
  | -- | A local binder.
    EntityLocal !LocalId
  | -- | Built-in syntax with no declaration, such as a tuple constructor.
    -- The identifier of the annotation says which syntax.
    EntitySyntax
  deriving (Eq, Ord, Show, Read, Generic)

-- | A top-level term, by package, module, and name.
pattern GlobalTerm :: PackageId -> Text -> Text -> Entity
pattern GlobalTerm package modu name = EntityGlobal (GlobalName name package modu ResolutionNamespaceTerm)

-- | The entity of a top-level term, by package, module, and name.
globalTerm :: PackageId -> Text -> Text -> Entity
globalTerm = GlobalTerm

-- | The outcome of one lookup inside the resolver: the entity, or the
-- reason there is none. Only 'Found' leaves the resolver as a
-- 'Resolved'. 'NotFound' leaves it as a 'ResolveError'.
data Resolution
  = Found !Entity
  | NotFound String
  deriving (Eq, Show)

-- | The source identifier that caused one resolution request.
data Identifier
  = IdentifierTuple !TupleFlavor !Int
  | IdentifierList
  | IdentifierNamed !Text
  deriving (Eq, Show, Generic)

-- | Render an identifier for diagnostics and other user output.
displayIdentifier :: Identifier -> Text
displayIdentifier identifier =
  case identifier of
    IdentifierTuple flavor arity ->
      case flavor of
        Boxed -> "(" <> T.replicate (max 0 (arity - 1)) "," <> ")"
        Unboxed -> "(#" <> T.replicate (max 0 (arity - 1)) "," <> "#)"
    IdentifierList -> "[]"
    IdentifierNamed name -> name

data ResolutionNamespace
  = ResolutionNamespaceTerm
  | ResolutionNamespaceType
  | ResolutionNamespaceModule
  deriving (Eq, Ord, Show, Read, Generic)

-- The fields of the names and the entities are strict. Thus, a value in
-- weak head normal form is a full value, and 'rnf' does not walk it.

instance NFData PackageId where
  rnf = rwhnf

instance NFData Package where
  rnf = rwhnf

instance NFData GlobalName where
  rnf = rwhnf

instance NFData LocalId where
  rnf = rwhnf

instance NFData Entity where
  rnf = rwhnf

instance NFData Identifier where
  rnf = rwhnf

instance NFData ResolutionNamespace where
  rnf = rwhnf

-- | A resolution that succeeded, attached to the syntax it resolves.
data Resolved = Resolved
  { -- | Where the identifier is in the source, or 'Nothing' for syntax the
    -- compiler synthesized.
    resolutionSpan :: !(Maybe SourceSpan),
    resolutionIdentifier :: !Identifier,
    resolutionNamespace :: !ResolutionNamespace,
    resolutionTarget :: !Entity
  }
  deriving (Eq, Show, Generic)

-- The span is the only part that can be lazy.
instance NFData Resolved where
  rnf resolved = rnf (resolutionSpan resolved)

-- | The outcome of one resolution in the syntax tree that the resolver
-- gives: the resolution, or the error that the resolver found.
data ResolutionResult
  = ResolutionOk {-# UNPACK #-} !Resolved
  | ResolutionError !ResolveError
  deriving (Eq, Show, Generic)

instance NFData ResolutionResult where
  rnf result =
    case result of
      ResolutionOk resolved -> rnf resolved
      ResolutionError resolveError -> rnf resolveError

-- | The successful resolution of a result, if it is one.
resolvedOf :: ResolutionResult -> Maybe Resolved
resolvedOf result =
  case result of
    ResolutionOk annotation -> Just annotation
    ResolutionError _ -> Nothing

-- | The variables that the knot of a @rec@ statement carries. The resolver
-- gives this annotation to each segment of an @mdo@ block. A variable of
-- the segment is in the knot when a statement uses it before the segment
-- binds it, or when a statement after the segment uses it. This is the rule
-- of GHC. A @rec@ statement without this annotation carries all of its
-- variables in the knot, as an explicit @rec@ statement does in GHC.
newtype RecKnotVariables = RecKnotVariables (Set.Set Entity)
  deriving (Eq, Show, Generic)

instance NFData RecKnotVariables

-- | One failed resolution. The resolver records it in the unit's
-- 'ResolveFailure' and attaches it to the syntax in place of a
-- 'Resolved'.
data ResolveError = ResolveError
  { resolveErrorSpan :: !(Maybe SourceSpan),
    resolveErrorName :: !Text,
    resolveErrorNamespace :: !ResolutionNamespace,
    resolveErrorMessage :: !String
  }
  deriving (Eq, Show, Generic)

instance NFData ResolveError

-- | The error of one failed resolution.
resolveErrorAt :: Maybe SourceSpan -> Identifier -> ResolutionNamespace -> String -> ResolveError
resolveErrorAt span' identifier namespace message =
  ResolveError
    { resolveErrorSpan = span',
      resolveErrorName = displayIdentifier identifier,
      resolveErrorNamespace = namespace,
      resolveErrorMessage = message
    }

-- | The span, if it comes from a source file. Syntax that the compiler or a
-- Template Haskell splice makes has the span 'noSourceSpan'.
knownSourceSpan :: SourceSpan -> Maybe SourceSpan
knownSourceSpan span'
  | span' == noSourceSpan = Nothing
  | otherwise = Just span'

-- | A warning of the resolver. The resolver gives a warning for code that
-- resolves, but that is possibly incorrect.
data ResolveWarning = ResolveWarning
  { -- | The name of the GHC warning flag that controls the warning,
    -- without @-W@, for example @unused-imports@.
    resolveWarningFlag :: !Text,
    resolveWarningSpan :: !(Maybe SourceSpan),
    resolveWarningMessage :: !Text
  }
  deriving (Eq, Show, Generic)

instance NFData ResolveWarning
