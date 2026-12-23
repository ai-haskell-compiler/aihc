{-# LANGUAGE OverloadedStrings #-}

-- | The requests that a splice sends to the compiler.
--
-- A splice runs in a WebAssembly instance. For an operation that needs the
-- compiler, the module @Aihc.TH.Splice@ of the @template-haskell@ package
-- sends a request and waits for the reply. A request is a tree of
-- "Aihc.Th.Wire" with the constructor names of the request type of that
-- module.
module Aihc.Th.Request
  ( Request (..),
    RequestName (..),
    ForeignSourceLanguage (..),
    foreignLanguageConstructor,
    foreignLanguageFromConstructor,
    requestFromTree,
    requestName,
    globalNameTree,
    lookupNameReply,
    extensionsReply,
    reportedFailure,
  )
where

import Aihc.Parser.Syntax (Extension (..), Name (..), extensionName)
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Th.Convert (nameFromTree)
import Aihc.Th.Splices (ScopedName (..))
import Aihc.Th.Wire (Tree (..))
import Data.Char (isUpper)
import Data.Text (Text)
import Data.Text qualified as T

-- | What a splice asks the compiler to do.
data Request
  = -- | Report an error ('True') or a warning ('False') with a message.
    RequestReport !Bool !Text
  | -- | Give the facts of a name. The text is the name as the splice has
    -- it.
    RequestReify !Text !RequestName
  | -- | Give the roles of the parameters of a type constructor, with the
    -- name as for 'RequestReify'.
    RequestReifyRoles !Text !RequestName
  | -- | Give the decided strictness of each field of a data constructor,
    -- with the name as for 'RequestReify'.
    RequestReifyConStrictness !Text !RequestName
  | -- | Give the fixity that a declaration gives to a name, with the name
    -- as for 'RequestReify'.
    RequestReifyFixity !Text !RequestName
  | -- | Give the type of a value or the kind of a type constructor, with
    -- the name as for 'RequestReify'.
    RequestReifyType !Text !RequestName
  | -- | Give the imports of a module, with the package and the name of
    -- the module, for @reifyModule@.
    RequestReifyModule !Text !Text
  | -- | Give the source location of the splice.
    RequestLocation
  | -- | Give the root directory of the package of the splice, for
    -- @getPackageRoot@.
    RequestPackageRoot
  | -- | Find a name in the scope of the splice, for @lookupTypeName@
    -- ('True') or @lookupValueName@ ('False'). The name has no package,
    -- and it can have a module qualifier.
    RequestLookupName !Bool !Name
  | -- | Give each extension that is on in the module, for @extsEnabled@
    -- and @isExtEnabled@.
    RequestExtensions
  | -- | Keep the documentation that a splice added at a location, for
    -- @putDoc@. The tree is the location, a @DocLoc@ value.
    RequestPutDoc !Tree !Text
  | -- | Give the documentation at a location, for @getDoc@. The tree is
    -- the location, a @DocLoc@ value.
    RequestGetDoc !Tree
  | -- | Give the path of a new temporary file with a suffix, for
    -- @addTempFile@.
    RequestTempFile !Text
  | -- | Add a foreign source file to the module, for @addForeignFilePath@
    -- and @addForeignSource@: the language and the text of the file.
    RequestForeignSource !ForeignSourceLanguage !Text
  | -- | Add declarations to the top level of the module, for
    -- @addTopDecls@. The tree is a @[Dec]@ value.
    RequestTopDecls !Tree
  | -- | Keep the path of a file that the result of the splice depends on,
    -- for @addDependentFile@.
    RequestAddDependentFile !FilePath
  deriving (Eq, Show)

-- | The language of a foreign source file that a splice adds to its
-- module. The C compiler driver compiles each of these languages.
data ForeignSourceLanguage
  = ForeignC
  | ForeignCxx
  | ForeignObjectiveC
  | ForeignObjectiveCxx
  | ForeignAssembly
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name of the constructor of the Template Haskell type
-- @ForeignSrcLang@ for a language. The wire format and the files of the
-- build use this name.
foreignLanguageConstructor :: ForeignSourceLanguage -> Text
foreignLanguageConstructor language =
  case language of
    ForeignC -> "LangC"
    ForeignCxx -> "LangCxx"
    ForeignObjectiveC -> "LangObjc"
    ForeignObjectiveCxx -> "LangObjcxx"
    ForeignAssembly -> "LangAsm"

-- | The language of the name of a constructor of @ForeignSrcLang@. The
-- compiler has no JavaScript backend, and it does not link an object that
-- a splice gives. Thus, @LangJs@ and @RawObject@ have no language.
foreignLanguageFromConstructor :: Text -> Maybe ForeignSourceLanguage
foreignLanguageFromConstructor name =
  lookup name [(foreignLanguageConstructor language, language) | language <- [minBound .. maxBound]]

-- | The name of a request for facts.
data RequestName
  = -- | A name that is bound to a package and a module, with its top-level
    -- entity.
    RequestGlobal !GlobalName
  | -- | A name with no package, from @mkName@. It can have a module
    -- qualifier. The compiler finds the name in the scope of the splice,
    -- as GHC does.
    RequestScoped !Name
  | -- | A different name, such as a name from @newName@. The compiler does
    -- not know its facts.
    RequestUnknown
  deriving (Eq, Show)

-- | The request of a tree.
requestFromTree :: Tree -> Either Text Request
requestFromTree tree =
  case tree of
    TreeNode "Report" [TreeNode "True" [], TreeString message] -> Right (RequestReport True message)
    TreeNode "Report" [TreeNode "False" [], TreeString message] -> Right (RequestReport False message)
    TreeNode "Reify" [TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]] ->
      Right (RequestReify occurrence (requestName occurrence flavour))
    TreeNode "ReifyRoles" [TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]] ->
      Right (RequestReifyRoles occurrence (requestName occurrence flavour))
    TreeNode "ReifyConStrictness" [TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]] ->
      Right (RequestReifyConStrictness occurrence (requestName occurrence flavour))
    TreeNode "ReifyFixity" [TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]] ->
      Right (RequestReifyFixity occurrence (requestName occurrence flavour))
    TreeNode "ReifyType" [TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]] ->
      Right (RequestReifyType occurrence (requestName occurrence flavour))
    TreeNode "ReifyModule" [TreeNode "Module" [TreeNode "PkgName" [TreeString package], TreeNode "ModName" [TreeString name]]] ->
      Right (RequestReifyModule package name)
    TreeNode "Location" [] -> Right RequestLocation
    TreeNode "PackageRoot" [] -> Right RequestPackageRoot
    TreeNode "LookupName" [TreeNode "True" [], name] -> RequestLookupName True <$> nameFromTree name
    TreeNode "LookupName" [TreeNode "False" [], name] -> RequestLookupName False <$> nameFromTree name
    TreeNode "Extensions" [] -> Right RequestExtensions
    TreeNode "PutDoc" [location, TreeString text] -> Right (RequestPutDoc location text)
    TreeNode "GetDoc" [location] -> Right (RequestGetDoc location)
    TreeNode "TempFile" [TreeString suffix] -> Right (RequestTempFile suffix)
    TreeNode "TopDecls" [declarations] -> Right (RequestTopDecls declarations)
    TreeNode "AddDependentFile" [TreeString path] -> Right (RequestAddDependentFile (T.unpack path))
    TreeNode "ForeignSource" [TreeString language, TreeString text] ->
      case foreignLanguageFromConstructor language of
        Just found -> Right (RequestForeignSource found text)
        Nothing -> Left ("The compiler does not support a foreign file of the language " <> language <> " in a splice. It supports LangC, LangCxx, LangObjc, LangObjcxx, and LangAsm.")
    TreeNode name _ -> Left ("The compiler does not know the splice request " <> name <> ".")
    _ -> Left "A splice request is not a constructor."

-- | The name of a request from the occurrence and the flavour of a name.
requestName :: Text -> Tree -> RequestName
requestName occurrence flavour =
  case flavour of
    TreeNode "NameG" [TreeNode space _, TreeNode "PkgName" [TreeString package], TreeNode "ModName" [TreeString home]] ->
      maybe RequestUnknown (RequestGlobal . GlobalName occurrence (PackageId package) home) (namespace space)
    TreeNode flavourName _
      | flavourName `elem` ["NameS", "NameQ"],
        Right name <- nameFromTree (TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]) ->
          RequestScoped name
    _ -> RequestUnknown
  where
    namespace space
      | space `elem` ["VarName", "DataName", "FldName"] = Just ResolutionNamespaceTerm
      | space == "TcClsName" = Just ResolutionNamespaceType
      | otherwise = Nothing

-- | The @Maybe Name@ reply to 'RequestLookupName' for the requested name:
-- the top-level entity that the compiler found in the scope of the splice,
-- bound to its package and its module, a local variable, or 'Nothing'. A
-- term with a name that starts with an upper-case letter or a colon is a
-- data constructor. A local variable is a name with no package, as from
-- @mkName@: in the result of the splice, it refers to the variable.
lookupNameReply :: Name -> Maybe ScopedName -> Tree
lookupNameReply requested found =
  case found of
    Nothing -> TreeNode "Nothing" []
    Just ScopedLocal ->
      TreeNode "Just" [TreeNode "Name" [TreeNode "OccName" [TreeString (nameText requested)], TreeNode "NameS" []]]
    Just (ScopedGlobal global) -> TreeNode "Just" [globalNameTree global]

-- | The Template Haskell @Name@ of a top-level entity, bound to its package
-- and its module. A term with a name that starts with an upper-case letter
-- or a colon is a data constructor.
globalNameTree :: GlobalName -> Tree
globalNameTree global =
  TreeNode
    "Name"
    [ TreeNode "OccName" [TreeString (globalNameText global)],
      TreeNode
        "NameG"
        [ TreeNode space [],
          TreeNode "PkgName" [TreeString (packageIdText (globalNamePackage global))],
          TreeNode "ModName" [TreeString (globalNameModule global)]
        ]
    ]
  where
    space
      | globalNameNamespace global == ResolutionNamespaceType = "TcClsName"
      | Just (first, _) <- T.uncons (globalNameText global), isUpper first || first == ':' = "DataName"
      | otherwise = "VarName"

-- | The @[String]@ reply to 'RequestExtensions': the name of each
-- extension that is on, as the constructor of the Template Haskell type
-- @Extension@ has it. The guest ignores a name that its type does not
-- have. Some extensions have an old name that is the same as a newer
-- extension. Such an extension gets the newer name, as with GHC.
extensionsReply :: [Extension] -> Tree
extensionsReply extensions =
  foldr (\name rest -> TreeNode "(:)" [TreeString name, rest]) (TreeNode "[]" []) (map templateName extensions)
  where
    templateName extension =
      case extension of
        CPP -> "Cpp"
        Rank2Types -> "RankNTypes"
        PolymorphicComponents -> "RankNTypes"
        RecordPuns -> "NamedFieldPuns"
        PatternSignatures -> "ScopedTypeVariables"
        DoRec -> "RecursiveDo"
        _ -> extensionName extension

-- | The errors that a splice reported, as one message. A splice that
-- reported an error fails, also when it gives a result.
reportedFailure :: [Request] -> Maybe Text
reportedFailure requests =
  case [message | RequestReport True message <- requests] of
    [] -> Nothing
    messages -> Just (T.intercalate "\n" messages)
