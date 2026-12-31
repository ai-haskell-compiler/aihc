{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}

-- | System FC abstract syntax.
module Aihc.Fc.Syntax
  ( Type (..),
    TyLit (..),
    Binder (BinderWith, Binder, binderName, binderType, binderSource),
    SourceNote (..),
    Expr (..),
    exprFreeNames,
    exprMentionsFree,
    exprHasFreeName,
    sameObject,
    caseFromList,
    Bind (..),
    Alt (..),
    AltCon (..),
    Literal (..),
    Role (..),
    Coercion (..),
    Program (..),
    SourceLocation (..),
    inheritLocations,
    Imports (..),
    Decl (..),
    TypeDecl (..),
    ConDecl (..),
    ConRepresentation (..),
    SynonymDecl (..),
    AxiomDecl (..),
    ValDecl (..),
    InlineSpec (..),
    RuleDecl (..),
    RuleActivation (..),
    ForeignCall (..),
    calledPrimitive,
    ForeignImportDependency (..),
    CallingConvention (..),
    CCallSpec (..),
    CCallTarget (..),
    CAbiType (..),
    ForeignEffect (..),
    ForeignSafety (..),
  )
where

import Aihc.Fc.Name
import Control.DeepSeq (NFData (..))
import Data.ByteString (ByteString)
import Data.IntSet (IntSet)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import GHC.Generics (Generic)

-- | Whether two values are the same heap object. A walk that rebuilds an
-- expression uses this to keep a part that did not change, so that the
-- result shares the parts of its input. Two different objects can be
-- equal, so a 'False' only means that the walk makes a new object.
sameObject :: a -> a -> Bool
sameObject left right = isTrue# (reallyUnsafePtrEquality# left right)
{-# INLINE sameObject #-}

-- | Whether a name occurs free in an expression. The walk stops at the
-- first free occurrence, and under a binder of the same name it finds
-- none. This is @Set.member name (exprFreeNames expr)@ without the set.
exprMentionsFree :: Name -> Expr -> Bool
exprMentionsFree name = go
  where
    go expr =
      case expr of
        ExVar var -> var == name
        ExLit {} -> False
        ExCoercion {} -> False
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam binder body -> binderName binder /= name && go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) || (binderName (bindBinder bind) /= name && go body)
        ExRec binds body -> all ((/= name) . binderName . bindBinder) binds && (any (go . bindRhs) binds || go body)
        ExCase scrutinee binder alternatives -> go scrutinee || (all ((/= name) . binderName) binder && any alternative alternatives)
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ binder package body -> go package || (binderName binder /= name && go body)
        ExForeignCall _ _ arguments -> any go arguments
    alternative alt = all ((/= name) . binderName) (altBinders alt) && go (altRhs alt)

-- | Whether a name that the test accepts occurs free in an expression.
-- The walk stops at the first such occurrence, and keeps the binders in
-- scope so that a bound name does not count. This is
-- @any test (exprFreeNames expr)@ without the set.
exprHasFreeName :: (Name -> Bool) -> Expr -> Bool
exprHasFreeName test = go Set.empty
  where
    go bound expr =
      case expr of
        ExVar var -> test var && Set.notMember var bound
        ExLit {} -> False
        ExCoercion {} -> False
        ExApp function argument -> go bound function || go bound argument
        ExTyApp function _ -> go bound function
        ExLam binder body -> go (Set.insert (binderName binder) bound) body
        ExTyLam _ body -> go bound body
        ExLet bind body -> go bound (bindRhs bind) || go (Set.insert (binderName (bindBinder bind)) bound) body
        ExRec binds body ->
          let inner = List.foldl' (\scope bind -> Set.insert (binderName (bindBinder bind)) scope) bound binds
           in any (go inner . bindRhs) binds || go inner body
        ExCase scrutinee binder alternatives ->
          let inner = maybe bound (\named -> Set.insert (binderName named) bound) binder
           in go bound scrutinee || any (\alt -> go (List.foldl' (\scope field -> Set.insert (binderName field) scope) inner (altBinders alt)) (altRhs alt)) alternatives
        ExAbsurd scrutinee _ -> go bound scrutinee
        ExCast body _ -> go bound body
        ExPack _ _ payload -> go bound payload
        ExUnpack _ binder package body -> go bound package || go (Set.insert (binderName binder) bound) body
        ExForeignCall _ _ arguments -> any (go bound) arguments

-- | A type. Kinds are types.
data Type
  = TyVar !Name
  | TyCon !Name
  | TyApp !Type !Type
  | -- | @FUN r1 r2 a b@.
    TyFun !Type !Type !Type !Type
  | TyForAll !Binder !Type
  | -- | The erased existential type @exists (a :: k). t@. The binder is in
    -- scope in the body. A value of this type is a value of the body type
    -- for one witness type, and it has no runtime field for the witness.
    TyExists !Binder !Type
  | TyEq !Type !Type
  | -- | A type-level literal, and the type constructor that is its kind:
    -- @Natural@, @Symbol@ or @Char@. It is a form of its own rather than
    -- a nullary 'TyCon' named after the value, so that no synthesized
    -- declaration has to stand behind each distinct literal and a
    -- consumer reads the value rather than parsing a name. The kind is
    -- named rather than derived so that a literal refers to its sort the
    -- way every other type refers to a constructor, and the scope,
    -- import and lint machinery needs no special case.
    TyLit !Name !TyLit
  deriving stock (Eq, Ord, Show, Read, Generic)

-- Each field of a type, a binder, and a literal is strict, and weak head
-- normal form is normal form for each field. Thus weak head normal form
-- is normal form for all three. The share pass makes equal types one
-- object, so a walk of a type would visit a shared part again at each use.
instance NFData Type where
  rnf ty = ty `seq` ()

-- | A type-level literal, by sort: a natural at kind @Natural@, a string
-- at kind @Symbol@ and a character at kind @Char@.
data TyLit
  = TyLitNat !Integer
  | TyLitSymbol !Text
  | TyLitChar !Char
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData TyLit where
  rnf literal = literal `seq` ()

data Binder = BinderWith
  { binderName :: !Name,
    binderType :: !Type,
    -- | The place in the source of the local binding or the lambda that
    -- this binder starts. Only a value binder that desugaring made from a
    -- @let@ binding or a lambda has a place. A record update keeps the
    -- place. See "Info table provenance design" in the developer manual.
    binderSource :: !SourceNote
  }
  deriving stock (Eq, Ord, Generic)

-- | A binder without a place in the source.
pattern Binder :: Name -> Type -> Binder
pattern Binder name ty <- BinderWith name ty _
  where
    Binder name ty = BinderWith name ty noSourceNote

{-# COMPLETE Binder #-}

-- | The place is not part of the text of a binder, so the text of a
-- program does not change when a place changes.
instance Show Binder where
  showsPrec precedence binder =
    showParen (precedence >= 11) $
      showString "Binder {binderName = "
        . showsPrec 0 (binderName binder)
        . showString ", binderType = "
        . showsPrec 0 (binderType binder)
        . showString "}"

instance Read Binder where
  readsPrec precedence =
    readParen
      (precedence > 10)
      ( \text ->
          [ (Binder name ty, rest5)
          | ("Binder", rest0) <- lex text,
            ("{", rest1) <- lex rest0,
            ("binderName", rest2) <- lex rest1,
            ("=", rest3) <- lex rest2,
            (name, rest4) <- readsPrec 0 rest3,
            (",", rest4a) <- lex rest4,
            ("binderType", rest4b) <- lex rest4a,
            ("=", rest4c) <- lex rest4b,
            (ty, rest4d) <- readsPrec 0 rest4c,
            ("}", rest5) <- lex rest4d
          ]
      )

instance NFData Binder where
  rnf binder = binder `seq` ()

-- | An optional place in the source. All notes are equal, so a place never
-- changes the result of a comparison of two expressions. A pass that
-- compares expressions, for example common subexpression elimination,
-- thus gives the same result with and without places.
newtype SourceNote = SourceNote {sourceNoteLocation :: Maybe SourceLocation}
  deriving stock (Show, Read, Generic)

instance Eq SourceNote where
  _ == _ = True

instance Ord SourceNote where
  compare _ _ = EQ

instance NFData SourceNote where
  rnf (SourceNote location) = rnf location

noSourceNote :: SourceNote
noSourceNote = SourceNote Nothing

data Expr
  = ExVar Name
  | ExLit Literal Type
  | ExApp Expr Expr
  | ExTyApp Expr Type
  | ExLam Binder Expr
  | ExTyLam Binder Expr
  | ExLet Bind Expr
  | ExRec [Bind] Expr
  | ExCase Expr (Maybe Binder) (NonEmpty Alt)
  | -- | Evaluate the scrutinee. If evaluation returns, report a match failure.
    ExAbsurd Expr Type
  | ExCast Expr Coercion
  | -- | Make a package of an existential type: the package type, the
    -- witness type, and the payload. For the package type @exists a. t@
    -- and the witness @w@, the payload has the type @t[a := w]@. The form
    -- has no runtime operation: the package is the payload.
    ExPack Type Type Expr
  | -- | Open a package of an existential type: the type binder, the value
    -- binder, the package, and the body. The type binder is in scope in
    -- the type of the value binder and in the body. Neither binder is free
    -- in the type of the body. The form is lazy: it does not evaluate the
    -- package, and at run time it is a @let@ of the value binder. Thus the
    -- value binder has a lifted type, and the lint rejects an unlifted one.
    ExUnpack Binder Binder Expr Expr
  | -- | Equality evidence has no runtime fields.
    ExCoercion Coercion
  | -- | A saturated call of a foreign import. The type arguments instantiate
    -- the leading binders of the foreign type. The value arguments fill every
    -- arrow of the foreign type.
    ExForeignCall ForeignCall [Type] [Expr]
  deriving stock (Eq, Ord, Show, Read, Generic)

-- The driver evaluates each program after each pass, so the instances of
-- the parts of an expression are explicit. A generic instance makes the
-- representation of each node first.
instance NFData Expr where
  rnf expr =
    case expr of
      ExVar name -> name `seq` ()
      ExLit literal ty -> rnf literal `seq` ty `seq` ()
      ExApp function argument -> rnf function `seq` rnf argument
      ExTyApp function ty -> ty `seq` rnf function
      ExLam binder body -> binder `seq` rnf body
      ExTyLam binder body -> binder `seq` rnf body
      ExLet bind body -> rnf bind `seq` rnf body
      ExRec binds body -> rnf binds `seq` rnf body
      ExCase scrutinee binder (first :| rest) -> rnf scrutinee `seq` rnf binder `seq` rnf first `seq` rnf rest
      ExAbsurd scrutinee ty -> ty `seq` rnf scrutinee
      ExCast body coercion -> rnf coercion `seq` rnf body
      ExPack package witness payload -> package `seq` witness `seq` rnf payload
      ExUnpack typeBinder binder package body -> typeBinder `seq` binder `seq` rnf package `seq` rnf body
      ExCoercion coercion -> rnf coercion
      ExForeignCall call types arguments -> rnf call `seq` rnf types `seq` rnf arguments

-- | Construct a case. An empty alternative list gives an absurd expression.
caseFromList :: Expr -> Maybe Binder -> Type -> [Alt] -> Expr
caseFromList scrutinee binder resultType alternatives =
  case alternatives of
    [] -> ExAbsurd scrutinee resultType
    first : rest -> ExCase scrutinee binder (first :| rest)

-- | The foreign import that a call names, with the facts that lower it.
data ForeignCall = ForeignCall
  { foreignCallName :: Name,
    foreignCallConvention :: CallingConvention,
    foreignCallDependencies :: [ForeignImportDependency],
    foreignCallType :: Type
  }
  deriving stock (Eq, Ord, Show, Read, Generic)

-- | The name of the primitive that a call uses. A call of a C function has
-- none.
calledPrimitive :: ForeignCall -> Maybe Text
calledPrimitive call =
  case foreignCallConvention call of
    Prim -> Just (nameText (foreignCallName call))
    CCall _ -> Nothing

instance NFData ForeignCall where
  rnf (ForeignCall name convention dependencies ty) = name `seq` rnf convention `seq` rnf dependencies `seq` ty `seq` ()

data Bind = Bind
  { bindBinder :: Binder,
    bindRhs :: Expr
  }
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData Bind where
  rnf (Bind binder rhs) = binder `seq` rnf rhs

data Alt = Alt
  { altCon :: AltCon,
    altTypeBinders :: [Binder],
    altBinders :: [Binder],
    altRhs :: Expr
  }
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData Alt where
  rnf (Alt con typeBinders binders rhs) = rnf con `seq` rnf typeBinders `seq` rnf binders `seq` rnf rhs

data AltCon
  = AltData Name
  | AltLit Literal
  | AltDefault
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData AltCon where
  rnf con =
    case con of
      AltData name -> name `seq` ()
      AltLit literal -> rnf literal
      AltDefault -> ()

-- | A literal. Integer, character, and address store the representation type.
data Literal
  = LitInt Type Integer
  | LitChar Type Char
  | LitAddr Type ByteString
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData Literal where
  rnf literal =
    case literal of
      LitInt ty value -> ty `seq` value `seq` ()
      LitChar ty value -> ty `seq` value `seq` ()
      LitAddr ty value -> ty `seq` value `seq` ()

data Role
  = Nominal
  | Representational
  | Phantom
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data Coercion
  = CoVar Name
  | CoRefl Type
  | CoSym Coercion
  | CoTrans Coercion Coercion
  | CoApp Coercion Coercion
  | CoFun Coercion Coercion
  | -- | Congruence under a type quantifier. The binder is in scope in the
    -- coercion, and it quantifies both sides.
    CoForAll Binder Coercion
  | CoNth Int Coercion
  | -- | The function part of an application: if @co : f a ~ g b@, then
    -- @CoLeft co : f ~ g@.
    CoLeft Coercion
  | -- | The argument part of an application: if @co : f a ~ g b@, then
    -- @CoRight co : a ~ b@.
    CoRight Coercion
  | -- | The equality of the kinds of the two sides: if @co : (a :: j) ~ (b
    -- :: k)@, then @CoKind co : j ~ k@. A nominal equality can relate two
    -- types with different kinds.
    CoKind Coercion
  | CoTyConApp Name [Coercion]
  | CoAxiom Name [Type]
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData Coercion where
  rnf coercion =
    case coercion of
      CoVar name -> name `seq` ()
      CoRefl ty -> ty `seq` ()
      CoSym inner -> rnf inner
      CoTrans left right -> rnf left `seq` rnf right
      CoApp left right -> rnf left `seq` rnf right
      CoFun left right -> rnf left `seq` rnf right
      CoForAll binder body -> binder `seq` rnf body
      CoNth index inner -> index `seq` rnf inner
      CoLeft inner -> rnf inner
      CoRight inner -> rnf inner
      CoKind inner -> rnf inner
      CoTyConApp name inners -> name `seq` rnf inners
      CoAxiom name types -> name `seq` rnf types

data Program = Program
  { programImports :: Imports,
    programDecls :: [Decl],
    -- | The place in the source of each top-level value and each
    -- constructor that desugaring found. A pass keeps the location of a
    -- name that it keeps. A name that a pass makes has no location, so no
    -- location is a guess. The text format does not show the locations.
    -- See "Info table provenance design" in the developer manual.
    programLocations :: !(Map Name SourceLocation)
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A place in a source file. The file is the path of the module below its
-- source directory, for example @Data/Map/Internal.hs@, so the location
-- does not depend on the directory of the build. Lines and columns start
-- at one.
data SourceLocation = SourceLocation
  { locationFile :: !Text,
    locationStartLine :: !Int,
    locationStartColumn :: !Int,
    locationEndLine :: !Int,
    locationEndColumn :: !Int
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Give each copy that a pass makes the location of its original. The
-- map gives the original of each copy. The original of a copy can be a
-- copy too.
inheritLocations :: Map Name Name -> Map Name SourceLocation -> Map Name SourceLocation
inheritLocations origins locations = Map.union locations (Map.mapMaybe locate origins)
  where
    locate original = Map.lookup original locations <|> (Map.lookup original origins >>= locate)

data Imports = Imports
  { importHeaders :: Map Name Type,
    importSynonyms :: Map Name Type,
    importAxioms :: Map Name AxiomDecl,
    importBinders :: Map Name Type,
    importConRepresentations :: Map Name ConRepresentation,
    -- | The strict fields of each imported constructor.
    importConStrictFields :: MonoidMap Name IntSet,
    -- | Every constructor of each imported data type that has one. A
    -- type that is absent has constructors that no pass knows.
    importDataCons :: Map Name [Name],
    -- | Whether each value parameter of an imported value is strict, for
    -- each value whose module found a strict parameter. The module that
    -- defines the value finds this, and a caller can evaluate a strict
    -- argument before the call. See 'Aihc.Fc.Interface.moduleInterface'.
    importStrictParameters :: Map Name [Bool],
    -- | The declared number of arguments of each imported type family, with
    -- its kind arguments. A data family is not in this map, because it is
    -- injective. See 'typeIsFamily'.
    importFamilies :: Map Name Int
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data Decl
  = DeclType TypeDecl
  | DeclSynonym SynonymDecl
  | DeclAxiom AxiomDecl
  | DeclVal ValDecl
  | DeclRule RuleDecl
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | A rewrite rule. The type binders and the value binders, which include
-- the dictionaries of the rule's constraints, are the pattern variables of
-- the left-hand side, and the two sides share the rule type. A rule
-- declares no name: it is kept while the head of its left-hand side is.
data RuleDecl = RuleDecl
  { ruleName :: Text,
    ruleActivation :: RuleActivation,
    ruleTypeBinders :: [Binder],
    ruleBinders :: [Binder],
    ruleType :: Type,
    ruleLhs :: Expr,
    ruleRhs :: Expr
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | The phases in which a rule fires, as the source pragma gives them.
data RuleActivation
  = AlwaysActive
  | -- | @[n]@: phase @n@ and later phases.
    ActiveAfter Int
  | -- | @[~n]@: the phases before phase @n@.
    ActiveBefore Int
  | -- | @[~]@: never.
    NeverActive
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data TypeDecl = TypeDecl
  { typeVis :: Vis,
    -- | Whether the declaration is a type family. The binders are then the
    -- arguments that the family takes. A saturated application of a family
    -- is not injective, also when no equation of the family is in scope.
    typeIsFamily :: Bool,
    typeName :: Name,
    typeBinders :: [Binder],
    typeResult :: Type,
    typeRoles :: [Role],
    typeCons :: [ConDecl]
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Constructor semantics remain independent of the constructor name.
data ConRepresentation
  = HeapConstructor
  | UnboxedTupleConstructor
  | -- | The one-based alternative and the sum arity.
    UnboxedSumConstructor Int Int
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data ConDecl = ConDecl
  { conVis :: Vis,
    conName :: Name,
    conType :: Type,
    conRepresentation :: ConRepresentation,
    -- | The zero-based positions of the strict representation arguments.
    -- Dictionary arguments come first and count as positions.
    -- A strict argument is in weak-head normal form at every construction.
    -- A case binder for a strict argument is evaluated.
    conStrictFields :: IntSet
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data SynonymDecl = SynonymDecl
  { synVis :: Vis,
    synName :: Name,
    synBinders :: [Binder],
    synResult :: Type,
    synBody :: Type
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data AxiomDecl = AxiomDecl
  { axiomVis :: Vis,
    axiomName :: Name,
    axiomBinders :: [Binder],
    axiomRole :: Role,
    axiomLeft :: Type,
    axiomRight :: Type
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data ValDecl = ValDecl
  { valVis :: Vis,
    valName :: Name,
    valType :: Type,
    valBody :: Expr,
    -- | What the source said about inlining the value.
    valInline :: InlineSpec
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | The @INLINE@, @INLINABLE@ or @NOINLINE@ pragma of a value, with the
-- phases in which inlining is allowed. Without a pragma the inliner
-- decides by its policy.
data InlineSpec
  = InlineDefault
  | -- | @INLINE@: copy the value at every saturated call in the phases the
    -- activation names, whatever the size, and never before them.
    InlineAlways RuleActivation
  | -- | @INLINABLE@: the usual policy, in the phases the activation names.
    InlineWhenUseful RuleActivation
  | -- | @NOINLINE@: no copy until the phases the activation names; a plain
    -- @NOINLINE@ names none.
    InlineNever RuleActivation
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data ForeignImportDependency
  = ForeignAxiom Name
  | ForeignConstructor Name
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data CallingConvention
  = Prim
  | CCall CCallSpec
  deriving stock (Eq, Ord, Show, Read, Generic)

instance NFData CallingConvention where
  rnf convention =
    case convention of
      Prim -> ()
      CCall spec -> rnf spec

data CCallSpec = CCallSpec
  { ccallSymbol :: Text,
    ccallTarget :: CCallTarget,
    ccallSafety :: ForeignSafety,
    ccallArgumentTypes :: [CAbiType],
    ccallResultType :: CAbiType,
    ccallEffect :: ForeignEffect
  }
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | What a C entity string names: a function to call, or a static symbol
-- whose address is the imported value (@foreign import ccall "&sym"@).
data CCallTarget
  = CCallFunction
  | CCallAddress
  | CCallDynamic
  | CCallWrapper
  | -- | The address of a C function (@foreign import ccall "&f" :: FunPtr t@).
    -- The argument types, the result type and the effect of the spec are those
    -- of the function the address points at, not those of the import, which
    -- takes no argument and gives the address.
    CCallFunctionAddress
  | -- | A @foreign export@. The call takes the exported value and gives it.
    -- The name of the call is the name of that value. The symbol is the C function that the program
    -- defines, and the argument types, the result type and the effect are
    -- those of that function. Lowering emits the C function, which applies
    -- the value to the converted C arguments.
    CCallExport
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

data CAbiType
  = CAbiInt
  | CAbiInt8
  | CAbiInt16
  | CAbiInt32
  | CAbiInt64
  | CAbiWord
  | CAbiWord8
  | CAbiWord16
  | CAbiWord32
  | CAbiWord64
  | CAbiFloat
  | CAbiDouble
  | CAbiAddr
  | -- | The address of an unlifted heap object, such as a @ThreadId#@. Only
    -- an argument of an unsafe call can have it.
    CAbiHeapObject
  | -- | The result of a C procedure, which has no value.
    CAbiVoid
  deriving stock (Eq, Ord, Show, Read, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data ForeignEffect
  = ForeignPure
  | ForeignRealWorld
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Safety of a foreign call. The runtime is single-threaded, so every mark
-- is lowered the same way; the mark is kept for fidelity. An @interruptible@
-- call is a safe call whose blocked Haskell thread may receive an
-- asynchronous exception; with one thread nothing can raise it during the
-- call, so the call behaves as @safe@.
data ForeignSafety
  = ForeignUnsafe
  | ForeignSafe
  | ForeignInterruptible
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | The value names that occur free in an expression.
--
-- The walk adds each free occurrence to one set, and keeps the binders in
-- scope on its path in another. Thus it makes no set for each node.
exprFreeNames :: Expr -> Set Name
exprFreeNames expr0 = go Set.empty Set.empty expr0
  where
    go :: Set Name -> Set Name -> Expr -> Set Name
    go !bound !found expr =
      case expr of
        ExVar name
          | Set.member name bound || Set.member name found -> found
          | otherwise -> Set.insert name found
        ExLit {} -> found
        ExCoercion {} -> found
        ExApp function argument -> go bound (go bound found function) argument
        ExTyApp function _ -> go bound found function
        ExLam binder body -> go (Set.insert (binderName binder) bound) found body
        ExTyLam _ body -> go bound found body
        ExLet bind body -> go (Set.insert (binderName (bindBinder bind)) bound) (go bound found (bindRhs bind)) body
        ExRec binds body ->
          let inner = List.foldl' (\names bind -> Set.insert (binderName (bindBinder bind)) names) bound binds
           in List.foldl' (\current bind -> go inner current (bindRhs bind)) (go inner found body) binds
        ExCase scrutinee binder (first :| rest) ->
          let inner = maybe bound (\named -> Set.insert (binderName named) bound) binder
           in List.foldl' (alternative inner) (go bound found scrutinee) (first : rest)
        ExAbsurd scrutinee _ -> go bound found scrutinee
        ExCast body _ -> go bound found body
        ExPack _ _ payload -> go bound found payload
        ExUnpack _ binder package body -> go (Set.insert (binderName binder) bound) (go bound found package) body
        ExForeignCall _ _ arguments -> List.foldl' (go bound) found arguments
    alternative bound found alt = go (List.foldl' (\names named -> Set.insert (binderName named) names) bound (altBinders alt)) found (altRhs alt)
