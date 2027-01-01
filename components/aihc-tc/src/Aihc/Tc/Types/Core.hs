{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The types, predicates, and type schemes of the type checker, with
-- their comparisons.
module Aihc.Tc.Types.Core
  ( TcModuleIdentity (..),
    tyConModuleIdentity,
    globalNameModuleIdentity,
    tyConTermKey,
    tyConMemberTermKey,
    termKeyName,
    Unique (..),
    TyVarId (TyVarId, tvName, tvUnique),
    tyVarIdentity,
    mkTyVarId,
    tvVisible,
    setTyVarVisible,
    tvRequiredSlot,
    setTyVarRequiredSlot,
    copyTyVarVisibility,
    tvKind,
    setTyVarKind,
    TyCon (TyCon, tyConName, tyConArity),
    tyConKeepsKindArguments,
    setTyConKeepsKindArguments,
    tyConIsGenerative,
    tyConIsMonokinded,
    setTyConDeclaredFacts,
    TcAxiomKey (..),
    TcKindEnv,
    KindLookup,
    tyConPackageId,
    tyConModuleName,
    kindedTyCon,
    reflexiveWitness,
    bareTyCon,
    tyConNamespace,
    tyConKey,
    mkTyConWithOrigin,
    mkTyConWithNamespace,
    TcType (.., TcTyCon, TcKindedTyCon),
    sameObject,
    addedEntries,
    tcTypeFormIndex,
    pairedKindArguments,
    Exact (..),
    ExactOrd (..),
    isKindedTyCon,
    TyLit (..),
    TypeScheme (.., ForAll, Scheme),
    schemePredDepths,
    withPredDepths,
    keepPredDepths,
    specifiedScheme,
    defaultMethodWorkerScheme,
    schemeRequiredTypeArguments,
    typeSchemeInferred,
    typeSchemeSpecified,
    typeSchemeBody,
    Pred (.., ClassPred),
    mapSame,
    sameTyVar,
  )
where

import Aihc.Resolve (Entity (..), GlobalName (..), LocalId (..), PackageId (..), ResolutionNamespace (..))
import Control.DeepSeq (NFData (..))
import Data.Map.Internal qualified as MapInternal
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import GHC.Generics (Generic)
import Text.Read qualified as Read

-- | The package and the name of a module.
data TcModuleIdentity = TcModuleIdentity
  { moduleIdentityPackage :: !PackageId,
    moduleIdentityName :: !Text
  }
  deriving (Eq, Ord, Show, Read, Generic)

instance NFData TcModuleIdentity where
  rnf identity = identity `seq` ()

-- | The module that declares a type constructor.
tyConModuleIdentity :: TyCon -> TcModuleIdentity
tyConModuleIdentity tyCon = TcModuleIdentity (tyConPackageId tyCon) (tyConModuleName tyCon)

-- | The module that declares a global name.
globalNameModuleIdentity :: GlobalName -> TcModuleIdentity
globalNameModuleIdentity global = TcModuleIdentity (globalNamePackage global) (globalNameModule global)

-- | The term key with the name and origin of a type constructor.
tyConTermKey :: TyCon -> Entity
tyConTermKey tyCon = tyConMemberTermKey tyCon (tyConName tyCon)

-- | The term key of a constructor, record selector, or class method.
-- The type constructor supplies the package and module.
tyConMemberTermKey :: TyCon -> Text -> Entity
tyConMemberTermKey tyCon = GlobalTerm (tyConPackageId tyCon) (tyConModuleName tyCon)

-- | The name of a term key for a diagnostic.
termKeyName :: Entity -> Text
termKeyName key =
  case key of
    EntityGlobal global -> globalNameText global
    EntityLocal (LocalId unique) -> T.pack ("<local " <> show unique <> ">")
    EntitySyntax -> "<syntax>"

newtype Unique = Unique Int
  deriving (Eq, Ord, Show, Read, Generic)

-- | Every field of these types is strict and holds a value that is already
-- in normal form once it is in weak head normal form -- a 'Text' is a
-- byte array and an offset, a namespace is a nullary constructor -- so
-- forcing the constructor forces the whole value. The derived instances
-- went through the generic representation of the type instead, and these
-- are forced often enough for that to show.
instance NFData Unique where
  rnf unique = unique `seq` ()

-- | A type variable and its type-level kind. Equality is structural: two
-- occurrences of one variable whose kinds differ (a GADT match can refine
-- the kind of a variable in scope) are two values. Code that asks whether
-- two occurrences are the same variable uses 'sameTyVar'.
--
-- The last field is the visibility flag of a binder. It is negative for the
-- binder of an invisible @forall@. For the binder of a visible @forall@, as
-- in the kind @forall (x :: a) -> F x@, it is the slot of the binder: the
-- number of visible arguments that the written type has before the binder.
-- An application gives such a binder as a visible argument. A type scheme
-- has all its binders at the front, thus only the slot tells where the
-- argument goes: in @Int -> forall a -> a@, the slot of @a@ is 1. See
-- 'tvRequiredSlot'. The field is not part of the identity: 'Eq' and 'Ord'
-- do not read it.
data TyVarId = TyVarIdInternal !Text !Unique !TcType !Int
  deriving (Show, Read, Generic)

instance Ord TyVarId where
  compare (TyVarIdInternal leftName leftUnique leftKind _) (TyVarIdInternal rightName rightUnique rightKind _) =
    compare leftName rightName <> compare leftUnique rightUnique <> compare leftKind rightKind

-- | The unique comes first, because two different variables almost always
-- differ there.
instance Eq TyVarId where
  left@(TyVarIdInternal leftName leftUnique leftKind _) == right@(TyVarIdInternal rightName rightUnique rightKind _) =
    sameObject left right || (leftUnique == rightUnique && leftName == rightName && leftKind == rightKind)

instance NFData TyVarId where
  rnf (TyVarIdInternal _ _ kind _) = rnf kind

-- The identity of a variable: its name and unique, without its kind.
tyVarIdentity :: TyVarId -> (Unique, Text)
tyVarIdentity (TyVarIdInternal name unique _ _) = (unique, name)

-- | A type variable is matched by its name and its unique. Its kind is
-- read with 'tvKind' and given with 'mkTyVarId': the module knows no kind
-- vocabulary of its own, so it has no kind to default to.
pattern TyVarId :: Text -> Unique -> TyVarId
pattern TyVarId {tvName, tvUnique} <- TyVarIdInternal tvName tvUnique _ _

pattern TyCon :: Text -> Int -> TyCon
pattern TyCon {tyConName, tyConArity} <- TyConInternal (GlobalName tyConName _ _ _) tyConArity _ _ _

-- | A type constructor applied to its visible arguments. The pattern
-- matches each list of kind arguments. The constructor gives no kind
-- argument.
--
-- The pattern does not match a bare constructor with kind arguments. That
-- form is 'TcKindedTyCon'.
pattern TcTyCon :: TyCon -> [TcType] -> TcType
pattern TcTyCon tyCon arguments <- (tyConApplication -> Just (tyCon, arguments))
  where
    TcTyCon tyCon arguments = TcTyConApp tyCon [] arguments

-- | A poly-kinded type constructor with no visible argument, and the kind
-- arguments at which the type uses it. The kind arguments are in the
-- order of the variables of the kind scheme of the constructor.
--
-- An application of a type constructor gets its kind arguments from the
-- kinds of its visible arguments. A bare constructor has no visible
-- arguments: in @Proxy Tagged@ only the use site tells the kind of
-- @Tagged@. This form keeps that kind. It is a 'TcTyConApp' with kind
-- arguments and no visible argument. Build it with 'kindedTyCon', which
-- gives 'TcTyCon' when there is no kind argument.
pattern TcKindedTyCon :: TyCon -> [TcType] -> TcType
pattern TcKindedTyCon tyCon kindArguments <- TcTyConApp tyCon kindArguments@(_ : _) []
  where
    TcKindedTyCon tyCon kindArguments = TcTyConApp tyCon kindArguments []

-- | A scheme without its predicate depths. As a constructor, it makes a
-- scheme where each depth is zero.
--
-- Use 'NestedScheme' in a @do@ bind of a monad without 'MonadFail'.
-- GHC 9.10 ignores the @COMPLETE@ pragma there and needs 'MonadFail'.
pattern Scheme :: [TyVarId] -> [TyVarId] -> [Pred] -> TcType -> TypeScheme
pattern Scheme inferred specified predicates body <- NestedScheme _ inferred specified predicates body
  where
    Scheme inferred specified predicates body = NestedScheme [] inferred specified predicates body

-- | Every binder of a scheme, inferred first. This is how a scheme is
-- read; building one names the two kinds of binder apart.
pattern ForAll :: [TyVarId] -> [Pred] -> TcType -> TypeScheme
pattern ForAll tyVars predicates body <- (schemeBinders -> (tyVars, predicates, body))

-- | A class constraint with its visible arguments. The pattern matches each
-- list of kind arguments. The expression builds a constraint with no kind
-- arguments. A walk that builds a constraint again from its parts uses
-- 'ClassPredApp', so that it keeps the kind arguments.
pattern ClassPred :: TyCon -> [TcType] -> Pred
pattern ClassPred tyCon arguments <- ClassPredApp tyCon _ arguments
  where
    ClassPred tyCon arguments = ClassPredApp tyCon [] arguments

{-# COMPLETE TyVarId #-}

-- | A type variable of one name, unique and kind.
mkTyVarId :: Text -> Unique -> TcType -> TyVarId
mkTyVarId name unique kind = TyVarIdInternal name unique kind (-1)

-- | Whether the variable is the binder of a visible @forall@.
tvVisible :: TyVarId -> Bool
tvVisible (TyVarIdInternal _ _ _ slot) = slot >= 0

-- | Make the variable the binder of a visible or an invisible @forall@. A
-- binder that is visible already keeps its slot. A new visible binder gets
-- the slot 0.
setTyVarVisible :: Bool -> TyVarId -> TyVarId
setTyVarVisible visible (TyVarIdInternal name unique kind slot)
  | visible = TyVarIdInternal name unique kind (max 0 slot)
  | otherwise = TyVarIdInternal name unique kind (-1)

-- | The slot of the binder of a visible @forall@: the number of visible
-- arguments before the binder. The arguments are the function arguments
-- and the other visible binders of the written type. An invisible binder
-- has no slot.
tvRequiredSlot :: TyVarId -> Maybe Int
tvRequiredSlot (TyVarIdInternal _ _ _ slot)
  | slot >= 0 = Just slot
  | otherwise = Nothing

setTyVarRequiredSlot :: Maybe Int -> TyVarId -> TyVarId
setTyVarRequiredSlot slot (TyVarIdInternal name unique kind _) = TyVarIdInternal name unique kind (fromMaybe (-1) slot)

-- | Give the second variable the visibility flag of the first variable.
copyTyVarVisibility :: TyVarId -> TyVarId -> TyVarId
copyTyVarVisibility from = setTyVarRequiredSlot (tvRequiredSlot from)

tvKind :: TyVarId -> TcType
tvKind (TyVarIdInternal _ _ kind _) = kind

setTyVarKind :: TcType -> TyVarId -> TyVarId
setTyVarKind kind (TyVarIdInternal name unique _ visible) = TyVarIdInternal name unique kind visible

-- | A type-constructor identity. Kind schemes live in the type-constructor environment.
--
-- The constructor keeps its 'GlobalName' as one object, because most lookups
-- of the checker use it as their key. The number is the arity.
--
-- The last three fields are not part of the identity: 'Eq', 'Ord', and
-- 'Show' do not read them. The first one tells whether an application of
-- the constructor keeps its kind arguments (see 'tyConKeepsKindArguments').
-- The others are 'tyConIsGenerative' and 'tyConIsMonokinded'.
data TyCon = TyConInternal !GlobalName !Int !Bool !Bool !Bool
  deriving (Generic)

-- | The checker shares the constructor object of a declaration, so most
-- comparisons of equal constructors compare two pointers. See 'sameObject'.
instance Eq TyCon where
  left@(TyConInternal leftKey leftArity _ _ _) == right@(TyConInternal rightKey rightArity _ _ _) =
    sameObject left right || (leftArity == rightArity && (sameObject leftKey rightKey || leftKey == rightKey))

instance Ord TyCon where
  compare left@(TyConInternal leftKey leftArity _ _ _) right@(TyConInternal rightKey rightArity _ _ _)
    | sameObject left right = EQ
    | sameObject leftKey rightKey = compare leftArity rightArity
    | otherwise = compare leftKey rightKey <> compare leftArity rightArity

instance Show TyCon where
  showsPrec precedence (TyConInternal (GlobalName name packageId moduleName namespace) arity _ _ _) =
    showParen (precedence > 10) $
      showString "TyConInternal "
        . showsPrec 11 name
        . showChar ' '
        . showsPrec 11 packageId
        . showChar ' '
        . showsPrec 11 moduleName
        . showChar ' '
        . showsPrec 11 namespace
        . showChar ' '
        . showsPrec 11 arity

instance Read TyCon where
  readPrec =
    Read.parens . Read.prec 10 $ do
      Read.Ident "TyConInternal" <- Read.lexP
      TyConInternal
        <$> ( GlobalName
                <$> Read.step Read.readPrec
                <*> Read.step Read.readPrec
                <*> Read.step Read.readPrec
                <*> Read.step Read.readPrec
            )
        <*> Read.step Read.readPrec
        <*> pure False
        <*> pure False
        <*> pure False

instance NFData TyCon where
  rnf tyCon = tyCon `seq` ()

-- | Whether an application of the constructor keeps its kind arguments.
-- A poly-kinded constructor keeps them (see 'hasInvisibleKindVariable'
-- and 'kindedTyConUse'). 'mkAppTy' reads this flag
-- when an application becomes saturated. A constructor that is built
-- without its kind scheme does not keep them.
tyConKeepsKindArguments :: TyCon -> Bool
tyConKeepsKindArguments (TyConInternal _ _ keeps _ _) = keeps

-- | Set whether an application of the constructor keeps its kind arguments.
setTyConKeepsKindArguments :: Bool -> TyCon -> TyCon
setTyConKeepsKindArguments keeps tyCon@(TyConInternal key arity known generative monokinded)
  | keeps == known = tyCon
  | otherwise = TyConInternal key arity keeps generative monokinded

-- | Whether an interface declares the constructor as neither a type family
-- nor a type synonym. The result is 'False' when this is not known. Then a
-- lookup of the declaration gives the answer.
tyConIsGenerative :: TyCon -> Bool
tyConIsGenerative (TyConInternal _ _ _ generative _) = generative

-- | Whether an interface gives the constructor a kind with no kind
-- variables. The result is 'False' when this is not known. Then a lookup
-- of the declaration gives the answer.
tyConIsMonokinded :: TyCon -> Bool
tyConIsMonokinded (TyConInternal _ _ _ _ monokinded) = monokinded

-- | Set 'tyConIsGenerative' and 'tyConIsMonokinded'. Use this only with the
-- final declaration of the constructor: the kind of a constructor can get
-- kind variables while the checker infers it.
setTyConDeclaredFacts :: Bool -> Bool -> TyCon -> TyCon
setTyConDeclaredFacts generative monokinded (TyConInternal key arity keeps _ _) =
  TyConInternal key arity keeps generative monokinded

{-# COMPLETE TyCon #-}

-- | Package, module, and axiom name. This identity is unique across modules.
data TcAxiomKey = TcAxiomKey
  { axiomKeyPackage :: !PackageId,
    axiomKeyModule :: !Text,
    axiomKeyName :: !Text
  }
  deriving (Eq, Ord, Show, Read, Generic)

instance NFData TcAxiomKey where
  rnf key = key `seq` ()

type TcKindEnv = Map GlobalName TypeScheme

-- | The kind scheme of a type constructor, by its identity.
type KindLookup = GlobalName -> Maybe TypeScheme

tyConPackageId :: TyCon -> PackageId
tyConPackageId (TyConInternal key _ _ _ _) = globalNamePackage key

tyConModuleName :: TyCon -> Text
tyConModuleName (TyConInternal key _ _ _ _) = globalNameModule key

-- | A bare type constructor with these kind arguments. With no kind
-- argument, it is the plain constructor.
kindedTyCon :: TyCon -> [TcType] -> TcType
kindedTyCon tyCon [] = TcTyCon tyCon []
kindedTyCon tyCon kindArguments = TcKindedTyCon tyCon kindArguments

-- | The type that a proof of the equality of two equal types names. A
-- bare constructor and the same constructor with kind arguments are equal,
-- and the proof names the form with the kind arguments, so that the
-- desugarer finds the kind: the instance head @'[]@ against the superclass
-- @is ~ ('[] :: [Type])@.
reflexiveWitness :: TcType -> TcType -> TcType
reflexiveWitness left right =
  case (left, right) of
    (TcTyCon _ [], TcKindedTyCon {}) -> right
    _ -> left

-- | The type constructor of a type that is a type constructor with no
-- visible argument, kinded or not.
bareTyCon :: TcType -> Maybe TyCon
bareTyCon ty =
  case ty of
    TcTyCon tyCon [] -> Just tyCon
    TcKindedTyCon tyCon _ -> Just tyCon
    _ -> Nothing

tyConNamespace :: TyCon -> ResolutionNamespace
tyConNamespace (TyConInternal key _ _ _ _) = globalNameNamespace key

-- | The identity a type constructor is registered under: everything a
-- 'TyCon' carries except its arity, which two constructors of one identity
-- may differ in.
tyConKey :: TyCon -> GlobalName
tyConKey (TyConInternal key _ _ _ _) = key

mkTyConWithOrigin :: PackageId -> Text -> Text -> Int -> TyCon
mkTyConWithOrigin packageId moduleName name arity =
  mkTyConWithNamespace ResolutionNamespaceType packageId moduleName name arity

mkTyConWithNamespace :: ResolutionNamespace -> PackageId -> Text -> Text -> Int -> TyCon
mkTyConWithNamespace namespace packageId moduleName name arity =
  TyConInternal (GlobalName name packageId moduleName namespace) arity False False False

-- | Internal types. Kinds use this same representation.
data TcType
  = TcTyVar !TyVarId
  | TcMetaTv !Unique
  | -- | A type constructor applied to its kind arguments and its visible
    -- arguments, in this order. The kind arguments are in the order of the
    -- variables of the kind scheme of the constructor. See
    -- @docs/design/tc-kind-arguments.md@.
    TcTyConApp !TyCon ![TcType] ![TcType]
  | -- | The function arrow @(->)@ itself, unapplied. It is a form of its
    -- own rather than a type constructor so that the module can recognise
    -- an arrow without being told which type constructor the arrow is: a
    -- saturated one is 'TcFunTy' and a partial one is @'TcAppTy'
    -- 'TcArrowTy' domain@, and nothing else may spell either.
    TcArrowTy
  | TcFunTy !TcType !TcType
  | TcForAllTy !TyVarId !TcType
  | TcQualTy ![Pred] !TcType
  | TcAppTy !TcType !TcType
  | -- | A type-level literal: @3@, @"abc"@ or @'x'@. Its kind is the
    -- literal's sort, which is a wired-in type constructor rather than
    -- anything the literal carries.
    TcTyLit !TyLit
  deriving (Show, Read, Generic)

-- | Equality of types. A bare constructor with kind arguments
-- ('TcKindedTyCon') is compared with its kind arguments: @Proxy \@Type@ and
-- @Proxy \@Bool@ are different types. An application with visible
-- arguments is compared without its kind arguments. Only some applications
-- have kind arguments (see @docs/design/tc-kind-arguments.md@), and an
-- application without them can be the same type as one with them. A
-- relation that compares the kind arguments only when both sides have them
-- is not transitive, thus 'Map' and 'Set' keys could not use it. The
-- visible arguments decide. Unification, matching, and 'sameType' compare
-- the kind arguments when both sides have them.
instance Eq TcType where
  left == right =
    case (left, right) of
      -- The checker shares the parts of types: a solved meta variable
      -- gives its solution object to each type that it zonks. One object
      -- is equal to itself, and the walk of a large shared type, as the
      -- representation of a large sum, then costs nothing.
      _ | sameObject left right -> True
      (TcTyVar leftVariable, TcTyVar rightVariable) -> leftVariable == rightVariable
      (TcMetaTv leftUnique, TcMetaTv rightUnique) -> leftUnique == rightUnique
      (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments) ->
        leftTyCon == rightTyCon
          && leftArguments == rightArguments
          && (not (null leftArguments) || leftKinds == rightKinds)
      (TcArrowTy, TcArrowTy) -> True
      (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
        leftArgument == rightArgument && leftResult == rightResult
      (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
        leftVariable == rightVariable && leftBody == rightBody
      (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
        leftPredicates == rightPredicates && leftBody == rightBody
      (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
        leftFunction == rightFunction && leftArgument == rightArgument
      (TcTyLit leftLiteral, TcTyLit rightLiteral) -> leftLiteral == rightLiteral
      _ -> False

-- | Whether two values are the same heap object. Two different objects
-- can be equal, so a 'False' only means that the values are two objects.
--
-- The function evaluates the two values first. A thunk is always a new
-- object, thus without the evaluation the kind of a variable, as in
-- @sameObject kind (tvKind variable)@, is never the same object.
sameObject :: a -> a -> Bool
sameObject !left !right = isTrue# (reallyUnsafePtrEquality# left right)
{-# INLINE sameObject #-}

-- | The entries of a map that the previous state of the map does not have.
-- The map must have each key of its previous state.
--
-- An insertion keeps most of the parts of a map. A part with the same root
-- key has the same range of keys as the previous part. Thus two such parts
-- with the same size have the same keys, and the walk stops there. A map
-- with thousands of imported facts and a few new entries needs only a few
-- comparisons.
addedEntries :: (Ord key) => Map key value -> Map key value -> Map key value
addedEntries current previous
  | Map.size current == Map.size previous = Map.empty
  | MapInternal.Bin _ key _ left right <- current,
    MapInternal.Bin _ previousKey _ previousLeft previousRight <- previous,
    sameObject key previousKey =
      MapInternal.link2 (addedEntries left previousLeft) (addedEntries right previousRight)
  | otherwise = Map.difference current previous

-- | The order agrees with the 'Eq' instance. The forms are in the order
-- of the declaration, and a 'TcKindedTyCon' is last.
instance Ord TcType where
  compare left right =
    case (left, right) of
      -- One object is equal to itself. See the 'Eq' instance.
      _ | sameObject left right -> EQ
      _
        | tcTypeFormIndex left /= tcTypeFormIndex right ->
            compare (tcTypeFormIndex left) (tcTypeFormIndex right)
      (TcTyVar leftVariable, TcTyVar rightVariable) -> compare leftVariable rightVariable
      (TcMetaTv leftUnique, TcMetaTv rightUnique) -> compare leftUnique rightUnique
      (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments) ->
        compare leftTyCon rightTyCon
          <> compare leftArguments rightArguments
          <> (if null leftArguments then compare leftKinds rightKinds else EQ)
      (TcArrowTy, TcArrowTy) -> EQ
      (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
        compare leftArgument rightArgument <> compare leftResult rightResult
      (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
        compare leftVariable rightVariable <> compare leftBody rightBody
      (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
        compare leftPredicates rightPredicates <> compare leftBody rightBody
      (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
        compare leftFunction rightFunction <> compare leftArgument rightArgument
      (TcTyLit leftLiteral, TcTyLit rightLiteral) -> compare leftLiteral rightLiteral
      _ -> compare (tcTypeFormIndex left) (tcTypeFormIndex right)

-- | The position of the form of a type in the order of types. A bare
-- constructor with kind arguments sorts after the other forms, as the
-- former constructor of this form did.
tcTypeFormIndex :: TcType -> Int
tcTypeFormIndex ty =
  case ty of
    TcTyVar {} -> 0
    TcMetaTv {} -> 1
    TcKindedTyCon {} -> 9
    TcTyConApp {} -> 2
    TcArrowTy -> 3
    TcFunTy {} -> 4
    TcForAllTy {} -> 5
    TcQualTy {} -> 6
    TcAppTy {} -> 7
    TcTyLit {} -> 8

-- | The pairs of kind arguments that two applications of one type
-- constructor must agree on. An application without kind arguments gets
-- its kinds from its visible arguments, thus the pairs exist only when
-- both applications have kind arguments.
pairedKindArguments :: [TcType] -> [TcType] -> [(TcType, TcType)]
pairedKindArguments left right
  | null left || null right = []
  | otherwise = zip left right

-- | A value compared with all kind arguments of each 'TcTyConApp' in it.
-- The 'Eq' and 'Ord' instances of 'TcType' do not compare these kind
-- arguments. A table that must keep two types apart when they differ only
-- in their kind arguments, as the parts of a serialised interface, uses
-- this key.
newtype Exact a = Exact a
  deriving (Show)

instance (ExactOrd a) => Eq (Exact a) where
  Exact left == Exact right = compareExactly left right == EQ

instance (ExactOrd a) => Ord (Exact a) where
  compare (Exact left) (Exact right) = compareExactly left right

-- | An order that compares all kind arguments.
class ExactOrd a where
  compareExactly :: a -> a -> Ordering

instance (ExactOrd a) => ExactOrd [a] where
  compareExactly left right =
    case (left, right) of
      ([], []) -> EQ
      ([], _) -> LT
      (_, []) -> GT
      (l : ls, r : rs) -> compareExactly l r <> compareExactly ls rs

instance ExactOrd TcType where
  compareExactly left right =
    case (left, right) of
      -- One object is equal to itself. See the 'Eq' instance.
      _ | sameObject left right -> EQ
      -- The forms are in the order of 'Ord', thus the two orders agree on
      -- types of different forms.
      _
        | tcTypeFormIndex left /= tcTypeFormIndex right ->
            compare (tcTypeFormIndex left) (tcTypeFormIndex right)
      (TcTyVar leftVariable, TcTyVar rightVariable) -> compareExactly leftVariable rightVariable
      (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments) ->
        compare leftTyCon rightTyCon <> compareExactly leftKinds rightKinds <> compareExactly leftArguments rightArguments
      (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
        compareExactly leftArgument rightArgument <> compareExactly leftResult rightResult
      (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
        compareExactly leftVariable rightVariable <> compareExactly leftBody rightBody
      (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
        compareExactly leftPredicates rightPredicates <> compareExactly leftBody rightBody
      (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
        compareExactly leftFunction rightFunction <> compareExactly leftArgument rightArgument
      -- The other forms contain no type, and two different forms compare
      -- by their constructor.
      _ -> compare left right

instance ExactOrd TyVarId where
  compareExactly (TyVarIdInternal leftName leftUnique leftKind leftVisible) (TyVarIdInternal rightName rightUnique rightKind rightVisible) =
    compare leftName rightName <> compare leftUnique rightUnique <> compareExactly leftKind rightKind <> compare leftVisible rightVisible

instance ExactOrd Pred where
  compareExactly left right =
    case (left, right) of
      (ClassPredApp leftTyCon leftKinds leftArguments, ClassPredApp rightTyCon rightKinds rightArguments) ->
        compare leftTyCon rightTyCon <> compareExactly leftKinds rightKinds <> compareExactly leftArguments rightArguments
      (EqPred leftLeft leftRight, EqPred rightLeft rightRight) ->
        compareExactly leftLeft rightLeft <> compareExactly leftRight rightRight
      (QuantifiedPred leftVariables leftAntecedents leftConsequent, QuantifiedPred rightVariables rightAntecedents rightConsequent) ->
        compareExactly leftVariables rightVariables
          <> compareExactly leftAntecedents rightAntecedents
          <> compareExactly leftConsequent rightConsequent
      (IParamPred leftName leftPayload, IParamPred rightName rightPayload) ->
        compare leftName rightName <> compareExactly leftPayload rightPayload
      (IrredPred leftConstraint, IrredPred rightConstraint) -> compareExactly leftConstraint rightConstraint
      _ -> compare left right

instance ExactOrd TypeScheme where
  compareExactly left@(Scheme leftInferred leftSpecified leftPredicates leftBody) right@(Scheme rightInferred rightSpecified rightPredicates rightBody) =
    compare (schemePredDepths left) (schemePredDepths right)
      <> compareExactly leftInferred rightInferred
      <> compareExactly leftSpecified rightSpecified
      <> compareExactly leftPredicates rightPredicates
      <> compareExactly leftBody rightBody

-- | Whether a type is a 'TcKindedTyCon'.
isKindedTyCon :: TcType -> Bool
isKindedTyCon ty =
  case ty of
    TcKindedTyCon {} -> True
    _ -> False

-- | The constructor and the visible arguments of a 'TcTyConApp' that is not
-- a 'TcKindedTyCon'.
tyConApplication :: TcType -> Maybe (TyCon, [TcType])
tyConApplication ty =
  case ty of
    TcTyConApp _ (_ : _) [] -> Nothing
    TcTyConApp tyCon _ arguments -> Just (tyCon, arguments)
    _ -> Nothing
{-# INLINE tyConApplication #-}

{-# COMPLETE TcTyVar, TcMetaTv, TcTyCon, TcArrowTy, TcFunTy, TcForAllTy, TcQualTy, TcAppTy, TcTyLit, TcKindedTyCon #-}

instance NFData TcType where
  rnf ty = case ty of
    TcTyVar tyVar -> rnf tyVar
    TcMetaTv {} -> ()
    TcTyConApp _ kindArguments arguments -> rnf kindArguments `seq` rnf arguments
    TcArrowTy -> ()
    TcFunTy argument result -> rnf argument `seq` rnf result
    TcForAllTy tyVar body -> rnf tyVar `seq` rnf body
    TcQualTy predicates body -> rnf predicates `seq` rnf body
    TcAppTy function argument -> rnf function `seq` rnf argument
    TcTyLit {} -> ()

-- | A type-level literal, by sort. A natural stands at kind
-- @GHC.Num.Natural.Natural@, a symbol at @GHC.Types.Symbol@ and a
-- character at @GHC.Types.Char@, exactly as in GHC.
data TyLit
  = TyLitNat !Integer
  | TyLitSymbol !Text
  | TyLitChar !Char
  deriving (Eq, Ord, Show, Read, Generic)

instance NFData TyLit where
  rnf literal = literal `seq` ()

-- | A type scheme. The first binders are the *inferred* ones: variables
-- the checker invented, such as the kind of a parameter the source left
-- unannotated. A visible type application skips them, as GHC's
-- @forall {k}@ says. The *specified* binders follow, in source order; an
-- explicit @\@@ argument instantiates the first of those. Instantiation
-- allocates all of them, inferred first, since a specified binder's kind
-- may mention an inferred one.
--
-- The first field is the depth of each predicate, in the order of the
-- predicates. An empty list means that each depth is zero. The depth is
-- the number of value arguments that come before the context of the
-- predicate in the written type. The signature @T -> forall a. C a => a
-- -> Int@ has the scheme @forall a. C a => T -> a -> Int@, and the depth
-- of @C a@ is one. An occurrence with fewer value arguments than the
-- depth does not reach the context in GHC (see 'Aihc.Tc.Constraint.ctNestedDepth').
data TypeScheme = NestedScheme ![Int] ![TyVarId] ![TyVarId] ![Pred] !TcType
  deriving (Show, Read, Generic)

-- | The depths do not change the type that a scheme stands for. Thus two
-- schemes with different depths are equal.
instance Eq TypeScheme where
  Scheme leftInferred leftSpecified leftPredicates leftBody == Scheme rightInferred rightSpecified rightPredicates rightBody =
    (leftInferred, leftSpecified, leftPredicates, leftBody) == (rightInferred, rightSpecified, rightPredicates, rightBody)

instance Ord TypeScheme where
  compare (Scheme leftInferred leftSpecified leftPredicates leftBody) (Scheme rightInferred rightSpecified rightPredicates rightBody) =
    compare (leftInferred, leftSpecified, leftPredicates, leftBody) (rightInferred, rightSpecified, rightPredicates, rightBody)

{-# COMPLETE Scheme #-}

-- | The depth of each predicate of a scheme, one for each predicate.
schemePredDepths :: TypeScheme -> [Int]
schemePredDepths (NestedScheme depths _ _ predicates _) = take (length predicates) (depths <> repeat 0)

-- | Give a scheme the depths of its predicates, in the order of the
-- predicates.
withPredDepths :: [Int] -> TypeScheme -> TypeScheme
withPredDepths depths (Scheme inferred specified predicates body)
  | all (== 0) kept = NestedScheme [] inferred specified predicates body
  | otherwise = NestedScheme kept inferred specified predicates body
  where
    kept = take (length predicates) (depths <> repeat 0)

-- | Give a changed scheme the depths of the scheme that it comes from.
-- The change must keep the order of the predicates. New predicates at the
-- end get the depth zero.
keepPredDepths :: TypeScheme -> TypeScheme -> TypeScheme
keepPredDepths original = withPredDepths (schemePredDepths original)

instance NFData TypeScheme where
  rnf (NestedScheme depths inferred specified predicates body) =
    rnf depths `seq` rnf inferred `seq` rnf specified `seq` rnf predicates `seq` rnf body

{-# COMPLETE ForAll #-}

schemeBinders :: TypeScheme -> ([TyVarId], [Pred], TcType)
schemeBinders (Scheme inferred specified predicates body) = (inferred <> specified, predicates, body)

-- | A scheme whose binders the source all wrote.
specifiedScheme :: [TyVarId] -> [Pred] -> TcType -> TypeScheme
specifiedScheme = Scheme []

-- | The scheme of a default method's worker: the default signature's,
-- with the class predicate of the ordinary method signature in front.
defaultMethodWorkerScheme :: TypeScheme -> TypeScheme -> TypeScheme
defaultMethodWorkerScheme ordinaryScheme scheme@(Scheme inferred specified predicates body) =
  case ordinaryScheme of
    ForAll _ (classPredicate : _) _ -> withPredDepths (0 : schemePredDepths scheme) (Scheme inferred specified (classPredicate : predicates) body)
    _ -> scheme

-- | The required type arguments of a term scheme. Each has the position of
-- the argument between the value arguments, and the position of its binder
-- between the type arguments that a visible type application can give. In
-- @f :: forall k. forall (a :: k) -> a -> Int@, the variable @a@ takes the
-- value argument 0, and it is the type argument 1.
schemeRequiredTypeArguments :: TypeScheme -> [(Int, Int)]
schemeRequiredTypeArguments (Scheme _ specified _ _) =
  [(slot, index) | (index, binder) <- zip [0 ..] specified, Just slot <- [tvRequiredSlot binder]]

typeSchemeInferred :: TypeScheme -> [TyVarId]
typeSchemeInferred (Scheme inferred _ _ _) = inferred

typeSchemeSpecified :: TypeScheme -> [TyVarId]
typeSchemeSpecified (Scheme _ specified _ _) = specified

-- | The body of a type scheme. This helper does not allocate skolem variables.
typeSchemeBody :: TypeScheme -> TcType
typeSchemeBody (ForAll _ _ body) = body

data Pred
  = -- | A class applied to its kind arguments and its visible arguments, in
    -- this order. The kind arguments are in the order of the variables of
    -- the kind scheme of the class. An empty list means that the visible
    -- arguments give the kinds, as for 'TcTyConApp'.
    ClassPredApp !TyCon ![TcType] ![TcType]
  | EqPred !TcType !TcType
  | QuantifiedPred ![TyVarId] ![Pred] !Pred
  | -- | An implicit parameter such as @?x :: Int@. The name keeps its @?@ prefix.
    IParamPred !Text !TcType
  | -- | A constraint whose head is a type family, and so says nothing yet
    -- about which class or equality it demands: @Assert (1 <=? n) msg@ with
    -- @n@ still a variable. It is kept whole until its arguments are known
    -- enough for the family to reduce, and is then reclassified.
    IrredPred !TcType
  deriving (Eq, Ord, Show, Read, Generic)

{-# COMPLETE ClassPred, EqPred, QuantifiedPred, IParamPred, IrredPred #-}

instance NFData Pred where
  rnf predicate = case predicate of
    ClassPredApp _ kindArguments arguments -> rnf kindArguments `seq` rnf arguments
    EqPred left right -> rnf left `seq` rnf right
    QuantifiedPred variables antecedents consequent ->
      rnf variables `seq` rnf antecedents `seq` rnf consequent
    IParamPred _ payload -> rnf payload
    IrredPred constraint -> rnf constraint

-- | Map a function over a list, and keep the list when the function gives
-- each element back as the same object.
mapSame :: (a -> a) -> [a] -> [a]
mapSame f list =
  case list of
    [] -> list
    x : rest ->
      let !x' = f x
          !rest' = mapSame f rest
       in if sameObject x x' && sameObject rest rest' then list else x' : rest'

-- | Whether two occurrences are one variable. Occurrences of a variable can
-- carry different kinds (a given kind refinement rewrites the kinds of the
-- occurrences it reaches), so this asks about the identity, not 'Eq'.
sameTyVar :: TyVarId -> TyVarId -> Bool
sameTyVar (TyVarIdInternal leftName leftUnique _ _) (TyVarIdInternal rightName rightUnique _ _) =
  leftUnique == rightUnique && leftName == rightName
