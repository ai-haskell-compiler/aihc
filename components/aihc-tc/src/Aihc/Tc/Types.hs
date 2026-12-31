{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | Core type representation for the type checker.
module Aihc.Tc.Types
  ( Entity (..),
    TcModuleIdentity (..),
    tyConModuleIdentity,
    globalNameModuleIdentity,
    argumentKindVariables,
    tyConTermKey,
    tyConMemberTermKey,
    termKeyName,
    Unique (..),
    TyVarId (TyVarId, tvName, tvUnique),
    mkTyVarId,
    tvVisible,
    setTyVarVisible,
    tvRequiredSlot,
    setTyVarRequiredSlot,
    copyTyVarVisibility,
    schemeRequiredTypeArguments,
    tvKind,
    sameTyVar,
    KindedShape (..),
    PredShape,
    predShape,
    sameType,
    samePred,
    equalPred,
    equalType,
    setTyVarKind,
    TcType (.., TcTyCon, TcKindedTyCon),
    isPolyType,
    sameObject,
    addedEntries,
    mapSame,
    GlobalName (..),
    LocalId (..),
    TcAxiomKey (..),
    TcKindEnv,
    KindLookup,
    typeKindWith,
    typeApplicationKindsWith,
    argumentKindVariablesWith,
    familyEquationRightKindWith,
    runtimeRepOfTypeWith,
    isUnliftedTypeWith,
    TyCon (TyCon, tyConName, tyConArity),
    tyConKey,
    tyConPackageId,
    tyConModuleName,
    TcKinds (..),
    isEqualityTyCon,
    isEqualityPred,
    isNontrivialEqualityPred,
    isSigmaType,
    isPlainKindTyCon,
    mkAppTy,
    hasResultOnlyKindVariable,
    hasInvisibleKindVariable,
    tyConKeepsKindArguments,
    isKindedTyCon,
    setTyConKeepsKindArguments,
    tyConIsGenerative,
    tyConIsMonokinded,
    setTyConDeclaredFacts,
    kindedTyCon,
    reflexiveWitness,
    pairedKindArguments,
    Exact (..),
    ExactOrd (..),
    bareTyCon,
    tyConNamespace,
    mkTyConWithOrigin,
    mkTyConWithNamespace,
    TypeScheme (.., ForAll, Scheme),
    schemePredDepths,
    withPredDepths,
    keepPredDepths,
    specifiedScheme,
    traverseScheme,
    defaultMethodWorkerScheme,
    typeSchemeInferred,
    typeSchemeSpecified,
    TyLit (..),
    tyLitKind,
    tyLitKindTyCon,
    typeKindInEnv,
    familyEquationRightKind,
    TcTypeApplicationKinds (..),
    typeApplicationKinds,
    visibleDependentPred,
    isVisibleDependentPred,
    visibleDependentBinders,
    nestedKindPred,
    nestedKindBinders,
    isKindSchemePred,
    typeAbstraction,
    splitKindArgument,
    typeAbstractionKind,
    isAbstractionKind,
    TelescopeParam (..),
    kindTelescope,
    telescopeArguments,
    typeKind,
    constraintKind,
    runtimeRepKind,
    mkTYPEKind,
    liftedRep,
    tupleRep,
    sumRep,
    intRep,
    int8Rep,
    int16Rep,
    int32Rep,
    int64Rep,
    wordRep,
    word8Rep,
    word16Rep,
    word32Rep,
    word64Rep,
    floatRep,
    doubleRep,
    addrRep,
    runtimeRepFromKind,
    isFixedRuntimeRep,
    runtimeRepOfTypeInEnv,
    isUnliftedTypeInEnv,
    pattern KTYPE,
    pattern KConstraint,
    pattern KRuntimeRep,
    pattern KLevity,
    pattern KVecCount,
    pattern KVecElem,
    pattern KFun,
    pattern KMeta,
    pattern KType,
    pattern BoxedRep,
    pattern TupleRep,
    pattern SumRep,
    pattern VecRep,
    pattern Lifted,
    pattern Unlifted,
    pattern IntRep,
    pattern Int8Rep,
    pattern Int16Rep,
    pattern Int32Rep,
    pattern Int64Rep,
    pattern WordRep,
    pattern Word8Rep,
    pattern Word16Rep,
    pattern Word32Rep,
    pattern Word64Rep,
    pattern AddrRep,
    pattern FloatRep,
    pattern DoubleRep,
    typeSchemeBody,
    applySubst,
    eraseKindArguments,
    applySubstPred,
    typeMentionsTyVar,
    typesMentionedUniques,
    tyVarUniquesOf,
    predicateMentionsTyVar,
    typeMentionsMeta,
    foldMapTypeParts,
    foldMapPredParts,
    traversePredParts,
    mapPredTypes,
    anyTypePart,
    anyPredPart,
    typeMetas,
    predMetas,
    typeFreeTyVars,
    predFreeTyVars,
    isUnknownConstraint,
    predicateMentionsMeta,
    kindMentionsUnique,
    Pred (.., ClassPred),
    constraintTypeToPred,
    constraintTypeToPreds,
    flattenConstraintType,
    isConstraintTupleTyCon,
    collectForAllTypes,
    splitFunctionType,
    headTyCon,
    metaOccursIn,
    collectTypeApplications,
    canonicalApplications,
    implicitParamClassPred,
    classPredOrImplicitParam,
    normalizeImplicitParamPred,
    isImplicitParamClass,
  )
where

import Aihc.Resolve (Entity (..), GlobalName (..), LocalId (..), PackageId (..), ResolutionNamespace (..))
import Control.DeepSeq (NFData (..))
import Control.Monad (foldM, zipWithM)
import Data.Functor.Identity (Identity (..))
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Internal qualified as MapInternal
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Any (..))
import Data.Set (Set)
import Data.Set qualified as Set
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

pattern TyCon :: Text -> Int -> TyCon
pattern TyCon {tyConName, tyConArity} <- TyConInternal (GlobalName tyConName _ _ _) tyConArity _ _ _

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

-- | Apply a type to an argument.
--
-- A partial application retains its invisible kind arguments.
-- A saturated application uses its visible arguments to determine these kinds.
-- A saturated arrow becomes the function type.
--
-- A constructor whose visible arguments do not give all its kinds (see
-- 'tyConKeepsKindArguments') keeps its kind arguments in each application,
-- as @Any \@(k -> Type) a@, the default of an ambiguous @g a@.
mkAppTy :: TcType -> TcType -> TcType
mkAppTy function argument
  -- The arguments determine the kinds once they saturate the constructor.
  | (TcKindedTyCon tyCon _, arguments) <- collectTypeApplications function,
    not (tyConKeepsKindArguments tyCon) =
      if length arguments + 1 >= tyConArity tyCon
        then TcTyCon tyCon (arguments <> [argument])
        else -- A partial application must retain its invisible kind arguments.
          TcAppTy function argument
  | otherwise =
      case function of
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments (arguments <> [argument])
        TcAppTy TcArrowTy domain -> TcFunTy domain argument
        -- A type abstraction takes its kind argument. See 'typeAbstraction'.
        TcForAllTy binder body -> applySubst (Map.singleton (tvUnique binder) argument) body
        _ -> TcAppTy function argument

-- | Whether the visible arguments of a saturated application do not give
-- all kind arguments of a kind scheme: a variable of the scheme is in the
-- result kind only. Examples are @Any :: forall k. k@, @TypeError ::
-- forall b. ErrorMessage -> b@, and a data family @Tok :: Symbol -> k@. An
-- application of such a constructor must keep its kind arguments.
hasResultOnlyKindVariable :: TypeScheme -> Int -> Bool
hasResultOnlyKindVariable scheme@(ForAll variables _ kind) arity =
  any (\variable -> not (any (typeMentionsTyVar variable) formals)) (filter (`notElem` dependent) variables)
  where
    -- A visible argument gives a visible dependent binder.
    dependent = map snd (visibleDependentBinders scheme)
    formals = take arity (formalKinds kind)
    formalKinds (KFun formal result) = formal : formalKinds result
    formalKinds _ = []

-- | Whether a kind scheme quantifies a kind variable that is not a visible
-- dependent binder. A visible argument gives a visible dependent binder.
hasInvisibleKindVariable :: TypeScheme -> Bool
hasInvisibleKindVariable scheme@(ForAll variables _ _) =
  any (`notElem` map snd (visibleDependentBinders scheme)) variables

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
sameObject :: a -> a -> Bool
sameObject left right = isTrue# (reallyUnsafePtrEquality# left right)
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

-- | A scheme without its predicate depths. As a constructor, it makes a
-- scheme where each depth is zero.
--
-- Use 'NestedScheme' in a @do@ bind of a monad without 'MonadFail'.
-- GHC 9.10 ignores the @COMPLETE@ pragma there and needs 'MonadFail'.
pattern Scheme :: [TyVarId] -> [TyVarId] -> [Pred] -> TcType -> TypeScheme
pattern Scheme inferred specified predicates body <- NestedScheme _ inferred specified predicates body
  where
    Scheme inferred specified predicates body = NestedScheme [] inferred specified predicates body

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

-- | Every binder of a scheme, inferred first. This is how a scheme is
-- read; building one names the two kinds of binder apart.
pattern ForAll :: [TyVarId] -> [Pred] -> TcType -> TypeScheme
pattern ForAll tyVars predicates body <- (schemeBinders -> (tyVars, predicates, body))

{-# COMPLETE ForAll #-}

schemeBinders :: TypeScheme -> ([TyVarId], [Pred], TcType)
schemeBinders (Scheme inferred specified predicates body) = (inferred <> specified, predicates, body)

-- | A scheme whose binders the source all wrote.
specifiedScheme :: [TyVarId] -> [Pred] -> TcType -> TypeScheme
specifiedScheme = Scheme []

-- | Rebuild a scheme part by part, keeping which binders are inferred.
traverseScheme :: (Applicative f) => (TyVarId -> f TyVarId) -> (Pred -> f Pred) -> (TcType -> f TcType) -> TypeScheme -> f TypeScheme
traverseScheme onTyVar onPred onBody (NestedScheme depths inferred specified predicates body) =
  NestedScheme depths <$> traverse onTyVar inferred <*> traverse onTyVar specified <*> traverse onPred predicates <*> onBody body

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

-- | Whether a type is a polytype: a leading quantifier or context. A
-- meta-variable never stands for a polytype, so an argument of such a
-- type is checked against it rather than inferred. A quantifier nested
-- under an arrow or a constructor does not make a type a polytype.
isPolyType :: TcType -> Bool
isPolyType TcForAllTy {} = True
isPolyType TcQualTy {} = True
isPolyType _ = False

-- | The body of a type scheme. This helper does not allocate skolem variables.
typeSchemeBody :: TypeScheme -> TcType
typeSchemeBody (ForAll _ _ body) = body

-- | The mark of a visible dependent binder in a kind scheme. The kind
-- @forall (a :: Type) -> TYPE (Rep a)@ has the scheme @forall (a :: Type).
-- Type -> TYPE (Rep a)@ and this mark for the argument position 0 and the
-- binder @a@. An application then gives the binder the visible argument of
-- that position, and not a type that the kinds of the arguments give.
--
-- The mark is a predicate of the scheme. A kind scheme has no other
-- predicate. Thus each operation that renames the binders of a scheme
-- keeps the mark correct, and an interface keeps it without a new field.
-- Read the marks only with 'visibleDependentBinders'.
visibleDependentPred :: Int -> TyVarId -> Pred
visibleDependentPred position binder =
  EqPred (TcTyVar binder) (TcTyLit (TyLitNat (fromIntegral position)))

-- | Whether a predicate of a kind scheme is a mark of
-- 'visibleDependentPred'.
isVisibleDependentPred :: Pred -> Bool
isVisibleDependentPred predicate =
  case predicate of
    EqPred (TcTyVar _) (TcTyLit (TyLitNat _)) -> True
    _ -> False

-- | The visible dependent binders of a kind scheme, each with the
-- position of the visible argument that gives it.
--
-- The result has the variables of the scheme, not the variables of the
-- marks. The kind of a variable in a mark can be older. In @data P k (a ::
-- k)@, the group infers the kind of @k@ after the mark exists. A search for
-- the variable of the mark in the scheme would then find nothing.
visibleDependentBinders :: TypeScheme -> [(Int, TyVarId)]
visibleDependentBinders (ForAll variables predicates _) =
  [ (fromIntegral position, fromMaybe binder (List.find ((== tvUnique binder) . tvUnique) variables))
  | EqPred (TcTyVar binder) (TcTyLit (TyLitNat position)) <- predicates
  ]

-- | The mark of a kind variable that a nested @forall@ of a kind binds. The
-- kind @forall ka. ka -> forall kb. kb -> Type@ has the scheme @forall ka
-- kb. ka -> kb -> Type@ and this mark for the position 1 and the variable
-- @kb@. The position is the number of the visible arguments before the
-- @forall@. The type constructor then takes the kind argument after these
-- visible arguments, and a partial application to them has the kind
-- @forall kb. kb -> Type@.
--
-- As the mark of 'visibleDependentPred', it is a predicate of the scheme.
-- The two sides are in the opposite order.
nestedKindPred :: Int -> TyVarId -> Pred
nestedKindPred position binder =
  EqPred (TcTyLit (TyLitNat (fromIntegral position))) (TcTyVar binder)

-- | The kind variables of a kind scheme that nested foralls bind, each
-- with its position. See 'nestedKindPred'.
nestedKindBinders :: TypeScheme -> [(Int, TyVarId)]
nestedKindBinders (ForAll _ predicates _) =
  [(fromIntegral position, binder) | EqPred (TcTyLit (TyLitNat position)) (TcTyVar binder) <- predicates]

-- | Whether a predicate of a kind scheme is a mark of
-- 'visibleDependentPred' or of 'nestedKindPred'.
isKindSchemePred :: Pred -> Bool
isKindSchemePred predicate =
  case predicate of
    EqPred (TcTyLit (TyLitNat _)) (TcTyVar _) -> True
    _ -> isVisibleDependentPred predicate

-- | Abstract a type over the last kind arguments that it takes. The result
-- has a @forall@ kind. For @HetEqual :: forall ka. ka -> forall kb. kb ->
-- Type@, the type @HetEqual \@ka a :: forall kb. kb -> Type@ is the
-- 'TcForAllTy' @forall kb. HetEqual \@ka \@kb a@. The body of such a
-- 'TcForAllTy' does not have a kind of values or constraints, thus it is
-- not a polytype (see 'typeAbstractionKind'). 'mkAppTy' applies it to a
-- kind argument.
--
-- A visible argument can come between two kind arguments. For @Push ::
-- (forall j k. j -> k -> Type) -> forall j. j -> forall k. k -> Type@, the
-- type @Push p :: forall j. j -> forall k. k -> Type@ is the abstraction
-- @forall j. forall (a :: j). forall k. Push \@j \@k p a@. The variable
-- @a@ stands for a visible argument, thus it gives an arrow in the kind.
--
-- There are no type-level functions. Thus the variables must be the last
-- arguments of the type, in order, and no other part of the type can name
-- them. A variable applied to its kind arguments, as @w \@k@, becomes @w@.
typeAbstraction :: KindLookup -> [TyVarId] -> TcType -> Maybe TcType
typeAbstraction lookupKind binders ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments
      | Just ordered <- orderedArguments lookupKind tyCon kindArguments arguments,
        (first, final) <- splitAt (length ordered - length binders) (map (either snd id) ordered),
        length final == length binders,
        and (zipWith isBinder binders final),
        closed first ->
          Just (foldr TcForAllTy ty binders)
    _ -> stripApplications (reverse binders) ty
  where
    isBinder binder argument =
      case argument of
        TcTyVar variable -> sameTyVar variable binder
        _ -> False
    closed types = not (or [typeMentionsTyVar binder part | binder <- binders, part <- types])
    stripApplications remaining function =
      case (remaining, function) of
        ([], _) | closed [function] -> Just function
        (binder : rest, TcAppTy inner argument) | isBinder binder argument -> stripApplications rest inner
        _ -> Nothing

-- | Split the last argument from an application of a type constructor when
-- that argument is a kind argument. The type @HetEqual \@ka \@kb a@ gives
-- @kb@, and @HetEqual \@ka a@ as a type abstraction over the variable that
-- the caller gives.
--
-- A type abstraction already has its last arguments as binders. The split
-- gives the kind argument before them. With @T :: forall j k. j -> k ->
-- Type@, the type @forall k. T \@j \@k@ gives @j@ and an abstraction over
-- two variables. The argument before the binders can also be a visible
-- argument: the type @forall k. Push \@j \@k p a@ gives @a@. The kinds of
-- the binders then name the new variable in place of the kind argument.
splitKindArgument :: KindLookup -> TcType -> Maybe (TyVarId -> TcType, TcType)
splitKindArgument lookupKind = go []
  where
    go binders ty =
      case ty of
        TcForAllTy binder body -> go (binder : binders) body
        TcTyConApp tyCon kindArguments arguments
          | Just ordered <- orderedArguments lookupKind tyCon kindArguments arguments,
            (first@(_ : _), final) <- splitAt (length ordered - length binders) ordered,
            and (zipWith isBinder (reverse binders) (map (either snd id) final)) ->
              case last first of
                Left (index, kindArgument) ->
                  Just (\binder -> abstract tyCon (binder : reverse binders) (replaceAt index (TcTyVar binder) kindArguments) arguments, kindArgument)
                Right argument
                  | null binders -> Nothing
                  | otherwise ->
                      -- The visible arguments come in order, thus the count
                      -- of them gives the index of the last one.
                      let index = length [() | Right _ <- first] - 1
                       in Just (\binder -> abstract tyCon (binder : reverse binders) kindArguments (replaceAt index (TcTyVar binder) arguments), argument)
        _ -> Nothing
    replaceAt index new items = take index items <> [new] <> drop (index + 1) items
    -- The kind scheme gives the kind of each binder. A binder of a visible
    -- argument has the formal kind of its position.
    abstract tyCon binders kindArguments arguments =
      foldr TcForAllTy (applySubst renamed (TcTyConApp tyCon kindArguments arguments)) rekinded
      where
        (renamed, rekinded) = List.mapAccumL rekind Map.empty binders
        rekind known binder =
          let rekindedBinder = setTyVarKind (applySubst known (Map.findWithDefault (tvKind binder) (tvUnique binder) kinds)) binder
           in (Map.insert (tvUnique binder) (TcTyVar rekindedBinder) known, rekindedBinder)
        kinds =
          case lookupKind (tyConKey tyCon) of
            Just (ForAll variables _ body) ->
              let instantiate = applySubst (Map.fromList (zip (map tvUnique variables) kindArguments))
               in Map.fromList
                    ( [(tvUnique variable, instantiate (tvKind formal)) | (formal, TcTyVar variable) <- zip variables kindArguments]
                        <> [(tvUnique variable, instantiate formal) | (formal, TcTyVar variable) <- zip (formalKinds body) arguments]
                    )
            Nothing -> Map.empty
    formalKinds kind =
      case kind of
        TcFunTy formal result -> formal : formalKinds result
        _ -> []
    isBinder binder argument =
      case argument of
        TcTyVar variable -> sameTyVar variable binder
        _ -> False

-- | The arguments of an application of a type constructor in the order of
-- 'kindTelescope'. A 'Left' is a kind argument with its index. The result
-- is 'Nothing' when no nested @forall@ and no bare constructor can put a
-- kind argument at the end.
orderedArguments :: KindLookup -> TyCon -> [TcType] -> [TcType] -> Maybe [Either (Int, TcType) TcType]
orderedArguments lookupKind tyCon kindArguments arguments = do
  scheme@(ForAll variables _ _) <- if null kindArguments then Nothing else lookupKind (tyConKey tyCon)
  if length variables == length kindArguments && (null arguments || not (null (nestedKindBinders scheme)))
    then do
      let byVariable = Map.fromList (zip (map tvUnique variables) (zip [0 ..] kindArguments))
      sequence (telescopeArguments scheme (length arguments) (\variable -> Left <$> Map.lookup (tvUnique variable) byVariable) (map (Just . Right) arguments))
    else Nothing

-- | The kind of a 'TcForAllTy' with this binder, this body, and this kind
-- of the body. A polytype has the kind of its body. A type abstraction has
-- a @forall@ kind when the binder stands for a kind argument, and a
-- function kind when it stands for a visible argument. See
-- 'typeAbstraction'.
typeAbstractionKind :: TyVarId -> TcType -> TcType -> TcType
typeAbstractionKind binder body bodyKind
  | not isAbstraction = bodyKind
  | isVisible body && not (typeMentionsTyVar binder bodyKind) = TcFunTy (tvKind binder) bodyKind
  | otherwise = TcForAllTy binder bodyKind
  where
    isAbstraction =
      isAbstractionKind bodyKind || case bodyKind of
        TcTyVar variable -> sameTyVar variable binder
        _ -> False
    isVisible ty =
      case ty of
        TcForAllTy _ inner -> isVisible inner
        TcTyConApp _ _ arguments -> or [sameTyVar variable binder | TcTyVar variable <- arguments]
        _ -> False

-- | Whether a kind is the kind of a type that takes an argument. A
-- 'TcForAllTy' of such a kind is a type abstraction, not a polytype.
isAbstractionKind :: TcType -> Bool
isAbstractionKind kind =
  case kind of
    TcFunTy {} -> True
    TcForAllTy {} -> True
    _ -> False

-- | A parameter of a type constructor in System FC: a kind variable of the
-- kind scheme, or the visible argument at a position.
data TelescopeParam
  = TelescopeKind TyVarId
  | TelescopeVisible Int

-- | The parameters of a type constructor in the order of System FC. In
-- System FC, the parameters are one telescope: the kind of a parameter can
-- name only the parameters before it.
--
-- A kind variable comes directly after the last visible dependent binder
-- that its kind names. Thus @forall (n :: Name) -> forall (ks :: Params n).
-- Proxy ks -> Type@ gives @n@, then @ks@, then the visible argument at
-- position 1. A kind variable whose kind names no visible dependent binder
-- comes before all visible arguments. A nested @forall@ of the kind puts its
-- variables later (see 'nestedKindPred'). The list stops after the last kind
-- variable and the last visible dependent binder. The visible arguments
-- after the list follow in order.
kindTelescope :: TypeScheme -> [TelescopeParam]
kindTelescope scheme@(ForAll variables _ _) =
  map TelescopeKind (inSlot 0)
    <> concat [TelescopeVisible position : map TelescopeKind (inSlot (position + 1)) | position <- [0 .. visibleCount - 1]]
  where
    dependent = Map.fromList [(tvUnique binder, position) | (position, binder) <- visibleDependentBinders scheme]
    kindVariables = filter (\variable -> not (Map.member (tvUnique variable) dependent)) variables
    -- The slot of a kind variable is the number of visible arguments
    -- before it. The scheme gives each variable after the variables that
    -- its kind names.
    slots = foldl addSlot Map.empty kindVariables
    addSlot found variable =
      Map.insert
        (tvUnique variable)
        (maximum (Map.findWithDefault 0 (tvUnique variable) nested : [slotOf found other | other <- Map.elems dependentBinders <> kindVariables, tvUnique other /= tvUnique variable, typeMentionsTyVar other (tvKind variable)]))
        found
    nested = Map.fromList [(tvUnique binder, position) | (position, binder) <- nestedKindBinders scheme]
    dependentBinders = Map.fromList [(tvUnique binder, binder) | (_, binder) <- visibleDependentBinders scheme]
    slotOf found other =
      case Map.lookup (tvUnique other) dependent of
        Just position -> position + 1
        Nothing -> Map.findWithDefault 0 (tvUnique other) found
    visibleCount = maximum (0 : Map.elems slots <> [position + 1 | position <- Map.elems dependent])
    inSlot slot = [variable | variable <- kindVariables, Map.lookup (tvUnique variable) slots == Just slot]

-- | The arguments of an application of a type constructor, in the order of
-- 'kindTelescope'. The function gives the argument of a kind variable. The
-- list gives the visible arguments. The count tells how many first visible
-- positions the application covers. It is more than the number of visible
-- arguments when an argument comes separately, as in an application
-- coercion.
--
-- A visible dependent binder after the covered positions is a kind
-- argument, as the @s@ of a bare @Sigma :: forall s -> (s ~> Type) ->
-- Type@. The arguments stop at the first other position that the
-- application does not cover.
telescopeArguments :: TypeScheme -> Int -> (TyVarId -> a) -> [a] -> [a]
telescopeArguments scheme covered kindArgument visible =
  go (kindTelescope scheme)
  where
    dependent = Map.fromList (visibleDependentBinders scheme)
    given = length visible
    go params =
      case params of
        [] -> drop (length [() | TelescopeVisible _ <- kindTelescope scheme]) visible
        TelescopeKind variable : rest -> kindArgument variable : go rest
        TelescopeVisible position : rest
          | position < given -> (visible !! position) : go rest
          | position < covered -> []
          | Just binder <- Map.lookup position dependent -> kindArgument binder : go rest
          | otherwise -> []

-- | The binders that the visible argument of a position gives, each with
-- that argument.
visibleDependentSubst :: TypeScheme -> Int -> TcType -> Map Unique TcType
visibleDependentSubst scheme position argument =
  Map.fromList
    [ (tvUnique binder, argument)
    | (binderPosition, binder) <- visibleDependentBinders scheme,
      binderPosition == position
    ]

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

-- | Whether a predicate is an equality. Only a given equality can prove that
-- two types that do not unify are equal.
isEqualityPred :: Pred -> Bool
isEqualityPred predicate =
  case predicate of
    EqPred {} -> True
    _ -> False

-- | Whether a given is an equality that proves something. An equality of a
-- type with itself gives no equality.
isNontrivialEqualityPred :: Pred -> Bool
isNontrivialEqualityPred predicate =
  case predicate of
    EqPred left right -> left /= right
    _ -> False

-- | A class constraint with its visible arguments. The pattern matches each
-- list of kind arguments. The expression builds a constraint with no kind
-- arguments. A walk that builds a constraint again from its parts uses
-- 'ClassPredApp', so that it keeps the kind arguments.
pattern ClassPred :: TyCon -> [TcType] -> Pred
pattern ClassPred tyCon arguments <- ClassPredApp tyCon _ arguments
  where
    ClassPred tyCon arguments = ClassPredApp tyCon [] arguments

{-# COMPLETE ClassPred, EqPred, QuantifiedPred, IParamPred, IrredPred #-}

instance NFData Pred where
  rnf predicate = case predicate of
    ClassPredApp _ kindArguments arguments -> rnf kindArguments `seq` rnf arguments
    EqPred left right -> rnf left `seq` rnf right
    QuantifiedPred variables antecedents consequent ->
      rnf variables `seq` rnf antecedents `seq` rnf consequent
    IParamPred _ payload -> rnf payload
    IrredPred constraint -> rnf constraint

-- | The predicates of a constraint-kinded type. A constraint tuple, as a
-- constraint synonym such as @type C a = (Eq a, Show a)@ expands to,
-- gives the predicates of its components, and the empty constraint tuple
-- @()@ gives none. A quantified constraint gives one predicate for each
-- component of its conclusion: @forall a. C a => (D a, E a)@ gives two,
-- and a quantified constraint with the conclusion @()@ is always true and
-- gives none. Any other constraint gives one predicate.
constraintTypeToPreds :: TcKinds -> TcType -> Maybe [Pred]
constraintTypeToPreds kinds ty =
  case ty of
    TcTyCon tyCon components
      | isConstraintTupleTyCon kinds tyCon ->
          concat <$> mapM (constraintTypeToPreds kinds) components
    _ -> case collectForAllTypes ty of
      (variables, TcQualTy antecedents consequentType) -> quantified variables antecedents consequentType
      (variables@(_ : _), body) -> quantified variables [] body
      ([], _) -> pure <$> atomicConstraintTypeToPred kinds ty
  where
    quantified variables antecedents consequentType =
      map (QuantifiedPred variables antecedents)
        <$> mapM (atomicConstraintTypeToPred kinds) (flattenConstraintType kinds consequentType)

-- | The components of a constraint-kinded type: those of a constraint
-- tuple, recursively, and none for the empty constraint tuple.
flattenConstraintType :: TcKinds -> TcType -> [TcType]
flattenConstraintType kinds ty =
  case ty of
    TcTyCon tyCon components
      | isConstraintTupleTyCon kinds tyCon ->
          concatMap (flattenConstraintType kinds) components
    _ -> [ty]

-- | Whether a type constructor is a constraint tuple of its arity.
isConstraintTupleTyCon :: TcKinds -> TyCon -> Bool
isConstraintTupleTyCon kinds tyCon =
  tyCon == kindsConstraintTupleTyCon kinds (tyConArity tyCon)

-- | Convert a constraint-kinded type to a predicate.
constraintTypeToPred :: TcKinds -> TcType -> Maybe Pred
constraintTypeToPred kinds ty =
  case collectForAllTypes ty of
    (variables, TcQualTy antecedents consequentType) -> do
      consequent <- atomicConstraintTypeToPred kinds consequentType
      pure (QuantifiedPred variables antecedents consequent)
    (variables@(_ : _), body) -> QuantifiedPred variables [] <$> atomicConstraintTypeToPred kinds body
    ([], body) -> atomicConstraintTypeToPred kinds body

atomicConstraintTypeToPred :: TcKinds -> TcType -> Maybe Pred
atomicConstraintTypeToPred kinds ty =
  case collectTypeApplications ty of
    (TcTyCon tyCon headArgs, arguments)
      | isEqualityTyCon kinds tyCon,
        [left, right] <- headArgs <> arguments ->
          Just (EqPred left right)
    (TcTyCon tyCon headArgs, arguments) ->
      Just (classPredOrImplicitParam kinds tyCon (headArgs <> arguments))
    (TcTyVar {}, _) -> Just (IrredPred ty)
    _ -> Nothing

-- | Whether a type has an outer quantifier or an outer context.
isSigmaType :: TcType -> Bool
isSigmaType ty =
  case ty of
    TcForAllTy {} -> True
    TcQualTy {} -> True
    _ -> False

-- | Whether a type constructor is the nominal equality constraint @~@.
--
-- A source module may declare a class of that name -- @class a ~ b@ is
-- accepted with TypeOperators -- and such a class imposes no equality, so
-- this compares identities rather than names.
isEqualityTyCon :: TcKinds -> TyCon -> Bool
isEqualityTyCon kinds tyCon =
  tyCon == kindsEqualityTyCon kinds
    || tyCon == mkTyConWithOrigin (tyConPackageId equality) (tyConModuleName equality) "~~" 2
  where
    equality = kindsEqualityTyCon kinds

-- | The implicit parameter that a class constraint is, if it is one.
--
-- The implicit parameter @?x :: a@ and the class constraint @IP "x" a@
-- are the same constraint, as in GHC. The type checker keeps each one with
-- a known name as 'IParamPred', so that both find the same bindings. An
-- @IP n a@ with a name that is not a literal stays a class constraint.
implicitParamClassPred :: TcKinds -> TyCon -> [TcType] -> Maybe Pred
implicitParamClassPred kinds tyCon arguments
  | tyCon == kindsImplicitParamClass kinds,
    [TcTyLit (TyLitSymbol name), payload] <- arguments =
      Just (IParamPred ("?" <> name) payload)
  | otherwise = Nothing

-- | A class constraint, or the implicit parameter that it is.
classPredOrImplicitParam :: TcKinds -> TyCon -> [TcType] -> Pred
classPredOrImplicitParam kinds tyCon arguments =
  fromMaybe (ClassPred tyCon arguments) (implicitParamClassPred kinds tyCon arguments)

-- | Normalize a class constraint that is an implicit parameter to
-- 'IParamPred'. Other predicates do not change.
normalizeImplicitParamPred :: TcKinds -> Pred -> Pred
normalizeImplicitParamPred kinds predicate =
  case predicate of
    ClassPred tyCon arguments -> classPredOrImplicitParam kinds tyCon arguments
    _ -> predicate

-- | Whether a type constructor is the class @IP@ of implicit parameters.
isImplicitParamClass :: TcKinds -> TyCon -> Bool
isImplicitParamClass kinds tyCon = tyCon == kindsImplicitParamClass kinds

-- | The outer quantified variables of a type, and the type below them.
collectForAllTypes :: TcType -> ([TyVarId], TcType)
collectForAllTypes (TcForAllTy variable body) =
  let (variables, result) = collectForAllTypes body
   in (variable : variables, result)
collectForAllTypes ty = ([], ty)

-- | The argument types and the result type of a function type. The outer
-- quantifiers are not in the result.
splitFunctionType :: TcType -> ([TcType], TcType)
splitFunctionType ty =
  case ty of
    TcForAllTy _ body -> splitFunctionType body
    TcFunTy argument result ->
      let (arguments, finalResult) = splitFunctionType result
       in (argument : arguments, finalResult)
    _ -> ([], ty)

-- | The type constructor at the head of a type, if the type has one.
headTyCon :: TcType -> Maybe TyCon
headTyCon ty =
  case ty of
    TcTyCon tyCon _ -> Just tyCon
    TcKindedTyCon tyCon _ -> Just tyCon
    TcAppTy function _ -> headTyCon function
    _ -> Nothing

-- | Occurs check: does meta-variable u appear in the type?
metaOccursIn :: Unique -> TcType -> Bool
metaOccursIn u = go
  where
    go (TcMetaTv u') = u == u'
    go TcArrowTy = False
    go (TcTyLit _) = False
    go (TcTyVar _) = False
    go (TcKindedTyCon _ kindArgs) = any go kindArgs
    go (TcTyConApp _ kindArgs args) = any go kindArgs || any go args
    go (TcFunTy a b) = go a || go b
    go (TcForAllTy _ body) = go body
    go (TcQualTy preds body) = any goPred preds || go body
    go (TcAppTy f a) = go f || go a

    goPred (ClassPredApp _ classKindArguments args) = any go (classKindArguments <> args)
    goPred (EqPred a b) = go a || go b
    goPred (IParamPred _ payload) = go payload
    goPred (IrredPred constraint) = go constraint
    goPred (QuantifiedPred variables antecedents consequent) =
      any (go . tvKind) variables || any goPred antecedents || goPred consequent

collectTypeApplications :: TcType -> (TcType, [TcType])
collectTypeApplications ty =
  case ty of
    TcAppTy function argument ->
      let (headType, arguments) = collectTypeApplications function
       in (headType, arguments <> [argument])
    _ -> (ty, [])

-- | One spelling of a type. A poly-kinded constructor that a use site
-- applied to its kinds heads an application spine (@Product \@k f g@), and
-- another use can write the same type as a constructor application without
-- its kinds (@Product f g@). Both become the constructor application. The
-- kind arguments stay, because the arguments do not always give them.
-- Compare the results with 'samePred' or 'sameType'.
canonicalApplications :: TcType -> TcType
canonicalApplications ty =
  case ty of
    TcAppTy function argument
      | (TcKindedTyCon tyCon kindArguments, arguments@(_ : _)) <- collectTypeApplications ty,
        not (tyConKeepsKindArguments tyCon) ->
          TcTyConApp tyCon (map canonicalApplications kindArguments) (map canonicalApplications arguments)
      | otherwise -> spine function argument
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon (map canonicalApplications kindArguments) (map canonicalApplications arguments)
    TcFunTy argument result -> TcFunTy (canonicalApplications argument) (canonicalApplications result)
    _ -> ty
  where
    -- The head of this application gives nothing, thus the walk does not
    -- find it again for each function part.
    spine function argument = TcAppTy (spinePart function) (canonicalApplications argument)
    spinePart function =
      case function of
        TcAppTy inner argument -> spine inner argument
        _ -> canonicalApplications function

-- | The kind vocabulary, resolved to the module that declares it.
--
-- The type checker knows the names GHC gives these constructors --
-- @TYPE@, @Constraint@, @BoxedRep@, @IntRep@ and the rest -- but not the
-- package or module that declares them, and it must not guess: a kind it
-- built and a kind it resolved from an interface have to be the same
-- type. 'Aihc.Tc.Wiring.mkTcKinds' builds this table from the compiler's
-- wiring, and every kind below is built from it.
data TcKinds = TcKinds
  { -- | A kind constructor of one name and arity, such as @TYPE@.
    kindsTyCon :: Text -> Int -> TyCon,
    -- | A promoted constructor of the kind vocabulary of one name and
    -- arity, such as @BoxedRep@, @Lifted@ or @IntRep@.
    kindsDataCon :: Text -> Int -> TyCon,
    -- | The nominal equality constraint @~@.
    kindsEqualityTyCon :: TyCon,
    -- | The class @IP@ of implicit parameters; see 'implicitParamClassPred'.
    kindsImplicitParamClass :: TyCon,
    -- | The constraint tuple of one arity; see 'constraintTypeToPreds'.
    kindsConstraintTupleTyCon :: Int -> TyCon,
    -- | The boxed tuple type of one arity, such as @Tuple2@ for @(a, b)@.
    kindsBoxedTupleTyCon :: Int -> TyCon,
    -- | The type constructor that 'TcArrowTy' denotes. Nothing inside the
    -- type checker needs it -- an arrow is recognised by its form -- but a
    -- partially applied arrow that leaves for the desugarer has to be
    -- named there like any other type constructor.
    kindsArrowTyCon :: TyCon,
    -- | The list type constructor, and the declaration that defines it.
    kindsListTyCon :: TyCon,
    kindsListDeclaration :: TyCon,
    -- | The promoted list constructors that a @TupleRep@ or @SumRep@ kind
    -- lists its fields with.
    kindsNilDataCon :: TyCon,
    kindsConsDataCon :: TyCon,
    -- | The kind of each sort of type-level literal: @Natural@, @Symbol@
    -- and @Char@.
    kindsNaturalTyCon :: TyCon,
    kindsSymbolTyCon :: TyCon,
    kindsCharTyCon :: TyCon,
    -- | The common kinds. Each is one object that all uses share. Thus a
    -- use allocates nothing, and a comparison of two uses compares two
    -- pointers. 'Aihc.Tc.Wiring.mkTcKinds' makes them from the names above.
    kindsLiftedRep :: TcType,
    kindsTypeKind :: TcType,
    kindsConstraintKind :: TcType,
    kindsRuntimeRepKind :: TcType,
    -- | The constructors that almost all kinds have. The wiring names data
    -- types, so none of them is a synonym. See 'isPlainKindTyCon'.
    kindsTYPETyCon :: TyCon,
    kindsConstraintTyCon :: TyCon,
    kindsRuntimeRepTyCon :: TyCon
  }

-- | Whether a constructor is one of the common kind constructors, which are
-- not synonyms and not families. A 'False' tells nothing. The test is
-- much cheaper than a lookup of the constructor.
isPlainKindTyCon :: TcKinds -> TyCon -> Bool
isPlainKindTyCon kinds tyCon =
  tyCon == kindsTYPETyCon kinds || tyCon == kindsRuntimeRepTyCon kinds || tyCon == kindsConstraintTyCon kinds || tyCon == kindsSymbolTyCon kinds

-- | The kind of a type-level literal, which its sort alone decides.
tyLitKind :: TcKinds -> TyLit -> TcType
tyLitKind kinds literal = TcTyCon (tyLitKindTyCon kinds literal) []

-- | The type constructor that is the kind of a type-level literal.
tyLitKindTyCon :: TcKinds -> TyLit -> TyCon
tyLitKindTyCon kinds literal =
  case literal of
    TyLitNat {} -> kindsNaturalTyCon kinds
    TyLitSymbol {} -> kindsSymbolTyCon kinds
    TyLitChar {} -> kindsCharTyCon kinds

-- | The tables are functions, so a table shows as its name alone, as
-- 'Aihc.Tc.Wiring.TcWiring' does.
instance Show TcKinds where
  show _ = "TcKinds"

-- | The kind of ordinary lifted types, @TYPE (BoxedRep Lifted)@.
typeKind :: TcKinds -> TcType
typeKind = kindsTypeKind

-- | The kind of constraints.
constraintKind :: TcKinds -> TcType
constraintKind = kindsConstraintKind

-- | The kind of runtime representations.
runtimeRepKind :: TcKinds -> TcType
runtimeRepKind = kindsRuntimeRepKind

-- | The kind of types of one runtime representation.
mkTYPEKind :: TcKinds -> TcType -> TcType
mkTYPEKind kinds representation =
  TcTyCon (kindsTyCon kinds "TYPE" 1) [representation]

nullaryRep :: TcKinds -> Text -> TcType
nullaryRep kinds name = TcTyCon (kindsDataCon kinds name 0) []

-- | The lifted runtime representation, @BoxedRep Lifted@.
liftedRep :: TcKinds -> TcType
liftedRep = kindsLiftedRep

intRep, int8Rep, int16Rep, int32Rep, int64Rep :: TcKinds -> TcType
wordRep, word8Rep, word16Rep, word32Rep, word64Rep, floatRep, doubleRep, addrRep :: TcKinds -> TcType
intRep kinds = nullaryRep kinds "IntRep"
int8Rep kinds = nullaryRep kinds "Int8Rep"
int16Rep kinds = nullaryRep kinds "Int16Rep"
int32Rep kinds = nullaryRep kinds "Int32Rep"
int64Rep kinds = nullaryRep kinds "Int64Rep"

wordRep kinds = nullaryRep kinds "WordRep"

word8Rep kinds = nullaryRep kinds "Word8Rep"

word16Rep kinds = nullaryRep kinds "Word16Rep"

word32Rep kinds = nullaryRep kinds "Word32Rep"

word64Rep kinds = nullaryRep kinds "Word64Rep"

floatRep kinds = nullaryRep kinds "FloatRep"

doubleRep kinds = nullaryRep kinds "DoubleRep"

addrRep kinds = nullaryRep kinds "AddrRep"

-- | The runtime representation of an unboxed tuple of these fields.
tupleRep :: TcKinds -> [TcType] -> TcType
tupleRep kinds fields =
  TcTyCon (kindsDataCon kinds "TupleRep" 1) [dataConstructorList kinds fields]

-- | The runtime representation of an unboxed sum of these fields.
sumRep :: TcKinds -> [TcType] -> TcType
sumRep kinds fields =
  TcTyCon (kindsDataCon kinds "SumRep" 1) [dataConstructorList kinds fields]

dataConstructorList :: TcKinds -> [TcType] -> TcType
dataConstructorList kinds = foldr cons nil
  where
    nil = TcTyCon (kindsNilDataCon kinds) []
    cons field rest = TcTyCon (kindsConsDataCon kinds) [field, rest]

-- | The kind of the right-hand side of a type family equation, when the
-- variables of the equation alone give that kind. Then the right-hand side
-- also gives the result kind of the left-hand side. For example, in
-- @Fst (x, y) = x@ of @Fst :: forall k k'. k -> k'@, the kind of @x@
-- gives @k'@ the value 'Type'. The type checker and the desugarer both use
-- this function, so they agree on the kind arguments of the left-hand side.
familyEquationRightKind :: TcKinds -> TcKindEnv -> [TyVarId] -> TcType -> Maybe TcType
familyEquationRightKind kinds kindEnv = familyEquationRightKindWith kinds (`Map.lookup` kindEnv)

-- | 'familyEquationRightKind' with a function that gives the kind scheme
-- of a type constructor.
familyEquationRightKindWith :: TcKinds -> KindLookup -> [TyVarId] -> TcType -> Maybe TcType
familyEquationRightKindWith kinds lookupKind variables right =
  case typeKindWith kinds lookupKind right of
    Right kind | closed kind -> Just kind
    _ -> Nothing
  where
    bound = map tvUnique variables
    closed ty =
      case ty of
        TcTyVar tyVar -> tvUnique tyVar `elem` bound
        TcMetaTv {} -> False
        TcArrowTy -> True
        TcTyLit {} -> True
        TcKindedTyCon _ kindArguments -> all closed kindArguments
        TcTyConApp _ kindArguments arguments -> all closed kindArguments && all closed arguments
        TcFunTy argument result -> closed argument && closed result
        TcAppTy function argument -> closed function && closed argument
        TcForAllTy {} -> False
        TcQualTy {} -> False

-- | Get a type kind from the complete type-constructor identity table.
typeKindInEnv :: TcKinds -> TcKindEnv -> TcType -> Either String TcType
typeKindInEnv kinds kindEnv = typeKindWith kinds (`Map.lookup` kindEnv)

-- | 'typeKindInEnv' with a function that gives the kind scheme of a type
-- constructor.
typeKindWith :: TcKinds -> KindLookup -> TcType -> Either String TcType
typeKindWith kinds lookupKind = go
  where
    go rawType =
      case rawType of
        TcTyVar tyVar -> Right (tvKind tyVar)
        TcMetaTv {} -> Left "type still has a meta variable"
        -- The kind arguments give the kind of the constructor, and the
        -- visible arguments apply it.
        TcTyConApp tyCon kindArguments@(_ : _) arguments
          | Just (ForAll quantified _ body) <- lookupKind (tyConKey tyCon),
            length quantified == length kindArguments ->
              foldM applyKind (applySubst (Map.fromList (zip (map tvUnique quantified) kindArguments)) body) arguments
        TcTyCon tyCon arguments -> do
          scheme <-
            maybe
              (Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon)))
              Right
              (lookupKind (tyConKey tyCon))
          applyArguments scheme arguments
        TcKindedTyCon tyCon kindArguments -> do
          scheme <-
            maybe
              (Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon)))
              Right
              (lookupKind (tyConKey tyCon))
          let ForAll quantified _ body = scheme
          Right (applySubst (Map.fromList (zip (map tvUnique quantified) kindArguments)) body)
        TcArrowTy -> Right (KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds)))
        TcFunTy {} -> Right (typeKind kinds)
        TcForAllTy binder body -> do
          bodyKind <- go body
          Right (typeAbstractionKind binder body bodyKind)
        -- Dictionary arguments make a qualified type a lifted function.
        TcQualTy (_ : _) _ -> Right (typeKind kinds)
        TcQualTy [] body -> go body
        TcAppTy function argument -> do
          functionKind <- go function
          applyKind functionKind argument
        TcTyLit literal -> Right (tyLitKind kinds literal)

    applyArguments scheme@(ForAll quantified _ body) = applyMany scheme 0 (map tvUnique quantified) body

    -- An argument can leave a kind variable of its own constructor
    -- undetermined, as the @a@ of @'Right x :: Either a k@. A later
    -- argument can then determine it, so the variables of each argument
    -- stay open for the arguments after it.
    --
    -- A visible dependent binder takes the argument itself.
    applyMany _ _ _ kind [] = Right kind
    applyMany scheme position quantified kind (argument : rest) = do
      kind' <- applyKindWith quantified kind argument
      let dependent = visibleDependentSubst scheme (position :: Int) argument
      applyMany scheme (position + 1) (quantified <> argumentKindVariablesWith lookupKind argument) (applySubst dependent kind') rest

    applyKind = applyKindWith []

    -- When no variable of the formal kind is open, the kind of the
    -- argument binds nothing, and the argument of a checked type has the
    -- formal kind. Thus the walk of the argument is not necessary. The
    -- walk would find the kind of each argument of the argument, and a
    -- large type, as the representation of a large sum, would then cost a
    -- walk of the whole type at each node.
    applyKindWith quantified (TcFunTy formal result) _
      | not (any (`elem` quantified) (tyVarUniquesOf formal)) = Right result
    applyKindWith quantified (TcFunTy formal result) argument = do
      actual <- go argument
      substitution <- matchKinds quantified (argumentKindVariablesWith lookupKind argument) formal actual
      Right (applySubst substitution result)
    -- The argument of a @forall@ kind is a kind argument.
    applyKindWith _ (TcForAllTy binder kind) argument = Right (applySubst (Map.singleton (tvUnique binder) argument) kind)
    applyKindWith _ kind _ = Left ("type application uses a non-function kind: " <> show kind)

    matchKinds quantified argumentQuantified formal actual =
      case (formal, actual) of
        -- A variable also binds the variables of its kind, from the kind
        -- of the actual type: the @s@ of @(:&:) :: forall s t (fst :: s).
        -- Sing fst -> ...@ is only in the kind of @fst@.
        (TcTyVar tyVar, _)
          | tvUnique tyVar `elem` quantified ->
              Right . Map.insert (tvUnique tyVar) actual $
                case go actual of
                  Right actualKind
                    | Right found <- matchKinds (filter (/= tvUnique tyVar) quantified) argumentQuantified (tvKind tyVar) actualKind -> found
                  _ -> Map.empty
        (_, TcTyVar tyVar)
          | tvUnique tyVar `elem` argumentQuantified -> Right Map.empty
        (KTYPE formalRep, KTYPE actualRep) -> recur formalRep actualRep
        (TcFunTy left right, TcFunTy left' right') ->
          Map.union <$> recur left left' <*> recur right right'
        -- Two applied kind variables match part by part: the formal kind
        -- @f a c@ of @First@ and the kind @k2 k0 k3@ of an argument.
        (TcAppTy function argument, TcAppTy function' argument') ->
          Map.union <$> recur function function' <*> recur argument argument'
        (TcTyCon left leftArguments, TcTyCon right rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              Map.unions <$> zipWithM recur leftArguments rightArguments
        -- A kind variable of a higher kind applied to an argument, as the
        -- @f a@ of @Map :: (a -> Exp b) -> f a -> Exp (f b)@, matches a
        -- saturated constructor application, as @[Type]@: the head takes
        -- all arguments but the last one.
        (TcAppTy function argument, TcTyConApp right rightKinds rightArguments@(_ : _)) ->
          Map.union <$> recur function (TcTyConApp right rightKinds (init rightArguments)) <*> recur argument (last rightArguments)
        _
          | formal == actual -> Right Map.empty
          | otherwise -> Left ("kind mismatch: expected " <> show formal <> ", got " <> show actual)
      where
        recur = matchKinds quantified argumentQuantified

-- | The quantified kind variables of the constructors in a type. When the
-- arguments of a constructor do not determine one of them, the kind of the
-- type can contain the variable itself: the kind of @'( '[ 'Unit ], '[] )@
-- contains the variable of @'[]@.
argumentKindVariables :: TcKindEnv -> TcType -> [Unique]
argumentKindVariables kindEnv = argumentKindVariablesWith (`Map.lookup` kindEnv)

-- | 'argumentKindVariables' with a function that gives the kind scheme of
-- a type constructor.
argumentKindVariablesWith :: KindLookup -> TcType -> [Unique]
argumentKindVariablesWith lookupKind argument =
  case argument of
    TcTyCon tyCon arguments ->
      schemeVariables tyCon <> concatMap (argumentKindVariablesWith lookupKind) arguments
    TcAppTy function functionArgument ->
      argumentKindVariablesWith lookupKind function <> argumentKindVariablesWith lookupKind functionArgument
    _ -> []
  where
    schemeVariables tyCon =
      case lookupKind (tyConKey tyCon) of
        Just (ForAll variables _ _) -> map tvUnique variables
        Nothing -> []

runtimeRepOfTypeInEnv :: TcKinds -> TcKindEnv -> TcType -> Either String TcType
runtimeRepOfTypeInEnv kinds kindEnv = runtimeRepOfTypeWith kinds (`Map.lookup` kindEnv)

runtimeRepOfTypeWith :: TcKinds -> KindLookup -> TcType -> Either String TcType
runtimeRepOfTypeWith kinds lookupKind ty = typeKindWith kinds lookupKind ty >>= runtimeRepFromKind

isUnliftedTypeInEnv :: TcKinds -> TcKindEnv -> TcType -> Bool
isUnliftedTypeInEnv kinds kindEnv = isUnliftedTypeWith kinds (`Map.lookup` kindEnv)

isUnliftedTypeWith :: TcKinds -> KindLookup -> TcType -> Bool
isUnliftedTypeWith kinds lookupKind ty =
  case runtimeRepOfTypeWith kinds lookupKind ty of
    Right representation -> not (matchesLiftedRuntimeRep representation)
    Left _ -> False

-- | Remove the kind arguments of each type constructor in a type. Two
-- instance heads that differ only in their kind arguments are the same
-- instance at run time. A boot file and its module can give a poly-kinded
-- constructor different kind arguments in the same written head, as
-- @IdentityT m@ in an instance of a class whose boot declaration has no
-- methods.
eraseKindArguments :: TcType -> TcType
eraseKindArguments ty =
  case ty of
    TcTyConApp tyCon _ arguments -> TcTyConApp tyCon [] (map eraseKindArguments arguments)
    TcFunTy argument result -> TcFunTy (eraseKindArguments argument) (eraseKindArguments result)
    TcAppTy function argument -> TcAppTy (eraseKindArguments function) (eraseKindArguments argument)
    TcForAllTy tyVar body -> TcForAllTy tyVar (eraseKindArguments body)
    TcQualTy predicates body -> TcQualTy predicates (eraseKindArguments body)
    _ -> ty

-- | Apply a type-variable substitution to a type.
applySubst :: Map Unique TcType -> TcType -> TcType
applySubst substitution ty0
  | Map.null substitution = ty0
  | otherwise = go ty0
  where
    -- A part that the substitution does not change stays the same object.
    -- Thus the result shares each such part with the input, and a later
    -- comparison of the two parts compares two pointers. The checker
    -- substitutes into types that hold large settled parts, as the
    -- representation of a large sum. Each part is evaluated before the
    -- comparison: a suspended part is never the same object as the input.
    go ty =
      case ty of
        TcTyVar tyVar ->
          case Map.lookup (tvUnique tyVar) substitution of
            Just replacement -> replacement
            Nothing ->
              let kind = tvKind tyVar
                  !kind' = go kind
               in if sameObject kind kind' then ty else TcTyVar (setTyVarKind kind' tyVar)
        TcMetaTv {} -> ty
        TcArrowTy -> ty
        TcTyLit {} -> ty
        TcTyConApp tyCon kindArguments arguments ->
          let !kindArguments' = mapSame go kindArguments
              !arguments' = mapSame go arguments
           in if sameObject kindArguments kindArguments' && sameObject arguments arguments'
                then ty
                else TcTyConApp tyCon kindArguments' arguments'
        TcFunTy argument result ->
          let !argument' = go argument
              !result' = go result
           in if sameObject argument argument' && sameObject result result' then ty else TcFunTy argument' result'
        TcForAllTy tyVar body ->
          let kind = tvKind tyVar
              !kind' = go kind
              !body' = applySubst (Map.delete (tvUnique tyVar) substitution) body
           in if sameObject kind kind' && sameObject body body'
                then ty
                else TcForAllTy (if sameObject kind kind' then tyVar else setTyVarKind kind' tyVar) body'
        TcQualTy predicates body -> TcQualTy (map (applySubstPred substitution) predicates) (go body)
        TcAppTy function argument ->
          let !function' = go function
              !argument' = go argument
           in if sameObject function function' && sameObject argument argument' && not (normalises function)
                then ty
                else mkAppTy function' argument'
    -- The shapes that 'mkAppTy' rewrites rather than rebuilds.
    normalises function =
      case function of
        TcTyCon {} -> True
        TcAppTy TcArrowTy _ -> True
        _ -> False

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

-- | Apply a type-variable substitution to a predicate.
applySubstPred :: Map Unique TcType -> Pred -> Pred
applySubstPred substitution predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> ClassPredApp className (map (applySubst substitution) classKindArguments) (map (applySubst substitution) arguments)
    EqPred left right -> EqPred (applySubst substitution left) (applySubst substitution right)
    IParamPred name payload -> IParamPred name (applySubst substitution payload)
    IrredPred constraint -> IrredPred (applySubst substitution constraint)
    QuantifiedPred variables antecedents consequent ->
      let scopedSubstitution = foldr (Map.delete . tvUnique) substitution variables
       in QuantifiedPred
            [setTyVarKind (applySubst scopedSubstitution (tvKind variable)) variable | variable <- variables]
            (map (applySubstPred scopedSubstitution) antecedents)
            (applySubstPred scopedSubstitution consequent)

-- | Combine the results of the direct parts of a type. The parts are the
-- predicates of a context and the types, with the kind arguments of a type
-- constructor. The kind of a variable is not a part.
--
-- A function that collects something from a type has a case for each form
-- that it treats in a special way, and uses this function for the other
-- forms. A new form of 'TcType' then changes only this function.
foldMapTypeParts :: (Monoid result) => (Pred -> result) -> (TcType -> result) -> TcType -> result
foldMapTypeParts ofPred ofType ty =
  case ty of
    TcTyVar {} -> mempty
    TcMetaTv {} -> mempty
    TcArrowTy -> mempty
    TcTyLit {} -> mempty
    TcTyConApp _ kindArguments arguments -> foldMap ofType kindArguments <> foldMap ofType arguments
    TcFunTy argument result -> ofType argument <> ofType result
    TcForAllTy _ body -> ofType body
    TcQualTy predicates body -> foldMap ofPred predicates <> ofType body
    TcAppTy function argument -> ofType function <> ofType argument
{-# INLINE foldMapTypeParts #-}

-- | Combine the results of the direct parts of a predicate. The variables
-- of a quantified predicate are not parts. See 'foldMapTypeParts'.
foldMapPredParts :: (Monoid result) => (Pred -> result) -> (TcType -> result) -> Pred -> result
foldMapPredParts ofPred ofType predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> foldMap ofType classKindArguments <> foldMap ofType arguments
    EqPred left right -> ofType left <> ofType right
    IParamPred _ payload -> ofType payload
    IrredPred constraint -> ofType constraint
    QuantifiedPred _ antecedents consequent -> foldMap ofPred antecedents <> ofPred consequent
{-# INLINE foldMapPredParts #-}

-- | Rewrite the parts of a predicate: the variables that it binds, the kind
-- arguments of its classes, and its types. A quantified predicate also has
-- the parts of its antecedents and of its consequent.
traversePredParts :: (Applicative f) => (TyVarId -> f TyVarId) -> (TcType -> f TcType) -> (TcType -> f TcType) -> Pred -> f Pred
traversePredParts onVariable onKindArgument onType = go
  where
    go predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> traverse onKindArgument classKindArguments <*> traverse onType arguments
        EqPred left right -> EqPred <$> onType left <*> onType right
        IParamPred name payload -> IParamPred name <$> onType payload
        IrredPred constraint -> IrredPred <$> onType constraint
        QuantifiedPred variables antecedents consequent -> QuantifiedPred <$> traverse onVariable variables <*> traverse go antecedents <*> go consequent
{-# INLINE traversePredParts #-}

-- | Rewrite the types of a predicate, but not the kinds of the variables
-- that it binds. See 'traversePredParts'.
mapPredTypes :: (TcType -> TcType) -> Pred -> Pred
mapPredTypes onType = runIdentity . traversePredParts pure (Identity . onType) (Identity . onType)
{-# INLINE mapPredTypes #-}

-- | Whether one of the direct parts of a type has a property. See
-- 'foldMapTypeParts'.
anyTypePart :: (Pred -> Bool) -> (TcType -> Bool) -> TcType -> Bool
anyTypePart ofPred ofType = getAny . foldMapTypeParts (Any . ofPred) (Any . ofType)
{-# INLINE anyTypePart #-}

-- | Whether one of the direct parts of a predicate has a property. See
-- 'foldMapPredParts'.
anyPredPart :: (Pred -> Bool) -> (TcType -> Bool) -> Pred -> Bool
anyPredPart ofPred ofType = getAny . foldMapPredParts (Any . ofPred) (Any . ofType)
{-# INLINE anyPredPart #-}

-- | The meta-variables of a type, with the meta-variables of its kind
-- arguments. A meta-variable can occur more than one time.
typeMetas :: TcType -> [Unique]
typeMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    _ -> foldMapTypeParts predMetas typeMetas ty

-- | The meta-variables of a predicate. See 'typeMetas'.
predMetas :: Pred -> [Unique]
predMetas = foldMapPredParts predMetas typeMetas

-- | The uniques of the type variables of a type that no forall of the type
-- binds.
typeFreeTyVars :: TcType -> Set Unique
typeFreeTyVars ty =
  case ty of
    TcTyVar tyVar -> Set.insert (tvUnique tyVar) (typeFreeTyVars (tvKind tyVar))
    TcForAllTy tyVar body -> Set.delete (tvUnique tyVar) (typeFreeTyVars body)
    _ -> foldMapTypeParts predFreeTyVars typeFreeTyVars ty

-- | The uniques of the type variables of a predicate that no quantifier of
-- the predicate binds.
predFreeTyVars :: Pred -> Set Unique
predFreeTyVars predicate =
  case predicate of
    QuantifiedPred variables antecedents consequent ->
      foldr
        (Set.delete . tvUnique)
        (Set.unions (predFreeTyVars consequent : map predFreeTyVars antecedents))
        variables
    _ -> foldMapPredParts predFreeTyVars typeFreeTyVars predicate

-- | Whether a type mentions a meta-variable, without building the list of
-- them. A caller that only asks whether there are any pays for the walk
-- alone; 'Aihc.Tc.Generalize.collectMetaVars' answers the same question
-- with a list, and these two must agree on where they look.
typeMentionsMeta :: TcType -> Bool
typeMentionsMeta ty =
  case ty of
    TcMetaTv {} -> True
    TcTyVar {} -> False
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon _ kindArguments -> any typeMentionsMeta kindArguments
    TcTyConApp _ kindArguments arguments -> any typeMentionsMeta kindArguments || any typeMentionsMeta arguments
    TcFunTy argument result -> typeMentionsMeta argument || typeMentionsMeta result
    TcForAllTy _ body -> typeMentionsMeta body
    TcQualTy predicates body -> any predicateMentionsMeta predicates || typeMentionsMeta body
    TcAppTy function argument -> typeMentionsMeta function || typeMentionsMeta argument

-- | Whether a predicate mentions a meta-variable.
predicateMentionsMeta :: Pred -> Bool
predicateMentionsMeta predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any typeMentionsMeta (classKindArguments <> arguments)
    EqPred left right -> typeMentionsMeta left || typeMentionsMeta right
    IParamPred _ payload -> typeMentionsMeta payload
    IrredPred constraint -> typeMentionsMeta constraint
    QuantifiedPred variables antecedents consequent ->
      any (typeMentionsMeta . tvKind) variables
        || any predicateMentionsMeta antecedents
        || predicateMentionsMeta consequent

-- | Whether a predicate is still an unknown constraint: a meta variable,
-- or an application of one. Such a predicate gets its form only when the
-- meta variable gets a solution. The @c@ of @(\\) :: HasDict c e => (c =>
-- r) -> e -> r@ is an example.
isUnknownConstraint :: Pred -> Bool
isUnknownConstraint predicate =
  case predicate of
    IrredPred constraint -> metaHead constraint
    _ -> False
  where
    metaHead ty = case ty of
      TcMetaTv {} -> True
      TcAppTy function _ -> metaHead function
      _ -> False

-- | Whether a type mentions one type variable.
--
-- A type variable can occur in the kind of another type variable. An
-- escape check must find that occurrence, so the walk looks in each kind
-- that it finds.
typeMentionsTyVar :: TyVarId -> TcType -> Bool
typeMentionsTyVar target ty =
  case ty of
    TcTyVar tyVar -> sameTyVar tyVar target || kindMentionsUnique (tvUnique target) (tvKind tyVar)
    TcMetaTv {} -> False
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon _ kindArguments -> any (typeMentionsTyVar target) kindArguments
    TcTyConApp _ kindArguments arguments -> any (typeMentionsTyVar target) kindArguments || any (typeMentionsTyVar target) arguments
    TcFunTy argument result -> typeMentionsTyVar target argument || typeMentionsTyVar target result
    TcForAllTy tyVar body -> not (sameTyVar tyVar target) && typeMentionsTyVar target body
    TcQualTy predicates body -> any (predicateMentionsTyVar target) predicates || typeMentionsTyVar target body
    TcAppTy function argument -> typeMentionsTyVar target function || typeMentionsTyVar target argument

-- | The keys of the uniques of all variables that the types mention. Use
-- this set to test many variables against the same types. A test of each
-- variable with 'typeMentionsTyVar' reads the types again.
--
-- 'typeMentionsTyVar' also compares the names. The unique is sufficient:
-- the unique supply gives each number to one variable. The checker can give
-- a variable another name and keep its unique, but it is then the same
-- variable. A substitution also finds a variable by its unique only.
typesMentionedUniques :: [TcType] -> IntSet
typesMentionedUniques = List.foldl' mentioned IntSet.empty
  where
    mentioned seen ty =
      case ty of
        TcTyVar tyVar -> mentioned (IntSet.insert (uniqueKey tyVar) seen) (tvKind tyVar)
        TcMetaTv {} -> seen
        TcArrowTy -> seen
        TcTyLit {} -> seen
        TcKindedTyCon _ kindArguments -> List.foldl' mentioned seen kindArguments
        TcTyConApp _ kindArguments arguments -> List.foldl' mentioned (List.foldl' mentioned seen kindArguments) arguments
        TcFunTy argument result -> mentioned (mentioned seen argument) result
        TcForAllTy tyVar body -> seen <> IntSet.delete (uniqueKey tyVar) (mentioned IntSet.empty body)
        TcQualTy predicates body -> mentioned (List.foldl' mentionedPred seen predicates) body
        TcAppTy function argument -> mentioned (mentioned seen function) argument
    mentionedPred seen predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> List.foldl' mentioned (List.foldl' mentioned seen classKindArguments) arguments
        EqPred left right -> mentioned (mentioned seen left) right
        IParamPred _ payload -> mentioned seen payload
        IrredPred constraint -> mentioned seen constraint
        QuantifiedPred variables antecedents consequent ->
          seen <> List.foldl' (flip (IntSet.delete . uniqueKey)) (List.foldl' mentionedPred IntSet.empty (consequent : antecedents)) variables
    uniqueKey tyVar = let Unique key = tvUnique tyVar in key

-- | The uniques of the type variables that occur in a type, not in the
-- kinds of the variables. A variable can occur more than one time.
tyVarUniquesOf :: TcType -> [Unique]
tyVarUniquesOf ty =
  case ty of
    TcTyVar tyVar -> [tvUnique tyVar]
    TcMetaTv {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcTyConApp _ kindArguments arguments -> concatMap tyVarUniquesOf kindArguments <> concatMap tyVarUniquesOf arguments
    TcFunTy argument result -> tyVarUniquesOf argument <> tyVarUniquesOf result
    TcForAllTy tyVar body -> filter (/= tvUnique tyVar) (tyVarUniquesOf body)
    TcQualTy _ body -> tyVarUniquesOf body
    TcAppTy function argument -> tyVarUniquesOf function <> tyVarUniquesOf argument

-- | Whether a predicate mentions one type variable.
predicateMentionsTyVar :: TyVarId -> Pred -> Bool
predicateMentionsTyVar target predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any (typeMentionsTyVar target) (classKindArguments <> arguments)
    EqPred left right -> typeMentionsTyVar target left || typeMentionsTyVar target right
    IParamPred _ payload -> typeMentionsTyVar target payload
    IrredPred constraint -> typeMentionsTyVar target constraint
    QuantifiedPred variables antecedents consequent ->
      not (any (sameTyVar target) variables)
        && (any (predicateMentionsTyVar target) antecedents || predicateMentionsTyVar target consequent)

-- | Whether two occurrences are one variable. Occurrences of a variable can
-- carry different kinds (a given kind refinement rewrites the kinds of the
-- occurrences it reaches), so this asks about the identity, not 'Eq'.
sameTyVar :: TyVarId -> TyVarId -> Bool
sameTyVar (TyVarIdInternal leftName leftUnique _ _) (TyVarIdInternal rightName rightUnique _ _) =
  leftUnique == rightUnique && leftName == rightName

-- | A type with the kinds of its variables left out: what the solver means
-- by one type. Two types of one shape are the same type however their
-- variable occurrences are kinded, so a shape is the key to use where types
-- are matched against one another. 'Eq' on 'TcType' is finer: it tells two
-- differently kinded occurrences of a variable apart.
data TypeShape
  = ShapeTyVar !Unique !Text
  | ShapeMetaTv !Unique
  | ShapeTyCon !TyCon ![TypeShape]
  | ShapeArrowTy
  | ShapeFunTy !TypeShape !TypeShape
  | ShapeForAllTy !Unique !Text !TypeShape
  | ShapeQualTy ![PredShape] !TypeShape
  | ShapeAppTy !TypeShape !TypeShape
  | ShapeTyLit !TyLit
  deriving (Eq, Ord, Show)

-- | A predicate with the kinds of its variables left out.
data PredShape
  = ShapeClassPred !TyCon ![TypeShape]
  | ShapeEqPred !TypeShape !TypeShape
  | ShapeQuantifiedPred ![(Unique, Text)] ![PredShape] !PredShape
  | ShapeIParamPred !Text !TypeShape
  | ShapeIrredPred !TypeShape
  deriving (Eq, Ord, Show)

typeShape :: TcType -> TypeShape
typeShape ty =
  case ty of
    TcTyVar tyVar -> ShapeTyVar (tvUnique tyVar) (tvName tyVar)
    TcMetaTv unique -> ShapeMetaTv unique
    TcTyCon tyCon arguments -> ShapeTyCon tyCon (map typeShape arguments)
    -- A shape leaves out kinds, and the kind arguments are kinds.
    TcKindedTyCon tyCon _ -> ShapeTyCon tyCon []
    TcArrowTy -> ShapeArrowTy
    TcFunTy argument result -> ShapeFunTy (typeShape argument) (typeShape result)
    TcForAllTy tyVar body -> ShapeForAllTy (tvUnique tyVar) (tvName tyVar) (typeShape body)
    TcQualTy predicates body -> ShapeQualTy (map predShape predicates) (typeShape body)
    TcAppTy function argument -> ShapeAppTy (typeShape function) (typeShape argument)
    TcTyLit literal -> ShapeTyLit literal

-- | A type as a key that leaves out the kinds of its variables, but keeps
-- the kind arguments of the applications that keep them (see
-- 'tyConKeepsKindArguments'). Two applications of a promoted constructor
-- can differ only in their kind arguments, as @'Custom \@t s@ and
-- @'Custom \@'Request s@. A proof that takes them as one type is
-- ill-kinded. The arguments of another application give its kinds, thus the
-- key leaves out its kind arguments. No argument gives the kind of a
-- constructor with the arity 0, as @'[] \@x@ and @'[] \@y@.
--
-- A comparison reads the two types and allocates nothing for almost all
-- forms. The types of one proof share many parts, and the comparison of a
-- shared part compares two pointers. See 'sameObject'.
newtype KindedShape = KindedShape TcType
  deriving (Show)

instance Eq KindedShape where
  left == right = compare left right == EQ

instance Ord KindedShape where
  compare (KindedShape left) (KindedShape right) = compareKindedShape left right

compareKindedShape :: TcType -> TcType -> Ordering
compareKindedShape left right =
  case (left, right) of
    _ | sameObject left right -> EQ
    _
      | kindedShapeFormIndex left /= kindedShapeFormIndex right ->
          compare (kindedShapeFormIndex left) (kindedShapeFormIndex right)
    (TcTyVar leftVariable, TcTyVar rightVariable) -> compareVariables leftVariable rightVariable
    (TcMetaTv leftUnique, TcMetaTv rightUnique) -> compare leftUnique rightUnique
    (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments) ->
      compare leftTyCon rightTyCon
        <> compareKindedShapes leftArguments rightArguments
        <> (if keepsKindArguments left then compareKindedShapes leftKinds rightKinds else EQ)
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      compareKindedShape leftArgument rightArgument <> compareKindedShape leftResult rightResult
    (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
      compareVariables leftVariable rightVariable <> compareKindedShape leftBody rightBody
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      compareKindedShape leftFunction rightFunction <> compareKindedShape leftArgument rightArgument
    _ -> compare (typeShape left) (typeShape right)
  where
    compareVariables leftVariable rightVariable =
      compare (tvUnique leftVariable) (tvUnique rightVariable) <> compare (tvName leftVariable) (tvName rightVariable)

compareKindedShapes :: [TcType] -> [TcType] -> Ordering
compareKindedShapes left right =
  case (left, right) of
    ([], []) -> EQ
    ([], _) -> LT
    (_, []) -> GT
    (leftFirst : leftRest, rightFirst : rightRest) ->
      compareKindedShape leftFirst rightFirst <> compareKindedShapes leftRest rightRest

-- | The position of the form of a type in the order of 'KindedShape'. An
-- application that keeps its kind arguments is last.
kindedShapeFormIndex :: TcType -> Int
kindedShapeFormIndex ty
  | keepsKindArguments ty = 9
  | TcKindedTyCon {} <- ty = 2
  | otherwise = tcTypeFormIndex ty

-- | Whether 'KindedShape' keeps the kind arguments of a type.
keepsKindArguments :: TcType -> Bool
keepsKindArguments ty =
  case ty of
    TcTyConApp tyCon (_ : _) _ -> tyConKeepsKindArguments tyCon || tyConArity tyCon == 0
    _ -> False

predShape :: Pred -> PredShape
predShape predicate =
  case predicate of
    ClassPred tyCon arguments -> ShapeClassPred tyCon (map typeShape arguments)
    EqPred left right -> ShapeEqPred (typeShape left) (typeShape right)
    QuantifiedPred variables antecedents consequent ->
      ShapeQuantifiedPred (map tyVarIdentity variables) (map predShape antecedents) (predShape consequent)
    IParamPred name payload -> ShapeIParamPred name (typeShape payload)
    IrredPred constraint -> ShapeIrredPred (typeShape constraint)

-- | Whether two types are one type, whatever kinds their variable
-- occurrences carry.
--
-- Two applications of one type constructor that both have kind arguments
-- must also have the same kind arguments.
sameType :: TcType -> TcType -> Bool
sameType left right =
  sameObject left right || (sameTypeShape left right && sameKindArguments left right)

-- | Whether two types have one 'typeShape'. The walk allocates nothing.
sameTypeShape :: TcType -> TcType -> Bool
sameTypeShape left right =
  sameObject left right
    || case (left, right) of
      (TcTyVar leftVariable, TcTyVar rightVariable) -> sameTyVar leftVariable rightVariable
      (TcMetaTv leftUnique, TcMetaTv rightUnique) -> leftUnique == rightUnique
      (TcTyConApp leftTyCon _ leftArguments, TcTyConApp rightTyCon _ rightArguments) ->
        leftTyCon == rightTyCon && sameTypeShapes leftArguments rightArguments
      (TcArrowTy, TcArrowTy) -> True
      (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
        sameTypeShape leftArgument rightArgument && sameTypeShape leftResult rightResult
      (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody) ->
        sameTyVar leftVariable rightVariable && sameTypeShape leftBody rightBody
      (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
        map predShape leftPredicates == map predShape rightPredicates && sameTypeShape leftBody rightBody
      (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
        sameTypeShape leftFunction rightFunction && sameTypeShape leftArgument rightArgument
      (TcTyLit leftLiteral, TcTyLit rightLiteral) -> leftLiteral == rightLiteral
      _ -> False

sameTypeShapes :: [TcType] -> [TcType] -> Bool
sameTypeShapes left right =
  case (left, right) of
    ([], []) -> True
    (leftFirst : leftRest, rightFirst : rightRest) ->
      sameTypeShape leftFirst rightFirst && sameTypeShapes leftRest rightRest
    _ -> False

-- | Whether the kind arguments of two types with the same shape agree
-- where both types have them. The walk allocates nothing.
sameKindArguments :: TcType -> TcType -> Bool
sameKindArguments left right =
  case (left, right) of
    -- A bare constructor can have kind arguments when its applications do
    -- not keep them ('tyConKeepsKindArguments'), as the wired @'[]@. The
    -- kind arguments are then the only difference between @'[] \@Type@ and
    -- @'[] \@Bool@, which have different kinds.
    (TcTyConApp _ leftKinds leftArguments, TcTyConApp _ rightKinds rightArguments) ->
      all (uncurry sameType) (pairedKindArguments leftKinds rightKinds)
        && and (zipWith sameKindArguments leftArguments rightArguments)
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      sameKindArguments leftArgument rightArgument && sameKindArguments leftResult rightResult
    (TcForAllTy _ leftBody, TcForAllTy _ rightBody) -> sameKindArguments leftBody rightBody
    (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody) ->
      and (zipWith samePredKindArguments leftPredicates rightPredicates) && sameKindArguments leftBody rightBody
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      sameKindArguments leftFunction rightFunction && sameKindArguments leftArgument rightArgument
    _ -> True

samePredKindArguments :: Pred -> Pred -> Bool
samePredKindArguments left right =
  case (left, right) of
    (ClassPredApp _ leftKinds leftArguments, ClassPredApp _ rightKinds rightArguments) ->
      all (uncurry sameType) (pairedKindArguments leftKinds rightKinds)
        && and (zipWith sameKindArguments leftArguments rightArguments)
    (EqPred leftLeft leftRight, EqPred rightLeft rightRight) ->
      sameKindArguments leftLeft rightLeft && sameKindArguments leftRight rightRight
    (QuantifiedPred _ leftAntecedents leftConsequent, QuantifiedPred _ rightAntecedents rightConsequent) ->
      and (zipWith samePredKindArguments leftAntecedents rightAntecedents) && samePredKindArguments leftConsequent rightConsequent
    (IParamPred _ leftPayload, IParamPred _ rightPayload) -> sameKindArguments leftPayload rightPayload
    (IrredPred leftConstraint, IrredPred rightConstraint) -> sameKindArguments leftConstraint rightConstraint
    _ -> True

-- | Whether two predicates are one predicate, whatever kinds their
-- variable occurrences carry.
samePred :: Pred -> Pred -> Bool
samePred left right = predShape left == predShape right && samePredKindArguments left right

-- | Equality of predicates that also compares the kind arguments when both
-- sides have them. The 'Eq' instance ignores the kind arguments of
-- applications, thus it takes @C ('Just \@Bool x)@ and
-- @C ('Just \@Type x)@ as one predicate. The relation is not transitive,
-- thus a table uses 'Exact'.
equalPred :: Pred -> Pred -> Bool
equalPred left right = left == right && samePredKindArguments left right

-- | 'equalPred' for types.
equalType :: TcType -> TcType -> Bool
equalType left right = left == right && sameKindArguments left right

-- | Whether a kind mentions one unique. A type variable matches by its
-- unique alone, because a kind can hold a different copy of it.
kindMentionsUnique :: Unique -> TcType -> Bool
kindMentionsUnique target kind =
  case kind of
    TcTyVar tyVar -> tvUnique tyVar == target || kindMentionsUnique target (tvKind tyVar)
    TcMetaTv unique -> unique == target
    TcArrowTy -> False
    TcTyLit {} -> False
    TcKindedTyCon _ kindArguments -> any (kindMentionsUnique target) kindArguments
    TcTyConApp _ kindArguments arguments -> any (kindMentionsUnique target) kindArguments || any (kindMentionsUnique target) arguments
    TcFunTy argument result -> kindMentionsUnique target argument || kindMentionsUnique target result
    TcForAllTy tyVar body -> tvUnique tyVar /= target && kindMentionsUnique target body
    TcQualTy predicates body -> any (predicateMentionsUnique target) predicates || kindMentionsUnique target body
    TcAppTy function argument -> kindMentionsUnique target function || kindMentionsUnique target argument
  where
    predicateMentionsUnique unique predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> any (kindMentionsUnique unique) (classKindArguments <> arguments)
        EqPred left right -> kindMentionsUnique unique left || kindMentionsUnique unique right
        IParamPred _ payload -> kindMentionsUnique unique payload
        IrredPred constraint -> kindMentionsUnique unique constraint
        QuantifiedPred variables antecedents consequent ->
          all ((/= unique) . tvUnique) variables
            && (any (predicateMentionsUnique unique) antecedents || predicateMentionsUnique unique consequent)

-- The kind patterns recognise a kind by its namespace and its name, so
-- that a kind built here and a kind resolved from an interface match each
-- other. They only match: a kind is built from a 'TcKinds'.
pattern KTYPE :: TcType -> TcType
pattern KTYPE representation <- (matchTYPEKind -> Just representation)

pattern KConstraint, KRuntimeRep, KLevity, KVecCount, KVecElem, KType :: TcType
pattern KConstraint <- (matchesNullary ResolutionNamespaceType "Constraint" -> True)
pattern KRuntimeRep <- (matchesNullary ResolutionNamespaceType "RuntimeRep" -> True)
pattern KLevity <- (matchesNullary ResolutionNamespaceType "Levity" -> True)
pattern KVecCount <- (matchesNullary ResolutionNamespaceType "VecCount" -> True)
pattern KVecElem <- (matchesNullary ResolutionNamespaceType "VecElem" -> True)
pattern KType <- (matchesLiftedTypeKind -> True)

pattern KFun :: TcType -> TcType -> TcType
pattern KFun argument result = TcFunTy argument result

pattern KMeta :: Unique -> TcType
pattern KMeta unique = TcMetaTv unique

matchTYPEKind :: TcType -> Maybe TcType
matchTYPEKind kind =
  case kind of
    TcTyCon tyCon [representation]
      | tyConName tyCon == "TYPE" -> Just representation
    _ -> Nothing

matchesLiftedTypeKind :: TcType -> Bool
matchesLiftedTypeKind = maybe False matchesLiftedRuntimeRep . matchTYPEKind

matchesLiftedRuntimeRep :: TcType -> Bool
matchesLiftedRuntimeRep representation =
  case representation of
    TcTyCon boxed [TcTyCon levity []] ->
      tyConNamespace boxed == ResolutionNamespaceTerm
        && tyConName boxed == "BoxedRep"
        && tyConNamespace levity == ResolutionNamespaceTerm
        && tyConName levity == "Lifted"
    _ -> False

pattern BoxedRep :: TcType -> TcType
pattern BoxedRep levity <- (matchUnaryRep "BoxedRep" -> Just levity)

pattern TupleRep :: [TcType] -> TcType
pattern TupleRep fields <- (matchListRep "TupleRep" -> Just fields)

pattern SumRep :: [TcType] -> TcType
pattern SumRep fields <- (matchListRep "SumRep" -> Just fields)

pattern VecRep :: TcType -> TcType -> TcType
pattern VecRep count element <- (matchBinaryRep "VecRep" -> Just (count, element))

pattern Lifted, Unlifted :: TcType
pattern Lifted <- (matchesNullary ResolutionNamespaceTerm "Lifted" -> True)
pattern Unlifted <- (matchesNullary ResolutionNamespaceTerm "Unlifted" -> True)

pattern IntRep, Int8Rep, Int16Rep, Int32Rep, Int64Rep :: TcType

pattern WordRep, Word8Rep, Word16Rep, Word32Rep, Word64Rep :: TcType

pattern AddrRep, FloatRep, DoubleRep :: TcType

pattern IntRep <- (matchesNullary ResolutionNamespaceTerm "IntRep" -> True)

pattern Int8Rep <- (matchesNullary ResolutionNamespaceTerm "Int8Rep" -> True)

pattern Int16Rep <- (matchesNullary ResolutionNamespaceTerm "Int16Rep" -> True)

pattern Int32Rep <- (matchesNullary ResolutionNamespaceTerm "Int32Rep" -> True)

pattern Int64Rep <- (matchesNullary ResolutionNamespaceTerm "Int64Rep" -> True)

pattern WordRep <- (matchesNullary ResolutionNamespaceTerm "WordRep" -> True)

pattern Word8Rep <- (matchesNullary ResolutionNamespaceTerm "Word8Rep" -> True)

pattern Word16Rep <- (matchesNullary ResolutionNamespaceTerm "Word16Rep" -> True)

pattern Word32Rep <- (matchesNullary ResolutionNamespaceTerm "Word32Rep" -> True)

pattern Word64Rep <- (matchesNullary ResolutionNamespaceTerm "Word64Rep" -> True)

pattern AddrRep <- (matchesNullary ResolutionNamespaceTerm "AddrRep" -> True)

pattern FloatRep <- (matchesNullary ResolutionNamespaceTerm "FloatRep" -> True)

pattern DoubleRep <- (matchesNullary ResolutionNamespaceTerm "DoubleRep" -> True)

matchUnaryRep :: Text -> TcType -> Maybe TcType
matchUnaryRep expected (TcTyCon tyCon [argument])
  | tyConNamespace tyCon == ResolutionNamespaceTerm,
    tyConName tyCon == expected =
      Just argument
matchUnaryRep _ _ = Nothing

matchBinaryRep :: Text -> TcType -> Maybe (TcType, TcType)
matchBinaryRep expected (TcTyCon tyCon [left, right])
  | tyConNamespace tyCon == ResolutionNamespaceTerm,
    tyConName tyCon == expected =
      Just (left, right)
matchBinaryRep _ _ = Nothing

matchListRep :: Text -> TcType -> Maybe [TcType]
matchListRep expected (TcTyCon tyCon [listType])
  | tyConNamespace tyCon == ResolutionNamespaceTerm,
    tyConName tyCon == expected =
      decodeDataConstructorList listType
matchListRep _ _ = Nothing

decodeDataConstructorList :: TcType -> Maybe [TcType]
decodeDataConstructorList ty =
  case ty of
    TcTyCon tyCon []
      | isNil tyCon -> Just []
    -- The empty list can keep its element kind as a kind argument.
    TcKindedTyCon tyCon _
      | isNil tyCon -> Just []
    TcTyCon tyCon [field, rest]
      | tyConNamespace tyCon == ResolutionNamespaceTerm,
        tyConName tyCon == ":" ->
          (field :) <$> decodeDataConstructorList rest
    _ -> Nothing
  where
    isNil tyCon = tyConNamespace tyCon == ResolutionNamespaceTerm && tyConName tyCon == "[]"

-- The kind vocabulary is declared in GHC.Types. A type of another module
-- can have the same name, such as a user type @Constraint@, and it is not
-- a kind.
matchesNullary :: ResolutionNamespace -> Text -> TcType -> Bool
matchesNullary namespace expected (TcTyCon tyCon []) =
  tyConNamespace tyCon == namespace && tyConName tyCon == expected && tyConModuleName tyCon == "GHC.Types"
matchesNullary _ _ _ = False

runtimeRepFromKind :: TcType -> Either String TcType
runtimeRepFromKind kind =
  case kind of
    TcTyCon tyCon [representation]
      | tyConName tyCon == "TYPE" -> Right representation
    _ -> Left ("type does not have a runtime representation: " <> show kind)

-- | Test whether a runtime representation has a fixed machine layout.
isFixedRuntimeRep :: TcType -> Bool
isFixedRuntimeRep representation =
  case representation of
    BoxedRep levity -> promotedConstructorIsOneOf ["Lifted", "Unlifted"] levity
    TupleRep fields -> all isFixedRuntimeRep fields
    SumRep fields -> all isFixedRuntimeRep fields
    VecRep count element ->
      promotedConstructorIsOneOf ["Vec2", "Vec4", "Vec8", "Vec16", "Vec32", "Vec64"] count
        && promotedConstructorIsOneOf
          [ "Int8ElemRep",
            "Int16ElemRep",
            "Int32ElemRep",
            "Int64ElemRep",
            "Word8ElemRep",
            "Word16ElemRep",
            "Word32ElemRep",
            "Word64ElemRep",
            "FloatElemRep",
            "DoubleElemRep"
          ]
          element
    IntRep -> True
    Int8Rep -> True
    Int16Rep -> True
    Int32Rep -> True
    Int64Rep -> True
    WordRep -> True
    Word8Rep -> True
    Word16Rep -> True
    Word32Rep -> True
    Word64Rep -> True
    AddrRep -> True
    FloatRep -> True
    DoubleRep -> True
    _ -> False
  where
    -- The representation matchers this function is built from compare a
    -- namespace and a name. Recognise a promoted constructor the same way,
    -- so that the whole function reads one identity the same way.
    promotedConstructorIsOneOf names ty =
      case ty of
        TcTyCon tyCon [] ->
          tyConNamespace tyCon == ResolutionNamespaceTerm
            && tyConName tyCon `elem` names
        _ -> False

-- | Kind arguments for a checked type constructor application.
data TcTypeApplicationKinds = TcTypeApplicationKinds
  { tcInvisibleKindSubstitution :: Map Unique TcType,
    tcVisibleArgumentKinds :: [TcType],
    -- | Why an argument contributed nothing to the substitution. An
    -- argument whose kind cannot be worked out is skipped rather than
    -- rejected, because the kinds of the other arguments often bind
    -- every variable on their own. When they do not, the caller reports
    -- a kind variable it cannot infer, and these are the reasons it
    -- could not: without them the report names a variable but not the
    -- argument that failed to bind it.
    tcSkippedArguments :: [String]
  }
  deriving (Eq, Show, Read)

typeApplicationKinds :: TcKinds -> TcKindEnv -> TyCon -> [TcType] -> Maybe TcType -> Either String TcTypeApplicationKinds
typeApplicationKinds kinds kindEnv = typeApplicationKindsWith kinds (`Map.lookup` kindEnv)

-- | 'typeApplicationKinds' with a function that gives the kind scheme of
-- a type constructor.
typeApplicationKindsWith :: TcKinds -> KindLookup -> TyCon -> [TcType] -> Maybe TcType -> Either String TcTypeApplicationKinds
typeApplicationKindsWith kinds lookupKind tyCon arguments expectedKind = do
  scheme <- maybe (Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon))) Right (lookupKind (tyConKey tyCon))
  let ForAll quantified _ resultKind = scheme
  let quantifiedUniques = map tvUnique quantified
      (argumentSubstitution, remainingKind, skipped, leftover, open) = go scheme quantifiedUniques [] 0 Map.empty resultKind arguments
      -- A kind variable in the place of an arrow, as in @Any :: forall k.
      -- k@, stands for the arrow from the kinds of the arguments that are
      -- left over to the kind of the whole application. The expected kind
      -- can also determine a kind that an argument left open: the @'[]@ in
      -- @'( '[ 'Unit ], '[] ) :: ([Unit], [k])@.
      resultSubstitution =
        case (expectedKind, mapM (typeKindWith kinds lookupKind) leftover) of
          (Just expected, Right leftoverKinds) -> matchKind (quantifiedUniques <> open) remainingKind (foldr KFun expected leftoverKinds)
          _ -> Map.empty
      substitution = Map.map (applySubst resultSubstitution) argumentSubstitution <> resultSubstitution
  pure (TcTypeApplicationKinds substitution (argumentKinds (applySubst substitution resultKind)) skipped)
  where
    argumentKinds (KFun argument result) = argument : argumentKinds result
    argumentKinds _ = []
    -- An earlier argument can leave a kind variable of its own constructor
    -- undetermined (see 'argumentKindVariables'). A later argument can
    -- determine it, and the substitution then uses what it determines.
    --
    -- A visible dependent binder takes the argument itself, also when the
    -- kind of the argument is not known.
    go scheme quantifiedUniques open position substitution (KFun formal result) (argument : rest) =
      let dependent = visibleDependentSubst scheme position argument
          formal' = applySubst substitution formal
          -- No variable of the formal kind is open: the kind of the
          -- argument binds nothing, and its walk is not necessary. See
          -- 'typeKindWith'.
          closedFormal = not (any (`elem` (quantifiedUniques <> open)) (tyVarUniquesOf formal'))
          dependentSubstitution = Map.map (applySubst dependent) substitution <> dependent
       in if closedFormal
            then go scheme quantifiedUniques (open <> argumentKindVariablesWith lookupKind argument) (position + 1) dependentSubstitution (applySubst dependent result) rest
            else case typeKindWith kinds lookupKind argument of
              Right argumentKind ->
                let found = dependent <> matchKind (quantifiedUniques <> open) formal' argumentKind
                    substitution' = Map.map (applySubst found) substitution <> found
                 in go scheme quantifiedUniques (open <> argumentKindVariablesWith lookupKind argument) (position + 1) substitution' (applySubst found result) rest
              Left reason ->
                let (substitution', kind, skipped, leftover, open') = go scheme quantifiedUniques open (position + 1) dependentSubstitution (applySubst dependent result) rest
                 in (substitution', kind, skippedArgument position reason : skipped, leftover, open')
    go _ _ open _ substitution kind leftover = (substitution, applySubst substitution kind, [], leftover, open)

    -- The caller prints the arguments themselves, so name the one that
    -- failed by position rather than repeating it.
    skippedArgument position reason =
      "argument " <> show (position + 1 :: Int) <> " has no usable kind: " <> reason

    -- A variable binds the actual type, and its kind binds the kind of the
    -- actual type: the @k@ of @SWrappedSing :: forall k (a :: k).
    -- WrappedSing a -> Type@ is only in the kind of @a@.
    matchKind quantifiedUniques (TcTyVar tyVar) actual
      | tvUnique tyVar `elem` quantifiedUniques =
          Map.insert (tvUnique tyVar) actual $
            case typeKindWith kinds lookupKind actual of
              Right actualKind -> matchKind (filter (/= tvUnique tyVar) quantifiedUniques) (tvKind tyVar) actualKind
              Left _ -> Map.empty
    matchKind quantifiedUniques (KTYPE (TcTyVar tyVar)) (KTYPE runtimeRep)
      | tvUnique tyVar `elem` quantifiedUniques = Map.singleton (tvUnique tyVar) runtimeRep
    matchKind quantifiedUniques (KFun left right) (KFun left' right') =
      matchKind quantifiedUniques left left' <> matchKind quantifiedUniques right right'
    -- Two applied kind variables match part by part: the formal kind @f b
    -- c@ of a family result and the kind @k2 k1 k3@ of an equation.
    matchKind quantifiedUniques (TcAppTy function argument) (TcAppTy function' argument') =
      matchKind quantifiedUniques function function' <> matchKind quantifiedUniques argument argument'
    matchKind quantifiedUniques (TcTyCon left formalArguments) (TcTyCon right actualArguments)
      | left == right,
        length formalArguments == length actualArguments =
          Map.unions (zipWith (matchKind quantifiedUniques) formalArguments actualArguments)
    -- See 'typeKindInEnv': @f a@ matches @[Type]@ with @f := []@ and @a := Type@.
    matchKind quantifiedUniques (TcAppTy function argument) (TcTyConApp right actualKinds actualArguments@(_ : _)) =
      matchKind quantifiedUniques function (TcTyConApp right actualKinds (init actualArguments))
        <> matchKind quantifiedUniques argument (last actualArguments)
    -- An actual kind can have the application form of a constructor
    -- application. In @data L (f :: Type -> Type) (x :: f b)@ at @f := Any@,
    -- the formal kind is @Any b@. The kind of the argument for @x@ is the
    -- application of @Any@ to @Type@, and it gives @b@ its value.
    matchKind quantifiedUniques formal@TcTyConApp {} (TcAppTy function argument)
      | actual@TcTyConApp {} <- mkAppTy function argument = matchKind quantifiedUniques formal actual
    matchKind _ _ _ = Map.empty
