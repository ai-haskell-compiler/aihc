{-# LANGUAGE OverloadedStrings #-}

-- | The kinds of type constructors, and the use of a type constructor in a
-- type.
module Aihc.Tc.Kind.Constructor
  ( TvKindEnv,
    constraintTupleType,
    convertTypeLiteral,
    unboxedSumType,
    dataTupleType,
    inferTypeVariable,
    lookupTypeVariable,
    inferTypeConstructor,
    kindedTyConAt,
    kindedPartialTyCon,
    closedDataKind,
    inferBuiltinTypeConstructor,
    knownType,
    inferUnknownType,
    takeVisibleArgumentKinds,
  )
where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Env (TyConInfo (..))
import Aihc.Tc.Kind.Unify (freshKindMeta, instantiateForallKind, kindedTyConUse, listType, listTypeKind, tcTypeKind, unifyKinds)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( BuiltinCon (..),
    Name (..),
    TupleFlavor (..),
    TypeLiteral (..),
    TypePromotion (..),
    UnqualifiedName (..),
    nameText,
    unqualifiedNameText,
  )
import Aihc.Tc.Types
import Control.Monad (replicateM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

type TvKindEnv = Map Text (TyVarId, TcType)

-- | The constraint tuple of some constraints, and its kind @Constraint@.
-- The empty one is what @()@ denotes at kind @Constraint@.
constraintTupleType :: [TcType] -> TcM (TcType, TcType)
constraintTupleType components = do
  kinds <- getKinds
  wiring <- getWiring
  let arity = length components
      tupleKind = foldr KFun (constraintKind kinds) (replicate arity (constraintKind kinds))
  tyCon <- mkWiredTyCon (tcWiringConstraintTupleTyCon wiring arity) tupleKind
  pure (TcTyCon tyCon components, constraintKind kinds)

-- | The type checker's form of a surface type-level literal. The surface
-- form keeps the source spelling beside the value so that a diagnostic can
-- echo it back; the checker keeps only the value, because two spellings of
-- one value are one type.
convertTypeLiteral :: TypeLiteral -> TyLit
convertTypeLiteral literal =
  case literal of
    TypeLitInteger value _ -> TyLitNat value
    TypeLitSymbol value _ -> TyLitSymbol value
    TypeLitChar value _ -> TyLitChar value

-- | Use the wired sum identity and preserve every alternative representation.
unboxedSumType :: [TcType] -> TcM TcType
unboxedSumType types = do
  constructor <- registeredWiredTyCon . (\wiring -> tcWiringUnboxedSumTyCon wiring (length types)) =<< getWiring
  pure (TcTyCon constructor types)

-- | The tuple data type of one flavor over converted component types.
dataTupleType :: TupleFlavor -> [TcType] -> TcM (TcType, TcType)
dataTupleType flavor argumentTypes = do
  let arity = length argumentTypes
  wired <- wiredTupleTyCon flavor arity
  -- The wiring gives the full identity of the tuple type constructor.
  -- A bare name lookup can find a different constructor with the same name.
  tyCon <- registeredWiredTyCon wired
  let tupleType = TcTyCon tyCon argumentTypes
  tupleKind <- tcTypeKind tupleType
  pure (tupleType, tupleKind)

-- | A use of a type variable, and its kind. A use of a variable with a
-- @forall@ kind instantiates the kind, as in GHC. The kind arguments are
-- applications: @w a@ with @w :: forall k. k -> Type@ is @(w \@k) a@. A
-- visible @forall@ waits for its visible argument.
inferTypeVariable :: TvKindEnv -> UnqualifiedName -> TcM (TcType, TcType)
inferTypeVariable tvEnv name = lookupTypeVariable tvEnv name >>= instantiateForallKind

lookupTypeVariable :: TvKindEnv -> UnqualifiedName -> TcM (TcType, TcType)
lookupTypeVariable tvEnv name =
  let n = unqualifiedNameText name
   in case Map.lookup n tvEnv of
        Just (tv, kind) -> do
          -- A variable that a pattern signature bound stands for the type
          -- the signature matched.
          bound <- getTyVarTypes
          pure (Map.findWithDefault (TcTyVar tv) (tvUnique tv) bound, kind)
        Nothing -> inferUnknownType

inferTypeConstructor :: Name -> TcM (TcType, TcType)
inferTypeConstructor name = do
  mInfo <- lookupResolvedTyCon name
  wiring <- getWiring
  let typeTyCon' = tcWiringTypeTyCon wiring
      constraintTyCon' = tcWiringConstraintTyCon wiring
      isWired wired info =
        tyConModuleName (tciTyCon info) == tyConModuleName wired
          && tciName info == tyConName wired
  case mInfo of
    Just info
      | isWired typeTyCon' info ->
          knownType tcWiringTypeTyCon
    Just info
      | isWired constraintTyCon' info ->
          knownType tcWiringConstraintTyCon
    Just info -> kindedTyConUse info
    Nothing
      | nameText name == tyConName typeTyCon' -> knownType tcWiringTypeTyCon
      | nameText name == tyConName constraintTyCon' -> knownType tcWiringConstraintTyCon
      | otherwise -> inferUnknownType

-- | Give a partial type constructor application the kind arguments of its use.
-- A bare promoted data constructor without visible parameters, as @'[]@,
-- also gets them. No argument gives its kind arguments later.
kindedTyConAt :: TcType -> TcType -> TcM TcType
kindedTyConAt useKind ty = do
  found <- kindedPartialTyCon ty
  case found of
    Just (applied, resultKind) -> do
      unifyKinds useKind resultKind
      pure applied
    Nothing -> pure ty

-- | The partial type constructor application with fresh kind arguments,
-- and its kind. The caller must unify that kind with the kind of the use.
-- 'Nothing' when the type is not a partial application of a poly-kinded
-- type constructor.
kindedPartialTyCon :: TcType -> TcM (Maybe (TcType, TcType))
kindedPartialTyCon ty =
  case ty of
    TcTyConApp tyCon [] arguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo of
        Just info
          | ForAll (_ : _) _ _ <- tciKindScheme info,
            length arguments < tciArity info || (null arguments && tyConNamespace tyCon == ResolutionNamespaceTerm) -> do
              (kinded, kind) <- kindedTyConUse info
              let applied = foldl mkAppTy kinded arguments
              resultKind <- if null arguments then pure kind else tcTypeKind applied
              pure (Just (applied, resultKind))
        _ -> pure Nothing
    _ -> pure Nothing

-- | Whether a kind is a closed data kind, as @MessageDirection@. A meta
-- variable of such a kind becomes a variable of a signature, as in GHC.
-- In @SomeMethod :: forall m . SMethod m -> SomeMethod@ of @lsp-types@, the
-- kind of @m@ is @Method f t@, with @f :: MessageDirection@. The
-- constructor quantifies @f@, and each use of the constructor has its own
-- @f@. A kind of the runtime representation keeps its meta, so that its
-- default applies.
closedDataKind :: TcType -> Bool
closedDataKind kind =
  case kind of
    KRuntimeRep -> False
    KLevity -> False
    KVecCount -> False
    KVecElem -> False
    KConstraint -> False
    KTYPE _ -> False
    TcTyConApp tyCon _ _ ->
      tyConNamespace tyCon == ResolutionNamespaceType
        && tyConName tyCon /= "Multiplicity"
        && not (typeMentionsMeta kind)
    _ -> False

-- | A built-in constructor used as a type: @[]@, @(:)@, @(,)@, @(->)@, and
-- their promoted forms such as @\'[]@.  A promoted constructor is a data
-- constructor lifted into the type namespace, so it gets the kind of the
-- data constructor rather than the kind of the type constructor.
inferBuiltinTypeConstructor :: BuiltinCon -> TypePromotion -> TcM (TcType, TcType)
inferBuiltinTypeConstructor builtin promotion =
  case builtin of
    BuiltinList
      | promoted -> do
          -- @\'[]@ has kind @[k]@. The constructor keeps @k@ as its kind
          -- argument, so that the desugarer finds the kind of the use.
          elementKind <- freshKindMeta
          resultKind <- listType elementKind
          tyCon <- wiredTyCon tcWiringNilDataCon resultKind
          pure (kindedTyCon tyCon [elementKind], resultKind)
      | otherwise -> do
          kinds <- getKinds
          tyCon <- wiredTyCon tcWiringListTyCon (KFun (typeKind kinds) (typeKind kinds))
          pure (TcTyCon tyCon [], KFun (typeKind kinds) (typeKind kinds))
    BuiltinCons
      | promoted -> do
          -- @\'(:)@ has kind @k -> [k] -> [k]@.
          elementKind <- freshKindMeta
          listKind <- listType elementKind
          let kind = KFun elementKind (KFun listKind listKind)
          tyCon <- wiredTyCon tcWiringConsDataCon kind
          pure (kindedTyCon tyCon [elementKind], kind)
      | otherwise -> do
          kinds <- getKinds
          let kind = KFun (typeKind kinds) (KFun (listTypeKind (typeKind kinds)) (listTypeKind (typeKind kinds)))
          tyCon <- wiredTyCon tcWiringConsDataCon kind
          pure (TcTyCon tyCon [], kind)
    BuiltinTuple flavor arity
      | promoted -> do
          -- @\'(,)@ has kind @k1 -> k2 -> (k1, k2)@, so the result kind
          -- names the tuple type constructor of the same arity.
          argKinds <- replicateM arity freshKindMeta
          wiredType <- wiredTupleTyCon flavor arity
          kinds <- getKinds
          tupleTyCon <- mkWiredTyCon wiredType (foldr KFun (typeKind kinds) (replicate arity (typeKind kinds)))
          let resultKind = TcTyCon tupleTyCon argKinds
              kind = foldr KFun resultKind argKinds
          wiredData <- wiredTupleDataCon flavor arity
          tyCon <- mkWiredTyCon wiredData kind
          pure (kindedTyCon tyCon argKinds, kind)
      | otherwise -> do
          kinds <- getKinds
          wired <- wiredTupleTyCon flavor arity
          let argKinds = replicate arity (typeKind kinds)
              kind = foldr KFun (typeKind kinds) argKinds
          knownWiredType wired kind
    BuiltinArrow -> do
      kinds <- getKinds
      let kind = KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds))
      arrow <- arrowType
      pure (arrow, kind)
  where
    promoted = promotion == Promoted

-- | A type constructor of kind @Type@ whose identity comes from the
-- wiring tables.
knownType :: (TcWiring -> TyCon) -> TcM (TcType, TcType)
knownType select = do
  kinds <- getKinds
  let kind = typeKind kinds
  tyCon <- wiredTyCon select kind
  pure (TcTyCon tyCon [], kind)

-- | The same, for an identity already taken from the wiring.
knownWiredType :: TyCon -> TcType -> TcM (TcType, TcType)
knownWiredType wired kind = do
  tyCon <- mkWiredTyCon wired kind
  pure (TcTyCon tyCon [], kind)

inferUnknownType :: TcM (TcType, TcType)
inferUnknownType = do
  kind <- freshKindMeta
  ty <- freshMetaTvOfKind kind
  pure (ty, kind)

-- | The kinds of the first visible arguments of a type constructor kind.
takeVisibleArgumentKinds :: Int -> TcType -> [TcType]
takeVisibleArgumentKinds = go
  where
    go remaining (KFun argument result)
      | remaining > 0 = argument : go (remaining - 1) result
    go _ _ = []
