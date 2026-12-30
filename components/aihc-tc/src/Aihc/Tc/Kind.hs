{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Aihc.Tc.Kind
  ( TvKindEnv,
    quantifiableKind,
    closedDataKind,
    typeVariableUniques,
    instanceHeadArguments,
    ParamInfo (..),
    checkSurfaceType,
    checkRuntimeType,
    floatResultQuantifiers,
    floatResultQuantifiersFrom,
    sigmaRequiredSlots,
    substituteAvoidingCapture,
    substitutePredAvoidingCapture,
    unboxedSumType,
    convertSurfaceTypeWithKinds,
    defaultKindMetas,
    deferKindMetas,
    freeTypeVars,
    freshKindMeta,
    bindKindMeta,
    classPredicateArgKinds,
    checkClassArguments,
    makeParamEnv,
    makeParamEnvWith,
    sigToScheme,
    patSynSigToScheme,
    hasWildcardType,
    hasExtraConstraintsWildcard,
    isWildcardContext,
    flattenSurfaceContext,
    splitSigma,
    explicitForallNames,
    scopedSigTyVars,
    standaloneKindSigToScheme,
    completeHeaderKindScheme,
    prenexKindForallsFrom,
    prenexPolytype,
    surfaceContextToPreds,
    takeVisibleArgumentKinds,
    expandResultKindArrows,
    hasPendingSynonymResult,
    tyConKindFromParams,
    tyConKindFromParamsWith,
    inlineDeclaredKind,
    runtimeRepOrLifted,
    tcTypeKind,
    kindedTyConAt,
    kindedPartialTyCon,
    kindedTyConUse,
    settleFamilyResultKindUses,
    refineGivenTyVarKinds,
    refineKeptKindArguments,
    givenKindEqualities,
    rewriteGivenKind,
    unifyKinds,
    unifyKindsAt,
    surfaceTypeSpan,
    zonkKind,
    zonkKinds,
    kindNeedsZonkIn,
    anyKindNeedsZonkIn,
    expandTcTypeSynonyms,
    kindMentionsMeta,
    predicateKindsMentionMeta,
  )
where

import Aihc.Resolve (ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotated (..))
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..), TypeSynonymInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Instantiate (Instantiation (..), instantiate, instantiateWithArgs)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (normalizeFamilyPred, occursOutsideFamilies, reclassifyIrreduciblePred, reduceTypeFamilies, isTypeFamilyTyCon, typeMentionsFamily)
import Aihc.Tc.Syntax
  ( ArrowKind (..),
    BuiltinCon (..),
    ForallTelescope (..),
    ForallVis (..),
    Name (..),
    NameType (..),
    SourceSpan,
    TupleFlavor (..),
    TyVarBSpecificity (..),
    TyVarBinder (..),
    Type (..),
    TypeLiteral (..),
    TypePromotion (..),
    UnqualifiedName (..),
    knownSourceSpan,
    forallTelescopeBinders,
    nameResolved,
    nameText,
    peelTypeHead,
    tyVarBinderKind,
    tyVarBinderName,
    unqualifiedNameText,
  )
import Aihc.Tc.Types
import Control.Applicative ((<|>))
import Control.Monad (foldM, forM_, replicateM, when, zipWithM, zipWithM_, (>=>))
import Data.IntMap.Lazy qualified as LazyIntMap
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (find, mapAccumL, nub, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

type TvKindEnv = Map Text (TyVarId, TcType)

data ParamInfo = ParamInfo
  { paramName :: !Text,
    paramTyVar :: !TyVarId,
    paramKind :: !TcType
  }
  deriving (Show)

-- | Convert a signature to a type scheme. A free type variable that is a
-- lexically scoped type variable refers to that variable and is not
-- quantified again.
sigToScheme :: Type -> TcM TypeScheme
sigToScheme = signatureScheme True

-- | The scheme of a pattern synonym signature. Its provided context follows
-- the required context, thus it stays in the body.
patSynSigToScheme :: Type -> TcM TypeScheme
patSynSigToScheme = signatureScheme False

signatureScheme :: Bool -> Type -> TcM TypeScheme
signatureScheme floatResult ty = do
  scoped <- getScopedTyVars
  let (explicitBinders, context, body) = splitSigma ty
      freeVars = filter (`Map.notMember` scoped) (freeTypeVars ty)
  rawTvs <- mapM freshSkolemTv freeVars
  kinds <- mapM (const freshKindMeta) freeVars
  let implicitTvs = zipWith setTyVarKind kinds rawTvs
  let implicitEnv = scoped <> Map.fromList (zip freeVars (zip implicitTvs kinds))
  explicitParams <- makeParamEnvWith implicitEnv explicitBinders
  -- The binder of a visible @forall@ keeps its slot. See 'tvRequiredSlot'.
  let explicitSlots = sigmaRequiredSlots ty
      explicitTvs = zipWith setTyVarRequiredSlot explicitSlots (map paramTyVar explicitParams)
      -- A binder written as @forall {k}@ is inferred, as in GHC: a visible
      -- type application skips it.
      inferredTvs = [tyVar | (binder, tyVar) <- zip explicitBinders explicitTvs, tyVarBinderSpecificity binder == TyVarBInferred]
      specifiedTvs = [tyVar | (binder, tyVar) <- zip explicitBinders explicitTvs, tyVarBinderSpecificity binder == TyVarBSpecified]
      -- An explicit binder shadows a scoped type variable of the same
      -- name: in @inner :: forall r. r -> Box r@ under an enclosing
      -- @forall r.@, the @r@ of @inner@ is a new variable. 'Map.union'
      -- prefers its left argument.
      tvEnv =
        Map.fromList
          [ (paramName param, (paramTyVar param, paramKind param))
          | param <- explicitParams
          ]
          <> implicitEnv
  checkedBody <- checkRuntimeType tvEnv body
  -- The extra-constraints wildcard of a partial signature, as in @_ =>
  -- a@, names no predicate. The binding is inferred, and the inference
  -- gives the predicates that the wildcard stands for.
  preds <- surfaceContextToPreds tvEnv (filter (not . isWildcardItem) (flattenSurfaceContext context))
  let (floatedTvs, floatedPreds, tcTy)
        | floatResult = floatResultContextsFrom (length (catMaybes explicitSlots)) checkedBody
        | otherwise = ([], [], checkedBody)
      -- The scheme records where each moved context was (see
      -- 'schemePredDepths').
      depths = map (const 0) preds <> map snd floatedPreds
  pure (withPredDepths depths (Scheme inferredTvs (implicitTvs <> specifiedTvs <> floatedTvs) (preds <> map fst floatedPreds) tcTy))

-- | Move the quantifiers and contexts of a function result to the front of
-- the type. A type synonym can put them there: with @type Action a =
-- forall m. Monad m => m a@, the signature @Bool -> Action Bool@ is
-- @forall m. Monad m => Bool -> m Bool@. The binding is then checked like
-- a signature that has the quantifiers at the front.
floatResultQuantifiers :: TcType -> ([TyVarId], [Pred], TcType)
floatResultQuantifiers ty =
  let (tyVars, predicates, body) = floatResultContexts ty
   in (tyVars, map fst predicates, body)

-- | 'floatResultQuantifiers' for a type that comes after a number of
-- visible arguments. See 'floatResultContextsFrom'.
floatResultQuantifiersFrom :: Int -> TcType -> ([TyVarId], [Pred], TcType)
floatResultQuantifiersFrom slot ty =
  let (tyVars, predicates, body) = floatResultContextsFrom slot ty
   in (tyVars, map fst predicates, body)

-- | 'floatResultQuantifiers' with the depth of each predicate: the number
-- of arguments that come before its context in the type.
floatResultContexts :: TcType -> ([TyVarId], [(Pred, Int)], TcType)
floatResultContexts = floatResultContextsFrom 0

-- | 'floatResultContexts' for a type that comes after a number of visible
-- arguments. The binder of a visible @forall@ gets its slot: the number of
-- visible arguments before it (see 'tvRequiredSlot'). Thus the move to the
-- front keeps the position of the argument.
floatResultContextsFrom :: Int -> TcType -> ([TyVarId], [(Pred, Int)], TcType)
floatResultContextsFrom = go 0
  where
    go :: Int -> Int -> TcType -> ([TyVarId], [(Pred, Int)], TcType)
    go depth slot ty =
      case ty of
        TcForAllTy tyVar inner
          | tvVisible tyVar ->
              let (tyVars, predicates, body) = go depth (slot + 1) inner
               in (setTyVarRequiredSlot (Just slot) tyVar : tyVars, predicates, body)
          | otherwise ->
              let (tyVars, predicates, body) = go depth slot inner
               in (tyVar : tyVars, predicates, body)
        TcQualTy predicates inner ->
          let (tyVars, morePredicates, body) = go depth slot inner
           in (tyVars, map (,depth) predicates <> morePredicates, body)
        TcFunTy argument result ->
          let (tyVars, predicates, body) = go (depth + 1) (slot + 1) result
           in (tyVars, predicates, TcFunTy argument body)
        _ -> ([], [], ty)

-- | Put a polytype in prenex form, as 'floatResultQuantifiers' does for a
-- signature. A function argument of type @forall a. C a => a -> forall b.
-- C b => b -> r@ then has the type @forall a b. (C a, C b) => a -> b -> r@.
-- A binding with this signature has the same type, thus it can be the
-- argument. The polytype arguments of the type get the same form.
--
-- A kind keeps its written form, as in GHC. The kinds @forall j. j ->
-- forall k. k -> Type@ and @forall j k. j -> k -> Type@ are different.
prenexPolytype :: TcType -> TcType
prenexPolytype ty
  | resultIsKind ty = ty
  | otherwise = prenexTermType ty

-- | Whether the last result of a function type is the kind of types or of
-- constraints. Then the function type is a kind.
resultIsKind :: TcType -> Bool
resultIsKind ty =
  case ty of
    TcForAllTy _ body -> resultIsKind body
    TcFunTy _ result -> resultIsKind result
    KTYPE _ -> True
    KConstraint -> True
    _ -> False

prenexTermType :: TcType -> TcType
prenexTermType ty =
  let (tyVars, predicates, body) = floatResultQuantifiers (prenexArguments ty)
      qualified
        | null predicates = body
        | otherwise = TcQualTy predicates body
   in foldr TcForAllTy qualified tyVars

-- | Put each polytype argument of a function type in prenex form.
prenexArguments :: TcType -> TcType
prenexArguments ty =
  case ty of
    TcFunTy argument result -> TcFunTy (prenexPolytype argument) (prenexArguments result)
    TcForAllTy tyVar body -> TcForAllTy tyVar (prenexArguments body)
    TcQualTy predicates body -> TcQualTy predicates (prenexArguments body)
    _ -> ty

-- | Whether a signature contains a partial-signature wildcard.
hasWildcardType :: Type -> Bool
hasWildcardType ty =
  case ty of
    TWildcard -> True
    TApp f a -> hasWildcardType f || hasWildcardType a
    TFun _ a b -> hasWildcardType a || hasWildcardType b
    TParen inner -> hasWildcardType inner
    TSourceSpan _ inner -> hasWildcardType inner
    TContext preds inner -> any hasWildcardType preds || hasWildcardType inner
    TForall _ inner -> hasWildcardType inner
    TTuple _ _ _ args -> any hasWildcardType args
    TList _ _ args -> any hasWildcardType args
    _ -> False

-- | Whether the outer context of a partial signature has the wildcard
-- @_@ as an item, as in @(Show a, _) => a -> String@. GHC calls this item
-- the extra-constraints wildcard. It stands for the constraints that the
-- binding needs and that the signature does not write.
hasExtraConstraintsWildcard :: Type -> Bool
hasExtraConstraintsWildcard ty =
  let (_, context, _) = splitSigma ty
   in any isWildcardItem (flattenSurfaceContext context)

-- | Whether a context is the one wildcard @_@ or @(_)@. A standalone
-- deriving declaration with this context gets the inferred context, as a
-- deriving clause gets it. GHC permits only this one wildcard there.
isWildcardContext :: [Type] -> Bool
isWildcardContext context =
  case context of
    [item] -> isWildcardItem item
    _ -> False

isWildcardItem :: Type -> Bool
isWildcardItem ty =
  case ty of
    TWildcard -> True
    TSourceSpan _ inner -> isWildcardItem inner
    TParen inner -> isWildcardItem inner
    _ -> False

-- | The names of the variables of the explicit outer @forall@ of a
-- signature.
explicitForallNames :: Type -> [Text]
explicitForallNames ty = map tyVarBinderName (fst (splitForalls ty))

-- | The type variables that a signature scopes over its binding. Only the
-- variables of an explicit outer @forall@ scope, as in GHC. The given
-- variables are the opened variables of the checked scheme; they keep the
-- source names.
--
-- The scheme can also hold a variable with the same name after the outer
-- variables. The prenex form floats it out of a synonym, as the @i@ of
-- @type Lens s t a b = forall p i. ...@ in @forall i. C i => Lens s t a
-- b@. The outer variable comes first, and only it scopes.
--
-- The scheme can hold an invented kind variable before the outer
-- variables. Its name can be the name of an outer variable: in @forall k1
-- k2 v1 v2. ...@ with two open kinds, the invented kind variables are
-- @k0@ and @k1@. The outer variables are in the scheme in the order of
-- the @forall@, one after the other. Thus the scope starts at the first
-- place where the names of the scheme variables are the explicit names.
scopedSigTyVars :: [Text] -> [TyVarId] -> Map Text (TyVarId, TcType)
scopedSigTyVars explicitNames tyVars =
  Map.fromListWith
    (\_ outer -> outer)
    [ (tvName tyVar, (tyVar, tvKind tyVar))
    | tyVar <- fromMaybe tyVars (find explicitRun (tails tyVars)),
      tvName tyVar `elem` explicitNames
    ]
  where
    explicitRun candidates =
      not (null explicitNames) && map tvName (take (length explicitNames) candidates) == explicitNames

-- | The items of a written context, without the empty constraint @()@.
-- @()@ is the empty constraint tuple and gives no predicate. The parser
-- can give it as a unit tuple item or as the unit type constructor, for
-- example in @() =>@, @(()) =>@, and in the pattern synonym form
-- @() => provided =>@. A constraint tuple item, as in @((), Eq a) =>@,
-- gives its components.
flattenSurfaceContext :: [Type] -> [Type]
flattenSurfaceContext = concatMap flattenItem
  where
    flattenItem ty =
      case ty of
        TSourceSpan _ inner -> flattenItem inner
        TParen inner -> flattenItem inner
        TTuple _ Boxed Unpromoted items -> concatMap flattenItem items
        TCon name _ | nameText name == "()" -> []
        _ -> [ty]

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

-- | The predicates of a written context. The empty constraint @()@ gives
-- no predicate, also when a constraint synonym expands to it.
surfaceContextToPreds :: TvKindEnv -> [Type] -> TcM [Pred]
surfaceContextToPreds tvEnv context =
  concat <$> mapM (surfacePredToPreds tvEnv) (flattenSurfaceContext context)

-- | The kind scheme of a declaration header with a complete kind (a CUSK
-- in GHC): each parameter has a kind annotation, and the result kind is
-- known. The free variables of the annotations are the implicit kind
-- binders, as for a standalone kind signature. Each use of the constructor
-- instantiates the scheme, also in its own recursive group.
completeHeaderKindScheme :: [Type] -> TcType -> TcM TypeScheme
completeHeaderKindScheme annotations result = do
  let freeVars = nub (concatMap freeTypeVars annotations)
  rawTyVars <- mapM freshSkolemTv freeVars
  implicitKinds <- mapM (const freshKindMeta) freeVars
  let tyVars = zipWith setTyVarKind implicitKinds rawTyVars
      tyVarEnv = Map.fromList [(tvName tyVar, (tyVar, tvKind tyVar)) | tyVar <- tyVars]
  kinds <- mapM (kindFromSurfaceType tyVarEnv) annotations
  binders <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) tyVars
  body <- zonkKind (foldr KFun result kinds)
  pure (specifiedScheme binders [] body)

standaloneKindSigToScheme :: Type -> TcM TypeScheme
standaloneKindSigToScheme ty = do
  let (explicitBinders, bodyType) = splitForalls ty
      freeVars = freeTypeVars ty
  rawTyVars <- mapM freshSkolemTv freeVars
  implicitKinds <- mapM (const freshKindMeta) freeVars
  let implicitTyVars = zipWith setTyVarKind implicitKinds rawTyVars
      implicitEnv = Map.fromList [(tvName tyVar, (tyVar, tvKind tyVar)) | tyVar <- implicitTyVars]
  explicitParams <- makeParamEnvWith implicitEnv explicitBinders
  let explicitTyVars = map paramTyVar explicitParams
      tyVarEnv =
        implicitEnv
          <> Map.fromList
            [ (paramName param, (paramTyVar param, paramKind param))
            | param <- explicitParams
            ]
  -- The scheme is zonked: a use instantiates only its binders, and a
  -- solved meta in the body, as a kind argument of an application, would
  -- be one meta for each use.
  zonkSignatureScheme
    =<< if hasVisibleForall ty
      then do
        (spineTyVars, marks, body) <- visibleDependentKind implicitEnv 0 ty
        pure (specifiedScheme (implicitTyVars <> spineTyVars) marks body)
      else do
        body <- kindFromSurfaceType tyVarEnv bodyType
        let (nestedTyVars, marks, body') = prenexKindForallsFrom 0 body
        -- A binder written as @forall {k}@ is inferred, as in GHC: a
        -- visible type application skips it.
        let inferredTyVars = [tyVar | (binder, tyVar) <- zip explicitBinders explicitTyVars, tyVarBinderSpecificity binder == TyVarBInferred]
            specifiedTyVars = [tyVar | (binder, tyVar) <- zip explicitBinders explicitTyVars, tyVarBinderSpecificity binder /= TyVarBInferred]
        pure (Scheme inferredTyVars (implicitTyVars <> specifiedTyVars <> nestedTyVars) marks body')
  where
    zonkSignatureScheme (Scheme inferred specified predicates body) =
      Scheme <$> mapM zonkBinder inferred <*> mapM zonkBinder specified <*> mapM zonkMark predicates <*> zonkKind body
    zonkBinder tyVar = (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)
    -- A mark of a visible dependent binder names the binder. The binder
    -- in the mark and in the binder list must stay the same variable.
    zonkMark predicate =
      case predicate of
        EqPred (TcTyVar binder) position -> (`EqPred` position) . TcTyVar <$> zonkBinder binder
        EqPred position (TcTyVar binder) -> EqPred position . TcTyVar <$> zonkBinder binder
        _ -> pure predicate
    -- Whether the result spine of the signature has a visible dependent
    -- binder, as @forall (a :: Type) -> TYPE (Rep a)@.
    hasVisibleForall signature =
      case peelTypeHead signature of
        TForall (ForallTelescope ForallVisible _) _ -> True
        TForall _ inner -> hasVisibleForall inner
        TFun _ _ result -> hasVisibleForall result
        _ -> False

-- | The kind of a standalone kind signature with a visible dependent
-- binder. Each binder of the result spine becomes a binder of the scheme.
-- A visible binder is also one visible argument, and the scheme gets a
-- mark for it (see 'visibleDependentPred'). The position is the count of
-- the visible arguments before this part of the signature.
visibleDependentKind :: TvKindEnv -> Int -> Type -> TcM ([TyVarId], [Pred], TcType)
visibleDependentKind tvEnv position ty =
  case peelTypeHead ty of
    TForall telescope@(ForallTelescope visibility _) inner -> do
      params <- makeParamEnvWith tvEnv (forallTelescopeBinders telescope)
      -- A binder shadows an outer variable of the same name.
      let tvEnv' = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- params] <> tvEnv
          tyVars = map paramTyVar params
      case visibility of
        ForallVisible -> do
          (innerTyVars, marks, body) <- visibleDependentKind tvEnv' (position + length params) inner
          pure
            ( tyVars <> innerTyVars,
              zipWith visibleDependentPred [position ..] tyVars <> marks,
              foldr (KFun . paramKind) body params
            )
        ForallInvisible -> do
          (innerTyVars, marks, body) <- visibleDependentKind tvEnv' position inner
          pure (tyVars <> innerTyVars, [nestedKindPred position tyVar | position > 0, tyVar <- tyVars] <> marks, body)
    TFun _ argument result -> do
      argumentKind <- kindFromSurfaceType tvEnv argument
      (tyVars, marks, body) <- visibleDependentKind tvEnv (position + 1) result
      pure (tyVars, marks, KFun argumentKind body)
    _ -> do
      body <- kindFromSurfaceType tvEnv ty
      pure (prenexKindForallsFrom position body)

-- | Expand a type synonym in the result of a kind when the expansion is a
-- kind arrow. The arrows of a kind give the visible arguments of a type
-- constructor. With @type Fun a b = a -> b -> Type@, the kind @(a -> b) ->
-- Fun a b@ has three visible arguments. A result synonym that does not
-- expand to an arrow, as @Type@, stays as it is. A synonym whose body is not
-- registered yet also stays as it is (see 'hasPendingSynonymResult').
expandResultKindArrows :: TcType -> TcM TcType
expandResultKindArrows kind =
  case kind of
    TcForAllTy tyVar body -> TcForAllTy tyVar <$> expandResultKindArrows body
    TcFunTy argument result -> TcFunTy argument <$> expandResultKindArrows result
    TcTyConApp {} -> do
      expanded <- expandTcTypeSynonyms Set.empty kind
      case expanded of
        TcFunTy {} -> expandResultKindArrows expanded
        TcForAllTy {} -> expandResultKindArrows expanded
        _ -> pure kind
    _ -> pure kind

-- | Whether the result of a kind is a type synonym whose body is not
-- registered yet. The headers of a declaration group come before the
-- synonym bodies of the group. Thus, a header cannot expand such a result.
hasPendingSynonymResult :: TcType -> TcM Bool
hasPendingSynonymResult kind =
  case kind of
    TcForAllTy _ body -> hasPendingSynonymResult body
    TcFunTy _ result -> hasPendingSynonymResult result
    TcTyConApp tyCon _ _ -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      pure $ case maybeInfo >>= tciTypeSynonym of
        Just synonym -> isNothing (tsiBody synonym)
        Nothing -> False
    _ -> pure False

-- | Move the nested foralls of a kind to the front. The result has a mark
-- for each variable that comes after a visible argument (see
-- 'nestedKindPred'). The number is the count of the visible arguments
-- before the kind.
prenexKindForallsFrom :: Int -> TcType -> ([TyVarId], [Pred], TcType)
prenexKindForallsFrom position kind =
  case kind of
    TcForAllTy tyVar body ->
      let (tyVars, marks, body') = prenexKindForallsFrom position body
       in (tyVar : tyVars, [nestedKindPred position tyVar | position > 0] <> marks, body')
    TcFunTy argument result ->
      let (tyVars, marks, result') = prenexKindForallsFrom (position + 1) result
       in (tyVars, marks, TcFunTy argument result')
    _ -> ([], [], kind)

checkSurfaceType :: TvKindEnv -> Type -> TcType -> TcM TcType
checkSurfaceType tvEnv ty expected = do
  -- @()@ is the unit type at kind 'Type' and the empty constraint tuple at
  -- kind 'Constraint', and @(c1, c2)@ is a pair or a constraint tuple.
  -- Only the expected kind tells them apart, so a boxed tuple checked
  -- against 'Constraint' is converted here; 'convertTupleType' has no
  -- expectation to consult and reads the kinds of the components instead.
  kinds <- getKinds
  expected' <- zonkKind expected
  case peelTypeHead ty of
    TTuple _ Boxed _ items | expected' == constraintKind kinds -> do
      components <- mapM (\item -> checkSurfaceType tvEnv item (constraintKind kinds)) items
      fst <$> constraintTupleType components
    -- A wildcard stands for a type of whatever kind is expected. Converting
    -- it without the expectation would give it a fresh @TYPE rep@ instead,
    -- which is wrong wherever the expected kind is not a kind of values:
    -- @Assert 'True _ = ()@ has a wildcard at kind 'Constraint'.
    TWildcard -> freshMetaTvOfKind expected'
    _ | TcForAllTy {} <- expected' -> checkForallKind tvEnv ty expected'
    _ -> do
      (tcTy, actual) <- convertSurfaceTypeWithKinds tvEnv ty
      unifyKindsAt (surfaceTypeSpan ty) expected actual
      pure tcTy

-- | Check a type against a @forall@ kind, as the argument of a class
-- parameter @w :: forall k. k -> Type@. The check opens the kind with new
-- rigid variables. The type then takes these variables as its last kind
-- arguments (see 'typeAbstraction'). A type that uses one of the variables
-- at another place does not have the @forall@ kind.
checkForallKind :: TvKindEnv -> Type -> TcType -> TcM TcType
checkForallKind tvEnv ty expected = do
  (binders, converted) <-
    if hasNestedForall expected || hasVisibleBinder expected
      then do
        (opened, actual) <- convertSurfaceTypeWithKinds tvEnv ty
        actualKind <- zonkKind actual
        case actualKind of
          -- A variable of an equation without a kind annotation, as the @f@
          -- of @ElimN p ('S x) z f = Apply (f x) (ElimN p x z f)@, gets the
          -- kind of the parameter.
          TcMetaTv {} | hasVisibleBinder expected -> do
            unifyKindsAt (surfaceTypeSpan ty) expected actualKind
            pure ([], opened)
          _ -> openAgainst opened actualKind expected
      else do
        (binders, body) <- openForallKind expected
        converted <- checkSurfaceType tvEnv ty body
        pure (binders, converted)
  lookupKind <- getKindLookup
  applied <- zonkKind converted
  isFamily <- maybe False ((== TypeFamilyTyCon) . tciFlavor) <$> headInfo applied
  case typeAbstraction lookupKind binders applied of
    Just abstraction | not isFamily, not (hasFinalVisibleBinder abstraction) -> pure abstraction
    _ -> do
      actual <- tcTypeKind applied
      emitError (surfaceTypeSpan ty) (KindMismatch expected actual)
      -- The result has the expected kind, so its uses give no more errors.
      pure (foldr TcForAllTy applied binders)
  where
    headInfo converted =
      case converted of
        TcTyConApp tyCon _ _ -> lookupTyConByIdentity tyCon
        _ -> pure Nothing
    hasNestedForall kind =
      case kind of
        TcForAllTy _ body -> hasNestedForall body
        TcFunTy _ result -> hasForall result
        _ -> False
    hasForall kind =
      case kind of
        TcForAllTy {} -> True
        TcFunTy _ result -> hasForall result
        _ -> False
    hasVisibleBinder kind =
      case kind of
        TcForAllTy binder body -> tvVisible binder || hasVisibleBinder body
        _ -> False
    -- There are no type-level functions, thus an abstraction over a last
    -- visible argument is not a type.
    hasFinalVisibleBinder abstraction =
      case abstraction of
        TcForAllTy _ body@TcForAllTy {} -> hasFinalVisibleBinder body
        TcForAllTy binder _ -> tvVisible binder
        _ -> False
    -- Open a kind with a @forall@ after a visible argument, as @forall j. j
    -- -> forall k. k -> Type@. The type takes a new rigid variable for each
    -- argument before the last @forall@. The kind of a type constructor has
    -- all its @forall@s at the front, thus the constructor already has its
    -- kind arguments. A type variable takes them one by one.
    openAgainst converted actual kind =
      case kind of
        TcForAllTy binder body -> do
          variable <- copyTyVarVisibility binder <$> freshSkolemTvOfKind (tvName binder) (tvKind binder)
          case actual of
            TcForAllTy actualBinder _ -> unifyKindsAt (surfaceTypeSpan ty) (tvKind binder) (tvKind actualBinder)
            TcFunTy domain _ | tvVisible binder -> unifyKindsAt (surfaceTypeSpan ty) (tvKind binder) domain
            _ -> pure ()
          let opened = applySubst (Map.singleton (tvUnique binder) (TcTyVar variable)) body
              (converted', actual') =
                case actual of
                  TcForAllTy actualBinder actualBody ->
                    (mkAppTy converted (TcTyVar variable), applySubst (Map.singleton (tvUnique actualBinder) (TcTyVar variable)) actualBody)
                  -- A type constructor takes a visible argument here.
                  TcFunTy _ actualResult
                    | tvVisible binder ->
                        (mkAppTy converted (TcTyVar variable), actualResult)
                  _ -> (converted, actual)
          (variables, final) <- openAgainst converted' actual' opened
          pure (variable : variables, final)
        TcFunTy domain result
          | hasForall result,
            TcFunTy actualDomain actualResult <- actual -> do
              unifyKindsAt (surfaceTypeSpan ty) domain actualDomain
              variable <- freshSkolemTvOfKind "a" domain
              (variables, final) <- openAgainst (mkAppTy converted (TcTyVar variable)) actualResult result
              pure (variable : variables, final)
        _ -> do
          unifyKindsAt (surfaceTypeSpan ty) kind actual
          pure ([], converted)

-- | Replace the outer binders of a @forall@ kind with new rigid variables.
openForallKind :: TcType -> TcM ([TyVarId], TcType)
openForallKind kind =
  case kind of
    TcForAllTy binder body -> do
      variable <- freshSkolemTvOfKind (tvName binder) (tvKind binder)
      (variables, opened) <- openForallKind (applySubst (Map.singleton (tvUnique binder) (TcTyVar variable)) body)
      pure (variable : variables, opened)
    _ -> pure ([], kind)

-- | The source span of a surface type, when its annotations give one.
surfaceTypeSpan :: Type -> Maybe SourceSpan
surfaceTypeSpan ty =
  case ty of
    TSourceSpan ann inner -> knownSourceSpan ann <|> surfaceTypeSpan inner
    TParen inner -> surfaceTypeSpan inner
    _ -> Nothing

-- | Check that a surface type is a value-bearing type of kind @TYPE rep@.
-- Unconstrained kind metas default to lifted representation; explicitly
-- unlifted types retain their fixed representation.
checkRuntimeType :: TvKindEnv -> Type -> TcM TcType
checkRuntimeType tvEnv ty = do
  converted <- convertSurfaceTypeWithKinds tvEnv ty
  requireRuntimeKind ty converted

-- | Require that a converted type has the kind @TYPE rep@. An open kind
-- becomes 'Type'. A given kind equality can show the kind: with the given
-- @k1 ~ Type@ the argument @r@ of @r -> IO ()@ with @r :: k1@ is a runtime
-- type.
requireRuntimeKind :: Type -> (TcType, TcType) -> TcM TcType
requireRuntimeKind ty (tcTy, actual) = do
  kinds <- getKinds
  actual' <- zonkKind actual >>= refineGivenKind
  case actual' of
    KTYPE {} -> pure tcTy
    KMeta unique -> bindKindMetaAt (surfaceTypeSpan ty) unique (typeKind kinds) >> pure tcTy
    _ -> emitError (surfaceTypeSpan ty) (KindMismatch (typeKind kinds) actual') >> pure tcTy

-- | Keep the kind arguments of an annotated type family application when
-- its visible arguments do not give them. In servant's
-- @Break (NoGeneric routes :: Type) a@, the family @NoGeneric ::
-- forall k. (Type -> Type) -> k@ gets @k@ only from the annotation. The
-- application does not keep its kind arguments (see 'kindedTyConUse'),
-- and the place of the type gives no kind: the parameter of @Break@ is
-- poly-kinded. Thus the annotation is the last place that knows the kind.
--
-- The kind arguments are kept only when the annotation gives each of them
-- without a meta variable. Otherwise the application stays as it is.
annotatedFamilyKinds :: TyCon -> [TcType] -> TcType -> TcType -> TcM TcType
annotatedFamilyKinds tyCon arguments annotated application = do
  found <- lookupTyConByIdentity tyCon
  case found of
    Just info
      | tciFlavor info == TypeFamilyTyCon,
        hasResultOnlyKindVariable (tciKindScheme info) (length arguments),
        not (typeMentionsMeta annotated) -> do
          kinds <- getKinds
          lookupKind <- getKindLookup
          zonkedArguments <- mapM zonkKind arguments
          let ForAll variables _ _ = tciKindScheme info
              kindArguments = do
                checked <- either (const Nothing) Just (typeApplicationKindsWith kinds lookupKind tyCon zonkedArguments (Just annotated))
                mapM (\variable -> Map.lookup (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables
          pure $ case kindArguments of
            Just kindArguments'
              | not (any typeMentionsMeta kindArguments') -> TcTyConApp tyCon kindArguments' arguments
            _ -> application
    _ -> pure application

convertSurfaceTypeWithKinds :: TvKindEnv -> Type -> TcM (TcType, TcType)
convertSurfaceTypeWithKinds tvEnv ty = do
  expanded <- expandTypeSynonym tvEnv (peelTypeHead ty)
  case expanded of
    -- The expansion substitutes the arguments into the checked body of the
    -- synonym. Thus an argument can put a polytype in an argument position
    -- that the conversion did not see.
    Just (expandedType, expandedKind) -> pure (prenexArguments expandedType, expandedKind)
    Nothing -> convertNonSynonymTypeWithKinds tvEnv (peelTypeHead ty)

convertNonSynonymTypeWithKinds :: TvKindEnv -> Type -> TcM (TcType, TcType)
convertNonSynonymTypeWithKinds tvEnv ty = do
  kinds <- getKinds
  case ty of
    TSourceSpan _ inner -> convertSurfaceTypeWithKinds tvEnv inner
    TVar name ->
      inferTypeVariable tvEnv name
    TCon name _ ->
      inferTypeConstructor name
    TBuiltinCon builtin promotion ->
      inferBuiltinTypeConstructor builtin promotion
    TStar {} ->
      knownType tcWiringTypeTyCon
    TApp f a -> do
      function <- convertApplicationHead tvEnv f
      applyOneArgument tvEnv function a
    TTypeApp {}
      | (TCon name _, kindArguments@(_ : _)) <- kindApplicationSpine ty -> do
          -- A visible kind application, as @Maybe# \@r a@, gives the
          -- specified kind variables of the constructor in order. The use
          -- keeps these variables as its kind arguments. An inferred
          -- variable, as @k@ of @type T :: forall {k} (a :: k). Type@, takes
          -- no visible argument.
          (function, kind) <- inferTypeConstructor name
          maybeInfo <- lookupResolvedTyCon name
          let inferredCount = maybe 0 (length . typeSchemeInferred . tciKindScheme) maybeInfo
              instantiated =
                case function of
                  TcKindedTyCon _ instantiation -> instantiation
                  TcTyConApp _ instantiation [] -> instantiation
                  _ -> []
              specified = drop inferredCount instantiated
          if length kindArguments <= length specified
            then do
              zipWithM_ (applyKindArgument tvEnv) specified kindArguments
              (,) <$> zonkKind function <*> zonkKind kind
            else do
              emitError (surfaceTypeSpan ty) (OtherError ("too many kind arguments for " <> T.unpack (nameText name)))
              pure (function, kind)
    -- A visible kind application of a variable with a @forall@ kind, as @w
    -- \@k a@ with @w :: forall k. k -> Type@.
    TTypeApp {}
      | (TVar name, kindArguments) <- kindApplicationSpine ty,
        Just (tyVar, _) <- Map.lookup (unqualifiedNameText name) tvEnv,
        TcForAllTy {} <- tvKind tyVar ->
          lookupTypeVariable tvEnv name >>= applyForallKindArguments tvEnv kindArguments
    TTypeApp f a -> do
      function <- convertSurfaceTypeWithKinds tvEnv f
      applyOneArgument tvEnv function a
    TInfix lhs name promotion rhs -> do
      operator <-
        case typeVariableOperator name promotion of
          Just variable -> inferTypeVariable tvEnv variable
          Nothing -> inferTypeConstructor name
      applySurfaceTypeArguments tvEnv operator [lhs, rhs]
    TFun arrow a b -> do
      -- The multiplicity of @a %m -> b@ has the kind 'Multiplicity'. The
      -- type of the arrow does not keep it, but its kind can fix the kind
      -- of a variable, as @p@ in @forall p. a %p -> b@.
      case arrow of
        -- 'checkSurfaceType' gives a wildcard, as in @a %_ -> b@, the
        -- expected kind.
        ArrowExplicit multiplicity ->
          () <$ checkSurfaceType tvEnv multiplicity (TcTyCon (kindsTyCon kinds "Multiplicity" 0) [])
        _ -> pure ()
      -- Convert both sides before an open kind becomes 'Type'. The result
      -- can fix the kind of a variable in the argument: in
      -- @b -> EitherVoid# a b@, the kind of @b@ is the unlifted kind that
      -- @EitherVoid#@ gives.
      aConverted <- convertSurfaceTypeWithKinds tvEnv a
      bConverted <- convertSurfaceTypeWithKinds tvEnv b
      aTy <- requireRuntimeKind a aConverted
      bTy <- requireRuntimeKind b bConverted
      pure (TcFunTy (prenexPolytype aTy) bTy, typeKind kinds)
    TTuple syntax _ _ args
      | Just resolution <- promotedSyntax syntax ->
          convertResolvedConstructorApplication tvEnv resolution args
    TList syntax _ args
      | Just _ <- promotedSyntax syntax ->
          convertDataConstructorList tvEnv args
    TTuple _ flavor _ args ->
      convertTupleType tvEnv flavor args
    TUnboxedSum args -> do
      tys <- mapM (checkRuntimeType tvEnv) args
      argumentKinds <- mapM tcTypeKind tys
      let arity = length tys
          resultKind = mkTYPEKind kinds (sumRep kinds (map (runtimeRepOrLifted kinds) argumentKinds))
          tyConKind' = foldr KFun resultKind argumentKinds
      wiring <- getWiring
      tyCon <- mkWiredTyCon (tcWiringUnboxedSumTyCon wiring arity) tyConKind'
      pure (TcTyCon tyCon tys, resultKind)
    TList _ _ [arg] ->
      convertListType tvEnv arg
    -- Without a tick, a list of two or more types is a promoted list, as
    -- in GHC: @HasSingleIndex [i1, i2, i3] i@.
    TList _ _ arguments@(_ : _ : _) ->
      convertDataConstructorList tvEnv arguments
    TKindSig inner kindTy -> do
      -- A type constructor kind keeps its foralls in prenex position (see
      -- 'standaloneKindSigToScheme'), so a kind annotation with a forall to
      -- the right of an arrow, such as @Code :: ((Type -> Type) -> forall
      -- r. TYPE r -> Type)@, is checked in the same shape: its nested
      -- binders are hoisted and instantiated before the inner type is
      -- checked against it.
      annotated <- kindFromSurfaceType tvEnv kindTy
      let (nestedTyVars, _, annotated') = prenexKindForallsFrom 0 annotated
      (expected, _) <- instantiate (specifiedScheme nestedTyVars [] annotated')
      innerTy <- checkSurfaceType tvEnv inner expected
      -- An annotated empty list, as in @type NoIx = ('[] :: [Type])@, keeps
      -- its element kind as a kind argument. No visible argument tells it,
      -- so a later use of the type, such as a type argument, cannot find
      -- it otherwise.
      nil <- wiredTyConIdentity tcWiringNilDataCon
      list <- wiredTyConIdentity tcWiringListTyCon
      expected' <- zonkKind expected >>= refineGivenKind
      kept <- case (innerTy, expected') of
        (TcTyCon tyCon [], TcTyCon listTyCon [element])
          | tyCon == nil, listTyCon == list -> pure (kindedTyCon tyCon [element])
        (TcTyConApp tyCon [] arguments@(_ : _), _) -> annotatedFamilyKinds tyCon arguments expected' innerTy
        _ -> pure innerTy
      pure (kept, expected)
    TContext preds inner -> do
      predicates <- surfaceContextToPreds tvEnv preds
      (innerType, innerKind) <- convertSurfaceTypeWithKinds tvEnv inner
      pure (TcQualTy predicates innerType, innerKind)
    TWildcard -> do
      -- A partial-signature wildcard stands for a type the checked body
      -- determines. Its representation stays open so an unlifted body
      -- (text's @Char# -> _@ case mappings) can fill it in.
      representation <- freshMetaTvOfKind (runtimeRepKind kinds)
      let kind = mkTYPEKind kinds representation
      meta <- freshMetaTvOfKind kind
      pure (meta, kind)
    TImplicitParam name payload -> do
      payloadType <- checkSurfaceType tvEnv payload (typeKind kinds)
      constraintType <- implicitParamType name payloadType
      pure (constraintType, constraintKind kinds)
    TTypeLit literal -> do
      -- A type-level literal is a type of its own: @3@, @"abc"@ or @'x'@.
      -- Its kind is its sort, and it is equal to no type but an equal
      -- literal of the same sort.
      let converted = convertTypeLiteral literal
      pure (TcTyLit converted, tyLitKind kinds converted)
    TForall telescope inner -> do
      params <- makeParamEnvWith tvEnv (forallTelescopeBinders telescope)
      -- A binder shadows an outer variable of the same name. The union is
      -- left-biased, so the binders come first.
      let tvEnv' = Map.fromList [(paramName p, (paramTyVar p, paramKind p)) | p <- params] <> tvEnv
      (innerTy, innerKind) <- convertSurfaceTypeWithKinds tvEnv' inner
      -- The binders of a visible @forall@ keep the visibility, as the @x@
      -- of the kind @(forall (x :: a) -> F x) -> Type@.
      let visible = case telescope of
            ForallTelescope ForallVisible _ -> True
            ForallTelescope ForallInvisible _ -> False
      pure (foldr (TcForAllTy . setTyVarVisible visible . paramTyVar) innerTy params, innerKind)
    -- The parser gives this form with @DependentTypes@. The type checker
    -- does not have existential types yet.
    TExists {} -> do
      emitError Nothing (OtherError "the type checker does not support an exists type")
      meta <- freshMetaTv
      pure (meta, typeKind kinds)
    _ -> do
      emitError Nothing (OtherError ("unsupported surface type in kind checker: " <> take 80 (show ty)))
      meta <- freshMetaTv
      pure (meta, typeKind kinds)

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

-- | The resolution of the syntax name of a promoted tuple or list type,
-- such as @'(a, b)@ or @'[a]@. The resolution names a constructor, not a
-- type.
promotedSyntax :: Name -> Maybe Resolved
promotedSyntax name =
  case nameResolved name of
    Just resolution | resolutionNamespace resolution == ResolutionNamespaceTerm -> Just resolution
    _ -> Nothing

convertListType :: TvKindEnv -> Type -> TcM (TcType, TcType)
convertListType tvEnv argument = do
  kinds <- getKinds
  argumentType <- checkSurfaceType tvEnv argument (typeKind kinds)
  result <- listType argumentType
  pure (result, typeKind kinds)

convertDataConstructorList :: TvKindEnv -> [Type] -> TcM (TcType, TcType)
convertDataConstructorList tvEnv arguments = do
  elementKind <- freshKindMeta
  argumentTypes <- mapM (\argument -> checkSurfaceType tvEnv argument elementKind) arguments
  resultKind <- listType elementKind
  let consKind = TcFunTy elementKind (TcFunTy resultKind resultKind)
  nilTyCon <- wiredTyCon tcWiringNilDataCon resultKind
  consTyCon <- wiredTyCon tcWiringConsDataCon consKind
  -- The nil at the end of the list has no element to give its kind. Thus
  -- it keeps its element kind as a kind argument, as a written @'[]@ does
  -- (see 'kindedTyConUse'). An instance match on the tail of the list, as
  -- @C '[]@ for @'[a, b]@, gets the kind of the tail from it.
  let nil = kindedTyCon nilTyCon [elementKind]
      cons field rest = TcTyCon consTyCon [field, rest]
  pure (foldr cons nil argumentTypes, resultKind)

-- | Use the wired sum identity and preserve every alternative representation.
unboxedSumType :: [TcType] -> TcM TcType
unboxedSumType types = do
  constructor <- registeredWiredTyCon . (\wiring -> tcWiringUnboxedSumTyCon wiring (length types)) =<< getWiring
  pure (TcTyCon constructor types)

convertTupleType :: TvKindEnv -> TupleFlavor -> [Type] -> TcM (TcType, TcType)
convertTupleType tvEnv flavor arguments =
  case flavor of
    Boxed | not (null arguments) -> convertBoxedTupleType tvEnv arguments
    _ -> convertDataTupleType tvEnv flavor arguments

-- | A boxed tuple with no expected kind is a pair of types or a tuple of
-- constraints, as in @type C a = (Eq a, Show a)@. The kinds of the
-- components decide: when one of them is a constraint the tuple is a
-- constraint tuple, as in GHC, and each component has to be a constraint.
-- Otherwise each component has to be a type.
convertBoxedTupleType :: TvKindEnv -> [Type] -> TcM (TcType, TcType)
convertBoxedTupleType tvEnv arguments = do
  kinds <- getKinds
  converted <- mapM convertComponent arguments
  componentKinds <- mapM (zonkKind . snd) converted
  if any (== constraintKind kinds) componentKinds
    then do
      -- A component of an open kind is a constraint too, as the
      -- application of a family whose result kind is not known yet.
      zipWithM_ (\argument kind -> unifyKindsAt (surfaceTypeSpan argument) (constraintKind kinds) kind) arguments componentKinds
      constraintTupleType (map fst converted)
    else do
      zipWithM_ (\argument kind -> unifyKindsAt (surfaceTypeSpan argument) (typeKind kinds) kind) arguments componentKinds
      dataTupleType Boxed (map fst converted)
  where
    -- A wildcard component stands for a type; converting it without an
    -- expectation would give it an open representation.
    convertComponent argument
      | isWildcardArgument argument = do
          kinds <- getKinds
          component <- checkSurfaceType tvEnv argument (typeKind kinds)
          pure (component, typeKind kinds)
      | otherwise = convertSurfaceTypeWithKinds tvEnv argument

convertDataTupleType :: TvKindEnv -> TupleFlavor -> [Type] -> TcM (TcType, TcType)
convertDataTupleType tvEnv flavor arguments = do
  kinds <- getKinds
  argumentTypes <-
    case flavor of
      Boxed -> mapM (\argument -> checkSurfaceType tvEnv argument (typeKind kinds)) arguments
      Unboxed -> mapM (checkRuntimeType tvEnv) arguments
  dataTupleType flavor argumentTypes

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

convertResolvedConstructorApplication :: TvKindEnv -> Resolved -> [Type] -> TcM (TcType, TcType)
convertResolvedConstructorApplication tvEnv resolution arguments = do
  maybeInfo <- lookupResolvedTypeSyntax resolution
  case maybeInfo of
    Nothing -> inferUnknownType
    Just info -> do
      constructorUse <- kindedTyConUse info
      applySurfaceTypeArguments tvEnv constructorUse arguments

applySurfaceTypeArguments :: TvKindEnv -> (TcType, TcType) -> [Type] -> TcM (TcType, TcType)
applySurfaceTypeArguments tvEnv = foldM (applyOneArgument tvEnv)

-- | Apply a converted type to one surface argument.
--
-- Only the expected kind tells @()@ at kind 'Type' from @()@ at kind
-- 'Constraint', so an argument of a constraint-kinded family such as
-- @Assert b ()@ has to be /checked/ against the kind the function demands
-- rather than converted on its own and unified afterwards.
--
-- The expectation is pushed down only when that kind is 'Constraint', which
-- is closed and holds no meta variables. Pushing every argument kind down
-- would unify a use site against the kind variables of a poly-kinded
-- declaration -- @Compose (f :: k -> Type) (g :: l -> k)@ -- and pin them,
-- which the convert-and-unify path below does not do.
applyOneArgument :: TvKindEnv -> (TcType, TcType) -> Type -> TcM (TcType, TcType)
applyOneArgument tvEnv (functionType, functionKind) argument = do
  functionKind' <- zonkKind functionKind
  kinds <- getKinds
  case functionKind' of
    -- An argument whose kind does not follow from its own form is checked
    -- against the parameter kind: @()@ is the unit type at kind 'Type' and
    -- the empty constraint tuple at kind 'Constraint', and a wildcard
    -- stands for a type of whatever kind is wanted (@Assert _ errMsg@ has
    -- one at kind 'Bool'). An argument of a @forall@ kind must take the
    -- variables of that kind (see 'checkForallKind').
    --
    -- Every other argument is converted on its own and unified afterwards.
    -- Checking those against the parameter kind as well would pin the kind
    -- variables of a poly-kinded head that must stay open across an
    -- instance on it -- see @polykinded-newtype-deriving-instance@.
    KFun argumentKind resultKind
      | argumentKind == constraintKind kinds || isForallKind argumentKind || isWildcardArgument argument -> do
          argumentType <- checkSurfaceType tvEnv argument argumentKind
          bindVisibleDependentArgument functionType argumentType
          resultKind' <- zonkKind resultKind
          instantiateForallKind (mkAppTy functionType argumentType, resultKind')
    -- The result kind of a visible @forall@ names the argument.
    TcForAllTy binder resultKind
      | tvVisible binder -> do
          argumentType <- checkSurfaceType tvEnv argument (tvKind binder)
          instantiateForallKind (mkAppTy functionType argumentType, applySubst (Map.singleton (tvUnique binder) argumentType) resultKind)
    _ -> do
      (argumentType, argumentKind) <- convertSurfaceTypeWithKinds tvEnv argument
      checkSaturatedFamily (surfaceTypeSpan argument) argumentType
      resultKind <- freshKindMeta
      unifyKindsAt (surfaceTypeSpan argument) functionKind' (KFun argumentKind resultKind)
      bindVisibleDependentArgument functionType argumentType
      resultKind' <- zonkKind resultKind
      instantiateForallKind (mkAppTy functionType argumentType, resultKind')

isForallKind :: TcType -> Bool
isForallKind kind =
  case kind of
    TcForAllTy {} -> True
    _ -> False

-- | Report a type family that a type argument does not give all of its
-- parameters, as GHC does. A type family is not a type constructor, so it
-- cannot be an argument without its parameters.
checkSaturatedFamily :: Maybe SourceSpan -> TcType -> TcM ()
checkSaturatedFamily loc ty =
  case collectTypeApplications ty of
    (TcTyConApp tyCon _ arguments, applied) -> do
      found <- lookupTyConByIdentity tyCon
      forM_ found $ \info ->
        when (tciFlavor info == TypeFamilyTyCon && length (arguments <> applied) < tciArity info) $
          emitError
            loc
            ( OtherError
                ( "the type family "
                    <> T.unpack (tciName info)
                    <> " must have "
                    <> show (tciArity info)
                    <> " arguments, but it has "
                    <> show (length (arguments <> applied))
                )
            )
    _ -> pure ()

-- | Give a visible dependent binder of the head constructor its argument.
-- The function is the application before this argument. @Raw :: forall (a
-- :: Type) -> TYPE (Rep a)@ applied to @Int@ has the kind argument @Int@,
-- so the application has the kind @TYPE (Rep Int)@.
bindVisibleDependentArgument :: TcType -> TcType -> TcM ()
bindVisibleDependentArgument functionType argumentType =
  case functionType of
    TcTyConApp tyCon kindArguments@(_ : _) arguments -> bind tyCon kindArguments (length arguments)
    _ ->
      case collectTypeApplications functionType of
        (TcKindedTyCon tyCon kindArguments, arguments) -> bind tyCon kindArguments (length arguments)
        _ -> pure ()
  where
    bind tyCon kindArguments position = do
      maybeInfo <- lookupTyConByIdentity tyCon
      forM_ maybeInfo $ \info -> do
        let scheme@(ForAll binders _ _) = tciKindScheme info
        forM_ (visibleDependentBinders scheme) $ \(binderPosition, binder) ->
          when (binderPosition == position) $
            forM_ (lookup binder (zip binders kindArguments)) (`unifyKinds` argumentType)

-- | The head of a type and the visible kind arguments that follow it
-- directly, as @T@ and @[k1, k2]@ for @T \@k1 \@k2@.
kindApplicationSpine :: Type -> (Type, [Type])
kindApplicationSpine = go []
  where
    go arguments ty =
      case ty of
        TSourceSpan _ inner -> go arguments inner
        TParen inner -> go arguments inner
        TTypeApp function argument -> go (argument : arguments) function
        _ -> (ty, arguments)

-- | Check one visible kind argument against the kind of the kind variable
-- that it gives, and give that variable the argument.
applyKindArgument :: TvKindEnv -> TcType -> Type -> TcM ()
applyKindArgument tvEnv instantiated argument = do
  expectedKind <- tcTypeKind instantiated
  argumentType <- checkSurfaceType tvEnv argument expectedKind
  unifyKindsAt (surfaceTypeSpan argument) instantiated argumentType

-- | Convert the head of a type application.
--
-- A wildcard head, as in @LookupParam (a (_ m)) n@, stands for a type
-- function. Its kind is not a kind of values, thus it gets a fresh kind
-- and not the open @TYPE rep@ of a wildcard without an expectation.
convertApplicationHead :: TvKindEnv -> Type -> TcM (TcType, TcType)
convertApplicationHead tvEnv function
  | isWildcardArgument function = do
      kind <- freshKindMeta
      meta <- checkSurfaceType tvEnv function kind
      pure (meta, kind)
  | otherwise = convertSurfaceTypeWithKinds tvEnv function

-- | Whether an argument is a bare wildcard, once parentheses and source
-- annotations are peeled off.
isWildcardArgument :: Type -> Bool
isWildcardArgument argument =
  case peelTypeHead argument of
    TWildcard -> True
    _ -> False

expandTypeSynonym :: TvKindEnv -> Type -> TcM (Maybe (TcType, TcType))
expandTypeSynonym tvEnv ty =
  case synonymApplicationSpine ty of
    Just (name, kindArguments, arguments) -> do
      maybeInfo <- lookupResolvedTyCon name
      case maybeInfo of
        Just info
          | Just synonym <- tciTypeSynonym info,
            Just {} <- tsiBody synonym -> do
              let ForAll variables _ _ = tciKindScheme info
              instantiation <- instantiateWithArgs (tciKindScheme info)
              -- The expansion keeps no use of the synonym, so no walk over
              -- its kind arguments settles them later. Track them as the
              -- kind metas of the enclosing declaration, which then
              -- defaults or quantifies them.
              --
              -- A visible dependent binder of the kind can be a parameter of
              -- the synonym, as the @b@ of @type F3 :: forall (b :: B) ->
              -- Type@ and @type F3 b = Proxy b@. Its argument gives it, as
              -- for the other parameters (see 'instantiateTypeSynonym').
              -- The kinds of the other kind variables can name it, as the
              -- @Params name@ of @ks@ in @type Family :: forall (name ::
              -- Name) -> forall (ks :: Params name). ...@. Its
              -- instantiation then becomes the argument.
              let parameterUniques = Set.fromList (map tvUnique (tsiParams synonym))
                  kindVariables = [(variable, argument) | (variable, argument) <- zip variables (instTypeArgs instantiation), tvUnique variable `Set.notMember` parameterUniques]
                  parameterInstantiations = Map.fromList [(tvUnique variable, argument) | (variable, argument) <- zip variables (instTypeArgs instantiation), tvUnique variable `Set.member` parameterUniques]
              mapM_ trackKindMeta [meta | (_, TcMetaTv meta) <- kindVariables]
              applySynonymKindArguments tvEnv name (drop (length (typeSchemeInferred (tciKindScheme info))) (instTypeArgs instantiation)) kindArguments
              let substitution = Map.fromList [(tvUnique variable, argument) | (variable, argument) <- kindVariables]
                  specialize variable = do
                    kind <- zonkKind (tvKind variable)
                    pure (setTyVarKind (applySubst substitution kind) variable)
              parameters <- mapM specialize (tsiParams synonym)
              -- The kind of a variable that the body quantifies can still be
              -- a solved meta-variable. Zonk it first, so that the
              -- substitution also reaches that kind.
              body <- traverse zonkTyVarKinds (tsiBody synonym)
              let specialized = synonym {tsiParams = parameters, tsiBody = applySubst substitution <$> body}
              Just <$> instantiateTypeSynonym tvEnv (nameText name) parameterInstantiations specialized arguments
        _ -> pure Nothing
    Nothing -> pure Nothing

-- | Zonk the kinds of the type variables in a type, and the kind
-- arguments of its constructors. The type itself is not zonked, thus a
-- recursive synonym in it is not expanded. A kind argument can be a meta
-- that the generalization of the synonym kind solved: in @type P = Param@
-- it is the kind variable of the synonym, and each expansion must
-- instantiate it again.
zonkTyVarKinds :: TcType -> TcM TcType
zonkTyVarKinds ty =
  case ty of
    TcTyVar tyVar -> TcTyVar <$> zonkVariable tyVar
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM zonkKind kindArguments
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM zonkKind kindArguments <*> mapM zonkTyVarKinds arguments
    TcFunTy argument result -> TcFunTy <$> zonkTyVarKinds argument <*> zonkTyVarKinds result
    TcForAllTy tyVar body -> TcForAllTy <$> zonkVariable tyVar <*> zonkTyVarKinds body
    TcQualTy predicates body -> TcQualTy <$> mapM zonkPredicate predicates <*> zonkTyVarKinds body
    TcAppTy function argument -> TcAppTy <$> zonkTyVarKinds function <*> zonkTyVarKinds argument
  where
    zonkVariable tyVar = do
      kind <- zonkKind (tvKind tyVar)
      pure (setTyVarKind kind tyVar)
    zonkPredicate predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> mapM zonkKind classKindArguments <*> mapM zonkTyVarKinds arguments
        EqPred left right -> EqPred <$> zonkTyVarKinds left <*> zonkTyVarKinds right
        IParamPred name payload -> IParamPred name <$> zonkTyVarKinds payload
        IrredPred constraint -> IrredPred <$> zonkTyVarKinds constraint
        QuantifiedPred variables antecedents consequent ->
          QuantifiedPred
            <$> mapM zonkVariable variables
            <*> mapM zonkPredicate antecedents
            <*> zonkPredicate consequent

-- | The head name, the visible kind arguments, and the arguments of a type
-- constructor application, whether it is spelled prefix (@Assert b c@) or
-- infix (@x <= y@). A synonym applied infix expands exactly as one applied
-- prefix does. A promoted infix constructor names a data constructor, never
-- a synonym.
--
-- The visible kind arguments directly follow the head, as @\@(Type ->
-- Constraint)@ in @PartialApplication \@(Type -> Constraint) HasLink arr@ of
-- @servant@. They give the kind variables of the synonym, not its
-- parameters.
synonymApplicationSpine :: Type -> Maybe (Name, [Type], [Type])
synonymApplicationSpine ty =
  case typeApplicationSpine ty of
    (TCon name _, arguments) ->
      let (kindArguments, rest) = span fst arguments
       in Just (name, map snd kindArguments, map snd rest)
    (TInfix lhs name Unpromoted rhs, arguments) -> Just (name, [], lhs : rhs : map snd arguments)
    _ -> Nothing

-- | Give the visible kind arguments of a synonym use to the kind variables
-- of the synonym, in order.
applySynonymKindArguments :: TvKindEnv -> Name -> [TcType] -> [Type] -> TcM ()
applySynonymKindArguments tvEnv name instantiated kindArguments =
  case drop (length instantiated) kindArguments of
    [] -> zipWithM_ (applyKindArgument tvEnv) instantiated kindArguments
    extra : _ -> emitError (surfaceTypeSpan extra) (OtherError ("too many kind arguments for " <> T.unpack (nameText name)))

-- | Expand a synonym use. The map gives the instantiation of each
-- parameter that is also a kind variable of the synonym kind. The argument
-- of the parameter is that instantiation.
instantiateTypeSynonym :: TvKindEnv -> Text -> Map Unique TcType -> TypeSynonymInfo -> [Type] -> TcM (TcType, TcType)
instantiateTypeSynonym tvEnv synonymName parameterInstantiations synonym arguments = do
  kinds <- getKinds
  case tsiBody synonym of
    Nothing -> do
      emitError Nothing (OtherError ("recursive or incomplete type synonym: " <> T.unpack synonymName))
      meta <- freshMetaTv
      pure (meta, typeKind kinds)
    Just body -> do
      let params = tsiParams synonym
          arity = length params
          (synonymArguments, remainingArguments) = splitAt arity arguments
      if length synonymArguments /= arity
        then do
          emitError Nothing (OtherError ("type synonym " <> T.unpack synonymName <> " is not fully applied"))
          meta <- freshMetaTv
          pure (meta, typeKind kinds)
        else do
          -- A later parameter kind can name an earlier parameter, as
          -- @(ks :: Params name)@. It gets the argument of that parameter.
          checkedArguments <- reverse . snd <$> foldM checkInOrder (Map.empty, []) (zip params synonymArguments)
          -- A synonym from another module numbers the variables that its
          -- body quantifies in the run of that module, so an argument can
          -- mention a variable of the same unique.
          --
          -- Each expansion also binds fresh variables. Two expansions of
          -- one synonym otherwise bind variables of the same unique. With
          -- @type H es = forall l. L l -> E es@, a recursive use at
          -- @es := l@ of a binding of type @H es@ substitutes @l@ into the
          -- other expansion, and 'applySubst' then captures it.
          let substitution = Map.fromList (zip (map tvUnique params) checkedArguments)
              avoid = rangeUniques substitution <> Set.fromList (typeVariableUniques body)
          substituted <- captureAvoidingType avoid substitution body
          expandedBody <- expandTcTypeSynonyms Set.empty substituted
          expandedKind <- tcTypeKind expandedBody
          applyRemainingArguments (expandedBody, expandedKind) remainingArguments
  where
    checkInOrder (given, checked) (param, argument) = do
      argumentType <- checkArgument (setTyVarKind (applySubst given (tvKind param)) param) argument
      forM_ (Map.lookup (tvUnique param) parameterInstantiations) $ \instantiated ->
        unifyKindsAt (surfaceTypeSpan argument) instantiated argumentType
      pure (Map.insert (tvUnique param) argumentType given, argumentType : checked)
    checkArgument param argument = do
      partial <- unsaturatedSynonymArgument tvEnv argument
      case partial of
        Just (partialType, partialKind) -> do
          unifyKindsAt (surfaceTypeSpan argument) (tvKind param) partialKind
          pure partialType
        Nothing -> checkSurfaceType tvEnv argument (tvKind param)

    applyRemainingArguments result [] = pure result
    applyRemainingArguments (functionType, functionKind) (argument : rest) = do
      zonkedFunctionKind <- zonkKind functionKind
      case zonkedFunctionKind of
        -- A known argument kind checks the argument, as an ordinary
        -- application does. A wildcard then takes that kind: @P n X _@ with
        -- @P = Param@ is the pattern @Param n X _@.
        KFun argumentKind resultKind -> do
          argumentType <- checkSurfaceType tvEnv argument argumentKind
          applyRemainingArguments (mkAppTy functionType argumentType, resultKind) rest
        _ -> do
          (argumentType, argumentKind) <- convertSurfaceTypeWithKinds tvEnv argument
          resultKind <- freshKindMeta
          unifyKindsAt (surfaceTypeSpan argument) functionKind (KFun argumentKind resultKind)
          zonkedResultKind <- zonkKind resultKind
          applyRemainingArguments (mkAppTy functionType argumentType, zonkedResultKind) rest

-- | A synonym argument of a synonym can be an unsaturated synonym, as
-- @LiberalTypeSynonyms@ permits. In @hpack@, @Traversal Config@ gives the
-- synonym @Config@ of four parameters to the synonym @Traversal@, whose body
-- applies it to four variables. The argument is the partial application of
-- the synonym. The expansion of the outer synonym saturates it, and
-- 'expandTcTypeSynonyms' then expands it.
unsaturatedSynonymArgument :: TvKindEnv -> Type -> TcM (Maybe (TcType, TcType))
unsaturatedSynonymArgument tvEnv argument =
  case synonymApplicationSpine argument of
    Just (name, kindArguments, arguments) -> do
      maybeInfo <- lookupResolvedTyCon name
      case maybeInfo of
        Just info
          | Just synonym <- tciTypeSynonym info,
            Just {} <- tsiBody synonym,
            length arguments < length (tsiParams synonym) -> do
              let ForAll variables _ _ = tciKindScheme info
              instantiation <- instantiateWithArgs (tciKindScheme info)
              mapM_ trackKindMeta [meta | TcMetaTv meta <- instTypeArgs instantiation]
              applySynonymKindArguments tvEnv name (drop (length (typeSchemeInferred (tciKindScheme info))) (instTypeArgs instantiation)) kindArguments
              let substitution = Map.fromList (zip (map tvUnique variables) (instTypeArgs instantiation))
              parameterKinds <- mapM (fmap (applySubst substitution) . zonkKind . tvKind) (tsiParams synonym)
              checked <- zipWithM (checkSurfaceType tvEnv) arguments parameterKinds
              resultKind <- dropArrows (length arguments) (instType instantiation)
              pure (Just (TcTyConApp (tciTyCon info) (instTypeArgs instantiation) checked, resultKind))
        _ -> pure Nothing
    Nothing -> pure Nothing
  where
    dropArrows count kind
      | count <= 0 = pure kind
      | otherwise = do
          zonked <- zonkKind kind
          case zonked of
            KFun _ result -> dropArrows (count - 1) result
            _ -> pure zonked

-- | Apply a substitution without capture. A binder of the type that has
-- the unique of a variable in a substituted type gets a fresh unique.
-- Other binders keep their uniques. The walk does not go into the types
-- that it substitutes.
--
-- A unique names one variable only in the run that made it. A synonym
-- from another module can thus quantify a variable with the unique of a
-- local variable in an argument, and a plain substitution would capture
-- the argument variable.
substituteAvoidingCapture :: Map Unique TcType -> TcType -> TcM TcType
substituteAvoidingCapture substitution = captureAvoidingType (rangeUniques substitution) substitution

-- | 'substituteAvoidingCapture' for a predicate.
substitutePredAvoidingCapture :: Map Unique TcType -> Pred -> TcM Pred
substitutePredAvoidingCapture substitution = captureAvoidingPred (rangeUniques substitution) substitution

rangeUniques :: Map Unique TcType -> Set.Set Unique
rangeUniques substitution = Set.fromList (concatMap typeVariableUniques (Map.elems substitution))

captureAvoidingType :: Set.Set Unique -> Map Unique TcType -> TcType -> TcM TcType
captureAvoidingType avoid substitution ty =
  case ty of
    TcTyVar tyVar ->
      pure (Map.findWithDefault (TcTyVar (setTyVarKind (applySubst substitution (tvKind tyVar)) tyVar)) (tvUnique tyVar) substitution)
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM go kindArguments
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM go kindArguments <*> mapM go arguments
    TcFunTy argument result -> TcFunTy <$> go argument <*> go result
    TcAppTy function argument -> mkAppTy <$> go function <*> go argument
    TcForAllTy tyVar body -> do
      (binder, inner) <- bindAvoidingCapture avoid substitution tyVar
      TcForAllTy binder <$> captureAvoidingType avoid inner body
    TcQualTy predicates body -> TcQualTy <$> mapM (captureAvoidingPred avoid substitution) predicates <*> go body
  where
    go = captureAvoidingType avoid substitution

captureAvoidingPred :: Set.Set Unique -> Map Unique TcType -> Pred -> TcM Pred
captureAvoidingPred avoid substitution predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> mapM go classKindArguments <*> mapM go arguments
    EqPred left right -> EqPred <$> go left <*> go right
    IParamPred name payload -> IParamPred name <$> go payload
    -- The substitution can give the constraint a class as its head. The
    -- synonym @type Optic c s t a b = forall arr. (c arr) => Optic_ arr s t
    -- a b@ of @linear-base@ is an example: @Optic Profunctor s t a b@ has
    -- the constraint @Profunctor arr@. The constraint is then a class
    -- predicate, as the same constraint in a written type.
    IrredPred constraint -> reclassifyIrreduciblePred . IrredPred =<< go constraint
    QuantifiedPred variables antecedents consequent -> do
      (binders, inner) <-
        foldM
          ( \(done, scope) variable -> do
              (binder, scope') <- bindAvoidingCapture avoid scope variable
              pure (done <> [binder], scope')
          )
          ([], substitution)
          variables
      QuantifiedPred binders <$> mapM (captureAvoidingPred avoid inner) antecedents <*> captureAvoidingPred avoid inner consequent
  where
    go = captureAvoidingType avoid substitution

-- | A binder under a substitution. It gets a fresh unique when a
-- substituted type mentions its unique, and it shadows a substituted
-- variable of the same unique.
bindAvoidingCapture :: Set.Set Unique -> Map Unique TcType -> TyVarId -> TcM (TyVarId, Map Unique TcType)
bindAvoidingCapture avoid substitution tyVar = do
  let kind = applySubst substitution (tvKind tyVar)
  binder <-
    if tvUnique tyVar `Set.member` avoid
      then copyTyVarVisibility tyVar <$> freshSkolemTvOfKind (tvName tyVar) kind
      else pure (setTyVarKind kind tyVar)
  pure (binder, Map.insert (tvUnique tyVar) (TcTyVar binder) substitution)

-- | The uniques of the type variables in a type and in their kinds.
typeVariableUniques :: TcType -> [Unique]
typeVariableUniques ty =
  case ty of
    TcTyVar tyVar -> tvUnique tyVar : typeVariableUniques (tvKind tyVar)
    TcMetaTv {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcKindedTyCon _ kindArguments -> concatMap typeVariableUniques kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap typeVariableUniques kindArguments <> concatMap typeVariableUniques arguments
    TcFunTy argument result -> typeVariableUniques argument <> typeVariableUniques result
    TcAppTy function argument -> typeVariableUniques function <> typeVariableUniques argument
    TcForAllTy tyVar body -> tvUnique tyVar : typeVariableUniques (tvKind tyVar) <> typeVariableUniques body
    TcQualTy predicates body -> concatMap predicateUniques predicates <> typeVariableUniques body
  where
    predicateUniques predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> concatMap typeVariableUniques (classKindArguments <> arguments)
        EqPred left right -> typeVariableUniques left <> typeVariableUniques right
        IParamPred _ payload -> typeVariableUniques payload
        IrredPred constraint -> typeVariableUniques constraint
        QuantifiedPred variables antecedents consequent ->
          map tvUnique variables <> concatMap predicateUniques (consequent : antecedents)

-- | The head of a type application and its arguments. Each argument says
-- whether it is a visible kind argument (@\@k@).
typeApplicationSpine :: Type -> (Type, [(Bool, Type)])
typeApplicationSpine = go []
  where
    go arguments (TSourceSpan _ inner) = go arguments inner
    -- GHC looks through parentheses at the head: @(S) f@ applies the
    -- synonym @S@ to @f@, as @S f@ does.
    go arguments@(_ : _) (TParen inner) = go arguments inner
    go arguments (TApp function argument) = go ((False, argument) : arguments) function
    go arguments (TTypeApp function argument) = go ((True, argument) : arguments) function
    go arguments headType = (headType, arguments)

expandTcTypeSynonyms :: Set GlobalName -> TcType -> TcM TcType
expandTcTypeSynonyms expanding ty = do
  case ty of
    TcTyVar {} -> pure ty
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    -- A synonym is never poly-kinded in this form: it is expanded where
    -- it is written.
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM (expandTcTypeSynonyms expanding) kindArguments
    TcTyConApp tyCon kindArguments arguments -> do
      expandedKinds <- mapM (expandTcTypeSynonyms expanding) kindArguments
      expandedArguments <- mapM (expandTcTypeSynonyms expanding) arguments
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo >>= tciTypeSynonym of
        Just synonym
          | Just body <- tsiBody synonym,
            let params = tsiParams synonym,
            length expandedArguments >= length params ->
              if tyConKey tyCon `Set.member` expanding
                then do
                  emitError Nothing (OtherError ("recursive type synonym: " <> T.unpack (tyConName tyCon)))
                  pure (TcTyConApp tyCon expandedKinds expandedArguments)
                else do
                  let (synonymArguments, remainingArguments) = splitAt (length params) expandedArguments
                  kindSubstitution <- synonymKindSubstitution (tciKindScheme <$> maybeInfo) params synonymArguments
                  let substitution = Map.fromList (zip (map tvUnique params) synonymArguments) <> kindSubstitution
                      expandedBody = applySubst substitution body
                      expanding' = Set.insert (tyConKey tyCon) expanding
                  normalizedBody <- expandTcTypeSynonyms expanding' expandedBody
                  expandTcTypeSynonyms expanding' (foldl mkAppTy normalizedBody remainingArguments)
        _ -> pure (TcTyConApp tyCon expandedKinds expandedArguments)
    TcFunTy argument result -> TcFunTy <$> expandTcTypeSynonyms expanding argument <*> expandTcTypeSynonyms expanding result
    TcForAllTy tyVar body -> TcForAllTy tyVar <$> expandTcTypeSynonyms expanding body
    TcQualTy predicates body -> TcQualTy <$> mapM expandPredicate predicates <*> expandTcTypeSynonyms expanding body
    TcAppTy function argument -> mkAppTy <$> expandTcTypeSynonyms expanding function <*> expandTcTypeSynonyms expanding argument
  where
    expandPredicate predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> mapM (expandTcTypeSynonyms expanding) classKindArguments <*> mapM (expandTcTypeSynonyms expanding) arguments
        EqPred left right -> EqPred <$> expandTcTypeSynonyms expanding left <*> expandTcTypeSynonyms expanding right
        IParamPred name payload -> IParamPred name <$> expandTcTypeSynonyms expanding payload
        IrredPred constraint -> IrredPred <$> expandTcTypeSynonyms expanding constraint
        QuantifiedPred variables antecedents consequent ->
          QuantifiedPred
            <$> mapM expandVariable variables
            <*> mapM expandPredicate antecedents
            <*> expandPredicate consequent
    expandVariable variable = do
      kind <- expandTcTypeSynonyms expanding (tvKind variable)
      pure (setTyVarKind kind variable)

-- | The type variable that a backtick operator names, as in @a `k` b@.
-- An unqualified and unpromoted variable identifier is a type variable.
-- A symbolic operator, as in @a + b@, names a type constructor.
typeVariableOperator :: Name -> TypePromotion -> Maybe UnqualifiedName
typeVariableOperator name promotion
  | promotion == Unpromoted,
    isNothing (nameQualifier name),
    nameType name == NameVarId =
      Just (UnqualifiedName NameVarId (nameText name) (nameSourceSpan name) (nameResolution name) (fromTcAnnotation . toTcAnnotation <$> nameTc name))
  | otherwise = Nothing

-- | A use of a type variable, and its kind. A use of a variable with a
-- @forall@ kind instantiates the kind, as in GHC. The kind arguments are
-- applications: @w a@ with @w :: forall k. k -> Type@ is @(w \@k) a@. A
-- visible @forall@ waits for its visible argument.
inferTypeVariable :: TvKindEnv -> UnqualifiedName -> TcM (TcType, TcType)
inferTypeVariable tvEnv name = lookupTypeVariable tvEnv name >>= instantiateForallKind

instantiateForallKind :: (TcType, TcType) -> TcM (TcType, TcType)
instantiateForallKind (ty, kind) =
  case kind of
    TcForAllTy binder body | not (tvVisible binder) -> do
      kinds <- getKinds
      binderKind <- zonkKind (tvKind binder)
      argument <- if quantifiableKind kinds binderKind then freshTrackedMeta binderKind else freshMetaTvOfKind binderKind
      instantiateForallKind (mkAppTy ty argument, applySubst (Map.singleton (tvUnique binder) argument) body)
    _ -> pure (ty, kind)
  where
    freshTrackedMeta binderKind = do
      meta <- freshMetaTvOfKind binderKind
      case meta of
        TcMetaTv unique -> trackKindMeta unique
        _ -> pure ()
      pure meta

-- | Apply a type of a @forall@ kind to visible kind arguments, and
-- instantiate the variables that are left.
applyForallKindArguments :: TvKindEnv -> [Type] -> (TcType, TcType) -> TcM (TcType, TcType)
applyForallKindArguments tvEnv kindArguments (ty, kind) =
  case (kindArguments, kind) of
    (kindArgument : rest, TcForAllTy binder body) | not (tvVisible binder) -> do
      argument <- checkSurfaceType tvEnv kindArgument (tvKind binder)
      applyForallKindArguments tvEnv rest (mkAppTy ty argument, applySubst (Map.singleton (tvUnique binder) argument) body)
    ([], _) -> instantiateForallKind (ty, kind)
    (extra : _, _) -> do
      emitError (surfaceTypeSpan extra) (OtherError "too many kind arguments for a type variable")
      pure (ty, kind)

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

-- | A use of a type constructor with no visible argument yet, and its kind.
-- The kind scheme is instantiated with fresh metas, and a poly-kinded
-- constructor keeps them as its kind arguments. Unification solves them,
-- so the type keeps the kind at which the use site uses the constructor.
kindedTyConUse :: TyConInfo -> TcM (TcType, TcType)
kindedTyConUse info = do
  (scheme, openResult) <- familyKindSchemeForUse info
  instantiation <- instantiateWithArgs scheme
  forM_ openResult $ \(familyResult, variables, useResult) ->
    modifyDeclarations $ \state ->
      state
        { tcsFamilyResultKindUses =
            FamilyResultKindUse familyResult variables (instTypeArgs instantiation) useResult
              : tcsFamilyResultKindUses state
        }
  kinds <- getKinds
  -- Record kind metavariables so that the module boundary can finalize them.
  forM_ (instTypeArgs instantiation) $ \case
    TcMetaTv unique -> do
      kind <- readMetaTvKind unique >>= zonkKind
      when (quantifiableKind kinds kind) (trackKindMeta unique)
    _ -> pure ()
  let kindArguments = instTypeArgs instantiation
      -- Each application of a poly-kinded constructor keeps its kind
      -- arguments (see 'mkAppTy'). The visible arguments do not always
      -- give them. In @SLoTA :: Proxy t -> SLoT ts -> SLoT (t ':&&: ts)@,
      -- the field @SLoT ts@ has the kind argument of @ts@, not the kind of
      -- the result. System FC reads the kept kind arguments, and it does
      -- not calculate them again. A kind variable that is a visible
      -- dependent binder is not invisible, and it does not count.
      --
      -- A data type, a newtype, a data family, or a type synonym family
      -- keeps them. A type family needs them for a kind that only its
      -- result kind gives, as the @r@ of @ApplyTyCon \@k1 \@k2 \@r f@ in
      -- @singletons@. Equation matching reads them (see 'firstEquation').
      -- A promoted data constructor keeps them too, as the @f@ and @t@ of
      -- @'Custom :: forall f t. Symbol -> Method f t@. The place of the use
      -- does not always give them: @SomeMethod (SCustom p)@ leaves them
      -- open, and they default to @Any@. See
      -- @docs/design/tc-kind-arguments.md@.
      --
      -- A class keeps them when its kind has a visible dependent binder, as
      -- the @k1@ and @k2@ of @class ToListT2 k1 k2 (ss :: [(k1, k2)])@.
      -- The application then gives each binder its argument (see
      -- 'bindVisibleDependentArgument'). A class predicate does not keep
      -- them: the binders are also its visible arguments.
      keeps =
        not (null kindArguments)
          && ( ( tciFlavor info `elem` [DataTyCon, NewtypeTyCon, DataFamilyTyCon, TypeFamilyTyCon]
                   && hasInvisibleKindVariable (tciKindScheme info)
               )
                 || (tciFlavor info == ClassTyCon && not (null (visibleDependentBinders (tciKindScheme info))))
             )
      tyCon = setTyConKeepsKindArguments keeps (tciTyCon info)
  pure (kindedTyCon tyCon kindArguments, instType instantiation)

-- | The kind scheme of a use of a type constructor. The kind of a closed
-- type family without a result kind signature has a result kind
-- meta-variable until the equations of its declaration group give the
-- result kind (see 'registerTypeFamilyDeclHeaderWith'). The equations
-- can give a kind that has the kind variables of the family, as @[LT k]@
-- for @MinJoinR (l :: [LT k]) r@. Thus, the result kind is zonked first,
-- so that the use replaces those kind variables.
--
-- When the result kind is still open, a use of the family at other kind
-- arguments must not take that meta-variable: the use would give the
-- family the result kind of the use, with the kind variables of the use.
-- Thus, the use gets a new result kind meta-variable, and
-- 'settleFamilyResultKindUses' relates the two kinds later. The second
-- result has the family meta-variable, the kind variables of the family,
-- and the new meta-variable.
familyKindSchemeForUse :: TyConInfo -> TcM (TypeScheme, Maybe (Unique, [TyVarId], TcType))
familyKindSchemeForUse info
  | tciFlavor info /= TypeFamilyTyCon = pure (tciKindScheme info, Nothing)
  | otherwise =
      case tciKindScheme info of
        Scheme inferred specified predicates body
          | not (null (inferred <> specified)),
            (parameters, TcMetaTv familyResult) <- splitArrows (tciArity info) body,
            length parameters == tciArity info -> do
              zonkedResult <- zonkKind (TcMetaTv familyResult)
              case zonkedResult of
                TcMetaTv openResult -> do
                  useResult <- freshKindMeta
                  pure
                    ( Scheme inferred specified predicates (foldr KFun useResult parameters),
                      Just (openResult, inferred <> specified, useResult)
                    )
                _ -> pure (Scheme inferred specified predicates (foldr KFun zonkedResult parameters), Nothing)
        scheme -> pure (scheme, Nothing)
  where
    splitArrows count kind =
      case kind of
        TcFunTy parameter rest
          | count > 0 ->
              let (parameters, result) = splitArrows (count - 1 :: Int) rest
               in (parameter : parameters, result)
        _ -> ([], kind)

-- | Relate the result kind of each recorded use of a closed type family to
-- the result kind of the family (see 'familyKindSchemeForUse'). Call it
-- after the equations of a declaration group, before the kinds of the group
-- are generalized.
--
-- A use whose kind arguments are the kind variables of the family is the
-- family at its own kind, as the left side of an equation of the family.
-- Its result kind is the result kind of the family. Another use waits
-- until a use or an equation gives the result kind of the family.
--
-- When no use makes progress, a use whose kind arguments are different type
-- variables can give the result kind: its variables stand for the variables
-- of the family. In @type family L a (x :: a) (y :: a) s where { L a x y 'T
-- = y; L a x y 'F = x }@, each equation has its own @a@. The first one has
-- the result kind @a@ of the equation, and the family has the result kind
-- @a@ of its head.
--
-- A use that is then still open takes the result kind of the family as it
-- is.
settleFamilyResultKindUses :: TcM ()
settleFamilyResultKindUses = do
  uses <- getsDeclarations tcsFamilyResultKindUses
  modifyDeclarations (\state -> state {tcsFamilyResultKindUses = []})
  remaining <- settle uses
  forM_ remaining $ \use -> unifyKinds (TcMetaTv (frkuFamilyResult use)) (frkuUseResult use)
  where
    settle uses = do
      results <- mapM settleUse uses
      let remaining = [use | (use, False) <- zip uses results]
      if length remaining < length uses
        then settle remaining
        else do
          (stuck, rest) <- breakM settleRenamedUse remaining
          case rest of
            _ : others -> settle (stuck <> others)
            [] -> pure remaining
    breakM check uses =
      case uses of
        [] -> pure ([], [])
        use : others -> do
          found <- check use
          if found
            then pure ([], uses)
            else do
              (before, rest) <- breakM check others
              pure (use : before, rest)
    settleRenamedUse use = do
      useResult <- zonkKind (frkuUseResult use)
      arguments <- mapM zonkKind (frkuArguments use)
      let variables = [tvUnique variable | TcTyVar variable <- arguments]
          renaming = Map.fromList (zip variables (map TcTyVar (frkuVariables use)))
      case useResult of
        TcMetaTv _ -> pure False
        _
          | length variables == length arguments,
            Map.size renaming == length arguments -> do
              unifyKinds (TcMetaTv (frkuFamilyResult use)) (applySubst renaming useResult)
              pure True
          | otherwise -> pure False
    settleUse use = do
      familyResult <- zonkKind (TcMetaTv (frkuFamilyResult use))
      arguments <- mapM zonkKind (frkuArguments use)
      let ownKind = and (zipWith isVariable (frkuVariables use) arguments)
          isVariable variable argument =
            case argument of
              TcTyVar found -> tvUnique found == tvUnique variable
              _ -> False
      case familyResult of
        TcMetaTv _
          | ownKind -> do
              unifyKinds familyResult (frkuUseResult use)
              pure True
          | otherwise -> pure False
        _ -> do
          let substitution = Map.fromList (zip (map tvUnique (frkuVariables use)) arguments)
          unifyKinds (applySubst substitution familyResult) (frkuUseResult use)
          pure True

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

-- | Whether an open kind meta of this kind becomes a kind variable. A
-- kind variable of kind 'Type' does, and so does a higher-kinded one, as
-- the @f :: Type -> Type -> Type@ of @data First :: (a -> Exp b) -> f a c
-- -> Exp (f b c)@ in an equation for @First f x@. A runtime
-- representation or a levity defaults instead.
quantifiableKind :: TcKinds -> TcType -> Bool
quantifiableKind kinds kind =
  case kind of
    TcFunTy argument result -> quantifiableKind kinds argument && quantifiableKind kinds result
    _ -> kind == typeKind kinds

instantiateTyConKind :: TyConInfo -> TcM TcType
instantiateTyConKind info = snd <$> kindedTyConUse info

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

makeParamEnv :: [TyVarBinder] -> TcM [ParamInfo]
makeParamEnv = makeParamEnvWith Map.empty

makeParamEnvWith :: TvKindEnv -> [TyVarBinder] -> TcM [ParamInfo]
makeParamEnvWith = go
  where
    go _ [] = pure []
    go tvEnv (binder : rest) = do
      rawTv <- freshSkolemTv (tyVarBinderName binder)
      kind <- maybe freshKindMeta (kindFromSurfaceType tvEnv) (tyVarBinderKind binder)
      let tv = setTyVarKind kind rawTv
          param =
            ParamInfo
              { paramName = tyVarBinderName binder,
                paramTyVar = tv,
                paramKind = kind
              }
          tvEnv' = Map.insert (paramName param) (tv, kind) tvEnv
      (param :) <$> go tvEnv' rest

-- | The kinds of the first visible arguments of a type constructor kind.
takeVisibleArgumentKinds :: Int -> TcType -> [TcType]
takeVisibleArgumentKinds = go
  where
    go remaining (KFun argument result)
      | remaining > 0 = argument : go (remaining - 1) result
    go _ _ = []

tyConKindFromParams :: [ParamInfo] -> Maybe Type -> TcM TcType
tyConKindFromParams = tyConKindFromParamsWith Map.empty

-- | The kind of a type constructor from its head parameters and its
-- inline result kind. The result also gives the variables that the result
-- kind quantifies and the marks of its visible dependent binders. In @data
-- D :: forall (n :: Name) -> forall (ks :: Params n). Proxy ks -> Type@,
-- the binder @n@ is a visible argument of @D@, and @ks@ is not.
inlineDeclaredKind :: TvKindEnv -> [ParamInfo] -> Maybe Type -> TcM ([TyVarId], [Pred], TcType)
inlineDeclaredKind outerEnv params maybeResultKind =
  case maybeResultKind of
    Just resultKind
      | hasVisibleForall resultKind -> do
          let tvEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- params] <> outerEnv
          (tyVars, marks, body) <- visibleDependentKind tvEnv (length params) resultKind
          pure (tyVars, marks, foldr (KFun . paramKind) body params)
    _ -> do
      prenexKindForallsFrom 0 <$> tyConKindFromParamsWith outerEnv params maybeResultKind
  where
    hasVisibleForall kind =
      case peelTypeHead kind of
        TForall (ForallTelescope ForallVisible _) _ -> True
        TForall _ inner -> hasVisibleForall inner
        TFun _ _ result -> hasVisibleForall result
        _ -> False

tyConKindFromParamsWith :: TvKindEnv -> [ParamInfo] -> Maybe Type -> TcM TcType
tyConKindFromParamsWith outerEnv params maybeResultKind = do
  kinds <- getKinds
  let tvEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- params] <> outerEnv
  resultKind <- maybe (pure (typeKind kinds)) (kindFromSurfaceType tvEnv) maybeResultKind
  pure (foldr (KFun . paramKind) resultKind params)

kindFromSurfaceType :: TvKindEnv -> Type -> TcM TcType
kindFromSurfaceType tvEnv ty = do
  kinds <- getKinds
  case peelTypeHead ty of
    TStar {} -> pure (typeKind kinds)
    other -> do
      (tcType, kind) <- convertSurfaceTypeWithKinds tvEnv other
      unifyKindsAt (surfaceTypeSpan ty) kind (typeKind kinds)
      pure tcType

unifyKinds :: TcType -> TcType -> TcM ()
unifyKinds = unifyKindsAt Nothing

-- | Unify two kinds and report a mismatch at the given span.
--
-- The given equalities rewrite the two kinds only where the kinds differ.
-- Thus a meta variable gets the kind as it is written. Under the given @j ~
-- k@, the kind argument of @P' \@k0 j a@ with @a :: k@ is @k@, not @j@. A
-- type application in System FC has no kind cast, thus @a@ must have the
-- kind that the argument gives.
unifyKindsAt :: Maybe SourceSpan -> TcType -> TcType -> TcM ()
-- Most pairs are 'Type' and 'Type'. They need no zonk and no lookup.
unifyKindsAt _ expected@(TcTyConApp left _ _) actual@(TcTyConApp right _ _)
  | left == right, KType <- expected, KType <- actual = pure ()
unifyKindsAt sp expected actual = do
  expected' <- zonkKind expected
  actual' <- zonkKind actual
  unifyZonkedKindsAt sp expected' actual'

-- | Unify two zonked kinds. See 'unifyKindsAt'.
unifyZonkedKindsAt :: Maybe SourceSpan -> TcType -> TcType -> TcM ()
unifyZonkedKindsAt sp expected' actual' =
  case (expected', actual') of
    -- Two open kinds become one variable, and the unique that survives
    -- decides which settling rule reaches it. A tracked kind meta is one
    -- a declaration allocated, and the declaration's defaulting pass
    -- settles it. An untracked one is a kind argument of a use site, as
    -- when an instance head instantiates the kind variables of a
    -- poly-kinded constructor, and only a walk over that use settles it.
    -- Keep the tracked meta as the representative: the declaration then
    -- settles the kind, and the use site follows through the solution.
    -- Otherwise a class parameter kind can point at a use-site meta that
    -- no pass defaults, and the open kind reaches System FC.
    --
    -- When tracking does not decide, keep the older meta. 'tcTypeKind' makes
    -- new metas for a constructor without kind arguments. If an older meta
    -- got such a new meta as its solution, a type would change each time
    -- that its kind is read. The solver takes a change for progress, and it
    -- would not stop.
    (TcMetaTv left, TcMetaTv right) -> do
      leftTracked <- isTrackedKindMeta left
      rightTracked <- isTrackedKindMeta right
      if (leftTracked && not rightTracked) || (leftTracked == rightTracked && left < right)
        then bindKindMetaAt sp right expected'
        else bindKindMetaAt sp left actual'
      leftKind <- readMetaTvKind left >>= zonkKind
      rightKind <- readMetaTvKind right >>= zonkKind
      unifyRepresentation leftKind rightKind
    (TcMetaTv unique, kind) -> bindToKind unique kind
    (kind, TcMetaTv unique) -> bindToKind unique kind
    (TcTyVar left, TcTyVar right)
      | left == right -> pure ()
    (TcTyLit left, TcTyLit right)
      | left == right -> pure ()
    (TcTyVar {}, _) -> refineOr (if isConcreteRuntimeRep actual' then pure () else differentForms)
    (_, TcTyVar {}) -> refineOr (if isConcreteRuntimeRep expected' then pure () else differentForms)
    -- The kind arguments unify when both sides have them. A bare
    -- constructor that no use site kinded agrees with every kinding.
    (TcTyConApp left leftKinds leftArguments, TcTyConApp right rightKinds rightArguments)
      | left == right,
        length leftArguments == length rightArguments -> do
          -- A type family is not injective: @NegK Nat@ and @NegK TInt@ can
          -- reduce to the same kind. Thus two applications of a family
          -- with different arguments reduce before their arguments unify.
          family <- if leftArguments == rightArguments then pure False else ($ left) <$> isTypeFamilyTyCon
          reducedExpected <- if family then reduceTypeFamilies expected' else pure expected'
          reducedActual <- if family then reduceTypeFamilies actual' else pure actual'
          if reducedExpected /= expected' || reducedActual /= actual'
            then unifyKindsAt sp reducedExpected reducedActual
            else do
              mapM_ (uncurry (unifyKindsAt sp)) (pairedKindArguments leftKinds rightKinds)
              zipWithM_ (unifyKindsAt sp) leftArguments rightArguments
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      unifyKindsAt sp leftArgument rightArgument >> unifyKindsAt sp leftResult rightResult
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      unifyKindsAt sp leftFunction rightFunction >> unifyKindsAt sp leftArgument rightArgument
    -- An application @f a@ unifies with a saturated constructor application
    -- @[] Type@: the head takes all arguments but the last one. A kind
    -- variable @f :: Type -> Type@ in @data Map :: (a -> Exp b) -> f a ->
    -- Exp (f b)@ gets the kind @f a@, and a use site gives @[Type]@.
    --
    -- The split is homogeneous, as in GHC: the two arguments must have the
    -- same kind. @f a ~ Type@ is @f a ~ TYPE LiftedRep@, and @a :: Type@
    -- cannot be @LiftedRep :: RuntimeRep@. Thus the kinds of the arguments
    -- unify first, and a mismatch there rejects the split.
    (TcAppTy function argument, TcTyConApp tyCon kindArguments arguments@(_ : _)) ->
      splitApplication function argument (TcTyConApp tyCon kindArguments (init arguments)) (last arguments)
    (TcTyConApp tyCon kindArguments arguments@(_ : _), TcAppTy function argument) ->
      splitApplication function argument (TcTyConApp tyCon kindArguments (init arguments)) (last arguments)
    (TcForAllTy leftVar leftBody, TcForAllTy rightVar rightBody)
      | leftVar == rightVar -> unifyKindsAt sp leftBody rightBody
      -- Two @forall@ kinds are equal up to the names of their variables. One
      -- new rigid variable takes the place of the two. It must not go into
      -- the solution of a meta variable of the kinds.
      | tvVisible leftVar /= tvVisible rightVar -> mismatch
      | otherwise -> do
          unifyKindsAt sp (tvKind leftVar) (tvKind rightVar)
          variable <- freshSkolemTvOfKind (tvName leftVar) (tvKind leftVar)
          let open binder = applySubst (Map.singleton (tvUnique binder) (TcTyVar variable))
          unifyKindsAt sp (open leftVar leftBody) (open rightVar rightBody)
          zonkedExpected <- zonkKind expected'
          zonkedActual <- zonkKind actual'
          when (any (typeMentionsTyVar variable) [zonkedExpected, zonkedActual]) mismatch
    (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody)
      | leftPredicates == rightPredicates -> unifyKindsAt sp leftBody rightBody
    _ -> refineOr differentForms
  where
    -- Unify the kinds that the given equalities rewrite. If they rewrite
    -- nothing, do the other action.
    refineOr otherwiseAction = do
      refinedExpected <- refineGivenKind expected'
      refinedActual <- refineGivenKind actual'
      if refinedExpected /= expected' || refinedActual /= actual'
        then unifyZonkedKindsAt sp refinedExpected refinedActual
        else otherwiseAction
    -- The solution of a meta variable of the kind @TYPE r@ gives an open
    -- @r@. With @data Atom d (k :: TYPE r)@ and the constructor @App ::
    -- Atom d (k1 -> k2) -> Atom d k1 -> Atom d k2@, a use of @'App@ at @k2
    -- := Type@ has the kind argument @r := LiftedRep@. No visible argument
    -- gives it, and an equation that matches the kind arguments needs it.
    bindToKind unique kind = do
      kindInScopeOf unique kind >>= bindKindMetaAt sp unique
      metaKind <- readMetaTvKind unique >>= zonkKind
      case metaKind of
        KTYPE (TcMetaTv {}) -> tcTypeKind kind >>= zonkKind >>= unifyRepresentation metaKind
        -- The solution also gives the open parts of the kind. With @newtype
        -- Compose (f :: k -> Type) (g :: l -> k) a = Compose (f (g a))@, the
        -- head @C ('Compose (n :: f (g a)))@ has the kind argument @k@. Only
        -- the kind of @f@ gives it.
        --
        -- A function kind can also give the open parts of the kind of the
        -- solution. With @Q :: forall (f :: Type -> Type) a. f a -> Type@
        -- and @m :: forall f a (s :: f a). Q s -> Int@, only the binder of
        -- @Q@ gives the kind of the @f@ of @m@.
        _
          | typeMentionsMeta metaKind || isFunctionKind metaKind -> tcTypeKind kind >>= unifyKindsAt sp metaKind
          | otherwise -> pure ()
    isFunctionKind kind = case kind of
      KFun {} -> True
      _ -> False
    unifyRepresentation left right =
      case (left, right) of
        (KFun {}, KFun {}) -> unifyKindsAt sp left right
        (KTYPE open@TcMetaTv {}, KTYPE representation) -> unifyKindsAt sp open representation
        (KTYPE representation, KTYPE open@TcMetaTv {}) -> unifyKindsAt sp open representation
        _ -> pure ()
    -- A meta variable of an outer scope cannot have a variable of an inner
    -- scope in its solution. The given equalities can rewrite such a
    -- variable to one of the outer scope.
    kindInScopeOf unique kind = do
      TcLevel level <- readMetaTvLevel unique
      escapes <- or <$> mapM (fmap (> level) . readSkolemLevel) (kindVariables kind)
      if escapes then refineGivenKind kind else pure kind
    kindVariables kind = case kind of
      TcTyVar tyVar -> [tyVar]
      TcTyConApp _ kindArguments arguments -> concatMap kindVariables (kindArguments <> arguments)
      TcFunTy argument result -> kindVariables argument <> kindVariables result
      TcAppTy function argument -> kindVariables function <> kindVariables argument
      _ -> []
    -- A kind can have a type family application, as the @TYPE (Rep a)@ of
    -- @Raw :: forall (a :: Type) -> TYPE (Rep a)@. The equations of the
    -- family rewrite it before the kinds disagree.
    differentForms = do
      reducedExpected <- reduceTypeFamilies expected'
      reducedActual <- reduceTypeFamilies actual'
      if reducedExpected /= expected' || reducedActual /= actual'
        then unifyKindsAt sp reducedExpected reducedActual
        else mismatch
    mismatch = do
      refinedExpected <- zonkKind expected' >>= refineGivenKind
      refinedActual <- zonkKind actual' >>= refineGivenKind
      emitError sp (KindMismatch refinedExpected refinedActual)
    -- Unify @function argument@ with @tyConHead lastArgument@.
    splitApplication function argument tyConHead lastArgument = do
      argumentKind <- tcTypeKind argument >>= zonkKind
      lastKind <- tcTypeKind lastArgument >>= zonkKind
      if kindsCanAgree argumentKind lastKind
        then do
          unifyKindsAt sp argumentKind lastKind
          unifyKindsAt sp function tyConHead
          unifyKindsAt sp argument lastArgument
        else mismatch

-- | Whether two kinds can unify: no rigid part of one differs from the
-- same part of the other. A meta variable on either side can take any
-- kind. This is a check before a split, so that a split that cannot be
-- well kinded reports the kinds that the caller unified.
kindsCanAgree :: TcType -> TcType -> Bool
kindsCanAgree left right =
  case (left, right) of
    (TcMetaTv {}, _) -> True
    (_, TcMetaTv {}) -> True
    (TcTyCon leftTyCon leftArguments, TcTyCon rightTyCon rightArguments) ->
      leftTyCon == rightTyCon
        && length leftArguments == length rightArguments
        && and (zipWith kindsCanAgree leftArguments rightArguments)
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      kindsCanAgree leftArgument rightArgument && kindsCanAgree leftResult rightResult
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      kindsCanAgree leftFunction rightFunction && kindsCanAgree leftArgument rightArgument
    (TcAppTy {}, TcTyCon _ (_ : _)) -> True
    (TcTyCon _ (_ : _), TcAppTy {}) -> True
    _ -> left == right

-- | Use scoped equality evidence when a pattern refines a kind variable.
-- With no equality in scope there is nothing to rewrite with, and the walk
-- would only rebuild the kind as it already is. Most scopes are like that
-- and every kind unification asks.
--
-- A heterogeneous equality also equates the kinds of its two sides. The
-- given @v ~~ v'@ with @v :: k -> TYPE rep@ and @v' :: Type -> Type@ gives
-- @k ~ Type@ and @rep ~ LiftedRep@, as in the instances of
-- @Control.Monad.Codensity@.
refineGivenKind :: TcType -> TcM TcType
refineGivenKind kind
  -- The rewrite replaces only a type variable. A kind without a variable
  -- in a position that the walk visits, such as @Type -> Type@, stays as
  -- it is. Thus the function does not prepare the equalities for it. The
  -- instances of @morpheus-graphql-server@ asked for millions of such
  -- kinds, and each preparation zonked each given again.
  | not (rewritable kind) = pure kind
  | otherwise = do
      predicates <- getGivenPredicates
      reduced <- concat <$> mapM reducedGiven predicates
      case [(left, right) | EqPred left right <- predicates <> reduced] of
        [] -> pure kind
        givenEqualities -> do
          equalities <- mapM zonkEquality givenEqualities
          isFamily <- isTypeFamilyTyCon
          kindEqualities <- concat <$> mapM givenKindEqualities (givenEqualities <> applicationEqualities isFamily equalities)
          pure (rewriteGivenKind (joinedEqualities isFamily (equalities <> kindEqualities)) kind)
  where
    -- A given whose head is a type family can reduce to an equality. With
    -- @Interpret ('Kon (~~) ':@: a ':@: b) tys = Interpret a tys ~~
    -- Interpret b tys@ of @kind-generics@, the given gives the equality of
    -- the kinds of @a@ and @b@.
    reducedGiven predicate =
      case predicate of
        IrredPred constraint -> do
          kinds <- getKinds
          constraint' <- reduceTypeFamilies =<< zonkKind constraint
          pure (fromMaybe [] (constraintTypeToPreds kinds constraint'))
        _ -> pure []
    -- The positions that 'rewriteGivenKind' visits.
    rewritable ty = case ty of
      TcTyVar {} -> True
      TcKindedTyCon {} -> False
      TcTyConApp _ kindArguments arguments -> any rewritable kindArguments || any rewritable arguments
      TcFunTy argument result -> rewritable argument || rewritable result
      TcAppTy function argument -> rewritable function || rewritable argument
      _ -> False
    zonkEquality (left, right) = (,) <$> zonkKind left <*> zonkKind right

-- | Add the equalities that two equalities of the same variable imply. The
-- givens @as ~ (b1 : bs1)@ and @as ~ (b2 : bs2)@ of two matches give @b1 ~
-- b2@ and @bs1 ~ bs2@. A new equality can join with another equality, thus
-- the step repeats. Each new equality has smaller sides, thus it stops.
joinedEqualities :: (TyCon -> Bool) -> [(TcType, TcType)] -> [(TcType, TcType)]
joinedEqualities isFamily equalities =
  equalities <> go [] definitions
  where
    definitions = concatMap definition equalities
    definition equality =
      case equality of
        (TcTyVar _, TcTyVar _) -> []
        (TcTyVar variable, ty) -> [(tvUnique variable, ty)]
        (ty, TcTyVar variable) -> [(tvUnique variable, ty)]
        _ -> []
    go _ [] = []
    go seen (new@(variable, ty) : rest) =
      let implied =
            [ equality
            | (other, otherTy) <- seen,
              other == variable,
              not (typeMentionsFamily isFamily ty),
              not (typeMentionsFamily isFamily otherTy),
              equality <- splitKindEquality otherTy ty,
              equality /= (otherTy, ty)
            ]
       in implied <> go (new : seen) (rest <> concatMap definition implied)

-- | Rewrite the type variables of a kind with given equalities, as
-- 'refineGivenKind' does with the equalities in scope.
rewriteGivenKind :: [(TcType, TcType)] -> TcType -> TcType
rewriteGivenKind equalities = rewrite (acyclicRewrites equalities) Set.empty
  where
    -- An equality replaces only a variable.
    rewrite rewrites visited ty =
      case ty of
        TcTyVar {}
          | ty `Set.notMember` visited,
            replacement : _ <- [replacement | (left, right) <- rewrites, Just replacement <- [replace ty left right]] ->
              rewrite rewrites (Set.insert ty visited) replacement
        TcKindedTyCon {} -> ty
        TcTyConApp constructor kindArguments arguments -> TcTyConApp constructor (map recur kindArguments) (map recur arguments)
        TcFunTy argument result -> TcFunTy (recur argument) (recur result)
        TcAppTy function argument -> TcAppTy (recur function) (recur argument)
        _ -> ty
      where
        recur = rewrite rewrites visited
    replace ty left@(TcTyVar a) right@(TcTyVar b)
      | tvUnique a > tvUnique b, sameType ty left = Just right
      | tvUnique b > tvUnique a, sameType ty right = Just left
    replace _ TcTyVar {} TcTyVar {} = Nothing
    replace ty left@TcTyVar {} right | sameType ty left, not (sameType left right) = Just right
    replace ty left right@TcTyVar {} | sameType ty right, not (sameType left right) = Just left
    replace _ _ _ = Nothing

-- | The given equalities that a rewrite can use. A given such as @k ~ [k]@,
-- or the pair @k ~ [j]@ and @j ~ [k]@, has no solution. A rewrite with it
-- makes a kind larger at each refinement, and the solver improves the
-- wanteds again after each refinement, so the solver would not stop. Thus,
-- an equality whose variable can reach itself through the rewrites is not
-- a rewrite. The orientation is the one that 'refineGivenKind' uses.
acyclicRewrites :: [(TcType, TcType)] -> [(TcType, TcType)]
acyclicRewrites equalities =
  [equality | (equality, source) <- zip equalities sources, maybe True (not . onCycle) source]
  where
    sources = map rewriteSource equalities
    rewriteSource (left, right)
      | sameType left right = Nothing
    rewriteSource (TcTyVar a, TcTyVar b)
      | tvUnique a > tvUnique b = Just (a, TcTyVar b)
      | otherwise = Just (b, TcTyVar a)
    rewriteSource (TcTyVar a, right) = Just (a, right)
    rewriteSource (left, TcTyVar b) = Just (b, left)
    rewriteSource _ = Nothing
    variables = IntSet.fromList [key variable | (variable, _) <- catMaybes sources]
    -- The rewritten variables that the target of each variable mentions. A
    -- variable with more than one rewrite uses the first one.
    --
    -- A walk of each target for each variable was the largest cost of
    -- @DataFrame.Internal.Interpreter.Closure@ in @dataframe-core@.
    successors = LazyIntMap.fromListWith (\_ first -> first) [(key variable, mentioned target) | (variable, target) <- catMaybes sources]
    mentioned target = IntSet.intersection variables (typesMentionedUniques [target])
    key variable = let Unique unique = tvUnique variable in unique
    onCycle (variable, target) = go IntSet.empty (mentioned target)
      where
        start = key variable
        go seen fresh
          | IntSet.member start fresh = True
          | IntSet.null fresh = False
          | otherwise =
              let seen' = IntSet.union seen fresh
                  next = IntSet.unions [LazyIntMap.findWithDefault IntSet.empty found successors | found <- IntSet.toList fresh]
               in go seen' (IntSet.difference next seen')

-- | The equalities of the parts of given equalities between applications.
-- The kinds of the parts can be different, thus the parts give kind
-- equalities. A match on @App :: Rep f -> Rep a -> Rep (f a)@ with @f :: k1
-- -> Type@ and @a :: k1@ gives @f a ~ (b -> c)@. The parts are @f ~ (->) b@
-- and @a ~ c@, and they give @k1 ~ Type@.
--
-- Two equalities of one variable give an equality of their other sides. A
-- second match on @f@ gives @g x ~ f@, and thus @g x ~ (->) b@.
applicationEqualities :: (TyCon -> Bool) -> [(TcType, TcType)] -> [(TcType, TcType)]
applicationEqualities isFamily equalities
  | any isApplicationEquality equalities = go Map.empty equalities
  | otherwise = []
  where
    isApplicationEquality (left, right) = isVariableApplication left || isVariableApplication right
    isVariableApplication ty =
      case ty of
        TcAppTy TcArrowTy _ -> False
        TcAppTy {} -> True
        _ -> False
    -- Each step takes one equality away or splits it into smaller types. A
    -- variable gets one side only, so a pair of sides is compared one time.
    go _ [] = []
    go sides ((left, right) : rest) =
      case (left, right) of
        _ | sameType left right -> go sides rest
        (TcTyVar variable, _) -> addSide sides variable right rest
        (_, TcTyVar variable) -> addSide sides variable left rest
        _ -> case splitPair left right of
          Just parts -> parts <> go sides (parts <> rest)
          Nothing -> go sides rest
    addSide sides variable side rest =
      case Map.lookup (tvUnique variable) sides of
        Nothing -> go (Map.insert (tvUnique variable) side sides) rest
        Just other
          | isTyVar side || isTyVar other -> go sides rest
          | otherwise -> go sides ((other, side) : rest)
    isTyVar ty =
      case ty of
        TcTyVar {} -> True
        _ -> False
    splitPair left right
      | isApplicationEquality (left, right) = do
          (leftFunction, leftArgument) <- splitLast left
          (rightFunction, rightArgument) <- splitLast right
          Just [(leftFunction, rightFunction), (leftArgument, rightArgument)]
      | otherwise = Nothing
    splitLast ty =
      case ty of
        TcAppTy function argument -> Just (function, argument)
        TcFunTy domain range -> Just (TcAppTy TcArrowTy domain, range)
        TcTyConApp tyCon kindArguments arguments@(_ : _)
          | not (isFamily tyCon) -> Just (TcTyConApp tyCon kindArguments (init arguments), last arguments)
        _ -> Nothing

-- | The kind equalities that a given equality implies, split into the
-- equalities of their parts. The kind of a variable is at hand. The kind
-- of another type comes from the pure 'typeKindInEnv'. 'tcTypeKind' would
-- unify kinds and so ask for the given equalities again.
--
-- The given @tup ~ (,)@ of a match on @HRefl@, with @tup :: k1 -> k2 ->
-- Type@, gives @k1 ~ Type@ and @k2 ~ Type@, as in the @Binary@ instances of
-- @Distribution.Simple.SetupHooks.Rule@ in Cabal.
--
-- The two sides of a heterogeneous given can also be applications whose
-- kinds are variables, as in @Interpret a tys ~~ Interpret b tys@.
givenKindEqualities :: (TcType, TcType) -> TcM [(TcType, TcType)]
givenKindEqualities (TcTyVar left, TcTyVar right) = do
  leftKind <- zonkKind (tvKind left)
  rightKind <- zonkKind (tvKind right)
  pure (splitKindEquality leftKind rightKind)
givenKindEqualities (TcTyVar left, right) = do
  leftKind <- zonkKind (tvKind left)
  rightKind <- pureTypeKind right
  pure (maybe [] (splitKindEquality leftKind) rightKind)
givenKindEqualities (left, TcTyVar right) = do
  leftKind <- pureTypeKind left
  rightKind <- zonkKind (tvKind right)
  pure (maybe [] (`splitKindEquality` rightKind) leftKind)
givenKindEqualities (left, right)
  | hasKindArguments left && hasKindArguments right = do
      leftKind <- pureTypeKind left
      rightKind <- pureTypeKind right
      pure (fromMaybe [] (splitKindEquality <$> leftKind <*> rightKind))
  where
    -- An application of a constructor without kind arguments has a kind
    -- that no given changes.
    hasKindArguments ty =
      case ty of
        TcTyConApp _ kindArguments _ -> not (null kindArguments)
        TcAppTy {} -> True
        _ -> False
givenKindEqualities _ = pure []

-- | The kind of a type without kind unification, if the type gives it.
pureTypeKind :: TcType -> TcM (Maybe TcType)
pureTypeKind ty = do
  kinds <- getKinds
  kindEnv <- getKindLookup
  zonked <- zonkKind ty
  case typeKindWith kinds kindEnv zonked of
    Right kind -> Just <$> zonkKind kind
    Left _ -> pure Nothing

splitKindEquality :: TcType -> TcType -> [(TcType, TcType)]
splitKindEquality left right
  | sameType left right = []
splitKindEquality (TcFunTy leftArgument leftResult) (TcFunTy rightArgument rightResult) =
  splitKindEquality leftArgument rightArgument <> splitKindEquality leftResult rightResult
splitKindEquality (TcTyCon left leftArguments) (TcTyCon right rightArguments)
  | left == right,
    length leftArguments == length rightArguments =
      concat (zipWith splitKindEquality leftArguments rightArguments)
splitKindEquality left right = [(left, right)]

-- | Rewrite the kind of every type variable in a type with the equality
-- evidence that is in scope, the way 'refineGivenKind' rewrites one kind.
--
-- A GADT match can refine a kind variable: matching @typeRepKind f@
-- against the @Fun@ pattern gives @k ~ (arg -> res)@, which is what makes
-- @f x@ well kinded for an @f :: k@ bound by an earlier match. The
-- refinement lives in the constraint solver, so a type recorded without it
-- carries the unrefined variable, and a later pass that recomputes kinds
-- with no evidence to hand -- the FC converter -- cannot apply @f@ to
-- anything. Applying the refinement before the type is recorded keeps
-- those passes working from a type whose kinds already agree.
--
-- The type is the solution of a meta variable of the given kind. Only a
-- solution whose kind does not fit that kind needs the refinement. A
-- solution that fits keeps the kinds of its variables. Otherwise a
-- variable occurrence gets a kind that its binder does not have: under
-- the given @k1 ~ k0@, the pattern signature variable @c@ in @(HRefl ::
-- a :~~: c)@ stands for a variable of kind @k1@, and must not change it
-- to @k0@.
refineGivenTyVarKinds :: TcType -> TcType -> TcM TcType
refineGivenTyVarKinds declaredKind ty = do
  predicates <- getGivenPredicates
  if null [() | EqPred _ _ <- predicates]
    then pure ty
    else do
      declared <- zonkKind declaredKind
      actual <- tcTypeKind ty >>= zonkKind
      if kindFits declared actual
        then pure ty
        else go ty
  where
    go t =
      case t of
        TcTyVar tyVar -> do
          kind <- refineGivenKind (tvKind tyVar)
          pure (TcTyVar (setTyVarKind kind tyVar))
        -- A kept kind argument is a kind, and it gets the same refinement
        -- as the kinds of the variables in the arguments.
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM refineGivenKind kindArguments <*> mapM go arguments
        TcFunTy argument result -> TcFunTy <$> go argument <*> go result
        TcAppTy function argument -> TcAppTy <$> go function <*> go argument
        _ -> pure t

-- | Rewrite the kept kind arguments of a type with the kind equalities of
-- the givens (see 'refineGivenKind'). The instance head @MonadTrans
-- Codensity@ has the kind argument @Type@. Under the given @m ~~ m'@ with
-- @m :: k -> Type@ and @m' :: Type -> Type@, the wanted @MonadTrans
-- (Codensity \@k)@ has the kind argument @k@, which the givens make
-- 'Type'. A kind equality has no evidence.
refineKeptKindArguments :: TcType -> TcM TcType
refineKeptKindArguments ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM refineGivenKind kindArguments <*> mapM refineKeptKindArguments arguments
    TcFunTy argument result -> TcFunTy <$> refineKeptKindArguments argument <*> refineKeptKindArguments result
    TcAppTy function argument -> TcAppTy <$> refineKeptKindArguments function <*> refineKeptKindArguments argument
    _ -> pure ty

-- | Whether one kind can take the place of another without equality
-- evidence: the two have the same form, and a meta variable on either
-- side can take the part of the other side that is in its place.
kindFits :: TcType -> TcType -> Bool
kindFits expected actual =
  case (expected, actual) of
    (TcMetaTv {}, _) -> True
    (_, TcMetaTv {}) -> True
    (TcTyCon expectedTyCon expectedArguments, TcTyCon actualTyCon actualArguments) ->
      expectedTyCon == actualTyCon
        && length expectedArguments == length actualArguments
        && and (zipWith kindFits expectedArguments actualArguments)
    (TcFunTy expectedArgument expectedResult, TcFunTy actualArgument actualResult) ->
      kindFits expectedArgument actualArgument && kindFits expectedResult actualResult
    (TcAppTy expectedFunction expectedArgument, TcAppTy actualFunction actualArgument) ->
      kindFits expectedFunction actualFunction && kindFits expectedArgument actualArgument
    _ -> expected == actual

-- | Whether a kind is a runtime representation with no variables left in
-- it, so that a representation-polymorphic variable may take it.
--
-- The head has to be a promoted representation constructor, and every
-- argument has to be free of variables: a @TupleRep@ whose fields are
-- still unsolved fixes no layout, and neither does a @BoxedRep@ of an
-- unknown levity. The head is recognised by its namespace and its name,
-- as the representation matchers in "Aihc.Tc.Types" are.
isConcreteRuntimeRep :: TcType -> Bool
isConcreteRuntimeRep ty =
  case ty of
    TcTyCon tyCon arguments ->
      tyConNamespace tyCon == ResolutionNamespaceTerm
        && "Rep" `T.isSuffixOf` tyConName tyCon
        && all isGroundKind arguments
    _ -> False

-- | Whether a kind contains no type variable and no unsolved meta.
isGroundKind :: TcType -> Bool
isGroundKind ty =
  case ty of
    TcTyVar {} -> False
    TcMetaTv {} -> False
    TcArrowTy -> False
    -- A literal names one type and mentions nothing, so it is ground.
    TcTyLit {} -> True
    TcKindedTyCon _ kindArguments -> all isGroundKind kindArguments
    TcTyConApp _ kindArguments arguments -> all isGroundKind kindArguments && all isGroundKind arguments
    TcFunTy argument result -> isGroundKind argument && isGroundKind result
    TcForAllTy {} -> False
    TcQualTy _ body -> isGroundKind body
    TcAppTy function argument -> isGroundKind function && isGroundKind argument

-- | Solve a kind meta with a kind, with no source span to report at.
bindKindMeta :: Unique -> TcType -> TcM ()
bindKindMeta = bindKindMetaAt Nothing

bindKindMetaAt :: Maybe SourceSpan -> Unique -> TcType -> TcM ()
bindKindMetaAt sp u kind
  | kind == TcMetaTv u = pure ()
  | occursInKind u kind = do
      -- An occurrence only under a family application does not make the
      -- equality insoluble, as in GHC: in @SndSigma (_ ':&: b) = b@ of
      -- @singletons@, @a0 ~ FstSigma (_ ':&: b)@ with @b :: t @@ a0@
      -- reduces to @a0 ~ a0@ once the kinds are known. The meta variable
      -- stays open.
      outside <- occursOutsideFamilies
      when (outside u kind) (emitError sp (KindMismatch (KMeta u) kind))
  | otherwise = do
      -- A meta variable of a variable kind, as the @a0 :: k0@ that a bare
      -- @SWrappedSing \@k0 \@a0@ gets, has a kind that only its solution
      -- gives. The two kinds unify, as in GHC. Only a kind that is a
      -- variable or an open meta variable takes part. Other kind metas
      -- keep their present rules.
      metaKind <- readMetaTvKind u >>= zonkKind
      writeMetaTv u kind
      let variableKind = case metaKind of
            TcTyVar {} -> True
            TcMetaTv {} -> True
            _ -> False
      when variableKind $ do
        actualKind <- tcTypeKind kind >>= zonkKind
        unifyKindsAt sp metaKind actualKind

-- | Zonk a kind, giving back the kind itself when nothing in it changes.
--
-- A kind is walked over and over -- every meta-variable the checker
-- allocates carries one, and every unification zonks both sides -- and
-- almost every one of those walks finds a settled kind such as
-- @TYPE (BoxedRep Lifted)@. Asking first whether the kind holds anything
-- to rewrite is a pure walk that allocates nothing, and it keeps the
-- checker from filling the heap with equal copies of the kinds it has.
zonkKind :: TcType -> TcM TcType
zonkKind kind = do
  state <- getTcState
  kinds <- getKinds
  if kindNeedsZonkIn kinds state kind then rebuildZonkedKind kind else pure kind

-- | Zonk each kind of a list. The result shares the longest end of the
-- list that does not change.
zonkKinds :: [TcType] -> TcM [TcType]
zonkKinds list =
  case list of
    [] -> pure list
    kind : rest -> do
      kind' <- zonkKind kind
      rest' <- zonkKinds rest
      pure $! if sameObject kind kind' && sameObject rest rest' then list else kind' : rest'

-- | Whether 'rebuildZonkedKind' would change anything in a kind: a solved
-- meta-variable, a type synonym to expand, or an application that
-- 'mkAppTy' normalises. The two walk the same shapes.
--
-- The functions are at the top level, and they take the state as an
-- argument. Local functions would be new closures at each call.
kindNeedsZonkIn :: TcKinds -> TcState -> TcType -> Bool
kindNeedsZonkIn kinds state kind =
  case kind of
    TcArrowTy -> False
    TcTyLit {} -> False
    TcMetaTv (Unique key) -> IntMap.member key (tcsMetaSolutions state)
    TcTyVar tyVar -> kindNeedsZonkIn kinds state (tvKind tyVar)
    -- Most kinds are 'Type'. It needs no lookup of its constructor.
    KType -> False
    TcTyConApp tyCon kindArguments arguments
      | not (tyConIsGenerative tyCon || isPlainKindTyCon kinds tyCon),
        Just synonym <- kindSynonymIn state tyCon,
        Just {} <- tsiBody synonym,
        length arguments >= length (tsiParams synonym) ->
          True
      | otherwise -> anyKindNeedsZonkIn kinds state kindArguments || anyKindNeedsZonkIn kinds state arguments
    TcKindedTyCon _ kindArguments -> anyKindNeedsZonkIn kinds state kindArguments
    TcFunTy argument result -> kindNeedsZonkIn kinds state argument || kindNeedsZonkIn kinds state result
    TcForAllTy tyVar body -> kindNeedsZonkIn kinds state (tvKind tyVar) || kindNeedsZonkIn kinds state body
    TcQualTy predicates body -> any (kindPredNeedsZonkIn kinds state) predicates || kindNeedsZonkIn kinds state body
    -- The first two shapes are those that 'mkAppTy' rewrites.
    TcAppTy TcTyCon {} _ -> True
    TcAppTy (TcAppTy TcArrowTy _) _ -> True
    TcAppTy function argument -> kindNeedsZonkIn kinds state function || kindNeedsZonkIn kinds state argument

-- | Whether one kind of a list needs a zonk. See 'kindNeedsZonkIn'.
anyKindNeedsZonkIn :: TcKinds -> TcState -> [TcType] -> Bool
anyKindNeedsZonkIn kinds state list =
  case list of
    [] -> False
    kind : rest -> kindNeedsZonkIn kinds state kind || anyKindNeedsZonkIn kinds state rest

kindPredNeedsZonkIn :: TcKinds -> TcState -> Pred -> Bool
kindPredNeedsZonkIn kinds state predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> anyKindNeedsZonkIn kinds state classKindArguments || anyKindNeedsZonkIn kinds state arguments
    EqPred left right -> kindNeedsZonkIn kinds state left || kindNeedsZonkIn kinds state right
    IParamPred _ payload -> kindNeedsZonkIn kinds state payload
    IrredPred constraint -> kindNeedsZonkIn kinds state constraint
    QuantifiedPred variables antecedents consequent ->
      any (kindNeedsZonkIn kinds state . tvKind) variables || any (kindPredNeedsZonkIn kinds state) antecedents || kindPredNeedsZonkIn kinds state consequent

-- | The kind variables of a synonym at one use, from the kinds of its
-- arguments. The body keeps the kind arguments of its poly-kinded
-- constructors, as the @k1@ and @k2@ of @Apply \@k1 \@k2 a b@ in @type a
-- \@\@ b = Apply a b@ with @(\@\@) :: (k1 ~> k2) -> k1 -> k2@. An expansion
-- must replace them, as it replaces the parameters. A kind variable that
-- no argument kind gives stays.
synonymKindSubstitution :: Maybe TypeScheme -> [TyVarId] -> [TcType] -> TcM (Map Unique TcType)
synonymKindSubstitution maybeScheme params arguments =
  case maybeScheme of
    Just (ForAll variables@(_ : _) _ _) -> do
      -- A synonym in a kind, as the @~>@ of @k1 ~> k2@, is expanded on
      -- both sides, so that the two kinds have one form.
      argumentKinds <- mapM (tcTypeKind >=> zonkKind >=> expandTcTypeSynonyms Set.empty) arguments
      paramKinds <- mapM (expandTcTypeSynonyms Set.empty . tvKind) params
      let kindVariables = Set.fromList (map tvUnique variables)
          add substitution (paramKind, argumentKind) =
            case matchTypes [paramKind] [argumentKind] of
              Just found ->
                let found' = Map.filterWithKey (\unique _ -> unique `Set.member` kindVariables) found
                 in if and (Map.intersectionWith (==) found' substitution) then found' <> substitution else substitution
              Nothing -> substitution
      pure (foldl add Map.empty (zip paramKinds argumentKinds))
    _ -> pure Map.empty

-- | Zonk a kind that needs a zonk, see 'kindNeedsZonkIn'. A part that
-- does not change stays the same object, but an application and a qualified
-- kind are always new objects.
rebuildZonkedKind :: TcType -> TcM TcType
rebuildZonkedKind kind =
  case kind of
    TcArrowTy -> pure kind
    TcTyLit {} -> pure kind
    TcMetaTv unique -> do
      solution <- readMetaTv unique
      case solution of
        Nothing -> pure kind
        Just solved -> do
          state <- getTcState
          -- Keep a settled solution and avoid another store write.
          kinds <- getKinds
          if kindNeedsZonkIn kinds state solved
            then do
              zonked <- rebuildZonkedKind solved
              writeMetaTv unique zonked
              pure zonked
            else pure solved
    TcTyVar tyVar -> do
      tyVar' <- zonkVariable tyVar
      pure $! if sameObject tyVar tyVar' then kind else TcTyVar tyVar'
    TcTyConApp tyCon kindArguments arguments -> do
      maybeSynonym <- lookupKindSynonym tyCon
      case maybeSynonym of
        Just synonym
          | Just {} <- tsiBody synonym,
            length arguments >= length (tsiParams synonym) ->
              rebuildZonkedKind =<< expandTcTypeSynonyms Set.empty kind
        _ -> do
          kindArguments' <- rebuildZonkedKinds kindArguments
          arguments' <- rebuildZonkedKinds arguments
          pure $! if sameObject kindArguments kindArguments' && sameObject arguments arguments' then kind else TcTyConApp tyCon kindArguments' arguments'
    TcFunTy argument result -> do
      argument' <- rebuildZonkedKind argument
      result' <- rebuildZonkedKind result
      pure $! if sameObject argument argument' && sameObject result result' then kind else TcFunTy argument' result'
    TcForAllTy tyVar body -> do
      tyVar' <- zonkVariable tyVar
      body' <- rebuildZonkedKind body
      pure $! if sameObject tyVar tyVar' && sameObject body body' then kind else TcForAllTy tyVar' body'
    TcQualTy predicates body -> TcQualTy <$> mapM zonkKindPred predicates <*> rebuildZonkedKind body
    -- A solved meta-variable can make the function a type constructor:
    -- @f b@ with @f := []@ becomes @[b]@. 'mkAppTy' gives the same form as
    -- a kind that has the constructor from the start.
    TcAppTy function argument -> do
      function' <- rebuildZonkedKind function
      argument' <- rebuildZonkedKind argument
      pure $! mkAppTy function' argument'
  where
    zonkKindPred predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> rebuildZonkedKinds classKindArguments <*> rebuildZonkedKinds arguments
        EqPred left right -> EqPred <$> rebuildZonkedKind left <*> rebuildZonkedKind right
        IParamPred name payload -> IParamPred name <$> rebuildZonkedKind payload
        IrredPred constraint -> IrredPred <$> rebuildZonkedKind constraint
        QuantifiedPred variables antecedents consequent ->
          QuantifiedPred
            <$> mapM zonkVariable variables
            <*> mapM zonkKindPred antecedents
            <*> zonkKindPred consequent
    zonkVariable variable = do
      kind' <- rebuildZonkedKind (tvKind variable)
      pure $! if sameObject kind' (tvKind variable) then variable else setTyVarKind kind' variable

-- | Zonk each kind of a list. See 'zonkKinds'.
rebuildZonkedKinds :: [TcType] -> TcM [TcType]
rebuildZonkedKinds list =
  case list of
    [] -> pure list
    kind : rest -> do
      kind' <- rebuildZonkedKind kind
      rest' <- rebuildZonkedKinds rest
      pure $! if sameObject kind kind' && sameObject rest rest' then list else kind' : rest'

-- | The synonym declaration of a type constructor in a kind, if it has one.
--
-- A promoted data constructor is never a synonym. The common kind
-- constructors @BoxedRep@ and @Lifted@ thus need no environment lookup.
lookupKindSynonym :: TyCon -> TcM (Maybe TypeSynonymInfo)
lookupKindSynonym tyCon = do
  state <- getTcState
  pure (kindSynonymIn state tyCon)

kindSynonymIn :: TcState -> TyCon -> Maybe TypeSynonymInfo
kindSynonymIn state tyCon
  | tyConNamespace tyCon == ResolutionNamespaceTerm = Nothing
  | otherwise = stateTypeSynonym tyCon state

defaultKindMetas :: TcType -> TcM TcType
defaultKindMetas = settleKindMetas Nothing

-- | Like 'defaultKindMetas', but a kind variable proper is left open and
-- reported to the callback instead of defaulting to 'Type'. Everything
-- else still settles, a representation meta-variable included: 'Type' is
-- the only kind a variable may still be open in.
deferKindMetas :: (Unique -> TcM ()) -> TcType -> TcM TcType
deferKindMetas = settleKindMetas . Just

-- A kind with no meta-variable in it has nothing to settle, and walking it
-- would only rebuild it as it already is.
settleKindMetas :: Maybe (Unique -> TcM ()) -> TcType -> TcM TcType
settleKindMetas _ kind
  | not (kindMentionsMeta kind) = pure kind
settleKindMetas defer kind =
  case kind of
    TcArrowTy -> pure kind
    TcTyLit {} -> pure kind
    TcMetaTv unique -> do
      solution <- readMetaTv unique
      case solution of
        Just solved -> do
          -- A partially solved kind such as @k1 -> k2@ keeps its shape; only
          -- the metas that remain inside it default.
          defaulted <- recur =<< zonkKind solved
          writeMetaTv unique defaulted
          pure defaulted
        Nothing -> do
          tracked <- isTrackedKindMeta unique
          kinds <- getKinds
          metaKind <- readMetaTvKind unique >>= zonkKind
          case (tracked, defer) of
            -- A kind argument can be a representation or a levity. In @F
            -- ('Var i) = 'Var i@ with @data V (k :: TYPE r)@, the kind of
            -- @i@ is @V \@r k@. It settles as in @TYPE r@ below.
            _
              | KRuntimeRep <- metaKind -> settleMeta unique (liftedRep kinds)
              | KLevity <- metaKind -> settleMeta unique (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
            (False, _) -> pure kind
            -- A meta of a higher kind, as the @f :: Type -> Type@ of a bare
            -- poly-kinded constructor, cannot be 'Type'. It settles to
            -- @Any@ at its own kind, as in GHC.
            (True, _)
              | metaKind /= typeKind kinds -> do
                  settledKind <- recur metaKind
                  undetermined <- undeterminedTypeOfKind settledKind
                  writeMetaTv unique undetermined >> pure undetermined
            (True, Just onDefer) -> onDefer unique >> pure kind
            (True, Nothing) ->
              writeMetaTv unique (typeKind kinds) >> pure (typeKind kinds)
    TcTyVar tyVar -> do
      kind' <- recur (tvKind tyVar)
      pure (TcTyVar (setTyVarKind kind' tyVar))
    KTYPE (TcMetaTv representation) -> do
      -- An open representation defaults to lifted, not to 'Type'. The meta
      -- may come from instantiating a representation-polymorphic kind, so
      -- this does not depend on kind-meta tracking.
      solution <- readMetaTv representation
      case solution of
        Just {} -> recur =<< zonkKind kind
        Nothing -> do
          kinds <- getKinds
          writeMetaTv representation (liftedRep kinds) >> pure (typeKind kinds)
    BoxedRep (TcMetaTv levity) -> do
      -- An open boxed levity defaults to Lifted at a kind boundary.
      solution <- readMetaTv levity
      case solution of
        Just {} -> recur =<< zonkKind kind
        Nothing -> do
          kinds <- getKinds
          writeMetaTv levity (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
          pure (liftedRep kinds)
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM recur kindArguments
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM recur kindArguments <*> mapM recur arguments
    TcFunTy argument result -> TcFunTy <$> recur argument <*> recur result
    TcForAllTy tyVar body -> do
      kind' <- recur (tvKind tyVar)
      TcForAllTy (setTyVarKind kind' tyVar) <$> recur body
    TcQualTy predicates body -> TcQualTy <$> mapM defaultKindPred predicates <*> recur body
    TcAppTy function argument -> TcAppTy <$> recur function <*> recur argument
  where
    settleMeta unique value = writeMetaTv unique value >> pure value
    recur = settleKindMetas defer
    defaultKindPred predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> mapM recur classKindArguments <*> mapM recur arguments
        EqPred left right -> EqPred <$> recur left <*> recur right
        IParamPred name payload -> IParamPred name <$> recur payload
        IrredPred constraint -> IrredPred <$> recur constraint
        QuantifiedPred variables antecedents consequent ->
          QuantifiedPred
            <$> mapM defaultVariable variables
            <*> mapM defaultKindPred antecedents
            <*> defaultKindPred consequent
    defaultVariable variable = setTyVarKind <$> recur (tvKind variable) <*> pure variable

-- | Whether a kind mentions a meta-variable anywhere, the kind of a type
-- variable it binds or occurs in included.
kindMentionsMeta :: TcType -> Bool
kindMentionsMeta kind =
  case kind of
    TcMetaTv {} -> True
    TcArrowTy -> False
    TcTyLit {} -> False
    TcTyVar tyVar -> kindMentionsMeta (tvKind tyVar)
    TcKindedTyCon _ kindArguments -> any kindMentionsMeta kindArguments
    TcTyConApp _ kindArguments arguments -> any kindMentionsMeta kindArguments || any kindMentionsMeta arguments
    TcFunTy argument result -> kindMentionsMeta argument || kindMentionsMeta result
    TcForAllTy tyVar body -> kindMentionsMeta (tvKind tyVar) || kindMentionsMeta body
    TcQualTy predicates body -> any predicateKindsMentionMeta predicates || kindMentionsMeta body
    TcAppTy function argument -> kindMentionsMeta function || kindMentionsMeta argument

-- | 'kindMentionsMeta' for a predicate. Unlike 'predicateMentionsMeta', it
-- also looks at the kind of each type variable.
predicateKindsMentionMeta :: Pred -> Bool
predicateKindsMentionMeta predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any kindMentionsMeta classKindArguments || any kindMentionsMeta arguments
    EqPred left right -> kindMentionsMeta left || kindMentionsMeta right
    IParamPred _ payload -> kindMentionsMeta payload
    IrredPred constraint -> kindMentionsMeta constraint
    QuantifiedPred variables antecedents consequent ->
      any (kindMentionsMeta . tvKind) variables
        || any predicateKindsMentionMeta antecedents
        || predicateKindsMentionMeta consequent

freshKindMeta :: TcM TcType
freshKindMeta = do
  unique <- freshUnique
  trackKindMeta unique
  recordMetaLevel unique
  pure (TcMetaTv unique)

occursInKind :: Unique -> TcType -> Bool
occursInKind needle kind =
  case kind of
    TcArrowTy -> False
    TcTyLit {} -> False
    TcMetaTv unique -> unique == needle
    TcTyVar tyVar -> occursInKind needle (tvKind tyVar)
    TcKindedTyCon _ kindArguments -> any (occursInKind needle) kindArguments
    TcTyConApp _ kindArguments arguments -> any (occursInKind needle) kindArguments || any (occursInKind needle) arguments
    TcFunTy argument result -> occursInKind needle argument || occursInKind needle result
    TcForAllTy tyVar body -> occursInKind needle (tvKind tyVar) || occursInKind needle body
    TcQualTy predicates body -> any occursInPred predicates || occursInKind needle body
    TcAppTy function argument -> occursInKind needle function || occursInKind needle argument
  where
    occursInPred predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> any (occursInKind needle) (classKindArguments <> arguments)
        EqPred left right -> occursInKind needle left || occursInKind needle right
        IParamPred _ payload -> occursInKind needle payload
        IrredPred constraint -> occursInKind needle constraint
        QuantifiedPred variables antecedents consequent ->
          any (occursInKind needle . tvKind) variables
            || any occursInPred antecedents
            || occursInPred consequent

tcTypeKind :: TcType -> TcM TcType
tcTypeKind ty =
  case ty of
    -- @(->)@ takes two ordinary types and gives one.
    TcArrowTy -> do
      kinds <- getKinds
      pure (KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds)))
    TcTyVar tyVar -> zonkKind (tvKind tyVar)
    TcTyLit literal -> do
      kinds <- getKinds
      pure (tyLitKind kinds literal)
    TcMetaTv unique -> readMetaTvKind unique >>= zonkKind
    TcKindedTyCon tyCon kindArguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo of
        Just info -> do
          let ForAll variables _ body = tciKindScheme info
          zonkKind (applySubst (Map.fromList (zip (map tvUnique variables) kindArguments)) body)
        Nothing -> tcTypeKind (TcTyCon tyCon [])
    -- The kind arguments give the kind of the constructor.
    TcTyConApp tyCon kindArguments@(_ : _) arguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo of
        Just info
          | scheme@(ForAll variables _ body) <- tciKindScheme info,
            length variables == length kindArguments -> do
              -- A visible dependent binder takes the argument itself, as
              -- for a bare constructor below.
              forM_ (visibleDependentBinders scheme) $ \(position, binder) ->
                case (lookup binder (zip variables kindArguments), drop position arguments) of
                  (Just kindArgument, argument : _) -> unifyKinds kindArgument argument
                  _ -> pure ()
              initialKind <- zonkKind (applySubst (Map.fromList (zip (map tvUnique variables) kindArguments)) body)
              foldM applyArgument initialKind arguments
        _ -> tcTypeKind (TcTyCon tyCon arguments)
    TcTyCon tyCon arguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      initialKind <-
        case maybeInfo of
          Just info
            -- A visible dependent binder takes the argument itself.
            | scheme@(ForAll binders _ _) <- tciKindScheme info,
              dependent@(_ : _) <- visibleDependentBinders scheme -> do
                (kinded, kind) <- kindedTyConUse info
                let kindArguments = case kinded of
                      TcKindedTyCon _ found -> found
                      _ -> []
                forM_ dependent $ \(position, binder) ->
                  case (lookup binder (zip binders kindArguments), drop position arguments) of
                    (Just kindArgument, argument : _) -> unifyKinds kindArgument argument
                    _ -> pure ()
                pure kind
          Just info -> instantiateTyConKind info
          Nothing -> do
            emitError Nothing (OtherError ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon)))
            kinds <- getKinds
            pure (foldr KFun (typeKind kinds) (replicate (tyConArity tyCon) (typeKind kinds)))
      foldM applyArgument initialKind arguments
    TcFunTy {} -> typeKind <$> getKinds
    TcForAllTy binder body -> do
      bodyKind <- tcTypeKind body
      pure (typeAbstractionKind binder body bodyKind)
    -- A qualified type is a function from its dictionaries, so its kind
    -- is @Type@ also when the body is not lifted. When the body is a
    -- constraint, the type is a quantified constraint with a context, as
    -- @forall x. (x ~ ()) => C (p x)@, and its kind is @Constraint@.
    TcQualTy _ body -> do
      kinds <- getKinds
      bodyKind <- tcTypeKind body >>= zonkKind
      pure (if bodyKind == constraintKind kinds then bodyKind else typeKind kinds)
    TcAppTy function argument -> tcTypeKind function >>= (`applyArgument` argument)
  where
    -- A given equality rewrites the kind only when the kind is not a
    -- function kind. Otherwise the result kind would lose its written
    -- form: under the given @k ~ j@, the kind @LoT (k -> Type)@ of an
    -- argument would become @LoT (j -> Type)@.
    applyArgument functionKind argument = do
      zonkedKind <- zonkKind functionKind
      functionKind' <- case zonkedKind of
        TcFunTy {} -> pure zonkedKind
        _ -> refineGivenKind zonkedKind
      case functionKind' of
        -- An argument without a meta variable has a kind without one. If
        -- the parameter kind also has no meta variable, the unification of
        -- the two kinds can solve nothing. The result kind does not depend
        -- on the argument, so the kind of the argument is not necessary.
        -- Without this case, each bind of a meta variable to a large type
        -- calculates the kind of each node of the type again.
        TcFunTy argumentKind resultKind
          | not (kindMentionsMeta argumentKind),
            not (kindMentionsMeta argument) ->
              pure resultKind
        TcFunTy argumentKind resultKind -> do
          actualKind <- tcTypeKind argument
          unifyKinds argumentKind actualKind
          zonkKind resultKind
        -- The argument of a @forall@ kind is a kind argument.
        TcForAllTy binder resultKind -> do
          argumentKind <- tcTypeKind argument
          unifyKinds (tvKind binder) argumentKind
          zonkKind (applySubst (Map.singleton (tvUnique binder) argument) resultKind)
        TcMetaTv {} -> do
          argumentKind <- tcTypeKind argument
          resultKind <- freshKindMeta
          unifyKinds functionKind' (TcFunTy argumentKind resultKind)
          zonkKind resultKind
        _ -> do
          kinds <- getKinds
          emitError Nothing (KindMismatch (TcFunTy (typeKind kinds) (typeKind kinds)) functionKind')
          pure (typeKind kinds)

listType :: TcType -> TcM TcType
listType ty = do
  kinds <- getKinds
  tyCon <- wiredTyCon tcWiringListTyCon (KFun (typeKind kinds) (typeKind kinds))
  pure (TcTyCon tyCon [ty])

listTypeKind :: TcType -> TcType
listTypeKind kind = KFun kind kind

runtimeRepOrLifted :: TcKinds -> TcType -> TcType
runtimeRepOrLifted kinds kind =
  case runtimeRepFromKind kind of
    Right runtimeRep -> runtimeRep
    Left _ -> liftedRep kinds

freeTypeVars :: Type -> [Text]
freeTypeVars = nub . go
  where
    go (TVar name) = [unqualifiedNameText name]
    go (TApp f a) = go f ++ go a
    go (TTypeApp f a) = go f ++ go a
    go (TInfix lhs name promotion rhs) =
      go lhs ++ maybe [] (pure . unqualifiedNameText) (typeVariableOperator name promotion) ++ go rhs
    -- As in GHC, the argument comes before the multiplicity, and the
    -- multiplicity before the result. This order is the order of the
    -- implicit quantifiers for a visible type application.
    go (TFun arrow a b) = go a ++ arrowVars arrow ++ go b
    go (TTuple _ _ _ args) = concatMap go args
    go (TUnboxedSum args) = concatMap go args
    go (TList _ _ args) = concatMap go args
    go (TParen inner) = go inner
    go (TSourceSpan _ inner) = go inner
    go (TKindSig inner kindTy) = go inner ++ go kindTy
    go (TContext preds inner) = concatMap go preds ++ go inner
    -- A variable can occur only in an implicit parameter, as @m@ in
    -- @(?impl :: Impl m) => Bool@. The signature quantifies it.
    go (TImplicitParam _ payload) = go payload
    go (TForall telescope inner) =
      filter
        (`Set.notMember` boundNames)
        (concatMap binderKindVars binders ++ go inner)
      where
        binders = forallTelescopeBinders telescope
        boundNames = Set.fromList (map tyVarBinderName binders)
    go _ = []
    binderKindVars binder = maybe [] go (tyVarBinderKind binder)
    -- The multiplicity of @a %m -> b@ can be the only use of @m@.
    arrowVars arrow =
      case arrow of
        ArrowExplicit multiplicity -> go multiplicity
        _ -> []

splitContext :: Type -> ([Type], Type)
splitContext (TSourceSpan _ inner) = splitContext inner
splitContext (TContext preds inner) = (preds, inner)
splitContext ty = ([], ty)

-- | Peel the @forall@ binders and context of a signature, continuing
-- through a @forall@ that follows the context, so @C a => forall s. body@
-- yields the same scheme as @forall s. C a => body@. A second context
-- stays in the body: a pattern synonym signature reads
-- @required => provided => body@.
splitSigma :: Type -> ([TyVarBinder], [Type], Type)
splitSigma ty =
  let (binders, qualifiedBody) = splitForalls ty
      (context, body) = splitContext qualifiedBody
      (innerBinders, innerBody) = splitForalls body
   in (binders <> innerBinders, context, innerBody)

-- | The slot of each binder that 'splitSigma' gives, in the same order. The
-- binder of a visible @forall@ has a slot, and the slot is the number of
-- such binders before it. See 'tvRequiredSlot'.
sigmaRequiredSlots :: Type -> [Maybe Int]
sigmaRequiredSlots ty =
  let (outer, qualifiedBody) = splitForallVisibilities ty
      (_, body) = splitContext qualifiedBody
      (inner, _) = splitForallVisibilities body
   in snd (mapAccumL slotOf 0 (outer <> inner))
  where
    slotOf next visible
      | visible = (next + 1, Just next)
      | otherwise = (next, Nothing)

-- | For each binder that 'splitForalls' gives, whether its @forall@ is
-- visible.
splitForallVisibilities :: Type -> ([Bool], Type)
splitForallVisibilities ty =
  case ty of
    TSourceSpan _ inner -> splitForallVisibilities inner
    TParen inner -> splitForallVisibilities inner
    TForall telescope inner ->
      let (visibilities, body) = splitForallVisibilities inner
          visible = forallTelescopeVisibility telescope == ForallVisible
       in (map (const visible) (forallTelescopeBinders telescope) <> visibilities, body)
    _ -> ([], ty)

splitForalls :: Type -> ([TyVarBinder], Type)
splitForalls ty =
  case ty of
    TSourceSpan _ inner -> splitForalls inner
    TParen inner -> splitForalls inner
    TForall telescope inner ->
      let (binders, body) = splitForalls inner
       in (forallTelescopeBinders telescope <> binders, body)
    _ -> ([], ty)

-- | The predicates of one context item. The item is checked as a type of
-- kind 'Constraint', and the checked type is then classified (see
-- 'constraintTypeToPreds'). The empty constraint @()@ gives no predicate.
-- A constraint whose head is a type family or a type variable names no
-- class yet: it is kept whole as an irreducible predicate, and the solver
-- classifies it again when the head is known.
surfacePredToPreds :: TvKindEnv -> Type -> TcM [Pred]
surfacePredToPreds tvEnv ty = do
  kinds <- getKinds
  checked <- checkSurfaceType tvEnv ty (constraintKind kinds)
  case constraintTypeToPreds kinds checked of
    Just predicates -> mapM normalizeFamilyPred predicates
    Nothing -> do
      emitError (surfaceTypeSpan ty) (OtherError ("invalid class predicate: " <> show ty))
      pure []

-- | Check the arguments of a class in an instance head, as the arguments
-- of a type application. A visible dependent binder of the class kind
-- gets its argument before the next argument is checked: in @instance
-- ToListT2 k1 k2 '[]@ of @class ToListT2 k1 k2 (ss :: [(k1, k2)])@, the
-- argument @'[]@ has the kind @[(k1, k2)]@.
checkClassArguments :: TvKindEnv -> Name -> [Type] -> TcM [TcType]
checkClassArguments tvEnv className arguments = do
  mInfo <- lookupResolvedTyCon className
  case mInfo of
    Nothing -> do
      argKinds <- classPredicateArgKinds className (length arguments)
      zipWithM (checkSurfaceType tvEnv) arguments argKinds
    Just info -> do
      (function, kind) <- kindedTyConUse info
      reverse . snd <$> foldM checkArgument ((function, kind), []) arguments
  where
    checkArgument ((function, kind), checked) argument = do
      kinds <- getKinds
      kind' <- zonkKind kind
      let (argumentKind, resultKind) = case kind' of
            KFun parameter result -> (parameter, result)
            _ -> (typeKind kinds, kind')
      argumentType <- checkSurfaceType tvEnv argument argumentKind
      bindVisibleDependentArgument function argumentType
      pure ((mkAppTy function argumentType, resultKind), argumentType : checked)

classPredicateArgKinds :: Name -> Int -> TcM [TcType]
classPredicateArgKinds className argCount = do
  mInfo <- lookupResolvedTyCon className
  case mInfo of
    Just info -> do
      kinds <- getKinds
      takeClassArgKinds kinds argCount <$> predicateClassKind info
    Nothing -> mapM (const freshKindMeta) [1 .. argCount]

predicateClassKind :: TyConInfo -> TcM TcType
predicateClassKind info = do
  kind <- instantiateTyConKind info
  zonkKind kind

takeClassArgKinds :: TcKinds -> Int -> TcType -> [TcType]
takeClassArgKinds kinds n kind
  | n <= 0 = []
  | otherwise =
      case kind of
        KFun arg rest -> arg : takeClassArgKinds kinds (n - 1) rest
        _ -> replicate n (typeKind kinds)

-- | The class arguments of an instance head. An infix class can take more
-- arguments after the parenthesized infix part: @(c & d) a@ has the
-- arguments @c@, @d@, and @a@. The parser's @instanceHeadTypes@ keeps only
-- @c@ and @d@ there.
instanceHeadArguments :: Type -> [Type]
instanceHeadArguments = go []
  where
    go arguments ty =
      case ty of
        TSourceSpan _ inner -> go arguments inner
        TApp function argument -> go (argument : arguments) function
        TTypeApp function _ -> go arguments function
        TParen inner -> go arguments inner
        TInfix left _ _ right -> left : right : arguments
        _ -> arguments
