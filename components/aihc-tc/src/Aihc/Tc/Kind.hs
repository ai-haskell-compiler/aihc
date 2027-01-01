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
    kindIsUnsettledIn,
    anyKindIsUnsettledIn,
    expandTcTypeSynonyms,
    kindMentionsMeta,
    predicateKindsMentionMeta,
  )
where

import Aihc.Resolve (Resolved (..))
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..), TypeSynonymInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Instantiate (Instantiation (..), instantiate, instantiateWithArgs)
import Aihc.Tc.Kind.Constructor
  ( TvKindEnv,
    closedDataKind,
    constraintTupleType,
    convertTypeLiteral,
    dataTupleType,
    inferBuiltinTypeConstructor,
    inferTypeConstructor,
    inferTypeVariable,
    inferUnknownType,
    kindedPartialTyCon,
    kindedTyConAt,
    knownType,
    lookupTypeVariable,
    takeVisibleArgumentKinds,
    unboxedSumType,
  )
import Aihc.Tc.Kind.Substitution (captureAvoidingType, rangeUniques, substituteAvoidingCapture, substitutePredAvoidingCapture, typeVariableUniques)
import Aihc.Tc.Kind.Syntax
  ( ParamInfo (..),
    explicitForallNames,
    flattenSurfaceContext,
    floatResultContextsFrom,
    floatResultQuantifiers,
    floatResultQuantifiersFrom,
    freeTypeVars,
    hasExtraConstraintsWildcard,
    hasWildcardType,
    instanceHeadArguments,
    isForallKind,
    isWildcardArgument,
    isWildcardContext,
    isWildcardItem,
    openForallKind,
    prenexArguments,
    prenexKindForallsFrom,
    prenexPolytype,
    promotedSyntax,
    sigmaRequiredSlots,
    splitForalls,
    splitSigma,
    surfaceTypeSpan,
    typeVariableOperator,
  )
import Aihc.Tc.Kind.Unify
  ( annotatedFamilyKinds,
    anyKindIsUnsettledIn,
    anyKindNeedsZonkIn,
    bindKindMeta,
    defaultKindMetas,
    deferKindMetas,
    expandTcTypeSynonyms,
    freshKindMeta,
    givenKindEqualities,
    instantiateForallKind,
    instantiateTyConKind,
    kindApplicationSpine,
    kindIsUnsettledIn,
    kindMentionsMeta,
    kindNeedsZonkIn,
    kindedTyConUse,
    listType,
    predicateKindsMentionMeta,
    quantifiableKind,
    refineGivenKind,
    refineGivenTyVarKinds,
    refineKeptKindArguments,
    requireRuntimeKind,
    rewriteGivenKind,
    runtimeRepOrLifted,
    settleFamilyResultKindUses,
    synonymApplicationSpine,
    tcTypeKind,
    unifyKinds,
    unifyKindsAt,
    zonkKind,
    zonkKinds,
    zonkTyVarKinds,
  )
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (normalizeFamilyPred)
import Aihc.Tc.Syntax
  ( ArrowKind (..),
    ForallTelescope (..),
    ForallVis (..),
    Name (..),
    SourceSpan,
    TupleFlavor (..),
    TyVarBSpecificity (..),
    TyVarBinder (..),
    Type (..),
    UnqualifiedName (..),
    forallTelescopeBinders,
    nameText,
    peelTypeHead,
    tyVarBinderKind,
    tyVarBinderName,
    unqualifiedNameText,
  )
import Aihc.Tc.Types
import Control.Monad (foldM, forM_, when, zipWithM, zipWithM_)
import Data.List (find, nub, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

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

-- | Check that a surface type is a value-bearing type of kind @TYPE rep@.
-- Unconstrained kind metas default to lifted representation; explicitly
-- unlifted types retain their fixed representation.
checkRuntimeType :: TvKindEnv -> Type -> TcM TcType
checkRuntimeType tvEnv ty = do
  converted <- convertSurfaceTypeWithKinds tvEnv ty
  requireRuntimeKind ty converted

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
