{-# LANGUAGE OverloadedStrings #-}

-- | Normalize deriving syntax into typed plans for later strategy-specific
-- checking and System FC lowering. This module checks the shared structure;
-- individual deriving mechanisms remain responsible for inferring attached
-- contexts and validating their class-specific rules.
module Aihc.Tc.Deriving
  ( annotateAttachedDerivingTc,
    annotateDataFamilyInstDerivingTc,
    annotateStandaloneDerivingTc,
  )
where

import Aihc.Tc.Annotations
  ( TcClassMethodAnnotation (..),
    TcDerivingContext (..),
    TcDerivingPlan (..),
    TcDerivingStrategy (..),
    TcDictBinderAnnotation (..),
  )
import Aihc.Tc.Deriving.Context (GenericField (..), generic1FieldShapes)
import Aihc.Tc.Deriving.StockClass (StockMethods (..), stockClassMethodsOf)
import Aihc.Tc.Deriving.Strategy (checkDerivingStrategy, defaultStockFallback, isAutomaticTypeableClass)
import Aihc.Tc.Env (ClassInfo (..), DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetas)
import Aihc.Tc.Kind (ParamInfo (..), TvKindEnv, checkSurfaceType, defaultKindMetas, expandTcTypeSynonyms, freeTypeVars, freshKindMeta, instanceHeadArguments, isWildcardContext, makeParamEnv, surfaceContextToPreds, takeVisibleArgumentKinds, tcTypeKind, unifyKinds, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( SourceSpan,
    BinderHead,
    Decl (..),
    DerivingClause (..),
    DerivingStrategy (..),
    Extension (..),
    ForallTelescope (..),
    ForallVis (..),
    Name (..),
    SourceSpan,
    StandaloneDerivingDecl (..),
    Type (..),
    UnqualifiedName,
    knownSourceSpan,
    binderHeadName,
    binderHeadParams,
    binderResolved,
    instanceHeadName,
    nameText,
    tyVarBinderName,
    unqualifiedNameText,
  )
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Validity (appliedTyCons, isTypeFamily)
import Aihc.Tc.Zonk (defaultPredKinds, defaultTyVarKinds, defaultTypeKinds, zonkTyVar, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM, when, zipWithM, zipWithM_, (<=<), (>=>))
import Data.List (nub, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Give each deriving clause of a declaration its checked plans.
annotateAttachedDerivingTc :: [Extension] -> TyConFlavor -> BinderHead UnqualifiedName -> [DerivingClause] -> TcM [DerivingClause]
annotateAttachedDerivingTc extensions targetFlavor targetHead clauses = do
  plans <- checkAttachedDerivingPlans extensions targetFlavor targetHead clauses
  pure (annotateDerivingPlans plans clauses)

-- | Give each clause its plans. The two lists have the same length.
annotateDerivingPlans :: [[TcDerivingPlan]] -> [DerivingClause] -> [DerivingClause]
annotateDerivingPlans = zipWith (\plans clause -> clause {derivingPlans = plans})

-- | The plans of each clause, in the sequence of the clauses.
checkAttachedDerivingPlans :: [Extension] -> TyConFlavor -> BinderHead UnqualifiedName -> [DerivingClause] -> TcM [[TcDerivingPlan]]
checkAttachedDerivingPlans _ _ targetHead [] = do
  mapM_ (freshSkolemTv . tyVarBinderName) (binderHeadParams targetHead)
  pure []
checkAttachedDerivingPlans extensions targetFlavor targetHead clauses = do
  rawParams <- makeParamEnv (binderHeadParams targetHead)
  let targetName = unqualifiedNameText (binderHeadName targetHead)
  targetInfo <-
    case binderResolved (binderHeadName targetHead) of
      Just resolution -> lookupResolvedTypeSyntax resolution
      Nothing -> lookupTyCon targetName
  case targetInfo of
    Nothing -> missingTypeInfo ("deriving target " <> T.unpack targetName)
    Just info -> do
      -- The parameters take the kinds that the declaration inferred, so a
      -- higher-kinded parameter is not defaulted to 'Type' here.
      let argumentKinds = takeVisibleArgumentKinds maxBound (typeSchemeBody (tciKindScheme info))
      zipWithM_ (unifyKinds . paramKind) rawParams argumentKinds
      -- A declaration with a kind signature can have fewer binders than
      -- visible arguments, as @data FieldInfo :: Type -> Type where@ of
      -- generics-sop. The other arguments get a parameter of their own,
      -- so the target of a class of kind @Type -> Constraint@ is
      -- @FieldInfo p1@ and not the bare constructor.
      signatureParams <- zipWithM signatureParam [length rawParams + 1 ..] (drop (length rawParams) argumentKinds)
      params <- mapM defaultParam (rawParams <> signatureParams)
      dataType <- traverse derivingDataType =<< lookupDataType (tciTyCon info)
      mapM (checkClause info dataType params) clauses
  where
    defaultParam param = do
      tyVar <- defaultTyVarKinds (paramTyVar param)
      pure param {paramTyVar = tyVar, paramKind = tvKind tyVar}

    signatureParam :: Int -> TcType -> TcM ParamInfo
    signatureParam index kind = do
      let name = T.pack ("p" <> show index)
      tyVar <- freshSkolemTvOfKind name kind
      pure ParamInfo {paramName = name, paramTyVar = tyVar, paramKind = kind}

    checkClause targetInfo dataType params clause = do
      classHeads <- attachedDerivingClassHeads clause
      catMaybes <$> mapM (checkOne targetInfo dataType params (derivingStrategy clause)) classHeads

    checkOne targetInfo dataType params strategy classHead = do
      let ForAll kindVariables _ _ = tciKindScheme targetInfo
      kindArguments <- mapM (const freshKindMeta) kindVariables
      let substitution = Map.fromList (zip (map tvUnique kindVariables) kindArguments)
          specialize param =
            let kind = applySubst substitution (paramKind param)
             in param {paramKind = kind, paramTyVar = setTyVarKind kind (paramTyVar param)}
          specializedParams = map specialize params
          tvEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- specializedParams]
      (plan, hadErrors) <-
        withErrorTracking (checkDerivingPlanFor extensions targetFlavor (\classSpan -> attachedTargetType classSpan targetInfo specializedParams) dataType specializedParams tvEnv strategy classHead)
      pure (if hadErrors then Nothing else plan)

-- | Plan the deriving clauses of a data family instance. The target is the
-- family applied to the instance arguments, as in GHC. The planner takes
-- the constructors of the instance through a datatype record whose
-- parameters stand for the instance arguments ('familyInstanceDataType').
annotateDataFamilyInstDerivingTc :: [Extension] -> DataFamilyInstanceInfo -> [DerivingClause] -> TcM [DerivingClause]
annotateDataFamilyInstDerivingTc extensions info clauses = do
  dataType <- familyInstanceDataType info
  let targetFlavor = if dfiiIsNewtype info then NewtypeTyCon else DataTyCon
      params = [ParamInfo {paramName = tvName tyVar, paramTyVar = tyVar, paramKind = tvKind tyVar} | tyVar <- dfiiTyVars info]
      tvEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- params]
  plans <- mapM (checkClause dataType targetFlavor params tvEnv) clauses
  pure (annotateDerivingPlans plans clauses)
  where
    checkClause dataType targetFlavor params tvEnv clause = do
      classHeads <- attachedDerivingClassHeads clause
      catMaybes <$> mapM (checkOne dataType targetFlavor params tvEnv (derivingStrategy clause)) classHeads
    checkOne dataType targetFlavor params tvEnv strategy classHead = do
      (plan, hadErrors) <-
        withErrorTracking (checkDerivingPlanFor extensions targetFlavor (familyInstanceTargetType info) (Just dataType) params tvEnv strategy classHead)
      pure (if hadErrors then Nothing else plan)

-- | The target type of a family instance plan: the family applied to the
-- instance arguments. A class of a higher kind, as @Functor@, takes the
-- application without its last arguments. Each argument it leaves out must
-- be a type variable that no other argument mentions, as in GHC.
familyInstanceTargetType :: DataFamilyInstanceInfo -> Maybe SourceSpan -> TcType -> TcM TcType
familyInstanceTargetType info sourceSpan expectedKind =
  case dfiiFamilyType info of
    kinded@TcKindedTyCon {} -> pure kinded
    TcTyConApp family kindArguments arguments -> do
      let candidates =
            [ TcTyConApp family kindArguments kept
            | count <- [length arguments, length arguments - 1 .. 0],
              let (kept, dropped) = splitAt count arguments,
              all (droppable kept dropped) dropped
            ]
      matching <- filterM (fmap (kindAccepts expectedKind) . tcTypeKind) candidates
      case matching of
        target : _ -> do
          actualKind <- tcTypeKind target
          case expectedKind of
            KTYPE (TcTyVar _) -> pure ()
            _ -> unifyKinds expectedKind actualKind
          pure target
        [] -> do
          actualKind <- tcTypeKind (dfiiFamilyType info)
          emitError sourceSpan (KindMismatch expectedKind actualKind)
          pure (dfiiFamilyType info)
    other -> pure other
  where
    droppable kept dropped argument =
      case argument of
        TcTyVar tyVar ->
          not (any (typeMentionsTyVar tyVar) kept)
            && length (filter (== argument) dropped) == 1
        _ -> False

-- | A datatype record for the constructors of a data family instance. Each
-- instance argument that is a distinct type variable is a parameter. Each
-- other argument gets a fresh parameter that no field mentions. Thus the
-- substitution of the parameters by the instance arguments leaves the
-- fields as they are.
familyInstanceDataType :: DataFamilyInstanceInfo -> TcM DataTypeInfo
familyInstanceDataType info = do
  resultKind <- tcTypeKind (dfiiFamilyType info)
  case dfiiFamilyType info of
    TcTyCon family arguments -> do
      parameters <- zipWithM (parameterFor arguments) [0 :: Int ..] arguments
      let resultType = TcTyCon family (map TcTyVar parameters)
      pure
        DataTypeInfo
          { dtiName = dfiiFamilyName info,
            dtiTyCon = family,
            dtiTyVars = parameters,
            dtiResultKind = resultKind,
            dtiFlavor = if dfiiIsNewtype info then NewtypeTyCon else DataTyCon,
            dtiConstructors = [constructor {dciResTy = resultType} | constructor <- dfiiConstructors info],
            dtiAnnotatedRoles = [],
            dtiCType = Nothing,
            dtiTypeData = False
          }
    _ -> missingTypeInfo ("data family instance head of " <> T.unpack (dfiiFamilyName info))
  where
    parameterFor arguments index argument =
      case argument of
        TcTyVar tyVar
          | length (filter (typeMentionsTyVar tyVar) arguments) == 1 -> pure tyVar
        _ -> do
          kind <- tcTypeKind argument
          freshSkolemTvOfKind (T.pack ("p" <> show index)) kind

data AttachedDerivingClassHead = AttachedDerivingClassHead
  { attachedClassName :: !Name,
    attachedClassArguments :: ![Type],
    attachedClassSpan :: !(Maybe SourceSpan)
  }

attachedDerivingClassHeads :: DerivingClause -> TcM [AttachedDerivingClassHead]
attachedDerivingClassHeads clause =
  case derivingClasses clause of
    Left className ->
      pure [AttachedDerivingClassHead className [] (knownNameSpan className)]
    Right classTypes -> catMaybes <$> mapM classTypeHead classTypes
  where
    classTypeHead classType =
      case instanceHeadName classType of
        Just className ->
          pure
            ( Just
                AttachedDerivingClassHead
                  { attachedClassName = className,
                    attachedClassArguments = instanceHeadArguments classType,
                    attachedClassSpan = knownNameSpan className <|> typeSpan classType
                  }
            )
        Nothing -> do
          emitError (typeSpan classType) (OtherError "invalid class in deriving clause")
          pure Nothing

-- | Check one class of a deriving clause. The function gives the target
-- type for the span of the class and the kind that the class expects.
checkDerivingPlanFor :: [Extension] -> TyConFlavor -> (Maybe SourceSpan -> TcType -> TcM TcType) -> Maybe DataTypeInfo -> [ParamInfo] -> TvKindEnv -> Maybe DerivingStrategy -> AttachedDerivingClassHead -> TcM (Maybe TcDerivingPlan)
checkDerivingPlanFor extensions targetFlavor targetTypeFor dataType params tvEnv strategy classHead = do
  let className = nameText (attachedClassName classHead)
      classSpan = attachedClassSpan classHead
      suppliedArguments = attachedClassArguments classHead
  maybeClassInfo <- lookupClassNamed (attachedClassName classHead)
  case maybeClassInfo of
    Nothing -> do
      emitError classSpan (OtherError ("deriving target " <> T.unpack className <> " is not a type class"))
      pure Nothing
    Just classInfo -> do
      automaticTypeable <- isAutomaticTypeableClass className (ciOrigin classInfo)
      if automaticTypeable
        then pure Nothing
        else case unsnoc (ciTyVars classInfo) of
          Nothing -> do
            emitError classSpan (OtherError ("deriving class " <> T.unpack className <> " has no target parameter"))
            pure Nothing
          Just (prefixClassVars, targetClassVar)
            | length suppliedArguments /= length prefixClassVars -> do
                emitError classSpan (derivingArityError className (length prefixClassVars) (length suppliedArguments))
                pure Nothing
            | not (null (unboundViaTyVars tvEnv strategy)) -> do
                mapM_ (emitError classSpan . OtherError . unboundViaTyVarError) (unboundViaTyVars tvEnv strategy)
                pure Nothing
            | otherwise -> do
                -- A variable that only the class arguments mention, as @s@
                -- in @deriving newtype (MonadState s)@, is a parameter of
                -- the derived instance, as in GHC.
                extraParams <- mapM argumentParam (nub (concatMap freeTypeVars suppliedArguments) \\ Map.keys tvEnv)
                let argumentEnv = tvEnv <> Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- extraParams]
                -- Each derived instance instantiates the kind variables of
                -- the class afresh: @deriving Generic1@ on @Lift f a@
                -- gives @Generic1 \@Type (Lift f)@ for
                -- @class Generic1 (f :: k -> Type)@.
                classKindSubst <- Map.fromList <$> mapM (\tyVar -> (,) (tvUnique tyVar) <$> freshKindMeta) (ciKindTyVars classInfo)
                let instantiateClassKind = applySubst classKindSubst
                checkedArguments <- mapM defaultTypeKinds =<< zipWithM (checkSurfaceType argumentEnv) suppliedArguments (map (instantiateClassKind . tvKind) prefixClassVars)
                argumentParams <- mapM defaultArgumentParam extraParams
                declaredTargetKind <- instantiateClassKind <$> defaultKindMetas (tvKind targetClassVar)
                targetType <- targetTypeFor classSpan declaredTargetKind
                targetKind <- defaultKindMetas =<< zonkKind declaredTargetKind
                -- A poly-kinded via type, as @Wrap (Modify s)@ for
                -- @newtype Wrap (a :: k -> Type) (es :: k)@, leaves kind
                -- metas that the target kind has fixed. Settle them, as a
                -- standalone declaration does.
                checkedStrategy <- defaultDerivingStrategyKinds =<< checkDerivingStrategy extensions targetFlavor className (ciOrigin classInfo) tvEnv targetKind classSpan strategy
                fallback <- defaultStockFallback className (ciOrigin classInfo) strategy checkedStrategy
                kinds <- getKinds
                methods <- derivingClassMethods classInfo
                -- A stock Generic1 representation can fix kind metas of the
                -- parameters. Settle them before the zonk below.
                settleGeneric1Kinds kinds (mkDerivingPlan kinds classSpan checkedStrategy classInfo (map paramTyVar params) (checkedArguments <> [targetType]) dataType TcDerivingInferContext methods)
                -- The defaults of the class arguments can set a kind meta of a
                -- parameter to 'Type', as for @rep@ in @deriving (C (Ops rep))@
                -- with a poly-kinded @Ops@. Zonk the target and the parameters
                -- with the same solutions. If not, the instance head has the
                -- parameter at the old kind beside the parameter at 'Type', and
                -- instance matching sees two different variables.
                settledTarget <- zonkType targetType
                settledParams <- mapM zonkParam params
                let headTypes = checkedArguments <> [settledTarget]
                    strategyTypes = case checkedStrategy of TcDerivingVia viaType -> [viaType]; _ -> []
                    quantified = filter (\param -> any (typeMentionsTyVar (paramTyVar param)) (headTypes <> strategyTypes)) (settledParams <> argumentParams)
                pure (Just ((mkDerivingPlan kinds classSpan checkedStrategy classInfo (map paramTyVar quantified) headTypes dataType TcDerivingInferContext methods) {tcDerivingStockFallback = fallback}))
  where
    argumentParam name = do
      rawTyVar <- freshSkolemTv name
      kind <- freshKindMeta
      let tyVar = setTyVarKind kind rawTyVar
      pure ParamInfo {paramName = name, paramTyVar = tyVar, paramKind = kind}
    defaultArgumentParam param = do
      tyVar <- defaultTyVarKinds (paramTyVar param)
      pure param {paramTyVar = tyVar, paramKind = tvKind tyVar}
    zonkParam param = do
      tyVar <- zonkTyVar (paramTyVar param)
      pure param {paramTyVar = tyVar, paramKind = tvKind tyVar}

-- | Give 'Type' to each kind that the representation of a stock @Generic1@
-- plan needs as 'Type'. The field @f (g x)@ becomes @f :.: Rec1 g@, so @g x@
-- has kind 'Type'. In @newtype (f :.: g) x = Comp1 (f (g x))@ with
-- @f :: k2 -> Type@, the instance thus has @k2 = Type@, as in GHC. Other
-- plans do not change.
settleGeneric1Kinds :: TcKinds -> TcDerivingPlan -> TcM ()
settleGeneric1Kinds kinds plan
  | tcDerivingStrategy plan == TcDerivingStock,
    stockClassMethodsOf (tcDerivingClassName plan) == Just StockGeneric1Methods,
    Right shapes <- generic1FieldShapes plan =
      mapM_ settleField (concat shapes)
  | otherwise = pure ()
  where
    settleField field =
      case field of
        GenericComposed outer inner -> do
          outerKind <- zonkKind =<< tcTypeKind outer
          case outerKind of
            TcFunTy argumentKind _ -> unifyKinds (typeKind kinds) argumentKind
            _ -> pure ()
          settleField inner
        _ -> pure ()

-- | The variables a via type mentions that the datatype head does not bind.
-- A standalone declaration binds its own, but an attached clause has only
-- the parameters of the declaration it hangs off, and kind-checking the via
-- type against anything else leaves a meta-variable that no later pass can
-- solve.
unboundViaTyVars :: TvKindEnv -> Maybe DerivingStrategy -> [Text]
unboundViaTyVars tvEnv strategy =
  case strategy of
    Just (DerivingVia viaType) -> nub (freeTypeVars viaType) \\ Map.keys tvEnv
    _ -> []

unboundViaTyVarError :: Text -> String
unboundViaTyVarError name =
  "the via type mentions "
    <> T.unpack name
    <> ", which the datatype head does not bind"

attachedTargetType :: Maybe SourceSpan -> TyConInfo -> [ParamInfo] -> TcType -> TcM TcType
attachedTargetType sourceSpan targetInfo params expectedKind = do
  let tyCon = tciTyCon targetInfo
      arguments = map (TcTyVar . paramTyVar) params
      candidates =
        [ TcTyCon tyCon (take argumentCount arguments)
        | argumentCount <- [length arguments, length arguments - 1 .. 0]
        ]
  matching <- filterM (fmap (kindAccepts expectedKind) . tcTypeKind) candidates
  case matching of
    target : _ -> do
      actualKind <- tcTypeKind target
      case expectedKind of
        KTYPE (TcTyVar _) -> pure ()
        _ -> unifyKinds expectedKind actualKind
      pure target
    [] -> do
      emitError sourceSpan (KindMismatch expectedKind (typeSchemeBody (tciKindScheme targetInfo)))
      pure (TcTyCon tyCon arguments)

-- | Whether a target kind fits the kind that a class needs. A class whose
-- parameter has kind @TYPE r@ with a variable representation accepts a
-- type of any representation.
kindAccepts :: TcType -> TcType -> Bool
kindAccepts expected actual =
  expected == actual
    || case (expected, actual) of
      (_, TcMetaTv _) -> True
      (TcMetaTv _, _) -> True
      (TcFunTy left right, TcFunTy left' right') -> kindAccepts left left' && kindAccepts right right'
      (KTYPE (TcTyVar _), KTYPE _) -> True
      (KTYPE (TcMetaTv _), KTYPE _) -> True
      _ -> False

annotateStandaloneDerivingTc :: [Extension] -> StandaloneDerivingDecl -> TcM Decl
annotateStandaloneDerivingTc extensions derivingDecl = do
  (maybePlan, hadErrors) <- withErrorTracking (checkStandaloneDerivingPlan extensions derivingDecl)
  let plan = if hadErrors then Nothing else maybePlan
  pure (DeclStandaloneDeriving derivingDecl {standaloneDerivingPlan = plan})

checkStandaloneDerivingPlan :: [Extension] -> StandaloneDerivingDecl -> TcM (Maybe TcDerivingPlan)
checkStandaloneDerivingPlan extensions writtenDecl =
  case instanceHeadName (standaloneDerivingHead derivingDecl) of
    Nothing -> do
      emitError (typeSpan (standaloneDerivingHead derivingDecl)) (OtherError "invalid standalone deriving instance head")
      pure Nothing
    Just classNameSyntax -> do
      let className = nameText classNameSyntax
          classSpan = knownNameSpan classNameSyntax <|> typeSpan (standaloneDerivingHead derivingDecl)
          headArguments = instanceHeadArguments (standaloneDerivingHead derivingDecl)
          surfaceTypes = standaloneDerivingContext derivingDecl <> headArguments <> derivingStrategyTypes (standaloneDerivingStrategy derivingDecl)
          explicitNames = map tyVarBinderName (standaloneDerivingForall derivingDecl)
          implicitNames = nub (concatMap freeTypeVars surfaceTypes) \\ explicitNames
      explicitParams <- makeParamEnv (standaloneDerivingForall derivingDecl)
      implicitParams <- mapM implicitParam implicitNames
      let params = explicitParams <> implicitParams
          tvEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- params]
      maybeClassInfo <- lookupClassNamed classNameSyntax
      automaticTypeable <- maybe (pure False) (isAutomaticTypeableClass className . ciOrigin) maybeClassInfo
      case maybeClassInfo of
        Nothing -> do
          emitError classSpan (OtherError ("deriving target " <> T.unpack className <> " is not a type class"))
          pure Nothing
        Just _
          | automaticTypeable -> pure Nothing
        Just classInfo
          | length headArguments /= length (ciTyVars classInfo) -> do
              emitError classSpan (standaloneDerivingArityError className (length (ciTyVars classInfo)) (length headArguments))
              pure Nothing
          | otherwise -> do
              kinds <- getKinds
              -- The instance instantiates the kind variables of the class
              -- afresh, as in 'checkAttachedDerivingPlan'.
              classKindSubst <- Map.fromList <$> mapM (\tyVar -> (,) (tvUnique tyVar) <$> freshKindMeta) (ciKindTyVars classInfo)
              let classParamKinds = map (applySubst classKindSubst . tvKind) (ciTyVars classInfo)
              checkedHead <- zipWithM (checkSurfaceType tvEnv) headArguments classParamKinds
              checkedContext <- surfaceContextToPreds tvEnv (if wildcardContext then [] else standaloneDerivingContext derivingDecl)
              targetKind <- zonkKind (maybe (typeKind kinds) snd (unsnoc classParamKinds))
              familyInstance <- standaloneFamilyInstance checkedHead
              targetFlavor <- case familyInstance of
                Just info -> pure (if dfiiIsNewtype info then NewtypeTyCon else DataTyCon)
                Nothing -> standaloneTargetFlavor checkedHead
              checkedStrategy <- checkDerivingStrategy extensions targetFlavor className (ciOrigin classInfo) tvEnv targetKind classSpan (standaloneDerivingStrategy derivingDecl)
              -- With PolyKinds, the instance checker generalizes each open
              -- kind of the header that the user wrote, as GHC does. The plan
              -- generalizes the same kinds, so that the via type keeps the
              -- kind variables of the head and does not default them.
              when (PolyKinds `elem` extensions) $
                generalizeKindMetas AllKindMetas (map paramTyVar params)
              tyVars <- mapM (defaultTyVarKinds . paramTyVar) params
              headTypes <- mapM defaultTypeKinds checkedHead
              context <- mapM defaultPredKinds checkedContext
              fallback <- defaultStockFallback className (ciOrigin classInfo) (standaloneDerivingStrategy derivingDecl) checkedStrategy
              strategy <- defaultDerivingStrategyKinds checkedStrategy
              methods <- derivingClassMethods classInfo
              dataType <- case familyInstance of
                Just info -> Just . instantiateFamilyInstanceFields info headTypes <$> familyInstanceDataType info
                Nothing -> traverse (possibleConstructors headTypes) =<< standaloneTargetDataType headTypes
              pure (Just ((mkDerivingPlan kinds classSpan strategy classInfo tyVars headTypes dataType (if wildcardContext then TcDerivingInferContext else TcDerivingExplicitContext context) methods) {tcDerivingStockFallback = fallback, tcDerivingStandalone = True}))
  where
    derivingDecl = bindViaForall writtenDecl
    -- The context @_ =>@ or @(_) =>@ asks for the inferred context.
    wildcardContext = isWildcardContext (standaloneDerivingContext derivingDecl)
    implicitParam name = do
      rawTyVar <- freshSkolemTv name
      kind <- freshKindMeta
      let tyVar = setTyVarKind kind rawTyVar
      pure ParamInfo {paramName = name, paramTyVar = tyVar, paramKind = kind}

-- | The via type of a standalone declaration can bind variables with a
-- @forall@, as in @deriving via forall f g. f G.:.: g instance Applicative
-- (f :.: g)@. As in GHC, these variables are also the variables of the
-- instance head. Thus they become variables of the declaration, and the
-- via type is the body of the @forall@.
bindViaForall :: StandaloneDerivingDecl -> StandaloneDerivingDecl
bindViaForall derivingDecl =
  case standaloneDerivingStrategy derivingDecl of
    Just (DerivingVia viaType)
      | Just (binders, body) <- viaForall viaType ->
          derivingDecl
            { standaloneDerivingForall = standaloneDerivingForall derivingDecl <> binders,
              standaloneDerivingStrategy = Just (DerivingVia body)
            }
    _ -> derivingDecl
  where
    viaForall ty =
      case ty of
        TSourceSpan _ inner -> viaForall inner
        TParen inner -> viaForall inner
        TForall (ForallTelescope ForallInvisible binders) body -> Just (binders, body)
        _ -> Nothing

mkDerivingPlan :: TcKinds -> Maybe SourceSpan -> TcDerivingStrategy -> ClassInfo -> [TyVarId] -> [TcType] -> Maybe DataTypeInfo -> TcDerivingContext -> [TcClassMethodAnnotation] -> TcDerivingPlan
mkDerivingPlan kinds sourceSpan strategy classInfo tyVars headTypes dataType context methods =
  TcDerivingPlan
    { tcDerivingSourceSpan = sourceSpan,
      tcDerivingStrategy = strategy,
      tcDerivingStockFallback = False,
      tcDerivingStandalone = False,
      tcDerivingClassName = className,
      tcDerivingClassTyCon = ciTyCon classInfo,
      tcDerivingClassOrigin = ciOrigin classInfo,
      tcDerivingTyVars = tyVars,
      tcDerivingHeadTypes = headTypes,
      tcDerivingDataType = dataType,
      tcDerivingContext = context,
      tcDerivingClassTyVars = ciTyVars classInfo,
      tcDerivingClassSuperClasses = map (constraintTypeDictBinder kinds) (ciSuperClassTypes classInfo),
      tcDerivingClassMethods = methods,
      tcDerivingDefaultMethods = ciDefaultMethods classInfo,
      tcDerivingDefaultSignatures = map defaultSignatureObligations (ciDefaultSignatures classInfo)
    }
  where
    className = ciName classInfo
    -- A default signature can repeat the context of the method type, as
    -- @Profunctor p@ in @default _Wrapped' :: Generic s => Iso' s a@. The
    -- method type binds that variable and gives that constraint to the
    -- default body, so it is not an instance obligation. Only the remaining
    -- constraints go to the derived context, as GHC does.
    defaultSignatureObligations (methodName, ForAll _ predicates signatureBody) =
      case lookup methodName (ciMethods classInfo) of
        Just (ForAll _ methodPredicates methodBody)
          | Just substitution <- matchTypes [signatureBody] [methodBody] ->
              ( methodName,
                [ predicate
                | predicate <- predicates,
                  applySubstPred substitution predicate `notElem` methodPredicates
                ]
              )
        _ -> (methodName, predicates)

derivingClassMethods :: ClassInfo -> TcM [TcClassMethodAnnotation]
derivingClassMethods classInfo =
  zipWithM method [0 :: Int ..] (ciMethods classInfo)
  where
    method index (methodName, scheme) = do
      let methodType = schemeToType scheme
          dictType = classDictionaryType classInfo
      pure
        TcClassMethodAnnotation
          { tcClassMethodName = methodName,
            tcClassMethodType = methodType,
            tcClassMethodTyVars = fst (peelForAlls methodType),
            tcClassMethodDictType = dictType,
            tcClassMethodIndex = index
          }

classDictionaryType :: ClassInfo -> TcType
classDictionaryType classInfo =
  TcTyCon (ciTyCon classInfo) (map TcTyVar (ciTyVars classInfo))

derivingStrategyTypes :: Maybe DerivingStrategy -> [Type]
derivingStrategyTypes (Just (DerivingVia viaType)) = [viaType]
derivingStrategyTypes _ = []

-- | The flavor of the type that a standalone deriving declaration targets.
-- The lookup goes by the identity of the checked type constructor, not by
-- its name: a name lookup finds whichever type of that name the environment
-- holds first, and a newtype such as @Lit@ then loses its flavor to an
-- unrelated @Lit@ from another package.
standaloneTargetFlavor :: [TcType] -> TcM TyConFlavor
standaloneTargetFlavor headTypes =
  case reverse headTypes of
    targetType : _
      | Just targetTyCon <- tcTypeConstructor targetType -> do
          maybeInfo <- lookupTyConByIdentity targetTyCon
          pure (maybe DataTyCon tciFlavor maybeInfo)
    _ -> pure DataTyCon

-- | The data family instance that a standalone deriving declaration
-- targets, as @deriving instance Eq e => Eq (Color LCH e)@. The target is
-- the family applied to arguments that match the arguments of exactly one
-- instance. A class of a higher kind takes the family without its last
-- arguments. Thus only the arguments that the target gives must match.
standaloneFamilyInstance :: [TcType] -> TcM (Maybe DataFamilyInstanceInfo)
standaloneFamilyInstance headTypes =
  case reverse headTypes of
    TcTyCon targetTyCon targetArguments : _ -> do
      instances <- getDataFamilyInstances
      pure $ case [ info
                  | info <- instances,
                    TcTyCon family instanceArguments <- [dfiiFamilyType info],
                    family == targetTyCon,
                    length targetArguments <= length instanceArguments,
                    Just _ <- [matchTypes (take (length targetArguments) instanceArguments) targetArguments]
                  ] of
        [info] -> Just info
        _ -> Nothing
    _ -> pure Nothing

-- | Give the fields of a family instance the types of a standalone
-- deriving target. An instance argument that is not a type variable can
-- name instance variables that a field also names. In @newtype instance
-- Key (RecordGeneric backend) = RecordKey (BackendKey backend)@ of
-- @persistent@, the target @Key (RecordGeneric b)@ of a standalone
-- declaration must give the field the type @BackendKey b@. The match of
-- the instance arguments with the target arguments gives that type.
instantiateFamilyInstanceFields :: DataFamilyInstanceInfo -> [TcType] -> DataTypeInfo -> DataTypeInfo
instantiateFamilyInstanceFields info headTypes dataType =
  case (reverse headTypes, dfiiFamilyType info) of
    (TcTyCon _ targetArguments : _, TcTyCon _ instanceArguments)
      | Just substitution <- matchTypes (take (length targetArguments) instanceArguments) targetArguments ->
          let instantiate constructor =
                constructor
                  { dciFields = [field {dcfiType = applySubst substitution (dcfiType field)} | field <- dciFields constructor],
                    dciTheta = map (applySubstPred substitution) (dciTheta constructor)
                  }
           in dataType {dtiConstructors = map instantiate (dtiConstructors dataType)}
    _ -> dataType

standaloneTargetDataType :: [TcType] -> TcM (Maybe DataTypeInfo)
standaloneTargetDataType headTypes =
  case reverse headTypes of
    targetType : _ -> maybe (pure Nothing) (traverse derivingDataType <=< lookupDataType) (tcTypeConstructor targetType)
    _ -> pure Nothing

-- | Keep only the constructors that can have the type of the instance head,
-- as GHC does. For @deriving instance Eq (M t 'Nothing)@, the constructor
-- @J :: t a -> M t ('Just a)@ builds no value of the head. Thus its field
-- must not give the constraint @Eq (t a)@. A type family application can
-- reduce to any type, so a constructor with one stays.
possibleConstructors :: [TcType] -> DataTypeInfo -> TcM DataTypeInfo
possibleConstructors headTypes dataType =
  case reverse headTypes of
    target : _ -> do
      expandedTarget <- expanded target
      constructors <- filterM (possible expandedTarget) (dtiConstructors dataType)
      pure dataType {dtiConstructors = constructors}
    _ -> pure dataType
  where
    expanded = zonkType >=> expandTcTypeSynonyms Set.empty
    -- A fixed index of a GADT constructor can be in the result type or in
    -- an equality of the context.
    possible target constructor = do
      result <- expanded (dciResTy constructor)
      let substitution = fromMaybe Map.empty (matchTypes [result] [target])
          equalities = [(left, applySubst substitution right) | EqPred left right <- dciTheta constructor]
      pairs <- mapM (\(left, right) -> (,) <$> expanded (applySubst substitution left) <*> expanded right) equalities
      not . or <$> mapM differ ((result, target) : pairs)
    differ (left, right) = do
      families <- filterM isTypeFamily (concatMap appliedTyCons [left, right])
      pure (null families && apart left right)
    -- Whether two types without family applications have different
    -- constructors or literals at the same place.
    apart left right =
      case (left, right) of
        (TcTyConApp leftTyCon _ leftArguments, TcTyConApp rightTyCon _ rightArguments)
          | tyConKey leftTyCon /= tyConKey rightTyCon -> True
          | length leftArguments == length rightArguments -> or (zipWith apart leftArguments rightArguments)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          apart leftArgument rightArgument || apart leftResult rightResult
        (TcTyLit leftLiteral, TcTyLit rightLiteral) -> leftLiteral /= rightLiteral
        _ -> False

-- | The datatype record that a deriving plan reads, with one parameter for
-- each visible argument and with each constructor in terms of these
-- parameters.
--
-- A declaration with a kind signature, as @data V :: Type -> Type where@,
-- binds fewer parameters than the type has visible arguments. Each other
-- argument gets a parameter here.
--
-- A constructor in GADT syntax has its own type variables, as @b@ in
-- @V :: b -> b -> V b@. The field analysis substitutes the instance head
-- for the datatype parameters, so a field type that names @b@ would not be
-- a use of the last parameter. When the result type of a constructor is the
-- type applied to distinct variables, these variables become the datatype
-- parameters. A constructor with another result type, as @IntV :: Int -> V
-- Int@, does not change.
derivingDataType :: DataTypeInfo -> TcM DataTypeInfo
derivingDataType dataType = do
  let signatureKinds = takeVisibleArgumentKinds maxBound (dtiResultKind dataType)
  signatureTyVars <- zipWithM signatureTyVar [length (dtiTyVars dataType) + 1 ..] signatureKinds
  let tyVars = zipWith nameParameter [0 ..] (dtiTyVars dataType <> signatureTyVars)
      -- A parameter that only the kind signature gives has no source name.
      -- It takes the name of the variable of the first constructor at its
      -- position, so that a diagnostic names @b@ and not @$parameter@.
      sourceNames =
        case [variables | constructor <- dtiConstructors dataType, Just variables <- [resultVariables (dciResTy constructor)]] of
          variables : _ -> map tvName variables
          [] -> []
      nameParameter index tyVar
        | "$" `T.isPrefixOf` tvName tyVar || tyVar `elem` signatureTyVars,
          Just sourceName <- listToMaybe (drop index sourceNames) =
            mkTyVarId sourceName (tvUnique tyVar) (tvKind tyVar)
        | otherwise = tyVar
      resultKind = dropVisibleArguments (length signatureKinds) (dtiResultKind dataType)
  pure
    dataType
      { dtiTyVars = tyVars,
        dtiResultKind = resultKind,
        dtiConstructors = map (renameConstructor tyVars) (dtiConstructors dataType)
      }
  where
    signatureTyVar :: Int -> TcType -> TcM TyVarId
    signatureTyVar index = freshSkolemTvOfKind (T.pack ("p" <> show index))
    dropVisibleArguments count kind =
      case kind of
        TcFunTy _ result | count > 0 -> dropVisibleArguments (count - 1) result
        _ -> kind
    renameConstructor tyVars constructor =
      case resultVariables (dciResTy constructor) of
        Just variables
          | length variables == length tyVars,
            length (nub variables) == length variables,
            all (`elem` (dciUnivTyVars constructor <> dciExTyVars constructor)) variables ->
              let substitution = Map.fromList (zip (map tvUnique variables) (map TcTyVar tyVars))
               in constructor
                    { dciUnivTyVars = tyVars,
                      dciExTyVars = filter (`notElem` variables) (dciExTyVars constructor),
                      dciTheta = map (applySubstPred substitution) (dciTheta constructor),
                      dciFields = [field {dcfiType = applySubst substitution (dcfiType field)} | field <- dciFields constructor],
                      dciResTy = applySubst substitution (dciResTy constructor)
                    }
        _ -> constructor
    resultVariables resultType =
      case collectTypeApplications resultType of
        (TcTyCon _ arguments, applied) -> traverse variable (arguments <> applied)
        (TcKindedTyCon _ _, applied) -> traverse variable applied
        _ -> Nothing
    variable ty =
      case ty of
        TcTyVar tyVar -> Just tyVar
        _ -> Nothing

tcTypeConstructor :: TcType -> Maybe TyCon
tcTypeConstructor ty =
  case ty of
    TcTyCon tyCon _ -> Just tyCon
    TcKindedTyCon tyCon _ -> Just tyCon
    TcAppTy function _ -> tcTypeConstructor function
    _ -> Nothing

defaultDerivingStrategyKinds :: TcDerivingStrategy -> TcM TcDerivingStrategy
defaultDerivingStrategyKinds strategy =
  case strategy of
    TcDerivingVia viaType -> TcDerivingVia <$> defaultTypeKinds viaType
    _ -> pure strategy

constraintTypeDictBinder :: TcKinds -> TcType -> TcDictBinderAnnotation
constraintTypeDictBinder kinds ty =
  case constraintTypeToPred kinds ty of
    Just predicate@(ClassPred classTyCon arguments) -> TcDictBinderAnnotation (tyConName classTyCon) arguments ty predicate
    Just predicate -> TcDictBinderAnnotation "<constraint>" [] ty predicate
    Nothing -> TcDictBinderAnnotation "<constraint>" [] ty (IrredPred ty)

peelForAlls :: TcType -> ([TyVarId], TcType)
peelForAlls (TcForAllTy tyVar body) =
  let (tyVars, inner) = peelForAlls body
   in (tyVar : tyVars, inner)
peelForAlls ty = ([], ty)

derivingArityError :: Text -> Int -> Int -> TcErrorKind
derivingArityError className expected supplied =
  OtherError
    ( "deriving class "
        <> T.unpack className
        <> " expects "
        <> show expected
        <> " argument(s) before the instance target, but got "
        <> show supplied
    )

standaloneDerivingArityError :: Text -> Int -> Int -> TcErrorKind
standaloneDerivingArityError className expected supplied =
  OtherError
    ( "standalone deriving class "
        <> T.unpack className
        <> " expects "
        <> show expected
        <> " instance argument(s), but got "
        <> show supplied
    )

knownNameSpan :: Name -> Maybe SourceSpan
knownNameSpan = knownSourceSpan . nameSourceSpan


typeSpan :: Type -> Maybe SourceSpan
typeSpan ty =
  case ty of
    TSourceSpan annotation inner -> knownSourceSpan annotation <|> typeSpan inner
    TParen inner -> typeSpan inner
    TForall _ inner -> typeSpan inner
    TContext _ inner -> typeSpan inner
    TKindSig inner _ -> typeSpan inner
    _ -> Nothing

unsnoc :: [a] -> Maybe ([a], a)
unsnoc [] = Nothing
unsnoc values = Just (init values, last values)

missingTypeInfo :: String -> TcM a
missingTypeInfo message =
  abortTc ("internal type annotation error: missing " <> message)
