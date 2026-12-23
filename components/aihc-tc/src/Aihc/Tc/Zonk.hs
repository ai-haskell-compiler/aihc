-- | Zonking: replace meta-variables with their solutions.
--
-- After solving, zonking replaces all meta-variables throughout the
-- type annotations. Any remaining unsolved meta-variables become
-- ambiguity errors or are defaulted.
module Aihc.Tc.Zonk
  ( zonkType,
    zonkTyVar,
    zonkPred,
    zonkImplicitParamPred,
    defaultTypeKinds,
    defaultTypeSchemeKinds,
    defaultPartialSchemeKinds,
    defaultTyConKindScheme,
    defaultPredKinds,
    defaultTyVarKinds,
    zonkErrorKind,
    finalizeDiagnostics,
  )
where

import Aihc.Tc.Constraint (EqProvenance (..), TypeTrace (..))
import Aihc.Tc.Error (TcDiagnostic (..), TcErrorKind (..))
import Aihc.Tc.Kind (anyKindNeedsZonkIn, defaultKindMetas, kindMentionsMeta, kindNeedsZonkIn, zonkKind, zonkKinds)
import Aihc.Tc.Monad (TcDeclarations (..), TcM, TcState (..), getKinds, getTcState, getsDeclarations, largeTypeBudget, largeTypeSize, lookupSettledType, modifyDeclarations, readMetaTv, readMetaTvKind, recordSettledType, writeMetaTv)
import Aihc.Tc.Tidy (tidyDiagnostic)
import Aihc.Tc.Types
import Control.Monad (unless, (>=>))
import Data.IntMap.Strict qualified as IntMap
import Data.Text qualified as T

-- | Zonk the arguments of a class constraint @IP n a@, and give the
-- implicit parameter @?n :: a@ when @n@ is a literal name. A
-- substitution, such as the one of @bindIP \@"x"@, can make this name a
-- literal. Other predicates do not change.
zonkImplicitParamPred :: Pred -> TcM Pred
zonkImplicitParamPred predicate = do
  kinds <- getKinds
  case predicate of
    ClassPred tyCon arguments
      | isImplicitParamClass kinds tyCon ->
          classPredOrImplicitParam kinds tyCon <$> mapM zonkType arguments
    _ -> pure predicate

-- | Zonk a type: chase meta-variable solutions to their final values.
--
-- A type with nothing to chase is given back as it is. The checker zonks
-- the same types over and over -- before every unification, every
-- generalization and every annotation -- and a rebuilt copy of a settled
-- type is only heap for the collector to move. The question is decided by
-- a pure walk that allocates nothing.
--
-- A large type with no meta variable is settled after its first zonk. A
-- table keeps it, and the next zonk of an equal type does not walk it.
-- The zonk then gives the object of the table.
zonkType :: TcType -> TcM TcType
zonkType ty = do
  state <- getTcState
  kinds <- getKinds
  -- Most types are small, and one walk is sufficient for them. The walk of
  -- a large type stops early, and the table can then give the result.
  case walkSmallType kinds state largeTypeSize ty of
    budget
      | budget < 0 -> rebuildZonkedType ty
      | budget > 0 -> pure ty
    _ -> case lookupSettledType state ty of
      Just settled -> pure settled
      Nothing
        | typeNeedsZonkIn kinds state ty -> rebuildZonkedType ty
        | otherwise -> do
            unless (typeMentionsMeta ty) (recordSettledType ty)
            pure ty

-- | Walk a type to find if it needs a zonk, but only while it is small. The
-- number is how many nodes the walk can still visit. The result is:
--
-- * -1 when the type needs a zonk, see 'typeNeedsZonkIn'
-- * 0 when the type is large, see 'isLargeType'
-- * a larger number when the type is small and needs no zonk
--
-- The walk allocates nothing. The kind of a type variable is not a part of
-- the size.
walkSmallType :: TcKinds -> TcState -> Int -> TcType -> Int
walkSmallType kinds state budget ty
  | budget <= 0 = budget
  | otherwise = case ty of
      TcArrowTy -> budget - 1
      TcTyLit {} -> budget - 1
      TcMetaTv (Unique key)
        | IntMap.member key (tcsMetaSolutions state) -> -1
        | otherwise -> budget - 1
      TcTyVar tv
        | kindNeedsZonkIn kinds state (tvKind tv) -> -1
        | otherwise -> budget - 1
      TcTyConApp _ kindArgs args
        | anyKindNeedsZonkIn kinds state kindArgs -> -1
        | otherwise -> walkSmallTypes kinds state (largeTypeBudget (budget - 1) kindArgs) args
      TcFunTy a b -> walkSmallType kinds state (walkSmallType kinds state (budget - 1) a) b
      -- The other forms are rare.
      _
        | typeNeedsZonkIn kinds state ty -> -1
        | otherwise -> largeTypeBudget budget [ty]

walkSmallTypes :: TcKinds -> TcState -> Int -> [TcType] -> Int
walkSmallTypes kinds state budget types
  | budget <= 0 = budget
  | otherwise = case types of
      [] -> budget
      ty : rest -> walkSmallTypes kinds state (walkSmallType kinds state budget ty) rest

-- | Whether 'rebuildZonkedType' would change anything in a type: a solved
-- meta-variable, a kind that 'zonkKind' rewrites, or an application that
-- 'mkAppTy' normalises.
typeNeedsZonkIn :: TcKinds -> TcState -> TcType -> Bool
typeNeedsZonkIn kinds state ty = case ty of
  TcArrowTy -> False
  TcTyLit {} -> False
  TcMetaTv (Unique key) -> IntMap.member key (tcsMetaSolutions state)
  TcTyVar tv -> kindNeedsZonkIn kinds state (tvKind tv)
  TcKindedTyCon _ kindArgs -> anyKindNeedsZonkIn kinds state kindArgs
  TcTyConApp _ kindArgs args -> anyKindNeedsZonkIn kinds state kindArgs || anyTypeNeedsZonkIn kinds state args
  TcFunTy a b -> typeNeedsZonkIn kinds state a || typeNeedsZonkIn kinds state b
  TcForAllTy tv body -> kindNeedsZonkIn kinds state (tvKind tv) || typeNeedsZonkIn kinds state body
  TcQualTy preds body -> any (predNeedsZonkIn kinds state) preds || typeNeedsZonkIn kinds state body
  TcAppTy f a -> normalises f || typeNeedsZonkIn kinds state f || typeNeedsZonkIn kinds state a
  where
    -- The shapes 'mkAppTy' rewrites rather than rebuilds.
    normalises f = case f of
      TcTyCon {} -> True
      TcAppTy TcArrowTy _ -> True
      _ -> False

-- | Whether one type of a list needs a zonk. This is not a use of 'any',
-- because the closure for 'any' is a new object at each type.
anyTypeNeedsZonkIn :: TcKinds -> TcState -> [TcType] -> Bool
anyTypeNeedsZonkIn kinds state types =
  case types of
    [] -> False
    ty : rest -> typeNeedsZonkIn kinds state ty || anyTypeNeedsZonkIn kinds state rest

-- | Whether 'rebuildZonkedPred' would change anything in a predicate.
predNeedsZonkIn :: TcKinds -> TcState -> Pred -> Bool
predNeedsZonkIn kinds state predicate = case predicate of
  ClassPredApp _ classKindArguments args -> anyKindNeedsZonkIn kinds state classKindArguments || anyTypeNeedsZonkIn kinds state args
  EqPred a b -> typeNeedsZonkIn kinds state a || typeNeedsZonkIn kinds state b
  IParamPred _ payload -> typeNeedsZonkIn kinds state payload
  IrredPred constraint -> typeNeedsZonkIn kinds state constraint
  QuantifiedPred variables antecedents consequent ->
    any (kindNeedsZonkIn kinds state . tvKind) variables
      || any (predNeedsZonkIn kinds state) antecedents
      || predNeedsZonkIn kinds state consequent

-- | Zonk a type that needs a zonk, see 'typeNeedsZonkIn'.
--
-- Only the parts that change are new. A part that does not change stays
-- the same object, and the next comparison of the two types can stop at
-- it.
rebuildZonkedType :: TcType -> TcM TcType
rebuildZonkedType ty = case ty of
  TcArrowTy -> pure ty
  TcTyLit {} -> pure ty
  TcMetaTv u -> do
    mSol <- readMetaTv u
    case mSol of
      Nothing -> pure ty
      Just sol -> do
        state <- getTcState
        kinds <- getKinds
        -- A settled solution needs neither a new type nor another store write.
        if typeNeedsZonkIn kinds state sol
          then do
            zonked <- rebuildZonkedType sol
            writeMetaTv u zonked
            pure zonked
          else pure sol
  TcTyVar tv -> do
    tv' <- zonkTyVar tv
    pure $! TcTyVar tv'
  TcKindedTyCon tc kindArgs -> do
    kindArgs' <- zonkKinds kindArgs
    pure $! TcKindedTyCon tc kindArgs'
  TcTyConApp tc kindArgs args -> do
    kindArgs' <- zonkKinds kindArgs
    args' <- zonkTypeParts args
    pure $! TcTyConApp tc kindArgs' args'
  TcFunTy a b -> do
    a' <- zonkTypePart a
    b' <- zonkTypePart b
    pure $! TcFunTy a' b'
  TcForAllTy tv body -> do
    tv' <- zonkTyVar tv
    body' <- zonkTypePart body
    pure $! TcForAllTy tv' body'
  TcQualTy preds body -> do
    preds' <- mapM zonkPred preds
    body' <- zonkTypePart body
    pure $! TcQualTy preds' body'
  TcAppTy f a -> do
    f' <- zonkTypePart f
    a' <- zonkTypePart a
    pure $! mkAppTy f' a'

-- | Zonk a part of a type. This is 'zonkType' without the table of the
-- settled types, because a part of a type is mostly small.
zonkTypePart :: TcType -> TcM TcType
zonkTypePart ty = do
  state <- getTcState
  kinds <- getKinds
  if typeNeedsZonkIn kinds state ty then rebuildZonkedType ty else pure ty

-- | Zonk each type of a list. The result shares the longest end of the
-- list that does not change.
zonkTypeParts :: [TcType] -> TcM [TcType]
zonkTypeParts types =
  case types of
    [] -> pure types
    ty : rest -> do
      ty' <- zonkTypePart ty
      rest' <- zonkTypeParts rest
      pure $! if sameObject ty ty' && sameObject rest rest' then types else ty' : rest'

-- | Zonk a predicate, giving it back as it is when nothing changes.
zonkPred :: Pred -> TcM Pred
zonkPred predicate = do
  state <- getTcState
  kinds <- getKinds
  if predNeedsZonkIn kinds state predicate then rebuildZonkedPred predicate else pure predicate

rebuildZonkedPred :: Pred -> TcM Pred
rebuildZonkedPred (ClassPredApp cls classKindArguments args) = do
  classKindArguments' <- zonkKinds classKindArguments
  args' <- zonkTypeParts args
  pure $! ClassPredApp cls classKindArguments' args'
rebuildZonkedPred (EqPred a b) = EqPred <$> zonkTypePart a <*> zonkTypePart b
rebuildZonkedPred (IParamPred name payload) = IParamPred name <$> zonkTypePart payload
rebuildZonkedPred (IrredPred constraint) = IrredPred <$> zonkTypePart constraint
rebuildZonkedPred (QuantifiedPred variables antecedents consequent) =
  QuantifiedPred <$> mapM zonkTyVar variables <*> mapM zonkPred antecedents <*> zonkPred consequent

zonkTyVar :: TyVarId -> TcM TyVarId
zonkTyVar tv = do
  kind <- zonkKind (tvKind tv)
  pure $! if sameObject kind (tvKind tv) then tv else setTyVarKind kind tv

-- | Finalize every kind embedded in a type. Unlike ordinary zonking, this
-- defaults unconstrained kind metavariables to 'Type', so it must only run at
-- a module/interface boundary after kind constraints have been solved.
defaultTypeKinds :: TcType -> TcM TcType
defaultTypeKinds ty = do
  state <- getTcState
  kinds <- getKinds
  if typeNeedsDefaultKindsIn kinds state ty
    then do
      settled <- rebuildDefaultTypeKinds ty
      pure $! settled
    else pure ty

-- Preserve settled subtrees instead of new copies of their variables and lists.
typeNeedsDefaultKindsIn :: TcKinds -> TcState -> TcType -> Bool
typeNeedsDefaultKindsIn kinds state = go
  where
    go ty = case ty of
      TcMetaTv {} -> False
      TcArrowTy -> False
      TcTyLit {} -> False
      TcTyVar variable -> kindNeedsDefaultIn kinds state (tvKind variable)
      TcKindedTyCon _ arguments -> any (kindNeedsDefaultIn kinds state) arguments
      TcTyConApp _ kindArguments arguments -> any (kindNeedsDefaultIn kinds state) kindArguments || any go arguments
      TcFunTy argument result -> go argument || go result
      TcForAllTy variable body -> kindNeedsDefaultIn kinds state (tvKind variable) || go body
      TcQualTy predicates body -> any goPred predicates || go body
      -- 'mkAppTy' can normalize a constructor or arrow application.
      TcAppTy {} -> True
    goPred predicate = case predicate of
      ClassPredApp _ classKindArguments arguments -> any (kindNeedsDefaultIn kinds state) classKindArguments || any go arguments
      EqPred left right -> go left || go right
      IParamPred _ payload -> go payload
      IrredPred constraint -> go constraint
      QuantifiedPred variables antecedents consequent ->
        any (kindNeedsDefaultIn kinds state . tvKind) variables || any goPred antecedents || goPred consequent

kindNeedsDefaultIn :: TcKinds -> TcState -> TcType -> Bool
kindNeedsDefaultIn kinds state kind = kindMentionsMeta kind || kindNeedsZonkIn kinds state kind

rebuildDefaultTypeKinds :: TcType -> TcM TcType
rebuildDefaultTypeKinds ty =
  case ty of
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    TcTyVar tv -> TcTyVar <$> defaultTyVarKinds tv
    TcKindedTyCon tyCon kindArgs -> TcKindedTyCon tyCon <$> mapM defaultKindArgument kindArgs
    TcTyConApp tyCon kindArgs args -> TcTyConApp tyCon <$> mapM defaultKindArgument kindArgs <*> mapM defaultTypeKinds args
    TcFunTy argument result -> TcFunTy <$> defaultTypeKinds argument <*> defaultTypeKinds result
    TcForAllTy tv body -> TcForAllTy <$> defaultTyVarKinds tv <*> defaultTypeKinds body
    TcQualTy predicates body -> TcQualTy <$> mapM defaultPredKinds predicates <*> defaultTypeKinds body
    TcAppTy function argument -> mkAppTy <$> defaultTypeKinds function <*> defaultTypeKinds argument

-- | Settle one kind argument of a bare type constructor. Nothing at the use
-- site can have fixed it: @Proxy Tagged@ alone does not tell the kind of
-- @Tagged@. An open kind argument defaults by its own kind: a
-- representation to the lifted one, a levity to @Lifted@, and a kind to
-- 'Type'. An argument of another kind stays open.
defaultKindArgument :: TcType -> TcM TcType
defaultKindArgument argument = do
  zonked <- zonkKind argument
  case zonked of
    TcMetaTv unique -> do
      kinds <- getKinds
      metaKind <- readMetaTvKind unique >>= zonkKind
      let settled =
            case metaKind of
              KRuntimeRep -> Just (liftedRep kinds)
              KLevity -> Just (TcTyCon (kindsDataCon kinds (T.pack "Lifted") 0) [])
              KType -> Just (typeKind kinds)
              TcMetaTv {} -> Just (typeKind kinds)
              _ -> Nothing
      case settled of
        Just value -> writeMetaTv unique value >> pure value
        Nothing -> pure zonked
    _ -> defaultKindMetas zonked >>= zonkKind

defaultTypeSchemeKinds :: TypeScheme -> TcM TypeScheme
defaultTypeSchemeKinds = defaultSchemeKinds defaultTypeKinds

-- | Default the kinds of the binders of a partial signature. The other
-- kinds of the signature stay open. In @Proxy _@, the kind argument of
-- @Proxy@ is the kind of the wildcard, and the binding gives it.
defaultPartialSchemeKinds :: TypeScheme -> TcM TypeScheme
defaultPartialSchemeKinds (Scheme inferred specified predicates body) = do
  inferred' <- mapM defaultTyVarKinds inferred
  specified' <- mapM defaultTyVarKinds specified
  Scheme inferred' specified' <$> mapM zonkPred predicates <*> zonkType body

defaultTyConKindScheme :: TypeScheme -> TcM TypeScheme
defaultTyConKindScheme = defaultSchemeKinds (defaultKindMetas >=> zonkKind)

-- Complete each field before the next field can retain its deferred result.
defaultSchemeKinds :: (TcType -> TcM TcType) -> TypeScheme -> TcM TypeScheme
defaultSchemeKinds onBody (Scheme inferred specified predicates body) = do
  inferred' <- settledList defaultTyVarKinds inferred
  specified' <- settledList defaultTyVarKinds specified
  predicates' <- settledList defaultPredKinds predicates
  body' <- onBody body
  pure $! Scheme inferred' specified' predicates' body'
  where
    settledList _ [] = pure []
    settledList settle (value : rest) = do
      value' <- settle value
      rest' <- settledList settle rest
      value' `seq` pure $! (value' : rest')

defaultPredKinds :: Pred -> TcM Pred
defaultPredKinds predicate =
  case predicate of
    ClassPredApp className classKindArguments args -> ClassPredApp className <$> mapM defaultKindArgument classKindArguments <*> mapM defaultTypeKinds args
    EqPred left right -> EqPred <$> defaultTypeKinds left <*> defaultTypeKinds right
    IParamPred name payload -> IParamPred name <$> defaultTypeKinds payload
    IrredPred constraint -> IrredPred <$> defaultTypeKinds constraint
    QuantifiedPred variables antecedents consequent ->
      QuantifiedPred <$> mapM defaultTyVarKinds variables <*> mapM defaultPredKinds antecedents <*> defaultPredKinds consequent

defaultTyVarKinds :: TyVarId -> TcM TyVarId
defaultTyVarKinds tv = do
  state <- getTcState
  kinds <- getKinds
  if kindNeedsDefaultIn kinds state (tvKind tv)
    then do
      kind <- defaultKindMetas (tvKind tv) >>= zonkKind
      -- Evaluate the result before a binder list can retain the old variable.
      pure $! setTyVarKind kind tv
    else pure tv

-- | Zonk the types in one error kind.
zonkErrorKind :: TcErrorKind -> TcM TcErrorKind
zonkErrorKind kind =
  case kind of
    UnificationError left right origin provenance ->
      UnificationError <$> zonkType left <*> zonkType right <*> pure origin <*> traverse zonkProvenance provenance
    OccursCheckError variable ty ->
      OccursCheckError <$> zonkType variable <*> zonkType ty
    KindMismatch expected actual ->
      KindMismatch <$> zonkType expected <*> zonkType actual
    UnsolvedWanted predicate origin ->
      UnsolvedWanted <$> zonkPred predicate <*> pure origin
    TopLevelUnliftedBinding name ty ->
      TopLevelUnliftedBinding name <$> zonkType ty
    MissingTopLevelSignature name ty ->
      MissingTopLevelSignature name <$> zonkType ty
    RepresentationPolymorphicFunctionArgument name ty ->
      RepresentationPolymorphicFunctionArgument name <$> zonkType ty
    InstanceFunDepCoverage predicate determiners determined ->
      InstanceFunDepCoverage <$> zonkPred predicate <*> pure determiners <*> pure determined
    InstanceFunDepConflict predicate other determiners determined ->
      InstanceFunDepConflict <$> zonkPred predicate <*> zonkPred other <*> pure determiners <*> pure determined
    FunDepUnknownTyVar {} -> pure kind
    UnboundVariable {} -> pure kind
    OtherError {} -> pure kind

zonkProvenance :: EqProvenance -> TcM EqProvenance
zonkProvenance provenance = do
  actual <- zonkTrace (eqActualTrace provenance)
  expected <- zonkTrace (eqExpectedTrace provenance)
  pure provenance {eqActualTrace = actual, eqExpectedTrace = expected}
  where
    zonkTrace trace = do
      ty <- zonkType (typeTraceType trace)
      pure trace {typeTraceType = ty}

-- | Zonk and tidy the collected diagnostics.
--
-- Run this before the diagnostics leave the type checker.
-- Zonking shows the solutions that the solver found after the diagnostic.
-- Tidying replaces internal meta-variable numbers with stable display names.
finalizeDiagnostics :: TcM ()
finalizeDiagnostics = do
  kinds <- getKinds
  diagnostics <- getsDeclarations tcsDiagnostics
  zonked <- mapM zonkDiagnostic diagnostics
  modifyDeclarations (\state -> state {tcsDiagnostics = map (tidyDiagnostic kinds) zonked})
  where
    zonkDiagnostic diagnostic = do
      kind <- zonkErrorKind (diagKind diagnostic)
      pure diagnostic {diagKind = kind}
