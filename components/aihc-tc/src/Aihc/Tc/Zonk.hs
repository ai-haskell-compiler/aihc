{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}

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
    SettledWalk (..),
    walkSettled,
    openResultKindScheme,
    zonkErrorKind,
    finalizeDiagnostics,
  )
where

import Aihc.Tc.Constraint (EqProvenance (..), TypeTrace (..))
import Aihc.Tc.Env (TyConInfo (..))
import Aihc.Tc.Error (TcDiagnostic (..), TcErrorKind (..))
import Aihc.Tc.Kind (anyKindIsUnsettledIn, anyKindNeedsZonkIn, defaultKindMetas, kindIsUnsettledIn, kindNeedsZonkIn, zonkKind, zonkKinds)
import Aihc.Tc.Monad (TcDeclarations (..), TcM, TcState (..), getKinds, getTcState, getsDeclarations, getsTcState, largeTypeSize, lookupSettledType, modifyDeclarations, readMetaTv, readMetaTvKind, recordSettledType, stateKindPolymorphicTyCon, writeMetaTv)
import Aihc.Tc.Tidy (tidyDiagnostic)
import Aihc.Tc.Types
import Control.Monad (unless, (>=>))
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Maybe (isJust)
import Data.Text qualified as T
import GHC.Exts (Int (..), Int#, isTrue#, negateInt#, (-#), (<=#))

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
zonkType ty = case ty of
  -- Most types that the checker zonks are one of these.
  TcTyConApp _ [] [] -> pure ty
  TcMetaTv unique -> zonkMetaTv ty unique
  _ -> zonkCompoundType ty

-- | Zonk a type that is a meta variable. The table of the solutions keeps
-- the zonked solution. An open variable is given back as it is.
zonkMetaTv :: TcType -> Unique -> TcM TcType
zonkMetaTv ty unique@(Unique key) = do
  -- This lookup makes no 'Maybe'.
  solution <- getsTcState (IntMap.findWithDefault ty key . tcsMetaSolutions)
  if sameObject solution ty
    then pure ty
    else do
      zonked <- zonkType solution
      -- A settled solution needs no store write.
      unless (sameObject zonked solution) (writeMetaTv unique zonked)
      pure zonked

-- | 'zonkType' for a type that can have parts.
zonkCompoundType :: TcType -> TcM TcType
zonkCompoundType ty = do
  state <- getTcState
  kinds <- getKinds
  case walkSettled NeedsZonk kinds state largeTypeSize ty of
    left
      | left < 0 -> rebuildZonkedType ty
      | left > 0 -> pure ty
    -- The type is large, and its first nodes need no zonk.
    _ -> case lookupSettledType state ty of
      Just settled -> pure settled
      Nothing
        | typeNeedsZonkIn kinds state ty -> rebuildZonkedType ty
        | otherwise -> do
            unless (typeMentionsMeta ty) (recordSettledType ty)
            pure ty

-- | What 'walkSettled' looks for.
data SettledWalk
  = -- | A part that 'rebuildZonkedType' changes.
    NeedsZonk
  | -- | A part that the finalization of a type can change: a part that needs
    -- a zonk, a meta variable, also in a kind, and an application with an
    -- open result kind. See 'openResultKindScheme'.
    NeedsFinalization

-- | Walk a type with a limit for the number of nodes, and look for a part
-- that is not settled. A negative result tells that the type has such a
-- part. A positive result tells that the full type has none. Zero tells
-- that the walk stopped at the limit.
--
-- Thus one walk tells whether the type is settled and whether it is large.
-- The walk allocates nothing. The local functions have unboxed numbers,
-- because the compiler does not find by itself that it can unbox them.
walkSettled :: SettledWalk -> TcKinds -> TcState -> Int -> TcType -> Int
walkSettled mode kinds state (I# limit) fullType = I# (go limit fullType)
  where
    !open = case mode of
      NeedsZonk -> False
      NeedsFinalization -> True
    go :: Int# -> TcType -> Int#
    go budget ty
      | isTrue# (budget <=# 0#) = budget
      | otherwise =
          case ty of
            TcTyConApp tyCon kindArguments arguments
              | anyKindIsUnsettledIn open kinds state kindArguments -> negateInt# budget
              | open && hasOpenResultKind tyCon kindArguments arguments -> negateInt# budget
              | otherwise -> goList (budget -# 1#) arguments
            TcFunTy argument result -> go (go (budget -# 1#) argument) result
            TcTyVar variable
              | kindIsUnsettledIn open kinds state (tvKind variable) -> negateInt# budget
              | otherwise -> budget -# 1#
            TcMetaTv (Unique key)
              | open || IntMap.member key (tcsMetaSolutions state) -> negateInt# budget
              | otherwise -> budget -# 1#
            TcArrowTy -> budget -# 1#
            TcTyLit {} -> budget -# 1#
            TcKindedTyCon _ kindArguments
              | anyKindIsUnsettledIn open kinds state kindArguments -> negateInt# budget
              | otherwise -> budget -# 1#
            TcAppTy function argument
              | appNormalises function -> negateInt# budget
              | otherwise -> go (go (budget -# 1#) function) argument
            TcForAllTy variable body
              | kindIsUnsettledIn open kinds state (tvKind variable) -> negateInt# budget
              | otherwise -> go (budget -# 1#) body
            TcQualTy predicates body -> go (goPreds (budget -# 1#) predicates) body
    goList :: Int# -> [TcType] -> Int#
    goList budget types =
      case types of
        [] -> budget
        ty : rest
          | isTrue# (budget <=# 0#) -> budget
          | otherwise -> goList (go budget ty) rest
    goPreds :: Int# -> [Pred] -> Int#
    goPreds budget predicates =
      case predicates of
        [] -> budget
        predicate : rest
          | isTrue# (budget <=# 0#) -> budget
          | otherwise -> goPreds (goPred budget predicate) rest
    goPred :: Int# -> Pred -> Int#
    goPred budget predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments
          | anyKindIsUnsettledIn open kinds state classKindArguments -> negateInt# budget
          | otherwise -> goList budget arguments
        EqPred left right -> go (go budget left) right
        IParamPred _ payload -> go budget payload
        IrredPred constraint -> go budget constraint
        -- Such a predicate is rare, thus the finalization does all its
        -- steps for it.
        QuantifiedPred {}
          | open || predNeedsZonkIn kinds state predicate -> negateInt# budget
          | otherwise -> budget
    hasOpenResultKind tyCon kindArguments arguments =
      not (tyConIsMonokinded tyCon)
        && null kindArguments
        && isJust (openResultKindScheme (`stateKindPolymorphicTyCon` state) tyCon (length arguments))

-- | Whether the function of an application has a shape that 'mkAppTy'
-- rewrites rather than rebuilds.
appNormalises :: TcType -> Bool
appNormalises f = case f of
  TcTyCon {} -> True
  TcAppTy TcArrowTy _ -> True
  _ -> False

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
  TcAppTy f a -> appNormalises f || typeNeedsZonkIn kinds state f || typeNeedsZonkIn kinds state a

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
-- A part that does not change stays the same object, and the next
-- comparison of the two types can stop at it. An application, a qualified
-- type, and a predicate are always new objects: a test for them gave no
-- gain. The walk does not test each part first, because the test of the
-- full type visited the parts already.
rebuildZonkedType :: TcType -> TcM TcType
rebuildZonkedType ty = case ty of
  TcArrowTy -> pure ty
  TcTyLit {} -> pure ty
  TcMetaTv u -> zonkMetaTv ty u
  TcTyVar tv -> do
    tv' <- zonkTyVar tv
    pure $! if sameObject tv tv' then ty else TcTyVar tv'
  TcTyConApp _ [] [] -> pure ty
  TcTyConApp tc kindArgs args -> do
    kindArgs' <- zonkKinds kindArgs
    args' <- rebuildZonkedTypes args
    pure $! if sameObject kindArgs kindArgs' && sameObject args args' then ty else TcTyConApp tc kindArgs' args'
  TcFunTy a b -> do
    a' <- rebuildZonkedType a
    b' <- rebuildZonkedType b
    pure $! if sameObject a a' && sameObject b b' then ty else TcFunTy a' b'
  TcForAllTy tv body -> do
    tv' <- zonkTyVar tv
    body' <- rebuildZonkedType body
    pure $! if sameObject tv tv' && sameObject body body' then ty else TcForAllTy tv' body'
  TcQualTy preds body -> do
    preds' <- mapM rebuildZonkedPred preds
    body' <- rebuildZonkedType body
    pure $! TcQualTy preds' body'
  TcAppTy f a -> do
    f' <- rebuildZonkedType f
    a' <- rebuildZonkedType a
    pure $! mkAppTy f' a'

-- | Zonk each type of a list. The result shares the longest end of the
-- list that does not change.
rebuildZonkedTypes :: [TcType] -> TcM [TcType]
rebuildZonkedTypes types =
  case types of
    [] -> pure types
    ty : rest -> do
      ty' <- rebuildZonkedType ty
      rest' <- rebuildZonkedTypes rest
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
  args' <- rebuildZonkedTypes args
  pure $! ClassPredApp cls classKindArguments' args'
rebuildZonkedPred (EqPred a b) = EqPred <$> rebuildZonkedType a <*> rebuildZonkedType b
rebuildZonkedPred (IParamPred name payload) = IParamPred name <$> rebuildZonkedType payload
rebuildZonkedPred (IrredPred constraint) = IrredPred <$> rebuildZonkedType constraint
rebuildZonkedPred (QuantifiedPred variables antecedents consequent) =
  QuantifiedPred <$> mapM zonkTyVar variables <*> mapM rebuildZonkedPred antecedents <*> rebuildZonkedPred consequent

zonkTyVar :: TyVarId -> TcM TyVarId
zonkTyVar tv = do
  kind <- zonkKind (tvKind tv)
  pure $! if sameObject kind (tvKind tv) then tv else setTyVarKind kind tv

-- | The kind variables of a type constructor, when its kind has a variable
-- that only the result kind mentions, for an application to this number
-- of visible arguments.
openResultKindScheme :: (TyCon -> Maybe TyConInfo) -> TyCon -> Int -> Maybe [TyVarId]
openResultKindScheme globals tyCon arity = do
  info <- globals tyCon
  let ForAll variables _ resultKind = tciKindScheme info
      mentioned = typesMentionedUniques (take arity (formalKinds resultKind))
  if any (\variable -> let Unique key = tvUnique variable in IntSet.notMember key mentioned) variables
    then Just variables
    else Nothing
  where
    formalKinds kind =
      case kind of
        KFun argument result -> argument : formalKinds result
        _ -> []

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
typeNeedsDefaultKindsIn kinds state ty =
  case ty of
    -- A solved variable becomes its solution.
    TcMetaTv (Unique key) -> IntMap.member key (tcsMetaSolutions state)
    TcArrowTy -> False
    TcTyLit {} -> False
    TcTyVar variable -> kindNeedsDefaultIn kinds state (tvKind variable)
    TcKindedTyCon _ arguments -> anyKindIsUnsettledIn True kinds state arguments
    TcTyConApp _ kindArguments arguments -> anyKindIsUnsettledIn True kinds state kindArguments || any (typeNeedsDefaultKindsIn kinds state) arguments
    TcFunTy argument result -> typeNeedsDefaultKindsIn kinds state argument || typeNeedsDefaultKindsIn kinds state result
    TcForAllTy variable body -> kindNeedsDefaultIn kinds state (tvKind variable) || typeNeedsDefaultKindsIn kinds state body
    TcQualTy predicates body -> any (predNeedsDefaultKindsIn kinds state) predicates || typeNeedsDefaultKindsIn kinds state body
    -- 'mkAppTy' can normalize a constructor or arrow application.
    TcAppTy function argument -> appNormalises function || typeNeedsDefaultKindsIn kinds state function || typeNeedsDefaultKindsIn kinds state argument

-- | 'typeNeedsDefaultKindsIn' for a predicate.
predNeedsDefaultKindsIn :: TcKinds -> TcState -> Pred -> Bool
predNeedsDefaultKindsIn kinds state predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> anyKindIsUnsettledIn True kinds state classKindArguments || any (typeNeedsDefaultKindsIn kinds state) arguments
    EqPred left right -> typeNeedsDefaultKindsIn kinds state left || typeNeedsDefaultKindsIn kinds state right
    IParamPred _ payload -> typeNeedsDefaultKindsIn kinds state payload
    IrredPred constraint -> typeNeedsDefaultKindsIn kinds state constraint
    QuantifiedPred variables antecedents consequent ->
      any (kindNeedsDefaultIn kinds state . tvKind) variables
        || any (predNeedsDefaultKindsIn kinds state) antecedents
        || predNeedsDefaultKindsIn kinds state consequent

kindNeedsDefaultIn :: TcKinds -> TcState -> TcType -> Bool
kindNeedsDefaultIn = kindIsUnsettledIn True

rebuildDefaultTypeKinds :: TcType -> TcM TcType
rebuildDefaultTypeKinds ty =
  case ty of
    -- A solved variable becomes its solution. The solution can be a kind:
    -- the synonym @type KindOf (a :: k) = k@ gives the kind of its
    -- argument as a type. A variable with no solution stays open.
    TcMetaTv unique -> readMetaTv unique >>= maybe (pure ty) defaultTypeKinds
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
defaultTypeSchemeKinds = defaultSchemeKinds typeNeedsDefaultKindsIn defaultTypeKinds

-- | Default the kinds of the binders of a partial signature. The other
-- kinds of the signature stay open. In @Proxy _@, the kind argument of
-- @Proxy@ is the kind of the wildcard, and the binding gives it.
defaultPartialSchemeKinds :: TypeScheme -> TcM TypeScheme
defaultPartialSchemeKinds scheme@(Scheme inferred specified predicates body) = do
  inferred' <- mapM defaultTyVarKinds inferred
  specified' <- mapM defaultTyVarKinds specified
  keepPredDepths scheme <$> (Scheme inferred' specified' <$> mapM zonkPred predicates <*> zonkType body)

defaultTyConKindScheme :: TypeScheme -> TcM TypeScheme
defaultTyConKindScheme = defaultSchemeKinds kindNeedsDefaultIn (defaultKindMetas >=> zonkKind)

-- | Default the kinds of a scheme. The first argument tells whether the
-- second argument can change the body. Most schemes need no change, and
-- they are given back as they are.
defaultSchemeKinds :: (TcKinds -> TcState -> TcType -> Bool) -> (TcType -> TcM TcType) -> TypeScheme -> TcM TypeScheme
defaultSchemeKinds bodyNeedsDefaultIn onBody scheme@(Scheme inferred specified predicates body) = do
  state <- getTcState
  kinds <- getKinds
  let binderNeedsDefault = kindNeedsDefaultIn kinds state . tvKind
      needsDefault =
        any binderNeedsDefault inferred
          || any binderNeedsDefault specified
          || any (predNeedsDefaultKindsIn kinds state) predicates
          || bodyNeedsDefaultIn kinds state body
  if needsDefault then rebuild else pure scheme
  where
    -- Complete each field before the next field can retain its deferred result.
    rebuild = do
      inferred' <- settledList defaultTyVarKinds inferred
      specified' <- settledList defaultTyVarKinds specified
      predicates' <- settledList defaultPredKinds predicates
      body' <- onBody body
      pure $! keepPredDepths scheme (Scheme inferred' specified' predicates' body')
    settledList _ [] = pure []
    settledList settle (value : rest) = do
      value' <- settle value
      rest' <- settledList settle rest
      value' `seq` pure $! (value' : rest')

defaultPredKinds :: Pred -> TcM Pred
defaultPredKinds predicate = do
  state <- getTcState
  kinds <- getKinds
  if predNeedsDefaultKindsIn kinds state predicate
    then traversePredParts defaultTyVarKinds defaultKindArgument defaultTypeKinds predicate
    else pure predicate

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
    InjectivityLimit limit predicate ->
      InjectivityLimit limit <$> zonkPred predicate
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
