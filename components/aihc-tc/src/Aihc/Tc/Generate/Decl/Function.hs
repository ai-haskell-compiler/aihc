{-# LANGUAGE OverloadedStrings #-}

-- | The check of function bindings that have a type signature, and the
-- constraints that a binding leaves.
module Aihc.Tc.Generate.Decl.Function
  ( solveBodyConstraintsWithOpenType,
    tcFunctionWithSig,
    reportPartialSigPred,
    dropSchemeTypePatterns,
    generalizableResidualPreds,
    generalizableResidualContexts,
    restrictedResidualPreds,
    restrictedResidualContexts,
    sameCtPred,
    rhsExprSpan,
    tcMatchEquation,
  )
where

import Aihc.Tc.Constraint
import Aihc.Tc.Deriving.Context (typeTyVars)
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..))
import Aihc.Tc.Generalize (collectMetaVars, nubOrd, predMetaVars, quantifiableEquality)
import Aihc.Tc.Generate.Decl.Common (CheckedSig (..), TcBindingResult (..), patternSpan, zonkPred)
import Aihc.Tc.Generate.Expr (checkRhs)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Kind (scopedSigTyVars)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), partitionTrappedCts, reportEqError, solveWanteds, solveWithImpls)
import Aihc.Tc.Solve.Defaulting (defaultAmbiguousMetas, headNormalForm)
import Aihc.Tc.Solve.Dict (DictResult (..), isDefaultedImplicitParam, reportUnsolvedDict, solveDict, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality, solveGivenEquality, splitStuckEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Syntax
  ( SourceSpan,
    Expr (..),
    Match (..),
    MatchHeadForm (..),
    Pattern (..),
    Rhs (..),
    TyVarBinder (..),
    UnqualifiedName (..),
    annotateRhsCast,
    knownSourceSpan,
    tyVarBinderKind,
    tyVarBinderName,
  )
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM_, guard, mapAndUnzipM, zipWithM)
import Data.List (find, nubBy, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Solve the constraints of a body under the givens of its signature. The
-- givens stay available after metavariable assignments and during
-- decomposition.
--
-- A partial signature leaves type variables open. The first argument is then
-- its type.
solveBodyConstraintsWithOpenType :: Maybe TcType -> [Pred] -> WantedConstraints -> TcM ()
solveBodyConstraintsWithOpenType openType givens wanteds = withGivenPredicates givens $ do
  let cts = wcSimple wanteds
  implications <- mapM addOuterGivens (wcImplications wanteds)
  residual <- filterM (fmap not . solveGivenEquality givens) cts
  solveResult <- solveWithImpls residual implications
  -- The inert set holds the stuck flat wanteds, which are in @cts@, and
  -- the wanteds that the implications deferred, which are not. An
  -- equality in the inert set always gets another attempt, also when it
  -- is in @cts@: a branch can give an equality outward to wait for a meta
  -- variable of its givens (see 'Aihc.Tc.Solve.solveWantedWithGivens'),
  -- and 'attemptClassCt' does not examine equalities.
  let deferred = filter (\ct -> isEqualityCt ct || ctEvVar ct `notElem` map ctEvVar cts) (inertDicts (srInerts solveResult))
  -- The residual holds the equalities that wait on a type family
  -- application. An implication can also defer an equality. Give it another
  -- attempt, because the enclosing solve can have solved its meta variables.
  flatStuck <- concat <$> mapM attemptClassCt cts
  deferredStuck <- concat <$> mapM attemptStuckCt deferred
  let stuck = srResidual solveResult <> flatStuck <> deferredStuck
  -- A complete signature makes every type variable of the binding rigid, so
  -- a meta-variable that survives the solve is ambiguous. Defaulting may
  -- make it concrete, which lets a second attempt discharge the constraint.
  -- Two kinds of type variables are not ambiguous. A later use can fix a
  -- type variable of a restricted top-level binding, so its constraints
  -- wait for the end of the module. The binding quantifies a type variable
  -- that a wildcard of its signature leaves open. As in GHC, defaulting does
  -- not fix it, and its constraints are errors, because the signature does
  -- not give them.
  monoMetas <- if null stuck then pure Set.empty else topLevelMonoMetas
  openMetas <- maybe (pure []) (fmap collectMetaVars . zonkType) openType
  defaulted <- defaultAmbiguousMetas (openMetas <> Set.toList monoMetas) stuck
  remaining <-
    if defaulted
      then concat <$> mapM attemptStuckCt stuck
      else pure stuck
  zonkedRemaining <- mapM (\ct -> (\predicate -> ct {ctPred = predicate}) <$> zonkPred (ctPred ct)) remaining
  let (waiting, unsolved) = partition (waitsForTopLevel monoMetas . ctPred) zonkedRemaining
  deferTopLevelCts waiting
  mapM_ reportUnsolvedDict unsolved
  where
    addOuterGivens implication = do
      outerGivens <- mapM givenConstraint givens
      pure (implication {implGivens = outerGivens <> implGivens implication})
    givenConstraint predicate = do
      evidence <- freshEvVar
      let origin = InstOrigin "class body"
      pure ((mkWantedCt predicate evidence origin Nothing) {ctFlavor = Given})
    -- Solve what it can and collect the rest. Reporting waits until
    -- defaulting has had its turn.
    attemptClassCt ct
      | isDictionaryPred (ctPred ct) = do
          -- The solve above gave evidence to most wanteds. Such a wanted
          -- needs no other attempt.
          evidence <- lookupEvidence (ctEvVar ct)
          case evidence of
            Just _ -> pure []
            Nothing -> do
              result <- solveDictWithGivens givens ct
              case result of
                DictSolved -> pure []
                DictStuck stuck -> pure [stuck]
      | otherwise = pure []
    -- An equality that waits on a type family application gets another
    -- attempt after defaulting.
    attemptStuckCt ct
      | EqPred {} <- ctPred ct = do
          result <- solveEquality ct
          case result of
            EqSolved -> pure []
            EqStuck stuck -> pure [stuck]
            EqError errCt -> do
              case ctPred errCt of
                EqPred left right ->
                  emitError (ctLoc errCt) (UnificationError left right (ctOrigin errCt) (ctEqProvenance errCt))
                predicate ->
                  emitError (ctLoc errCt) (UnsolvedWanted predicate (ctOrigin errCt))
              pure []
      | otherwise = attemptClassCt ct
    isEqualityCt ct =
      case ctPred ct of
        EqPred {} -> True
        _ -> False
    isDictionaryPred predicate =
      case predicate of
        ClassPred {} -> True
        IParamPred {} -> True
        -- A stuck constraint is dictionary-shaped: it reduces to a class
        -- constraint or to the empty constraint tuple, never to evidence
        -- that is erased.
        IrredPred {} -> True
        EqPred {} -> False
        QuantifiedPred {} -> False

-- | Instantiate a type scheme with fresh skolems for type-checking while
-- preserving the scheme predicates as scoped givens for the checked body.
-- Unlike regular instantiation (which uses metas), this produces rigid
-- type variables that cannot be unified during constraint solving.
skolemizeQualified :: TypeScheme -> TcM ([TyVarId], [Pred], TcType)
skolemizeQualified (ForAll tvs preds body) = do
  (skolems, subst) <- foldM extendSubst ([], Map.empty) tvs
  pure (skolems, map (applySubstPred subst) preds, applySubst subst body)
  where
    extendSubst (skolems, subst) tv = do
      rawSkolem <- freshSkolemTv (tvName tv)
      let skolem = setTyVarKind (applySubst subst (tvKind tv)) rawSkolem
      pure (skolems <> [skolem], Map.insert (tvUnique tv) (TcTyVar skolem) subst)

-- | Type-check a function with a known type signature.
-- The signature's type variables are opened as rigid skolems so that
-- the body is checked against them. GADT patterns generate implication
-- constraints using the signature's skolems as given equalities.
tcFunctionWithSig :: Entity -> Text -> CheckedSig -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcFunctionWithSig key displayName sig matchesWithTypeArguments = do
  let scheme = checkedSigScheme sig
      Scheme _ specified _ _ = scheme
  -- The type checker opens all the binders of the signature. Thus the
  -- equations do not bind them, and the patterns for types go away. Such a
  -- pattern gives its name to the type variable of the binder in its
  -- equation.
  (matches, matchAliases) <- dropSchemeTypePatterns specified matchesWithTypeArguments
  ((skolems, sigPreds, sigTy, matches'), failed) <-
    withErrorTracking $ do
      -- Open the scheme with skolems (not metas) for checking.
      (skolems, sigPreds, sigTy) <- skolemizeQualified scheme
      (argTys, resTy, arityMatches, arityCts) <- splitMatchType sigTy matches
      -- Check each equation against the signature types. The explicit
      -- forall variables scope over the equations.
      let scoped = scopedSigTyVars (checkedSigScopedNames sig) skolems
          -- The type variable of a visible binder, by the name of the
          -- binder.
          binderTyVar name =
            Map.lookup name scoped <|> ((\tyVar -> (tyVar, tvKind tyVar)) <$> find ((== name) . tvName) skolems)
          withAliases aliases
            | null aliases = id
            | otherwise = withImpliedScopedTyVars (Map.fromList [(alias, tyVar) | (alias, name) <- aliases, Just tyVar <- [binderTyVar name]])
      results <-
        withGivenPredicates sigPreds $
          withScopedTyVars scoped $
            zipWithM
              (\aliases -> withAliases aliases . tcMatchEquation (Just (TypeSignatureOrigin (checkedSigName sig) (checkedSigSpan sig))) argTys resTy)
              matchAliases
              arityMatches
      let allWanteds = simpleWanteds arityCts <> foldMap snd results
      restriction <- tcMonomorphismRestriction
      if checkedSigPartial sig && restriction && null sigPreds && all (null . matchPats) matches
        then solveRestrictedPartialSig sig sigTy allWanteds
        else solveBodyConstraintsWithOpenType (sigTy <$ guard (checkedSigPartial sig)) sigPreds allWanteds
      pure (skolems, sigPreds, sigTy, map fst results)
  if failed
    then pure (Nothing, [])
    else do
      -- Close the binding over the same skolems that occur in its checked body.
      let qualifiedTy
            | null sigPreds = sigTy
            | otherwise = TcQualTy sigPreds sigTy
          checkedTy = foldr TcForAllTy qualifiedTy skolems
      zonkedTy <- zonkType checkedTy
      pure (Just matches', [TcBindingResult key displayName zonkedTy])

-- | Solve the constraints of a restricted binding with a partial signature.
--
-- As in GHC, a partial signature without a context does not stop the
-- monomorphism restriction. In @limit :: _@ and @limit = 3@, a later use of
-- @limit@ can fix the type variable that the wildcard leaves open. Thus the
-- constraints wait for the end of the module, as for a binding without a
-- signature.
solveRestrictedPartialSig :: CheckedSig -> TcType -> WantedConstraints -> TcM ()
solveRestrictedPartialSig sig sigTy wanteds = do
  solved <- solveWanteds wanteds
  mapM_ (reportPartialSigPred sig) =<< restrictedResidualPreds sigTy solved

-- | Report a constraint that a binding needs and its partial signature does
-- not give. As in GHC, only the extra-constraints wildcard lets the binding
-- abstract over such a constraint.
reportPartialSigPred :: CheckedSig -> Pred -> TcM ()
reportPartialSigPred sig predicate =
  emitError (checkedSigSpan sig) (UnsolvedWanted predicate (SigOrigin (checkedSigSpan sig)))

-- | 'dropTypePatterns' for each equation of a binding whose scheme has the
-- given specified binders.
dropSchemeTypePatterns :: [TyVarId] -> [Match] -> TcM ([Match], [[(Text, Text)]])
dropSchemeTypePatterns specified =
  mapAndUnzipM (dropTypePatterns [(slot, tvName binder) | binder <- specified, Just slot <- [tvRequiredSlot binder]] (map tvName specified))

-- | Remove the patterns for types of an equation. These are the patterns at
-- the positions of the visible binders of the signature, and the type
-- abstractions. The arguments are the visible binders and the names of all
-- the specified binders of the signature.
--
-- The second result has the name of each such pattern, with the name of its
-- binder. As in GHC, the name is the type argument in the types of the
-- equation: in @f :: forall a -> a -> a@ and @f t x = (x :: t)@, the name
-- @t@ is the type variable @a@. In @g :: forall a. a -> a@ and
-- @g \@t x = (x :: t)@, it is also @a@. A type abstraction binds the first
-- binder after the binder of the previous pattern for a type.
dropTypePatterns :: [(Int, Text)] -> [Text] -> Match -> TcM (Match, [(Text, Text)])
dropTypePatterns required specified match
  | null required && not (any (isJust . abstractionOf) (matchPats match)) = pure (match, [])
  | otherwise = do
      (patterns, aliases) <- go 0 specified (matchPats match)
      pure (match {matchPats = patterns, matchHeadForm = MatchHeadPrefix}, aliases)
  where
    go :: Int -> [Text] -> [Pattern] -> TcM ([Pattern], [(Text, Text)])
    go _ _ [] = pure ([], [])
    go position binders (pattern' : rest)
      | Just abstraction <- abstractionOf pattern' =
          case binders of
            _ | isJust (tyVarBinderKind abstraction) -> failAt pattern' "unsupported: a type abstraction of an equation has a kind signature" >> go position (drop 1 binders) rest
            [] -> failAt pattern' "the equation has more type abstractions than the signature has type variables" >> go position [] rest
            binder : later -> withAlias (tyVarBinderName abstraction) binder <$> go position later rest
      | Just binder <- lookup position required = do
          name <-
            case binderPattern pattern' of
              Just name -> pure name
              Nothing -> "_" <$ failAt pattern' "unsupported: a required type argument can only have a wildcard pattern or a variable pattern"
          withAlias name binder <$> go (position + 1) (drop 1 (dropWhile (/= binder) binders)) rest
      | otherwise = withPattern pattern' <$> go (position + 1) binders rest
    withPattern pattern' (patterns, aliases) = (pattern' : patterns, aliases)
    withAlias name binder (patterns, aliases) = (patterns, [(name, binder) | name /= "_"] <> aliases)
    -- The pattern goes away, thus the error is at the equation.
    failAt pattern' message = emitError (knownSourceSpan (matchSourceSpan match) <|> patternSpan pattern') (OtherError message)
    abstractionOf pattern' =
      case pattern' of
        PSourceSpan _ inner -> abstractionOf inner
        PTypeBinder binder -> Just binder
        _ -> Nothing
    -- The name of a variable pattern or a wildcard.
    binderPattern pattern' =
      case pattern' of
        PSourceSpan _ inner -> binderPattern inner
        PParen inner -> binderPattern inner
        PWildcard -> Just "_"
        PVar name -> Just (unqualifiedNameText name)
        _ -> Nothing

generalizableResidualPreds :: TcType -> SolveResult -> TcM [Pred]
generalizableResidualPreds inferredType solveResult = map fst <$> generalizableResidualContexts inferredType solveResult

-- | 'generalizableResidualPreds' with the nested depth of each predicate
-- (see 'ctNestedDepth').
generalizableResidualContexts :: TcType -> SolveResult -> TcM [(Pred, Int)]
generalizableResidualContexts inferredType solveResult = do
  (openCts, trappedCts) <- openResidualCts inferredType solveResult
  -- A trapped constraint is not a part of the context. It waits for the end
  -- of the module if it mentions a type variable of a restricted top-level
  -- binding, because a later use can fix that variable. Nothing can solve
  -- each other trapped constraint.
  outerMetas <- filterM isOuterMeta (nubOrd (concatMap (predMetaVars . ctPred) trappedCts))
  let (waitingCts, lostCts) = partition (any (`elem` outerMetas) . predMetaVars . ctPred) trappedCts
  deferTopLevelCts waitingCts
  forM_ (nubBy sameCtPred lostCts) reportUnsolvedDict
  -- A constraint on the type variables of a restricted top-level binding
  -- waits for the end of the module, as in GHC. A later use can still fix
  -- these type variables.
  -- A binding without an open constraint does not need the metas. A walk
  -- of all deferred constraints for each binding takes quadratic time.
  monoMetas <- if null openCts then pure Set.empty else topLevelMonoMetas
  let (deferredCts, polymorphicCts) = partition (waitsForTopLevel monoMetas . ctPred) openCts
  deferTopLevelCts deferredCts
  -- Every occurrence still needs evidence, even when equal predicates share
  -- one constraint in the generalized type. The proof of an equality is
  -- the coercion that the caller gives for it.
  forM_ polymorphicCts bindGivenEvidence
  pure (nestedContexts polymorphicCts)

-- | The different predicates of some wanteds, each with its nested depth.
-- A predicate that also has a wanted without a nested depth gets the
-- depth zero.
nestedContexts :: [Ct] -> [(Pred, Int)]
nestedContexts cts
  | all ((== 0) . ctNestedDepth) cts = [(ctPred ct, 0) | ct <- distinct]
  | otherwise = [(ctPred ct, minimum [ctNestedDepth other | other <- cts, sameCtPred ct other]) | ct <- distinct]
  where
    distinct = nubBy sameCtPred cts

-- | The residual constraints of a binding that the monomorphism restriction
-- applies to.
--
-- The binding does not abstract over a class constraint. Thus, the
-- constrained type variables stay meta-variables, and their constraints
-- wait for the end of the module. A later use, such as @diffDays d0 d1 <=
-- maxlag@ for @maxlag = 7@, can fix them. The binding still abstracts over
-- an implicit parameter, as before.
--
-- These type variables belong to the module, so they get the level of the
-- top of the module. Thus, neither this binding nor a later binding that
-- uses it can quantify them. In @shape b = if b then square else circle@
-- with @square = "square"@ under OverloadedStrings, the result type of
-- @shape@ is the type variable of @square@.
restrictedResidualPreds :: TcType -> SolveResult -> TcM [Pred]
restrictedResidualPreds inferredType solveResult = map fst <$> restrictedResidualContexts False inferredType solveResult

-- | 'restrictedResidualPreds' with the nested depth of each predicate.
--
-- With the flag, the binding also abstracts over a wanted of a nested
-- context that the binding does not reach (see 'ctNestedDepth'). In GHC,
-- the quantifier of that context stays in the type of the binding, and
-- the restriction does not apply to it. With @via :: T -> forall a. C a
-- => a -> Int@, the binding @eq = via@ has the type @T -> forall a. C a
-- => a -> Int@. Here, its scheme is @forall a. C a => T -> a -> Int@.
--
-- A type variable that an other constraint of the binding constrains
-- stays monomorphic. Thus a nested wanted that mentions such a variable
-- waits with the other constraints.
restrictedResidualContexts :: Bool -> TcType -> SolveResult -> TcM [(Pred, Int)]
restrictedResidualContexts nested inferredType solveResult = do
  (openCts, trappedCts) <- openResidualCts inferredType solveResult
  let (implicitCts, classCts) = partition (isImplicitParam . ctPred) openCts
  (reachedCts, constraintCts) <-
    if nested && any ((> 0) . ctNestedDepth) classCts
      then do
        let (nestedCts, plainCts) = partition ((> 0) . ctNestedDepth) classCts
        constrained <- concat <$> mapM headNormalForm (plainCts <> trappedCts)
        outer <- filterM isOuterMeta (nubOrd (concatMap (predMetaVars . ctPred) nestedCts))
        let (free, held) = settleNested (Set.fromList (outer <> concatMap predMetaVars constrained)) nestedCts
        pure (free, plainCts <> held)
      else pure ([], classCts)
  let parameterCts = implicitCts <> reachedCts
      deferredCts = constraintCts <> trappedCts
  deferTopLevelCts deferredCts
  forM_ parameterCts bindGivenEvidence
  -- The type variables that the constraints constrain after their
  -- reduction through the instances, as in GHC. In @skipSome (char '*')@,
  -- @MonadPlus (ParsecT e s m)@ only constrains @s@, so @m@ generalizes.
  reduced <- concat <$> mapM headNormalForm deferredCts
  promoteTypes (TcLevel 0) (map TcMetaTv (nubOrd (concatMap predMetaVars reduced)))
  pure (nestedContexts parameterCts)
  where
    -- The nested wanteds that mention no constrained type variable, and
    -- the others. A nested wanted that stays constrains its type
    -- variables too.
    settleNested constrained candidates =
      let isFree ct =
            let metas = predMetaVars (ctPred ct)
             in not (null metas) && not (any (`Set.member` constrained) metas)
          (free, held) = partition isFree candidates
       in if null held
            then (free, [])
            else
              let (free', held') = settleNested (Set.union constrained (Set.fromList (concatMap (predMetaVars . ctPred) held))) free
               in (free', held <> held')
    isImplicitParam predicate =
      case predicate of
        IParamPred {} -> True
        _ -> False

bindGivenEvidence :: Ct -> TcM ()
bindGivenEvidence ct =
  bindEvidence (ctEvVar ct) $ case ctPred ct of
    predicate@EqPred {} -> EvCoercion (GivenCo predicate)
    predicate -> EvGiven predicate

sameCtPred :: Ct -> Ct -> Bool
sameCtPred left right = equalPred (ctPred left) (ctPred right)

-- | The type variables of the restricted top-level bindings of the module
-- that are still open.
topLevelMonoMetas :: TcM (Set.Set Unique)
topLevelMonoMetas = do
  deferred <- getTopLevelDeferredCts
  predicates <- mapM (zonkPred . ctPred) deferred
  pure (Set.fromList (concatMap predMetaVars predicates))

-- | Whether a constraint only mentions open type variables of restricted
-- top-level bindings. Such a constraint waits for the end of the module.
waitsForTopLevel :: Set.Set Unique -> Pred -> Bool
waitsForTopLevel monoMetas predicate =
  case predicateTypes of
    -- A quantified constraint and an implicit parameter never wait.
    Nothing -> False
    Just types -> not (null metas) && all (`Set.member` monoMetas) metas && null (concatMap typeTyVars types)
  where
    metas = predMetaVars predicate
    predicateTypes =
      case predicate of
        ClassPred _ arguments -> Just arguments
        EqPred left right -> Just [left, right]
        IParamPred {} -> Nothing
        IrredPred constraint -> Just [constraint]
        QuantifiedPred {} -> Nothing

-- | The residual constraints of a binding that a caller can still supply.
-- Defaulting fixes each ambiguous type variable first. A constraint that
-- becomes concrete and has no instance is reported here.
--
-- The second result is the trapped constraints. A caller cannot supply
-- them (see 'partitionTrappedCts').
openResidualCts :: TcType -> SolveResult -> TcM ([Ct], [Ct])
openResidualCts inferredType solveResult = do
  initialCts <- mapM zonkCtPred (srResidual solveResult <> inertDicts (srInerts solveResult))
  -- A meta-variable that the binding type or the environment mentions still
  -- becomes a quantified type variable, so defaulting must leave it alone.
  -- Anything else is ambiguous and the Haskell 2010 rule may make it
  -- concrete.
  keep <- generalizedMetaVars inferredType initialCts
  defaulted <- defaultAmbiguousMetas keep initialCts
  -- A stuck equality that the context cannot hold can have a part that it
  -- can hold, as for a local binding group (see 'splitStuckEquality'). In
  -- @gram (Box x) = [str "[", x]@ with @str :: PI m -> m (PI m)@ and
  -- @newtype Box f = Box (f String)@, the residual @t0 (PI t0) ~ t0
  -- [Char]@ splits to @PI t0 ~ [Char]@, and the binding abstracts over it.
  -- The grammars of the tests of @grammatical-parsers@ have this form.
  -- The parts replace the equality only when the binding abstracts over
  -- each of them. Otherwise the equality stays whole, and its error names
  -- the original types.
  isFamily <- isTypeFamilyTyCon
  splitCts <- concat <$> mapM (splitUnquantifiable isFamily keep) initialCts
  allResidualCts <- mapM zonkCtPred splitCts
  -- GHC never infers a HasCallStack constraint. An unsolved call-stack
  -- parameter gets the empty call stack. An unsolved exception-context
  -- parameter gets the empty exception context.
  let (callStackCts, residualCts) = partition (isDefaultedImplicitParam . ctPred) allResidualCts
  mapM_ reportUnsolvedDict callStackCts
  -- An equality that waited for a given of its branch can be false. No
  -- caller can prove it, so the binding must not abstract over it.
  falseCts <- filterM isFalseEquality residualCts
  mapM_ reportEqError (nubBy sameCtPred falseCts)
  let falseEvidence = map ctEvVar falseCts
      possibleCts = filter ((`notElem` falseEvidence) . ctEvVar) residualCts
      (openCts, defaultedCts) = partition (predicateCanGeneralize isFamily . ctPred) possibleCts
  -- Defaulting makes an ambiguous meta-variable concrete. A constraint that
  -- became concrete this way has an instance in most cases, so give the
  -- dictionary solver a second attempt before the error report. Every
  -- occurrence needs its own evidence, so the attempt covers each
  -- constraint, also when two constraints have the same predicate.
  concreteCts <- attemptAgain defaulted defaultedCts
  -- A fully concrete residual cannot be discharged by a caller-supplied
  -- dictionary, so reject it at the originating expression.
  forM_ (nubBy sameCtPred concreteCts) reportUnsolvedDict
  (trappedCts, suppliedCts) <- partitionTrappedCts openCts
  stuckTrappedCts <- attemptAgain defaulted trappedCts
  pure (suppliedCts, stuckTrappedCts)
  where
    zonkCtPred ct = do
      pred' <- zonkPred (ctPred ct)
      pure (ct {ctPred = pred'})

    isFalseEquality ct =
      case ctPred ct of
        EqPred {} | not (null (ctBranchGivens ct)) -> do
          before <- saveTcSnapshot
          result <- solveEquality ct
          restoreTcSnapshot before
          pure $ case result of
            EqError _ -> True
            _ -> False
        _ -> pure False

    splitUnquantifiable isFamily keep ct = do
      predicate <- zonkPred (ctPred ct)
      case predicate of
        EqPred left right | not (quantifiableEquality isFamily left right) -> do
          parts <- mapM zonkCtPred =<< splitStuckEquality ct
          let abstracted part = case ctPred part of
                partPredicate@(EqPred partLeft partRight) ->
                  quantifiableEquality isFamily partLeft partRight && all (`elem` keep) (predMetaVars partPredicate)
                _ -> False
          pure (if all abstracted parts then parts else [ct])
        _ -> pure [ct]

    attemptAgain defaulted cts
      | defaulted = concat <$> mapM attemptDefaultedCt cts
      | otherwise = pure cts

    -- Solve one constraint that defaulting made concrete, and keep it only
    -- when the solver still cannot discharge it.
    attemptDefaultedCt ct =
      case ctPred ct of
        ClassPred {} -> do
          result <- solveDict ct
          case result of
            DictSolved -> pure []
            DictStuck stuck -> pure [stuck]
        _ -> pure [ct]

-- | The meta-variables of residual constraints that defaulting must leave
-- alone: those of the binding type, which generalization quantifies, and
-- those of an enclosing scope (see 'TcLevel').
generalizedMetaVars :: TcType -> [Ct] -> TcM [Unique]
generalizedMetaVars inferredType cts = do
  zonked <- zonkType inferredType
  outer <- filterM isOuterMeta (nubOrd (concatMap (predMetaVars . ctPred) cts))
  pure (collectMetaVars zonked <> outer)

predicateCanGeneralize :: (TyCon -> Bool) -> Pred -> Bool
predicateCanGeneralize isFamily predicate =
  case predicate of
    -- A caller always supplies an implicit parameter, even at a concrete type.
    IParamPred {} -> True
    -- An equality that waits on a type family application with a
    -- meta-variable becomes a part of the context, as in GHC. Each caller
    -- supplies a proof for its own type. Each other residual equality is
    -- an error.
    EqPred left right -> quantifiableEquality isFamily left right
    _ -> not (null (predMetaVars predicate))

rhsExprSpan :: Rhs Expr -> Maybe SourceSpan
rhsExprSpan rhs =
  case rhs of
    UnguardedRhs anns _ expr _ -> exprSpan expr <|> knownSourceSpan anns
    GuardedRhss anns _ _ _ -> knownSourceSpan anns

exprSpan :: Expr -> Maybe SourceSpan
exprSpan expr =
  case expr of
    ESourceSpan ann inner ->
      knownSourceSpan ann <|> exprSpan inner
    EParen inner -> exprSpan inner
    EPragma _ inner -> exprSpan inner
    ETypeSig inner _ -> exprSpan inner
    _ -> Nothing

-- | Type-check a single match equation against expected arg/result types.
-- Returns flat wanted constraints and implication constraints.
tcMatchEquation :: Maybe TypeOrigin -> [TcType] -> TcType -> Match -> TcM (Match, WantedConstraints)
tcMatchEquation expectedOrigin argTys resTy match = pushTcLevel $ do
  -- The equation is a branch, as a case alternative is. It has a level of
  -- its own, and its implication has that level. The argument types and
  -- the result type belong to the enclosing scope.
  let pats = matchPats match
      sp = knownSourceSpan (matchSourceSpan match)
  patCheck <- checkFunctionPatterns sp (zip pats argTys)
  -- Infer the RHS under the extended environment.
  (rhs', rhsTy, rhsCts) <- withPatternScope patCheck (checkRhs resTy (matchRhs match))
  -- RHS type must match the expected result type.
  ev <- freshEvVar
  let rhsSp = rhsExprSpan (matchRhs match) <|> sp
      resCt =
        mkWantedEqCt
          TypeTrace
            { typeTraceType = rhsTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ExpressionTypeOrigin rhsSp
            }
          TypeTrace
            { typeTraceType = resTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = fromMaybe (ConstraintTypeOrigin (AppOrigin sp)) expectedOrigin
            }
          ev
          (AppOrigin rhsSp)
          rhsSp
  let pats' = map (annotatePatternBindings (pcBindings patCheck)) (pcPatterns patCheck)
      givenCts = pcGivenCts patCheck
      bodyWanteds = pcWantedCts patCheck <> rhsCts <> simpleWanted resCt
  if null givenCts && null (pcSkolems patCheck)
    then -- No constructor-local type variables or givens: keep flat wanteds.
      pure (match {matchPats = pats', matchRhs = annotateRhsCast resTy ev rhs'}, simpleWanteds (pcScrutineeCts patCheck) <> bodyWanteds)
    else do
      -- GADT givens: wrap body wanteds in an implication.
      level <- getTcLevel
      let impl =
            Implication
              { implLevel = level,
                implSkolems = pcSkolems patCheck,
                implGivens = givenCts,
                implWanted = bodyWanteds,
                implStatus = Unsolved,
                implSpan = sp
              }
      -- The scrutinee equalities stay outside the implication (see
      -- 'pcScrutineeCts').
      pure (match {matchPats = pats', matchRhs = annotateRhsCast resTy ev rhs'}, simpleWanteds (pcScrutineeCts patCheck) <> implicationWanteds [impl])
