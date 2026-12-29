-- | Top-level constraint solver.
--
-- The solver uses the worklist/inert-set architecture from OutsideIn(X):
--
-- @
-- while worklist is non-empty:
--   pop constraint from worklist
--   canonicalize it
--   attempt to solve
--   either:
--     - solve it (fill evidence)
--     - add to inert set
--     - emit new work items
-- @
module Aihc.Tc.Solve
  ( solveConstraints,
    solveWithImpls,
    solveWanteds,
    solveInferredWanteds,
    solveTree,
    unifyWithoutGivens,
    typeTyVars,
    implicationResiduals,
    floatableWanteds,
    partitionTrappedCts,
    removeImplicationWanteds,
    reportEqError,
    SolveResult (..),
  )
where

import Aihc.Tc.Constraint
import Aihc.Tc.Env (ClassInfo (..), FunDep (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..), EvVar)
import Aihc.Tc.Generalize (escapedSkolems)
import Aihc.Tc.Kind (tcTypeKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Canonicalize
import Aihc.Tc.Solve.Congruence (applyGivenSubst, currentKindContext)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality, projectNominalEquality)
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), reduceByInstance, reportUnsolvedDict, solveDict, solveDictWithGivens, splitTypeable)
import Aihc.Tc.Solve.Equality (EqResult (..), givenRewrites, solveEquality, solveSimpleEquality)
import Aihc.Tc.Solve.Family (familyArgumentMentionsMeta, isTypeFamilyApplication, reducePredFamilies, reduceTypeFamilies)
import Aihc.Tc.Solve.FunDep (dependencyEqualities, improveEntailedEquality, improveFunDeps, improveSuperClassEqualities, superClassEqualities)
import Aihc.Tc.Solve.InertSet (InertSet (..), addInertDict, addInertEq, emptyInertSet)
import Aihc.Tc.Solve.Injective (improveInjectivity)
import Aihc.Tc.Solve.Interact (improveSharedFamilyApplications)
import Aihc.Tc.Solve.NormalForm (differentConstructors, givenNormalRules, normalForm, rewritePredicateWithRules, unfoldBreakers)
import Aihc.Tc.Solve.Worklist
import Aihc.Tc.Types (Pred (..), TcKinds, TcType (..), TyVarId, Unique, isUnknownConstraint, samePred, sameTyVar, sameType, tvKind, tvName, typeMentionsMeta)
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (filterM, forM_, unless, when, (<=<))
import Data.List (nub, partition)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T

-- | Result of solving constraints.
data SolveResult = SolveResult
  { -- | Residual unsolved constraints.
    srResidual :: ![Ct],
    -- | Final inert set.
    srInerts :: !InertSet,
    -- | The implications that are not solved. Their wanteds wait for a
    -- meta variable of the enclosing scope.
    srImplications :: ![Implication]
  }
  deriving (Show)

-- | Solve a list of wanted constraints.
solveConstraints :: [Ct] -> TcM SolveResult
solveConstraints wanteds = solveWithImpls wanteds []

-- | Solve wanted constraints with the implications that they hold.
solveWanteds :: WantedConstraints -> TcM SolveResult
solveWanteds wanteds = solveWithImpls (wcSimple wanteds) (wcImplications wanteds)

-- | Solve the wanted constraints of a top-level binding without a
-- signature. The binding can abstract over the constraints that stay. An
-- instance reduces a wanted of an implication when a part of it can leave
-- the implication (see 'floatableWanteds'). In @p x (C c) = show (x, c)@,
-- with @data C = forall c. Show c => C c@, the wanted @Show (a, c)@
-- becomes the wanted @Show a@.
--
-- The reduction can give a meta variable a solution. The solver then
-- solves all the wanteds again. In @p x (C c) = show (T x (read "1") c)@,
-- with @instance (Fix m c, Show a) => Show (T a m c)@ and @instance (m ~
-- Int) => Fix m c@, the reduction gives @m := Int@, and an instance then
-- solves the wanted @Read m@.
solveInferredWanteds :: WantedConstraints -> TcM SolveResult
solveInferredWanteds wanteds = do
  result <- solveAtTop (wcSimple wanteds) (wcImplications wanteds)
  ((_, reduced), progress) <- withMetaProgress (floatableWanteds (srImplications result))
  if progress
    then solveInferredWanteds (WantedConstraints (srResidual result <> inertDicts (srInerts result)) reduced)
    else pure (flattenImplications result {srImplications = reduced})

-- | Solve wanted constraints together with implication constraints, at
-- the top level of a binding. The wanteds of the implications that are not
-- solved are then in the inert set, each with the givens of its
-- implications.
solveWithImpls :: [Ct] -> [Implication] -> TcM SolveResult
solveWithImpls wanteds impls = flattenImplications <$> solveAtTop wanteds impls

flattenImplications :: SolveResult -> SolveResult
flattenImplications result =
  result
    { srInerts = (srInerts result) {inertDicts = implicationResiduals (srImplications result) <> inertDicts (srInerts result)},
      srImplications = []
    }

-- | Solve wanted constraints at the top level of a binding. An implication
-- that is not solved gets the equality defaulting of GHC (see
-- 'defaultEqualities'). The implications that are still not solved stay in
-- 'srImplications'.
solveAtTop :: [Ct] -> [Implication] -> TcM SolveResult
solveAtTop wanteds impls = do
  result <- solveTree (WantedConstraints wanteds impls)
  if null (srImplications result)
    then pure result
    else do
      (remaining, progress) <- withMetaProgress (defaultEqualities (srImplications result))
      if progress
        then solveAtTop (srResidual result <> inertDicts (srInerts result)) remaining
        else pure result {srImplications = remaining}

-- | Solve the implications again, and let each meta variable get a
-- solution. GHC does this at the top level: no other scope can fix an
-- untouchable meta variable now, thus an equality of an implication can
-- fix it. A skolem that leaves its implication through such a solution is
-- an escape, and 'solveImplication' reports it.
defaultEqualities :: [Implication] -> TcM [Implication]
defaultEqualities impls = do
  (retried, progress) <- withMetaProgress (withoutUntouchables (mapM solveImplication impls))
  let remaining = filter ((/= Solved) . implStatus) retried
  if progress && not (null remaining)
    then defaultEqualities remaining
    else pure remaining

-- | Solve wanted constraints with the implications that they hold. The
-- implications that are not solved stay in 'srImplications'.
solveTree :: WantedConstraints -> TcM SolveResult
solveTree wanteds = do
  let wl0 = foldr addWork emptyWorkList (wcSimple wanteds)
      wl = foldr addImpl wl0 (wcImplications wanteds)
  solveLoop wl emptyInertSet

-- | Add a constraint to the appropriate bucket in the worklist.
--
-- An equality that left a branch with its givens comes after the other
-- equalities. These can fix a meta variable that it mentions, and the
-- givens then prove it. If it came first, it would fix the meta variable
-- without the givens.
addWork :: Ct -> WorkList -> WorkList
addWork ct = case ctPred ct of
  EqPred {}
    | null (ctBranchGivens ct) -> addEq ct
    | otherwise -> addDict ct
  ClassPred {} -> addDict ct
  QuantifiedPred {} -> addDict ct
  IParamPred {} -> addDict ct
  IrredPred {} -> addDict ct

-- | Main solver loop.
solveLoop :: WorkList -> InertSet -> TcM SolveResult
solveLoop wl inerts = case popWork wl of
  Nothing -> do
    -- An instance context can solve a meta variable in an earlier dictionary.
    (changed, unchanged) <- partitionProgress (inertDicts inerts)
    if null changed
      then improveDictionaries inerts
      else solveLoop (foldr addDict emptyWorkList changed) inerts {inertDicts = unchanged}
  Just (Left ct, wl') ->
    -- Process a flat constraint.
    processConstraint ct wl' inerts
  Just (Right impl, wl') -> do
    -- Solve the implication with its givens. A wanted that waits for a
    -- meta variable of the enclosing scope stays in the implication. The
    -- solver tries the implication again when the enclosing scope makes
    -- progress (see 'finish').
    solved <- solveImplication impl
    solveLoop wl' (keepImplication solved inerts)

-- | Keep an implication that is not solved.
keepImplication :: Implication -> InertSet -> InertSet
keepImplication impl inerts
  | implStatus impl == Solved = inerts
  | otherwise = inerts {inertImplications = impl : inertImplications inerts}

-- | No work is left, and the stuck equalities stay stuck. Try each
-- implication that is not solved again. If a meta variable got a solution
-- since the last attempt, the enclosing wanteds can make progress, thus
-- the loop continues.
finish :: [Ct] -> InertSet -> TcM SolveResult
finish stuck inerts = do
  (retried, progress) <- withMetaProgress (mapM solveImplication (inertImplications inerts))
  let remaining = foldr keepImplication inerts {inertImplications = []} retried
  if progress
    then solveLoop (foldr addEq emptyWorkList stuck) remaining
    else
      pure
        SolveResult
          { srResidual = stuck,
            srInerts = remaining {inertImplications = []},
            srImplications = inertImplications remaining
          }

-- | The wanteds of the implications that are not solved. Each wanted
-- keeps the givens of its implications, for the enclosing scope.
implicationResiduals :: [Implication] -> [Ct]
implicationResiduals = concatMap (residuals [])
  where
    residuals outer impl =
      let givens = implGivens impl <> outer
       in map (\ct -> ct {ctBranchGivens = givens <> ctBranchGivens ct}) (wcSimple (implWanted impl))
            <> concatMap (residuals givens) (wcImplications (implWanted impl))

-- | The wanteds of the implications that a binding group can abstract
-- over, although a pattern branch holds them. The group is at the current
-- level. The wanteds stay in the implications (see
-- 'removeImplicationWanteds'). The second result is the implications.
--
-- This is the rule of GHC (@approximateWC@). A wanted can leave an
-- implication if it mentions no skolem of a scope below the group. In @p x
-- (C c) = show x ++ show c@, with @data C = forall c. Show c => C c@, the
-- wanted @Show a@ for the type @a@ of @x@ can leave the branch.
--
-- The solver keeps a class wanted whole when it cannot solve all the
-- context of its instance. The wanted @Show (a, c)@ mentions the skolem
-- @c@, but its part @Show a@ does not. Thus an instance reduces such a
-- wanted if the givens solve each part that mentions a skolem. The parts
-- then replace the wanted in the implication.
--
-- No wanted leaves an implication with a given equality. The equality can
-- change how the enclosing scope solves the wanted. An equality that only
-- gives a type to a skolem of the implication is an exception, because a
-- wanted that leaves the implication does not mention this skolem.
floatableWanteds :: [Implication] -> TcM ([Ct], [Implication])
floatableWanteds = floatAll [] []
  where
    floatAll skolems givens impls = do
      results <- mapM (fromImplication skolems givens) impls
      pure (concatMap fst results, map snd results)
    fromImplication outerSkolems outerGivens impl = do
      let skolems = implSkolems impl <> outerSkolems
      blocked <- givesOuterEquality skolems (implGivens impl)
      if blocked
        then pure ([], impl)
        else do
          implicationGivens <- mapM (zonkPred . ctPred) (implGivens impl)
          let givens = outerGivens <> implicationGivens
          simple <- mapM (fromWanted skolems givens) (wcSimple (implWanted impl))
          (floated, inner) <- floatAll skolems givens (wcImplications (implWanted impl))
          pure
            ( concatMap fst simple <> floated,
              impl {implWanted = WantedConstraints (concatMap snd simple) inner}
            )
    -- The wanteds that can leave, and the wanteds that replace the wanted.
    fromWanted skolems givens ct = do
      blocked <- givesOuterEquality skolems (ctBranchGivens ct)
      if blocked
        then pure ([], [ct])
        else do
          before <- saveTcSnapshot
          parts <- partsWithoutSkolem skolems givens reductionFuel ct
          case parts of
            Just wanteds -> pure (wanteds, wanteds)
            Nothing -> ([], [ct]) <$ restoreTcSnapshot before
    -- A chain of instance contexts is short. The limit stops a chain that
    -- does not end.
    reductionFuel = 20 :: Int
    partsWithoutSkolem skolems givens fuel ct = do
      predicate <- zonkPred (ctPred ct)
      -- The level of a skolem of the implication is below the group. The
      -- test of the skolems themselves is a guard for a scope that does not
      -- push a level.
      trapped <- (any (`isSkolemOf` skolems) (predTyVars predicate) ||) <$> mentionsInnerSkolem predicate
      case predicate of
        _ | not trapped -> pure (Just [ct])
        ClassPred {} | fuel > 0 -> do
          result <- solveDictWithGivens givens ct
          case result of
            DictSolved -> pure (Just [])
            DictStuck _ -> do
              overflowed <- depthLimitReached
              if overflowed || null (predMetaVars predicate)
                then pure Nothing
                else do
                  reduced <- reduceByInstance WaitForGivens givens ct
                  case reduced of
                    Nothing -> pure Nothing
                    Just parts -> fmap concat . sequence <$> mapM (partsWithoutSkolem skolems givens (fuel - 1)) parts
        _ -> pure Nothing
    givesOuterEquality _ [] = pure False
    givesOuterEquality skolems givens = do
      equalities <- concat <$> mapM canonicalizeGiven givens
      predicates <- mapM (zonkPred . ctPred) givens
      entailed <- superClassEqualities givens
      let isSkolem ty = case ty of
            TcTyVar variable -> variable `isSkolemOf` skolems
            _ -> False
      pure
        ( any isUnknownConstraint predicates
            || any (\(left, right) -> not (isSkolem left || isSkolem right)) equalities
            || not (null entailed)
        )
    isSkolemOf variable = any (sameTyVar variable)

-- | Whether a wanted mentions a skolem of a scope below the binding group,
-- in its types or in the kinds of these types. The group is at the current
-- level.
--
-- No binder of the group can abstract over such a wanted. The type of the
-- binder is outside the scope of the skolem. In @f (A r) = A r@ with @data
-- T k where A :: C a k => R a -> T k@, only the match can supply the
-- wanted @C a k0@, because the match binds @a@. Each place that infers the
-- context of a binder uses this test, through 'partitionTrappedCts'.
--
-- The test reads only the level of each skolem, because a wanted can leave
-- its implication before the group is generalized. Thus each check of a
-- pattern and of an argument with a polytype gives its skolems a level below
-- the group (see 'pushTcLevel'). A skolem that is only the binder of a
-- polytype, as in the types of the arrow methods, has no such level. It is
-- not free in a wanted, because the check of the argument makes new skolems.
mentionsInnerSkolem :: Pred -> TcM Bool
mentionsInnerSkolem predicate = do
  TcLevel level <- getTcLevel
  let anyInner _ [] = pure False
      anyInner seen (part : parts)
        | part `elem` seen = anyInner seen parts
        | otherwise =
            case part of
              TcTyVar variable -> do
                variableLevel <- readSkolemLevel variable
                if variableLevel > level then pure True else continue (tvKind variable)
              TcMetaTv unique -> readMetaTvKind unique >>= continue
              _ -> anyInner seen parts
        where
          continue kind = do
            kind' <- zonkType kind
            anyInner (part : seen) (map TcTyVar (typeTyVars kind') <> map TcMetaTv (typeMetaVars kind') <> parts)
  zonked <- zonkPred predicate
  anyInner [] (map TcTyVar (predTyVars zonked) <> map TcMetaTv (predMetaVars zonked))

-- | Split the residual wanteds of a binding group. The first result is the
-- trapped wanteds. They mention a skolem of a scope below the group, thus
-- the enclosing scope must solve them (see 'mentionsInnerSkolem').
partitionTrappedCts :: [Ct] -> TcM ([Ct], [Ct])
partitionTrappedCts = partitionM (mentionsInnerSkolem . ctPred)

-- | Remove the wanteds with the given evidence variables from the
-- implications. An implication with no other wanted is solved.
removeImplicationWanteds :: [EvVar] -> [Implication] -> [Implication]
removeImplicationWanteds [] = id
removeImplicationWanteds evidence = concatMap remove
  where
    remove impl =
      let wanteds = implWanted impl
          simple = [ct | ct <- wcSimple wanteds, ctEvVar ct `notElem` evidence]
          inner = removeImplicationWanteds evidence (wcImplications wanteds)
       in [impl {implWanted = WantedConstraints simple inner} | not (null simple && null inner)]

improveDictionaries :: InertSet -> TcM SolveResult
improveDictionaries inerts = do
  -- A functional dependency can solve a meta variable of a dictionary
  -- that no instance or given matched on its own. Improvement only
  -- solves meta variables, so a pass that solves none ends the loop.
  givens <- getGivenPredicates
  improvedFunDeps <- improveFunDeps givens (inertDicts inerts)
  improved <-
    if improvedFunDeps
      then pure True
      else improveSuperClassEqualities givens (inertDicts inerts)
  if improved
    then solveLoop (foldr addDict emptyWorkList (inertDicts inerts)) inerts {inertDicts = []}
    else drained inerts

-- | No work is left. An equality that waits on a type family application
-- gets another attempt when a solved meta variable changed it. Failing
-- that, the injectivity annotation of a family it mentions may still
-- determine an argument, which changes it. Otherwise it is a residual that
-- the enclosing scope solves or reports.
drained :: InertSet -> TcM SolveResult
drained inerts
  | null (inertEqs inerts) = finish [] inerts
  | otherwise = do
      (progressed, stuck) <- partitionProgress (inertEqs inerts)
      if null progressed
        then do
          givens <- getGivenPredicates
          superClassEntailed <- superClassEqualities (inertDicts inerts)
          dependencyEntailed <- dependencyEqualities givens (inertDicts inerts)
          instanceEntailed <- instanceDependencyEqualities (inertDicts inerts)
          let entailed = superClassEntailed <> dependencyEntailed <> instanceEntailed
          improvedInScope <- improveStuckEqualities givens entailed (map ctPred stuck)
          -- An equality that left a scope with givens can need them for
          -- the improvement. The argument @\\(p :: Proxy p) -> ...@ of
          -- @withSet :: (forall p. MLKEM p => Proxy p -> r) -> r@ gives
          -- @MLKEM p@, and with it the superclass @EK p ~ MEK p@. The
          -- wanted @EK t0 ~ EK p@ that leaves the argument then becomes
          -- @EK t0 ~ MEK p@, which the wanted @MLKEM t0@ with its
          -- superclass @EK t0 ~ MEK t0@ solves (see crypton
          -- tests/PubKey/MLKEMSpec.hs).
          improved <- if improvedInScope then pure True else anyM (improveWithBranchGivens givens entailed) stuck
          if improved
            then solveLoop (foldr addEq emptyWorkList stuck) inerts {inertEqs = []}
            else do
              (rewritten, kept) <- rewriteStuckDictionaries stuck (inertDicts inerts)
              if null rewritten
                then finish stuck inerts {inertEqs = []}
                else solveLoop (foldr addDict (foldr addEq emptyWorkList stuck) rewritten) inerts {inertEqs = [], inertDicts = kept}
        else solveLoop (foldr addEq emptyWorkList progressed) inerts {inertEqs = stuck}

-- | Rewrite the stuck dictionary wanteds with the stuck wanted equalities,
-- as GHC lets a wanted equality rewrite a wanted dictionary. A wanted that
-- equates a family application with another type rewrites that application
-- in each dictionary. The result is the changed dictionaries and the other
-- dictionaries.
--
-- GHC keeps a meta variable that equals a stuck family application as a
-- meta variable. Here, the meta variable is the family application itself.
-- Thus an instance head cannot match the type that a different wanted
-- gives for the application.
--
-- The function @elim@ of @linear-base@ is an example. Its context is
-- @(IsFunN a b f, f ~ FunN (NatToPeano n) a b, n ~ Arity b f)@. The
-- argument @(,)@ gives the stuck wanted @FunN (NatToPeano n0) a (a, a) ~
-- (t0 -> t1 -> (t0, t1))@. The wanted @IsFunN a (a, a) (FunN (NatToPeano
-- n0) a (a, a))@ then becomes @IsFunN a (a, a) (t0 -> t1 -> (t0, t1))@. The
-- instances of @IsFunN@ match the function type and give @t0 := a@ and @t1
-- := a@. After that, each family application reduces.
--
-- The equality stays a wanted. If it has no solution, the solver reports it.
--
-- The evidence of the original dictionary is the evidence of the changed
-- dictionary, cast along the proof of the equality. The wanted equality can
-- get its proof later, thus the cast names its evidence variable.
rewriteStuckDictionaries :: [Ct] -> [Ct] -> TcM ([Ct], [Ct])
rewriteStuckDictionaries equalities dictionaries = do
  rules <-
    concat
      <$> mapM
        ( \equality -> do
            rewrites <- wantedRewrites (ctPred equality) (Just (CoVar (ctEvVar equality)))
            pure [(from, to, proof) | (from, to, Just proof) <- rewrites]
        )
        equalities
  if null rules
    then pure ([], dictionaries)
    else do
      context <- currentKindContext
      results <- mapM (rewriteOne context rules) dictionaries
      pure ([ct | (ct, True) <- results], [ct | (ct, False) <- results])
  where
    rewriteOne context rules ct = do
      predicate <- zonkPred (ctPred ct)
      case rewritePredicateWithRules context rules predicate of
        Just (rewritten, proof)
          | not (samePred rewritten predicate) -> do
              evidence <- freshEvVar
              bindEvidence (ctEvVar ct) (EvCast (EvVarTerm evidence) (Sym proof))
              pure (ct {ctPred = rewritten, ctEvVar = evidence}, True)
        _ -> pure (ct {ctPred = predicate}, False)

-- | The equalities that the instances of a class give for the stuck family
-- applications at the determined positions of its dictionary wanteds.
--
-- GHC keeps a meta variable that equals a stuck family application as a
-- meta variable, and the functional dependency of an instance can then
-- solve it. Here, the meta variable is the family application itself, and
-- an instance head cannot match it. The wanted of @sugarSymTyped@ in
-- @syntactic@ is an example: @SyntacticN (Data [a] -> Data Int)
-- (SmartFun (Typed Construct) t0)@. The dependency @f -> internal@ of the
-- instances gives @AST (Typed Construct) (Full [a]) -> AST (Typed
-- Construct) (Full Int)@ for the second parameter.
--
-- Thus a copy of the wanted gets a fresh meta variable in place of each such
-- family application, and the solver solves the copy as a trial. Then the
-- state goes back to what it was before the trial. When the trial gave a
-- fresh meta variable a type without a meta variable of its own, the
-- family application equals that type. The equality is for improvement
-- only and carries no evidence: the stuck wanted @t0 ~ SmartSig
-- (SmartFun (Typed Construct) t0)@ then becomes @t0 ~ [a] :-> Full Int@.
--
-- A trial does not start another trial.
instanceDependencyEqualities :: [Ct] -> TcM [Pred]
instanceDependencyEqualities dictionaries = do
  trial <- inTrialSolve
  if trial then pure [] else concat <$> mapM dictionaryEqualities dictionaries
  where
    dictionaryEqualities ct = do
      predicate <- zonkPred (ctPred ct)
      case predicate of
        ClassPred className arguments -> do
          classInfo <- lookupClass className
          let positions = case classInfo of
                Just info -> nub [position | dependency <- ciFunDeps info, position <- fdDetermined dependency, position < length arguments]
                Nothing -> []
          stuck <- filterM (isStuckApplication . (arguments !!)) positions
          if null stuck
            then pure []
            else trialEqualities ct className arguments stuck
        _ -> pure []
    isStuckApplication argument
      | typeMentionsMeta argument = isTypeFamilyApplication argument
      | otherwise = pure False
    trialEqualities ct className arguments stuck = do
      saved <- getTcState
      fresh <- mapM (\position -> (,) position <$> (freshMetaTvOfKind =<< tcTypeKind (arguments !! position))) stuck
      let copy = ClassPred className [fromMaybe argument (lookup position fresh) | (position, argument) <- zip [0 ..] arguments]
          knownMetas = concatMap typeMetaVars arguments
      evidence <- freshEvVar
      branchGivens <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
      _ <- withTrialSolve . withGivenPredicates branchGivens $ solveConstraints [mkWantedCt copy evidence (ctOrigin ct) (ctLoc ct)]
      results <- mapM (zonkType . snd) fresh
      putTcState saved
      pure
        [ EqPred (arguments !! position) result
        | ((position, _), result) <- zip fresh results,
          all (`elem` knownMetas) (typeMetaVars result)
        ]

-- | Improve one stuck equality that left a scope with givens, with those
-- givens and the givens in scope.
improveWithBranchGivens :: [Pred] -> [Pred] -> Ct -> TcM Bool
improveWithBranchGivens givens entailed ct
  | null (ctBranchGivens ct) = pure False
  | otherwise = do
      branchGivens <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
      improveStuckEqualities (givens <> branchGivens) entailed [ctPred ct]

anyM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
anyM _ [] = pure False
anyM predicate (x : rest) = do
  result <- predicate x
  if result then pure True else anyM predicate rest

-- | Improve the stuck equalities from the injectivity annotations of the
-- families they mention, and from the family applications they share.
-- The equality superclasses of the stuck dictionary wanteds share family
-- applications with them too.
--
-- The givens rewrite a copy of each equality first, so that a family
-- application that a given equates with another type is that type. With
-- the given @Key p ~ Wrap p@, the wanted @Key t0 ~ Key p@ becomes @Key t0 ~
-- Wrap p@, which shares @Key t0@ with the entailed @Key t0 ~ Wrap t0@.
improveStuckEqualities :: [Pred] -> [Pred] -> [Pred] -> TcM Bool
improveStuckEqualities givens entailed stuck = do
  improved <- improveInjectivity givens stuck
  if improved
    then pure True
    else do
      rewrites <- givenRewrites givens
      rewritten <- mapM (fmap (rewriteEquality rewrites) . zonkPred) (stuck <> entailed)
      shared <- improveSharedFamilyApplications rewritten
      if shared
        then pure True
        else improveFromWantedFamilyEqualities rewrites rewritten
  where
    rewriteEquality rewrites predicate =
      case predicate of
        EqPred left right -> EqPred (applyGivenSubst rewrites left) (applyGivenSubst rewrites right)
        _ -> predicate

-- | Improve the stuck equalities from each other, as GHC lets one wanted
-- equality rewrite another. A wanted that equates a family application with
-- another type rewrites that application in the other equalities. The
-- givens and the family instances then rewrite the result again. When the
-- two sides of the result unify, the unification is an improvement.
--
-- The class @(Elem (Storage c) ~ c) => Component c@ of @apecs@ is an
-- example. The wanted @Has w t0@ entails @Elem (Storage t0) ~ t0@. The
-- stuck wanted @Storage t0 ~ Global Counter@ rewrites it to @Elem (Global
-- Counter) ~ t0@, which reduces to @Counter ~ t0@ and gives @t0 := Counter@.
--
-- The rewrites of an equality do not apply to that equality itself, because
-- each equality would then become trivial.
improveFromWantedFamilyEqualities :: [(TcType, TcType)] -> [Pred] -> TcM Bool
improveFromWantedFamilyEqualities givenRewriteList predicates = do
  rewriteSets <- mapM (\predicate -> map (\(from, to, _) -> (from, to)) <$> wantedRewrites predicate Nothing) predicates
  let indexed = zip [0 :: Int ..] predicates
      othersOf index = concat [rewrites | (other, rewrites) <- zip [0 ..] rewriteSets, other /= index]
  if all null rewriteSets
    then pure False
    else or <$> mapM (\(index, predicate) -> improveOne (othersOf index) predicate) indexed
  where
    improveOne [] _ = pure False
    improveOne rewrites predicate =
      case predicate of
        EqPred left right -> do
          left' <- zonkType left >>= rewriteType rewrites maxRewriteRounds
          right' <- zonkType right >>= rewriteType rewrites maxRewriteRounds
          left0 <- zonkType left
          right0 <- zonkType right
          if left' == left0 && right' == right0
            then pure False
            else improveEntailedEquality (EqPred left' right')
        _ -> pure False
    -- A rewrite can uncover a family application that a given or another
    -- wanted rewrites. The number of rounds is small, because each round
    -- only follows one more step of such a chain.
    maxRewriteRounds = 4 :: Int
    rewriteType :: [(TcType, TcType)] -> Int -> TcType -> TcM TcType
    rewriteType rewrites rounds ty
      | rounds <= 0 = pure ty
      | otherwise = do
          ty' <- reduceTypeFamilies (applyGivenSubst givenRewriteList (applyGivenSubst rewrites ty))
          if ty' == ty then pure ty else rewriteType rewrites (rounds - 1) ty'

-- | The rewrites that one wanted equality gives: each family application
-- that the equality equates with another type, after the decomposition of
-- the outer structure. When both sides are family applications, the side
-- with meta variables rewrites to the side without them.
--
-- With a proof of the equality, each rewrite has its proof. The parts of
-- two polymorphic or qualified types have no projection, thus a rewrite
-- from such a part has no proof.
wantedRewrites :: Pred -> Maybe Coercion -> TcM [(TcType, TcType, Maybe Coercion)]
wantedRewrites predicate evidence =
  case predicate of
    EqPred left right -> do
      left' <- zonkType left
      right' <- zonkType right
      sidesOf left' right' evidence
    _ -> pure []
  where
    sidesOf left right proof
      | sameType left right = pure []
      | otherwise = do
          leftIsFamily <- isTypeFamilyApplication left
          rightIsFamily <- isTypeFamilyApplication right
          let toRight = (left, right, proof)
              toLeft = (right, left, Sym <$> proof)
          case (leftIsFamily, rightIsFamily) of
            (True, False) -> pure [toRight | not (occursIn left right)]
            (False, True) -> pure [toLeft | not (occursIn right left)]
            (True, True)
              | typeMentionsMeta left && not (typeMentionsMeta right) -> pure [toRight]
              | typeMentionsMeta right && not (typeMentionsMeta left) -> pure [toLeft]
              | otherwise -> pure []
            (False, False)
              | Just whole <- proof, projects left right -> do
                  parts <- projectNominalEquality sameType left right whole
                  concat <$> mapM (\(partLeft, partRight, part) -> sidesOf partLeft partRight (Just part)) (fromMaybe [] parts)
              | otherwise -> do
                  children <- decomposeNominalEquality left right
                  concat <$> mapM (\(partLeft, partRight) -> sidesOf partLeft partRight Nothing) (fromMaybe [] children)
    projects left right =
      case (left, right) of
        (TcForAllTy {}, _) -> False
        (TcQualTy {}, _) -> False
        (_, TcForAllTy {}) -> False
        (_, TcQualTy {}) -> False
        _ -> True
    occursIn = containsType
    containsType needle ty
      | ty == needle = True
      | otherwise =
          case ty of
            TcTyConApp _ kindArgs args -> any (containsType needle) (kindArgs <> args)
            TcFunTy a b -> containsType needle a || containsType needle b
            TcAppTy f a -> containsType needle f || containsType needle a
            _ -> False

-- | Separate constraints that changed after a meta variable received a
-- solution. A change of a given that the constraint keeps from its scope
-- is a change too: the given can now prove the constraint.
partitionProgress :: [Ct] -> TcM ([Ct], [Ct])
partitionProgress stuckCts = do
  results <- mapM progress stuckCts
  pure ([ct | (ct, True) <- results], [ct | (ct, False) <- results])
  where
    progress ct = do
      predicate <- zonkPred (ctPred ct) >>= reducePredFamilies
      givens <- mapM progressGiven (ctBranchGivens ct)
      let changed = predicate /= ctPred ct || map ctPred givens /= map ctPred (ctBranchGivens ct)
      pure (ct {ctPred = predicate, ctBranchGivens = givens}, changed)
    progressGiven given = do
      predicate <- zonkPred (ctPred given)
      pure given {ctPred = predicate}

-- | Process a single constraint from the worklist.
processConstraint :: Ct -> WorkList -> InertSet -> TcM SolveResult
processConstraint ct wl inerts = do
  solved <- solveSimpleEquality ct
  if solved then solveLoop wl inerts else processGeneral ct wl inerts

-- | Process a constraint that 'solveSimpleEquality' does not solve.
processGeneral :: Ct -> WorkList -> InertSet -> TcM SolveResult
processGeneral ct wl inerts = do
  predicate <- zonkPred (ctPred ct) >>= reducePredFamilies
  case predicate of
    -- Keep the parent evidence variable for the complete equality.
    EqPred {} -> do
      (wl', inerts') <- processEq (wl, inerts) (ct {ctPred = predicate})
      solveLoop wl' inerts'
    _ -> processCanonical wl inerts (classifyConstraint (ct {ctPred = predicate}))

processCanonical :: WorkList -> InertSet -> CanonResult -> TcM SolveResult
processCanonical wl inerts result = case result of
  CanonSolved ->
    -- Trivially solved (e.g. reflexive equality).
    solveLoop wl inerts
  CanonEqs subCts -> do
    -- Try to solve each sub-constraint.
    (wl', inerts') <- foldM processEq (wl, inerts) subCts
    solveLoop wl' inerts'
  CanonDict dictCt -> do
    -- Try to solve dictionary constraint.
    dictResult <- solveDict dictCt
    case dictResult of
      DictSolved -> solveLoop wl inerts
      DictStuck stuckCt ->
        -- Leave in inert set for now.
        solveLoop wl (addInertDict stuckCt inerts)

-- | Process an equality constraint.
processEq :: (WorkList, InertSet) -> Ct -> TcM (WorkList, InertSet)
processEq (wl, inerts) ct = do
  result <- solveEquality ct
  case result of
    EqSolved -> pure (wl, inerts)
    EqStuck stuckCt ->
      -- Cannot solve yet. The loop retries it when the worklist is empty.
      pure (wl, addInertEq stuckCt inerts)
    EqError errCt -> do
      waiting <- waitingGivens ct
      if null waiting
        then do
          _ <- reportEqError errCt
          pure (wl, inerts)
        else do
          waitingCt <- keepGivens waiting ct
          pure (wl, addInertDict waitingCt inerts)

-- | The givens in scope, and the givens that the wanted keeps, that still
-- have a meta variable.
--
-- An equality that fails is an error only when no such given exists. A
-- solution of the meta variable can change what the given proves. In @f
-- (Ext (TCons te TNil) _) = again Int where again n = use te n@, the solver
-- examines the group of @again@ before the type of the first field of
-- @Ext@ is known. The given @t0 ~ (a1 ': as1)@ then does not yet prove the
-- wanted @a1 ~ Int@.
waitingGivens :: Ct -> TcM [Pred]
waitingGivens ct = do
  scopeGivens <- getGivenPredicates
  givens <- mapM zonkPred (map ctPred (ctBranchGivens ct) <> scopeGivens)
  pure (nub (filter (not . null . predMetaVars) givens))

-- | Add givens to the givens that a wanted keeps. The solver then tries the
-- wanted again when one of them changes, and a local binding group does not
-- abstract over the wanted.
keepGivens :: [Pred] -> Ct -> TcM Ct
keepGivens predicates ct = do
  kept <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
  new <- mapM given (filter (`notElem` kept) predicates)
  pure ct {ctBranchGivens = ctBranchGivens ct <> new}
  where
    given predicate = do
      evidence <- freshEvVar
      bindEvidence evidence (EvGiven predicate)
      pure (mkWantedCt predicate evidence (ctOrigin ct) (ctLoc ct)) {ctFlavor = Given}

-- | Solve an implication constraint.
--
-- The implication's given constraints (from GADT pattern matches) are
-- canonicalized into atomic equalities, which are then used as rewrite
-- rules to solve the implication's wanted constraints.
--
-- The wanteds of the result are the dictionary wanteds that are stuck on
-- a meta variable of the enclosing scope and do not mention a skolem of
-- the implication. If no wanted stays, the status of the result is
-- 'Solved'.
solveImplication :: Implication -> TcM Implication
solveImplication impl = inScopeOfImplication impl (solveImplicationHere impl)

-- | Run an action at the level of an implication. The givens of the
-- implication are not in scope.
inScopeOfImplication :: Implication -> TcM a -> TcM a
inScopeOfImplication impl action = do
  -- A given equality that decomposes to nothing, as @() ~ ()@, gives no
  -- equality, as in GHC.
  equalities <- concat <$> mapM canonicalizeGiven (implGivens impl)
  givens <- mapM (zonkPred . ctPred) (implGivens impl)
  let givesEquality = not (null equalities) || any isUnknownConstraint givens
  inImplication (implLevel impl) givesEquality action

-- | Fix the meta variables that the wanted equalities determine without the
-- givens of their implications. With the given @a ~ Int@, the wanted @t0 ~
-- a@ gives @t0 := a@ here, and the solver with the given can give @t0 :=
-- Int@. The difference is important if @t0@ is in the type of a variable
-- that leaves the implication.
--
-- All the wanteds stay, and the solver proves them again later. The evidence
-- of the second proof replaces the evidence of the first one. The type
-- checker reads the evidence of a wanted equality only when all solving is
-- complete, and each cast names the evidence variable of its wanted. Thus
-- the second proof adds and removes no cast.
unifyWithoutGivens :: WantedConstraints -> TcM ()
unifyWithoutGivens wanteds = do
  mapM_ solveEquality [ct | ct <- wcSimple wanteds, EqPred {} <- [ctPred ct], null (ctBranchGivens ct)]
  forM_ (wcImplications wanteds) $ \impl ->
    inScopeOfImplication impl (unifyWithoutGivens (implWanted impl))

solveImplicationHere :: Implication -> TcM Implication
solveImplicationHere impl = do
  outerPredicates <- getGivenPredicates
  let rawGivens = implGivens impl
      wanteds = wcSimple (implWanted impl)
      branchGivens = map ctPred rawGivens
      givenPredicates = outerPredicates <> branchGivens
      -- The enclosing givens are in scope already. A second copy of them
      -- would look like givens of a local group (see
      -- 'getInferredGroupGivens').
      withBranchGivens :: TcM a -> TcM a
      withBranchGivens = withGivenPredicates branchGivens
  -- Canonicalize the given equalities by structural decomposition.
  givenEqs <- concat <$> mapM canonicalizeGiven rawGivens
  -- Equalities refine the types mentioned by dictionary wanteds, so preserve
  -- the main worklist's equality-before-dictionary ordering inside branches.
  let (equalityWanteds, dictionaryWanteds) = partitionWanteds wanteds
      skolems = implSkolems impl
  -- Improvement computes the kinds of the wanteds. A given of the branch,
  -- such as the @k ~ Type@ of a match on @HRefl@, can be necessary for
  -- these kinds, so the givens must be in scope.
  entailed <- withBranchGivens $ do
    improveImplicationWanteds givenPredicates dictionaryWanteds
    (<>) <$> superClassEqualities dictionaryWanteds <*> dependencyEqualities givenPredicates dictionaryWanteds
  deferredEqualities <- solveImplicationEqualities skolems givenPredicates entailed givenEqs equalityWanteds
  -- The equalities of the branch can solve a determining parameter of a
  -- dictionary wanted. Thus the improvement runs again after them. In
  -- @servant@, the match on @Z (I rHead)@ gives the wanted @AddHeader t0
  -- h v x t1@, and an equality of the branch solves @t1 := new@. Only then
  -- does the dependency @new -> mods@ of the given @AddHeader mods h v old
  -- new@ solve @t0@.
  unless (null equalityWanteds) $
    withBranchGivens (improveImplicationWanteds givenPredicates dictionaryWanteds)
  -- The name of an implicit parameter determines its type, so a solved
  -- implicit parameter wanted can solve a meta variable of a class wanted.
  -- Thus the implicit parameters come first, and the improvement runs
  -- again after them. In @haskell-gi-base@, the match on @Bind@ gives
  -- @?_haskell_gi_modelProxy :: ModelProxy model@ and @PathFieldAccess
  -- components model outType@. The wanted @?_haskell_gi_modelProxy ::
  -- ModelProxy t1@ solves @t1 := model@. Only then does the dependency
  -- @path model -> val@ of the given solve @t0@ in the wanted
  -- @PathFieldAccess components t1 t0@.
  let (implicitWanteds, otherWanteds) = partition isImplicitParameter dictionaryWanteds
  deferredImplicits <- concat <$> mapM (solveWantedWithGivens skolems branchGivens givenEqs) implicitWanteds
  unless (null implicitWanteds) $
    withBranchGivens (improveImplicationWanteds givenPredicates otherWanteds)
  deferredDictionaries <- concat <$> mapM (solveWantedWithGivens skolems branchGivens givenEqs) otherWanteds
  -- An inner implication sees the givens of this implication. An inner
  -- implication that is not solved stays inside this one.
  inner <-
    filter ((/= Solved) . implStatus)
      <$> mapM (withBranchGivens . solveImplication) (wcImplications (implWanted impl))
  let deferred = deferredEqualities <> deferredImplicits <> deferredDictionaries
  escaped <- escapedSkolems skolems
  forgetSkolemEscapes escaped
  unless (null escaped) $
    emitError
      (implSpan impl)
      ( OtherError
          ( "existential type variable escapes its pattern-match branch: "
              <> T.unpack (T.intercalate (T.pack ", ") (map tvName escaped))
          )
      )
  pure
    impl
      { implWanted = WantedConstraints {wcSimple = deferred, wcImplications = inner},
        implStatus = if null deferred && null inner then Solved else Unsolved
      }
  where
    isImplicitParameter ct = case ctPred ct of
      IParamPred {} -> True
      _ -> False

-- | Improve the dictionary wanteds of a branch from the givens of the
-- branch until improvement solves no further meta variable.
--
-- The equality superclasses of a wanted improve it in a branch too, as
-- at the top level (see 'improveSuperClassEqualities'). In @lensC f (x :&
-- xs) = fmap (x :&) (lensC f xs)@ of @class (i ~ Idx r rs) => Elem r r'
-- rs rs' i@, the wanted @Elem r r' rs1 rs' t0@ entails @t0 ~ Idx r rs1@.
-- The given of the instance then solves it.
improveImplicationWanteds :: [Pred] -> [Ct] -> TcM ()
improveImplicationWanteds givenPredicates constraints = do
  improvedFunDeps <- improveFunDeps givenPredicates constraints
  improved <-
    if improvedFunDeps
      then pure True
      else improveSuperClassEqualities givenPredicates constraints
  when improved (improveImplicationWanteds givenPredicates constraints)

-- | Retry equalities after argument constraints solve meta variables.
-- The result holds the equality wanteds that the enclosing scope must solve.
--
-- An equality of two open meta variables comes after the other equalities.
-- The others can give the two variables different types that a given makes
-- equal. With the given @j ~ k@ and @a :: k@, the constructor @P' ::
-- forall k (a :: k). P' k a@ gives the wanteds @j0 ~ k0@ and @P' \@k0 j0
-- a0 ~ F (P' \@k j a)@. The second one gives @j0 := j@ and @k0 := k@, and
-- the given then proves the first one. In the other order, @k0@ becomes
-- @j@, which is not the kind of @a@.
solveImplicationEqualities :: [TyVarId] -> [Pred] -> [Pred] -> [(TcType, TcType)] -> [Ct] -> TcM [Ct]
solveImplicationEqualities skolems predicates entailed equalities constraints = do
  (openPairs, others) <- partitionM isOpenPair constraints
  let ordered = others <> openPairs
  results <- withGivenPredicates predicates (mapM solveEquality ordered)
  let remaining = [constraint | (constraint, result) <- zip ordered results, case result of EqSolved -> False; _ -> True]
  if length remaining < length constraints
    then solveImplicationEqualities skolems predicates entailed equalities remaining
    else do
      -- The givens of the branch can name a family application that an
      -- injectivity annotation then reads back into a family argument.
      improved <- improveStuckEqualities predicates entailed (map ctPred remaining)
      if improved
        then solveImplicationEqualities skolems predicates entailed equalities remaining
        else concat <$> mapM (solveWantedWithGivens skolems predicates equalities) remaining
  where
    isOpenPair ct = do
      predicate <- zonkPred (ctPred ct)
      pure $ case predicate of
        EqPred (TcMetaTv _) (TcMetaTv _) -> True
        _ -> False

partitionM :: (a -> TcM Bool) -> [a] -> TcM ([a], [a])
partitionM test items = do
  flags <- mapM test items
  let (selected, rest) = partition snd (zip items flags)
  pure (map fst selected, map fst rest)

-- | Split the wanteds of an implication into the equalities and the other
-- wanteds. An equality that left an inner branch with its givens comes
-- after the other equalities, as in 'addWork'.
partitionWanteds :: [Ct] -> ([Ct], [Ct])
partitionWanteds wanteds =
  let (equalities, dictionaries) = foldr partitionOne ([], []) wanteds
      (branchEqualities, plainEqualities) = partition (not . null . ctBranchGivens) equalities
   in (plainEqualities <> branchEqualities, dictionaries)
  where
    partitionOne ct (equalities, dictionaries) =
      case ctPred ct of
        EqPred {} -> (ct : equalities, dictionaries)
        ClassPred {} -> (equalities, ct : dictionaries)
        QuantifiedPred {} -> (equalities, ct : dictionaries)
        IParamPred {} -> (equalities, ct : dictionaries)
        IrredPred {} -> (equalities, ct : dictionaries)

-- | Decompose a given constraint into atomic equalities.
-- For example, @GADT a ~ GADT Bool@ decomposes into @[(a, Bool)]@.
canonicalizeGiven :: Ct -> TcM [(TcType, TcType)]
canonicalizeGiven ct = case ctPred ct of
  EqPred t1 t2 -> do
    t1' <- zonkType t1
    t2' <- zonkType t2
    decomposeEq t1' t2'
  _ -> pure []
  where
    decomposeEq t1 t2
      | t1 == t2 = pure []
      | otherwise = do
          children <- decomposeNominalEquality t1 t2
          case children of
            Just pairs -> concat <$> mapM (uncurry decomposeEq) pairs
            Nothing -> pure [(t1, t2)]

-- | Attempt to solve a wanted constraint using given equalities.
-- Equality evidence must prove the original endpoints. The predicates are the
-- givens of the implication only, and the enclosing givens are in scope.
solveWantedWithGivens :: [TyVarId] -> [Pred] -> [(TcType, TcType)] -> Ct -> TcM [Ct]
solveWantedWithGivens skolems branchGivens givenEqualities ct = do
  outerGivens <- getGivenPredicates
  let givenPredicates = outerGivens <> branchGivens
  case ctPred ct of
    EqPred {} -> do
      result <- withGivenPredicates branchGivens (solveEquality ct)
      case result of
        EqSolved -> pure []
        EqStuck stuck -> deferOrReport skolems givenPredicates stuck
        EqError errCt -> do
          -- A given of the branch can still wait for a meta variable of the
          -- enclosing scope. An example is a match on @ns@ in @(\ns -> case
          -- ns of S s -> k s) . unK@. It gives @t0 ~ (x1 ': xs1)@. Only the
          -- later use of @.@ gives @t0@ the value @x ': xs@. The wanted @xs ~ xs1@
          -- then follows from the given. The wanted leaves the branch with
          -- its givens, and the enclosing scope solves it again when the
          -- givens change.
          waiting <- withGivenPredicates branchGivens (waitingGivens ct)
          if null waiting
            then withGivenPredicates branchGivens (reportEqError errCt)
            else pure [ct]
    ClassPred {} -> do
      result <- solveDictWithGivens branchGivens ct
      case result of
        DictSolved -> pure []
        DictStuck stuck -> do
          -- A Typeable wanted that mentions a skolem of the branch and a
          -- meta variable of the enclosing scope cannot leave the branch.
          -- Its parts can: the branch solves the parts of the skolem, and
          -- the parts of the meta variable wait for the enclosing scope.
          predicate <- zonkPred (ctPred stuck)
          let mixed =
                not (null (predMetaVars predicate))
                  && any (`elem` skolems) (predTyVars predicate)
          parts <- if mixed then splitTypeable stuck {ctPred = predicate} else pure Nothing
          case parts of
            Just wanteds -> concat <$> mapM (solveWantedWithGivens skolems branchGivens givenEqualities) wanteds
            Nothing -> deferOrReport skolems givenPredicates stuck
    QuantifiedPred {} -> do
      -- The givens stay as the source writes them. The evidence of a given
      -- names its predicate, and the desugarer binds the dictionary of the
      -- given by that predicate. With the givens @e ~ F s@ and @forall a. C e
      -- a@, the evidence must name @forall a. C e a@, not @forall a. C (F s)
      -- a@. The dictionary solver uses the given equalities and casts the
      -- evidence.
      result <- solveDictWithGivens branchGivens ct
      case result of
        DictSolved -> pure []
        DictStuck stuck -> deferOrReport skolems givenPredicates stuck
    IrredPred {} -> do
      -- Keep the original type for the dictionary and its equality proof.
      result <- solveDictWithGivens branchGivens ct
      case result of
        DictSolved -> pure []
        DictStuck stuck -> deferOrReport skolems givenPredicates stuck
    IParamPred name payload -> do
      kinds <- getKinds
      payload' <- zonkType payload
      let rewritten = IParamPred name (applyGivenSubst givenEqualities payload')
          rewrittenGivens = map (rewritePred kinds givenEqualities) branchGivens
      result <- solveDictWithGivens rewrittenGivens (ct {ctPred = rewritten})
      case result of
        DictSolved -> pure []
        DictStuck stuck -> deferOrReport skolems givenPredicates stuck

-- | Report an equality wanted that does not hold.
reportEqError :: Ct -> TcM [Ct]
reportEqError wholeCt = do
  errCt <- failingPart wholeCt
  case ctPred errCt of
    EqPred et1 et2 ->
      emitError (ctLoc errCt) . UnificationError et1 et2 (ctOrigin errCt) =<< zonkCtEqProvenance errCt
    p ->
      emitError (ctLoc errCt) (UnsolvedWanted p (ctOrigin errCt))
  pure []

-- | The innermost part of a false equality that does not hold.
--
-- An equality that fails after a rewrite with the givens stays whole,
-- because its evidence must prove the original types. The error names only
-- the part that fails. With the given @t ~ (a ': as)@, the wanted @(Term a,
-- Char) ~ (Term Int, Bool)@ gives the part @Char ~ Bool@ when the givens
-- prove @a ~ Int@. If each part has a solution, the result is the whole
-- equality. The state goes back after the search, so the search solves
-- nothing.
--
-- If the givens change this part to two types with different constructors,
-- the error names these types. With the given @a ~ Bool@, the part @a ~
-- Int@ gives @Bool ~ Int@.
failingPart :: Ct -> TcM Ct
failingPart wholeCt = do
  before <- saveTcSnapshot
  part <- search wholeCt
  constructors <- traverse search =<< rewrittenPart part
  restoreTcSnapshot before
  pure (fromMaybe part (constructors >>= clash))
  where
    search ct = case ctPred ct of
      EqPred rawLeft rawRight -> do
        left <- zonkType rawLeft >>= reduceTypeFamilies
        right <- zonkType rawRight >>= reduceTypeFamilies
        children <- decomposeNominalEquality left right
        firstFailing ct (fromMaybe [] children)
      _ -> pure ct
    firstFailing ct [] = pure ct
    firstFailing ct ((left, right) : rest) = do
      evidence <- freshEvVar
      let part = ct {ctPred = EqPred left right, ctEvVar = evidence}
      result <- solveEquality part
      case result of
        EqError _ -> search part
        _ -> firstFailing ct rest
    clash ct = case ctPred ct of
      EqPred left right | differentConstructors left right -> Just ct
      _ -> Nothing
    rewrittenPart ct = case ctPred ct of
      EqPred left right -> do
        kept <- mapM (zonkPred . ctPred) (ctBranchGivens ct)
        givens <- (<> kept) <$> getGivenPredicates
        rules <- givenNormalRules =<< mapM zonkPred givens
        context <- currentKindContext
        let normal equalities = fmap (fmap fst) . normalForm context equalities <=< unfoldBreakers equalities <=< zonkType
        case rules of
          Nothing -> pure Nothing
          Just equalities -> do
            left' <- normal equalities left
            right' <- normal equalities right
            pure ((\newLeft newRight -> ct {ctPred = EqPred newLeft newRight}) <$> left' <*> right')
      _ -> pure Nothing

-- | A stuck dictionary wanted that mentions no skolem of the implication
-- can still be solved by the enclosing scope when it or one of its givens
-- mentions a meta variable, so it is deferred. Every other stuck wanted is
-- an error.
deferOrReport :: [TyVarId] -> [Pred] -> Ct -> TcM [Ct]
deferOrReport skolems givenPredicates stuck = do
  predicate <- zonkPred (ctPred stuck)
  givens <- mapM zonkPred givenPredicates
  -- A given can also wait for a meta variable, as the given of a match on
  -- a scrutinee whose type the enclosing scope fixes does.
  familyWaits <- familyArgumentMentionsMeta
  let waits = not (null (predMetaVars predicate)) || not (all (null . predMetaVars) givens)
      -- A given that is still an unknown constraint can prove a wanted
      -- with a skolem of the branch when it gets its form. In a local
      -- function without a signature, the match on @EV a@ of @data EV c =
      -- forall y. c y => EV y@ gives @t0 y@, and only a later use of the
      -- function gives @t0@ the solution @c@.
      --
      -- An equality with a family application that waits for a meta
      -- variable of the enclosing scope can also hold a skolem of the
      -- branch. In @\(SomeExprSymFn f) -> SomeSymFn f@, the wanted @SymFn
      -- sym0 a r ~ ExprSymFn t a r@ names the existentials @a@ and @r@.
      -- It reduces only when the enclosing scope gives @sym0@ a solution.
      familyEquality = case predicate of
        EqPred left right -> familyWaits left || familyWaits right
        _ -> False
      --
      -- The wanted stays in the implication, so it can mention a skolem of
      -- the implication. A meta variable of the enclosing scope can be
      -- untouchable here (see 'isUntouchableMeta'), and that scope fixes it
      -- later.
      deferrable = waits
  if deferrable
    then
      pure
        [ stuck
            { ctPred = predicate,
              ctBranchSkolems = [skolem | familyEquality, skolem <- skolems] <> ctBranchSkolems stuck,
              ctBranchOuterMetas = [meta | familyEquality, meta <- predMetaVars predicate] <> ctBranchOuterMetas stuck
            }
        ]
    else do
      reportUnsolvedDict stuck
      pure []

predMetaVars :: Pred -> [Unique]
predMetaVars predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> concatMap typeMetaVars (classKindArguments <> arguments)
    EqPred left right -> typeMetaVars left <> typeMetaVars right
    IParamPred _ payload -> typeMetaVars payload
    IrredPred constraint -> typeMetaVars constraint
    QuantifiedPred _ antecedents consequent -> concatMap predMetaVars antecedents <> predMetaVars consequent

typeMetaVars :: TcType -> [Unique]
typeMetaVars ty =
  case ty of
    TcMetaTv unique -> [unique]
    TcArrowTy -> []
    TcTyLit {} -> []
    TcTyVar _ -> []
    TcKindedTyCon _ kindArguments -> concatMap typeMetaVars kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap typeMetaVars kindArguments <> concatMap typeMetaVars arguments
    TcFunTy argument result -> typeMetaVars argument <> typeMetaVars result
    TcForAllTy _ body -> typeMetaVars body
    TcQualTy predicates body -> concatMap predMetaVars predicates <> typeMetaVars body
    TcAppTy function argument -> typeMetaVars function <> typeMetaVars argument

predTyVars :: Pred -> [TyVarId]
predTyVars predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> concatMap typeTyVars (classKindArguments <> arguments)
    EqPred left right -> typeTyVars left <> typeTyVars right
    IParamPred _ payload -> typeTyVars payload
    IrredPred constraint -> typeTyVars constraint
    -- The kind of a binder can mention an earlier binder, as the @k@ of
    -- @forall k (a :: k). C a@. Such a variable is bound, not free.
    QuantifiedPred variables antecedents consequent ->
      filter (`notElem` variables) (concatMap (typeTyVars . tvKind) variables <> concatMap predTyVars antecedents <> predTyVars consequent)

typeTyVars :: TcType -> [TyVarId]
typeTyVars ty =
  case ty of
    TcTyVar tyVar -> [tyVar]
    TcMetaTv _ -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    TcKindedTyCon _ kindArguments -> concatMap typeTyVars kindArguments
    TcTyConApp _ kindArguments arguments -> concatMap typeTyVars kindArguments <> concatMap typeTyVars arguments
    TcFunTy argument result -> typeTyVars argument <> typeTyVars result
    TcForAllTy tyVar body -> typeTyVars (tvKind tyVar) <> filter (/= tyVar) (typeTyVars body)
    TcQualTy predicates body -> concatMap predTyVars predicates <> typeTyVars body
    TcAppTy function argument -> typeTyVars function <> typeTyVars argument

rewritePred :: TcKinds -> [(TcType, TcType)] -> Pred -> Pred
rewritePred kinds equalities predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> ClassPredApp className (map (applyGivenSubst equalities) classKindArguments) (map (applyGivenSubst equalities) arguments)
    EqPred left right -> EqPred (applyGivenSubst equalities left) (applyGivenSubst equalities right)
    QuantifiedPred variables antecedents consequent ->
      QuantifiedPred variables (map (rewritePred kinds equalities) antecedents) (rewritePred kinds equalities consequent)
    IParamPred name payload -> IParamPred name (applyGivenSubst equalities payload)
    IrredPred constraint -> IrredPred (applyGivenSubst equalities constraint)

zonkCtEqProvenance :: Ct -> TcM (Maybe EqProvenance)
zonkCtEqProvenance ct =
  traverse zonkEqProvenance (ctEqProvenance ct)

zonkEqProvenance :: EqProvenance -> TcM EqProvenance
zonkEqProvenance provenance = do
  actual <- zonkTypeTrace (eqActualTrace provenance)
  expected <- zonkTypeTrace (eqExpectedTrace provenance)
  pure
    provenance
      { eqActualTrace = actual,
        eqExpectedTrace = expected
      }

zonkTypeTrace :: TypeTrace -> TcM TypeTrace
zonkTypeTrace trace' = do
  ty <- zonkType (typeTraceType trace')
  pure (trace' {typeTraceType = ty})

-- | Strict left fold in a monad.
foldM :: (Monad m) => (a -> b -> m a) -> a -> [b] -> m a
foldM _ acc [] = pure acc
foldM f acc (x : xs) = do
  acc' <- f acc x
  foldM f acc' xs

