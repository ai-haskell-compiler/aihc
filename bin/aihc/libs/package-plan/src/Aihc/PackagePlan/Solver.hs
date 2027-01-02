-- |
-- Module      : Aihc.PackagePlan.Solver
-- Description : Choose one version and one flag assignment per package
--
-- The solver turns the @build-depends@ of a set of root packages into an
-- assignment of exactly one version and one flag assignment to every
-- package the build needs. It is a function of its inputs alone: the
-- candidates of each package and their cabal files arrive through
-- 'SolverInputs', which a test instantiates with pure maps and the compiler
-- with the Hackage queries.
--
-- The search is PubGrub, the version solving algorithm of Dart's @pub@. A
-- search variable is a package, an automatic flag of a package, or the
-- root that stands for the roots and goals. A term says that a variable
-- is in a set of versions, or that it is not. An incompatibility is a set
-- of terms that cannot all hold. Every dependency is one: @tls-2.4.14@
-- needs @serialise >=0.2 && <0.3@ is the incompatibility
-- @{tls == 2.4.14, not serialise >=0.2 && <0.3}@. A dependency under a
-- flag carries the flag as a term: @{pandoc == 3.13, pandoc +http, not
-- tls >=2.0.1 && <2.5}@.
--
-- The partial solution is a list of assignments, each a decision or a
-- derivation at a decision level. Unit propagation derives the negation
-- of the one unsatisfied term of an incompatibility whose other terms
-- hold. A decision picks the undecided variable with the fewest versions
-- left and its preferred version, newest first with deprecated versions
-- last. When every term of an incompatibility holds, conflict resolution
-- combines it with the cause of its most recent satisfier until one term
-- is at the most recent decision level, then returns to the level that
-- makes that term the only open one, and keeps the combined
-- incompatibility. A conflict is thus derived once. Without this the
-- @time-1.15@ conflict of @pandoc@ was derived again under each of the
-- thousands of combinations of its dependents.
--
-- A failed solve returns the derivation of the final incompatibility,
-- which the renderer writes as an explanation.
--
-- The search is deterministic, so the same inputs give the same plan.
--
-- Only automatic flags that guard a @build-depends@ clause are searched.
-- Every other flag takes its default or its constraint, since no assignment
-- of it can make the plan fail.
--
-- An automatic flag that guards a @pkgconfig-depends@ module that the host
-- does not have is searched too, as cabal-install does. Its first value is
-- the one with fewer missing modules. The missing modules do not make an
-- incompatibility, so a dependency can still select the other value.
--
-- A package that aihc can never build has one version that is in each
-- range. Thus, the search does not go back to an older release that does
-- not need such a package. When the plan has such a package, the solve
-- fails. An automatic flag takes the value that needs fewer of them.
module Aihc.PackagePlan.Solver
  ( -- * Inputs
    SolverInputs (..),
    Prefetch (..),
    Candidate (..),
    CandidateSource (..),
    SolverConfig (..),
    Stanzas (..),
    noStanzas,
    Constraint (..),
    Preference (..),

    -- * Outputs
    Solution,
    Assignment (..),
    SolveFailure (..),
    Dependent (..),
    renderSolveFailure,
    renderDependents,
    UnsupportedDependency (..),
    solve,
    unavailablePackages,
    verifySolution,

    -- * Cabal file inspection
    candidateDependencies,
    searchableFlags,
    unbuildableLibraries,
    usedSubLibraries,
    BuildTool (..),
    BuildToolNeed (..),
    buildToolNeeds,
  )
where

import Aihc.Cabal
  ( Package,
    flagDefault,
    flagName,
    packageFlags,
  )
import Aihc.Hackage.Package
  ( PackageName,
    Version,
    VersionRange,
    anyVersion,
    lookupFlagAssignment,
    showVersion,
    showVersionRange,
    unPackageName,
    withinRange,
  )
import Aihc.PackagePlan.Solver.Check (unavailablePackages, unsupportedDependencies, verifySolution)
import Aihc.PackagePlan.Solver.Description
  ( BuildTool (..),
    BuildToolNeed (..),
    buildToolNeeds,
    candidateDependencies,
    missingPkgConfigModules,
    searchableFlags,
    unbuildableLibraries,
    usedSubLibraries,
  )
import Aihc.PackagePlan.Solver.Explain (Dependent (..), Proof (..), SolveFailure (..), UnsupportedDependency (..), renderDependents, renderSolveFailure)
import Aihc.PackagePlan.Solver.Flag (FlagSetup (..), completeFlags, flagSetup)
import Aihc.PackagePlan.Solver.Memo (Memo (..), memoCandidatesOf, memoDescriptionOf)
import Aihc.PackagePlan.Solver.Term
  ( Assigned (..),
    Incompat (..),
    Kind (..),
    Partial (..),
    Relation (..),
    Term (..),
    Var (..),
    assign,
    backtrackTo,
    decideIn,
    emptyPartial,
    firstSatisfying,
    flagOn,
    flagVersion,
    flagVersions,
    isFailure,
    negateTerm,
    relationOf,
    rootVersion,
    unsupportedVersion,
  )
import Aihc.PackagePlan.Solver.Types
  ( Assignment (..),
    Candidate (..),
    CandidateSource (..),
    Constraint (..),
    IncompatId,
    Preference (..),
    Prefetch (..),
    Solution,
    SolverConfig (..),
    SolverInputs (..),
    Stanzas (..),
    alias,
    demandedSubLibraries,
    isUnsupported,
    noStanzas,
    withUsedSubLibraries,
  )
import Control.Monad (forM, forM_, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, gets, modify', put, runStateT)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Monoid.Null qualified as MonoidNull
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | The key under which the dependency incompatibilities of the versions
-- of one package merge: the package, its flag terms, the dependency and
-- its term, and the range as written, for the explanation.
type MergeKey = (PackageName, MonoidMap Var Term, PackageName, Term, String)

data St = St
  { stIncompats :: !(IntMap Incompat),
    stNextId :: !IncompatId,
    -- | The live incompatibilities that mention each variable. A merged
    -- incompatibility leaves the index and stays in the store, since a
    -- derivation can name it.
    stIndex :: !(MonoidMap Var IntSet),
    stMerge :: !(Map MergeKey IncompatId),
    stPartial :: !Partial,
    stMemo :: !Memo,
    -- | The versions whose incompatibilities are in the store.
    stExpanded :: !(Set (Var, Version)),
    stConflicts :: !Int
  }

type Solve m = StateT St m

-- | Solve the roots and goals of the configuration.
--
-- When the configuration ignores the ranges on some packages, the solver
-- first obeys those ranges. It ignores them only when that solve fails.
-- A range on @base@ is frequently the only range that excludes a very old
-- release. If the solver ignores the range, it can find a plan with such a
-- release, for example @aeson-0.8.0.2@ next to @time-1.16@, although a
-- plan exists that obeys each range.
solve :: (Monad m) => SolverInputs m -> SolverConfig -> m (Either SolveFailure Solution)
solve inputs config
  | Set.null (configUnbounded config) = solveGrowing inputs config
  | otherwise = do
      bounded <- solveGrowing inputs config {configUnbounded = Set.empty}
      case bounded of
        Right solution -> pure (Right solution)
        Left failure@(NeedsUnsupported _) -> pure (Left failure)
        Left _ -> solveGrowing inputs config

-- | Solve, and solve again while the solution uses more sub-libraries than
-- the configuration gives.
solveGrowing :: (Monad m) => SolverInputs m -> SolverConfig -> m (Either SolveFailure Solution)
solveGrowing inputs config = do
  result <- solveOnce inputs config
  case result of
    Right solution | Just grown <- withUsedSubLibraries config solution -> solveGrowing inputs grown
    _ -> pure result

-- | Solve with the sub-libraries that the configuration gives.
solveOnce :: (Monad m) => SolverInputs m -> SolverConfig -> m (Either SolveFailure Solution)
solveOnce inputs config =
  evalStateT start (St IntMap.empty 0 MonoidMap.empty Map.empty emptyPartial (Memo Map.empty Map.empty) Set.empty 0)
  where
    start = do
      _ <- addIncompat (Incompat (MonoidMap.singleton VarRoot (Negative (Set.singleton rootVersion))) KindRoot)
      forM_ [(alias config constrained, range) | ConstraintVersion constrained range <- configConstraints config] $ \(name, range) -> unless (isUnsupported config name) $ do
        universe <- universeOf inputs config (VarPackage name)
        let outside = Set.filter (\version -> not (withinRange version range)) universe
        unless (Set.null outside) $
          void (addIncompat (Incompat (MonoidMap.singleton (VarPackage name) (Positive outside)) (KindConstraint name range)))
      loop VarRoot

    loop var = do
      propagated <- propagate config var
      case propagated of
        Left failure -> pure (Left failure)
        Right () -> do
          next <- decide inputs config
          case next of
            Nothing -> do
              solution <- extractSolution inputs config
              pure $ case unsupportedDependencies config solution of
                [] -> Right solution
                unsupported -> Left (NeedsUnsupported unsupported)
            Just var' -> loop var'

lookupIncompat :: (Monad m) => IncompatId -> Solve m Incompat
lookupIncompat incId = gets (\st -> stIncompats st IntMap.! incId)

-- | Put an incompatibility in the store without indexing it.
store :: (Monad m) => Incompat -> Solve m IncompatId
store inc = do
  st <- get
  let incId = stNextId st
  put st {stIncompats = IntMap.insert incId inc (stIncompats st), stNextId = incId + 1}
  pure incId

indexIncompat :: (Monad m) => IncompatId -> Solve m ()
indexIncompat incId = do
  inc <- lookupIncompat incId
  modify' (\st -> st {stIndex = foldr (MonoidMap.adjust (IntSet.insert incId)) (stIndex st) (MonoidMap.nonNullKeys (incTerms inc))})

unindexIncompat :: (Monad m) => IncompatId -> Solve m ()
unindexIncompat incId = do
  inc <- lookupIncompat incId
  modify' (\st -> st {stIndex = foldr (MonoidMap.adjust (IntSet.delete incId)) (stIndex st) (MonoidMap.nonNullKeys (incTerms inc))})

addIncompat :: (Monad m) => Incompat -> Solve m IncompatId
addIncompat inc = do
  incId <- store inc
  indexIncompat incId
  pure incId

candidatesOf :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> Solve m [Candidate]
candidatesOf inputs config name = withMemo (memoCandidatesOf inputs config name)

descriptionOf :: (Monad m) => SolverInputs m -> Candidate -> Solve m (Int, Package)
descriptionOf inputs candidate = withMemo (memoDescriptionOf inputs candidate)

-- | Run a fetch against the memo of the search.
withMemo :: (Monad m) => StateT Memo m a -> Solve m a
withMemo action = do
  memo <- gets stMemo
  (result, memo') <- lift (runStateT action memo)
  modify' (\st -> st {stMemo = memo'})
  pure result

-- | The versions a variable can take: one for the root, two for a flag,
-- the candidates of a package. A package that aihc cannot build has one
-- version, which 'wantedVersions' puts in each range.
universeOf :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Solve m (Set Version)
universeOf inputs config var =
  case var of
    VarRoot -> pure (Set.singleton rootVersion)
    VarFlag _ _ -> pure flagVersions
    VarPackage name
      | isUnsupported config name -> pure (Set.singleton unsupportedVersion)
      | otherwise -> Set.fromList . map candidateVersion <$> candidatesOf inputs config name

-- | The versions of a package that a range permits.
wantedVersions :: SolverConfig -> PackageName -> VersionRange -> Set Version -> Set Version
wantedVersions config name range universe
  | isUnsupported config name = universe
  | otherwise = Set.filter (`withinRange` range) universe

-- | The candidate of a package at a version. The first one when a
-- version is listed twice, as a local package before a Hackage release.
candidateAt :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> Version -> Solve m Candidate
candidateAt inputs config name version = do
  candidates <- candidatesOf inputs config name
  case [candidate | candidate <- candidates, candidateVersion candidate == version] of
    candidate : _ -> pure candidate
    [] -> error ("solver: no candidate " <> unPackageName name <> "-" <> showVersion version)

-- | Unit propagation from a variable whose terms changed. A conflict goes
-- through resolution, and propagation continues from the variable the
-- learned incompatibility decides.
propagate :: (Monad m) => SolverConfig -> Var -> Solve m (Either SolveFailure ())
propagate config start = go (Set.singleton start)
  where
    go changed =
      case Set.minView changed of
        Nothing -> pure (Right ())
        Just (var, rest) -> do
          ids <- gets (IntSet.toDescList . MonoidMap.get var . stIndex)
          step rest ids

    step changed [] = go changed
    step changed (incId : ids) = do
      inc <- lookupIncompat incId
      partial <- gets stPartial
      case relationOf partial inc of
        Satisfied -> do
          resolved <- resolveConflict config incId
          case resolved of
            Left failure -> pure (Left failure)
            Right rootCause -> do
              cause <- lookupIncompat rootCause
              partial' <- gets stPartial
              case relationOf partial' cause of
                AlmostSatisfied var term -> do
                  derive var term rootCause
                  go (Set.singleton var)
                relation -> error ("solver: the learned incompatibility is " <> show relation)
        AlmostSatisfied var term -> do
          derive var term incId
          step (Set.insert var changed) ids
        _ -> step changed ids

derive :: (Monad m) => Var -> Term -> IncompatId -> Solve m ()
derive var term cause =
  modify' (\st -> st {stPartial = assign (Assigned var (negateTerm term) (partialLevel (stPartial st)) (Just cause)) (stPartial st)})

-- | Combine the conflict with the causes of its satisfiers until it has one
-- term at the current decision level, go back to the level that leaves
-- that term open, and keep the result.
resolveConflict :: (Monad m) => SolverConfig -> IncompatId -> Solve m (Either SolveFailure IncompatId)
resolveConflict config conflictId = do
  conflicts <- gets ((+ 1) . stConflicts)
  modify' (\st -> st {stConflicts = conflicts})
  if conflicts > configMaxConflicts config
    then Left . ConflictLimit (configMaxConflicts config) <$> proofOf conflictId
    else go False conflictId
  where
    go isNew incId = do
      inc <- lookupIncompat incId
      if isFailure inc
        then Left . NoSolution <$> proofOf incId
        else do
          history <- gets (zip [0 :: Int ..] . reverse . partialHistory . stPartial)
          let satisfiedAt = firstSatisfying history
              satisfiers = [(each, eachTerm, fromMaybe (error "solver: a conflict with an open term") (satisfiedAt each eachTerm)) | (each, eachTerm) <- MonoidMap.toList (incTerms inc)]
              (var, term, (_, satisfier)) = last (sortOn (\(_, _, (index, _)) -> index) satisfiers)
              newTerm = negateTerm (asgTerm satisfier <> negateTerm term)
              previousLevel =
                maximum
                  ( 1
                      : [asgLevel other | (otherVar, _, (_, other)) <- satisfiers, otherVar /= var]
                        <> [asgLevel earlier | not (MonoidNull.null newTerm), Just (_, earlier) <- [satisfiedAt var newTerm]]
                  )
          case asgCause satisfier of
            Just causeId | previousLevel == asgLevel satisfier -> do
              cause <- lookupIncompat causeId
              let terms = MonoidMap.set var newTerm (incTerms inc <> incTerms cause)
              newId <- store (Incompat (dropRoot terms) (KindDerived incId causeId))
              go True newId
            _ -> do
              modify' (\st -> st {stPartial = backtrackTo previousLevel (stPartial st)})
              when isNew (indexIncompat incId)
              pure (Right incId)

    -- The root is always in the plan, so a positive root term adds
    -- nothing to an incompatibility with other terms.
    dropRoot terms
      | MonoidMap.nonNullCount terms > 1, Positive _ <- MonoidMap.get VarRoot terms = MonoidMap.nullify VarRoot terms
      | otherwise = terms

-- | Pick the undecided variable with the fewest versions left and a version
-- for it, add the incompatibilities of that version, and decide it unless
-- one of them already rules it out. The result is the variable to
-- propagate from, or 'Nothing' when every variable in the plan is decided.
--
-- The flags of a package are decided before any other package, as part
-- of the choice of the package. A conflict between a flag at its default
-- and a package decided later then changes the package, and the flag only
-- when no version of the later packages helps.
--
-- A backjump can remove the decision of a package and keep a term of one
-- of its flags. That flag waits until the package has a version again,
-- since the default of the flag comes from that version.
decide :: (Monad m) => SolverInputs m -> SolverConfig -> Solve m (Maybe Var)
decide inputs config = do
  partial <- gets stPartial
  let pending =
        [ ((rank var, Set.size allowed, var), var, allowed)
        | (var, Positive allowed) <- MonoidMap.toList (partialTerms partial),
          not (Map.member var (partialDecisions partial))
        ]
      rank :: Var -> Int
      rank var = case var of
        VarPackage _ -> 1
        VarFlag name _
          | Map.member (VarPackage name) (partialDecisions partial) -> 0
          | otherwise -> 2
        VarRoot -> 0
  case sortOn (\(key, _, _) -> key) pending of
    [] -> pure Nothing
    (_, var, allowed) : _ -> do
      version <- chooseVersion inputs config var allowed
      prefetchOlder inputs config var version allowed
      expand inputs config var version
      ids <- gets (IntSet.toDescList . MonoidMap.get var . stIndex)
      partial' <- gets stPartial
      let trial = decideIn var version partial'
      satisfied <- or <$> mapM (fmap ((== Satisfied) . relationOf trial) . lookupIncompat) ids
      unless satisfied $
        modify' (\st -> st {stPartial = decideIn var version (stPartial st)})
      pure (Just var)

-- | When the solver tries a second version of a package, it often goes on
-- to try older versions one at a time, and each try reads one cabal file.
-- Thus a try after the first gives a hint for the next older versions, so
-- that their cabal files arrive at the same time.
prefetchOlder :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Version -> Set Version -> Solve m ()
prefetchOlder inputs config var version allowed =
  case var of
    VarPackage name -> do
      expanded <- gets stExpanded
      -- The set is ordered by the variable first, so the tries of this
      -- package are one range of it.
      let tried = Set.takeWhileAntitone ((== var) . fst) (Set.dropWhileAntitone ((< var) . fst) expanded)
          retry = any ((/= version) . snd) tried
          older = take olderPrefetchCount (Set.toDescList (fst (Set.split version allowed)))
          fresh = [candidate | candidate <- older, not (Set.member (var, candidate) expanded)]
      when (retry && not (null fresh)) $ do
        candidates <- mapM (candidateAt inputs config name) fresh
        lift (inputsPrefetchDescriptions inputs candidates)
    _ -> pure ()

-- | How many older versions a hint of 'prefetchOlder' names.
olderPrefetchCount :: Int
olderPrefetchCount = 8

-- | The version to try first: the preferred one when the lock has one,
-- else the newest that is not deprecated, else the newest.
chooseVersion :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Set Version -> Solve m Version
chooseVersion inputs config var allowed =
  case var of
    VarRoot -> pure rootVersion
    VarFlag name flag -> do
      decisions <- gets (partialDecisions . stPartial)
      preferred <- case Map.lookup name (configPreferences config) >>= lookupFlagAssignment flag . preferredFlags of
        Just value -> pure value
        Nothing -> do
          -- The default of the flag in the decided version of the package,
          -- unless the other value needs fewer packages that aihc cannot
          -- build, or as many of them and fewer missing pkg-config modules.
          case Map.lookup (VarPackage name) decisions of
            Just version -> do
              candidate <- candidateAt inputs config name version
              (_, gpd) <- descriptionOf inputs candidate
              let defaultValue = fromMaybe True (lookup flag [(flagName f, flagDefault f) | f <- packageFlags gpd])
                  setup = flagSetup config name (Map.lookup name (configRoots config)) gpd
                  root = Map.lookup name (configRoots config)
                  missingWith value =
                    let flags =
                          completeFlags
                            setup
                            [ (searched, if searched == flag then value else maybe (setupDefaults setup Map.! searched) (== flagOn) (Map.lookup (VarFlag name searched) decisions))
                            | searched <- setupSearched setup
                            ]
                     in ( length (filter (isUnsupported config) (Map.keys (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd))),
                          length (missingPkgConfigModules config name flags root gpd)
                        )
              pure (if missingWith (not defaultValue) < missingWith defaultValue then not defaultValue else defaultValue)
            Nothing -> pure True
      pure (if Set.member (flagVersion preferred) allowed then flagVersion preferred else flagVersion (not preferred))
    VarPackage name | isUnsupported config name -> pure unsupportedVersion
    VarPackage name -> do
      candidates <- candidatesOf inputs config name
      let deprecated = Set.fromList [candidateVersion candidate | candidate <- candidates, candidateDeprecated candidate]
          fresh = Set.difference allowed deprecated
          preferred = [version | Just preference <- [Map.lookup name (configPreferences config)], let version = preferredVersion preference, Set.member version allowed]
      pure $ case preferred of
        version : _ -> version
        []
          | not (Set.null fresh) -> Set.findMax fresh
          | not (Set.null allowed) -> Set.findMax allowed
          | otherwise -> error ("solver: no version left for " <> unPackageName name)

-- | Put the incompatibilities of one version of a variable in the store,
-- once.
expand :: (Monad m) => SolverInputs m -> SolverConfig -> Var -> Version -> Solve m ()
expand inputs config var version = do
  done <- gets (Set.member (var, version) . stExpanded)
  unless done $ do
    modify' (\st -> st {stExpanded = Set.insert (var, version) (stExpanded st)})
    case var of
      VarFlag _ _ -> pure ()
      VarRoot -> do
        let needed = [(alias config name, anyVersion) | name <- Map.keys (configRoots config)] <> [(alias config name, range) | (name, range) <- configGoals config]
        prefetch inputs config needed
        forM_ needed $ \(name, range) -> do
          universe <- universeOf inputs config (VarPackage name)
          let wanted = wantedVersions config name range universe
          addIncompat
            ( Incompat
                ( MonoidMap.fromList
                    [ (VarRoot, Positive (Set.singleton rootVersion)),
                      (VarPackage name, Negative wanted)
                    ]
                )
                (KindRootNeeds name range (Set.null universe))
            )
      VarPackage name -> unless (isUnsupported config name) (expandPackage inputs config name version)

expandPackage :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> Version -> Solve m ()
expandPackage inputs config name version = do
  candidate <- candidateAt inputs config name version
  (_, gpd) <- descriptionOf inputs candidate
  let root = Map.lookup name (configRoots config)
      setup = flagSetup config name root gpd
      self = MonoidMap.singleton (VarPackage name) (Positive (Set.singleton version))
      flagTermsOf flags =
        MonoidMap.fromList
          [ (VarFlag name flag, Positive (Set.singleton (flagVersion value)))
          | (flag, value) <- flags
          ]
  forM_ (setupSearched setup) $ \flag ->
    addIncompat
      ( Incompat
          (self <> MonoidMap.singleton (VarFlag name flag) (Negative flagVersions))
          (KindFlag name flag)
      )
  let assignments = sequence [[(flag, False), (flag, True)] | flag <- setupSearched setup]
  -- A different package uses the library of a package that is not a root.
  -- Thus the version is not possible when that library is not buildable on
  -- the target. Cabal also rejects such a version. Without this, the plan
  -- has a library without modules, and an import of its modules fails.
  when (isNothing root) $
    forM_ assignments $ \flags ->
      case unbuildableLibraries (configPlatform config) (completeFlags setup flags) (demandedSubLibraries config name) gpd of
        [] -> pure ()
        _ ->
          void $
            addIncompat
              ( Incompat
                  (self <> flagTermsOf flags)
                  (KindUnbuildable name)
              )
  -- The dependencies under every assignment of the searched flags, grouped
  -- by dependency and range. A flag that no assignment of the group
  -- depends on is left out of its terms.
  let grouped =
        Map.fromListWith
          (\(range, new) (_, old) -> (range, old <> new))
          [ ((dependency, showVersionRange range), (range, [Map.fromList flags]))
          | flags <- assignments,
            (dependency, range) <- Map.toAscList (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) (completeFlags setup flags) (demandedSubLibraries config name) root gpd)
          ]
  prefetch inputs config [(dependency, range) | ((dependency, _), (range, _)) <- Map.toAscList grouped]
  forM_ (Map.toAscList grouped) $ \((dependency, _), (range, under)) -> do
    universe <- universeOf inputs config (VarPackage dependency)
    let wanted = wantedVersions config dependency range universe
        relevant = [flag | flag <- setupSearched setup, not (all (\flags -> Map.adjust not flag flags `elem` under) under)]
        conditions = nub [Map.restrictKeys flags (Set.fromList relevant) | flags <- under]
    forM_ conditions $ \condition ->
      addDependency
        name
        version
        (flagTermsOf (Map.toAscList condition))
        dependency
        range
        wanted
        (Set.null universe)

-- | Give the inputs a hint about the packages that the solver will want
-- next. A package whose candidates the solver has already is left out.
prefetch :: (Monad m) => SolverInputs m -> SolverConfig -> [(PackageName, VersionRange)] -> Solve m ()
prefetch inputs config needed = do
  known <- gets (memoCandidates . stMemo)
  let wanted =
        Map.fromListWith
          (flip (<>))
          [ (name, [range])
          | (name, range) <- needed,
            not (Map.member name known),
            not (isUnsupported config name)
          ]
  unless (Map.null wanted) $
    lift (inputsPrefetch inputs [prefetchFor config name ranges | (name, ranges) <- Map.toAscList wanted])

-- | The hint for one package. Its dependencies use the default flags, as
-- 'unavailablePackages' does. The solver can choose other flags, but the
-- hint only has to be probable.
prefetchFor :: SolverConfig -> PackageName -> [VersionRange] -> Prefetch
prefetchFor config name ranges =
  Prefetch
    { prefetchName = name,
      prefetchPreference = Map.lookup name (configPreferences config),
      prefetchRanges = ranges,
      prefetchNext = \gpd ->
        let root = Map.lookup name (configRoots config)
            setup = flagSetup config name root gpd
            flags = completeFlags setup [(flag, setupDefaults setup Map.! flag) | flag <- setupSearched setup]
         in [ prefetchFor config dependency [range]
            | (dependency, range) <- Map.toAscList (candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd),
              not (isUnsupported config dependency)
            ]
    }

-- | Add a dependency incompatibility, or widen the versions of the one
-- that the other versions of the package added for the same dependency.
addDependency :: (Monad m) => PackageName -> Version -> MonoidMap Var Term -> PackageName -> VersionRange -> Set Version -> Bool -> Solve m ()
addDependency name version flagTerms dependency range wanted unknown = do
  let dependencyTerm = Negative wanted
      key = (name, flagTerms, dependency, dependencyTerm, showVersionRange range)
  existing <- gets (Map.lookup key . stMerge)
  newId <- case existing of
    Just oldId -> do
      old <- lookupIncompat oldId
      let versions = case MonoidMap.get (VarPackage name) (incTerms old) of
            Positive known -> known
            Negative _ -> Set.empty
      unindexIncompat oldId
      addIncompat old {incTerms = MonoidMap.set (VarPackage name) (Positive (Set.insert version versions)) (incTerms old)}
    Nothing ->
      addIncompat
        ( Incompat
            ( mconcat
                [ MonoidMap.singleton (VarPackage name) (Positive (Set.singleton version)),
                  flagTerms,
                  MonoidMap.singleton (VarPackage dependency) dependencyTerm
                ]
            )
            (KindDependency dependency range unknown)
        )
  modify' (\st -> st {stMerge = Map.insert key newId (stMerge st)})

-- | The assignments of the decided packages.
extractSolution :: (Monad m) => SolverInputs m -> SolverConfig -> Solve m Solution
extractSolution inputs config = do
  decisions <- gets (partialDecisions . stPartial)
  assignments <- forM [(name, version) | (VarPackage name, version) <- Map.toAscList decisions, not (isUnsupported config name)] $ \(name, version) -> do
    candidate <- candidateAt inputs config name version
    (revision, gpd) <- descriptionOf inputs candidate
    let root = Map.lookup name (configRoots config)
        setup = flagSetup config name root gpd
        flags =
          completeFlags
            setup
            [ (flag, maybe (setupDefaults setup Map.! flag) (== flagOn) (Map.lookup (VarFlag name flag) decisions))
            | flag <- setupSearched setup
            ]
    pure
      ( name,
        Assignment
          { assignmentVersion = version,
            assignmentRevision = revision,
            assignmentFlags = flags,
            assignmentSource = candidateSource candidate,
            assignmentDependencies = candidateDependencies (configPlatform config) (configAliases config) (configUnbounded config) flags (demandedSubLibraries config name) root gpd,
            assignmentUsedSubLibraries = usedSubLibraries (configPlatform config) (configAliases config) flags (demandedSubLibraries config name) root gpd,
            assignmentSubLibraries = demandedSubLibraries config name
          }
      )
  pure (Map.fromList assignments)

proofOf :: (Monad m) => IncompatId -> Solve m Proof
proofOf incId = do
  st <- get
  pure
    Proof
      { proofIncompatibilities = stIncompats st,
        proofRoot = incId,
        proofUniverses = Map.map (Set.toAscList . Set.fromList . map candidateVersion) (memoCandidates (stMemo st))
      }
