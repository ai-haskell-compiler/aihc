{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The worker/wrapper split of System FC.
--
-- A function that evaluates a parameter on every path and takes it apart
-- with a case gets a 'Strict' demand with a product shape for it from
-- "Aihc.Fc.Demand". Each call then builds a constructor that the function
-- only takes apart again. This pass splits such a function in two:
--
-- > f :: Int -> Int -> Int
-- > f = λx y. body
-- >
-- > $wf :: Int# -> Int -> Int
-- > $wf = λa y. let x = I# a in body
-- >
-- > f {-# INLINE #-} = λx y. case x of I# a -> $wf a y
--
-- The worker takes the fields in place of the parameter, and builds the
-- value again for the body. The case of known constructor in the
-- simplifier then removes each case on the parameter in the body, and the
-- let goes away when nothing else uses the value. The wrapper is small
-- and @INLINE@, so the growing inliner copies it at each call, where a
-- constructor argument meets the case of the wrapper and the call gives
-- the fields straight to the worker.
--
-- A function whose every tail is a constructor of a type with one
-- constructor has a constructed product result. Its worker returns the
-- fields: the field itself when there is one, and an unboxed tuple of them
-- when there are more. A module that does not use that tuple gets its
-- declaration from 'withUnboxedTuples', and 'pruneImports' then adds the
-- import of the tuple to the program. The wrapper builds
-- the constructor again, and at a call whose result a case takes apart,
-- the constructor meets the case and goes away.
--
-- A tail can also call a join point, a local function whose every use is
-- a saturated call in a tail. The tails of the join point are then tails
-- of the function, and the join point returns the fields too. See
-- 'tailJoins'.
--
-- A function whose result is an unboxed tuple, such as the
-- @(# State# RealWorld, Int #)@ of an @IO Int@ action, has a nested
-- constructed result when every tail gives a component as the constructor
-- of a product. Its worker returns a larger unboxed tuple, with the fields
-- of the product in place of the product. The component is lazy, so each
-- unlifted field must be safe to evaluate early.
--
-- A function whose result has a type with more than one constructor, such
-- as a 'Maybe', has a constructed sum result when every tail is a
-- constructor. Its worker returns an unboxed sum with one alternative for
-- each constructor, and the payload of an alternative is the fields. The
-- first run does not split a function for such a result. See
-- 'boxitySums'.
--
-- A recursive call in the body of the worker calls a copy of the wrapper,
-- so the worker calls itself with the fields, and the wrapper is not part
-- of a recursive group, which the inliner would never copy.
--
-- A local recursive function gets the same split. Its worker takes its
-- place in the recursive group, and each occurrence of the function
-- becomes a copy of the wrapper. A loop with a free variable stays local,
-- so this split is the one that removes the box from its parameter. In a
-- local group of more than one function, each member splits on its own,
-- and the members call each other through copies of the wrappers.
--
-- A function whose result is a newtype of a function, such as an @IO@
-- action, shows its last lambdas under a cast:
--
-- > f = λx. (λs. body) ▷ sym co
--
-- The worker takes those parameters too, and the wrapper keeps its cases
-- under them, so the wrapper evaluates nothing before the action runs.
--
-- A top-level recursive group of more than one value splits in the same
-- way. Each member splits on its own, and each member of the group calls
-- the others through copies of their wrappers. Thus the recursive group
-- holds the workers and the members that do not split, and no wrapper.
--
-- The pass does not split a function with a @NOINLINE@ pragma, an
-- @INLINE@ function in the first run (see the late run below), a function
-- that a rewrite rule names, or a function whose lambdas are not type
-- lambdas followed by value lambdas, with value lambdas under one cast
-- after them. An @INLINABLE@ function splits in the first run, as GHC
-- does. Its worker keeps the pragma, so a later specialisation can copy
-- the worker for the dictionaries at a call.
--
-- The late run after the growing inliner splits the local functions, and
-- the top-level @INLINE@ functions that another value still calls. The
-- growing inliner makes new local loops when it copies a fused list
-- producer into its consumer, and the late split removes the boxes from
-- their parameters. A local split needs no inliner. The growing inliner
-- copies a large @INLINE@ value only where its site policy finds the copy
-- useful, so a call of such a value can stay a call with boxed arguments.
-- Before the growing inliner, its body often still calls the methods
-- that take its parameters apart. The late run splits it, and the round of the inliner in
-- phase 0 that follows copies the wrapper at the calls. The worker keeps
-- the pragma of the function, so the inliner decides each copy of the
-- worker as it decided each copy of the function. The late run leaves
-- the other top-level functions as they are.
--
-- An @INLINE@ value with a stable unfolding does not split in a run that
-- the inliner follows, as in GHC. A site of the value gets a copy of the
-- unfolding, so the inliner does not need a wrapper to copy. See
-- 'Aihc.Fc.Pass.Unfoldings'. The local run comes after the last run of the
-- inliner. A call of an @INLINE@ function that is still there stays a
-- call, because the function is larger than the limits of the policy.
-- Thus the local run also splits such a top-level function, and each call
-- becomes a copy of the wrapper.
module Aihc.Fc.WorkerWrapper
  ( SplitScope (..),
    SumResults (..),
    WorkerWrapperReport (..),
    workerWrapperProgram,

    -- * Shared with "Aihc.Fc.CallPattern"
    Parameter (..),
    workerType,
    takeArrows,
    instantiate,
    splitLambdas,
    takeApart,
  )
where

import Aihc.Fc.Demand
  ( Demand (..),
    DemandShape (..),
    Signature (..),
    Signatures,
    evaluateSignatures,
    functionSignature,
    maxWorkerArguments,
    productConstructor,
    recursiveSignatures,
    staysWhole,
    topLevelSignaturesWith,
    topValueNames,
  )
import Aihc.Fc.Diverge (diverges, divergingValues)
import Aihc.Fc.Imports (addTupleImports)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (isDictionaryValueBody)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyDeclaration, tidyProgramImports)
import Aihc.Fc.TypeOf (TypeEnv (..), evaluateTypeEnv, extendBinder, typeEnvFromProgram, withUnboxedTuples)
import Aihc.Fc.Views (castedSpine, exprValueNames, maxLocalUnique, ruleValueNames)
import Aihc.Fc.WorkerWrapper.Fresh (FreshM, replaceCalls, replaceCallsOf)
import Aihc.Fc.WorkerWrapper.Function (instantiate, splitLambdas, takeArrows)
import Aihc.Fc.WorkerWrapper.Parameter (Parameter (..), takeApart, usedApart, workerType)
import Aihc.Fc.WorkerWrapper.Result (settleSums, sumCandidate)
import Aihc.Fc.WorkerWrapper.Split (Boxity (..), ResultKind (..), Split (..), splitFunction, splitValue)
import Aihc.Fc.WorkerWrapper.Tail (tailJoins)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.DeepSeq (NFData (..))
import Control.Monad (foldM, guard)
import Control.Monad.Trans.State.Strict (evalState, runState, state)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | What the pass did.
data WorkerWrapperReport = WorkerWrapperReport
  { -- | Functions that got a worker.
    reportWorkers :: !Int,
    -- | Parameters that the workers take as fields.
    reportUnboxedParameters :: !Int,
    -- | Workers that return the fields of their result.
    reportConstructedResults :: !Int
  }
  deriving (Eq, Show)

instance NFData WorkerWrapperReport where
  rnf report = report `seq` ()

-- | The report of a walk that splits nothing.
noSplits :: WorkerWrapperReport
noSplits = WorkerWrapperReport 0 0 0

-- | The functions that the pass splits.
data SplitScope
  = -- | The top-level functions and the local recursive functions.
    SplitAllFunctions
  | -- | The local recursive functions, and the top-level functions with an
    -- @INLINE@ pragma that another value still calls.
    SplitLateFunctions
  | -- | The local functions, and the top-level functions with an @INLINE@
    -- pragma that another value still calls. The last round of the
    -- growing inliner makes new local loops, and a split needs no inliner
    -- after it: each call becomes a copy of the wrapper.
    SplitLocalFunctions
  deriving (Eq, Show)

-- | Whether a worker returns a result of a type with more than one
-- constructor as an unboxed sum. The first run ignores this choice.
data SumResults
  = KeepSumResults
  | SplitSumResults
  deriving (Eq, Show)

-- | Split every function in the scope that has a parameter with a
-- strict product demand, or a constructed product result, into a worker
-- and a wrapper. The given values stay whole, except in the local run: a
-- value with a stable unfolding keeps its body, as in GHC, because a site
-- of the value gets a copy of the unfolding and not of a wrapper. No
-- inliner reads an unfolding after the local run.
workerWrapperProgram :: PackageId -> Home -> SplitScope -> SumResults -> Set Name -> Program -> (Program, WorkerWrapperReport)
workerWrapperProgram primPackage home scope sumResults whole program =
  let splitsSums = scope /= SplitAllFunctions && sumResults == SplitSumResults
      types = withUnboxedTuples (typeEnvFromProgram primPackage program)
      decls = programDecls program
      -- The signatures, the recursive groups, and the called values all
      -- read the names that each body uses, so each body is walked one
      -- time for them.
      valueNames = topValueNames decls
      signatures = topLevelSignaturesWith types valueNames
      excluded = ruleValueNames decls <> (if scope == SplitLocalFunctions then Set.empty else whole)
      groups = recursiveGroups valueNames
      taken = Set.fromList [valName declaration | DeclVal declaration <- decls]
      called = calledValues valueNames
      -- A call of a function that the first run splits gives a parameter
      -- to a case, once the inliner copies the wrapper at the call. The
      -- late run splits a top-level function only when it is @INLINE@,
      -- and the inliner may still not copy it, so it counts none.
      --
      -- Such a function itself keeps a parameter with a lifted strict field
      -- whole when its body needs it whole, so the positions that each
      -- function takes apart are a greatest fixpoint.
      eligible =
        [ (declaration, signatureDemands signature)
        | scope == SplitAllFunctions,
          DeclVal declaration <- decls,
          splitsTopLevel scope called declaration && Set.notMember (valName declaration) excluded,
          Just signature <- [Map.lookup (valName declaration) signatures]
        ]
      -- The parameters of each function: whether a value with a lifted
      -- strict field, and the number of its fields.
      parameterShapes =
        MonoidMap.fromList
          [ (valName declaration, Map.fromList [(position, (hasStrictProduct env binder, binderName binder, productWidth env binder)) | (position, binder) <- zip [0 ..] binders])
          | (declaration, _) <- eligible,
            let (tyBinders, binders, _) = splitLambdas (valBody declaration)
                env = List.foldl' extendBinder types tyBinders
          ]
      bodies = Map.fromList [(valName declaration, let (_, _, inner) = splitLambdas (valBody declaration) in inner) | (declaration, _) <- eligible]
      initial = MonoidMap.fromList [(valName declaration, Set.fromList [position | (position, _) <- zip [0 ..] demands, takesProduct position demands]) | (declaration, demands) <- eligible]
      settle current =
        let next = MonoidMap.mapWithKey (\function positions -> limited function (Set.filter (keeps current function) positions)) current
         in if next == current then current else settle next
      keeps current function position =
        case Map.lookup position (MonoidMap.get function parameterShapes) of
          Just (strict, name, _)
            | strict || Map.member function groups -> usedApart (takesIn current) function position name (Map.findWithDefault (ExVar name) function bodies)
          _ -> True
      -- The limit of 'limitStrictUnboxing', in the same order.
      limited function positions =
        let shapes = MonoidMap.get function parameterShapes
            width position = if Set.member position positions then maybe 1 (\(_, _, count) -> count) (Map.lookup position shapes) else 1
            go [] _ kept = kept
            go (position : rest) total kept
              | Set.member position kept,
                total > maxWorkerArguments,
                Just (True, _, count) <- Map.lookup position shapes =
                  go rest (total - count + 1) (Set.delete position kept)
              | otherwise = go rest total kept
         in go (reverse (Map.keys shapes)) (sum (map width (Map.keys shapes))) positions
      takesIn current function position = Set.member position (MonoidMap.get function current)
      takers = settle initial
      takesApart = Boxity (scope /= SplitAllFunctions) (takesIn takers) Set.empty Nothing Set.empty sums (diverges types diverging)
      diverging = divergingValues types [(valName declaration, valBody declaration) | DeclVal declaration <- decls]
      -- The first run does not see the final calls, and its workers would
      -- hide the constructors from the inliner.
      matched
        | splitsSums = matchedFunctions [(valName declaration, valBody declaration) | DeclVal declaration <- decls]
        | otherwise = Map.empty
      matchedIn name = Map.findWithDefault Set.empty name matched
      -- The constructed sum results of the top-level functions that this
      -- run splits.
      sums =
        settleSums
          ( Map.fromList
              [ (valName declaration, candidate)
              | DeclVal declaration <- decls,
                Set.member (valName declaration) (matchedIn (valName declaration)),
                not (importedPublic declaration),
                Set.notMember (valName declaration) excluded,
                Set.notMember (workerNameOf declaration) taken,
                splitsTopLevel scope called declaration || inlineOrDefault declaration,
                Just signature <- [Map.lookup (valName declaration) signatures],
                Just candidate <- [sumCandidate types (length (signatureDemands signature)) (valType declaration) (valBody declaration)]
              ]
          )
      importedPublic declaration = valVis declaration == Pub && maybe False (nameOrigin (valName declaration) /=) home
      workerNameOf declaration = derivedTopName home (valName declaration) ("$w" <> nameText (valName declaration))
      -- The members of a recursive group often give a parameter whole to
      -- each other, such as the record of a traversal. The worker of
      -- such a member takes a product apart only where its body does not
      -- need it whole, so that it does not build the value again.
      boxityOf name = takesApart {boxityAll = boxityAll takesApart || Map.member name groups, boxityMatched = matchedIn name}
      -- Each declaration gets its own walk, with its own supply from the
      -- same start. A local name only has to be unique in its own
      -- declaration, and the tidy at the end gives the local names their
      -- final numbers. A step gives its report, the wrapper that it made,
      -- its declarations, and its supply at the end.
      supply0 = maxLocalUnique program + 1
      -- The local functions of a top-level body. The local run does not
      -- split the join points of the body for their results: the body
      -- returns such a result as it is.
      splitBody name body =
        let current = takesApart {boxityMatched = matchedIn name}
            (_, _, inner) = splitLambdas body
            boxity
              | scope == SplitLocalFunctions = current {boxityWholeLets = Just (tailJoins inner)}
              | otherwise = current
         in splitLocals boxity types signatures body
      step decl =
        case decl of
          -- An imported public function keeps its worker in its own module.
          -- A split here would copy that worker into each consumer.
          DeclVal original
            | importedPublic original ->
                (noSplits, Nothing, [decl], supply0)
          -- The local run splits the top-level function first. A copy of
          -- the wrapper of a local function would hide a constructed tail.
          DeclVal original
            | scope == SplitLocalFunctions,
              Just ((supply', counts), [DeclVal wrapper, DeclVal worker]) <- splitTopLevel supply0 original ->
                let ((body, local), supply'') = runState (splitBody (valName original) (valBody worker)) supply'
                 in (addReports local counts, Just (valName wrapper, (valName worker, valBody wrapper)), [DeclVal wrapper, DeclVal worker {valBody = body}], supply'')
          DeclVal original ->
            let ((body, local), supply') = runState (splitBody (valName original) (valBody original)) supply0
                declaration = original {valBody = body}
             in case splitTopLevel supply' declaration of
                  Just ((supply'', counts), decls'@[DeclVal wrapper, DeclVal worker]) ->
                    (addReports local counts, Just (valName wrapper, (valName worker, valBody wrapper)), decls', supply'')
                  Just ((supply'', counts), decls') -> (addReports local counts, Nothing, decls', supply'')
                  Nothing
                    -- A body without a local split stays the same object,
                    -- so that the pass does not copy the program.
                    | local == noSplits -> (local, Nothing, [decl], supply0)
                    | otherwise -> (local, Nothing, [DeclVal declaration], supply')
          _ -> (noSplits, Nothing, [decl], supply0)
      splitTopLevel supply declaration = do
        guard (Set.notMember (valName declaration) excluded)
        signature <- Map.lookup (valName declaration) signatures
        let workerName = workerNameOf declaration
        guard (Set.notMember workerName taken)
        if splitsTopLevel scope called declaration
          then case runState (splitValue (boxityOf (valName declaration)) types workerName (signatureDemands signature) declaration) supply of
            (Just (wrapper, worker, unboxed, constructed, _), supply') ->
              Just ((supply', WorkerWrapperReport 1 unboxed (if constructed then 1 else 0)), [DeclVal wrapper, DeclVal worker])
            (Nothing, _) -> Nothing
          else do
            -- The late run splits any other top-level function for its
            -- result only. The first run sees the result of an action
            -- only under the lambdas that eta expansion later moves to
            -- the front, so it cannot return the fields of that result.
            -- The parameters stay as they are: the first run decided them.
            guard (lateResultSplit scope declaration || (inlineOrDefault declaration && Map.member (valName declaration) sums))
            case runState (splitValue (boxityOf (valName declaration)) types workerName (map (const Lazy) (signatureDemands signature)) declaration) supply of
              (Just (wrapper, worker, 0, True, Just kind), supply')
                | kind == OnlySum || lateResultSplit scope declaration ->
                    Just ((supply', WorkerWrapperReport 1 0 1), [DeclVal wrapper, DeclVal worker])
              _ -> Nothing
      -- The threads share the facts of the program. They are evaluated
      -- first, so that no two threads evaluate the same fact.
      shared = evaluateTypeEnv types `seq` evaluateSignatures signatures `seq` takers `seq` groups `seq` called `seq` excluded `seq` taken `seq` sums
      steps = shared `seq` parallelMap step decls
      final = List.foldl' addReports noSplits [report | (report, _, _, _) <- steps]
      wrappers = Map.fromList [wrapper | (_, Just wrapper, _, _) <- steps]
      splits = [decls' | (_, _, decls', _) <- steps]
      -- The calls of the wrappers get fresh names above each name that a
      -- step made.
      supply1 = List.foldl' max supply0 [supply' | (_, _, _, supply') <- steps]
      -- A member of a recursive group calls each other member that split
      -- through a copy of its wrapper. The worker of a member already
      -- calls itself through a copy of its own wrapper.
      --
      -- A dictionary is in the group of its methods, but it does not call
      -- them: it holds them in its fields. A copy of a wrapper there puts
      -- a lambda in the field. When that lambda names a dictionary of the
      -- group, 'Aihc.Fc.Simplify.withoutKnownLoops' removes the dictionary
      -- from the known values, and a method selection from it stays.
      workers = Map.fromList [(worker, original) | (original, (worker, _)) <- Map.toList wrappers]
      groupCalls declaration =
        let member = Map.findWithDefault (valName declaration) (valName declaration) workers
            others = Map.map snd (Map.restrictKeys wrappers (Set.delete member callees))
            -- No inliner follows the local run, so every call becomes a
            -- copy of the wrapper.
            callees
              | scope == SplitLocalFunctions = exprValueNames (valBody declaration)
              | otherwise = Map.findWithDefault Set.empty member groups
            isWrapper = Map.member (valName declaration) wrappers
         in if isWrapper || isDictionaryValueBody (valBody declaration) || Map.null others
              then pure declaration
              else (\body -> declaration {valBody = body}) <$> replaceCallsOf others (valBody declaration)
      rewritten = parallelMap tidyDeclaration [case decl of DeclVal declaration -> DeclVal (evalState (groupCalls declaration) supply1); _ -> decl | decl <- concat splits]
   in -- A pass that splits nothing leaves each body as it is, so it does
      -- not tidy the program again.
      if reportWorkers final == 0
        then (program, final)
        else
          -- A worker has the location of its original.
          let locations = inheritLocations workers (programLocations program)
           in (tidyProgramImports (addTupleImports program {programDecls = rewritten, programLocations = locations}), final)

addReports :: WorkerWrapperReport -> WorkerWrapperReport -> WorkerWrapperReport
addReports a b =
  WorkerWrapperReport
    { reportWorkers = reportWorkers a + reportWorkers b,
      reportUnboxedParameters = reportUnboxedParameters a + reportUnboxedParameters b,
      reportConstructedResults = reportConstructedResults a + reportConstructedResults b
    }

-- | Split each local recursive function that is the only member of its
-- group, as 'splitFunction' splits a top-level one. The worker takes the
-- place of the function in the group. Each occurrence of the function, in
-- the group and under it, becomes a fresh copy of the wrapper, so a call
-- gives the fields straight to the worker after the simplifier reduces
-- the copy. The copy does not need the inliner, which never copies a
-- local function. Inner functions are split first, and the signatures of
-- the local functions in scope are known to the analysis.
splitLocals :: Boxity -> TypeEnv -> Signatures -> Expr -> FreshM (Expr, WorkerWrapperReport)
splitLocals takesApart0 = go takesApart0
  where
    none = WorkerWrapperReport 0 0 0
    go takesApart env scope expr =
      case expr of
        ExVar {} -> pure (expr, none)
        ExLit {} -> pure (expr, none)
        ExCoercion {} -> pure (expr, none)
        ExApp function argument -> do
          (function', a) <- go takesApart env scope function
          (argument', b) <- go takesApart env scope argument
          pure (ExApp function' argument', addReports a b)
        ExTyApp function ty -> first (`ExTyApp` ty) <$> go takesApart env scope function
        ExLam binder body -> first (ExLam binder) <$> go takesApart (extendBinder env binder) scope body
        ExTyLam binder body -> first (ExTyLam binder) <$> go takesApart (extendBinder env binder) scope body
        ExAbsurd scrutinee resultType -> first (`ExAbsurd` resultType) <$> go takesApart env scope scrutinee
        ExCast body coercion -> first (`ExCast` coercion) <$> go takesApart env scope body
        ExPack package witness body -> first (ExPack package witness) <$> go takesApart env scope body
        ExForeignCall call tys arguments -> do
          results <- traverse (go takesApart env scope) arguments
          pure (ExForeignCall call tys (map fst results), List.foldl' addReports none (foldr ((:) . snd) [] results))
        ExCase scrutinee binder alternatives -> do
          (scrutinee', a) <- go takesApart env scope scrutinee
          let inner = foldl' extendBinder env binder
          results <- traverse (\alternative -> first (\rhs -> alternative {altRhs = rhs}) <$> go takesApart (List.foldl' extendBinder inner (altTypeBinders alternative <> altBinders alternative)) scope (altRhs alternative)) alternatives
          pure (ExCase scrutinee' binder (fmap fst results), List.foldl' addReports a (foldr ((:) . snd) [] results))
        ExLet (Bind binder rhs) body -> do
          (rhs', a) <- go (keepJoins rhs takesApart) env scope rhs
          let scope'
                | isFunction rhs' = Map.insert (binderName binder) (functionSignature env scope rhs') scope
                | otherwise = scope
          -- A local function that is not recursive splits only for a
          -- constructed result. Its calls in the body become copies of
          -- its wrapper, which give the constructor of its worker's
          -- fields. A function of the body that returns through such a
          -- call has a constructed result too, thus the body knows of
          -- the split before it splits its own functions.
          constructedSplit <- case Map.lookup (binderName binder) scope' of
            Just signature | Just tailCalled <- boxityWholeLets takesApart, Set.notMember (binderName binder) tailCalled, isFunction rhs' -> do
              workerName <- freshLocal (derivedLocalText "$w" (nameText (binderName binder)))
              split <- splitFunction takesApart env (binderName binder) (binderType binder) workerName (signatureDemands signature) rhs'
              pure [(workerName, result) | Just result <- [split], splitConstructed result]
            _ -> pure []
          let inner = case constructedSplit of
                [] -> takesApart
                (_, result) : _ -> case splitSumResult result of
                  Just found -> takesApart {boxitySums = Map.insert (binderName binder) found (boxitySums takesApart)}
                  Nothing -> takesApart {boxityConstructed = Set.insert (binderName binder) (boxityConstructed takesApart)}
          (body', b) <- go inner (extendBinder env binder) scope' body
          case constructedSplit of
            [(workerName, result)] -> do
              body'' <- replaceCalls (binderName binder) (splitWrapper result) body'
              let report = WorkerWrapperReport 1 (splitUnboxed result) 1
              pure (ExLet (Bind (Binder workerName (splitWorkerType result)) (splitWorker result)) body'', List.foldl' addReports a [b, report])
            _ -> pure (ExLet (Bind binder rhs') body', addReports a b)
        ExUnpack typeBinder binder package body -> do
          (package', a) <- go takesApart env scope package
          (body', b) <- go takesApart (extendBinder (extendBinder env typeBinder) binder) scope body
          pure (ExUnpack typeBinder binder package' body', addReports a b)
        ExRec binds body -> do
          let env' = List.foldl' extendBinder env (map bindBinder binds)
              members = [(binderName (bindBinder bind), bindRhs bind) | bind <- binds]
              scope' = recursiveSignatures env' scope members
              -- A function in a member can call a member with its own
              -- parameter. The inner function splits first, so it reads
              -- from the signatures that the member takes the parameter
              -- apart.
              memberTakes current =
                let names = Set.fromList (map fst members)
                 in takesApart {boxityTakes = \function position -> boxityTakes takesApart function position || (Set.member function names && maybe False (takesProduct position . signatureDemands) (Map.lookup function current))}
          results <- traverse (\bind -> first (\rhs -> bind {bindRhs = rhs}) <$> go (keepJoins (bindRhs bind) (memberTakes scope')) env' scope' (bindRhs bind)) binds
          (body', b) <- go takesApart env' scope' body
          let binds' = map fst results
              report = List.foldl' addReports b (foldr ((:) . snd) [] results)
              signatures = recursiveSignatures env' scope [(binderName (bindBinder bind), bindRhs bind) | bind <- binds']
          -- Each member splits on its own. A member that splits puts its
          -- worker in its place, and every occurrence of it, in the group
          -- and under it, becomes a copy of its wrapper. A member calls the
          -- others through those copies too, so a call between two members
          -- gives the fields straight to the worker.
          -- A member of the group that splits takes its parameters apart
          -- too.
          splits <- traverse (splitMember (memberTakes signatures) env' signatures) binds'
          let wrappers = [(binderName (bindBinder bind), splitWrapper split) | (bind, Just (_, split)) <- zip binds' splits]
              replaceAll target = foldM (\current (name, wrapperBody) -> replaceCalls name wrapperBody current) target wrappers
          if null wrappers
            then pure (ExRec binds' body', report)
            else do
              splitBinds <-
                traverse
                  ( \(bind, split) -> case split of
                      Nothing -> (\rhs -> bind {bindRhs = rhs}) <$> replaceAll (bindRhs bind)
                      Just (workerName, result) -> Bind (Binder workerName (splitWorkerType result)) <$> replaceAll (splitWorker result)
                  )
                  (zip binds' splits)
              body'' <- replaceAll body'
              let splitReports = [WorkerWrapperReport 1 (splitUnboxed result) (if splitConstructed result then 1 else 0) | Just (_, result) <- splits]
              pure (ExRec splitBinds body'', List.foldl' addReports report splitReports)
    isFunction rhs = not (null (snd3 (splitLambdas rhs)))
    splitMember groupTakes env signatures (Bind binder rhs)
      | isFunction rhs,
        Just signature <- Map.lookup (binderName binder) signatures = do
          workerName <- freshLocal (derivedLocalText "$w" (nameText (binderName binder)))
          split <- splitFunction groupTakes env (binderName binder) (binderType binder) workerName (signatureDemands signature) rhs
          pure ((,) workerName <$> split)
      | otherwise = pure Nothing
    snd3 (_, values, _) = values
    first f (x, report) = (f x, report)
    freshLocal text = state (\supply -> (Name text SortValue (OriginLocal (Unique supply)), supply + 1))

-- | The functions of which every use is a call whose result a case takes
-- apart. The result has the local functions of each value, and the value
-- itself, by the name of the value. The names of two local functions of
-- different values can be equal.
--
-- The tails of a scrutinee count too: the case of a case puts the case
-- there. A function gives the result of a tail call to its own callers.
-- Thus such a use counts when the function that has the tail is one of
-- the functions. The result is a greatest fixpoint: a round takes away
-- the functions with another use.
matchedFunctions :: [(Name, Expr)] -> Map Name (Set Name)
matchedFunctions values = Map.fromListWith (<>) [(fromMaybe name owner, Set.singleton name) | (owner, name) <- Set.toList (settle candidates)]
  where
    -- The counts of the uses of each function. A walk of a body counts
    -- each use one time as 'AnyUse', and counts it again when its result
    -- goes to a case or is the result of another function.
    counts = Map.unionsWith (Map.unionWith (+)) (parallelMap id [walk name body | (name, body) <- values])
    walk owner body = Map.fromListWith (Map.unionWith (+)) [(function, Map.singleton use (1 :: Int)) | (function, use) <- bindingUses owner owner body []]
    candidates = Map.keysSet (Map.filter (any (/= AnyUse) . Map.keys) counts)
    settle current
      | next == current = current
      | otherwise = settle next
      where
        next = Set.filter (maybe False balanced . (`Map.lookup` counts)) current
        balanced uses = Map.lookup AnyUse uses == Just (sum [count | (use, count) <- Map.toList uses, matching use])
        matching use =
          case use of
            AnyUse -> False
            MatchedUse -> True
            TailUse caller -> Set.member caller current

-- | A function: the value that has it, for a local function, and its name.
type FunctionKey = (Maybe Name, Name)

-- | A use of a function. See 'matchedFunctions'.
data FunctionUse
  = -- | Each use.
    AnyUse
  | -- | A call whose result goes to a case.
    MatchedUse
  | -- | A call in a tail of the given function.
    TailUse !FunctionKey
  deriving (Eq, Ord)

instance NFData FunctionUse where
  rnf use =
    case use of
      AnyUse -> ()
      MatchedUse -> ()
      TailUse caller -> rnf caller

-- | The uses of functions in the right-hand side of a binder of a value,
-- in front of the given uses.
bindingUses :: Name -> Name -> Expr -> [(FunctionKey, FunctionUse)] -> [(FunctionKey, FunctionUse)]
bindingUses owner = binding
  where
    key name = case nameOrigin name of
      OriginLocal {} -> (Just owner, name)
      _ -> (Nothing, name)
    binding name body rest =
      case splitLambdas body of
        (_, _ : _, _) -> [(key callee, TailUse (key name)) | callee <- heads body] <> go body rest
        _ -> go body rest
    go expr rest =
      case expr of
        ExVar name
          | nameSort name == SortDataConstructor -> rest
          | otherwise -> (key name, AnyUse) : rest
        ExLit {} -> rest
        ExCoercion {} -> rest
        ExApp function argument -> go function (go argument rest)
        ExTyApp function _ -> go function rest
        ExLam _ body -> go body rest
        ExTyLam _ body -> go body rest
        ExLet (Bind binder rhs) body -> binding (binderName binder) rhs (go body rest)
        ExUnpack _ _ package body -> go package (go body rest)
        ExRec binds body -> foldr (\(Bind binder rhs) -> binding (binderName binder) rhs) (go body rest) binds
        ExCase scrutinee _ alternatives ->
          [(key callee, MatchedUse) | any (isMatch . altCon) alternatives, callee <- heads scrutinee]
            <> go scrutinee (foldr (go . altRhs) rest alternatives)
        ExAbsurd scrutinee _ -> go scrutinee rest
        ExCast body _ -> go body rest
        ExPack _ _ body -> go body rest
        ExForeignCall _ _ arguments -> foldr go rest arguments
    isMatch con =
      case con of
        AltData _ -> True
        _ -> False
    -- The functions that the tails call.
    heads expr =
      case expr of
        ExLam _ body -> heads body
        ExTyLam _ body -> heads body
        ExCast body@(ExLam {}) _ -> heads body
        ExCase _ _ alternatives -> concatMap (heads . altRhs) (NE.toList alternatives)
        ExLet _ body -> heads body
        ExRec _ body -> heads body
        _ -> case castedSpine expr of
          (ExVar name, _ : _) | nameSort name /= SortDataConstructor -> [name]
          _ -> []

-- | Keep the join points of a local function whole in the local run, with
-- the join points that stay whole already. Without the splits for sum
-- results, only the join points of a top-level body stay whole.
keepJoins :: Expr -> Boxity -> Boxity
keepJoins function boxity =
  case boxityWholeLets boxity of
    Just whole
      | not (Set.null (boxityMatched boxity)),
        (_, _ : _, inner) <- splitLambdas function ->
          boxity {boxityWholeLets = Just (whole <> tailJoins inner)}
    _ -> boxity

-- | Whether a binder is a value of a one-constructor type with a lifted
-- strict field.
hasStrictProduct :: TypeEnv -> Binder -> Bool
hasStrictProduct env binder =
  case productConstructor env (binderType binder) of
    Just (con, _, fields) -> staysWhole env con fields
    Nothing -> False

-- | The number of fields of a binder of a one-constructor type, or one.
productWidth :: TypeEnv -> Binder -> Int
productWidth env binder =
  case productConstructor env (binderType binder) of
    Just (_, _, fields) -> length fields
    Nothing -> 1

-- | Whether a demand at a position takes the parameter apart.
takesProduct :: Int -> [Demand] -> Bool
takesProduct position demands =
  case drop position demands of
    Strict Product : _ -> True
    Strict ProductFields {} : _ -> True
    _ -> False

-- | The members of each recursive group of more than one value, by the
-- name of each member. The values come with the names that their bodies
-- use, as 'topValueNames' gives them.
recursiveGroups :: [(ValDecl, Set Name)] -> Map.Map Name (Set Name)
recursiveGroups valueNames =
  Map.fromList [(member, group) | CyclicSCC members@(_ : _ : _) <- stronglyConnComp graph, let group = Set.fromList members, member <- members]
  where
    names = Set.fromList (map (valName . fst) valueNames)
    graph =
      [ (valName declaration, valName declaration, Set.toList (Set.intersection names used))
      | (declaration, used) <- valueNames
      ]

-- | Whether the scope splits a top-level function. The first run splits
-- the functions without a pragma and the @INLINABLE@ functions. The late
-- run splits the functions with an @INLINE@ pragma that another value
-- still calls: the growing inliner did not copy such a large value at
-- those calls, and the round of the inliner that follows copies the small
-- wrapper there. The local run splits the same functions, because no
-- inliner copies them later. No run splits a @NOINLINE@ function.
splitsTopLevel :: SplitScope -> Set Name -> ValDecl -> Bool
splitsTopLevel scope called declaration =
  case (scope, valInline declaration) of
    (SplitAllFunctions, InlineDefault) -> True
    (SplitAllFunctions, InlineWhenUseful _) -> True
    (SplitLateFunctions, InlineAlways _) -> Set.member (valName declaration) called
    (SplitLocalFunctions, InlineAlways _) -> Set.member (valName declaration) called
    _ -> False

-- | Whether the late run splits a top-level function for its result
-- only: a function that 'splitsTopLevel' does not split in the late run,
-- and that has no @INLINE@ or @NOINLINE@ pragma.
lateResultSplit :: SplitScope -> ValDecl -> Bool
lateResultSplit scope declaration = scope == SplitLateFunctions && inlineOrDefault declaration

-- | Whether a value has no @INLINE@ or @NOINLINE@ pragma.
inlineOrDefault :: ValDecl -> Bool
inlineOrDefault declaration =
  case valInline declaration of
    InlineDefault -> True
    InlineWhenUseful _ -> True
    _ -> False

-- | The values that the body of another value names. The values come
-- with the names that their bodies use, as 'topValueNames' gives them.
calledValues :: [(ValDecl, Set Name)] -> Set Name
calledValues valueNames =
  Set.unions [Set.delete (valName declaration) used | (declaration, used) <- valueNames]
