{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The worker/wrapper split of System FC.
--
-- A function that evaluates a parameter on every path and takes it apart
-- with a case gets the 'StrictProduct' demand for it from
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
    usedApart,
    takeApart,
  )
where

import Aihc.Fc.Demand (Demand (..), DemandShape (..), Signature (..), Signatures, buildProduct, evaluateSignatures, functionSignature, hasStrictLiftedField, maxStrictWorkerArguments, productConstructor, recursiveSignatures, splitTypeApplication, sumConstructors, topLevelSignaturesWith, topValueNames)
import Aihc.Fc.Imports (addTupleImports)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (castedSpine, coercionVariables, collectSpine, exprValueNames, freshenExprFrom, isDictionaryValueBody, isTrivial, maxLocalUnique, safePrimitiveCall, substExpr)
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.TypeOf (TypeEnv (..), coercionEndpoints, evaluateTypeEnv, extendBinder, lookupHeaderType, reduceType, repOf, substType, typeEnvFromProgram, viewForAll, viewFun, withUnboxedTuples)
import Aihc.Fc.Wired (liftedRepName, maxUnboxedSumArity, wiredGhcTypes)
import Aihc.Prim.Wiring (unboxedSumDataConName, unboxedSumTyConName)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.Applicative ((<|>))
import Control.DeepSeq (NFData (..))
import Control.Monad (foldM, guard, mfilter, zipWithM)
import Control.Monad.Trans.State.Strict (State, evalState, runState, state)
import Data.Either (isRight, rights)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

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
-- 'StrictProduct' demand, or a constructed product result, into a worker
-- and a wrapper. The given values stay whole, except in the local run: a
-- value with a stable unfolding keeps its body, as in GHC, because a site
-- of the value gets a copy of the unfolding and not of a wrapper. No
-- inliner reads an unfolding after the local run.
workerWrapperProgram :: PackageId -> Home -> SplitScope -> SumResults -> Set Name -> Program -> (Program, WorkerWrapperReport)
workerWrapperProgram primPackage home scope sumResults whole program =
  let splitsSums = scope /= SplitAllFunctions && sumResults == SplitSumResults
      types = withUnboxedTuples (typeEnvFromProgram primPackage program)
      -- The tidy gives the binders in different scopes the same name. The
      -- search for join points reads names, so two local functions with one
      -- name would stop it. In a run that splits for sum results, each
      -- binder of such a body gets its own name.
      freshened = parallelMap fresh (programDecls program)
      fresh decl =
        case decl of
          DeclVal declaration
            | splitsSums,
              repeatsLocalFunction (valBody declaration) ->
                let (body, supply) = freshenExprFrom start (valBody declaration)
                 in (supply, (decl, DeclVal declaration {valBody = body}))
          _ -> (start, (decl, decl))
      start = maxLocalUnique program + 1
      decls = map (snd . snd) freshened
      -- The signatures, the recursive groups, and the called values all
      -- read the names that each body uses, so each body is walked one
      -- time for them.
      valueNames = topValueNames decls
      signatures = topLevelSignaturesWith types valueNames
      excluded = ruleNames decls <> (if scope == SplitLocalFunctions then Set.empty else whole)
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
                total > maxStrictWorkerArguments,
                Just (True, _, count) <- Map.lookup position shapes =
                  go rest (total - count + 1) (Set.delete position kept)
              | otherwise = go rest total kept
         in go (reverse (Map.keys shapes)) (sum (map width (Map.keys shapes))) positions
      takesIn current function position = Set.member position (MonoidMap.get function current)
      takers = settle initial
      takesApart = Boxity (scope /= SplitAllFunctions) (takesIn takers) Set.empty Nothing Set.empty sums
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
      supply0 = List.foldl' max start (map fst freshened)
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
      -- A declaration that the pass does not split stays the same object.
      step (decl, renamed) =
        case renamed of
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
      steps = shared `seq` parallelMap (step . snd) freshened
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
      rewritten = parallelMap id [case decl of DeclVal declaration -> DeclVal (evalState (groupCalls declaration) supply1); _ -> decl | decl <- concat splits]
   in -- A pass that splits nothing leaves each body as it is, so it does
      -- not tidy the program again.
      if reportWorkers final == 0
        then (program, final)
        else
          -- A worker has the location of its original.
          let locations = inheritLocations workers (programLocations program)
           in (tidyProgram (addTupleImports program {programDecls = rewritten, programLocations = locations}), final)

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

-- | What decides whether a worker takes the fields of a parameter that
-- the body also needs whole. See 'usedApart'.
data Boxity = Boxity
  { -- | Whether the rule applies to each parameter, and not only to a
    -- value with a lifted strict field.
    boxityAll :: !Bool,
    -- | Whether a call of a function gives the parameter at a position
    -- to a case.
    boxityTakes :: Name -> Int -> Bool,
    -- | The local functions in scope that return a constructed product.
    -- A tail call of such a function is a constructed tail. See
    -- 'constructedTails'.
    boxityConstructed :: Set Name,
    -- | The local functions that are not recursive and do not split for a
    -- constructed result. 'Nothing' keeps all of them whole. Only the
    -- local run splits such functions: in another run, a copy of the
    -- wrapper at a call of a join point would hide the constructed tail
    -- from the split of the enclosing function. The local run keeps the
    -- join points of each function whole. The body returns the result
    -- of such a join point as it is, so a copy of the wrapper in the tail
    -- would only build the product again. A product with a strict field
    -- in an unboxed tuple would then be a thunk that evaluates the field.
    boxityWholeLets :: Maybe (Set Name),
    -- | The functions of which every use takes the result apart with a
    -- case. Only such a function splits for a constructed sum result. A
    -- wrapper at another use only builds the constructor that the
    -- function built. See 'matchedFunctions'.
    boxityMatched :: Set Name,
    -- | The functions in scope with a constructed sum result that split,
    -- or did split. A tail call of such a function is a constructed tail.
    boxitySums :: Map Name SumResult
  }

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
        ExRec binds body -> foldr (\(Bind binder rhs) -> binding (binderName binder) rhs) (go body rest) binds
        ExCase scrutinee _ alternatives ->
          [(key callee, MatchedUse) | any (isMatch . altCon) alternatives, callee <- heads scrutinee]
            <> go scrutinee (foldr (go . altRhs) rest alternatives)
        ExAbsurd scrutinee _ -> go scrutinee rest
        ExCast body _ -> go body rest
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

-- | A constructed sum result: the fields of its constructors that the
-- worker returns as the fields of a product, by the constructor and the
-- position, and what the worker returns.
data SumResult = SumResult !(Set (Name, Int)) !ResultProduct

-- | A function that can have a constructed sum result.
data SumCandidate = SumCandidate
  { -- | The constructors of the result with the types of their fields.
    candidateConstructors :: [(Name, [Type])],
    -- | The fields that the worker can return as the fields of a product:
    -- the constructor and the position of the field, the constructor of
    -- the product, and the types of its fields.
    candidateNested :: [((Name, Int), (Name, [Type]))],
    -- | The tails of the body, and its join points.
    candidateLeaves :: [(Set Name, Map Name Expr, Expr)],
    candidateJoins :: Set Name,
    candidateEnv :: TypeEnv,
    -- | What the worker returns when it returns the given fields as the
    -- fields of a product.
    candidateResult :: Set (Name, Int) -> ResultProduct
  }

-- | The candidates with a constructed sum result. A candidate can return
-- through a call of another one, so the result is a greatest fixpoint: at
-- the start each candidate returns each possible field as the fields of a
-- product. A round takes away what the tails do not give.
settleSums :: Map Name SumCandidate -> Map Name SumResult
settleSums candidates = settle (Map.map (Set.fromList . map fst . candidateNested) candidates)
  where
    settle current
      | next == current = Map.intersectionWith (\candidate nested -> SumResult nested (candidateResult candidate nested)) candidates current
      | otherwise = settle next
      where
        next = Map.mapMaybeWithKey (\name _ -> constructedSum (`Map.lookup` current) =<< Map.lookup name candidates) current

-- | The fields that a candidate returns as the fields of a product, or
-- 'Nothing' when a tail is not a constructor. A tail can also be an
-- absurd case, a call of a join point, or a call of a function that
-- returns the same sum. The argument gives the fields that such a
-- function returns as the fields of a product.
--
-- A field is lazy, so the worker must not evaluate anything for it that a
-- tail left for later. Thus the rules for a field that the worker returns
-- as the fields of a product are the rules of 'nestedFieldTails'.
constructedSum :: (Name -> Maybe (Set (Name, Int))) -> SumCandidate -> Maybe (Set (Name, Int))
constructedSum known candidate = do
  called <- concat <$> traverse accepted leaves
  pure (Set.fromList [field | (field, product') <- candidateNested candidate, all (Set.member field) called, all (builds field product') leaves])
  where
    leaves = candidateLeaves candidate
    -- What a tail that is a call returns, or no value for another tail.
    accepted (_, _, leaf) =
      case leaf of
        ExAbsurd {} -> Just []
        _ -> case castedSpine leaf of
          (ExVar name, spine)
            | Just fields <- List.lookup name (candidateConstructors candidate) -> [] <$ guard (length (rights spine) == length fields)
            | Set.member name (candidateJoins candidate) -> Just []
            | otherwise -> (: []) <$> known name
          _ -> Nothing
    builds (con, index) (fieldCon, fieldFields) (_, lets, leaf) =
      case collectSpine leaf of
        (ExVar name, spine)
          | name == con,
            field : _ <- drop index (rights spine) ->
              case constructorArguments lets fieldCon (length fieldFields) field of
                Just values -> and (zipWith safeField fieldFields values)
                Nothing -> False
        _ -> True
    safeField ty value = isLiftedType env ty || isTrivial value || isJust (safePrimitiveCall env value)
    env = candidateEnv candidate

-- | A function with a result of a type with more than one constructor.
-- The arguments are the number of its parameters, its type, and its body.
sumCandidate :: TypeEnv -> Int -> Type -> Expr -> Maybe SumCandidate
sumCandidate types count declaredType function = do
  shape <- functionShape types count declaredType function
  let env = List.foldl' extendBinder types (shapeTypeBinders shape)
      inner = shapeBody shape
      joins = tailJoins inner
  (arguments, constructors) <- sumConstructors env maxUnboxedSumArity (shapeResult shape)
  guard (all ((<= maxStrictWorkerArguments) . length . snd) constructors)
  reps <- traverse (traverse (repOf env) . snd) constructors
  let arity = length constructors
      nestedFields =
        [ ((con, index), (Shape fieldCon fieldArguments [FieldShape ty rep Nothing | (ty, rep) <- zip fieldFields fieldReps], (fieldCon, fieldFields)))
        | (con, fields) <- constructors,
          -- The limit reads the types only, so that all the functions of a
          -- type agree on the fields.
          (index, fieldType) <- take 1 [(index, fieldType) | (index, fieldType) <- zip [0 ..] fields, Just (_, _, fieldFields) <- [productConstructor env fieldType], length fields + length fieldFields <= maxStrictWorkerArguments],
          Just (fieldCon, fieldArguments, fieldFields) <- [productConstructor env fieldType],
          Just fieldReps <- [traverse (repOf env) fieldFields]
        ]
      alternative nested ordinal (con, fields) fieldReps =
        let shape' = Shape con arguments [FieldShape ty rep (if Set.member (con, index) nested then fst <$> List.lookup (con, index) nestedFields else Nothing) | (index, ty, rep) <- zip3 [0 ..] fields fieldReps]
            payload = case shapeFields shape' of
              [(ty, _)] -> PayloadField ty
              flat -> PayloadTuple (wired ("Tuple" <> T.pack (show (length flat)) <> "#") SortDataConstructor) (map snd flat <> map fst flat)
         in SumAlternative (wired (unboxedSumDataConName ordinal arity) SortDataConstructor) shape' payload
      result nested =
        let alternatives = zipWith3 (alternative nested) [1 ..] constructors reps
            payloads = map payloadType alternatives
            sumArguments = map (fromMaybe (TyCon (liftedRepName primPackage)) . repOf env) payloads <> payloads
         in ResultSum alternatives sumArguments (List.foldl' TyApp (TyCon (wired (unboxedSumTyConName arity) SortTypeConstructor)) sumArguments)
      known nested = case result nested of
        ResultSum alternatives _ ty -> isJust (repOf env ty) && and [isJust (repOf env (payloadType payload)) | payload <- alternatives]
        _ -> False
  guard (known Set.empty && known (Set.fromList (map fst nestedFields)))
  pure
    SumCandidate
      { candidateConstructors = constructors,
        candidateNested = [(field, product') | (field, (_, product')) <- nestedFields],
        candidateLeaves = tupleLeaves joins inner,
        candidateJoins = joins,
        candidateEnv = env,
        candidateResult = result
      }
  where
    primPackage = tePrimPackage types
    wired = wiredGhcTypes primPackage

-- | The type of the payload of an alternative of an unboxed sum.
payloadType :: SumAlternative -> Type
payloadType (SumAlternative _ _ payload) =
  case payload of
    PayloadField ty -> ty
    PayloadTuple tupleCon arguments -> List.foldl' TyApp (TyCon tupleCon {nameSort = SortTypeConstructor}) arguments

-- | Whether two local functions of an expression have the same name.
repeatsLocalFunction :: Expr -> Bool
repeatsLocalFunction expr = Set.size (Set.fromList names) /= length names
  where
    names = go expr []
    go current rest =
      case current of
        ExVar {} -> rest
        ExLit {} -> rest
        ExCoercion {} -> rest
        ExApp function argument -> go function (go argument rest)
        ExTyApp function _ -> go function rest
        ExLam _ body -> go body rest
        ExTyLam _ body -> go body rest
        ExLet bind body -> bound bind (go body rest)
        ExRec binds body -> foldr bound (go body rest) binds
        ExCase scrutinee _ alternatives -> go scrutinee (foldr (go . altRhs) rest alternatives)
        ExAbsurd scrutinee _ -> go scrutinee rest
        ExCast body _ -> go body rest
        ExForeignCall _ _ arguments -> foldr go rest arguments
    bound (Bind binder rhs) rest = case valueLambdas rhs of
      ([], _) -> go rhs rest
      _ -> binderName binder : go rhs rest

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
    Just (con, _, fields) -> hasStrictLiftedField env con fields
    Nothing -> False

-- | Replace each case on a variable with the one alternative of its
-- constructor by that alternative, with the given names for the fields,
-- and drop each evaluation of the variable. The variable is a value of the
-- constructor whose fields have those names.
takeApart :: Name -> Name -> [Name] -> Expr -> Expr
takeApart variable con fieldNames = go
  where
    go expr =
      case expr of
        ExCase (ExVar found) binder (Alt (AltData matched) [] binders rhs NE.:| [])
          | found == variable,
            matched == con,
            length binders == length fieldNames ->
              let substituted = substExpr (Map.fromList (zip (map binderName binders) (map ExVar fieldNames))) rhs
               in go (maybe substituted (\named -> ExLet (Bind named (ExVar variable)) substituted) binder)
        ExCase (ExVar found) Nothing (Alt AltDefault [] [] rhs NE.:| [])
          | found == variable -> go rhs
        ExVar {} -> expr
        ExLit {} -> expr
        ExCoercion {} -> expr
        ExApp function argument -> ExApp (go function) (go argument)
        ExTyApp function ty -> ExTyApp (go function) ty
        ExLam binder body -> ExLam binder (go body)
        ExTyLam binder body -> ExTyLam binder (go body)
        ExLet bind body -> ExLet bind {bindRhs = go (bindRhs bind)} (go body)
        ExRec binds body -> ExRec (map (\bind -> bind {bindRhs = go (bindRhs bind)}) binds) (go body)
        ExCase scrutinee binder alternatives -> ExCase (go scrutinee) binder (fmap (\alternative -> alternative {altRhs = go (altRhs alternative)}) alternatives)
        ExAbsurd scrutinee ty -> ExAbsurd (go scrutinee) ty
        ExCast body coercion -> ExCast (go body) coercion
        ExForeignCall call tys arguments -> ExForeignCall call tys (map go arguments)

-- | The given variables that an expression gives to a constructor as a
-- lifted strict field. A constructor must get a value there, and a
-- variable that no binder of the expression marks as a value needs an
-- evaluation first.
strictFieldUses :: TypeEnv -> Set Name -> Expr -> Set Name
strictFieldUses env names = go
  where
    go expr =
      case expr of
        ExApp {} -> application expr
        ExTyApp {} -> application expr
        ExVar {} -> Set.empty
        ExLit {} -> Set.empty
        ExCoercion {} -> Set.empty
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) <> go body
        ExRec binds body -> foldMap (go . bindRhs) binds <> go body
        ExCase scrutinee _ alternatives -> go scrutinee <> foldMap (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExForeignCall _ _ arguments -> foldMap go arguments
    application expr =
      case collectSpine expr of
        (function, arguments) ->
          let values = rights arguments
              taken = case function of
                ExVar con ->
                  let strict = MonoidMap.get con (teConStrictFields env)
                   in Set.fromList
                        [ name
                        | (position, value) <- zip [0 ..] values,
                          position `IntSet.member` strict,
                          ExVar name <- [uncast value],
                          Set.member name names
                        ]
                _ -> Set.empty
           in taken <> go function <> foldMap go values

    -- A cast of a variable is the same value, so it needs the evaluation
    -- too.
    uncast expr =
      case expr of
        ExCast inner _ -> uncast inner
        _ -> expr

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

-- | Whether a body needs a parameter only as its fields. Each use of the
-- parameter is the scrutinee of a case, the same parameter of a recursive
-- call, or a parameter that the callee takes apart (see @takesApart@). A
-- worker that takes the fields of such a parameter never builds it again,
-- as GHC's boxity analysis decides.
usedApart :: (Name -> Int -> Bool) -> Name -> Int -> Name -> Expr -> Bool
usedApart takesApart self position name = go (Set.singleton name)
  where
    -- The binder of a case on the parameter is the parameter too.
    go names expr =
      case expr of
        ExVar found -> Set.notMember found names
        ExLit {} -> True
        ExCoercion {} -> True
        ExApp {} -> call names expr
        ExTyApp {} -> call names expr
        ExLam _ body -> go names body
        ExTyLam _ body -> go names body
        ExLet bind body -> go names (bindRhs bind) && go names body
        ExRec binds body -> all (go names . bindRhs) binds && go names body
        ExCase (ExVar found) binder alternatives
          | Set.member found names ->
              let names' = foldr (Set.insert . binderName) names binder
               in all (go names' . altRhs) alternatives
        ExCase scrutinee _ alternatives -> go names scrutinee && all (go names . altRhs) alternatives
        ExAbsurd scrutinee _ -> go names scrutinee
        ExCast body _ -> go names body
        ExForeignCall _ _ arguments -> all (go names) arguments
    call names expr =
      case collectSpine expr of
        (ExVar function, arguments) ->
          Set.notMember function names && and (zipWith (argument names function) [0 ..] (rights arguments))
        (headExpr, arguments) -> go names headExpr && all (go names) (rights arguments)
    argument names function index value =
      case value of
        ExVar found | Set.member found names -> (function == self && index == position) || takesApart function index
        _ -> go names value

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

-- | Whether a parameter stays whole.
isKept :: Parameter -> Bool
isKept parameter =
  case parameter of
    Keep _ -> True
    Absent _ -> True
    Unbox {} -> False

-- | Replace each call of a function in a tail of its body, with all its
-- value arguments, by a call of its worker with the same arguments. The
-- call can give its last arguments under casts. The tails of the join
-- points are tails too. See 'splitFunction'.
directTailCalls :: Name -> Name -> Int -> Set Int -> Set Name -> Expr -> Expr
directTailCalls self workerName arity absent joins = go
  where
    go expr =
      case expr of
        ExCase scrutinee binder alternatives -> ExCase scrutinee binder (fmap (\alternative -> alternative {altRhs = go (altRhs alternative)}) alternatives)
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> ExLet (Bind binder (underLambdas rhs)) (go inner)
        ExLet bind inner -> ExLet bind (go inner)
        ExRec binds inner -> ExRec binds (go inner)
        _
          | (ExVar head', args) <- castedSpine expr,
            head' == self,
            length (rights args) == arity ->
              List.foldl' (\function argument -> either (ExTyApp function) (ExApp function) argument) (ExVar workerName) (dropAbsent args)
          | otherwise -> expr
    -- The value arguments at absent positions go.
    dropAbsent = dropFrom (0 :: Int)
    dropFrom index args =
      case args of
        [] -> []
        Left ty : rest -> Left ty : dropFrom index rest
        Right argument : rest
          | Set.member index absent -> dropFrom (index + 1) rest
          | otherwise -> Right argument : dropFrom (index + 1) rest
    underLambdas expr =
      case expr of
        ExLam binder body -> ExLam binder (underLambdas body)
        _ -> go expr

-- | The binder of a parameter.
parameterBinder :: Parameter -> Binder
parameterBinder parameter =
  case parameter of
    Keep binder -> binder
    Unbox binder _ _ _ -> binder
    Absent binder -> binder

-- | The positions of the parameters that a body uses only as the same
-- argument of its own calls in its tails, with all their value
-- arguments. Such a call becomes a direct call of the worker without the
-- argument (see 'directTailCalls'), so the worker does not need the
-- parameter. The last parameter stays, so that the worker keeps the
-- representation of its last arrow.
--
-- The @StateT@ action that replaces the state gets the old state only to
-- give it to itself again when it skips a byte. Without the parameter,
-- the caller does not build that state.
absentParameters :: Name -> Set Name -> [Parameter] -> Expr -> Set Int
absentParameters self joins parameters body =
  Set.fromList
    [ index
    | (index, parameter) <- zip [0 ..] (take (length parameters - 1) parameters),
      let name = binderName (parameterBinder parameter),
      nameOccurrences name body == length [() | arguments <- calls, drop index arguments `startsWithVar` name]
    ]
  where
    arity = length parameters
    calls = [rights args | leaf <- leaves body, (ExVar head', args) <- [castedSpine leaf], head' == self, length (rights args) == arity]
    startsWithVar arguments name =
      case arguments of
        ExVar var : _ -> var == name
        _ -> False
    leaves expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (leaves . altRhs) (NE.toList alternatives)
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> leaves (snd (valueLambdas rhs)) <> leaves inner
        ExLet _ inner -> leaves inner
        ExRec _ inner -> leaves inner
        _ -> [expr]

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

-- | The values that a rewrite rule names.
ruleNames :: [Decl] -> Set Name
ruleNames decls = Set.unions [exprValueNames (ruleLhs rule) <> exprValueNames (ruleRhs rule) | DeclRule rule <- decls]

-- | How a parameter of the worker stands for a parameter of the function.
data Parameter
  = -- | The worker takes the parameter as it is.
    Keep !Binder
  | -- | The worker takes the fields of the one constructor of the type.
    Unbox !Binder !Name ![Type] ![(Type, Type)]
  | -- | The worker does not take the parameter. The body uses it only as
    -- the same argument of its own calls in its tails, which call the
    -- worker directly. See 'absentParameters'.
    Absent !Binder

-- | A parameter and the fields that its worker receives.
data Prepared = Prepared !Parameter ![Prepared]

preparedBinder :: Prepared -> Binder
preparedBinder (Prepared (Keep binder) _) = binder
preparedBinder (Prepared (Unbox binder _ _ _) _) = binder
preparedBinder (Prepared (Absent binder) _) = binder

preparedBinders :: Prepared -> [Binder]
preparedBinders (Prepared (Keep binder) _) = [binder]
preparedBinders (Prepared Unbox {} fields) = concatMap preparedBinders fields
preparedBinders (Prepared Absent {} _) = []

-- Preserve the external parameter shape for the shared type builder.
preparedParameter :: Prepared -> (Parameter, [Binder])
preparedParameter prepared@(Prepared parameter _) =
  case parameter of
    Keep _ -> (parameter, [])
    Absent _ -> (parameter, [])
    Unbox binder con arguments _ ->
      (Unbox binder con arguments (fieldTypes prepared), preparedBinders prepared)
  where
    fieldTypes (Prepared Keep {} _) = []
    fieldTypes (Prepared Absent {} _) = []
    fieldTypes (Prepared (Unbox _ _ _ types) children) = concat (zipWith childTypes types children)
    childTypes pair (Prepared Keep {} _) = [pair]
    childTypes _ child = fieldTypes child

-- | How the worker returns the result of the function.
data ResultProduct
  = -- | The one constructor of the result, returned as its fields: the
    -- constructor, its type arguments, the field types and their
    -- representations, and what the worker returns.
    ResultProduct !Name ![Type] ![(Type, Type)] !Returned
  | -- | An unboxed tuple with a product in one or more components, such as
    -- the @(# State# RealWorld, Int #)@ of an @IO Int@ action. The worker
    -- returns a larger unboxed tuple, with the fields of each product in
    -- place of the product. The fields are the tuple constructor, its type
    -- arguments, the components, and the constructor, the type arguments,
    -- and the type of the tuple that the worker returns.
    ResultNested !Name ![Type] ![Component] !Name ![Type] !Type
  | -- | The constructors of the result, returned as an unboxed sum with one
    -- alternative for each constructor: the alternatives, the type
    -- arguments of the sum, and its type.
    ResultSum ![SumAlternative] ![Type] !Type

-- | A constructor that the worker returns as an alternative of an unboxed
-- sum: the constructor of the sum, the constructor with its fields, and
-- the payload.
data SumAlternative = SumAlternative !Name !Shape !Payload

-- | What an alternative of an unboxed sum has for the fields of a
-- constructor.
data Payload
  = -- | The one field itself, with its type. The payload of an alternative
    -- is lazy, as the field is.
    PayloadField !Type
  | -- | An unboxed tuple of the fields, which can be empty: its
    -- constructor and its type arguments.
    PayloadTuple !Name ![Type]

-- | A component of an unboxed tuple result: its type, its
-- representation, and the one constructor of a product that the worker
-- returns as fields, with its type arguments, field types and their
-- representations.
data Component = Component !Type !Type !(Maybe Shape)

-- | A product that the worker returns as its fields: the constructor, its
-- type arguments, and the fields.
data Shape = Shape !Name ![Type] ![FieldShape]

-- | A field of a product that the worker returns: its type, its
-- representation, and the product that the worker returns as its fields
-- in place of the field. See 'nestedFieldTails'.
data FieldShape = FieldShape !Type !Type !(Maybe Shape)

-- | The types and representations of the fields that the worker returns
-- for a product, with the fields of each nested product in its place.
shapeFields :: Shape -> [(Type, Type)]
shapeFields (Shape _ _ fields) = concatMap field fields
  where
    field (FieldShape ty rep nested) = maybe [(ty, rep)] shapeFields nested

-- | What a worker returns in place of a constructor.
data Returned
  = -- | The one field itself.
    ReturnField
  | -- | An unboxed tuple of the fields: its constructor and its type.
    ReturnTuple !Name !Type

type FreshM = State Int

-- | The wrapper and the worker of a value, the number of parameters that
-- the worker takes as fields, and whether the worker returns the fields
-- of its result. 'Nothing' when the value does not have the shape the
-- split needs, a type is not known, or the worker would change nothing.
splitValue :: Boxity -> TypeEnv -> Name -> [Demand] -> ValDecl -> FreshM (Maybe (ValDecl, ValDecl, Int, Bool, Maybe ResultKind))
splitValue takesApart types workerName demands declaration = do
  result <- splitFunction takesApart types (valName declaration) (valType declaration) workerName demands (valBody declaration)
  pure $ case result of
    Nothing -> Nothing
    Just split ->
      let worker =
            ValDecl
              { valVis = Private,
                valName = workerName,
                valType = splitWorkerType split,
                valBody = splitWorker split,
                valInline = valInline declaration
              }
       in Just (declaration {valBody = splitWrapper split, valInline = InlineAlways AlwaysActive}, worker, splitUnboxed split, splitConstructed split, splitResultOnly split)

-- | A result that a worker returns in a changed form while it takes each
-- parameter whole.
data ResultKind
  = -- | A product in a component of an unboxed tuple.
    NestedResult
  | -- | An unboxed sum.
    OnlySum
  deriving (Eq)

-- | A function split in two.
data Split = Split
  { -- | The body of the wrapper, which calls the worker.
    splitWrapper :: !Expr,
    splitWorkerType :: !Type,
    splitWorker :: !Expr,
    -- | Parameters that the worker takes as fields.
    splitUnboxed :: !Int,
    -- | Whether the worker returns the fields of its result.
    splitConstructed :: !Bool,
    -- | What the worker returns, when only the result changes.
    splitResultOnly :: !(Maybe ResultKind),
    -- | The constructed sum that the worker returns.
    splitSumResult :: !(Maybe SumResult)
  }

-- | The lambdas of a function, with the lambdas of a newtype result.
data FunctionShape = FunctionShape
  { shapeTypeBinders :: [Binder],
    -- | The value binders, also those under casts.
    shapeBinders :: [Binder],
    -- | The coercion and the number of lambdas of each cast, the outermost
    -- cast first.
    shapeCastLayers :: [(Coercion, Int)],
    -- | The representations of the arrows of the value binders.
    shapeArrows :: [(Type, Type)],
    shapeResult :: Type,
    shapeBody :: Expr
  }

-- | The shape of a function with the given number of parameters.
--
-- A function whose result is a newtype of a function, such as an IO
-- action, shows the lambdas of that function under a cast, and the demand
-- analysis counts them. The worker takes those parameters too, and the
-- cases of the wrapper stand under them, so the wrapper evaluates nothing
-- before the action runs. A monad transformer over such a newtype, such
-- as @StateT s (ST s')@, gives one cast for each layer.
functionShape :: TypeEnv -> Int -> Type -> Expr -> Maybe FunctionShape
functionShape types count declaredType function = do
  let (tyBinders, outerBinders, outerBody) = splitLambdas function
      env = List.foldl' extendBinder types tyBinders
  declared <- instantiate env declaredType tyBinders
  (outerArrows, outerResult) <- takeArrows env declared (length outerBinders)
  (castLayers, innerBinders, inner, innerArrows, result) <-
    underCasts env (count - length outerBinders) outerBody outerResult
  let valueBinders = outerBinders <> innerBinders
  guard (not (null valueBinders) && length valueBinders == count)
  pure (FunctionShape tyBinders valueBinders castLayers (outerArrows <> innerArrows) result inner)

-- | The layers of casts and lambdas over the body of a function, the
-- outermost layer first, until the lambdas are the given count: the
-- coercion and the count of lambdas of each layer, the binders of all
-- the layers, the body under them, and their arrows and result type.
underCasts :: TypeEnv -> Int -> Expr -> Type -> Maybe ([(Coercion, Int)], [Binder], Expr, [(Type, Type)], Type)
underCasts env count body result
  | count == 0 = Just ([], [], body, [], result)
  | ExCast lambdas coercion <- body,
    (binders@(_ : _), innerBody) <- valueLambdas lambdas,
    length binders <= count = do
      (source, _) <- coercionEndpoints env coercion
      (arrows, innerResult) <- takeArrows env source (length binders)
      (layers, deeperBinders, deepest, deeperArrows, finalResult) <- underCasts env (count - length binders) innerBody innerResult
      Just ((coercion, length binders) : layers, binders <> deeperBinders, deepest, arrows <> deeperArrows, finalResult)
  | otherwise = Nothing

-- | The wrapper and the worker of a function with a name, a declared type,
-- and a body. A recursive call in the body of the worker calls a copy of
-- the wrapper. 'Nothing' when the function does not have the shape the
-- split needs, a type is not known, or the worker would change nothing.
splitFunction :: Boxity -> TypeEnv -> Name -> Type -> Name -> [Demand] -> Expr -> FreshM (Maybe Split)
splitFunction takesApart types self declaredType workerName demands function =
  case plan of
    Nothing -> pure Nothing
    Just (tyBinders, planned, castLayers, arrows, result, resultProduct, inner) -> do
      let joins = tailJoins inner
          resultOnly = case resultProduct of
            Just ResultNested {} | all isKept planned -> Just NestedResult
            Just ResultSum {} | all isKept planned -> Just OnlySum
            _ -> Nothing
          absent = if isJust resultOnly then absentParameters self joins planned inner else Set.empty
          parameters = [if Set.member index absent then Absent (parameterBinder parameter) else parameter | (index, parameter) <- zip [0 ..] planned]
      workerParameters <- zipWithM (workerParameter (List.foldl' extendBinder types tyBinders)) demands parameters
      wrapperBody <- wrapper tyBinders parameters castLayers result resultProduct
      -- When the worker takes each parameter whole and returns the fields
      -- of a product in an unboxed tuple, or an unboxed sum, a recursive
      -- call in a tail calls the worker directly and gives its result
      -- back. A call through the wrapper would build the product again and
      -- take it apart, and the evaluations of its lifted strict fields
      -- would follow the call, so that the call is no longer a tail call.
      let direct = if isJust resultOnly then directTailCalls self workerName (length parameters) absent joins inner else inner
      replaced <- replaceCalls self wrapperBody direct
      let env = List.foldl' extendBinder types tyBinders
          (returnedType, arrows') = case resultProduct of
            Nothing -> (Just result, arrows)
            Just resultShape -> (fst <$> returnedOf env resultShape, maybe arrows (`setLastResultRep` arrows) (snd =<< returnedOf env resultShape))
      inner' <- maybe (pure replaced) (\resultShape -> returnFields result resultShape (snd =<< returnedOf env resultShape) replaced) resultProduct
      case (,) <$> returnedType <*> (workerType env tyBinders (map preparedParameter workerParameters) arrows' =<< returnedType) of
        Nothing -> pure Nothing
        Just (_, ty) ->
          let apart = foldr (takeStrictParameterApart env) inner' workerParameters
              rebox = foldr ExLet apart (concatMap (reboxBindings env) workerParameters)
              body = foldr ExTyLam (foldr ExLam rebox (concatMap preparedBinders workerParameters)) tyBinders
              returnedSum = case resultProduct of
                Just ResultSum {} -> selfSum
                _ -> Nothing
           in pure (Just (Split wrapperBody ty body (length [() | Unbox {} <- parameters]) (isJust resultProduct) resultOnly returnedSum))
  where
    primPackage = tePrimPackage types
    -- The result of a top-level function is known. A local function gets
    -- it here, from the functions in scope and from itself.
    selfSum
      | Just found <- Map.lookup self (boxitySums takesApart) = Just found
      | Set.member self (boxityMatched takesApart) = do
          candidate <- sumCandidate types (length demands) declaredType function
          let inScope name = (\(SumResult nested _) -> nested) <$> Map.lookup name (boxitySums takesApart)
              settle nested = do
                next <- constructedSum (\name -> if name == self then Just nested else inScope name) candidate
                if next == nested then pure nested else settle next
          nested <- settle (Set.fromList (map fst (candidateNested candidate)))
          pure (SumResult nested (candidateResult candidate nested))
      | otherwise = Nothing
    plan = do
      lambdas <- functionShape types (length demands) declaredType function
      let tyBinders = shapeTypeBinders lambdas
          valueBinders = shapeBinders lambdas
          inner = shapeBody lambdas
          result = shapeResult lambdas
          env = List.foldl' extendBinder types tyBinders
      candidates <-
        sequence
          [ case (demand, productConstructor env (binderType binder)) of
              (d, Just (con, arguments, fields))
                | productDemand d,
                  -- A value with a lifted strict field is taken apart only
                  -- where the body never needs it whole: the worker would
                  -- build it again from its fields for each such use. The
                  -- late run applies this to each parameter: its loops
                  -- often have the fields of such a value as parameters.
                  not (boxityAll takesApart || hasStrictLiftedField env con fields) || usedApart (boxityTakes takesApart) self position (binderName binder) inner ->
                    Unbox binder con arguments . zip fields <$> traverse (repOf env) fields
              _ -> Just (Keep binder)
          | (position, binder, demand) <- zip3 [0 ..] valueBinders demands
          ]
      let parameters = limitStrictUnboxing env candidates
      let unboxedNames = Set.fromList [binderName binder | Unbox binder _ _ _ <- parameters]
          joins = tailJoins inner
          -- A join point returns what the worker returns, so its type
          -- gets the representation of the fields.
          retypes shape = Set.null joins || isJust (snd =<< returnedOf env shape)
          resultProduct = mfilter retypes (flatResult <|> nestedResult <|> sumResult)
          flatResult = do
            (con, arguments, fields) <- productConstructor env result
            guard (withinStrictLimit env con fields)
            guard (constructedTails self unboxedNames (boxityConstructed takesApart) joins con inner)
            reps <- traverse (repOf env) fields
            returned <- returnedKind env (zip fields reps)
            pure (ResultProduct con arguments (zip fields reps) returned)
          -- A component of an unboxed tuple result is returned as fields
          -- when each tail gives it as the constructor, an evaluated value,
          -- or an unboxed parameter. The state token of an IO action is
          -- such a tuple, so this also applies under a cast.
          nestedResult = do
            (tupleCon, tupleArguments) <- unboxedTupleType env result
            let size = length tupleArguments `div` 2
                (reps, componentTypes) = splitAt size tupleArguments
                products =
                  [ do
                      (con, arguments, fields) <- productConstructor env ty
                      guard (withinStrictLimit env con fields)
                      guard (nestedTails env self unboxedNames joins tupleCon size position con fields inner)
                      fieldReps <- traverse (repOf env) fields
                      -- A lazy field of the product is returned as its
                      -- fields too, when each tail builds it. See
                      -- 'nestedFieldTails'.
                      let nestedField index fieldType = do
                            (fieldCon, fieldArguments, fieldFields) <- productConstructor env fieldType
                            guard (not (null fieldFields))
                            guard (withinStrictLimit env fieldCon fieldFields)
                            guard (nestedFieldTails env self joins tupleCon size position con (length fields) index fieldCon fieldFields inner)
                            fieldFieldReps <- traverse (repOf env) fieldFields
                            pure (Shape fieldCon fieldArguments [FieldShape fieldFieldType rep Nothing | (fieldFieldType, rep) <- zip fieldFields fieldFieldReps])
                      pure (Shape con arguments [FieldShape fieldType rep (nestedField index fieldType) | (index, fieldType, rep) <- zip3 [0 ..] fields fieldReps])
                  | (position, ty) <- zip [0 ..] componentTypes
                  ]
            guard (any isJust products)
            let components = zipWith3 Component componentTypes reps products
                flat = concat [maybe [(ty, rep)] shapeFields shape | Component ty rep shape <- components]
                count = T.pack (show (length flat))
                -- 'passTypeNames' has the unboxed tuples.
                returnedCon = wiredGhcTypes primPackage ("Tuple" <> count <> "#") SortDataConstructor
                returnedTyCon = wiredGhcTypes primPackage ("Tuple" <> count <> "#") SortTypeConstructor
                returnedArguments = map snd flat <> map fst flat
            _ <- lookupHeaderType env returnedCon
            _ <- lookupHeaderType env returnedTyCon
            pure (ResultNested tupleCon tupleArguments components returnedCon returnedArguments (List.foldl' TyApp (TyCon returnedTyCon) returnedArguments))
          -- Each constructor becomes an alternative of an unboxed sum. See
          -- 'constructedSum'.
          sumResult = (\(SumResult _ shaped) -> shaped) <$> selfSum
      guard (not (Set.null unboxedNames) || isJust resultProduct)
      pure (tyBinders, parameters, shapeCastLayers lambdas, shapeArrows lambdas, result, resultProduct, inner)
    -- One unlifted field is returned as it is. More fields are returned in
    -- an unboxed tuple of that size.
    returnedKind env fields =
      case fields of
        -- A lifted field is not returned as it is: the wrapper evaluates
        -- what the worker returns, and the field of a lazy constructor
        -- must stay unevaluated.
        [(ty, _)]
          | isLiftedType env ty -> Nothing
          | otherwise -> Just ReturnField
        _ -> do
          let size = T.pack (show (length fields))
              -- 'passTypeNames' has the unboxed tuples.
              tupleCon = wiredGhcTypes primPackage ("Tuple" <> size <> "#") SortDataConstructor
              tupleType = wiredGhcTypes primPackage ("Tuple" <> size <> "#") SortTypeConstructor
          _ <- lookupHeaderType env tupleCon
          _ <- lookupHeaderType env tupleType
          pure (ReturnTuple tupleCon (List.foldl' TyApp (TyCon tupleType) (map snd fields <> map fst fields)))
    -- The type the worker returns and its representation.
    returnedOf env (ResultProduct _ _ fields returned) =
      case (returned, fields) of
        (ReturnField, [(ty, rep)]) -> Just (ty, Just rep)
        (ReturnTuple _ ty, _) -> Just (ty, repOf env ty)
        _ -> Nothing
    returnedOf env (ResultNested _ _ _ _ _ ty) = Just (ty, repOf env ty)
    returnedOf env (ResultSum _ _ ty) = Just (ty, repOf env ty)
    productDemand (Strict Product) = True
    productDemand (Strict ProductFields {}) = True
    productDemand _ = False
    -- A constructor with a lifted strict field is returned as its fields
    -- only when they are few. See 'maxStrictWorkerArguments'.
    withinStrictLimit env con fields = not (hasStrictLiftedField env con fields) || length fields <= maxStrictWorkerArguments
    -- A parameter of a constructor with a lifted strict field is taken
    -- apart only while the worker keeps few parameters, as GHC does. The
    -- last such parameters stay whole first.
    limitStrictUnboxing env candidates = go (reverse candidates) (sum (map width candidates)) []
      where
        go [] _ kept = kept
        go (parameter : rest) total kept = case parameter of
          Unbox binder con _ fields
            | total > maxStrictWorkerArguments,
              hasStrictLiftedField env con (map fst fields) ->
                go rest (total - length fields + 1) (Keep binder : kept)
          _ -> go rest total (parameter : kept)
        width parameter = case parameter of
          Unbox _ _ _ fields -> length fields
          _ -> 1
    -- Fields with a product demand receive their own worker parameters.
    workerParameter env demand parameter = case parameter of
      Keep _ -> pure (Prepared parameter [])
      Absent _ -> pure (Prepared parameter [])
      Unbox binder parentCon _ fields -> do
        binders <- traverse (\(ty, _) -> (`Binder` ty) <$> fresh (nameText (binderName binder))) fields
        -- The fields of a constructor with a lifted strict field stay
        -- whole. Such a value often goes on to other functions as it is,
        -- and the worker would then build each field again too.
        let demands'
              | hasStrictLiftedField env parentCon (map fst fields) = repeat Lazy
              | otherwise = case demand of
                  Strict (ProductFields ds) -> ds <> repeat Lazy
                  _ -> repeat Lazy
        children <-
          sequence
            [ case productConstructor env (binderType field) of
                Just (con, arguments, tys)
                  | productDemand d,
                    Just reps <- traverse (repOf env) tys ->
                      workerParameter env d (Unbox field con arguments (zip tys reps))
                _ -> pure (Prepared (Keep field) [])
            | (field, d) <- zip binders demands'
            ]
        pure (Prepared parameter children)
    -- The body takes a parameter of a constructor with a lifted strict
    -- field apart with the fields of the worker, and does not evaluate
    -- the parameter. A value that the worker builds again must evaluate
    -- those fields, and the simplifier would move those evaluations to
    -- the front of the body, where the body only needed the fields.
    takeStrictParameterApart env (Prepared (Unbox binder con _ fields) children) body
      | hasStrictLiftedField env con (map fst fields) =
          let names = map (binderName . preparedBinder) children
              strict = MonoidMap.get con (teConStrictFields env)
              -- The fields that hold a value: the constructor evaluated
              -- each lifted strict field when it was built. The body does
              -- not say so where it builds a constructor from such a
              -- field again, so the worker evaluates each field that a
              -- construction takes as a lifted strict field one time, at
              -- its front. See 'buildProduct'.
              values =
                Set.fromList
                  [ name
                  | (position, (ty, _), name) <- zip3 [0 ..] fields names,
                    position `IntSet.member` strict,
                    isLiftedType env ty
                  ]
              apart = takeApart (binderName binder) con names body
           in foldr evaluateFirst apart (Set.toList (strictFieldUses env values apart))
    takeStrictParameterApart _ _ body = body
    evaluateFirst name inner = ExCase (ExVar name) Nothing (Alt AltDefault [] [] inner NE.:| [])
    -- The binders that the wrapper takes for a field, the field built
    -- again from them, and the binders of the lifted strict fields of
    -- each nested product, which the wrapper evaluates first.
    rebuildField env (FieldShape ty _ nested) =
      case nested of
        Nothing -> (\binder -> ([binder], ExVar (binderName binder), [])) . (`Binder` ty) <$> fresh "field"
        Just (Shape con arguments fields) -> do
          binders <- traverse (\(FieldShape fieldType _ _) -> (`Binder` fieldType) <$> fresh "field") fields
          let strict = MonoidMap.get con (teConStrictFields env)
              evaluated =
                [ binderName binder
                | (position, binder) <- zip [0 :: Int ..] binders,
                  position `IntSet.member` strict,
                  isLiftedType env (binderType binder)
                ]
          pure (binders, construct con arguments (map (ExVar . binderName) binders), evaluated)
    reboxBindings _ (Prepared (Keep _) _) = []
    reboxBindings _ (Prepared (Absent _) _) = []
    reboxBindings env (Prepared (Unbox binder con arguments _) fields) =
      concatMap (reboxBindings env) fields <> [Bind binder (buildProduct env con arguments [(binderType field, ExVar (binderName field)) | field <- map preparedBinder fields])]
    unpackParameter _ _ (Prepared (Keep _) _) inner = inner
    unpackParameter _ _ (Prepared (Absent _) _) inner = inner
    unpackParameter result named (Prepared (Unbox binder con _ _) fields) inner =
      caseFromList
        (ExVar (binderName binder))
        named
        result
        [Alt (AltData con) [] (map preparedBinder fields) (foldr (unpackParameter result Nothing) inner fields)]
    construct con arguments =
      List.foldl' ExApp (List.foldl' ExTyApp (ExVar con) arguments)
    -- What the worker returns for the fields. A result with one field
    -- gives one value, so the last case does not happen.
    returnedValue con arguments fields returned values =
      case (returned, values) of
        (ReturnTuple tupleCon _, _) -> construct tupleCon (map snd fields <> map fst fields) values
        (ReturnField, [value]) -> value
        (ReturnField, _) -> construct con arguments values
    -- Each tail of the worker returns the fields of the constructor. A
    -- tail that is the constructor gives its arguments. Another tail is
    -- taken apart by a case.
    returnFields result resultShape returnedRep =
      case resultShape of
        ResultProduct con arguments fields returned -> \body -> returnProduct result con arguments fields returned returnedRep (tailJoins body) body
        ResultNested tupleCon _ components returnedCon returnedArguments returnedType -> \body -> returnNested tupleCon components returnedCon returnedArguments returnedType returnedRep (tailJoins body) body
        ResultSum alternatives sumArguments returnedType -> \body -> returnSum result alternatives sumArguments returnedType returnedRep (tailJoins body) body
    returnSum result alternatives sumArguments returnedType returnedRep joins = go
      where
        go expr =
          case expr of
            _
              | (ExVar head', _) <- collectSpine expr,
                head' == workerName || Set.member head' joins ->
                  pure expr
            ExAbsurd scrutinee _ -> pure (ExAbsurd scrutinee returnedType)
            ExCase scrutinee binder (NE.toList -> branches) -> caseFromList scrutinee binder returnedType <$> traverse (\branch -> (\rhs -> branch {altRhs = rhs}) <$> go (altRhs branch)) branches
            ExLet bind body
              | Just joined <- joinWith go returnedRep returnedType joins bind -> ExLet <$> joined <*> go body
            ExLet bind body -> ExLet bind <$> go body
            ExRec binds body -> ExRec binds <$> go body
            _
              | (ExVar head', spine) <- collectSpine expr,
                found : _ <- [alternative | alternative@(SumAlternative _ (Shape con _ _) _) <- alternatives, con == head'] ->
                  alternativeValue found (rights spine)
              | otherwise -> do
                  caseBinder <- (`Binder` result) <$> fresh "result"
                  caseFromList expr (Just caseBinder) returnedType <$> traverse takeAlternative alternatives
        takeAlternative alternative@(SumAlternative _ (Shape con _ fields) _) = do
          binders <- traverse (\(FieldShape ty _ _) -> (`Binder` ty) <$> fresh "field") fields
          Alt (AltData con) [] binders <$> alternativeValue alternative (map (ExVar . binderName) binders)
        alternativeValue (SumAlternative sumCon (Shape _ _ fields) payload) values = do
          (wrap, flat) <- takeFields returnedType fields values
          pure . wrap . construct sumCon sumArguments $ case (payload, flat) of
            (PayloadTuple tupleCon arguments, _) -> [construct tupleCon arguments flat]
            (PayloadField _, _) -> flat
    returnProduct result con arguments fields returned returnedRep joins = go
      where
        returnedType = case (returned, fields) of
          (ReturnTuple _ ty, _) -> ty
          (ReturnField, (ty, _) : _) -> ty
          (ReturnField, []) -> result
        go expr =
          case expr of
            ExAbsurd scrutinee _ -> pure (ExAbsurd scrutinee returnedType)
            ExCase scrutinee binder (NE.toList -> alternatives) -> caseFromList scrutinee binder returnedType <$> traverse (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (altRhs alternative)) alternatives
            -- A join point returns the fields too, and its calls stay.
            ExLet bind body
              | Just joined <- joinWith go returnedRep returnedType joins bind -> ExLet <$> joined <*> go body
            ExLet bind body -> ExLet bind <$> go body
            ExRec binds body -> ExRec binds <$> go body
            _
              | (ExVar head', _) <- collectSpine expr,
                Set.member head' joins ->
                  pure expr
              | (ExVar head', spine) <- collectSpine expr,
                head' == con,
                length (rights spine) == length fields ->
                  pure (returnedValue con arguments fields returned (rights spine))
              | otherwise -> do
                  binders <- traverse (\(ty, _) -> (`Binder` ty) <$> fresh "field") fields
                  caseBinder <- (`Binder` result) <$> fresh "result"
                  pure (caseFromList expr (Just caseBinder) returnedType [Alt (AltData con) [] binders (returnedValue con arguments fields returned (map (ExVar . binderName) binders))])
    -- Each tail of the worker returns the larger tuple. A tail that is the
    -- tuple gives its components, with the fields of each product in place
    -- of the product: the arguments of the constructor, or the binders of
    -- a case on an evaluated value. Another tail, such as a recursive
    -- call, is taken apart by a case.
    returnNested tupleCon components returnedCon returnedArguments returnedType returnedRep joins = go
      where
        go expr =
          case expr of
            _
              | (ExVar head', _) <- collectSpine expr,
                head' == workerName ->
                  pure expr
            ExAbsurd scrutinee _ -> pure (ExAbsurd scrutinee returnedType)
            ExCase scrutinee binder (NE.toList -> alternatives) -> caseFromList scrutinee binder returnedType <$> traverse (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (altRhs alternative)) alternatives
            ExLet bind body
              | Just joined <- joinWith go returnedRep returnedType joins bind -> ExLet <$> joined <*> go body
            ExLet bind body -> ExLet bind <$> go body
            ExRec binds body -> ExRec binds <$> go body
            _
              | (ExVar head', _) <- collectSpine expr,
                Set.member head' joins ->
                  pure expr
              | (ExVar head', spine) <- collectSpine expr,
                head' == tupleCon,
                length (rights spine) == length components ->
                  flatten (rights spine)
              | otherwise -> do
                  binders <- traverse (\(Component ty _ _) -> (`Binder` ty) <$> fresh "component") components
                  inner <- flatten (map (ExVar . binderName) binders)
                  pure (caseFromList expr Nothing returnedType [Alt (AltData tupleCon) [] binders inner])
        flatten values = do
          pieces <- zipWithM piece components values
          pure (foldr (\(wrap, _) inner -> wrap inner) (construct returnedCon returnedArguments (concatMap snd pieces)) pieces)
        piece (Component _ _ shape) value = maybe (pure (id, [value])) (\taken -> takeShape returnedType taken value) shape
    -- The fields of a product: the arguments of the constructor, or
    -- the binders of a case on the value. A nested product in a field
    -- is taken apart in the same way.
    takeShape returnedType (Shape con _ fields) value
      | (ExVar head', spine) <- collectSpine value,
        head' == con,
        length (rights spine) == length fields =
          takeFields returnedType fields (rights spine)
      | otherwise = do
          binders <- traverse (\(FieldShape ty _ _) -> (`Binder` ty) <$> fresh "field") fields
          (wrap, values) <- takeFields returnedType fields (map (ExVar . binderName) binders)
          pure (\inner -> caseFromList value Nothing returnedType [Alt (AltData con) [] binders (wrap inner)], values)
    takeFields returnedType fields values = do
      results <- zipWithM (\(FieldShape _ _ nested) value -> maybe (pure (id, [value])) (\shape -> takeShape returnedType shape value) nested) fields values
      pure (foldr ((.) . fst) id results, concatMap snd results)
    -- The wrapper takes each unboxed parameter apart, calls the worker with
    -- the fields, and builds the result from what the worker returns. The
    -- parameters under a cast stay under it, with the cases inside them.
    wrapper tyBinders parameters castLayers result resultProduct = do
      let wrapperEnv = List.foldl' extendBinder types tyBinders
      unpacked <- zipWithM (workerParameter wrapperEnv) demands parameters
      scrutinees <- traverse (\(Prepared parameter _) -> case parameter of Unbox binder _ _ _ -> Just . (`Binder` binderType binder) <$> fresh "wrapped"; _ -> pure Nothing) unpacked
      let call =
            List.foldl'
              ExApp
              (List.foldl' ExTyApp (ExVar workerName) [TyVar (binderName binder) | binder <- tyBinders])
              (map (ExVar . binderName) (concatMap preparedBinders unpacked))
      rebuilt <- case resultProduct of
        Nothing -> pure call
        Just (ResultProduct con arguments fields returned) ->
          case (returned, fields) of
            (ReturnField, [(ty, _)]) -> do
              binder <- (`Binder` ty) <$> fresh "field"
              pure (caseFromList call (Just binder) result [Alt AltDefault [] [] (construct con arguments [ExVar (binderName binder)])])
            (ReturnTuple tupleCon tupleType, _) -> do
              binders <- traverse (\(ty, _) -> (`Binder` ty) <$> fresh "field") fields
              caseBinder <- (`Binder` tupleType) <$> fresh "returned"
              pure (caseFromList call (Just caseBinder) result [Alt (AltData tupleCon) [] binders (buildProduct wrapperEnv con arguments [(binderType binder, ExVar (binderName binder)) | binder <- binders])])
            _ -> pure call
        -- The wrapper builds each product of the tuple again from its
        -- fields, in a lazy component of the tuple that it returns.
        --
        -- A nested product is in a lazy field too. The wrapper evaluates
        -- its lifted strict fields first, outside the tuple, and builds it
        -- with the plain constructor. Each such field is a value already:
        -- the worker returns it from a product that each tail built, and a
        -- strict field holds an evaluated value. A nested product thus
        -- costs no thunk.
        Just (ResultNested tupleCon tupleArguments components returnedCon _ _) -> do
          pieces <-
            traverse
              ( \(Component ty _ shape) -> case shape of
                  Nothing -> (\binder -> ([binder], ExVar (binderName binder), [])) . (`Binder` ty) <$> fresh "component"
                  Just (Shape con arguments fields) -> do
                    parts <- traverse (rebuildField wrapperEnv) fields
                    let (binders, values, evaluated) = unzip3 parts
                    pure (concat binders, buildProduct wrapperEnv con arguments (zip [fieldType | FieldShape fieldType _ _ <- fields] values), concat evaluated)
              )
              components
          let (binders, values, evaluated) = unzip3 pieces
          pure (caseFromList call Nothing result [Alt (AltData returnedCon) [] (concat binders) (foldr evaluateFirst (construct tupleCon tupleArguments values) (concat evaluated))])
        -- The wrapper builds the constructor of each alternative from the
        -- payload. The case has a binder, so that the simplifier knows the
        -- type of the sum when each alternative gives its value back.
        Just (ResultSum alternatives _ sumType) -> do
          caseBinder <- (`Binder` sumType) <$> fresh "returned"
          caseFromList call (Just caseBinder) result
            <$> traverse
              ( \alternative@(SumAlternative sumCon (Shape con arguments fields) payload) -> do
                  parts <- traverse (rebuildField wrapperEnv) fields
                  let (binders, values, evaluated) = unzip3 parts
                      rebuiltValue = foldr evaluateFirst (buildProduct wrapperEnv con arguments (zip [ty | FieldShape ty _ _ <- fields] values)) (concat evaluated)
                  case payload of
                    PayloadField _ -> pure (Alt (AltData sumCon) [] (concat binders) rebuiltValue)
                    PayloadTuple tupleCon _ -> do
                      payloadBinder <- (`Binder` payloadType alternative) <$> fresh "payload"
                      let taken
                            | null (concat binders) = rebuiltValue
                            | otherwise = caseFromList (ExVar (binderName payloadBinder)) Nothing result [Alt (AltData tupleCon) [] (concat binders) rebuiltValue]
                      pure (Alt (AltData sumCon) [] [payloadBinder] taken)
              )
              alternatives
      let cases = foldr (\(parameter, named) -> unpackParameter result named parameter) rebuilt (zip unpacked scrutinees)
          original = map preparedBinder unpacked
          layered = foldr (\(coercion, count) inside binders -> let (here, rest) = splitAt count binders in ExCast (foldr ExLam (inside rest) here) coercion) (const cases) castLayers
          innerCount = sum (map snd castLayers)
          (outer, inner) = splitAt (length original - innerCount) original
          lambdas = foldr ExLam (layered inner) outer
      pure (foldr ExTyLam lambdas tyBinders)
    fresh text = state (\supply -> (Name text SortValue (OriginLocal (Unique supply)), supply + 1))

-- | Whether every tail of a body is the constructor, a call of the
-- function itself, or an unboxed parameter, and at least one tail is not
-- a call. The worker then returns fields that it has in hand: an unboxed
-- parameter is a constructor that the worker builds from its fields, and
-- a recursive call returns the fields from the worker. The binder of a
-- case on an unboxed parameter is the same value, so a tail that is that
-- binder counts as the parameter. A bang pattern and the @Strict@
-- extension give such binders.
--
-- A tail can also be the binder of a case whose alternative is the
-- constructor, because the worker has the fields in hand there, or a
-- call of a local function that returns a constructed product, because
-- that function splits too and its wrapper gives the constructor. A call
-- can give its last arguments under the cast of a newtype.
constructedTails :: Name -> Set Name -> Set Name -> Set Name -> Name -> Expr -> Bool
constructedTails self unboxed constructedLocals joins con body = all acceptable leaves && any constructed leaves
  where
    leaves = tails unboxed body
    tails aliases expr =
      case expr of
        ExCase scrutinee binder (NE.toList -> alternatives) ->
          let inner
                | isAlias aliases scrutinee = foldl' (\current named -> Set.insert (binderName named) current) aliases binder
                | otherwise = aliases
              byAlternative alternative
                | AltData altCon' <- altCon alternative,
                  altCon' == con =
                    foldl' (\current named -> Set.insert (binderName named) current) inner binder
                | otherwise = inner
           in concatMap (\alternative -> tails (byAlternative alternative) (altRhs alternative)) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> tails aliases (snd (valueLambdas rhs)) <> tails aliases inner
        ExLet _ inner -> tails aliases inner
        ExRec _ inner -> tails aliases inner
        _ -> [(aliases, expr)]
    isAlias aliases expr =
      case expr of
        ExVar name -> Set.member name aliases
        _ -> False
    constructed (aliases, leaf) =
      case fst (collectSpine leaf) of
        ExVar name -> name == con || Set.member name aliases
        _ -> False
    acceptable (aliases, leaf) =
      case fst (collectSpine leaf) of
        ExVar name -> name == con || name == self || Set.member name aliases || Set.member name joins || Set.member name constructedLocals
        _ -> case fst (castedSpine leaf) of
          ExVar name -> name == self || Set.member name constructedLocals
          _ -> False

-- | The join points of a body: the lets of a lambda whose every use is a
-- saturated call in a tail of the body or of another join point. A tail
-- of a join point is a tail of the body, so the split of a constructed
-- result also returns the fields from the join point, and a call of the
-- join point stays a tail. The case of a case makes such join points,
-- and without them a function that returns through one has no
-- constructed result.
--
-- The set starts with every let of a lambda in a tail, and loses each
-- let that has a use that is not such a call, until no let goes. A let
-- that goes takes the tails of its body with it, so a use there no longer
-- counts as a call.
tailJoins :: Expr -> Set Name
tailJoins body = fixpoint (Set.fromList (tailLambdas body))
  where
    fixpoint current =
      let calls = Map.fromListWith (+) [(name, 1 :: Int) | (arities, leaf) <- tailLeaves current Map.empty body, Just name <- [joinCall arities leaf]]
          kept = Set.filter (\name -> Map.lookup name calls == Just (nameOccurrences name body)) current
       in if kept == current then current else fixpoint kept
    joinCall arities leaf =
      case collectSpine leaf of
        (ExVar name, spine)
          | Just arity <- Map.lookup name arities,
            all isRight spine,
            length spine == arity ->
              Just name
        _ -> Nothing
    -- The lets of a lambda in the tails.
    tailLambdas expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (tailLambdas . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Just _ <- joinArity binder rhs -> binderName binder : tailLambdas (snd (valueLambdas rhs)) <> tailLambdas inner
        ExLet _ inner -> tailLambdas inner
        ExRec _ inner -> tailLambdas inner
        _ -> []
    -- The number of lambdas of a let that can be a join point. A let whose
    -- type does not show the arrows cannot get a new result.
    joinArity binder rhs =
      case valueLambdas rhs of
        (parameters@(_ : _), _) | arrowCount (binderType binder) >= length parameters -> Just (length parameters)
        _ -> Nothing
    -- The tails, each with the number of lambdas of the joins in its scope.
    -- Two joins in different branches can have the same name, so a table
    -- for the whole body would mix them.
    tailLeaves current arities expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (tailLeaves current arities . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member name current -> tailLeaves current arities (snd (valueLambdas rhs)) <> tailLeaves current bound inner
          | otherwise -> tailLeaves current bound inner
          where
            name = binderName binder
            bound = Map.alter (const (joinArity binder rhs)) name arities
        ExRec _ inner -> tailLeaves current arities inner
        _ -> [(arities, expr)]
    arrowCount ty =
      case ty of
        TyFun _ _ _ result -> 1 + arrowCount result
        _ -> 0 :: Int

-- | A join point whose tails a walk rewrites, with the result type and
-- representation of the worker in its type. 'Nothing' for another let.
joinWith :: (Expr -> FreshM Expr) -> Maybe Type -> Type -> Set Name -> Bind -> Maybe (FreshM Bind)
joinWith walk returnedRep returnedType joins (Bind binder rhs) = do
  guard (Set.member (binderName binder) joins)
  let (parameters, joinBody) = valueLambdas rhs
  rep <- returnedRep
  ty <- retypeResult (length parameters) rep returnedType (binderType binder)
  pure (Bind binder {binderType = ty} . (\body -> foldr ExLam body parameters) <$> walk joinBody)

-- | The number of occurrences of a name in an expression. An occurrence
-- of a coercion variable in a coercion counts too, so that a parameter
-- that only a coercion uses is not absent.
nameOccurrences :: Name -> Expr -> Int
nameOccurrences name = go
  where
    go expr =
      case expr of
        ExVar var -> if var == name then 1 else 0
        ExLit {} -> 0
        ExApp function argument -> go function + go argument
        ExTyApp function _ -> go function
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) + go inner
        ExRec binds inner -> sum (map (go . bindRhs) binds) + go inner
        ExCase scrutinee _ alternatives -> go scrutinee + sum (fmap (go . altRhs) alternatives)
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast inner coercion -> go inner + inCoercion coercion
        ExCoercion coercion -> inCoercion coercion
        ExForeignCall _ _ arguments -> sum (map go arguments)
    inCoercion coercion = length (filter (== name) (coercionVariables coercion))

-- | A function type with the result after a number of arrows replaced,
-- and the result representation of the last of those arrows.
retypeResult :: Int -> Type -> Type -> Type -> Maybe Type
retypeResult count rep result ty =
  case ty of
    TyFun argumentRep resultRep argument inner
      | count == 1 -> Just (TyFun argumentRep rep argument result)
      | count > 1 -> TyFun argumentRep resultRep argument <$> retypeResult (count - 1) rep result inner
    _ -> Nothing

-- | Whether every tail of a body that returns an unboxed tuple gives the
-- component at a position as the one constructor of a product, and at
-- least one tail builds that constructor there. A tail can also be a call
-- of the function itself, an absurd case, or a tuple whose component is
-- an evaluated value. An unboxed parameter counts as the constructor,
-- because the worker builds it from its fields. A variable that a let
-- binds to the constructor counts as the constructor.
--
-- The component of a tuple is lazy, but the worker returns the fields of
-- the product, so it evaluates them. An unlifted field must therefore be
-- a value or a primitive call that is safe to run early. A case binder is
-- an evaluated value, because the case evaluates its scrutinee.
nestedTails :: TypeEnv -> Name -> Set Name -> Set Name -> Name -> Int -> Int -> Name -> [Type] -> Expr -> Bool
nestedTails env self unboxed joins tupleCon size position con fields body = all acceptable leaves && any given leaves
  where
    leaves = tupleLeaves joins body
    -- A tail that gives the component, and is not a recursive call.
    given (evaluated, lets, leaf) =
      case tupleComponent tupleCon size position leaf of
        Just (ExVar name) | Set.member name evaluated || Set.member name unboxed -> True
        _ -> constructed lets leaf
    constructed lets leaf =
      case tupleComponent tupleCon size position leaf of
        Just (ExVar name) | Set.member name unboxed -> True
        Just value
          | Just values <- constructorArguments lets con (length fields) value ->
              and (zipWith safeField fields values)
        _ -> False
    safeField ty value = isLiftedType env ty || isTrivial value || isJust (safePrimitiveCall env value)
    acceptable (evaluated, lets, leaf) =
      case leaf of
        ExAbsurd {} -> True
        _
          -- A recursive call of an action is the call under a cast,
          -- applied to the state token.
          | (ExVar head', _) <- castedSpine leaf, head' == self -> True
          | (ExVar head', _) <- collectSpine leaf, Set.member head' joins -> True
          | constructed lets leaf -> True
          | Just (ExVar name) <- tupleComponent tupleCon size position leaf -> Set.member name evaluated
          | otherwise -> False

-- | Whether every tail of a body that returns an unboxed tuple builds the
-- field at an index of the product in a component as the one constructor
-- of another product. The worker can then return the fields of that
-- product too, as 'nestedTails' describes for the component. A tail can
-- also be a call of the function itself, an absurd case, or a call of a
-- join point, whose own tails are tails of the body.
--
-- The field is lazy, so the worker must not evaluate anything for it that
-- the tail left for later. Thus each tail must build the field, as a
-- constructor application or a variable that a let binds to one. An
-- evaluated component is not enough, because its field can be a thunk.
-- An unlifted field of the inner product must be a value or a primitive
-- call that is safe to run early.
--
-- The @StateT s (ST s')@ action of a parser returns @(# s', (a, s) #)@.
-- Each tail builds the pair and the state, so the worker returns the
-- fields of the state, and a loop that the caller runs over the state
-- gets the state as a constructor.
nestedFieldTails :: TypeEnv -> Name -> Set Name -> Name -> Int -> Int -> Name -> Int -> Int -> Name -> [Type] -> Expr -> Bool
nestedFieldTails env self joins tupleCon size position con fieldCount index fieldCon fieldFields body = all acceptable (tupleLeaves joins body)
  where
    acceptable (_, lets, leaf) =
      case leaf of
        ExAbsurd {} -> True
        _
          | (ExVar head', _) <- castedSpine leaf, head' == self -> True
          | (ExVar head', _) <- collectSpine leaf, Set.member head' joins -> True
          | Just value <- tupleComponent tupleCon size position leaf,
            Just values <- constructorArguments lets con fieldCount value,
            field : _ <- drop index values,
            Just inner <- constructorArguments lets fieldCon (length fieldFields) field ->
              and (zipWith safeField fieldFields inner)
          | otherwise -> False
    safeField ty value = isLiftedType env ty || isTrivial value || isJust (safePrimitiveCall env value)

-- | The tails of a body that returns an unboxed tuple, each with the case
-- binders and the lets in scope. The tails of a join point are tails of
-- the body.
tupleLeaves :: Set Name -> Expr -> [(Set Name, Map.Map Name Expr, Expr)]
tupleLeaves joins = go Set.empty Map.empty
  where
    go evaluated lets expr =
      case expr of
        ExCase _ binder (NE.toList -> alternatives) -> concatMap (go (foldr (Set.insert . binderName) evaluated binder) lets . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> go evaluated lets (snd (valueLambdas rhs)) <> go evaluated lets inner
        ExLet (Bind binder rhs) inner -> go evaluated (Map.insert (binderName binder) rhs lets) inner
        ExRec _ inner -> go evaluated lets inner
        _ -> [(evaluated, lets, expr)]

-- | The component at a position of a tail that is the tuple.
tupleComponent :: Name -> Int -> Int -> Expr -> Maybe Expr
tupleComponent tupleCon size position leaf =
  case collectSpine leaf of
    (ExVar head', spine)
      | head' == tupleCon,
        values <- rights spine,
        length values == size ->
          Just (values !! position)
    _ -> Nothing

-- | The value arguments of a value that is the constructor, directly or
-- through variables that lets bind.
constructorArguments :: Map.Map Name Expr -> Name -> Int -> Expr -> Maybe [Expr]
constructorArguments lets con count value =
  case collectSpine (resolveLet lets value) of
    (ExVar head', spine)
      | head' == con,
        values <- rights spine,
        length values == count ->
          Just values
    _ -> Nothing

-- | A variable that a let binds, replaced with its right-hand side, again
-- while the result is such a variable.
resolveLet :: Map.Map Name Expr -> Expr -> Expr
resolveLet lets = go (Map.size lets)
  where
    go budget value =
      case value of
        ExVar name
          | budget > 0,
            Just rhs <- Map.lookup name lets ->
              go (budget - 1) rhs
        _ -> value

-- | The constructor and the type arguments of an unboxed tuple type.
unboxedTupleType :: TypeEnv -> Type -> Maybe (Name, [Type])
unboxedTupleType env ty = do
  (tyCon, arguments) <- splitTypeApplication (reduceType env ty)
  [con] <- Map.lookup tyCon (teDataCons env)
  guard (Map.lookup con (teConRepresentations env) == Just UnboxedTupleConstructor)
  guard (even (length arguments))
  pure (con, arguments)

-- | The arrows with the result representation of the last one replaced.
setLastResultRep :: Type -> [(Type, Type)] -> [(Type, Type)]
setLastResultRep rep arrows =
  case reverse arrows of
    (argumentRep, _) : earlier -> reverse ((argumentRep, rep) : earlier)
    [] -> arrows

-- | The leading type lambdas of a function, the value lambdas after them,
-- and the body.
splitLambdas :: Expr -> ([Binder], [Binder], Expr)
splitLambdas expr =
  case expr of
    ExTyLam binder body -> let (tys, values, inner) = splitLambdas body in (binder : tys, values, inner)
    _ -> let (values, inner) = valueLambdas expr in ([], values, inner)

-- | The leading value lambdas of an expression, and the body.
valueLambdas :: Expr -> ([Binder], Expr)
valueLambdas current =
  case current of
    ExLam binder body -> let (values, inner) = valueLambdas body in (binder : values, inner)
    _ -> ([], current)

-- | A declared type with its quantified variables named as the type
-- lambdas name them.
instantiate :: TypeEnv -> Type -> [Binder] -> Maybe Type
instantiate env ty binders =
  case binders of
    [] -> Just ty
    binder : rest -> do
      (quantified, body) <- viewForAll env ty
      instantiate env (substType (binderName quantified) (TyVar (binderName binder)) body) rest

-- | The representations of the first arrows of a type, and the type after
-- them.
takeArrows :: TypeEnv -> Type -> Int -> Maybe ([(Type, Type)], Type)
takeArrows env ty count
  | count <= 0 = Just ([], ty)
  | otherwise = do
      (argumentRep, resultRep, _, result) <- viewFun env ty
      (arrows, final) <- takeArrows env result (count - 1)
      pure ((argumentRep, resultRep) : arrows, final)

-- | The type of the worker: the type of the function with each unboxed
-- parameter replaced by the types of its fields.
workerType :: TypeEnv -> [Binder] -> [(Parameter, [Binder])] -> [(Type, Type)] -> Type -> Maybe Type
workerType env tyBinders parameters arrows result = do
  body <- go (zip parameters arrows)
  pure (foldr TyForAll body tyBinders)
  where
    go items =
      case items of
        [] -> Just result
        ((parameter, _), (argumentRep, resultRep)) : rest -> do
          inner <- go rest
          case parameter of
            Keep binder -> Just (TyFun argumentRep resultRep (binderType binder) inner)
            Unbox _ _ _ fields -> fieldArrows fields resultRep inner
            -- An absent parameter is never the last one, so the arrow
            -- before it returns a function, as the arrow after it does.
            Absent _ -> Just inner
    -- The last field arrow returns what the original arrow returned. An
    -- earlier field arrow returns a function, whose representation the
    -- type environment gives.
    fieldArrows fields finalRep inner =
      case reverse fields of
        [] -> Nothing
        (lastType, lastRep) : earlier ->
          List.foldl'
            ( \acc (fieldType, fieldRep) -> do
                function <- acc
                functionRep <- repOf env function
                pure (TyFun fieldRep functionRep fieldType function)
            )
            (Just (TyFun lastRep finalRep lastType inner))
            earlier

-- | Replace each occurrence of a value with a fresh copy of an expression.
replaceCalls :: Name -> Expr -> Expr -> FreshM Expr
replaceCalls name replacement = replaceCallsOf (Map.singleton name replacement)

-- | Replace each occurrence of each given value with a fresh copy of its
-- expression.
replaceCallsOf :: Map Name Expr -> Expr -> FreshM Expr
replaceCallsOf replacements = go
  where
    go expr =
      case expr of
        ExVar var
          | Just replacement <- Map.lookup var replacements -> state (`freshenExprFrom` replacement)
          | otherwise -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
        ExApp function argument -> ExApp <$> go function <*> go argument
        ExTyApp function ty -> (`ExTyApp` ty) <$> go function
        ExLam binder body -> ExLam binder <$> go body
        ExTyLam binder body -> ExTyLam binder <$> go body
        ExLet bind body -> ExLet <$> goBind bind <*> go body
        ExRec binds body -> ExRec <$> traverse goBind binds <*> go body
        ExCase scrutinee binder alternatives -> ExCase <$> go scrutinee <*> pure binder <*> traverse (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (altRhs alternative)) alternatives
        ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go body
        ExForeignCall call tys arguments -> ExForeignCall call tys <$> traverse go arguments
    goBind bind = (\rhs -> bind {bindRhs = rhs}) <$> go (bindRhs bind)
