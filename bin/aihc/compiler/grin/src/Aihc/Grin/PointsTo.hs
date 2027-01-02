{-# LANGUAGE LambdaCase #-}

-- | Heap points-to analysis of a whole GRIN program, and the rewrites that
-- its result permits.
--
-- The analysis finds, for each pointer variable, the set of heap locations
-- that the variable can point at. A location is a place in the program that
-- makes a heap node: a @store@, a binding of a @store-rec@, an @apply@ that
-- makes a partial application, a global, or the shared object of a nullary
-- constructor. The analysis also finds the nodes that each location can hold
-- and, for each field of such a node, the locations that the field can point
-- at. It is the analysis of Boquist's GRIN thesis, in the inclusion-based
-- form of Andersen's analysis.
--
-- A mutable reference or a boxed array that a primitive makes is a location
-- too. It holds one cell node, and the field of that node holds the values
-- that the program puts in the cell. A read of the cell gives the values of
-- that field. A weak object is such a location with three fields.
-- 'primitiveEffects' lists the primitives
-- that the analysis models. Each other primitive that gets a reference to
-- the cell makes it escape, and then its field can hold any value.
--
-- A raised value does not escape. The runtime gives it only to the handlers
-- of @catch#@, and the analysis applies each handler to all raised values.
-- The exceptions that the runtime raises come from the program. A primitive
-- gives them to the runtime, and they are raised values too.
-- The runtime evaluates the action of a @catch#@ and applies it to the
-- state, and the analysis does the same.
--
-- Two special locations stand for heap objects that the program cannot see:
-- 'unknownLocation', which can be a thunk, and 'unknownValueLocation', which
-- is in weak-head normal form. A value that a primitive, a foreign call, or
-- the runtime gives has one of them. A value that goes to such code escapes:
-- the code can evaluate it, apply it, and read its fields. A public global
-- escapes, because another unit can name it. A whole program has one public
-- global, its entry, so the analysis sees nearly all of it.
--
-- The analysis has three steps:
--
-- 1. "Aihc.Grin.PointsTo.Constraints" makes the constraint graph. Each
--    parameter, result, and node field is a set node. A copy is an edge
--    between two set nodes. An @eval@, an @apply@, a @case@, and a @fetch@ are
--    triggers on the set node of their operand: each location that reaches the
--    operand can add edges and locations.
--
-- 2. "Aihc.Grin.PointsTo.Solver" finds the sets on all capabilities. The
--    result does not depend on the number of capabilities.
--
-- 3. "Aihc.Grin.PointsTo.Solution" gives the sets and finds the thunks that
--    only one evaluation can enter.
--
-- The graph and the sets are in arrays of numbers with no pointers. Thus the
-- garbage collector does not read them, and the threads can share them at no
-- cost.
--
-- Each location holds one node, from its creation. An @apply@ site makes
-- one location for each shape of partial application that it makes: a
-- new shape is a new location, which flows to the result of the site like
-- any other. So no trigger has to see a location again, and the solver
-- keeps no list of the triggers that saw a location.
--
-- A set node that gathers more than 'widenLimit' locations is widened: it
-- joins the large node, which has the union of all such sets. Without the
-- limit, the sets of a whole program that passes closures through
-- continuations grew past the memory of the compiler. The locations of the
-- large node do not escape, because only the program uses them. The large
-- node has one trigger of each kind for all its operations. If its locations
-- escaped, nearly all thunks of a large program became unknown.
--
-- The rewrites use the result:
--
-- * A case alternative whose constructor no location of the scrutinee holds
--   is dead. The rewrite removes it.
--
-- * An @eval@ of a variable whose locations are all in weak-head normal form
--   is the variable itself.
--
-- * An @apply@ whose function can only be a closure of one function, with
--   one argument left, is a @fetch@ of the stored fields and a direct call.
--
-- * An @eval@ whose thunks no other evaluation can reach needs no update
--   frame. The rewrite makes it an 'EvalSingleEntry' evaluation.
--
-- The last rewrite needs a sharing analysis. A location is shared when two
-- references to one of its nodes can exist: a variable that points at it has
-- two uses, a shared node or an escaped node holds it in a field, or it is
-- the result of a shared thunk. A thunk whose location is not shared is
-- evaluated at most one time. Delimited continuations can resume a
-- computation more than one time, so a program that captures one gets no
-- single-entry evaluations.
module Aihc.Grin.PointsTo
  ( PointsTo,
    PointsToStats (..),
    PointsToRewrites (..),
    analyzePointsTo,
    analyzePointsToWith,
    widenLimit,
    pointsToStats,
    rewriteWithPointsTo,
    PossibleTags (..),
    PointsToSet,
    valueSet,
    resultSet,
    setTags,
    valueTags,
    resultTags,
    escapedTags,
    singleEntryFunctions,
  )
where

import Aihc.Grin.Analysis (freeExprVars, isSaturatedConstructor, maximumProgramVarUnique)
import Aihc.Grin.PointsTo.Constraints
import Aihc.Grin.PointsTo.Graph (escapeNode, keptNode, largeNode, mergedCounter, newGraph, noTag, raisedNode, readCounter, sumPartitionCounter, unknownValueLocation, visitCounter, widenedCounter)
import Aihc.Grin.PointsTo.Solution
import Aihc.Grin.PointsTo.Solver (solve)
import Aihc.Grin.Syntax
import Control.Concurrent (getNumCapabilities)
import Control.Monad (forM, guard)
import Control.Monad.Trans.State.Strict (State, get, modify', put, runState)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum (..))
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Vector qualified as V
import System.IO.Unsafe (unsafePerformIO)

-- | The result of the analysis of one program.
data PointsTo = PointsTo
  { resultSolution :: !Solution,
    resultConstraints :: !Constraints,
    -- | The tags of the objects of the large node. Many variables have this
    -- set, and it can have thousands of tags, so it is made one time.
    resultLargeTags :: PossibleTags,
    resultStats :: !PointsToStats
  }

-- | The tags of the objects that a value can point at.
data PossibleTags = PossibleTags
  { possibleTags :: !(Set GrinNodeTag),
    -- | The value can also point at an object that escaped, or at an object
    -- that the program cannot see.
    possibleUnknown :: !Bool
  }
  deriving (Eq, Ord, Show)

-- | A set of the analysis. Two values with the same 'PointsToSet' have the
-- same objects.
newtype PointsToSet = PointsToSet [Int]
  deriving (Eq, Ord)

nodesSet :: PointsTo -> [Int] -> PointsToSet
nodesSet analysis nodes = PointsToSet (IntSet.toAscList (IntSet.fromList (map (ownerNode (resultSolution analysis)) nodes)))

-- | The tags of the objects of a set.
setTags :: PointsTo -> PointsToSet -> PossibleTags
setTags analysis (PointsToSet nodes)
  | nodes == [largeNode] = resultLargeTags analysis
  | otherwise = nodesTags (resultConstraints analysis) (resultSolution analysis) nodes

-- | The tags of the objects that some set nodes can point at.
nodesTags :: Constraints -> Solution -> [Int] -> PossibleTags
nodesTags constraints solution nodes =
  PossibleTags
    (Set.fromList (map (constraintTags constraints V.!) (tagNumbers solution nodes)))
    (any (\node -> setKind solution node `hasAny` (hasUnknown <> hasUnknownValue)) nodes)

-- | The numbers of the tags of the locations of some set nodes.
tagNumbers :: Solution -> [Int] -> [Int]
tagNumbers solution nodes =
  IntSet.toList (IntSet.delete noTag (List.foldl' (\found node -> List.foldl' (\tags location -> IntSet.insert (locationTagNumber solution location) tags) found (members solution node)) IntSet.empty nodes))

-- | The set of a variable of a function. The analysis can have no set for a
-- variable.
valueSet :: PointsTo -> FunctionName -> GrinVar -> Maybe PointsToSet
valueSet analysis function var = do
  node <- Map.lookup var (MonoidMap.get function (constraintVariables (resultConstraints analysis)))
  pure (nodesSet analysis [node])

-- | The set of the results of a function.
resultSet :: PointsTo -> FunctionName -> Maybe PointsToSet
resultSet analysis function = nodesSet analysis <$> Map.lookup function (constraintResults (resultConstraints analysis))

-- | The tags of the objects that a variable of a function can point at.
valueTags :: PointsTo -> FunctionName -> GrinVar -> Maybe PossibleTags
valueTags analysis function var = setTags analysis <$> valueSet analysis function var

-- | The tags of the objects that a function can return.
resultTags :: PointsTo -> FunctionName -> Maybe PossibleTags
resultTags analysis function = setTags analysis <$> resultSet analysis function

-- | The tags of the objects that escaped.
escapedTags :: PointsTo -> Set GrinNodeTag
escapedTags analysis = possibleTags (nodesTags (resultConstraints analysis) (resultSolution analysis) [escapeNode])

-- | The functions whose thunks one evaluation at most enters. Each location
-- of a thunk of the function is a single-entry location. Thus the function
-- also gives a value in weak-head normal form. See 'singleEntryThunks'.
singleEntryFunctions :: PointsTo -> Set FunctionName
singleEntryFunctions analysis = Set.difference (thunksOf True) (thunksOf False)
  where
    solution = resultSolution analysis
    thunksOf single =
      Set.fromList
        [ name
        | tag <- IntSet.toList (IntSet.fromList [locationTagNumber solution location | location <- [unknownValueLocation + 1 .. solutionLocations solution - 1], isSingleEntry solution location == single]),
          GrinThunk name <- [constraintTags (resultConstraints analysis) V.! tag]
        ]

-- | What the analysis did.
data PointsToStats = PointsToStats
  { -- | The number of times that a set node had new locations.
    statsIterations :: !Int,
    statsVariables :: !Int,
    statsSetNodes :: !Int,
    statsLocations :: !Int,
    statsSharedLocations :: !Int,
    statsSingleEntryThunks :: !Int,
    -- | The number of set nodes that joined the large node.
    statsWidenedNodes :: !Int,
    -- | The number of set nodes that the solver merged into a different
    -- set node of the same cycle.
    statsMergedNodes :: !Int
  }
  deriving (Eq, Show)

-- | The most locations a set node holds before it joins the large node. The
-- rewrites need every location of a variable: a case alternative is dead
-- when no location holds its constructor, an @eval@ goes when every
-- location is a value, and an @apply@ is a direct call when one closure
-- is the only location. A variable that can point at this many places
-- usually gives none of them, and the sets of such variables, copied along every
-- edge, were what held the memory of a large whole program.
--
-- Before the large node existed, on the aihc-parser-stackage benchmark, a
-- limit of 512 in place of 1024
-- decreased the peak memory of the analysis from 402 MB to 243 MB and
-- lost 8 of about 17,900 rewrites. On three smaller benchmarks it lost
-- none. A limit of 256 lost 10% of the dead alternatives of sha-digest.
widenLimit :: Int
widenLimit = 512

-- | The number of rewrites of each kind.
data PointsToRewrites = PointsToRewrites
  { rewritesDeadAlternatives :: !Int,
    rewritesEvaluatedEvals :: !Int,
    rewritesDirectCalls :: !Int,
    rewritesSingleEntryEvals :: !Int,
    -- | Cases that only one constructor can reach, which became a fetch of
    -- the fields of that constructor.
    rewritesFetchedCases :: !Int
  }
  deriving (Eq, Show)

pointsToStats :: PointsTo -> PointsToStats
pointsToStats = resultStats

-- | Analyze a program with the widening limit 'widenLimit'. A program
-- that holds CPS or GC forms, or an explicit @update@, gives 'Nothing'.
analyzePointsTo :: GrinProgram -> Maybe PointsTo
analyzePointsTo = analyzePointsToWith widenLimit

-- | Analyze a program with the given widening limit: the most locations a
-- set node holds before the solver widens it. The fixtures use a small
-- limit to show the widening on a small program.
analyzePointsToWith :: Int -> GrinProgram -> Maybe PointsTo
analyzePointsToWith limit program
  | all (supportedExpr . grinFunctionBody) (grinFunctions program) = Just (runAnalysis limit program)
  | otherwise = Nothing

-- | The expression forms that the analysis models. An explicit update can
-- turn a value node into an indirection, which the analysis does not model.
supportedExpr :: GrinExpr -> Bool
supportedExpr expression =
  case expression of
    GrinBind _ valueExpression body -> supportedExpr valueExpression && supportedExpr body
    GrinStoreRec _ body -> supportedExpr body
    GrinCase _ _ alternatives -> all (supportedExpr . grinAltRhs) alternatives
    GrinConstant {} -> True
    GrinStore {} -> True
    GrinEval {} -> True
    GrinFetch {} -> True
    GrinCall {} -> True
    GrinPrimitiveCall {} -> True
    GrinApply {} -> True
    GrinForward -> True
    GrinExit {} -> True
    GrinThrow {} -> True
    GrinCatch {} -> True
    GrinForeignCallExpr {} -> True
    GrinEnsureHeap {} -> False
    GrinAllocate {} -> False
    GrinSafepoint {} -> False
    GrinStoreUnchecked {} -> False
    GrinStoreRecUnchecked {} -> False
    GrinUpdate {} -> False
    GrinUpdateBlackhole {} -> False
    GrinCpsUpdate {} -> False
    GrinCpsEval {} -> False
    GrinIfWhnf {} -> False
    GrinCpsPrimitiveCall {} -> False
    GrinCpsApply {} -> False
    GrinContinue {} -> False
    GrinCpsRaise {} -> False
    GrinHalt {} -> False

-- | The solver uses all capabilities, but the result does not depend on their
-- number.
runAnalysis :: Int -> GrinProgram -> PointsTo
runAnalysis limit program = unsafePerformIO $ do
  graph <- newGraph limit
  constraints <- generateConstraints uses program graph
  threads <- getNumCapabilities
  solve threads graph
  solution <- readSolution graph (sharingOf constraints)
  iterations <- sumPartitionCounter graph visitCounter
  widened <- readCounter graph widenedCounter
  merged <- readCounter graph mergedCounter
  pure
    PointsTo
      { resultSolution = solution,
        resultConstraints = constraints,
        resultLargeTags = nodesTags constraints solution [largeNode],
        resultStats =
          PointsToStats
            { statsIterations = iterations,
              statsVariables = getSum (foldMap (Sum . Map.size) (constraintVariables constraints)),
              statsSetNodes = solutionNodes solution,
              statsLocations = solutionLocations solution,
              statsSharedLocations = sharedLocations solution,
              statsSingleEntryThunks = singleEntryLocations solution,
              statsWidenedNodes = widened,
              statsMergedNodes = merged
            }
      }
  where
    uses = MonoidMap.fromList [(grinFunctionName function, useCounts (grinFunctionBody function)) | function <- grinFunctions program]
    sharingOf constraints =
      Sharing
        { sharingNodes =
            escapeNode
              -- Each handler that catches a raised value gets one more
              -- reference to it.
              : raisedNode
              -- The runtime applies such an action any number of times.
              : keptNode
              -- A cell keeps its value, and each read gives one more
              -- reference to it.
              : constraintCellFields constraints
                <> [ node
                   | (functionName, counts) <- MonoidMap.toList uses,
                     let nodes = MonoidMap.get functionName (constraintVariables constraints),
                     (var, count) <- MonoidMap.toList counts,
                     count >= 2,
                     Just node <- [Map.lookup var nodes]
                   ],
          sharingLocations = constraintStatics constraints,
          sharingResults = V.map (thunkResults constraints) (constraintTags constraints),
          sharingCaptures = any (capturesContinuation . grinFunctionBody) (grinFunctions program)
        }
    thunkResults constraints tag =
      case tag of
        GrinThunk name -> (Map.findWithDefault [] name (constraintResults constraints), maybe [] pure (Map.lookup name (constraintEvaluations constraints)))
        _ -> ([], [])
{-# NOINLINE runAnalysis #-}

-- | Whether a program captures a delimited continuation, which it can then
-- resume more than one time.
capturesContinuation :: GrinExpr -> Bool
capturesContinuation expression =
  case expression of
    GrinBind _ valueExpression body -> capturesContinuation valueExpression || capturesContinuation body
    GrinStoreRec _ body -> capturesContinuation body
    GrinCase _ _ alternatives -> any (capturesContinuation . grinAltRhs) alternatives
    GrinPrimitiveCall _ name _ -> name == "aihcControl0#"
    _ -> False

data RewriteState = RewriteState
  { rewriteCounts :: !PointsToRewrites,
    rewriteNextUnique :: !Int
  }

type RewriteM = State RewriteState

-- | Rewrite a program with the result of its analysis. The program must be
-- the one that the analysis saw. The rewrites leave copy binds behind for
-- the normalizer.
rewriteWithPointsTo :: PointsTo -> GrinProgram -> (GrinProgram, PointsToRewrites)
rewriteWithPointsTo analysis program =
  (program {grinFunctions = functions}, rewriteCounts finalState)
  where
    (functions, finalState) =
      runState
        (mapM rewriteFunction (grinFunctions program))
        (RewriteState (PointsToRewrites 0 0 0 0 0) (maximumProgramVarUnique program + 1))
    declared = Map.fromList [(grinFunctionName function, function) | function <- grinFunctions program]
    rewriteFunction function = do
      let vars = MonoidMap.get (grinFunctionName function) (constraintVariables (resultConstraints analysis))
      body <- rewriteExpr analysis declared constructors vars (grinFunctionBody function)
      pure function {grinFunctionBody = body}
    constructors = Set.fromList (map grinConstructorName (grinConstructors program))

rewriteExpr :: PointsTo -> Map FunctionName GrinFunction -> Set Text -> Map GrinVar Int -> GrinExpr -> RewriteM GrinExpr
rewriteExpr analysis declared constructors vars = go
  where
    go expression
      | Just (function, groups, resultRep, continuation) <- applicationChain expression,
        Just (tag, functionName, stored) <- knownClosure function groups,
        Just callee <- Map.lookup functionName declared,
        grinFunctionResultRep callee == ResultForwarded || grinFunctionResultRep callee == resultRep = do
          count (\counts -> counts {rewritesDirectCalls = rewritesDirectCalls counts + 1})
          fields <- mapM freshLike (take stored (grinFunctionParameters callee))
          let call = GrinCall resultRep functionName (map GrinVarValue fields <> concat groups)
              fetched = if null fields then call else GrinBind fields (GrinFetch tag function) call
          case continuation of
            Nothing -> pure fetched
            Just (binders, body) -> GrinBind binders fetched <$> go body
      | Just (function, groups, resultRep, continuation) <- application expression,
        resultRep == liftedResultRep,
        Just tag@(GrinClosure functionName layouts) <- closureTag function,
        length groups < length layouts,
        map (map grinValueRuntimeRep) groups == take (length groups) layouts,
        Just callee <- Map.lookup functionName declared,
        let stored = length (grinFunctionParameters callee) - sum (map length layouts),
        stored >= 0 = do
          fields <- mapM freshLike (take stored (grinFunctionParameters callee))
          let node = GrinNode (GrinClosure functionName (drop (length groups) layouts)) (map GrinVarValue fields <> concat groups)
              result = GrinStore node
              fetched = if null fields then result else GrinBind fields (GrinFetch tag function) result
          case continuation of
            Nothing -> pure fetched
            Just (binders, body) -> GrinBind binders fetched <$> go body
      | otherwise = rewriteChildren expression
    rewriteChildren expression =
      case expression of
        GrinBind binders valueExpression body -> GrinBind binders <$> go valueExpression <*> go body
        GrinStoreRec bindings body -> GrinStoreRec bindings <$> go body
        GrinCase scrutinee binder alternatives -> do
          kept <- case liveAlternatives scrutinee alternatives of
            Just live -> do
              count (\counts -> counts {rewritesDeadAlternatives = rewritesDeadAlternatives counts + length alternatives - length live})
              pure live
            Nothing -> pure alternatives
          case kept of
            -- A case without a default matches each value that gets to
            -- it, so the value of a case with one data alternative is
            -- that constructor. A fetch needs the declaration of the
            -- constructor.
            [GrinAlt (GrinDataAlt name _) fields rhs]
              | Set.member name constructors -> do
                  count (\counts -> counts {rewritesFetchedCases = rewritesFetchedCases counts + 1})
                  rhs' <- go rhs
                  let fetched
                        | Set.disjoint (Set.fromList fields) (freeExprVars rhs') = rhs'
                        | otherwise = GrinBind fields (GrinFetch (GrinConstructor name 0) scrutinee) rhs'
                  pure (GrinBind [binder] (GrinConstant [scrutinee]) fetched)
            _ -> GrinCase scrutinee binder <$> mapM (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> go (grinAltRhs alternative)) kept
        GrinEval EvalUpdate runtimeRep value@(GrinVarValue var)
          | Just node <- knownSet value,
            not (setKind solution node `hasAny` hasThunk),
            runtimeRepComponents runtimeRep == [grinVarRuntimeRep var] -> do
              count (\counts -> counts {rewritesEvaluatedEvals = rewritesEvaluatedEvals counts + 1})
              pure (GrinConstant [value])
          | Just node <- knownSet value,
            not (setKind solution node `hasAny` hasSharedThunk) -> do
              count (\counts -> counts {rewritesSingleEntryEvals = rewritesSingleEntryEvals counts + 1})
              pure (GrinEval EvalSingleEntry runtimeRep value)
        _ -> pure expression
    -- Join only consecutive applications of one known closure. Each removed
    -- intermediate value must occur only as the next callee. No evaluation
    -- or effect moves across the call, and oversaturation keeps its next apply.
    applicationChain expression = do
      (function, groups, resultRep, continuation) <- application expression
      GrinClosure _ layouts <- closureTag function
      collect function layouts groups resultRep continuation
    collect function layouts groups resultRep continuation
      | length groups == length layouts = Just (function, groups, resultRep, continuation)
      | length groups < length layouts,
        resultRep == liftedResultRep,
        Just ([partial], body) <- continuation = do
          (next, arguments, nextRep, rest) <- application body
          guard (next == GrinVarValue partial)
          guard (GrinVarValue partial `notElem` concat arguments)
          guard (maybe True (Set.notMember partial . freeExprVars . snd) rest)
          collect function layouts (groups <> arguments) nextRep rest
      | otherwise = Nothing
    application expression =
      case expression of
        GrinApply resultRep function groups -> Just (function, groups, resultRep, Nothing)
        GrinBind binders (GrinApply resultRep function groups) body -> Just (function, groups, resultRep, Just (binders, body))
        _ -> Nothing
    solution = resultSolution analysis
    -- The set node of a variable, when the analysis knows all its locations.
    knownSet value =
      case value of
        GrinVarValue var
          | Just node <- Map.lookup var vars,
            let kind = setKind solution node,
            not (isEmptySet kind),
            not (kind `hasAny` hasUnknown) ->
              Just node
        _ -> Nothing
    -- The tags of all locations of a variable, when the analysis knows them.
    knownTags value = do
      node <- knownSet value
      guard (not (setKind solution node `hasAny` hasUnknownValue))
      pure (Set.toList (possibleTags (setTags analysis (nodesSet analysis [node]))))
    -- The alternatives that a constructor of the scrutinee can select.
    liveAlternatives scrutinee alternatives = do
      tags <- knownTags scrutinee
      names <- forM tags $ \case
        GrinConstructor name 0 -> Just name
        _ -> Nothing
      let explicit = Set.fromList [name | GrinDataAlt name _ <- map grinAltCon alternatives]
          nameSet = Set.fromList names
          live alternative =
            case grinAltCon alternative of
              GrinDataAlt name _ -> Set.member name nameSet
              GrinDefaultAlt -> not (Set.null (nameSet `Set.difference` explicit))
              GrinLitAlt {} -> True
              GrinTagAlt {} -> True
          kept = filter live alternatives
      guard (not (null kept) && length kept < length alternatives)
      pure kept
    -- The function of the closure that an application enters, and the
    -- number of values that the closure stores.
    knownClosure function groups = do
      tag@(GrinClosure functionName layouts) <- closureTag function
      guard (map (map grinValueRuntimeRep) groups == layouts)
      callee <- Map.lookup functionName declared
      let stored = length (grinFunctionParameters callee) - sum (map length layouts)
      guard (stored >= 0)
      pure (tag, functionName, stored)
    closureTag function = do
      tags <- knownTags function
      case filter (not . isSaturatedConstructor) tags of
        [tag@GrinClosure {}] -> Just tag
        _ -> Nothing
    count f = modify' (\state -> state {rewriteCounts = f (rewriteCounts state)})
    freshLike parameter = do
      state <- get
      put state {rewriteNextUnique = rewriteNextUnique state + 1}
      pure parameter {grinVarUnique = rewriteNextUnique state}

