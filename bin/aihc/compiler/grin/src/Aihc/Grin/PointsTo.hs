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
-- The solver is sequential. Each variable, parameter, result, and node field
-- is a set node. A copy is an edge between two set nodes. An @eval@, an
-- @apply@, a @case@, and a @fetch@ are triggers on the set node of their
-- operand: each location that reaches the operand can add edges and
-- locations. The worklist gives each set node only the locations that are
-- new to it. From time to time, the solver finds the cycles of edges and
-- merges each cycle into one set node. The same search gives a topological
-- order of the set nodes, and the worklist gives the set nodes in that
-- order. Thus a set node usually gets the locations of all its predecessors
-- before it gives them to its successors. On the MicroHs -O2 benchmark, this
-- order decreased the set nodes that the solver took from 2.05 million to
-- 0.99 million. The order also changes which set nodes join the large node.
--
-- Each location holds one node, from its creation. An @apply@ site makes
-- one location for each shape of partial application that it makes: a
-- new shape is a new location, which flows to the result of the site like
-- any other. So no trigger has to see a location again, and the solver
-- keeps no list of the triggers that saw a location. Such lists held
-- more memory than the location sets themselves.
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
import Aihc.Grin.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Control.Monad (foldM, forM, forM_, guard, unless, when, zipWithM_)
import Control.Monad.ST (ST, runST)
import Control.Monad.Trans.State.Strict (State, get, modify', put, runState)
import Data.Bits (clearBit, countTrailingZeros, setBit, unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.Foldable (foldrM, for_)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Vector.Mutable qualified as MV
import Data.Vector.Unboxed qualified as U
import Data.Vector.Unboxed.Mutable qualified as MU
import Data.Word (Word64)

-- | The result of the analysis of one program.
data PointsTo = PointsTo
  { -- | The locations of each set node.
    resultSets :: !(V.Vector IntSet),
    -- | The representative of each set node.
    resultRepresentatives :: !(U.Vector Int),
    -- | The tags of the objects of the large node. Many variables have this
    -- set, and it can have thousands of tags, so it is made one time.
    resultLargeTags :: PossibleTags,
    -- | The nodes that each location can hold, and the set node of each
    -- field of each such node.
    resultLocationNodes :: !(V.Vector (Map GrinNodeTag [Int])),
    -- | The set node of each variable of each function.
    resultVariables :: !(MonoidMap FunctionName (Map GrinVar Int)),
    -- | The set nodes of the results of each function.
    resultFunctionResults :: !(Map FunctionName [Int]),
    -- | The thunk locations that one evaluation at most enters.
    resultSingleEntry :: !IntSet,
    resultStats :: !PointsToStats
  }

-- | The nodes of the results that can hold a pointer.
pointerResultNodes :: Results -> [Int]
pointerResultNodes results =
  case results of
    ResultSlots slots -> [slotNode slot | slot <- slots, slotKind slot /= NotPointer]
    ResultMerged node -> [node]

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
nodesSet analysis nodes = PointsToSet (IntSet.toAscList (IntSet.fromList [fromMaybe node (resultRepresentatives analysis U.!? node) | node <- nodes]))

-- | The tags of the objects of a set.
setTags :: PointsTo -> PointsToSet -> PossibleTags
setTags analysis (PointsToSet nodes)
  | nodes == [largeNode] = resultLargeTags analysis
  | otherwise = locationsTags (resultLocationNodes analysis) (IntSet.unions [set | node <- nodes, Just set <- [resultSets analysis V.!? node]])

locationsTags :: V.Vector (Map GrinNodeTag [Int]) -> IntSet -> PossibleTags
locationsTags locationNodes locations =
  PossibleTags (locationTags locationNodes locations) (IntSet.member unknownLocation locations || IntSet.member unknownValueLocation locations)

locationTags :: V.Vector (Map GrinNodeTag [Int]) -> IntSet -> Set GrinNodeTag
locationTags locationNodes locations =
  Set.fromList [tag | location <- IntSet.toList locations, Just nodes <- [locationNodes V.!? location], tag <- Map.keys nodes]

-- | The set of a variable of a function. The analysis can have no set for a
-- variable.
valueSet :: PointsTo -> FunctionName -> GrinVar -> Maybe PointsToSet
valueSet analysis function var = do
  node <- Map.lookup var (MonoidMap.get function (resultVariables analysis))
  pure (nodesSet analysis [node])

-- | The set of the results of a function.
resultSet :: PointsTo -> FunctionName -> Maybe PointsToSet
resultSet analysis function = nodesSet analysis <$> Map.lookup function (resultFunctionResults analysis)

-- | The tags of the objects that a variable of a function can point at.
valueTags :: PointsTo -> FunctionName -> GrinVar -> Maybe PossibleTags
valueTags analysis function var = setTags analysis <$> valueSet analysis function var

-- | The tags of the objects that a function can return.
resultTags :: PointsTo -> FunctionName -> Maybe PossibleTags
resultTags analysis function = setTags analysis <$> resultSet analysis function

-- | The tags of the objects that escaped.
escapedTags :: PointsTo -> Set GrinNodeTag
escapedTags analysis = maybe Set.empty (locationTags (resultLocationNodes analysis)) (resultSets analysis V.!? escapeNode)

-- | The functions whose thunks one evaluation at most enters. Each location
-- of a thunk of the function is a single-entry location. Thus the function
-- also gives a value in weak-head normal form. See 'singleEntryThunks'.
singleEntryFunctions :: PointsTo -> Set FunctionName
singleEntryFunctions analysis = Set.difference (thunksOf True) (thunksOf False)
  where
    thunksOf single =
      Set.fromList
        [ name
        | (location, nodes) <- zip [0 ..] (V.toList (resultLocationNodes analysis)),
          IntSet.member location (resultSingleEntry analysis) == single,
          GrinThunk name <- Map.keys nodes
        ]

-- | What the analysis did.
data PointsToStats = PointsToStats
  { -- | The number of set nodes that the solver took from its worklist and
    -- that had new locations.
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

-- | Whether a value slot can hold a heap pointer, and of which kind.
data PointerKind
  = NotPointer
  | LiftedPointer
  | UnliftedPointer
  deriving (Eq)

pointerKind :: GrinRep -> PointerKind
pointerKind runtimeRep =
  case runtimeRep of
    BoxedRep Lifted -> LiftedPointer
    BoxedRep Unlifted -> UnliftedPointer
    _ -> NotPointer

-- | One value position: a variable, a parameter, or a result component.
data Slot = Slot
  { slotNode :: !Int,
    slotKind :: !PointerKind
  }

-- | Where the result of an expression goes. A function with a forwarded
-- result has no layout, so all of its components share one set node.
data Results
  = ResultSlots ![Slot]
  | ResultMerged !Int

data FunctionInfo = FunctionInfo
  { functionParameters :: ![Slot],
    functionResults :: !Results
  }

-- | A heap location that the program cannot see and that can be a thunk.
unknownLocation :: Int
unknownLocation = 0

-- | A heap location that the program cannot see and that is in weak-head
-- normal form: the result of an evaluation of an unknown value, or an
-- unlifted value.
unknownValueLocation :: Int
unknownValueLocation = 1

isUnknownLocation :: Int -> Bool
isUnknownLocation location = location == unknownLocation || location == unknownValueLocation

-- | The tag of the one node of a @MutVar#@ location. Its one field holds
-- the values of the cell. No constructor has this name: a constructor name
-- does not start with a dollar sign.
cellTag :: GrinNodeTag
cellTag = GrinConstructor "$MutVar#" 0

-- | The tag of the one node of a weak object. Its fields hold the value, the
-- Haskell finalizer, and the foreign finalizers, in the order of the fields
-- of @aihcWeakRead#@. Nothing reads the key.
weakTag :: GrinNodeTag
weakTag = GrinConstructor "$Weak#" 0

-- | Whether a location is a cell or a weak object. The program can write its
-- fields, and the runtime can read them more than one time.
isMutableTag :: GrinNodeTag -> Bool
isMutableTag tag = tag == cellTag || tag == weakTag

-- | What a primitive does with its pointer arguments. The analysis models
-- these primitives. Each other primitive makes its arguments escape.
data PrimitiveEffect
  = -- | Make a cell. The pointer arguments are the initial values.
    CellNew
  | -- | Give a value of the cell, which is the one pointer argument.
    CellRead
  | -- | Put the last pointer argument in the cell of the first. The pointer
    -- arguments between them are only compared.
    CellWrite
  | -- | Compare and swap: a write of the last pointer argument to the cell of
    -- the first, and a read of that cell.
    CellSwap
  | -- | Put the values of the cell of the first pointer argument in the cell
    -- of the second.
    CellCopy
  | -- | The result is the cell of the first pointer argument, or a copy of
    -- it. The other pointer arguments are new values of the cell.
    CellAlias
  | -- | Make a weak object from a key, a value, and the two finalizers.
    WeakNew
  | -- | Give the field of a weak object that the last argument selects.
    WeakRead
  | -- | Put the last pointer argument in the foreign finalizers of a weak
    -- object.
    WeakWrite
  | -- | Give a weak object of the program.
    WeakTake
  | -- | The runtime evaluates the action, applies it, and drops the result.
    RunThread
  | -- | The runtime evaluates the value, and drops the result.
    EvaluateValue
  | -- | The runtime evaluates the action, applies it, and gives the result.
    RunAction
  | -- | The runtime keeps the action, and applies it any number of times.
    KeepAction
  | -- | The runtime raises the last pointer argument.
    RaiseLast
  | -- | The primitive does not keep, enter, or give back its arguments.
    NoEffect

-- | A mutable reference, a transaction variable, and a boxed array are
-- cells. The analysis has one set of values for all elements of
-- an array. A frozen array is the same object as the mutable array, or a
-- copy of it. An @MVar#@ can be empty, but it only gives values that the
-- program put in it.
primitiveEffect :: Text -> Maybe PrimitiveEffect
primitiveEffect name = Map.lookup name primitiveEffects

primitiveEffects :: Map Text PrimitiveEffect
primitiveEffects =
  Map.fromList
    ( concat
        [ [(name, CellNew) | name <- ["newMutVar#", "newMVar#", "newTVar#", "newDelayTVar#", "newArray#", "newSmallArray#"]],
          [ (name, CellRead)
          | name <-
              ["readMutVar#", "takeMVar#", "readMVar#", "tryTakeMVar#", "tryReadMVar#", "readTVar#", "readTVarIO#"]
                <> ["readArray#", "indexArray#", "readSmallArray#", "indexSmallArray#"]
          ],
          [ (name, CellWrite)
          | name <- ["writeMutVar#", "putMVar#", "tryPutMVar#", "writeTVar#", "writeArray#", "writeSmallArray#"]
          ],
          [(name, CellSwap) | name <- ["casMutVar#", "casArray#", "casSmallArray#"]],
          [(name, CellCopy) | name <- ["copyArray#", "copyMutableArray#", "copySmallArray#", "copySmallMutableArray#"]],
          [ (name, CellAlias)
          | name <-
              ["unsafeFreezeArray#", "unsafeThawArray#", "cloneArray#", "cloneMutableArray#", "freezeArray#", "thawArray#"]
                <> ["unsafeFreezeSmallArray#", "unsafeThawSmallArray#", "cloneSmallArray#", "cloneSmallMutableArray#"]
                <> ["freezeSmallArray#", "thawSmallArray#", "resizeSmallMutableArray#"]
                -- The two conversions of an @unsafeCoerce#@ give the same
                -- pointer, and its object can be of any kind.
                <> ["aihcUnliftedToLifted#", "aihcLiftedToUnlifted#"]
          ],
          [ ("aihcWeakNew#", WeakNew),
            ("aihcWeakRead#", WeakRead),
            ("aihcWeakSetForeignFinalizers#", WeakWrite),
            ("aihcWeakTake#", WeakTake),
            ("fork#", RunThread),
            ("aihcSpark#", EvaluateValue),
            ("aihcSetSignalDispatch#", KeepAction),
            ("aihcWeakSetDispatch#", KeepAction),
            ("raise#", RaiseLast),
            ("raiseIO#", RaiseLast),
            ("killThread#", RaiseLast),
            ("aihcSetDeadlockException#", RaiseLast)
          ],
          [(name, RunAction) | name <- ["maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#"]],
          [ (name, NoEffect)
          | name <-
              ["touch#", "dataToTagSmall#", "dataToTagLarge#", "reallyUnsafePtrEquality#", "makeStableName#", "aihcInfoSource#"]
                <> ["sameMutVar#", "sameMVar#", "sameTVar#", "sameMutableArray#", "sameSmallMutableArray#", "isEmptyMVar#"]
                <> ["sizeofArray#", "sizeofMutableArray#", "sizeofSmallArray#", "sizeofSmallMutableArray#"]
                <> ["getSizeofSmallMutableArray#", "shrinkSmallMutableArray#", "aihcWeakState#", "aihcWeakKill#"]
          ]
        ]
    )

-- | The set node of everything that escapes.
escapeNode :: Int
escapeNode = 0

-- | The set node of all sets that are too large. See 'enlarge'.
largeNode :: Int
largeNode = 1

-- | The set node of the values that the program raises. A handler of a
-- @catch#@ receives them. The runtime does not make exceptions: each value
-- that it raises, also to a thread that waits for a blackhole, is a value
-- that the program raised. It does not look at an exception that no handler
-- catches.
raisedNode :: Int
raisedNode = 2

-- | The set node of the actions that the runtime keeps and applies any
-- number of times: the signal action and the finalizer action.
keptNode :: Int
keptNode = 3

-- | The set node of the weak objects. The runtime gives a dead weak object to
-- the finalizer thread.
weakNode :: Int
weakNode = 4

-- | What a location that reaches a set node does.
data Trigger
  = -- | The evaluation result goes to the set node.
    TriggerEval !Int
  | -- | The binders of the alternatives, per constructor, and all binders.
    TriggerCase !(Map Text [Slot]) ![Slot]
  | -- | The apply site, whose shapes of partial application are
    -- locations, the argument set nodes of each argument group, and the
    -- result.
    TriggerApply !Int ![[Maybe Int]] !Results
  | TriggerFetch !GrinNodeTag !Results
  | -- | A @readMutVar#@ of the location. The value goes to the set node.
    TriggerCellRead !Int
  | -- | A @writeMutVar#@ to the location of the value of the set node.
    TriggerCellWrite !Int
  | -- | The location escapes.
    TriggerEscape
  | -- | The location is in the set of the large node.
    TriggerLarge

-- | The set nodes that the triggers of the large node share.
data Large = Large
  { -- | The locations of the large node, by the tag of their node.
    largeLocations :: !(Map GrinNodeTag [Int]),
    -- | The fields of the nodes with a tag, for the tags that a trigger reads.
    largeFields :: !(Map GrinNodeTag [Int]),
    -- | The triggers that an unknown location of the large node fires. It is
    -- 'Nothing' after the large node got such a location.
    largeUnknown :: !(Maybe [Trigger]),
    largeEval :: !(Maybe Int),
    largeCellRead :: !(Maybe Int),
    largeCellWrite :: !(Maybe Int),
    -- | The arguments and the results of the applications, by the positions of
    -- the pointers in the argument groups and in the results.
    largeApplies :: !(Map ([[Bool]], Maybe [Int]) ([[Maybe Int]], Results))
  }

data Solver s = Solver
  { solverNodeCount :: !(STRef s Int),
    solverSets :: !(STRef s (MV.MVector s IntSet)),
    -- | Cache set sizes. IntSet.size traverses the set at each update.
    solverSetSizes :: !(STRef s (MU.MVector s Int)),
    solverDeltas :: !(STRef s (MV.MVector s IntSet)),
    -- | The edges of each set node. See 'Edges'.
    solverEdges :: !(Edges s),
    -- | The number of set nodes with an edge to each set node.
    solverPredecessorCount :: !(STRef s (MU.MVector s Int)),
    -- | The predecessor of each set node that has one.
    solverPredecessor :: !(STRef s (MU.MVector s Int)),
    -- | Whether a set node got a location that no edge gave.
    solverOwnInput :: !(STRef s (MU.MVector s Bool)),
    solverTriggers :: !(STRef s (MV.MVector s [Trigger])),
    solverQueued :: !(STRef s (MU.MVector s Bool)),
    -- | The ranks of the queued set nodes. See 'Worklist'.
    solverWorklist :: !(Worklist s),
    -- | The position of each set node in a topological order of the graph
    -- at the last search for cycles.
    solverRank :: !(STRef s (MU.MVector s Int)),
    -- | The set nodes of the last order, by rank. The rank of each other
    -- set node is the length of this order plus the set node.
    solverOrder :: !(STRef s (U.Vector Int)),
    solverIterations :: !(STRef s Int),
    solverLocationCount :: !(STRef s Int),
    solverLocationNodes :: !(STRef s (MV.MVector s (Map GrinNodeTag [Int]))),
    -- | Whether the node of each location is in weak-head normal form.
    solverIsValue :: !(STRef s (MU.MVector s Bool)),
    -- | The set node of the result of the thunk of each location, or
    -- 'noNode'. It is a copy of an entry of 'solverEvalNodes'.
    solverEvalResult :: !(STRef s (MU.MVector s Int)),
    -- | The location of each shape of partial application that an apply
    -- site makes, by the site.
    solverShapes :: !(STRef s (MV.MVector s (Map (GrinNodeTag, Int) Int))),
    -- | The set node of the result of each closure shape that an apply
    -- site calls with more arguments than it takes, by the site.
    solverOverApplied :: !(STRef s (MV.MVector s (Map (GrinNodeTag, Int) Int))),
    solverLarge :: !(STRef s Large),
    -- | The successors of the large node that did not join it yet. See
    -- 'addEdge'.
    solverJoining :: !(STRef s [Int]),
    solverWidenedCount :: !(STRef s Int),
    -- | The most locations a set node holds before it joins the large node.
    solverWidenLimit :: !Int,
    solverEvalNodes :: !(STRef s (Map FunctionName Int)),
    solverGlobalNodes :: !(STRef s (Map Text Int)),
    solverStatics :: !(STRef s (Map Text Int)),
    solverFunctions :: !(STRef s (Map FunctionName FunctionInfo)),
    -- | The representative of each set node. A set node of a merged cycle
    -- has the smallest set node of the cycle as its representative.
    solverRepresentative :: !(STRef s (MU.MVector s Int)),
    -- | The number of edges that the solver added.
    solverEdgeCount :: !(STRef s Int),
    -- | The number of edges at the last search for cycles.
    solverCheckedEdges :: !(STRef s Int),
    solverMergedCount :: !(STRef s Int)
  }

-- | The edges between the set nodes.
--
-- A large program has millions of edges. The edges of a set node are a list
-- in arrays of numbers, and a hash table finds an edge that is already
-- there. The collector does not read such arrays, but it reads and copies
-- a tree of successors for each set node.
data Edges s = Edges
  { -- | The first edge of each set node, or 'noEdge'.
    edgesFirst :: !(STRef s (MU.MVector s Int)),
    edgesNext :: !(STRef s (MU.MVector s Int)),
    edgesSuccessor :: !(STRef s (MU.MVector s Int)),
    edgesCount :: !(STRef s Int),
    -- | The edges by their hash, each as one number, or 'noEdge'. The length
    -- is a power of two, and at most half of the places are in use.
    edgesTable :: !(STRef s (MU.MVector s Int)),
    edgesInTable :: !(STRef s Int)
  }

noEdge :: Int
noEdge = -1

newEdges :: Int -> ST s (Edges s)
newEdges capacity =
  Edges
    <$> (newSTRef =<< MU.replicate capacity noEdge)
    <*> (newSTRef =<< MU.replicate capacity noEdge)
    <*> (newSTRef =<< MU.replicate capacity noEdge)
    <*> newSTRef 0
    <*> (newSTRef =<< MU.replicate 1024 noEdge)
    <*> newSTRef 0

-- | Add an edge. The result is false if the set node has it already.
insertEdge :: Edges s -> Int -> Int -> ST s Bool
insertEdge edges from to = do
  isNew <- insertInTable edges from to
  when isNew (linkEdge edges from to)
  pure isNew

-- | Add an edge that is not in the list of the set node. The table can have
-- the edge from before 'clearEdges'.
replaceEdge :: Edges s -> Int -> Int -> ST s ()
replaceEdge edges from to = insertInTable edges from to >> linkEdge edges from to

linkEdge :: Edges s -> Int -> Int -> ST s ()
linkEdge edges from to = do
  edge <- readSTRef (edgesCount edges)
  writeSTRef (edgesCount edges) (edge + 1)
  ensureUnboxedSize (edgesNext edges) noEdge (edge + 1)
  ensureUnboxedSize (edgesSuccessor edges) noEdge (edge + 1)
  firsts <- readSTRef (edgesFirst edges)
  nexts <- readSTRef (edgesNext edges)
  successors <- readSTRef (edgesSuccessor edges)
  MU.write nexts edge =<< MU.read firsts from
  MU.write successors edge to
  MU.write firsts from edge

insertInTable :: Edges s -> Int -> Int -> ST s Bool
insertInTable edges from to = do
  table <- readSTRef (edgesTable edges)
  found <- placeOf table key
  known <- MU.read table found
  if known == key
    then pure False
    else do
      MU.write table found key
      used <- readSTRef (edgesInTable edges)
      writeSTRef (edgesInTable edges) (used + 1)
      when ((used + 1) * 2 > MU.length table) (grow table)
      pure True
  where
    -- A program has fewer than 2^32 set nodes.
    key = from `unsafeShiftL` 32 .|. to
    grow table = do
      larger <- MU.replicate (2 * MU.length table) noEdge
      forBelow (MU.length table) $ \index -> do
        old <- MU.read table index
        unless (old == noEdge) $ do
          place <- placeOf larger old
          MU.write larger place old
      writeSTRef (edgesTable edges) larger

-- | The place of an edge in a table, or the free place for it.
placeOf :: MU.MVector s Int -> Int -> ST s Int
placeOf table key = go (((key `unsafeShiftR` 32) * 0x9E3779B1 + (key .&. 0xFFFFFFFF) * 0x85EBCA6B) .&. mask)
  where
    mask = MU.length table - 1
    go place = do
      found <- MU.read table place
      if found == key || found == noEdge then pure place else go ((place + 1) .&. mask)

-- | Do an action for each successor of a set node. The action can add
-- edges: it does not see the new edges.
forSuccessors :: Edges s -> Int -> (Int -> ST s ()) -> ST s ()
forSuccessors edges node action = do
  firsts <- readSTRef (edgesFirst edges)
  go =<< MU.read firsts node
  where
    go edge
      | edge == noEdge = pure ()
      | otherwise = do
          successors <- readSTRef (edgesSuccessor edges)
          action =<< MU.read successors edge
          nexts <- readSTRef (edgesNext edges)
          go =<< MU.read nexts edge
{-# INLINE forSuccessors #-}

successorSet :: Edges s -> Int -> ST s IntSet
successorSet edges node = do
  found <- newSTRef IntSet.empty
  forSuccessors edges node (modifySTRef' found . IntSet.insert)
  readSTRef found

-- | Remove the list of a set node. The table keeps the edges.
clearEdges :: Edges s -> Int -> ST s ()
clearEdges edges node = do
  firsts <- readSTRef (edgesFirst edges)
  MU.write firsts node noEdge

-- | A set of ranks that gives its smallest rank. Bit @r@ of the first level
-- is the rank @r@. Each bit of the next level tells whether a word of the
-- level below it is not zero. Thus the search for the smallest rank reads
-- a small number of words.
data Worklist s = Worklist
  { worklistRanks :: !(STRef s (MU.MVector s Word64)),
    worklistWords :: !(STRef s (MU.MVector s Word64)),
    worklistGroups :: !(STRef s (MU.MVector s Word64))
  }

newWorklist :: ST s (Worklist s)
newWorklist = Worklist <$> level <*> level <*> level
  where
    level = newSTRef =<< MU.replicate 1 0

insertRank :: Worklist s -> Int -> ST s ()
insertRank worklist rank = do
  mark (worklistRanks worklist) rank
  mark (worklistWords worklist) (rank `unsafeShiftR` 6)
  mark (worklistGroups worklist) (rank `unsafeShiftR` 12)
  where
    mark level index = do
      ensureUnboxedSize level 0 (index `unsafeShiftR` 6 + 1)
      vector <- readSTRef level
      MU.modify vector (`setBit` (index .&. 63)) (index `unsafeShiftR` 6)

-- | Take the smallest rank out of the worklist. The result is negative if
-- the worklist is empty.
takeFirstRank :: Worklist s -> ST s Int
takeFirstRank worklist = do
  ranks <- readSTRef (worklistRanks worklist)
  rankWords <- readSTRef (worklistWords worklist)
  groups <- readSTRef (worklistGroups worklist)
  let firstGroup index
        | index == MU.length groups = pure (-1)
        | otherwise = do
            word <- MU.read groups index
            if word == 0 then firstGroup (index + 1) else pure (index * 64 + countTrailingZeros word)
      below vector index = do
        word <- MU.read vector index
        pure (index * 64 + countTrailingZeros word)
      unmark vector index = do
        word <- MU.read vector (index `unsafeShiftR` 6)
        let word' = word `clearBit` (index .&. 63)
        MU.write vector (index `unsafeShiftR` 6) word'
        pure (word' == 0)
  group <- firstGroup 0
  if group < 0
    then pure (-1)
    else do
      wordIndex <- below rankWords group
      rank <- below ranks wordIndex
      emptyWord <- unmark ranks rank
      when emptyWord $ do
        emptyGroup <- unmark rankWords wordIndex
        when emptyGroup (() <$ unmark groups group)
      pure rank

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

runAnalysis :: Int -> GrinProgram -> PointsTo
runAnalysis limit program = runST $ do
  solver <- newSolver limit
  escape <- newNode solver
  when (escape /= escapeNode) (error "points-to: the escape set node must come first")
  addTrigger solver escapeNode TriggerEscape
  large <- newNode solver
  raised <- newNode solver
  when (large /= largeNode || raised /= raisedNode) (error "points-to: the large and the raised set nodes must come next")
  modifyAt (solverTriggers solver) largeNode (TriggerLarge :)
  kept <- newNode solver
  weak <- newNode solver
  when (kept /= keptNode || weak /= weakNode) (error "points-to: the set nodes of the runtime must come next")
  unknown <- newLocation solver
  unknownValue <- newLocation solver
  when (unknown /= unknownLocation || unknownValue /= unknownValueLocation) (error "points-to: the unknown locations must come first")
  -- The parameters and the results of every function exist before any
  -- body refers to them.
  functionVars <- fmap MonoidMap.fromList $ forM (grinFunctions program) $ \function -> do
    parameters <- mapM (newSlot solver . grinVarRuntimeRep) (grinFunctionParameters function)
    results <-
      case resultRepComponents (grinFunctionResultRep function) of
        Just components -> ResultSlots <$> mapM (newSlot solver) components
        Nothing -> ResultMerged <$> newNode solver
    modifySTRef' (solverFunctions solver) (Map.insert (grinFunctionName function) (FunctionInfo parameters results))
    pure (grinFunctionName function, Map.fromList (zip (grinFunctionParameters function) (map slotNode parameters)))
  -- A nullary constructor has one shared object. A global of the same name
  -- takes its place, as it does in the simplifier.
  constructorStatics <- forM [c | c <- grinConstructors program, null (grinConstructorLayouts c)] $ \constructor -> do
    location <- newLocation solver
    _ <- addNode solver location (GrinConstructor (grinConstructorName constructor) 0) 0
    pure (grinConstructorName constructor, location)
  globalStatics <- forM (grinGlobals program) $ \global -> do
    location <- newLocation solver
    pure (grinGlobalName global, location)
  writeSTRef (solverStatics solver) (Map.fromList (constructorStatics <> globalStatics))
  forM_ (zip (grinGlobals program) (map snd globalStatics)) $ \(global, location) -> do
    let GrinNode tag fields = grinGlobalNode global
    fieldNodes <- addNode solver location tag (length fields)
    zipWithM_ (\field fieldNode -> flowValue solver Map.empty field (Slot fieldNode (pointerKind (grinValueRuntimeRep field)))) fields fieldNodes
    connectThunk solver tag fieldNodes
    when (grinGlobalVis global == GrinPub) (addLocation solver escapeNode location)
  -- Another unit can call an exported function with any arguments, and it
  -- gets the results.
  forM_ (grinExportedFunctions program) $ \name -> do
    known <- lookupFunction solver name
    for_ known $ \info -> do
      mapM_ (unknownSlot solver) (functionParameters info)
      escapeResults solver (functionResults info)
  variables <- fmap MonoidMap.fromList $ forM (grinFunctions program) $ \function -> do
    let name = grinFunctionName function
    info <- lookupFunction solver name
    varsRef <- newSTRef (MonoidMap.get name functionVars)
    for_ info $ \known -> generateExpr solver varsRef (functionResults known) (grinFunctionBody function)
    (,) name <$> readSTRef varsRef
  solve solver
  nodeCount <- readSTRef (solverNodeCount solver)
  -- Each set node of a merged cycle holds the set of its representative.
  tops <- fmap (U.fromListN nodeCount) $ forM [0 .. nodeCount - 1] $ \node -> do
    top <- representative solver node
    when (top /= node) (writeAt (solverSets solver) node =<< readAt (solverSets solver) top)
    pure top
  mergedCount <- readSTRef (solverMergedCount solver)
  locationCount <- readSTRef (solverLocationCount solver)
  sets <- V.freeze . MV.take nodeCount =<< readSTRef (solverSets solver)
  locationNodes <- V.freeze . MV.take locationCount =<< readSTRef (solverLocationNodes solver)
  iterations <- readSTRef (solverIterations solver)
  widenedCount <- readSTRef (solverWidenedCount solver)
  functions <- readSTRef (solverFunctions solver)
  evalNodes <- readSTRef (solverEvalNodes solver)
  statics <- readSTRef (solverStatics solver)
  let usesByFunction = MonoidMap.fromList [(grinFunctionName function, useCounts (grinFunctionBody function)) | function <- grinFunctions program]
      shared = sharedLocations sets tops locationNodes functions evalNodes variables usesByFunction (IntSet.fromList (Map.elems statics))
      captures = any (capturesContinuation . grinFunctionBody) (grinFunctions program)
      singleEntry
        | captures = IntSet.empty
        | otherwise = singleEntryThunks sets locationNodes functions shared locationCount
  pure
    PointsTo
      { resultSets = sets,
        resultRepresentatives = tops,
        resultLargeTags = maybe (PossibleTags Set.empty False) (locationsTags locationNodes) (sets V.!? largeNode),
        resultLocationNodes = locationNodes,
        resultVariables = variables,
        resultFunctionResults = Map.map (pointerResultNodes . functionResults) functions,
        resultSingleEntry = singleEntry,
        resultStats =
          PointsToStats
            { statsIterations = iterations,
              statsVariables = getSum (foldMap (Sum . Map.size) variables),
              statsSetNodes = nodeCount,
              statsLocations = locationCount,
              statsSharedLocations = IntSet.size shared,
              statsSingleEntryThunks = IntSet.size singleEntry,
              statsWidenedNodes = widenedCount,
              statsMergedNodes = mergedCount
            }
      }

-- | In place of a set node that is not there.
noNode :: Int
noNode = -1

newSolver :: Int -> ST s (Solver s)
newSolver limit = do
  let capacity = 1024
  Solver
    <$> newSTRef 0
    <*> (newSTRef =<< MV.replicate capacity IntSet.empty)
    <*> (newSTRef =<< MU.replicate capacity 0)
    <*> (newSTRef =<< MV.replicate capacity IntSet.empty)
    <*> newEdges capacity
    <*> (newSTRef =<< MU.replicate capacity 0)
    <*> (newSTRef =<< MU.replicate capacity 0)
    <*> (newSTRef =<< MU.replicate capacity False)
    <*> (newSTRef =<< MV.replicate capacity [])
    <*> (newSTRef =<< MU.replicate capacity False)
    <*> newWorklist
    <*> (newSTRef =<< MU.replicate capacity 0)
    <*> newSTRef U.empty
    <*> newSTRef 0
    <*> newSTRef 0
    <*> (newSTRef =<< MV.replicate capacity Map.empty)
    <*> (newSTRef =<< MU.replicate capacity False)
    <*> (newSTRef =<< MU.replicate capacity noNode)
    <*> (newSTRef =<< MV.replicate capacity Map.empty)
    <*> (newSTRef =<< MV.replicate capacity Map.empty)
    <*> newSTRef (Large Map.empty Map.empty (Just []) Nothing Nothing Nothing Map.empty)
    <*> newSTRef []
    <*> newSTRef 0
    <*> pure limit
    <*> newSTRef Map.empty
    <*> newSTRef Map.empty
    <*> newSTRef Map.empty
    <*> newSTRef Map.empty
    <*> (newSTRef =<< MU.replicate capacity 0)
    <*> newSTRef 0
    <*> newSTRef 0
    <*> newSTRef 0

-- | Make a vector hold at least the given number of elements. New elements
-- get the default value.
ensureSize :: STRef s (MV.MVector s a) -> a -> Int -> ST s ()
ensureSize ref def size = do
  vector <- readSTRef ref
  let capacity = MV.length vector
  when (size > capacity) $ do
    let capacity' = max size (2 * capacity)
    grown <- MV.grow vector (capacity' - capacity)
    MV.set (MV.slice capacity (capacity' - capacity) grown) def
    writeSTRef ref grown

ensureUnboxedSize :: (MU.Unbox a) => STRef s (MU.MVector s a) -> a -> Int -> ST s ()
ensureUnboxedSize ref def size = do
  vector <- readSTRef ref
  let capacity = MU.length vector
  when (size > capacity) $ do
    let capacity' = max size (2 * capacity)
    grown <- MU.grow vector (capacity' - capacity)
    MU.set (MU.slice capacity (capacity' - capacity) grown) def
    writeSTRef ref grown

newNode :: Solver s -> ST s Int
newNode solver = do
  node <- readSTRef (solverNodeCount solver)
  writeSTRef (solverNodeCount solver) (node + 1)
  ensureSize (solverSets solver) IntSet.empty (node + 1)
  ensureUnboxedSize (solverSetSizes solver) 0 (node + 1)
  ensureSize (solverDeltas solver) IntSet.empty (node + 1)
  ensureUnboxedSize (edgesFirst (solverEdges solver)) noEdge (node + 1)
  ensureSize (solverTriggers solver) [] (node + 1)
  ensureUnboxedSize (solverPredecessorCount solver) 0 (node + 1)
  ensureUnboxedSize (solverPredecessor solver) 0 (node + 1)
  ensureUnboxedSize (solverOwnInput solver) False (node + 1)
  ensureUnboxedSize (solverQueued solver) False (node + 1)
  ensureUnboxedSize (solverRepresentative solver) 0 (node + 1)
  ensureUnboxedSize (solverRank solver) 0 (node + 1)
  ranks <- readSTRef (solverRank solver)
  order <- readSTRef (solverOrder solver)
  MU.write ranks node (U.length order + node)
  representatives <- readSTRef (solverRepresentative solver)
  MU.write representatives node node
  pure node

newSlot :: Solver s -> GrinRep -> ST s Slot
newSlot solver runtimeRep = do
  node <- newNode solver
  pure (Slot node (pointerKind runtimeRep))

newLocation :: Solver s -> ST s Int
newLocation solver = do
  location <- readSTRef (solverLocationCount solver)
  writeSTRef (solverLocationCount solver) (location + 1)
  ensureSize (solverLocationNodes solver) Map.empty (location + 1)
  ensureUnboxedSize (solverIsValue solver) False (location + 1)
  ensureUnboxedSize (solverEvalResult solver) noNode (location + 1)
  ensureSize (solverShapes solver) Map.empty (location + 1)
  ensureSize (solverOverApplied solver) Map.empty (location + 1)
  pure location

-- | The location of one shape of partial application that an apply site
-- makes. The first application of that shape makes the location.
shapeLocation :: Solver s -> Int -> GrinNodeTag -> Int -> ST s Int
shapeLocation solver site tag fieldCount = do
  shapes <- readAt (solverShapes solver) site
  case Map.lookup (tag, fieldCount) shapes of
    Just location -> pure location
    Nothing -> do
      location <- newLocation solver
      writeAt (solverShapes solver) site (Map.insert (tag, fieldCount) location shapes)
      pure location

readAt :: STRef s (MV.MVector s a) -> Int -> ST s a
readAt ref index = do
  vector <- readSTRef ref
  MV.read vector index

writeAt :: STRef s (MV.MVector s a) -> Int -> a -> ST s ()
writeAt ref index value = do
  vector <- readSTRef ref
  MV.write vector index value

modifyAt :: STRef s (MV.MVector s a) -> Int -> (a -> a) -> ST s ()
modifyAt ref index f = do
  vector <- readSTRef ref
  old <- MV.read vector index
  let new = f old
  new `seq` MV.write vector index new

lookupFunction :: Solver s -> FunctionName -> ST s (Maybe FunctionInfo)
lookupFunction solver name = Map.lookup name <$> readSTRef (solverFunctions solver)

-- | The representative of a set node. The search makes each set node on
-- its path point at the representative.
representative :: Solver s -> Int -> ST s Int
representative solver node = do
  representatives <- readSTRef (solverRepresentative solver)
  let root current = do
        parent <- MU.read representatives current
        if parent == current then pure current else root parent
      compress top current =
        unless (current == top) $ do
          parent <- MU.read representatives current
          MU.write representatives current top
          compress top parent
  top <- root node
  compress top node
  pure top

-- | Add locations to the pending set of a set node. No edge gives them.
addLocations :: Solver s -> Int -> IntSet -> ST s ()
addLocations solver node0 locations = do
  node <- representative solver node0
  ownInput <- readSTRef (solverOwnInput solver)
  MU.write ownInput node True
  addPendingAt solver node locations

-- | Add locations to the pending set of a set node.
addPending :: Solver s -> Int -> IntSet -> ST s ()
addPending solver node0 locations = do
  node <- representative solver node0
  addPendingAt solver node locations

-- | Add locations to the pending set of a representative set node.
--
-- A queued set node takes the locations without a check: 'solve' removes
-- the locations that the node holds when it takes the node. Another set
-- node goes on the worklist only when a location is new to it.
addPendingAt :: Solver s -> Int -> IntSet -> ST s ()
addPendingAt solver node locations = do
  queued <- readSTRef (solverQueued solver)
  already <- MU.read queued node
  if already
    then modifyAt (solverDeltas solver) node (<> locations)
    else do
      current <- readAt (solverSets solver) node
      let new = locations `IntSet.difference` current
      unless (IntSet.null new) $ do
        writeAt (solverDeltas solver) node new
        MU.write queued node True
        enqueue solver node

addLocation :: Solver s -> Int -> Int -> ST s ()
addLocation solver node location = addLocations solver node (IntSet.singleton location)

-- | Every location of the first set node is a location of the second.
--
-- The set of the large node is always larger than the limit. Thus each of its
-- successors joins it, and only the escape set node stays a successor. A
-- successor does not get the set first: a set node that waits with a copy of
-- this set and with other locations has a set of its own. On the -O2 compile
-- of aihc, 900,000 set nodes join, and these sets were more than 9 GB.
addEdge :: Solver s -> Int -> Int -> ST s ()
addEdge solver from0 to0 = do
  from <- representative solver from0
  to <- representative solver to0
  if from == largeNode && to /= largeNode && to /= escapeNode
    then modifySTRef' (solverJoining solver) (to :)
    else unless (from == to) $ do
      isNew <- insertEdge (solverEdges solver) from to
      when isNew $ do
        modifySTRef' (solverEdgeCount solver) (+ 1)
        counts <- readSTRef (solverPredecessorCount solver)
        MU.modify counts (+ 1) to
        predecessors <- readSTRef (solverPredecessor solver)
        MU.write predecessors to from
        current <- readAt (solverSets solver) from
        unless (IntSet.null current) (addPendingAt solver to current)

edgeToSlot :: Solver s -> Int -> Slot -> ST s ()
edgeToSlot solver from slot =
  unless (slotKind slot == NotPointer) (addEdge solver from (slotNode slot))

addTrigger :: Solver s -> Int -> Trigger -> ST s ()
addTrigger solver node0 trigger = do
  node <- representative solver node0
  if node == largeNode
    then addLargeTrigger solver trigger
    else placeTrigger solver node trigger

-- | Add a trigger to a representative set node.
placeTrigger :: Solver s -> Int -> Trigger -> ST s ()
placeTrigger solver node trigger = do
  modifyAt (solverTriggers solver) node (trigger :)
  current <- readAt (solverSets solver) node
  seeLocations solver current trigger

-- | Add a trigger to the large node. The large node has many locations and
-- many triggers, thus the triggers of one kind share one trigger and its
-- result. This loses nothing: each of them sees the same locations. Only
-- the partial applications that they make have a common location.
addLargeTrigger :: Solver s -> Trigger -> ST s ()
addLargeTrigger solver trigger =
  case trigger of
    TriggerEval target -> do
      node <- shared largeEval (\node large -> large {largeEval = Just node}) TriggerEval
      addEdge solver node target
    TriggerCellRead target -> do
      node <- shared largeCellRead (\node large -> large {largeCellRead = Just node}) TriggerCellRead
      addEdge solver node target
    TriggerCellWrite value -> do
      node <- shared largeCellWrite (\node large -> large {largeCellWrite = Just node}) TriggerCellWrite
      addEdge solver value node
    TriggerCase byConstructor _ -> do
      forM_ (Map.toList byConstructor) $ \(name, binders) -> do
        fields <- readFields (GrinConstructor name 0) (length binders)
        zipWithM_ (edgeToSlot solver) fields binders
      whenUnknown
    TriggerFetch tag (ResultSlots slots) -> do
      fields <- readFields tag (length slots)
      zipWithM_ (edgeToSlot solver) fields slots
      whenUnknown
    -- The number of the fields is not known here.
    TriggerFetch _ (ResultMerged _) -> placeTrigger solver largeNode trigger
    TriggerApply _ arguments results -> do
      let key =
            ( map (map isJust) arguments,
              case results of
                ResultSlots slots -> Just [kindNumber (slotKind slot) | slot <- slots]
                ResultMerged _ -> Nothing
            )
      known <- Map.lookup key . largeApplies <$> readSTRef (solverLarge solver)
      (sharedArguments, sharedResults) <- case known of
        Just nodes -> pure nodes
        Nothing -> do
          sharedArguments <- mapM (mapM (traverse (const (newNode solver)))) arguments
          sharedResults <- case results of
            ResultSlots slots -> ResultSlots <$> mapM (\slot -> (\node -> Slot node (slotKind slot)) <$> newNode solver) slots
            ResultMerged _ -> ResultMerged <$> newNode solver
          site <- newLocation solver
          modifySTRef' (solverLarge solver) (\large -> large {largeApplies = Map.insert key (sharedArguments, sharedResults) (largeApplies large)})
          placeTrigger solver largeNode (TriggerApply site sharedArguments sharedResults)
          pure (sharedArguments, sharedResults)
      zipWithM_ (zipWithM_ (\argument node -> for_ ((,) <$> argument <*> node) (uncurry (addEdge solver)))) arguments sharedArguments
      flowResults solver sharedResults results
    TriggerEscape -> placeTrigger solver largeNode trigger
    TriggerLarge -> placeTrigger solver largeNode trigger
  where
    whenUnknown = do
      waiting <- largeUnknown <$> readSTRef (solverLarge solver)
      case waiting of
        Just triggers -> modifySTRef' (solverLarge solver) (\large -> large {largeUnknown = Just (trigger : triggers)})
        Nothing -> fireUnknown solver trigger
    kindNumber kind =
      case kind of
        NotPointer -> 0
        LiftedPointer -> 1
        UnliftedPointer -> 2
    shared field set make = do
      known <- field <$> readSTRef (solverLarge solver)
      case known of
        Just node -> pure node
        Nothing -> do
          node <- newNode solver
          modifySTRef' (solverLarge solver) (set node)
          placeTrigger solver largeNode (make node)
          pure node
    -- The set nodes of the first fields of all nodes with a tag.
    readFields tag count = do
      large <- readSTRef (solverLarge solver)
      case Map.lookup tag (largeFields large) of
        Just fields | length fields >= count -> pure fields
        known -> do
          more <- mapM (const (newNode solver)) [1 .. count - maybe 0 length known]
          let fields = fromMaybe [] known <> more
          modifySTRef' (solverLarge solver) (\old -> old {largeFields = Map.insert tag fields (largeFields old)})
          forM_ (Map.findWithDefault [] tag (largeLocations large)) (\location -> connectLargeFields solver location tag)
          pure fields

-- | Give the fields of a location of the large node to the common set nodes.
connectLargeFields :: Solver s -> Int -> GrinNodeTag -> ST s ()
connectLargeFields solver location tag = do
  requested <- Map.lookup tag . largeFields <$> readSTRef (solverLarge solver)
  for_ requested $ \targets -> do
    fields <- Map.lookup tag <$> readAt (solverLocationNodes solver) location
    for_ fields $ \nodes -> zipWithM_ (addEdge solver) nodes targets

-- | The set nodes of the fields of the node that a location holds. The
-- node gets its set nodes when the location is made, and a location holds
-- one node: a trigger that saw the location has seen all of it.
addNode :: Solver s -> Int -> GrinNodeTag -> Int -> ST s [Int]
addNode solver location tag fieldCount = do
  nodes <- readAt (solverLocationNodes solver) location
  case Map.lookup tag nodes of
    Just fields -> pure fields
    Nothing -> do
      unless (Map.null nodes) (error "points-to: a location holds one node")
      fields <- mapM (const (newNode solver)) [1 .. fieldCount]
      writeAt (solverLocationNodes solver) location (Map.insert tag fields nodes)
      valueFlags <- readSTRef (solverIsValue solver)
      MU.write valueFlags location $ case tag of
        GrinThunk {} -> False
        _ -> True
      pure fields

solve :: Solver s -> ST s ()
solve solver = do
  joinLarge solver
  checkCycles solver
  next <- dequeue solver
  case next of
    Nothing -> pure ()
    Just node -> do
      -- A set node of a merged cycle gave its pending locations to its
      -- representative.
      top <- representative solver node
      when (top == node) $ do
        queued <- readSTRef (solverQueued solver)
        MU.write queued node False
        delta <- readAt (solverDeltas solver) node
        writeAt (solverDeltas solver) node IntSet.empty
        current <- readAt (solverSets solver) node
        let new = delta `IntSet.difference` current
        unless (IntSet.null new) $ do
          modifySTRef' (solverIterations solver) (+ 1)
          (merged, size) <- mergedSet solver node current new
          if node /= escapeNode && node /= largeNode && size > solverWidenLimit solver
            then enlarge solver node new
            else spread solver merged size new [node]
      solve solver

-- | Give a set to the set nodes of the list. The last argument before the
-- list has the locations that are new to each of them.
--
-- A successor whose one input is this edge holds the same set at all times,
-- thus it gets the set here and does not go on the worklist. Most of the set
-- nodes that the solver took from the worklist were such successors. A
-- trigger can give another input to a successor that is in the list. Such a
-- successor then gets the locations as each other successor does.
spread :: Solver s -> IntSet -> Int -> IntSet -> [Int] -> ST s ()
spread solver set size new nodes =
  case nodes of
    [] -> pure ()
    node : rest -> do
      writeAt (solverSets solver) node set
      sizes <- readSTRef (solverSetSizes solver)
      MU.write sizes node size
      copies <- newSTRef []
      forSuccessors (solverEdges solver) node $ \successor0 -> do
        successor <- representative solver successor0
        copy <- isCopy successor
        if copy then modifySTRef' copies (successor :) else addPendingAt solver successor new
      triggers <- readAt (solverTriggers solver) node
      forM_ triggers (seeLocations solver new)
      waiting <- readSTRef copies
      spread solver set size new =<< foldM next rest waiting
  where
    next found successor = do
      copy <- isCopy successor
      if copy then pure (successor : found) else found <$ addPendingAt solver successor new
    isCopy successor = do
      counts <- readSTRef (solverPredecessorCount solver)
      count <- MU.read counts successor
      ownInputs <- readSTRef (solverOwnInput solver)
      ownInput <- MU.read ownInputs successor
      queued <- readSTRef (solverQueued solver)
      waiting <- MU.read queued successor
      pure (count == 1 && not ownInput && not waiting)

-- | Join the successors of the large node with it. A join can give the large
-- node more successors.
joinLarge :: Solver s -> ST s ()
joinLarge solver = do
  joining <- readSTRef (solverJoining solver)
  case joining of
    [] -> pure ()
    node : rest -> do
      writeSTRef (solverJoining solver) rest
      top <- representative solver node
      unless (top == largeNode) (enlarge solver top IntSet.empty)
      joinLarge solver

-- | Put a set node on the worklist. The solver takes the set nodes in
-- topological order, so a set node gets the locations of all its
-- predecessors before it gives them to its successors.
enqueue :: Solver s -> Int -> ST s ()
enqueue solver node = do
  ranks <- readSTRef (solverRank solver)
  rank <- MU.read ranks node
  insertRank (solverWorklist solver) rank

-- | Take the first set node from the worklist. The set nodes of a merged
-- cycle have one rank, and it gives their representative.
dequeue :: Solver s -> ST s (Maybe Int)
dequeue solver = do
  first <- takeFirstRank (solverWorklist solver)
  if first < 0
    then pure Nothing
    else do
      order <- readSTRef (solverOrder solver)
      pure $! Just $! if first < U.length order then U.unsafeIndex order first else first - U.length order

-- | The fewest new edges that start a search for cycles.
cycleSearchEdges :: Int
cycleSearchEdges = 4096

-- | Search for cycles of edges and merge each cycle into one set node. The
-- search starts when the number of edges doubled since the last
-- search, so the searches take time in proportion to the size of the
-- graph.
--
-- The set nodes of a cycle hold the same locations when the solver ends.
-- One set node in place of the cycle gets each location one time, and not
-- one time for each set node of the cycle.
checkCycles :: Solver s -> ST s ()
checkCycles solver = do
  edges <- readSTRef (solverEdgeCount solver)
  checked <- readSTRef (solverCheckedEdges solver)
  when (edges - checked >= max cycleSearchEdges checked) $ do
    writeSTRef (solverCheckedEdges solver) edges
    (components, order) <- cycles solver
    -- The queued set nodes have ranks of the last order.
    let takeAll taken = dequeue solver >>= maybe (pure taken) (\node -> takeAll (node : taken))
    waiting <- takeAll []
    -- Give each set node its rank in the new order.
    count <- readSTRef (solverNodeCount solver)
    ranks <- readSTRef (solverRank solver)
    forBelow count $ \node -> MU.write ranks node (U.length order + node)
    U.imapM_ (\rank node -> MU.write ranks node rank) order
    writeSTRef (solverOrder solver) order
    -- A merged set node takes the rank of its representative.
    forM_ components $ \members -> for_ (take 1 members) $ \target -> do
      rank <- MU.read ranks target
      forM_ members (\member -> MU.write ranks member rank)
    -- Put the queued set nodes in the new order.
    mapM_ (enqueue solver) waiting
    mapM_ (mergeCycle solver) components

-- | The cycles of the graph of representative set nodes, each in order of
-- its set nodes. The search is Tarjan's algorithm. The escape set node
-- is not in a cycle: the solver gives it special treatment.
cycles :: Solver s -> ST s ([[Int]], U.Vector Int)
cycles solver = do
  count <- readSTRef (solverNodeCount solver)
  indices <- MU.replicate count (-1 :: Int)
  lows <- MU.replicate count (0 :: Int)
  onStack <- MU.replicate count False
  counter <- newSTRef (0 :: Int)
  stackRef <- newSTRef []
  componentsRef <- newSTRef []
  orderRef <- newSTRef []
  representatives <- readSTRef (solverRepresentative solver)
  (starts, targets) <- sortedEdges solver count
  -- The position of the next edge of each set node.
  positions <- U.thaw (U.take count starts)
  -- The caller gives a representative set node.
  let eligible node = node /= escapeNode
      start node = do
        index <- readSTRef counter
        writeSTRef counter (index + 1)
        MU.write indices node index
        MU.write lows node index
        modifySTRef' stackRef (node :)
        MU.write onStack node True
      lower node value = do
        low <- MU.read lows node
        MU.write lows node (min low value)
      pop node = do
        stack <- readSTRef stackRef
        let (above, rest) = span (/= node) stack
            members = node : above
        writeSTRef stackRef (drop 1 rest)
        forM_ members (\member -> MU.write onStack member False)
        unless (null above) (modifySTRef' componentsRef (List.sort members :))
        modifySTRef' orderRef (minimum members :)
      -- The search of a set node, and the set nodes that wait for it.
      loop node outer = do
        position <- MU.read positions node
        if position < U.unsafeIndex starts (node + 1)
          then do
            MU.write positions node (position + 1)
            successor <- representative solver (U.unsafeIndex targets position)
            index <- MU.read indices successor
            if not (eligible successor) || successor == node
              then loop node outer
              else
                if index < 0
                  then start successor >> loop successor (node : outer)
                  else do
                    on <- MU.read onStack successor
                    when on (lower node index)
                    loop node outer
          else do
            low <- MU.read lows node
            index <- MU.read indices node
            when (low == index) (pop node)
            case outer of
              [] -> pure ()
              parent : rest -> lower parent low >> loop parent rest
  forBelow count $ \node -> do
    top <- MU.read representatives node
    index <- MU.read indices node
    when (top == node && eligible node && index < 0) (start node >> loop node [])
  (,) <$> (reverse <$> readSTRef componentsRef) <*> (U.fromList <$> readSTRef orderRef)

-- | The edges of all set nodes as two arrays: the position of the first
-- edge of each set node, and the successor of each edge. The edges of a set
-- node are in the order of their successors, so the search for cycles
-- does not depend on the order in which the solver found the edges. The
-- function sorts all edges by successor and then by set node. Each sort
-- counts, so it takes time in proportion to the number of edges.
sortedEdges :: Solver s -> Int -> ST s (U.Vector Int, U.Vector Int)
sortedEdges solver count = do
  let edges = solverEdges solver
      -- Change the number of edges for each key into the first position.
      accumulate counts = do
        total <- newSTRef 0
        forBelow (count + 1) $ \key -> do
          size <- MU.read counts key
          position <- readSTRef total
          MU.write counts key position
          writeSTRef total (position + size)
        readSTRef total
      place counts key = do
        position <- MU.read counts key
        MU.write counts key (position + 1)
        pure position
  bySuccessor <- MU.replicate (count + 1) 0
  byNode <- MU.replicate (count + 1) 0
  forBelow count $ \node -> forSuccessors edges node $ \successor -> do
    MU.modify bySuccessor (+ 1) successor
    MU.modify byNode (+ 1) node
  total <- accumulate bySuccessor
  _ <- accumulate byNode
  starts <- U.freeze byNode
  sources <- MU.new total
  successors <- MU.new total
  forBelow count $ \node -> forSuccessors edges node $ \successor -> do
    position <- place bySuccessor successor
    MU.write sources position node
    MU.write successors position successor
  targets <- MU.new total
  forBelow total $ \edge -> do
    node <- MU.read sources edge
    successor <- MU.read successors edge
    position <- place byNode node
    MU.write targets position successor
  (,) starts <$> U.unsafeFreeze targets

-- | Merge the set nodes of a cycle into the first of them. Each trigger
-- and each successor of a set node sees the locations of the cycle that
-- the set node did not have.
mergeCycle :: Solver s -> [Int] -> ST s ()
mergeCycle solver members =
  case members of
    [] -> pure ()
    -- The large node is the smallest set node of its cycle.
    target : others | target == largeNode -> forM_ others (\member -> enlarge solver member IntSet.empty)
    target : others -> do
      oldSets <- mapM (readAt (solverSets solver)) members
      oldSuccessors <- mapM (successorSet (solverEdges solver)) members
      oldTriggers <- mapM (readAt (solverTriggers solver)) members
      oldDeltas <- mapM (readAt (solverDeltas solver)) members
      queued <- readSTRef (solverQueued solver)
      representatives <- readSTRef (solverRepresentative solver)
      forM_ others $ \member -> do
        MU.write representatives member target
        MU.write queued member False
        writeAt (solverSets solver) member IntSet.empty
        writeAt (solverDeltas solver) member IntSet.empty
        clearEdges (solverEdges solver) member
        writeAt (solverTriggers solver) member []
      modifySTRef' (solverMergedCount solver) (+ length others)
      -- The set of the target is not the set of one predecessor.
      ownInputs <- readSTRef (solverOwnInput solver)
      MU.write ownInputs target True
      let memberSet = IntSet.fromList members
          union = IntSet.unions oldSets
          size = IntSet.size union
          pending = IntSet.unions oldDeltas
      clearEdges (solverEdges solver) target
      forSet_ (IntSet.unions oldSuccessors `IntSet.difference` memberSet) (replaceEdge (solverEdges solver) target)
      writeAt (solverTriggers solver) target (concat oldTriggers)
      targetQueued <- MU.read queued target
      writeAt (solverDeltas solver) target pending
      unless (targetQueued || IntSet.null pending) $ do
        MU.write queued target True
        enqueue solver target
      if size > solverWidenLimit solver
        then do
          -- 'enlarge' gives the set, the successors, and the triggers of the
          -- cycle to the large node.
          writeAt (solverSets solver) target union
          enlarge solver target IntSet.empty
        else do
          writeAt (solverSets solver) target union
          sizes <- readSTRef (solverSetSizes solver)
          MU.write sizes target size
          forM_ (zip3 oldSets oldSuccessors oldTriggers) $ \(old, successors, triggers) -> do
            let extra = union `IntSet.difference` old
            unless (IntSet.null extra) $ do
              forSet_ successors $ \successor -> addPending solver successor extra
              forM_ triggers (seeLocations solver extra)

-- | Do an action for each number from zero that is less than the given one.
forBelow :: Int -> (Int -> ST s ()) -> ST s ()
forBelow end action = go 0
  where
    go index = when (index < end) (action index >> go (index + 1))
{-# INLINE forBelow #-}

-- | Do an action for each member of a set, from the smallest. A left fold
-- of an 'IntSet' does not reverse the bits of each word, as a right fold
-- does.
forSet_ :: IntSet -> (Int -> ST s ()) -> ST s ()
forSet_ set action = IntSet.foldl' (\rest member -> rest >> action member) (pure ()) set

-- | The set of a set node after it gets new locations.
--
-- A set node whose one input is an edge from one predecessor holds the
-- set of that predecessor: the predecessor gave it each of its locations,
-- and nothing else gave it any. Such a node takes the set of its
-- predecessor as the same object, so a chain of copies holds one set.
-- Most set nodes of a whole program are such nodes, and their sets were
-- most of the memory of the solver.
mergedSet :: Solver s -> Int -> IntSet -> IntSet -> ST s (IntSet, Int)
mergedSet solver node current new = do
  counts <- readSTRef (solverPredecessorCount solver)
  count <- MU.read counts node
  ownInputs <- readSTRef (solverOwnInput solver)
  ownInput <- MU.read ownInputs node
  sizes <- readSTRef (solverSetSizes solver)
  if count == 1 && not ownInput
    then do
      predecessors <- readSTRef (solverPredecessor solver)
      predecessor <- representative solver =<< MU.read predecessors node
      (,) <$> readAt (solverSets solver) predecessor <*> MU.read sizes predecessor
    else do
      size <- MU.read sizes node
      pure (current <> new, size + IntSet.size new)

-- | Join a set node with the large node, which has the union of all sets
-- that are too large. The locations do not escape: the program is the only
-- code that uses them, and the triggers of the large node show each use.
-- The successors of a joined set node get the full set, thus they join too.
enlarge :: Solver s -> Int -> IntSet -> ST s ()
enlarge solver node new = do
  modifySTRef' (solverWidenedCount solver) (+ 1)
  locations <- readAt (solverSets solver) node
  pending <- readAt (solverDeltas solver) node
  successors <- successorSet (solverEdges solver) node
  triggers <- readAt (solverTriggers solver) node
  writeAt (solverSets solver) node IntSet.empty
  writeAt (solverDeltas solver) node IntSet.empty
  clearEdges (solverEdges solver) node
  writeAt (solverTriggers solver) node []
  queued <- readSTRef (solverQueued solver)
  MU.write queued node False
  representatives <- readSTRef (solverRepresentative solver)
  MU.write representatives node largeNode
  addLocations solver largeNode (IntSet.unions [locations, pending, new])
  forSet_ successors (addEdge solver largeNode)
  forM_ triggers (addLargeTrigger solver)

-- | A trigger sees the locations of a set for the first time.
--
-- An evaluation gives the locations of values as one set. Most of the
-- locations that an evaluation sees are values.
seeLocations :: Solver s -> IntSet -> Trigger -> ST s ()
seeLocations solver locations trigger =
  case trigger of
    TriggerEval target -> do
      valueFlags <- readSTRef (solverIsValue solver)
      let select location (values, others) = do
            isValue <- MU.read valueFlags location
            pure (if isValue then (location : values, others) else (values, location : others))
      (values, others) <- foldrM select ([], []) (IntSet.toAscList locations)
      case (values, others) of
        ([], _) -> pure ()
        (_, []) -> addLocations solver target locations
        _ -> addLocations solver target (IntSet.fromDistinctAscList values)
      forM_ others (seeLocation solver trigger)
    _ -> forSet_ locations (seeLocation solver trigger)

-- | A trigger sees a location for the first time.
seeLocation :: Solver s -> Trigger -> Int -> ST s ()
seeLocation solver trigger location
  | isUnknownLocation location = fireUnknown solver trigger
  | otherwise = do
      nodes <- readAt (solverLocationNodes solver) location
      forM_ (Map.toList nodes) (uncurry (fireNode solver trigger location))

fireNode :: Solver s -> Trigger -> Int -> GrinNodeTag -> [Int] -> ST s ()
fireNode solver trigger location tag fields =
  case trigger of
    TriggerEval target ->
      case tag of
        GrinThunk functionName -> do
          knownResults <- readSTRef (solverEvalResult solver)
          known <- MU.read knownResults location
          result <- if known == noNode then evalNode solver functionName else pure known
          when (known == noNode) (MU.write knownResults location result)
          addEdge solver result target
        _ -> addLocation solver target location
    TriggerCase byConstructor _ ->
      case tag of
        GrinConstructor name 0
          | Just binders <- Map.lookup name byConstructor -> zipWithM_ (edgeToSlot solver) fields binders
        _ -> pure ()
    TriggerApply site arguments results -> applyNode solver site arguments results tag fields
    TriggerFetch expected results ->
      when (tag == expected) $
        case results of
          ResultSlots slots -> zipWithM_ (edgeToSlot solver) fields slots
          ResultMerged merged -> forM_ fields (\field -> addEdge solver field merged)
    -- Only a cell can get to an operation on a cell. The large node also
    -- gives other locations.
    TriggerCellRead target -> when (tag == cellTag) (forM_ fields (\field -> addEdge solver field target))
    -- Of a weak object, the program can only write the last field.
    TriggerCellWrite value -> when (isMutableTag tag) (forM_ (take 1 (reverse fields)) (addEdge solver value))
    TriggerEscape -> escapeNode' solver tag fields
    TriggerLarge -> do
      modifySTRef' (solverLarge solver) (\large -> large {largeLocations = Map.insertWith (<>) tag [location] (largeLocations large)})
      connectLargeFields solver location tag

-- | A trigger sees a location that the program cannot see.
fireUnknown :: Solver s -> Trigger -> ST s ()
fireUnknown solver trigger =
  case trigger of
    TriggerEval target -> addLocation solver target unknownValueLocation
    TriggerCase _ binders -> mapM_ (unknownSlot solver) binders
    TriggerApply _ arguments results -> do
      forM_ (concatMap catMaybes arguments) $ \argument -> addEdge solver argument escapeNode
      -- The code of an unknown closure can raise any value.
      addLocation solver raisedNode unknownLocation
      unknownResults solver results
    TriggerFetch _ results -> unknownResults solver results
    TriggerCellRead target -> addLocation solver target unknownLocation
    TriggerCellWrite value -> addEdge solver value escapeNode
    TriggerEscape -> pure ()
    TriggerLarge -> do
      waiting <- largeUnknown <$> readSTRef (solverLarge solver)
      modifySTRef' (solverLarge solver) (\large -> large {largeUnknown = Nothing})
      forM_ (concat waiting) (fireUnknown solver)

-- | Apply argument groups to one location. A closure takes as many groups as
-- it has stages left. When it takes all its stages before the groups end,
-- its result gets the other groups.
applyNode :: Solver s -> Int -> [[Maybe Int]] -> Results -> GrinNodeTag -> [Int] -> ST s ()
applyNode solver site groups results tag fields =
  case tag of
    GrinClosure functionName layouts@(_ : _) -> do
      known <- lookupFunction solver functionName
      let (supplied, extra) = splitAt (length layouts) groups
          arguments = concat supplied
          remaining = drop (length groups) layouts
      case known of
        Nothing -> do
          forM_ (fields <> concatMap catMaybes groups) $ \node -> addEdge solver node escapeNode
          unknownResults solver results
        Just info
          | null remaining -> do
              zipWithM_ (\value slot -> for_ value (\node -> edgeToSlot solver node slot)) (map Just fields <> arguments) (functionParameters info)
              if null extra
                then flowResults solver (functionResults info) results
                else overApply solver site tag (length extra) $ \applied -> do
                  flowResults solver (functionResults info) (ResultMerged applied)
                  addTrigger solver applied (TriggerApply site extra results)
          | otherwise -> grow arguments (GrinClosure functionName remaining)
    GrinConstructor name remaining
      | remaining >= length groups -> grow (concat groups) (GrinConstructor name (remaining - length groups))
    _ -> pure ()
  where
    grow arguments grown = do
      shape <- shapeLocation solver site grown (length fields + length arguments)
      grownFields <- addNode solver shape grown (length fields + length arguments)
      zipWithM_ (addEdge solver) fields grownFields
      zipWithM_ (\value field -> for_ value (\node -> addEdge solver node field)) arguments (drop (length fields) grownFields)
      addLocationResult solver results shape

-- | The set node of the result of the closures of one shape at an apply
-- site that gives them more argument groups than they take. The other
-- groups go to the result. Each closure of the shape calls the same
-- function, so they all give the same result, and the first closure makes
-- the set node and its constraints. A set node for each closure location
-- repeated the same result set and the same trigger for each of them. On
-- a program that passes many closures of one function to one site, those
-- copies were most of the set nodes and the memory of the solver.
--
-- One site can get the same shape with a different number of other groups:
-- as its operand, and as the result of a part of its groups. Thus the number
-- is a part of the key.
overApply :: Solver s -> Int -> GrinNodeTag -> Int -> (Int -> ST s ()) -> ST s ()
overApply solver site tag extraCount connect = do
  applied <- readAt (solverOverApplied solver) site
  unless (Map.member (tag, extraCount) applied) $ do
    node <- newNode solver
    writeAt (solverOverApplied solver) site (Map.insert (tag, extraCount) node applied)
    connect node

-- | A location escapes: code that the program cannot see can read its
-- fields, apply it, or evaluate it.
escapeNode' :: Solver s -> GrinNodeTag -> [Int] -> ST s ()
escapeNode' solver tag fields = do
  forM_ fields $ \field -> addEdge solver field escapeNode
  -- Code that the program cannot see can write any value to a cell.
  when (isMutableTag tag) (forM_ fields (\field -> addLocation solver field unknownLocation))
  case tag of
    GrinClosure functionName _ -> do
      known <- lookupFunction solver functionName
      for_ known $ \info -> do
        let parameters = functionParameters info
        zipWithM_ (edgeToSlot solver) fields parameters
        mapM_ (unknownSlot solver) (drop (length fields) parameters)
        escapeResults solver (functionResults info)
    GrinThunk functionName -> do
      known <- lookupFunction solver functionName
      for_ known (escapeResults solver . functionResults)
    GrinConstructor {} -> pure ()

-- | The set node of the results of the evaluation of a thunk of a function.
evalNode :: Solver s -> FunctionName -> ST s Int
evalNode solver functionName = do
  existing <- Map.lookup functionName <$> readSTRef (solverEvalNodes solver)
  case existing of
    Just node -> pure node
    Nothing -> do
      node <- newNode solver
      modifySTRef' (solverEvalNodes solver) (Map.insert functionName node)
      known <- lookupFunction solver functionName
      case known of
        Nothing -> addLocation solver node unknownValueLocation
        Just info ->
          case functionResults info of
            ResultSlots slots -> forM_ [slot | slot <- slots, slotKind slot /= NotPointer] $ \slot -> addTrigger solver (slotNode slot) (TriggerEval node)
            ResultMerged merged -> addTrigger solver merged (TriggerEval node)
      pure node

unknownSlot :: Solver s -> Slot -> ST s ()
unknownSlot solver slot =
  case slotKind slot of
    NotPointer -> pure ()
    LiftedPointer -> addLocation solver (slotNode slot) unknownLocation
    UnliftedPointer -> addLocation solver (slotNode slot) unknownValueLocation

unknownResults :: Solver s -> Results -> ST s ()
unknownResults solver results =
  case results of
    ResultSlots slots -> mapM_ (unknownSlot solver) slots
    ResultMerged merged -> addLocation solver merged unknownLocation

escapeResults :: Solver s -> Results -> ST s ()
escapeResults solver results =
  case results of
    ResultSlots slots -> forM_ slots $ \slot -> unless (slotKind slot == NotPointer) (addEdge solver (slotNode slot) escapeNode)
    ResultMerged merged -> addEdge solver merged escapeNode

-- | The results of a callee go to the results of a call site.
flowResults :: Solver s -> Results -> Results -> ST s ()
flowResults solver source target =
  case (source, target) of
    (ResultSlots sources, ResultSlots targets) -> zipWithM_ (\from to -> unless (slotKind from == NotPointer) (edgeToSlot solver (slotNode from) to)) sources targets
    (ResultSlots sources, ResultMerged merged) -> forM_ sources $ \from -> unless (slotKind from == NotPointer) (addEdge solver (slotNode from) merged)
    (ResultMerged merged, ResultSlots targets) -> forM_ targets (edgeToSlot solver merged)
    (ResultMerged from, ResultMerged to) -> addEdge solver from to

-- | A location is the one pointer result of an expression.
addLocationResult :: Solver s -> Results -> Int -> ST s ()
addLocationResult solver results location =
  case results of
    ResultSlots slots ->
      case [slot | slot <- slots, slotKind slot /= NotPointer] of
        slot : _ -> addLocation solver (slotNode slot) location
        [] -> pure ()
    ResultMerged merged -> addLocation solver merged location

-- | The set node that receives the pointer result of an evaluation.
evalTarget :: Solver s -> Results -> ST s Int
evalTarget solver results =
  case results of
    ResultMerged merged -> pure merged
    ResultSlots slots ->
      case [slot | slot <- slots, slotKind slot /= NotPointer] of
        [slot] -> pure (slotNode slot)
        pointers -> do
          node <- newNode solver
          forM_ pointers (edgeToSlot solver node)
          pure node

-- | The set node of a value. A literal has none.
valueNode :: Solver s -> Map GrinVar Int -> GrinValue -> ST s (Maybe Int)
valueNode solver vars value =
  case value of
    GrinVarValue var ->
      case Map.lookup var vars of
        Just node -> pure (Just node)
        -- Lowering can leave a global as a free variable.
        Nothing -> Just <$> globalNode solver (grinVarName var)
    GrinGlobalValue name -> Just <$> globalNode solver name
    GrinLitValue {} -> pure Nothing

-- | One set node for each global name that the program refers to.
globalNode :: Solver s -> Text -> ST s Int
globalNode solver name = do
  existing <- Map.lookup name <$> readSTRef (solverGlobalNodes solver)
  case existing of
    Just node -> pure node
    Nothing -> do
      node <- newNode solver
      modifySTRef' (solverGlobalNodes solver) (Map.insert name node)
      statics <- readSTRef (solverStatics solver)
      addLocation solver node (Map.findWithDefault unknownLocation name statics)
      pure node

flowValue :: Solver s -> Map GrinVar Int -> GrinValue -> Slot -> ST s ()
flowValue solver vars value slot
  | slotKind slot == NotPointer = pure ()
  | pointerKind (grinValueRuntimeRep value) == NotPointer = pure ()
  | otherwise = do
    source <- valueNode solver vars value
    for_ source $ \node -> addEdge solver node (slotNode slot)

escapeValue :: Solver s -> Map GrinVar Int -> GrinValue -> ST s ()
escapeValue solver vars value =
  when (pointerKind (grinValueRuntimeRep value) /= NotPointer) $ do
    source <- valueNode solver vars value
    for_ source $ \node -> addEdge solver node escapeNode

-- | A thunk gives its fields to the parameters of its function. The
-- analysis does this when the thunk is made, not when it is evaluated.
connectThunk :: Solver s -> GrinNodeTag -> [Int] -> ST s ()
connectThunk solver tag fields =
  case tag of
    GrinThunk functionName -> do
      known <- lookupFunction solver functionName
      case known of
        Just info -> zipWithM_ (edgeToSlot solver) fields (functionParameters info)
        Nothing -> forM_ fields $ \field -> addEdge solver field escapeNode
    _ -> pure ()

-- | Generate the constraints of one expression. The result goes to the
-- given results.
generateExpr :: Solver s -> STRef s (Map GrinVar Int) -> Results -> GrinExpr -> ST s ()
generateExpr solver varsRef results expression =
  case expression of
    GrinConstant values -> do
      vars <- readSTRef varsRef
      case results of
        ResultSlots slots -> zipWithM_ constantTo values slots
          where
            constantTo value slot
              | pointerKind (grinValueRuntimeRep value) == NotPointer = unknownSlot solver slot
              | otherwise = flowValue solver vars value slot
        ResultMerged merged -> forM_ values $ \value -> flowValue solver vars value (Slot merged LiftedPointer)
    GrinBind [] valueExpression body
      | isJust (forwardedResultUses body) -> generateExpr solver varsRef results valueExpression
    GrinBind vars valueExpression body -> do
      slots <- mapM bindVar vars
      generateExpr solver varsRef (ResultSlots slots) valueExpression
      generateExpr solver varsRef results body
    GrinStore node -> do
      location <- storeNode node
      addLocationResult solver results location
    GrinStoreRec bindings body -> do
      slots <- mapM (bindVar . fst) bindings
      forM_ (zip slots bindings) $ \(slot, (_, node)) -> do
        location <- storeNode node
        addLocation solver (slotNode slot) location
      generateExpr solver varsRef results body
    GrinEval _ _ value -> do
      target <- evalTarget solver results
      withValue value (\node -> addTrigger solver node (TriggerEval target))
    GrinFetch tag value -> withValue value (\node -> addTrigger solver node (TriggerFetch tag results))
    GrinCall _ functionName arguments -> do
      vars <- readSTRef varsRef
      known <- lookupFunction solver functionName
      case known of
        Just info -> do
          zipWithM_ (flowValue solver vars) arguments (functionParameters info)
          flowResults solver (functionResults info) results
        Nothing -> do
          mapM_ (escapeValue solver vars) arguments
          unknownResults solver results
    GrinPrimitiveCall _ name arguments -> do
      vars <- readSTRef varsRef
      argumentNodes <- mapM (valueNode solver vars) [argument | argument <- arguments, pointerKind (grinValueRuntimeRep argument) /= NotPointer]
      let known = catMaybes argumentNodes
          runAction action target = do
            evaluated <- newNode solver
            site <- newLocation solver
            addTrigger solver evaluated (TriggerApply site [[]] target)
            addTrigger solver action (TriggerEval evaluated)
          newCell = do
            location <- newLocation solver
            fields <- addNode solver location cellTag 1
            forM_ fields $ \field -> forM_ known (\value -> addEdge solver value field)
            addLocationResult solver results location
          readCell reference = do
            target <- evalTarget solver results
            addTrigger solver reference (TriggerCellRead target)
      case (primitiveEffect name, argumentNodes) of
        (Just CellNew, _) | length known == length argumentNodes -> newCell
        (Just WeakNew, [Just _, Just value, Just finalizer, Just foreignFinalizers]) -> do
          location <- newLocation solver
          fields <- addNode solver location weakTag 3
          zipWithM_ (addEdge solver) [value, finalizer, foreignFinalizers] fields
          addLocationResult solver results location
          addLocation solver weakNode location
        (Just WeakRead, [Just weak]) -> do
          target <- evalTarget solver results
          other <- newNode solver
          let selected = case drop 1 arguments of
                [GrinLitValue (GrinLitInt _ field)] -> [toInteger field]
                _ -> [0, 1, 2]
              slots = [Slot (if field `elem` selected then target else other) LiftedPointer | field <- [0 .. 2]]
          addTrigger solver weak (TriggerFetch weakTag (ResultSlots slots))
        (Just WeakWrite, Just weak : _ : _) -> do
          for_ (last argumentNodes) (addTrigger solver weak . TriggerCellWrite)
          unknownResults solver results
        (Just WeakTake, []) -> do
          target <- evalTarget solver results
          addEdge solver weakNode target
        (Just CellRead, [Just reference]) -> readCell reference
        (Just CellWrite, Just reference : _ : _) ->
          for_ (last argumentNodes) (addTrigger solver reference . TriggerCellWrite)
        (Just CellSwap, Just reference : _ : _) -> do
          for_ (last argumentNodes) (addTrigger solver reference . TriggerCellWrite)
          readCell reference
        (Just CellCopy, [Just source, Just target]) -> do
          values <- newNode solver
          addTrigger solver source (TriggerCellRead values)
          addTrigger solver target (TriggerCellWrite values)
        (Just CellAlias, Just reference : _) -> do
          forM_ (drop 1 known) (addTrigger solver reference . TriggerCellWrite)
          target <- evalTarget solver results
          addEdge solver reference target
        (Just RunThread, [Just action]) -> do
          dropped <- newNode solver
          runAction action (ResultMerged dropped)
          unknownResults solver results
        (Just EvaluateValue, [Just evaluated]) -> do
          dropped <- newNode solver
          addTrigger solver evaluated (TriggerEval dropped)
          unknownResults solver results
        (Just RunAction, [Just action]) -> runAction action results
        (Just KeepAction, [Just action]) -> do
          addEdge solver action keptNode
          dropped <- newNode solver
          runAction action (ResultMerged dropped)
          unknownResults solver results
        (Just RaiseLast, _ : _) -> do
          for_ (last argumentNodes) (\exception -> addEdge solver exception raisedNode)
          unless (name == "raise#" || name == "raiseIO#") (unknownResults solver results)
        (Just NoEffect, _) -> unknownResults solver results
        _ -> unknownCall arguments
    GrinApply _ function arguments -> do
      vars <- readSTRef varsRef
      site <- newLocation solver
      argumentNodes <- mapM (mapM (valueNode solver vars)) arguments
      withValue function (\node -> addTrigger solver node (TriggerApply site argumentNodes results))
    GrinForward -> pure ()
    GrinExit {} -> pure ()
    GrinCase scrutinee binder alternatives -> do
      vars <- readSTRef varsRef
      binderSlot <- bindVar binder
      flowValue solver vars scrutinee binderSlot
      alternativeSlots <- forM alternatives (mapM bindVar . grinAltBinders)
      -- The binders of a default alternative are the scrutinee itself.
      forM_ (zip alternatives alternativeSlots) $ \(alternative, slots) ->
        when (grinAltCon alternative == GrinDefaultAlt) $ mapM_ (flowValue solver vars scrutinee) slots
      when (pointerKind (grinValueRuntimeRep scrutinee) /= NotPointer) $ do
        let dataSlots = [(name, slots) | (alternative, slots) <- zip alternatives alternativeSlots, GrinDataAlt name _ <- [grinAltCon alternative]]
            byConstructor = Map.fromListWith (\_ first -> first) dataSlots
        withValue scrutinee (\node -> addTrigger solver node (TriggerCase byConstructor (concatMap snd dataSlots)))
      forM_ alternatives $ \alternative -> generateExpr solver varsRef results (grinAltRhs alternative)
    GrinThrow exception -> do
      vars <- readSTRef varsRef
      flowValue solver vars exception (Slot raisedNode LiftedPointer)
    -- The runtime evaluates the action and applies it to the state. When
    -- the action raises, the runtime evaluates the handler and applies it
    -- to the exception and the state.
    GrinCatch _ action handler state -> do
      vars <- readSTRef varsRef
      stateNodes <- mapM (valueNode solver vars) state
      forM_ [(action, stateNodes), (handler, Just raisedNode : stateNodes)] $ \(function, group) -> do
        evaluated <- newNode solver
        site <- newLocation solver
        addTrigger solver evaluated (TriggerApply site [group] results)
        withValue function (\node -> addTrigger solver node (TriggerEval evaluated))
    GrinForeignCallExpr _ arguments -> unknownCall arguments
    -- 'supportedExpr' excludes the other forms.
    _ -> pure ()
  where
    bindVar var = do
      slot <- newSlot solver (grinVarRuntimeRep var)
      modifySTRef' varsRef (Map.insert var (slotNode slot))
      pure slot
    -- An address or a word that the program changes to an object with a
    -- coercion can be any object.
    withValue value action
      | pointerKind (grinValueRuntimeRep value) == NotPointer = do
          node <- newNode solver
          addLocation solver node unknownLocation
          action node
      | otherwise = do
          vars <- readSTRef varsRef
          node <- valueNode solver vars value
          for_ node action
    unknownCall arguments = do
      vars <- readSTRef varsRef
      mapM_ (escapeValue solver vars) arguments
      unknownResults solver results
    storeNode (GrinNode tag fields) = do
      vars <- readSTRef varsRef
      location <- newLocation solver
      fieldNodes <- addNode solver location tag (length fields)
      zipWithM_ (\field fieldNode -> flowValue solver vars field (Slot fieldNode (pointerKind (grinValueRuntimeRep field)))) fields fieldNodes
      connectThunk solver tag fieldNodes
      pure location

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

-- | The number of times each variable can be used in one run of an
-- expression. Alternatives of a case add the largest count of any of them.
-- A case binder and the binders of a default alternative are other names for
-- the scrutinee, so their uses are uses of the scrutinee.
useCounts :: GrinExpr -> MonoidMap GrinVar (Sum Int)
useCounts expression =
  case expression of
    GrinBind _ valueExpression body -> useCounts valueExpression <> useCounts body
    GrinStoreRec bindings body -> valueUses (concatMap (grinNodeFields . snd) bindings) <> useCounts body
    GrinCase scrutinee binder alternatives ->
      let alternativeCounts = [(alternative, useCounts (grinAltRhs alternative)) | alternative <- alternatives]
          aliasUses (alternative, counts) =
            MonoidMap.get binder counts
              + case grinAltCon alternative of
                GrinDefaultAlt -> sum [MonoidMap.get var counts | var <- grinAltBinders alternative]
                _ -> 0
          scrutineeUses = 1 + maximum (0 : map aliasUses alternativeCounts)
          branches = List.foldl' (MonoidMap.unionWith max) MonoidMap.empty (map snd alternativeCounts)
       in valueUsesTimes scrutineeUses scrutinee <> branches
    _ -> valueUses (exprValues expression)
  where
    valueUses values = Occurrences.count [var | GrinVarValue var <- values]
    valueUsesTimes count value =
      case value of
        GrinVarValue var -> MonoidMap.singleton var count
        _ -> MonoidMap.empty

-- | The locations that two references can reach.
--
-- The closure takes each set one time. Most set nodes of a large program have
-- the large node as their representative, and its set can have hundreds of
-- thousands of locations. A union for each set node took 102 s on the -O2
-- compile of aihc, and this closure takes 3 s.
sharedLocations ::
  V.Vector IntSet ->
  U.Vector Int ->
  V.Vector (Map GrinNodeTag [Int]) ->
  Map FunctionName FunctionInfo ->
  Map FunctionName Int ->
  MonoidMap FunctionName (Map GrinVar Int) ->
  MonoidMap FunctionName (MonoidMap GrinVar (Sum Int)) ->
  IntSet ->
  IntSet
sharedLocations sets tops locationNodes functions evalNodes variables uses statics =
  close IntSet.empty IntSet.empty statics seeds
  where
    setOf node = fromMaybe IntSet.empty (sets V.!? node)
    representatives nodes = IntSet.fromList [fromMaybe node (tops U.!? node) | node <- nodes]
    -- The set nodes whose locations are all shared.
    seeds =
      representatives
        ( escapeNode
            -- Each handler that catches a raised value gets one more
            -- reference to it.
            : raisedNode
            -- The runtime applies such an action any number of times.
            : keptNode
            -- A cell keeps its value, and each read gives one more
            -- reference to it.
            : [ field
              | nodes <- V.toList locationNodes,
                fields <- Map.elems (Map.filterWithKey (\tag _ -> isMutableTag tag) nodes),
                field <- fields
              ]
              <> [ node
                 | (functionName, counts) <- MonoidMap.toList uses,
                   let nodes = MonoidMap.get functionName variables,
                   (var, count) <- MonoidMap.toList counts,
                   count >= 2,
                   Just node <- [Map.lookup var nodes]
                 ]
        )
    -- The closure goes in steps. Each step adds the locations that are new
    -- and gets the set nodes that they reach.
    close shared seen locations nodes
      | IntSet.null new = shared
      | otherwise = close (shared `IntSet.union` new) (seen `IntSet.union` nodes) IntSet.empty (reached `IntSet.difference` seen `IntSet.difference` nodes)
      where
        frontier = IntSet.foldl' (\found node -> found `IntSet.union` setOf node) locations nodes
        new = IntSet.filter (not . isUnknownLocation) (frontier `IntSet.difference` shared)
        reached = representatives (concatMap reach (IntSet.toList new))
    reach location = concat [fields <> thunkResults tag | (tag, fields) <- Map.toList (fromMaybe Map.empty (locationNodes V.!? location))]
    -- A shared thunk keeps its result after its update, so the result has
    -- a reference from the thunk and one from each evaluation.
    thunkResults tag =
      case tag of
        GrinThunk functionName ->
          maybe [] pure (Map.lookup functionName evalNodes) <> maybe [] (pointerResultNodes . functionResults) (Map.lookup functionName functions)
        _ -> []

-- | The thunk locations that one evaluation at most enters, and whose
-- function gives a value in weak-head normal form. Only such a thunk can go
-- without an update frame: nothing evaluates its result again.
singleEntryThunks :: V.Vector IntSet -> V.Vector (Map GrinNodeTag [Int]) -> Map FunctionName FunctionInfo -> IntSet -> Int -> IntSet
singleEntryThunks sets locationNodes functions shared locationCount =
  IntSet.fromList
    [ location
    | location <- [0 .. locationCount - 1],
      not (isUnknownLocation location),
      not (IntSet.member location shared),
      [GrinThunk functionName] <- [Map.keys (fromMaybe Map.empty (locationNodes V.!? location))],
      Just info <- [Map.lookup functionName functions],
      all (all (isValueLocation locationNodes) . IntSet.toList . setOf) (pointerResultNodes (functionResults info))
    ]
  where
    setOf node = fromMaybe IntSet.empty (sets V.!? node)

-- | Whether a location only holds nodes in weak-head normal form. A value
-- node is never updated, so a pointer to it stays in weak-head normal form.
isValueLocation :: V.Vector (Map GrinNodeTag [Int]) -> Int -> Bool
isValueLocation locationNodes location
  | location == unknownValueLocation = True
  | location == unknownLocation = False
  | otherwise =
      case locationNodes V.!? location of
        Just nodes -> not (Map.null nodes) && all isValueTag (Map.keys nodes)
        Nothing -> False
  where
    isValueTag tag =
      case tag of
        GrinThunk {} -> False
        _ -> True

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
      let vars = MonoidMap.get (grinFunctionName function) (resultVariables analysis)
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
          | Just locations <- locationsOf value,
            all isValue (IntSet.toList locations),
            runtimeRepComponents runtimeRep == [grinVarRuntimeRep var] -> do
              count (\counts -> counts {rewritesEvaluatedEvals = rewritesEvaluatedEvals counts + 1})
              pure (GrinConstant [value])
          | Just locations <- locationsOf value,
            all (\location -> isValue location || isSingleEntry location) (IntSet.toList locations),
            any isSingleEntry (IntSet.toList locations) -> do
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
    setOf node = fromMaybe IntSet.empty (resultSets analysis V.!? node)
    -- The locations of a variable, when the analysis knows them all.
    locationsOf value =
      case value of
        GrinVarValue var
          | Just node <- Map.lookup var vars,
            let locations = setOf node,
            not (IntSet.null locations),
            not (IntSet.member unknownLocation locations) ->
              Just locations
        _ -> Nothing
    isValue = isValueLocation (resultLocationNodes analysis)
    isSingleEntry location = IntSet.member location (resultSingleEntry analysis)
    nodesOf location = fromMaybe Map.empty (resultLocationNodes analysis V.!? location)
    -- The alternatives that a constructor of the scrutinee can select.
    liveAlternatives scrutinee alternatives = do
      locations <- locationsOf scrutinee
      guard (not (IntSet.member unknownValueLocation locations))
      names <- fmap concat $ forM (IntSet.toList locations) $ \location ->
        forM (Map.keys (nodesOf location)) $ \case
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
      locations <- locationsOf function
      guard (not (IntSet.member unknownValueLocation locations))
      let tags = filter (not . isSaturatedConstructor) (concatMap (Map.keys . nodesOf) (IntSet.toList locations))
      case List.nub tags of
        [tag@GrinClosure {}] -> Just tag
        _ -> Nothing
    count f = modify' (\state -> state {rewriteCounts = f (rewriteCounts state)})
    freshLike parameter = do
      state <- get
      put state {rewriteNextUnique = rewriteNextUnique state + 1}
      pure parameter {grinVarUnique = rewriteNextUnique state}

