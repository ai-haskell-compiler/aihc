{-# LANGUAGE BangPatterns #-}

-- | The constraint graph of the points-to analysis, as arrays of numbers.
--
-- A set node, a location, a tag, a function, and an apply site each have a
-- number. An array has a record of some numbers for each of them. This
-- module has the layout of the records, and the functions that add to the
-- graph from one thread.
--
-- Each set node belongs to one of 'partitionCount' partitions. In a phase of
-- the solver, each partition writes only its own data and reads the data of
-- the phase before. See "Aihc.Grin.PointsTo.Solver".
module Aihc.Grin.PointsTo.Graph
  ( -- * The graph
    Graph (..),
    Partition (..),
    newGraph,
    partition,
    partitionCount,
    sequentialPart,
    ownerOf,

    -- * The special set nodes and locations
    escapeNode,
    largeNode,
    raisedNode,
    keptNode,
    weakNode,
    emptyNode,
    unknownLocation,
    unknownValueLocation,

    -- * Records
    Field,
    fieldPosition,
    readField,
    writeField,
    nodeParent,
    nodeSet,
    nodeSize,
    nodeSeen,
    nodeEdges,
    nodeEdgeCount,
    nodeTriggers,
    nodeMessages,
    locationTag,
    locationFields,
    locationResult,
    locationNext,
    tagKind,
    tagStages,
    tagFunction,
    tagAfterGroup,
    tagLargeFields,
    tagLargeFieldCount,
    tagLargeLocations,
    functionParameters,
    functionResults,
    isValue,
    isUnknown,
    noTag,
    none,

    -- * The kinds of tags
    thunkTag,
    closureTag,
    constructorTag,
    cellKindTag,
    weakKindTag,

    -- * Counters
    Counter,
    readCounter,
    addCounter,
    setCounter,
    nodeCounter,
    locationCounter,
    checkedEdgesCounter,
    widenedCounter,
    mergedCounter,
    largeTagsCounter,
    largeSitesCounter,
    largeGroupsCounter,
    edgeCounter,
    visitCounter,
    addPartitionCounter,
    sumPartitionCounter,

    -- * Steps on one thread
    newNode,
    newLocation,
    setLocation,
    newTag,
    newFunction,
    ResultNodes (..),
    addResults,
    Site (..),
    newSite,
    readSite,
    addOperands,
    addEdge,
    addLocation,
    representative,
    addSuccessor,
    pair,
    upper,
    lower,
    signedLower,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Control.Monad (replicateM, unless, when)
import Data.Bits (unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.IORef (IORef, newIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, smallArrayFromListN)

-- | The data that one producer writes: a partition, or the steps between the
-- phases.
data Partition = Partition
  { -- | The sets of the set nodes of the partition. The locations of a set
    -- have no order. A new location comes after the old ones, thus the last
    -- part of a set is also the list of its new locations.
    partitionSets :: !Pool,
    -- | The successors of the set nodes of the partition.
    partitionEdges :: !Pool,
    -- | The same edges, each as one number.
    partitionEdgeSet :: !Table,
    -- | Lists of locations that are not a part of a set.
    partitionLists :: !Buffer,
    -- | The messages to each partition. A message gives a list of locations
    -- to a set node. Its first word has the set node and the length of the
    -- list. Its second word has the place of the list.
    partitionMessages :: !(SmallArray Buffer),
    -- | The new edges for the partition of their first set node, each as one
    -- number.
    partitionNewEdges :: !(SmallArray Buffer),
    -- | The set nodes with new locations.
    partitionActive :: !Buffer,
    -- | The set nodes that must join the large node.
    partitionJoining :: !Buffer,
    -- | The work that makes set nodes or locations.
    partitionRequests :: !Buffer,
    -- | The closure tags that each apply site of the partition applied.
    partitionApplied :: !Table,
    -- | What the partition knows of its tags of 'graphLargeTags'.
    partitionLargeTags :: !Growing,
    -- | The number of the apply sites of the large node that each class of
    -- functions saw.
    partitionClasses :: !Growing,
    -- | The closure locations whose fields went to the parameters.
    partitionSaturated :: !Growing,
    -- | Space for the merge of messages: a set of bits for all locations,
    -- the messages for each set node, the set nodes, and new locations.
    partitionMarks :: !Growing,
    partitionChains :: !Buffer,
    partitionTargets :: !Buffer,
    partitionFound :: !Buffer,
    -- | The counters of the partition. See 'addPartitionCounter'.
    partitionCounters :: !Numbers
  }

data Graph = Graph
  { graphPartitions :: !(SmallArray Partition),
    graphCounters :: !Numbers,
    graphNodes :: !Growing,
    graphLocations :: !Growing,
    graphTags :: !Growing,
    graphFunctions :: !Growing,
    -- | Lists of numbers of four bytes that do not change: the fields of each
    -- location, the parameters and the results of each function, and the
    -- operands of the triggers.
    graphOperands :: !Buffer,
    -- | The position of the operands of each apply site.
    graphSites :: !Buffer,
    -- | The triggers of all set nodes, each as two words.
    graphTriggers :: !Buffer,
    -- | The locations of the escape node and of the large node, as sets of
    -- bits. These sets are too large to read for each message.
    graphEscaped :: !Growing,
    graphLarge :: !Growing,
    -- | The two unknown locations as lists.
    graphUnknown :: !Numbers,
    -- | The most locations that a set node holds before it joins the large
    -- node.
    graphWidenLimit :: !Int,
    -- | The edges and the locations that the steps on one thread add. See
    -- 'addEdge'.
    graphAddedEdges :: !Buffer,
    graphAddedLocations :: !Buffer,
    -- | The location of each shape of partial application that an apply site
    -- makes.
    graphShapes :: !Table,
    -- | The set node of the results of the closures that take only the first
    -- argument groups of an apply site.
    graphFirstGroups :: !Table,
    -- | The common apply site of the large node for all apply sites with the
    -- same positions of pointers.
    graphLargeSites :: !(IORef (Map [Int] Int)),
    -- | The apply sites of the large node.
    graphLargeSiteList :: !Buffer,
    -- | The tags of the locations of the large node that an apply site can
    -- apply, each with the number of the fields.
    graphLargeTags :: !Buffer,
    graphLargeTagSet :: !Table,
    -- | The common set nodes of the large node for an evaluation, a read, and
    -- a write of a cell.
    graphLargeNodes :: !Numbers,
    -- | The operands of the fetches from the large node, until the large node
    -- gets an unknown location.
    graphLargeFetches :: !(IORef (Maybe [Int])),
    -- | New triggers of the large node that did not see its locations yet.
    graphNewTriggers :: !(IORef [(Int, Int, Int)])
  }

-- | The number of partitions. It does not depend on the number of threads,
-- because the order of the messages can change the numbers of new locations,
-- and thus the output of the compiler.
partitionCount :: Int
partitionCount = 16

-- | The producer for the steps that run on one thread.
sequentialPart :: Int
sequentialPart = partitionCount

-- | The partition of a set node.
ownerOf :: Int -> Int
ownerOf node = node .&. (partitionCount - 1)
{-# INLINE ownerOf #-}

partition :: Graph -> Int -> Partition
partition graph = indexSmallArray (graphPartitions graph)
{-# INLINE partition #-}

-- | The set node of everything that escapes.
escapeNode :: Int
escapeNode = 0

-- | The set node of all sets that are too large.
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

-- | The set node of each value that is not a pointer, and of each variable
-- that no code uses. Its set is always empty: it gets no edges.
emptyNode :: Int
emptyNode = 5

-- | A heap location that the program cannot see and that can be a thunk.
unknownLocation :: Int
unknownLocation = 0

-- | A heap location that the program cannot see and that is in weak-head
-- normal form: the result of an evaluation of an unknown value, or an
-- unlifted value.
unknownValueLocation :: Int
unknownValueLocation = 1

-- | In place of a number that is not there.
none :: Int
none = -1

-- | A field of a record: the size of the record, as the exponent of a power of
-- two, and the position in the record. Each field has four bytes.
data Field = Field !Int !Int

-- | The position of a field of the record with the given number.
fieldPosition :: Field -> Int -> Int
fieldPosition (Field size field) index = index `unsafeShiftL` size + field
{-# INLINE fieldPosition #-}

readField :: Field -> Numbers -> Int -> IO Int
readField field records index = readHalf records (fieldPosition field index)
{-# INLINE readField #-}

writeField :: Field -> Numbers -> Int -> Int -> IO ()
writeField field records index = writeHalf records (fieldPosition field index)
{-# INLINE writeField #-}

-- | The set node that this one is a part of, or the set node itself. See
-- 'representative'.
nodeParent :: Field
nodeParent = Field 3 0
{-# INLINE nodeParent #-}

-- | The position of the set in 'partitionSets'.
nodeSet :: Field
nodeSet = Field 3 1
{-# INLINE nodeSet #-}

nodeSize :: Field
nodeSize = Field 3 2
{-# INLINE nodeSize #-}

-- | The number of locations that the successors and the triggers have seen.
nodeSeen :: Field
nodeSeen = Field 3 3
{-# INLINE nodeSeen #-}

-- | The position of the successors in 'partitionEdges'.
nodeEdges :: Field
nodeEdges = Field 3 4
{-# INLINE nodeEdges #-}

nodeEdgeCount :: Field
nodeEdgeCount = Field 3 5
{-# INLINE nodeEdgeCount #-}

-- | The first trigger, or 'none'.
nodeTriggers :: Field
nodeTriggers = Field 3 6
{-# INLINE nodeTriggers #-}

-- | The first message of a round, or 'none'.
nodeMessages :: Field
nodeMessages = Field 3 7
{-# INLINE nodeMessages #-}

-- | The tag of the node that a location holds, or 'noTag'.
locationTag :: Field
locationTag = Field 2 0
{-# INLINE locationTag #-}

-- | The position of the operands with the set nodes of the fields.
locationFields :: Field
locationFields = Field 2 1
{-# INLINE locationFields #-}

-- | The set node of the result of a thunk, or 'isValue', or 'isUnknown'.
locationResult :: Field
locationResult = Field 2 2
{-# INLINE locationResult #-}

-- | The next location of the large node with the same tag, or 'none'.
locationNext :: Field
locationNext = Field 2 3
{-# INLINE locationNext #-}

-- | The location holds a node in weak-head normal form.
isValue :: Int
isValue = -1

-- | The location is 'unknownLocation'.
isUnknown :: Int
isUnknown = -2

noTag :: Int
noTag = -1

tagKind :: Field
tagKind = Field 3 0
{-# INLINE tagKind #-}

-- | The number of argument groups that a closure takes, or the number of
-- arguments that a constructor takes.
tagStages :: Field
tagStages = Field 3 1
{-# INLINE tagStages #-}

-- | The function of a thunk or a closure, or 'none'.
tagFunction :: Field
tagFunction = Field 3 2
{-# INLINE tagFunction #-}

-- | The tag after the application to one argument group, or 'none'.
tagAfterGroup :: Field
tagAfterGroup = Field 3 3
{-# INLINE tagAfterGroup #-}

-- | The position of the operands with the common set nodes of the first fields
-- of the nodes with this tag in the large node.
tagLargeFields :: Field
tagLargeFields = Field 3 4
{-# INLINE tagLargeFields #-}

tagLargeFieldCount :: Field
tagLargeFieldCount = Field 3 5
{-# INLINE tagLargeFieldCount #-}

-- | The first location of the large node with this tag, or 'none'.
tagLargeLocations :: Field
tagLargeLocations = Field 3 6
{-# INLINE tagLargeLocations #-}

thunkTag, closureTag, constructorTag, cellKindTag, weakKindTag :: Int
thunkTag = 0
closureTag = 1
constructorTag = 2
-- | The kinds of the objects that the program can write come last.
cellKindTag = 3
weakKindTag = 4

-- | The position of the operands with the set nodes of the parameters. The
-- unknown location for each parameter comes after the set nodes.
functionParameters :: Field
functionParameters = Field 1 0
{-# INLINE functionParameters #-}

-- | The position of the operands with the results. See 'addResults'.
functionResults :: Field
functionResults = Field 1 1
{-# INLINE functionResults #-}

newtype Counter = Counter Int

nodeCounter, locationCounter, tagCounter, checkedEdgesCounter, widenedCounter, mergedCounter, largeTagsCounter, largeSitesCounter, largeGroupsCounter :: Counter
nodeCounter = Counter 0
locationCounter = Counter 1
tagCounter = Counter 2

-- | The number of edges at the last search for cycles.
checkedEdgesCounter = Counter 3

-- | The number of set nodes that joined the large node.
widenedCounter = Counter 4

-- | The number of set nodes that the solver merged into a different set node
-- of the same cycle.
mergedCounter = Counter 5

-- | The number of the tags of 'graphLargeTags' that saw each apply site of
-- the large node before the last phase.
largeTagsCounter = Counter 6

-- | The number of the apply sites of the large node that saw each tag of
-- 'graphLargeTags' before the last phase.
largeSitesCounter = Counter 7

-- | The most argument groups of an apply site of the large node.
largeGroupsCounter = Counter 8

readCounter :: Graph -> Counter -> IO Int
readCounter graph (Counter index) = readWord (graphCounters graph) index

-- | Add to a counter. The result is the value before.
addCounter :: Graph -> Counter -> Int -> IO Int
addCounter graph (Counter index) more = do
  value <- readWord (graphCounters graph) index
  writeWord (graphCounters graph) index (value + more)
  pure value

setCounter :: Graph -> Counter -> Int -> IO ()
setCounter graph (Counter index) = writeWord (graphCounters graph) index

-- | The number of edges of a partition.
edgeCounter :: Int
edgeCounter = 8

-- | The number of times that a set node of a partition got new locations.
visitCounter :: Int
visitCounter = 9

-- | Add to a counter of a partition. The counters of two partitions are not
-- in the same cache line.
addPartitionCounter :: Partition -> Int -> Int -> IO ()
addPartitionCounter producer counter more = do
  value <- readWord (partitionCounters producer) counter
  writeWord (partitionCounters producer) counter (value + more)
{-# INLINE addPartitionCounter #-}

-- | The sum of a counter of all partitions.
sumPartitionCounter :: Graph -> Int -> IO Int
sumPartitionCounter graph counter = sumBelow partitionCount (\index -> readWord (partitionCounters (partition graph index)) counter)

newPartition :: IO Partition
newPartition =
  Partition
    <$> newPool
    <*> newPool
    <*> newKeySet
    <*> newBuffer 256
    <*> buffers
    <*> buffers
    <*> newBuffer 64
    <*> newBuffer 64
    <*> newBuffer 64
    <*> newKeySet
    <*> newGrowing 64 0
    <*> newGrowing 64 0
    <*> newGrowing 64 0
    <*> newGrowing 64 0
    <*> newBuffer 256
    <*> newBuffer 64
    <*> newBuffer 1024
    <*> newNumbers 16 0
  where
    buffers = smallArrayFromListN partitionCount <$> replicateM partitionCount (newBuffer 64)

-- | A graph with the special set nodes and the unknown locations. The
-- argument is the limit of 'graphWidenLimit'.
newGraph :: Int -> IO Graph
newGraph limit = do
  unknown <- newNumbers 1 0
  writeHalf unknown unknownLocation unknownLocation
  writeHalf unknown unknownValueLocation unknownValueLocation
  graph <-
    Graph . smallArrayFromListN (partitionCount + 1)
      <$> replicateM (partitionCount + 1) newPartition
      <*> newNumbers 16 0
      <*> newGrowing 8192 0
      <*> newGrowing 8192 0
      <*> newGrowing 8192 0
      <*> newGrowing 1024 0
      <*> newBuffer 4096
      <*> newBuffer 1024
      <*> newBuffer 4096
      <*> newGrowing 64 0
      <*> newGrowing 64 0
      <*> pure unknown
      <*> pure limit
      <*> newBuffer 1024
      <*> newBuffer 1024
      <*> newTable
      <*> newTable
      <*> newIORef Map.empty
      <*> newBuffer 64
      <*> newBuffer 64
      <*> newKeySet
      <*> newNumbers 8 none
      <*> newIORef (Just [])
      <*> newIORef []
  nodes <- replicateM (emptyNode + 1) (newNode graph)
  locations <- mapM (newLocation graph noTag 0) [isUnknown, isValue]
  unless (nodes == [escapeNode .. emptyNode] && locations == [unknownLocation, unknownValueLocation]) $
    error "points-to: the special set nodes and locations must come first"
  pure graph

newNode :: Graph -> IO Int
newNode graph = do
  node <- addCounter graph nodeCounter 1
  ensureBytes (graphNodes graph) ((node + 1) * 32)
  nodes <- contents (graphNodes graph)
  writeField nodeParent nodes node node
  writeField nodeTriggers nodes node none
  writeField nodeMessages nodes node none
  pure node

-- | A location with a tag, the position of its fields, and the set node of its
-- evaluation. See 'locationResult'.
newLocation :: Graph -> Int -> Int -> Int -> IO Int
newLocation graph tag fields result = do
  location <- addCounter graph locationCounter 1
  ensureBytes (graphLocations graph) ((location + 1) * 16)
  setLocation graph location tag fields result
  pure location

setLocation :: Graph -> Int -> Int -> Int -> Int -> IO ()
setLocation graph location tag fields result = do
  locations <- contents (graphLocations graph)
  writeField locationTag locations location tag
  writeField locationFields locations location fields
  writeField locationResult locations location result
  writeField locationNext locations location none

-- | The limits of the numbers of the tags and the apply sites. A key of
-- 'graphShapes' has one of each in one word. The largest program that we know
-- uses less than 2 percent of them.
mostTags, mostSites :: Int
mostTags = 1 `unsafeShiftL` 24
mostSites = 1 `unsafeShiftL` 23

-- | A tag with its kind, its stages, its function, and the tag after one
-- argument group.
newTag :: Graph -> Int -> Int -> Int -> Int -> IO Int
newTag graph kind stages function afterGroup = do
  tag <- addCounter graph tagCounter 1
  unless (tag < mostTags) $ error "points-to: the program has too many node tags"
  ensureBytes (graphTags graph) ((tag + 1) * 32)
  tags <- contents (graphTags graph)
  writeField tagKind tags tag kind
  writeField tagStages tags tag stages
  writeField tagFunction tags tag function
  writeField tagAfterGroup tags tag afterGroup
  writeField tagLargeLocations tags tag none
  pure tag

-- | Set the parameters and the results of a function.
newFunction :: Graph -> Int -> Int -> Int -> IO ()
newFunction graph function parameters results = do
  ensureBytes (graphFunctions graph) ((function + 1) * 8)
  functions <- contents (graphFunctions graph)
  writeField functionParameters functions function parameters
  writeField functionResults functions function results

-- | Add a list of operands with its length. The result is its position.
addOperands :: Graph -> Int -> [Int] -> IO Int
addOperands graph count values = do
  at <- bufferLength (graphOperands graph)
  pushHalf (graphOperands graph) count
  mapM_ (pushHalf (graphOperands graph)) values
  pure at

-- | The results of a function or of an expression.
data ResultNodes
  = -- | The set node and the unknown location of each result. A result that
    -- is not a pointer has 'emptyNode'.
    SeparateNodes ![(Int, Int)]
  | -- | One set node for any number of results.
    CommonNode !Int

-- | Add the operands of results: the number of set nodes, one for a
-- 'CommonNode' or zero, and the set node and the unknown location of each
-- result.
addResults :: Graph -> ResultNodes -> IO Int
addResults graph results =
  case results of
    SeparateNodes nodes -> addOperands graph (length nodes) (0 : concat [[node, unknown] | (node, unknown) <- nodes])
    CommonNode node -> addOperands graph 1 [1, node, unknownLocation]

-- | An apply site with its argument groups and the position of its results.
data Site = Site
  { -- | The number of arguments of each group.
    siteGroups :: ![Int],
    -- | The set node of each argument, or 'none' for an argument that is not a
    -- pointer.
    siteArguments :: ![Int],
    siteResults :: !Int
  }

-- | Add an apply site. Its operands are the number of groups, the position of
-- the results, the number of arguments, the number of arguments of each
-- group, and the set node of each argument.
newSite :: Graph -> Site -> IO Int
newSite graph (Site groups arguments results) = do
  at <- addOperands graph (length groups) (results : length arguments : groups <> arguments)
  site <- bufferLength (graphSites graph)
  unless (site < mostSites) $ error "points-to: the program has too many apply sites"
  pushHalf (graphSites graph) at
  pure site

readSite :: Graph -> Int -> IO Site
readSite graph site = do
  sites <- bufferContents (graphSites graph)
  operands <- bufferContents (graphOperands graph)
  at <- readHalf sites site
  groupCount <- readHalf operands at
  results <- readHalf operands (at + 1)
  argumentCount <- readHalf operands (at + 2)
  groups <- mapM (readHalf operands) [at + 3 .. at + 2 + groupCount]
  arguments <- mapM (readHalf operands) [at + 3 + groupCount .. at + 2 + groupCount + argumentCount]
  pure (Site groups arguments results)

-- | Every location of the first set node is a location of the second. The
-- solver gives the edge to a partition at the end of the step.
addEdge :: Graph -> Int -> Int -> IO ()
addEdge graph from to = unless (from == emptyNode || to == emptyNode) (pushWords (graphAddedEdges graph) from to)

-- | Add a location to a set node that is not 'emptyNode'.
addLocation :: Graph -> Int -> Int -> IO ()
addLocation graph node location = unless (node == emptyNode) (pushWords (graphAddedLocations graph) node location)

-- | The set node that has the set of this one. A set node of a merged cycle
-- and a set node that joined the large node have a different representative.
representative :: Numbers -> Int -> IO Int
representative nodes node = do
  parent <- readField nodeParent nodes node
  if parent == node then pure node else representative nodes parent

-- | Add an edge to the partition of its first set node. The result is false
-- if the partition has the edge.
addSuccessor :: Partition -> Numbers -> Int -> Int -> IO Bool
addSuccessor me nodes from to = do
  new <- insertKey (partitionEdgeSet me) (pair from to) 0
  when new $ do
    addPartitionCounter me edgeCounter 1
    at <- readField nodeEdges nodes from
    count <- readField nodeEdgeCount nodes from
    at' <- extendSlice (partitionEdges me) at count (count + 1)
    edges <- poolContents (partitionEdges me)
    writeHalf edges (at' + count) to
    writeField nodeEdges nodes from at'
    writeField nodeEdgeCount nodes from (count + 1)
  pure new

-- | Two numbers of four bytes in one word.
pair :: Int -> Int -> Int
pair high low = high `unsafeShiftL` 32 .|. (low .&. 0xFFFFFFFF)
{-# INLINE pair #-}

upper, lower, signedLower :: Int -> Int
upper word = word `unsafeShiftR` 32
{-# INLINE upper #-}
lower word = word .&. 0xFFFFFFFF
{-# INLINE lower #-}
signedLower word = (word `unsafeShiftL` 32) `unsafeShiftR` 32
{-# INLINE signedLower #-}

