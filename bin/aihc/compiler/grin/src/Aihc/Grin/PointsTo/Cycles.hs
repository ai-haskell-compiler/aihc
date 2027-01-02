{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MultiWayIf #-}

-- | The search for cycles in the constraint graph of the points-to analysis.
module Aihc.Grin.PointsTo.Cycles
  ( checkCycles,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Aihc.Grin.PointsTo.Graph
import Aihc.Grin.PointsTo.Requests (joinLarge)
import Aihc.Grin.PointsTo.Triggers
import Control.Monad (foldM, forM, forM_, unless, void, when)
import Data.Primitive.ByteArray (copyMutableByteArray, newByteArray)
import Data.Primitive.SmallArray (indexSmallArray, smallArrayFromListN)

-- * Cycles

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
checkCycles :: Graph -> IO ()
checkCycles graph = do
  edges <- sumPartitionCounter graph edgeCounter
  checked <- readCounter graph checkedEdgesCounter
  when (edges - checked >= max cycleSearchEdges checked) $ do
    _ <- addCounter graph checkedEdgesCounter (edges - checked)
    found <- findCycles graph
    count <- bufferLength found
    members <- bufferContents found
    -- Each cycle has its length and then its set nodes.
    let merge !at = when (at < count) $ do
          size <- readWord members at
          mapM (readWord members) [at + 1 .. at + size] >>= mergeCycle graph
          merge (at + 1 + size)
    merge 0
    joinLarge graph
    -- Make each set node point at its representative.
    nodes <- contents (graphNodes graph)
    nodeCount <- readCounter graph nodeCounter
    forBelow nodeCount (\node -> representative nodes node >>= writeField nodeParent nodes node)

-- | The cycles of the graph of representative set nodes. The search is
-- Tarjan's algorithm. The escape set node and the large set node are not in a
-- cycle: the solver gives them special treatment.
findCycles :: Graph -> IO Buffer
findCycles graph = do
  nodes <- contents (graphNodes graph)
  nodeCount <- readCounter graph nodeCounter
  edgeArrays <- smallArrayFromListN partitionCount <$> mapM (poolContents . partitionEdges . partition graph) [0 .. partitionCount - 1]
  states <- newNumbers (2 * nodeCount) none
  stack <- newByteArray (4 * nodeCount)
  found <- newBuffer 1024
  let -- Start the search of a set node. The outer set node waits for it.
      enter !node !outer !counter !top = do
        writeField searchIndex states node counter
        writeField searchLow states node counter
        writeField searchEdge states node 0
        writeField searchOuter states node outer
        writeHalf stack top node
        search node (counter + 1) (top + 1)
      search !node !counter !top = do
        edge <- readField searchEdge states node
        edgeCount <- readField nodeEdgeCount nodes node
        if edge < edgeCount
          then do
            writeField searchEdge states node (edge + 1)
            first <- readField nodeEdges nodes node
            successor <- readHalf (indexSmallArray edgeArrays (ownerOf node)) (first + edge) >>= representative nodes
            index <- readField searchIndex states successor
            if
              | successor == node || successor == escapeNode || successor == largeNode || index == complete -> search node counter top
              | index == none -> enter successor node counter top
              | otherwise -> lowerTo node index >> search node counter top
          else do
            low <- readField searchLow states node
            index <- readField searchIndex states node
            outer <- readField searchOuter states node
            top' <- if low == index then leave node top else pure top
            if outer == none
              then pure counter
              else lowerTo outer low >> search outer counter top'
      lowerTo !node !value = do
        low <- readField searchLow states node
        when (value < low) (writeField searchLow states node value)
      -- The set nodes from this one to the top of the stack are a cycle.
      leave !node !top = do
        let pop !at = do
              member <- readHalf stack at
              writeField searchIndex states member complete
              if member == node then pure at else pop (at - 1)
        bottom <- pop (top - 1)
        when (top - bottom > 1) $ do
          pushWord found (top - bottom)
          forRange bottom top (\at -> readHalf stack at >>= pushWord found)
        pure bottom
      go !node !counter = when (node < nodeCount) $ do
        parent <- readField nodeParent nodes node
        index <- readField searchIndex states node
        if parent == node && index == none && node /= escapeNode && node /= largeNode
          then enter node none counter 0 >>= go (node + 1)
          else go (node + 1) counter
  go 0 0
  pure found
  where
    -- The search of the set node is complete.
    complete = -2

-- | The state of the search of a set node: its number in the order of the
-- search, the smallest number that it can reach, its next edge, and the set
-- node that waits for it.
searchIndex, searchLow, searchEdge, searchOuter :: Field
searchIndex = locationTag
searchLow = locationFields
searchEdge = locationResult
searchOuter = locationNext

-- | Merge the set nodes of a cycle into the smallest of them. The successors
-- and the triggers of each member saw the locations that all members have
-- spread. They must see each other location of the cycle.
mergeCycle :: Graph -> [Int] -> IO ()
mergeCycle graph members = do
  nodes <- contents (graphNodes graph)
  let !target = minimum members
      !memberCount = length members
      others = filter (/= target) members
      !home = partition graph (ownerOf target)
  forM_ others (\member -> writeField nodeParent nodes member target)
  _ <- addCounter graph mergedCounter (length others)
  sets <- forM members $ \member -> do
    array <- arrayOf graph (ownerOf member)
    set <- readField nodeSet nodes member
    size <- readField nodeSize nodes member
    seen <- readField nodeSeen nodes member
    pure (MemberSet member array set size seen)
  out <- bufferRoom (partitionFound home) (4 * sum [size | MemberSet _ _ _ size _ <- sets])
  -- The number of members that spread each location, or 'none' after the
  -- location is in the list. All numbers are zero between two calls.
  let tally = partitionMarks (partition graph sequentialPart)
  locationCount <- readCounter graph locationCounter
  ensureBytes tally (4 * locationCount)
  counts <- contents tally
  let add limit next array start end = foldRange start end next $ \count at -> do
        location <- readHalf array at
        spread <- readHalf counts location
        if spread == none || spread < limit
          then pure count
          else do
            writeHalf counts location none
            writeHalf out count location
            pure (count + 1)
  forM_ sets $ \(MemberSet _ array set _ seen) ->
    forRange set (set + seen) $ \at -> do
      location <- readHalf array at
      spread <- readHalf counts location
      writeHalf counts location (spread + 1)
  seen' <- foldM (\next (MemberSet _ array set _ seen) -> add memberCount next array set (set + seen)) 0 (take 1 sets)
  size' <- foldM (\next (MemberSet _ array set size _) -> add 0 next array set (set + size)) seen' sets
  forBelow size' (\at -> readHalf out at >>= \location -> writeHalf counts location 0)
  forM_ sets $ \(MemberSet member _ set size _) -> do
    freeSlice (partitionSets (partition graph (ownerOf member))) set size
    writeField nodeSize nodes member 0
    writeField nodeSeen nodes member 0
  when (size' > 0) $ do
    set' <- newSlice (partitionSets home) size'
    array <- poolContents (partitionSets home)
    copyMutableByteArray array (4 * set') out 0 (4 * size')
    writeField nodeSet nodes target set'
    writeField nodeSize nodes target size'
    writeField nodeSeen nodes target seen'
  forM_ others $ \member -> do
    let !theirs = partition graph (ownerOf member)
    first <- readField nodeEdges nodes member
    count <- readField nodeEdgeCount nodes member
    forRange first (first + count) $ \edge -> do
      edges <- poolContents (partitionEdges theirs)
      successor <- readHalf edges edge >>= representative nodes
      unless (successor == target) (void (addSuccessor home nodes target successor))
    freeSlice (partitionEdges theirs) first count
    writeField nodeEdgeCount nodes member 0
    triggers <- readField nodeTriggers nodes member
    writeField nodeTriggers nodes member none
    forTriggers graph triggers (placeTrigger graph target)
  if size' > graphWidenLimit graph
    then pushWord (partitionJoining (partition graph sequentialPart)) target
    else when (size' > seen') (pushWord (partitionActive home) target)

-- | A member of a cycle: its set node, the array and the position of its set,
-- the size of the set, and the number of locations that it spread.
data MemberSet = MemberSet !Int !Numbers !Int !Int !Int

foldRange :: Int -> Int -> Int -> (Int -> Int -> IO Int) -> IO Int
foldRange start end first step = go start first
  where
    go !index !value
      | index >= end = pure value
      | otherwise = step value index >>= go (index + 1)
{-# INLINE foldRange #-}
