{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MultiWayIf #-}

-- | The solver of the points-to analysis.
--
-- The solver works in rounds. A round has three phases, and all threads work
-- in each phase:
--
-- 1. 'mergePart' adds the locations of the messages to the sets.
-- 2. 'spreadPart' gives the new locations of each set to the successors of
--    its set node, as messages, and to its triggers. A trigger makes messages
--    and new edges.
-- 3. 'linkPart' adds the new edges. The new successor of a set node gets a
--    message with the full set.
--
-- In a phase, each partition writes only its own sets, edges, and messages. It
-- reads only data that no partition writes in this phase. The partitions read
-- the messages in the order of the partitions that wrote them. Thus the result
-- is the same for each number of threads.
--
-- A message does not have a copy of its locations. It has the place of a part
-- of the set of the source. The locations of a set stay in their place until
-- the phase after the next merge.
--
-- Between the phases, one thread does the work that is not frequent: it joins
-- set nodes with the large node, merges cycles, and makes the set nodes and the
-- locations that the triggers request.
module Aihc.Grin.PointsTo.Solver
  ( solve,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Aihc.Grin.PointsTo.Cycles (checkCycles)
import Aihc.Grin.PointsTo.Graph
import Aihc.Grin.PointsTo.Requests
import Aihc.Grin.PointsTo.Triggers
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (forM_, replicateM, unless, void, when)
import Data.Bits (unsafeShiftR)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Primitive.ByteArray (copyMutableByteArray)
import Data.Primitive.SmallArray (indexSmallArray, smallArrayFromListN)

-- | End a step on one thread. The partitions get its edges and its locations.
-- In the step, a set node can get a different representative, so the step can
-- not send them. The arrays of the partitions get room for new locations.
finishStep :: Graph -> IO ()
finishStep graph = do
  nodes <- contents (graphNodes graph)
  let added = graphAddedEdges graph
      addedLocations = graphAddedLocations graph
  edgeWords <- bufferLength added
  edges <- bufferContents added
  forBelow (edgeWords `unsafeShiftR` 1) $ \index -> do
    from <- readWord edges (2 * index)
    to <- readWord edges (2 * index + 1)
    sendEdge (partition graph sequentialPart) nodes from to
  setBufferLength added 0
  locationWords <- bufferLength addedLocations
  locations <- bufferContents addedLocations
  forBelow (locationWords `unsafeShiftR` 1) $ \index -> do
    node <- readWord locations (2 * index)
    location <- readWord locations (2 * index + 1)
    sendLocation graph sequentialPart nodes node location
  setBufferLength addedLocations 0
  bytes <- memberBytes <$> readCounter graph locationCounter
  ensureBytes (graphEscaped graph) bytes
  ensureBytes (graphLarge graph) bytes
  forBelow (partitionCount + 1) $ \index -> do
    ensureBytes (partitionMarks (partition graph index)) bytes
    ensureBytes (partitionSaturated (partition graph index)) bytes

-- * Rounds

data Phase
  = Merge
  | Spread
  | Link

-- | Find the sets of all set nodes. The first argument is the number of
-- threads.
solve :: Int -> Graph -> IO ()
solve threads graph = do
  finishStep graph
  nodeCount <- readCounter graph nodeCounter
  -- The work of a small program is less than the start of the threads.
  bracket (newTeam (if nodeCount < 10000 then 1 else threads) graph) endTeam $ \team -> do
    link team
    rounds team
  where
    rounds team = do
      messages <- queued partitionMessages
      joining <- sumBelow (partitionCount + 1) (bufferLength . partitionJoining . partition graph)
      applications <- largeApplications graph
      unless (messages == 0 && joining == 0 && applications == 0) $ do
        -- A message has two words.
        runPhase graph team Merge (messages `unsafeShiftR` 1)
        setBufferLength (partitionLists (partition graph sequentialPart)) 0
        joinLarge graph
        checkCycles graph
        runNewTriggers graph
        finishStep graph
        active <- sumBelow partitionCount (bufferLength . partitionActive . partition graph)
        work <- largeApplications graph
        largeTags <- bufferLength (graphLargeTags graph)
        largeSites <- bufferLength (graphLargeSiteList graph)
        -- An active set node has some successors and triggers.
        runPhase graph team Spread (8 * active + work)
        setCounter graph largeTagsCounter largeTags
        setCounter graph largeSitesCounter largeSites
        answerRequests graph
        finishStep graph
        link team
        rounds team
    link team = queued partitionNewEdges >>= runPhase graph team Link
    queued buffers = sumBelow (partitionCount + 1) (\from -> sumBelow partitionCount (bufferLength . indexSmallArray (buffers (partition graph from))))

-- | The threads that help the calling thread with the phases.
--
-- The threads live for the full solution, and they share only objects that
-- exist before the first phase. A new mutable object that another capability
-- reads causes a collection of the local heap. New threads for each phase
-- took more time than the phases.
data Team = Team
  { -- | The phase and the next partition in one word.
    teamNext :: !Numbers,
    -- | The number of partitions that are complete.
    teamComplete :: !Numbers,
    -- | The signal of the last partition.
    teamDone :: !(MVar ()),
    -- | The signal that starts each thread.
    teamStarts :: ![MVar ()],
    teamFailure :: !(IORef (Maybe SomeException))
  }

-- | The position of the one word of an array that has its own cache line.
teamWord :: Int
teamWord = 8

newTeam :: Int -> Graph -> IO Team
newTeam threads graph = do
  team <-
    Team
      <$> newNumbers 16 partitionCount
      <*> newNumbers 16 0
      <*> newEmptyMVar
      <*> replicateM (threads - 1) newEmptyMVar
      <*> newIORef Nothing
  forM_ (teamStarts team) $ \start ->
    let wait = do
          takeMVar start
          phase <- takePartitions graph team
          unless (phase == endPhase) wait
     in forkIO wait
  pure team

-- | The number of the phase that ends the threads.
endPhase :: Int
endPhase = 3

endTeam :: Team -> IO ()
endTeam team = startPhase team endPhase partitionCount

-- | Set the phase and its first partition, and start the threads.
startPhase :: Team -> Int -> Int -> IO ()
startPhase team phase first = do
  writeAtomic (teamNext team) teamWord (pair phase first)
  forM_ (teamStarts team) (\start -> tryPutMVar start ())

-- | Do the work of partitions until no partition is left. The result is the
-- last phase that the thread found.
--
-- A thread that is late can find the next phase. The phase and the partition
-- are in one word, so the thread then does the work of that phase.
takePartitions :: Graph -> Team -> IO Int
takePartitions graph team = do
  word <- addAtomic (teamNext team) teamWord 1
  let !phase = upper word
      !index = lower word
  if index >= partitionCount
    then pure phase
    else do
      result <- try (phasePart graph phase index)
      either (writeIORef (teamFailure team) . Just) pure result
      complete <- addAtomic (teamComplete team) teamWord 1
      when (complete == partitionCount - 1) (putMVar (teamDone team) ())
      takePartitions graph team

phasePart :: Graph -> Int -> Int -> IO ()
phasePart graph phase
  | phase == phaseNumber Merge = mergePart graph
  | phase == phaseNumber Spread = spreadPart graph
  | otherwise = linkPart graph

phaseNumber :: Phase -> Int
phaseNumber phase =
  case phase of
    Merge -> 0
    Spread -> 1
    Link -> 2

-- | Run a phase for each partition. The work is approximately the number of
-- messages. The calling thread does a small phase alone.
runPhase :: Graph -> Team -> Phase -> Int -> IO ()
runPhase graph team phase work
  | null (teamStarts team) || work < 2048 = forBelow partitionCount (phasePart graph (phaseNumber phase))
  | otherwise = do
      writeWord (teamComplete team) teamWord 0
      startPhase team (phaseNumber phase) 0
      _ <- takePartitions graph team
      takeMVar (teamDone team)
      readIORef (teamFailure team) >>= mapM_ throwIO

-- | Add the locations of the messages to the sets of a partition.
mergePart :: Graph -> Int -> IO ()
mergePart graph index = do
  let !me = partition graph index
      !chains = partitionChains me
      !targets = partitionTargets me
      !sets = partitionSets me
  nodes <- contents (graphNodes graph)
  setBufferLength (partitionActive me) 0
  setBufferLength chains 0
  setBufferLength targets 0
  -- Find the messages for each set node. An entry of a chain has the next
  -- entry and the two words of a message.
  forBelow (partitionCount + 1) $ \from -> do
    let !messages = indexSmallArray (partitionMessages (partition graph from)) index
    count <- bufferLength messages
    unless (count == 0) $ do
      numbers <- bufferContents messages
      forBelow (count `unsafeShiftR` 1) $ \message -> do
        word <- readWord numbers (2 * message)
        place <- readWord numbers (2 * message + 1)
        let !target = upper word
        next <- readField nodeMessages nodes target
        entry <- bufferLength chains
        pushWords chains (pair (lower word) next) place
        writeField nodeMessages nodes target (entry `unsafeShiftR` 1)
        when (next == none) (pushWord targets target)
      setBufferLength messages 0
  targetCount <- bufferLength targets
  unless (targetCount == 0) $ do
    targetNumbers <- bufferContents targets
    entries <- bufferContents chains
    arrays <- smallArrayFromListN arrayCount <$> mapM (arrayOf graph) [0 .. arrayCount - 1]
    marks <- contents (partitionMarks me)
    escaped <- contents (graphEscaped graph)
    large <- contents (graphLarge graph)
    let -- The number of locations of the messages of a chain.
        incomingFrom !entry !found
          | entry == none = pure found
          | otherwise = do
              word <- readWord entries (2 * entry)
              incomingFrom (signedLower word) (found + upper word)
        -- Collect the locations that are not in the set of bits.
        collect !bits !out !entry !found
          | entry == none = pure found
          | otherwise = do
              word <- readWord entries (2 * entry)
              place <- readWord entries (2 * entry + 1)
              let !array = indexSmallArray arrays (placeArray place)
                  !start = placePosition place
                  !end = start + upper word
                  go !position !count
                    | position == end = pure count
                    | otherwise = do
                        location <- readHalf array position
                        new <- insertMember bits location
                        if new
                          then writeHalf out count location >> go (position + 1) (count + 1)
                          else go (position + 1) count
              go start found >>= collect bits out (signedLower word)
    forBelow targetCount $ \position -> do
      target <- readWord targetNumbers position
      first <- readField nodeMessages nodes target
      writeField nodeMessages nodes target none
      size <- readField nodeSize nodes target
      set <- readField nodeSet nodes target
      incoming <- incomingFrom first 0
      word <- readWord entries (2 * first)
      let !special = target == escapeNode || target == largeNode
      size' <-
        if
          | size == 0 && signedLower word == none && not special -> do
              -- The set is a copy of the one list.
              place <- readWord entries (2 * first + 1)
              copy <- newSlice sets incoming
              numbers <- poolContents sets
              copyMutableByteArray numbers (4 * copy) (indexSmallArray arrays (placeArray place)) (4 * placePosition place) (4 * incoming)
              writeField nodeSet nodes target copy
              pure incoming
          | otherwise -> do
              out <- bufferRoom (partitionFound me) (4 * incoming)
              found <-
                if special
                  then collect (if target == largeNode then large else escaped) out first 0
                  else do
                    old <- poolContents sets
                    forRange set (set + size) $ \at -> readHalf old at >>= void . insertMember marks
                    found <- collect marks out first 0
                    forRange set (set + size) $ \at -> readHalf old at >>= clearMember marks
                    forBelow found $ \at -> readHalf out at >>= clearMember marks
                    pure found
              when (found > 0) $ do
                set' <- extendSlice sets set size (size + found)
                numbers <- poolContents sets
                copyMutableByteArray numbers (4 * (set' + size)) out 0 (4 * found)
                writeField nodeSet nodes target set'
              pure (size + found)
      when (size' > size) $ do
        writeField nodeSize nodes target size'
        if size' > graphWidenLimit graph && not special
          then pushWord (partitionJoining me) target
          else pushWord (partitionActive me) target

-- | Give the new locations of the sets of a partition to the successors and
-- to the triggers.
spreadPart :: Graph -> Int -> IO ()
spreadPart graph index = do
  let !me = partition graph index
  setBufferLength (partitionLists me) 0
  -- No partition reads the old slices after the merge.
  releaseSlices (partitionSets me)
  releaseSlices (partitionEdges me)
  nodes <- contents (graphNodes graph)
  activeCount <- bufferLength (partitionActive me)
  active <- bufferContents (partitionActive me)
  sets <- poolContents (partitionSets me)
  edges <- poolContents (partitionEdges me)
  forBelow activeCount $ \position -> do
    node <- readWord active position
    parent <- readField nodeParent nodes node
    seen <- readField nodeSeen nodes node
    size <- readField nodeSize nodes node
    when (parent == node && size > seen) $ do
      addPartitionCounter me visitCounter 1
      set <- readField nodeSet nodes node
      first <- readField nodeEdges nodes node
      edgeCount <- readField nodeEdgeCount nodes node
      let !place = placeIn index (set + seen)
          !count = size - seen
      forRange first (first + edgeCount) $ \edge -> do
        successor <- readHalf edges edge >>= representative nodes
        unless (successor == node) (sendList me successor place count)
      triggers <- readField nodeTriggers nodes node
      forTriggers graph triggers (runTrigger graph index (Locations sets place count))
      writeField nodeSeen nodes node size
  applyLargeTags graph index

-- | Add the new edges of a partition. The large node has no successors, but
-- the escape node. Each other successor joins it, because it gets a set that
-- is too large.
linkPart :: Graph -> Int -> IO ()
linkPart graph index = do
  let !me = partition graph index
  nodes <- contents (graphNodes graph)
  forBelow (partitionCount + 1) $ \producer -> do
    let !added = indexSmallArray (partitionNewEdges (partition graph producer)) index
    count <- bufferLength added
    unless (count == 0) $ do
      numbers <- bufferContents added
      forBelow count $ \position -> do
        edge <- readWord numbers position
        let !from = upper edge
            !to = lower edge
        if from == largeNode && to /= escapeNode
          then pushWord (partitionJoining me) to
          else do
            new <- addSuccessor me nodes from to
            when new $ do
              size <- readField nodeSize nodes from
              when (size > 0) $ do
                set <- readField nodeSet nodes from
                sendList me to (placeIn index set) size
      setBufferLength added 0
