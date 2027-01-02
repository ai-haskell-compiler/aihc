{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MultiWayIf #-}

-- | The steps of the points-to solver between its phases: the answers to the
-- requests of the triggers, and the large node.
--
-- One thread runs these steps, because they make set nodes, locations, and
-- apply sites. The one exception is 'applyLargeTags', which is a part of a
-- phase.
module Aihc.Grin.PointsTo.Requests
  ( addTrigger,
    answerRequests,
    joinLarge,
    runNewTriggers,
    largeApplications,
    applyLargeTags,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Aihc.Grin.PointsTo.Graph
import Aihc.Grin.PointsTo.Triggers
import Control.Monad (foldM, forM, forM_, replicateM, unless, void, when, zipWithM_)
import Data.Bits (unsafeShiftR, (.&.))
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)

-- | Add a trigger to a set node. Only the large node can have locations
-- that the solver spread before.
addTrigger :: Graph -> Int -> Trigger -> IO ()
addTrigger graph node0 trigger = unless (node0 == emptyNode) $ do
  nodes <- contents (graphNodes graph)
  node <- representative nodes node0
  let (kind, a, b) = triggerNumbers trigger
  if node == largeNode then addLargeTrigger graph kind a b else placeTrigger graph node kind a b

-- | Do the work of the triggers that makes set nodes or locations, or that is
-- not frequent.
answerRequests :: Graph -> IO ()
answerRequests graph =
  forBelow (partitionCount + 1) $ \producer -> do
    let !requests = partitionRequests (partition graph producer)
    count <- bufferLength requests
    unless (count == 0) $ do
      numbers <- bufferContents requests
      forBelow (count `unsafeShiftR` 1) $ \index -> do
        word <- readWord numbers (2 * index)
        value <- readWord numbers (2 * index + 1)
        let !kind = lower word
            !site = upper word
        if
          | kind == escapeRequest -> escapeLocation graph value
          | kind == unknownRequest -> enterLargeUnknown graph
          | kind == overApplyRequest -> do
              first <- firstGroups graph site =<< (contents (graphTags graph) >>= \tags -> readField tagStages tags value)
              Arrays _ _ tags functions operands _ <- readArrays graph
              results <- readField tagFunction tags value >>= readField functionResults functions
              forResults operands results (\from _ -> addEdge graph from first)
          | kind == growRequest -> do
              Arrays _ records _ _ _ _ <- readArrays graph
              tag <- readField locationTag records value
              readField locationFields records value >>= growApplication graph site tag none
          | kind == largeTagRequest -> do
              pushWord (graphLargeTags graph) value
              void (largeFields graph (upper value) (lower value))
          | kind == growLargeRequest -> do
              tag <- bufferContents (graphLargeTags graph) >>= \largeTags -> readWord largeTags value
              tags <- contents (graphTags graph)
              readField tagLargeFields tags (upper tag) >>= growApplication graph site (upper tag) (lower tag)
          | otherwise -> firstGroups graph site value >>= addEdge graph largeNode
      setBufferLength requests 0

-- | A location escapes: code that the program cannot see can read its
-- fields, apply it, or evaluate it.
escapeLocation :: Graph -> Int -> IO ()
escapeLocation graph location = do
  records <- contents (graphLocations graph)
  tags <- contents (graphTags graph)
  functions <- contents (graphFunctions graph)
  operands <- bufferContents (graphOperands graph)
  tag <- readField locationTag records location
  fields <- readField locationFields records location
  kind <- readField tagKind tags tag
  function <- readField tagFunction tags tag
  forOperands operands fields $ \field -> do
    addEdge graph field escapeNode
    -- Code that the program cannot see can write any value to a cell.
    when (kind >= cellKindTag) (addLocation graph field unknownLocation)
  unless (function == none) $ do
    when (kind == closureTag) $ do
      fieldCount <- readHalf operands fields
      parameters <- readField functionParameters functions function
      parameterCount <- readHalf operands parameters
      forRange 1 (parameterCount + 1) $ \parameter -> do
        to <- readHalf operands (parameters + parameter)
        if parameter <= fieldCount
          then readHalf operands (fields + parameter) >>= \from -> addEdge graph from to
          else readHalf operands (parameters + parameterCount + parameter) >>= addLocation graph to
    results <- readField functionResults functions function
    forResults operands results (\from _ -> addEdge graph from escapeNode)

-- | A fetch from an unknown location.
fetchUnknown :: Graph -> Int -> IO ()
fetchUnknown graph wanted = do
  operands <- bufferContents (graphOperands graph)
  count <- readHalf operands wanted
  forBelow count $ \index -> do
    target <- readHalf operands (wanted + 2 + 3 * index)
    unknown <- readHalf operands (wanted + 3 + 3 * index)
    addLocation graph target unknown

-- | The set node of the results of the closures that take only the first
-- groups of an apply site. The results get the other groups at a new apply
-- site.
--
-- The closures with the same number of groups have one common set node: each
-- of them gives its result to the same new site. A set node for each closure
-- location repeated the same result set and the same trigger for each of them.
-- On a program that passes many closures of one function to one site, those
-- copies were most of the set nodes and the memory of the solver.
firstGroups :: Graph -> Int -> Int -> IO Int
firstGroups graph site stages = do
  known <- findKey (graphFirstGroups graph) key
  if known /= none
    then pure known
    else do
      Site groups arguments results <- readSite graph site
      let (taken, others) = splitAt stages groups
      node <- newNode graph
      _ <- insertKey (graphFirstGroups graph) key node
      rest <- newSite graph (Site others (drop (sum taken) arguments) results)
      node <$ addTrigger graph node (TriggerApply rest)
  where
    key = firstGroupsKey site stages

-- | An apply site makes a partial application of a tag. The position has the
-- set nodes of the fields, with their number if the given number is 'none'.
-- The first application makes the new location.
growApplication :: Graph -> Int -> Int -> Int -> Int -> IO ()
growApplication graph site tag wanted fields = do
  fieldCount <- if wanted == none then bufferContents (graphOperands graph) >>= (`readHalf` fields) else pure wanted
  let !key = shapeKey site tag fieldCount
  known <- findKey (graphShapes graph) key
  shape <- if known /= none then pure known else newShape key fieldCount
  Arrays _ records _ _ operands _ <- readArrays graph
  shapeFields <- readField locationFields records shape
  forRange 1 (fieldCount + 1) $ \field -> do
    from <- readHalf operands (fields + field)
    to <- readHalf operands (shapeFields + field)
    addEdge graph from to
  where
    newShape key fieldCount = do
      Site groups arguments results <- readSite graph site
      tags <- contents (graphTags graph)
      grown <- foldM (\current _ -> readField tagAfterGroup tags current) tag groups
      targets <- replicateM (fieldCount + length arguments) (newNode graph)
      shapeFields <- addOperands graph (length targets) targets
      shape <- newLocation graph grown shapeFields isValue
      _ <- insertKey (graphShapes graph) key shape
      forM_ (zip arguments (drop fieldCount targets)) $ \(from, to) -> unless (from == none) (addEdge graph from to)
      -- The location is the one pointer of the results.
      operands <- bufferContents (graphOperands graph)
      count <- readHalf operands results
      let place index = when (index < count) $ do
            target <- readHalf operands (results + 2 + 2 * index)
            if target == emptyNode then place (index + 1) else addLocation graph target shape
      place 0
      pure shape

-- * The large node

-- | Join the set nodes that wait with the large node. A join can make more set
-- nodes wait.
joinLarge :: Graph -> IO ()
joinLarge graph = do
  forBelow partitionCount $ \index -> do
    let !joining = partitionJoining (partition graph index)
    count <- bufferLength joining
    numbers <- bufferContents joining
    forBelow count (\position -> readWord numbers position >>= joinNode graph)
    setBufferLength joining 0
  loop
  where
    waiting = partitionJoining (partition graph sequentialPart)
    loop = do
      count <- bufferLength waiting
      unless (count == 0) $ do
        numbers <- bufferContents waiting
        node <- readWord numbers (count - 1)
        setBufferLength waiting (count - 1)
        joinNode graph node
        loop

-- | Join a set node with the large node, which has the union of all sets
-- that are too large. The locations do not escape: the program is the only
-- code that uses them, and the triggers of the large node show each use.
--
-- The successors of a joined set node get the full set, thus they join too.
-- A successor does not get the set first: on the -O2 compile of aihc, 900,000
-- set nodes join, and a copy of the set for each of them was more than 9 GB.
joinNode :: Graph -> Int -> IO ()
joinNode graph node0 = do
  nodes <- contents (graphNodes graph)
  node <- representative nodes node0
  unless (node == largeNode || node == escapeNode) $ do
    let !home = partition graph (ownerOf node)
    _ <- addCounter graph widenedCounter 1
    writeField nodeParent nodes node largeNode
    set <- readField nodeSet nodes node
    size <- readField nodeSize nodes node
    when (size > 0) $ do
      sendList (partition graph sequentialPart) largeNode (placeIn (ownerOf node) set) size
      -- The next merge reads the set.
      freeSliceLater (partitionSets home) set size
    writeField nodeSize nodes node 0
    writeField nodeSeen nodes node 0
    first <- readField nodeEdges nodes node
    count <- readField nodeEdgeCount nodes node
    writeField nodeEdgeCount nodes node 0
    freeSlice (partitionEdges home) first count
    edges <- poolContents (partitionEdges home)
    forRange first (first + count) $ \edge -> do
      successor <- readHalf edges edge >>= representative nodes
      if
        | successor == escapeNode -> addEdge graph largeNode escapeNode
        | successor == largeNode -> pure ()
        | otherwise -> pushWord (partitionJoining (partition graph sequentialPart)) successor
    triggers <- readField nodeTriggers nodes node
    writeField nodeTriggers nodes node none
    forTriggers graph triggers (addLargeTrigger graph)

-- | Add a trigger to the large node. The large node has many locations and
-- many triggers, thus the triggers of one kind share one trigger and its
-- result. This loses nothing: each of them sees the same locations. Only
-- the partial applications that they make have a common location.
addLargeTrigger :: Graph -> Int -> Int -> Int -> IO ()
addLargeTrigger graph kind a b
  | kind == evalKind = commonNode >>= \node -> addEdge graph node a
  | kind == cellReadKind = commonNode >>= \node -> addEdge graph node a
  | kind == cellWriteKind = commonNode >>= \node -> addEdge graph a node
  | kind == fetchKind = do
      operands <- bufferContents (graphOperands graph)
      count <- readHalf operands b
      wanted <- forM [0 .. count - 1] $ \index -> (,) <$> readHalf operands (b + 1 + 3 * index) <*> readHalf operands (b + 2 + 3 * index)
      fields <- largeFields graph a (maximum (0 : map ((+ 1) . fst) wanted))
      operands' <- bufferContents (graphOperands graph)
      forM_ wanted $ \(field, target) -> readHalf operands' (fields + 1 + field) >>= \from -> addEdge graph from target
      waiting <- readIORef (graphLargeFetches graph)
      case waiting of
        Just fetches -> writeIORef (graphLargeFetches graph) (Just (b : fetches))
        Nothing -> fetchUnknown graph b
  | kind == applyKind = applyLarge graph a
  -- The number of the fields of a fetch of all fields is not known here.
  | otherwise = placeTrigger graph largeNode kind a b
  where
    commonNode = do
      known <- readWord (graphLargeNodes graph) kind
      if known /= none
        then pure known
        else do
          node <- newNode graph
          writeWord (graphLargeNodes graph) kind node
          node <$ placeTrigger graph largeNode kind node 0

-- | Give the arguments of an apply site to the common apply site of the large
-- node, and get its results. All sites with the same positions of the pointers
-- have one common site.
applyLarge :: Graph -> Int -> IO ()
applyLarge graph site = do
  Site groups arguments results <- readSite graph site
  operands <- bufferContents (graphOperands graph)
  common <- readHalf operands (results + 1)
  count <- readHalf operands results
  slots <- forM [0 .. count - 1] $ \index -> (,) <$> readHalf operands (results + 2 + 2 * index) <*> readHalf operands (results + 3 + 2 * index)
  let key = length groups : groups <> map (\argument -> if argument == none then 0 else 1) arguments <> (common : map (\(node, unknown) -> if node == emptyNode then none else unknown) slots)
  known <- Map.lookup key <$> readIORef (graphLargeSites graph)
  shared <- case known of
    Just shared -> pure shared
    Nothing -> do
      let copyOf absent node = if node == absent then pure absent else newNode graph
      arguments' <- mapM (copyOf none) arguments
      slots' <- forM slots (\(node, unknown) -> (\copy -> (copy, unknown)) <$> copyOf emptyNode node)
      results' <- addResults graph $ case slots' of
        [(node, _)] | common == 1 -> CommonNode node
        _ -> SeparateNodes slots'
      shared <- newSite graph (Site groups arguments' results')
      modifyIORef' (graphLargeSites graph) (Map.insert key shared)
      pushHalf (graphLargeSiteList graph) shared
      mostGroups <- readCounter graph largeGroupsCounter
      setCounter graph largeGroupsCounter (max mostGroups (length groups))
      unknown <- isNothing <$> readIORef (graphLargeFetches graph)
      when unknown (applyUnknownAt graph shared)
      pure shared
  Site _ sharedArguments sharedResults <- readSite graph shared
  zipWithM_ (\from to -> unless (from == none) (addEdge graph from to)) arguments sharedArguments
  operands' <- bufferContents (graphOperands graph)
  connectResults operands' sharedResults results (addEdge graph)

-- | The large node gets an unknown location.
enterLargeUnknown :: Graph -> IO ()
enterLargeUnknown graph = do
  waiting <- readIORef (graphLargeFetches graph)
  forM_ waiting $ \fetches -> do
    writeIORef (graphLargeFetches graph) Nothing
    mapM_ (fetchUnknown graph) fetches
    siteCount <- bufferLength (graphLargeSiteList graph)
    sites <- bufferContents (graphLargeSiteList graph)
    forBelow siteCount (\position -> readHalf sites position >>= applyUnknownAt graph)

applyUnknownAt :: Graph -> Int -> IO ()
applyUnknownAt graph site = do
  arrays <- readArrays graph
  at <- siteOperands arrays site
  applyUnknown arrays at (addEdge graph) (addLocation graph)

-- | The position of the operands with the common set nodes of the first fields
-- of the nodes with a tag in the large node.
largeFields :: Graph -> Int -> Int -> IO Int
largeFields graph tag count = do
  tags <- contents (graphTags graph)
  at <- readField tagLargeFields tags tag
  known <- readField tagLargeFieldCount tags tag
  if known >= count
    then pure at
    else do
      operands <- bufferContents (graphOperands graph)
      old <- mapM (readHalf operands) [at + 1 .. at + known]
      new <- replicateM (count - known) (newNode graph)
      at' <- addOperands graph count (old <> new)
      writeField tagLargeFields tags tag at'
      writeField tagLargeFieldCount tags tag count
      -- Connect the fields of the locations that are in the large node.
      records <- contents (graphLocations graph)
      operands' <- bufferContents (graphOperands graph)
      let go !location = unless (location == none) $ do
            fields <- readField locationFields records location
            fieldCount <- readHalf operands' fields
            forRange (known + 1) (min count fieldCount + 1) $ \field -> do
              from <- readHalf operands' (fields + field)
              to <- readHalf operands' (at' + field)
              addEdge graph from to
            readField locationNext records location >>= go
      readField tagLargeLocations tags tag >>= go
      pure at'

-- | Run the new triggers of the large node on the locations that it spread
-- before. The next phase runs them on the other locations.
runNewTriggers :: Graph -> IO ()
runNewTriggers graph = do
  triggers <- readIORef (graphNewTriggers graph)
  writeIORef (graphNewTriggers graph) []
  nodes <- contents (graphNodes graph)
  set <- readField nodeSet nodes largeNode
  seen <- readField nodeSeen nodes largeNode
  let !owner = ownerOf largeNode
  sets <- arrayOf graph owner
  when (seen > 0) $ forM_ (reverse triggers) $ \(kind, a, b) -> runTrigger graph sequentialPart (Locations sets (placeIn owner set) seen) kind a b

-- * The applications of the large node

-- | The approximate number of pairs of an apply site of the large node and a
-- tag of 'graphLargeTags' that did not see each other.
largeApplications :: Graph -> IO Int
largeApplications graph = do
  tagCount <- bufferLength (graphLargeTags graph)
  siteCount <- bufferLength (graphLargeSiteList graph)
  oldTags <- readCounter graph largeTagsCounter
  oldSites <- readCounter graph largeSitesCounter
  pure (tagCount * siteCount - oldTags * oldSites)

-- | Apply the locations of the large node at its apply sites.
--
-- The large node of the -O2 compile of aihc has 245,000 locations and more
-- than 1,000 apply sites. A trigger for each site that saw each location took
-- 17 s of 24 s, and nearly all of its work had no effect, because both ends of
-- each edge were a part of the large node. Thus the sites see the tags
-- of the locations, and each partition does this for a part of the tags. The
-- fields of all locations with a tag have common set nodes, see
-- 'largeFields'.
--
-- A function is absorbed when its parameters and its results are a part of the
-- large node. An apply site has the same edges for all absorbed functions of a
-- class: each argument goes to the large node, and the large node goes to the
-- results.
applyLargeTags :: Graph -> Int -> IO ()
applyLargeTags graph index = do
  tagCount <- bufferLength (graphLargeTags graph)
  siteCount <- bufferLength (graphLargeSiteList graph)
  oldTags <- readCounter graph largeTagsCounter
  oldSites <- readCounter graph largeSitesCounter
  unless (tagCount == oldTags && siteCount == oldSites) $ do
    arrays@(Arrays nodes _ tags functions operands _) <- readArrays graph
    largeTags <- bufferContents (graphLargeTags graph)
    sites <- bufferContents (graphLargeSiteList graph)
    mostGroups <- readCounter graph largeGroupsCounter
    let !me = partition graph index
        groupsOf site = siteOperands arrays site >>= readHalf operands
        forSites first action = forRange first siteCount (\position -> readHalf sites position >>= action)
        isLarge node = if node == emptyNode then pure True else (== largeNode) <$> representative nodes node
        allLarge !position !end !step
          | position >= end = pure True
          | otherwise = do
              large <- readHalf operands position >>= isLarge
              if large then allLarge (position + step) end step else pure False
        anyPointer !position !end !step
          | position >= end = pure False
          | otherwise = do
              node <- readHalf operands position
              if node == emptyNode then anyPointer (position + step) end step else pure True
        -- The class of an absorbed function, or 'none'.
        classOf tag fieldCount stages = do
          function <- readField tagFunction tags tag
          if function == none
            then pure none
            else do
              parameters <- readField functionParameters functions function
              parameterCount <- readHalf operands parameters
              results <- readField functionResults functions function
              resultCount <- readHalf operands results
              let !firstParameter = parameters + 1 + fieldCount
                  !lastParameter = parameters + 1 + parameterCount
                  !firstResult = results + 2
                  !lastResult = results + 2 + 2 * resultCount
              absorbed <- (&&) <$> allLarge firstParameter lastParameter 1 <*> allLarge firstResult lastResult 2
              if absorbed
                then do
                  takes <- anyPointer firstParameter lastParameter 1
                  gives <- anyPointer firstResult lastResult 2
                  pure (4 * stages + (if takes then 1 else 0) + (if gives then 2 else 0))
                else pure none
        -- A class sees each site one time.
        callClass stages kind = do
          ensureBytes (partitionClasses me) (4 * (kind + 1))
          classes <- contents (partitionClasses me)
          seen <- readHalf classes kind
          writeHalf classes kind siteCount
          forSites seen $ \site -> do
            at <- siteOperands arrays site
            groupCount <- readHalf operands at
            when (stages <= groupCount) $ do
              when (kind .&. 1 /= 0) $ forArguments operands at stages (\_ argument -> sendEdge me nodes argument largeNode)
              when (kind .&. 2 /= 0) $
                if stages == groupCount
                  then do
                    results <- readHalf operands (at + 1)
                    forResults operands results (\target _ -> sendEdge me nodes largeNode target)
                  else do
                    first <- findKey (graphFirstGroups graph) (firstGroupsKey site stages)
                    if first == none
                      then sendRequest me overApplyLargeRequest site stages
                      else sendEdge me nodes largeNode first
        seeTag !position !place states
          | position >= tagCount = pure ()
          | position < oldTags && siteCount == oldSites = seeTag (position + partitionCount) (place + 1) states
          | otherwise = do
              word <- readWord largeTags position
              let !tag = upper word
                  !fieldCount = lower word
                  !firstSite = if position < oldTags then oldSites else 0
                  grow site = sendRequest me growLargeRequest site position
              kind <- readField tagKind tags tag
              stages <- readField tagStages tags tag
              if kind == constructorTag
                then forSites firstSite (\site -> groupsOf site >>= \groupCount -> when (stages >= groupCount) (grow site))
                else do
                  known <- readHalf states (2 * place)
                  entered <- readHalf states (2 * place + 1)
                  when (entered == 0 && stages <= mostGroups) $ do
                    writeHalf states (2 * place + 1) 1
                    readField tagLargeFields tags tag >>= enterFields me arrays tag
                  found <- if known /= 0 then pure known else classOf tag fieldCount stages
                  if found == none
                    then forSites firstSite $ \site -> do
                      groupCount <- groupsOf site
                      if stages > groupCount then grow site else callFunction graph index arrays site tag fieldCount
                    else do
                      when (known == 0) (writeHalf states (2 * place) found)
                      callClass stages found
                      when (stages > 1) $ forSites firstSite (\site -> groupsOf site >>= \groupCount -> when (stages > groupCount) (grow site))
              seeTag (position + partitionCount) (place + 1) states
    ensureBytes (partitionLargeTags me) (8 * (tagCount `unsafeShiftR` 4 + 1))
    contents (partitionLargeTags me) >>= seeTag index 0

