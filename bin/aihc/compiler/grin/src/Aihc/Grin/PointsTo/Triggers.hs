{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MultiWayIf #-}

-- | The triggers of the points-to analysis, and the messages that they send.
--
-- A trigger runs in a phase of the solver, and the thread of a partition runs
-- it. It writes only the messages, the edges, and the requests of its
-- partition. Work that makes set nodes or locations is a request, see
-- "Aihc.Grin.PointsTo.Requests".
module Aihc.Grin.PointsTo.Triggers
  ( -- * Triggers
    Trigger (..),
    triggerNumbers,
    evalKind,
    fetchKind,
    applyKind,
    cellReadKind,
    cellWriteKind,
    placeTrigger,
    forTriggers,
    Locations (..),
    runTrigger,
    forOperands,

    -- * Messages
    placeIn,
    placeArray,
    placePosition,
    arrayOf,
    arrayCount,
    sendList,
    sendLocation,
    sendEdge,

    -- * Applications
    Arrays (..),
    readArrays,
    siteOperands,
    forArguments,
    forResults,
    applyUnknown,
    enterFields,
    callFunction,
    connectResults,
    shapeKey,
    firstGroupsKey,

    -- * Requests
    sendRequest,
    escapeRequest,
    unknownRequest,
    overApplyRequest,
    growRequest,
    largeTagRequest,
    growLargeRequest,
    overApplyLargeRequest,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Aihc.Grin.PointsTo.Graph
import Control.Monad (unless, when)
import Data.Bits (unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.IORef (modifyIORef')
import Data.Primitive.SmallArray (indexSmallArray)

-- * Triggers

-- | What a location that reaches a set node does.
data Trigger
  = -- | The evaluation result goes to the set node.
    TriggerEval !Int
  | -- | The fields of the nodes with the tag go to set nodes. The operands
    -- have the number of the fields, and the position, the set node, and the
    -- unknown location of each.
    TriggerFetch !Int !Int
  | -- | All fields of the nodes with the tag go to the set node.
    TriggerFetchAll !Int !Int
  | -- | The apply site applies the location.
    TriggerApply !Int
  | -- | A @readMutVar#@ of the location. The value goes to the set node.
    TriggerCellRead !Int
  | -- | A @writeMutVar#@ to the location of the value of the set node.
    TriggerCellWrite !Int
  | -- | The location escapes.
    TriggerEscape
  | -- | The location is in the set of the large node.
    TriggerLarge

evalKind, fetchKind, fetchAllKind, applyKind, cellReadKind, cellWriteKind, escapeKind, largeKind :: Int
evalKind = 0
fetchKind = 1
fetchAllKind = 2
applyKind = 3
cellReadKind = 4
cellWriteKind = 5
escapeKind = 6
largeKind = 7

-- | A trigger as three numbers: its kind and two operands.
triggerNumbers :: Trigger -> (Int, Int, Int)
triggerNumbers trigger =
  case trigger of
    TriggerEval target -> (evalKind, target, 0)
    TriggerFetch tag fields -> (fetchKind, tag, fields)
    TriggerFetchAll tag target -> (fetchAllKind, tag, target)
    TriggerApply site -> (applyKind, site, 0)
    TriggerCellRead target -> (cellReadKind, target, 0)
    TriggerCellWrite value -> (cellWriteKind, value, 0)
    TriggerEscape -> (escapeKind, 0, 0)
    TriggerLarge -> (largeKind, 0, 0)

-- | Add a trigger to the list of a representative set node. A trigger has two
-- words: the next trigger and the kind, and the two operands.
placeTrigger :: Graph -> Int -> Int -> Int -> Int -> IO ()
placeTrigger graph node kind a b = do
  nodes <- contents (graphNodes graph)
  next <- readField nodeTriggers nodes node
  at <- bufferLength (graphTriggers graph)
  pushWords (graphTriggers graph) (pair kind next) (pair b a)
  writeField nodeTriggers nodes node (at `unsafeShiftR` 1)
  when (node == largeNode) (modifyIORef' (graphNewTriggers graph) ((kind, a, b) :))

-- | Do an action for each trigger of a set node.
forTriggers :: Graph -> Int -> (Int -> Int -> Int -> IO ()) -> IO ()
forTriggers graph first action = go first
  where
    go !trigger = unless (trigger == none) $ do
      triggers <- bufferContents (graphTriggers graph)
      word <- readWord triggers (2 * trigger)
      operands <- readWord triggers (2 * trigger + 1)
      action (upper word) (lower operands) (upper operands)
      go (signedLower word)
{-# INLINE forTriggers #-}

-- * Messages

-- | The place of a list of locations: an array, and the position in it. The
-- arrays are the sets of each partition, the lists of each producer, and
-- 'graphUnknown'.
placeIn :: Int -> Int -> Int
placeIn array position = array `unsafeShiftL` 40 .|. position
{-# INLINE placeIn #-}

placeArray, placePosition :: Int -> Int
placeArray place = place `unsafeShiftR` 40
{-# INLINE placeArray #-}
placePosition place = place .&. 0xFFFFFFFFFF
{-# INLINE placePosition #-}

-- | The array of the lists of a producer.
listsOf :: Int -> Int
listsOf producer = partitionCount + producer

unknownArray :: Int
unknownArray = listsOf (sequentialPart + 1)

arrayCount :: Int
arrayCount = unknownArray + 1

-- | An array that a place can name.
arrayOf :: Graph -> Int -> IO Numbers
arrayOf graph array
  | array < partitionCount = poolContents (partitionSets (partition graph array))
  | array == unknownArray = pure (graphUnknown graph)
  | otherwise = bufferContents (partitionLists (partition graph (array - partitionCount)))

-- | Send a list of locations to a representative set node.
sendList :: Partition -> Int -> Int -> Int -> IO ()
sendList me target place count =
  pushWords (indexSmallArray (partitionMessages me) (ownerOf target)) (pair target count) place
{-# INLINE sendList #-}

-- | Send one location to a set node.
sendLocation :: Graph -> Int -> Numbers -> Int -> Int -> IO ()
sendLocation graph producer nodes target0 location = unless (target0 == emptyNode) $ do
  let !me = partition graph producer
  target <- representative nodes target0
  if location <= unknownValueLocation
    then sendList me target (placeIn unknownArray location) 1
    else do
      at <- bufferLength (partitionLists me)
      pushHalf (partitionLists me) location
      sendList me target (placeIn (listsOf producer) at) 1

-- | Send a new edge to the partition of its first set node.
sendEdge :: Partition -> Numbers -> Int -> Int -> IO ()
sendEdge me nodes from0 to0 = unless (from0 == emptyNode || to0 == emptyNode) $ do
  from <- representative nodes from0
  to <- representative nodes to0
  unless (from == to) (pushWord (indexSmallArray (partitionNewEdges me) (ownerOf from)) (pair from to))
{-# INLINE sendEdge #-}

-- * What the triggers do

-- | The arrays of a graph that do not change in a phase.
data Arrays = Arrays
  { _arrayNodes :: !Numbers,
    _arrayLocations :: !Numbers,
    _arrayTags :: !Numbers,
    _arrayFunctions :: !Numbers,
    arrayOperands :: !Numbers,
    arraySites :: !Numbers
  }

readArrays :: Graph -> IO Arrays
readArrays graph =
  Arrays
    <$> contents (graphNodes graph)
    <*> contents (graphLocations graph)
    <*> contents (graphTags graph)
    <*> contents (graphFunctions graph)
    <*> bufferContents (graphOperands graph)
    <*> bufferContents (graphSites graph)

-- | A list of locations: its array, its place, and its length.
data Locations = Locations !Numbers !Int !Int

forLocations :: Locations -> (Int -> IO ()) -> IO ()
forLocations (Locations array place count) action =
  let !start = placePosition place
   in forRange start (start + count) (\position -> readHalf array position >>= action)
{-# INLINE forLocations #-}

-- | A trigger sees the locations of a list for the first time. The producer
-- sends the messages and the edges.
runTrigger :: Graph -> Int -> Locations -> Int -> Int -> Int -> IO ()
runTrigger graph producer locations kind a b
  | kind == evalKind = evaluateLocations graph producer locations a
  | kind == fetchKind = fetchFields graph producer locations a b
  | kind == applyKind = applyLocations graph producer locations a
  | kind == largeKind = enterLarge graph producer locations
  | otherwise = do
      nodes <- contents (graphNodes graph)
      records <- contents (graphLocations graph)
      tags <- contents (graphTags graph)
      operands <- bufferContents (graphOperands graph)
      let !me = partition graph producer
          unknown location = location <= unknownValueLocation
      if
        | kind == escapeKind -> forLocations locations $ \location -> unless (unknown location) (sendRequest me escapeRequest 0 location)
        | kind == fetchAllKind -> forLocations locations $ \location ->
            if unknown location
              then sendLocation graph producer nodes b unknownLocation
              else do
                tag <- readField locationTag records location
                when (tag == a) $ do
                  fields <- readField locationFields records location
                  forOperands operands fields (\field -> sendEdge me nodes field b)
        -- Only a cell can get to an operation on a cell. The large node also
        -- gives other locations.
        | kind == cellReadKind -> forLocations locations $ \location ->
            if unknown location
              then sendLocation graph producer nodes a unknownLocation
              else do
                object <- readField locationTag records location >>= readField tagKind tags
                when (object == cellKindTag) $ do
                  fields <- readField locationFields records location
                  field <- readHalf operands (fields + 1)
                  sendEdge me nodes field a
        -- Of a weak object, the program can only write the last field.
        | otherwise -> forLocations locations $ \location ->
            if unknown location
              then sendEdge me nodes a escapeNode
              else do
                object <- readField locationTag records location >>= readField tagKind tags
                when (object >= cellKindTag) $ do
                  fields <- readField locationFields records location
                  fieldCount <- readHalf operands fields
                  field <- readHalf operands (fields + fieldCount)
                  sendEdge me nodes a field

-- | Do an action for each operand of a list.
forOperands :: Numbers -> Int -> (Int -> IO ()) -> IO ()
forOperands operands at action = do
  count <- readHalf operands at
  forRange (at + 1) (at + 1 + count) (\position -> readHalf operands position >>= action)
{-# INLINE forOperands #-}

-- | Evaluate locations. A value is its own result, and most of the locations
-- are values. Thus the target frequently gets the list as it is.
evaluateLocations :: Graph -> Int -> Locations -> Int -> IO ()
evaluateLocations graph producer (Locations array place count) target0 = do
  nodes <- contents (graphNodes graph)
  records <- contents (graphLocations graph)
  target <- representative nodes target0
  let !me = partition graph producer
      !lists = partitionLists me
      !start = placePosition place
      !end = start + count
      firstOther !position
        | position == end = pure end
        | otherwise = do
            result <- readHalf array position >>= readField locationResult records
            if result == isValue then firstOther (position + 1) else pure position
  other <- firstOther start
  if other == end
    then sendList me target place count
    else do
      at <- bufferLength lists
      out <- bufferRoom lists (4 * (at + count))
      let go !position !next
            | position == end = pure next
            | otherwise = do
                location <- readHalf array position
                result <- readField locationResult records location
                if
                  | result == isValue -> writeHalf out next location >> go (position + 1) (next + 1)
                  | result == isUnknown -> writeHalf out next unknownValueLocation >> go (position + 1) (next + 1)
                  | otherwise -> sendEdge me nodes result target >> go (position + 1) next
      next <- go start at
      when (next > at) $ do
        setBufferLength lists next
        sendList me target (placeIn (listsOf producer) at) (next - at)

fetchFields :: Graph -> Int -> Locations -> Int -> Int -> IO ()
fetchFields graph producer locations tag wanted = do
  nodes <- contents (graphNodes graph)
  records <- contents (graphLocations graph)
  operands <- bufferContents (graphOperands graph)
  wantedCount <- readHalf operands wanted
  let !me = partition graph producer
  forLocations locations $ \location ->
    if location <= unknownValueLocation
      then forBelow wantedCount $ \index -> do
        target <- readHalf operands (wanted + 2 + 3 * index)
        unknown <- readHalf operands (wanted + 3 + 3 * index)
        sendLocation graph producer nodes target unknown
      else do
        found <- readField locationTag records location
        when (found == tag) $ do
          fields <- readField locationFields records location
          fieldCount <- readHalf operands fields
          forBelow wantedCount $ \index -> do
            field <- readHalf operands (wanted + 1 + 3 * index)
            target <- readHalf operands (wanted + 2 + 3 * index)
            when (field < fieldCount) $ do
              from <- readHalf operands (fields + 1 + field)
              sendEdge me nodes from target

-- | Locations come into the large node. Only the partition of the large node
-- writes the lists of its locations.
enterLarge :: Graph -> Int -> Locations -> IO ()
enterLarge graph producer locations = do
  nodes <- contents (graphNodes graph)
  records <- contents (graphLocations graph)
  tags <- contents (graphTags graph)
  operands <- bufferContents (graphOperands graph)
  let !me = partition graph producer
  forLocations locations $ \location ->
    if location <= unknownValueLocation
      then sendRequest me unknownRequest 0 0
      else do
        tag <- readField locationTag records location
        readField tagLargeLocations tags tag >>= writeField locationNext records location
        writeField tagLargeLocations tags tag location
        fields <- readField locationFields records location
        fieldCount <- readHalf operands fields
        stages <- readField tagStages tags tag
        when (stages > 0) $ do
          new <- insertKey (graphLargeTagSet graph) (pair tag fieldCount) 0
          when new (sendRequest me largeTagRequest 0 (pair tag fieldCount))
        wanted <- readField tagLargeFieldCount tags tag
        when (wanted > 0) $ do
          targets <- readField tagLargeFields tags tag
          forRange 1 (min wanted fieldCount + 1) $ \field -> do
            from <- readHalf operands (fields + field)
            to <- readHalf operands (targets + field)
            sendEdge me nodes from to

-- | Apply locations at an apply site. A closure takes as many argument groups
-- as it has stages. When it takes all its stages before the groups end, its
-- result gets the other groups. When the groups end first, the result is a
-- partial application.
applyLocations :: Graph -> Int -> Locations -> Int -> IO ()
applyLocations graph producer locations site = do
  arrays@(Arrays nodes records tags _ operands _) <- readArrays graph
  saturated <- contents (partitionSaturated (partition graph producer))
  at <- siteOperands arrays site
  groupCount <- readHalf operands at
  let !me = partition graph producer
      -- The fields of a partial application are the fields and the arguments.
      grow location tag fields = do
        fieldCount <- readHalf operands fields
        shape <- findKey (graphShapes graph) (shapeKey site tag fieldCount)
        if shape == none
          then sendRequest me growRequest site location
          else do
            shapeFields <- readField locationFields records shape
            forRange 1 (fieldCount + 1) $ \field -> do
              from <- readHalf operands (fields + field)
              to <- readHalf operands (shapeFields + field)
              sendEdge me nodes from to
  forLocations locations $ \location ->
    if location <= unknownValueLocation
      then applyUnknown arrays at (sendEdge me nodes) (sendLocation graph producer nodes)
      else do
        tag <- readField locationTag records location
        object <- readField tagKind tags tag
        stages <- readField tagStages tags tag
        fields <- readField locationFields records location
        if
          | object == constructorTag -> when (stages >= groupCount) (grow location tag fields)
          | object == closureTag && stages > groupCount -> grow location tag fields
          | object == closureTag && stages > 0 -> do
              -- The edges from the fields do not depend on the apply site.
              first <- insertMember saturated location
              when first (enterFields me arrays tag fields)
              -- The other edges depend only on the apply site and the tag.
              new <- insertKey (partitionApplied me) (pair site tag) 0
              when new $ do
                fieldCount <- readHalf operands fields
                callFunction graph producer arrays site tag fieldCount
          | otherwise -> pure ()

-- | The position of the operands of an apply site. See 'newSite'.
siteOperands :: Arrays -> Int -> IO Int
siteOperands arrays = readHalf (arraySites arrays)
{-# INLINE siteOperands #-}

-- | Do an action for each argument of some groups of an apply site that is a
-- pointer: for the groups before the given one, or for all groups.
forArguments :: Numbers -> Int -> Int -> (Int -> Int -> IO ()) -> IO ()
forArguments operands at groups action = do
  groupCount <- readHalf operands at
  argumentCount <-
    if groups >= groupCount
      then readHalf operands (at + 2)
      else sumBelow groups (\group -> readHalf operands (at + 3 + group))
  forBelow argumentCount $ \index -> do
    argument <- readHalf operands (at + 3 + groupCount + index)
    unless (argument == none) (action index argument)
{-# INLINE forArguments #-}

-- | An apply site applies code that the program cannot see. The functions get
-- the edges and the locations.
applyUnknown :: Arrays -> Int -> (Int -> Int -> IO ()) -> (Int -> Int -> IO ()) -> IO ()
applyUnknown arrays at edge place = do
  let !operands = arrayOperands arrays
  forArguments operands at maxBound (\_ argument -> edge argument escapeNode)
  -- The code of an unknown closure can raise any value.
  place raisedNode unknownLocation
  results <- readHalf operands (at + 1)
  forResults operands results place

-- | A closure gives its fields to the parameters of its function. The fields
-- of a function that the program does not have escape.
enterFields :: Partition -> Arrays -> Int -> Int -> IO ()
enterFields me (Arrays nodes _ tags functions operands _) tag fields = do
  function <- readField tagFunction tags tag
  if function == none
    then forOperands operands fields (\field -> sendEdge me nodes field escapeNode)
    else do
      fieldCount <- readHalf operands fields
      parameters <- readField functionParameters functions function
      parameterCount <- readHalf operands parameters
      forRange 1 (min fieldCount parameterCount + 1) $ \field -> do
        from <- readHalf operands (fields + field)
        to <- readHalf operands (parameters + field)
        sendEdge me nodes from to

-- | An apply site calls the function of a closure that takes no more groups
-- than the site has. The arguments go to the parameters after the fields.
callFunction :: Graph -> Int -> Arrays -> Int -> Int -> Int -> IO ()
callFunction graph producer arrays@(Arrays nodes _ tags functions operands _) site tag fieldCount = do
  let !me = partition graph producer
  at <- siteOperands arrays site
  groupCount <- readHalf operands at
  stages <- readField tagStages tags tag
  function <- readField tagFunction tags tag
  if function == none
    then applyUnknown arrays at (sendEdge me nodes) (sendLocation graph producer nodes)
    else do
      parameters <- readField functionParameters functions function
      parameterCount <- readHalf operands parameters
      forArguments operands at stages $ \index argument ->
        when (fieldCount + index < parameterCount) $ do
          to <- readHalf operands (parameters + 1 + fieldCount + index)
          sendEdge me nodes argument to
      from <- readField functionResults functions function
      if stages == groupCount
        then do
          results <- readHalf operands (at + 1)
          connectResults operands from results (sendEdge me nodes)
        else do
          first <- findKey (graphFirstGroups graph) (firstGroupsKey site stages)
          if first == none
            then sendRequest me overApplyRequest site tag
            else forResults operands from (\node _ -> sendEdge me nodes node first)

-- | The key of a shape of partial application: the apply site, and the tag and
-- the number of fields of the location that it applies. See 'mostSites' and
-- 'mostTags'.
--
-- The tag alone is not sufficient. A partial application of a constructor can
-- have no field for an argument.
shapeKey :: Int -> Int -> Int -> Int
shapeKey site tag fieldCount = site `unsafeShiftL` 40 .|. tag `unsafeShiftL` 16 .|. fieldCount

-- | The results of a callee go to the results of a call site.
connectResults :: Numbers -> Int -> Int -> (Int -> Int -> IO ()) -> IO ()
connectResults operands source target edge = do
  sourceCount <- readHalf operands source
  sourceCommon <- readHalf operands (source + 1)
  targetCount <- readHalf operands target
  targetCommon <- readHalf operands (target + 1)
  let connect from to = do
        from' <- readHalf operands (source + 2 + 2 * from)
        to' <- readHalf operands (target + 2 + 2 * to)
        edge from' to'
  if
    | targetCommon == 1 -> forBelow sourceCount (`connect` 0)
    | sourceCommon == 1 -> forBelow targetCount (connect 0)
    | otherwise -> forBelow (min sourceCount targetCount) (\index -> connect index index)
{-# INLINE connectResults #-}

-- | Do an action for the set node and the unknown location of each result.
forResults :: Numbers -> Int -> (Int -> Int -> IO ()) -> IO ()
forResults operands results action = do
  count <- readHalf operands results
  forBelow count $ \index -> do
    node <- readHalf operands (results + 2 + 2 * index)
    unknown <- readHalf operands (results + 3 + 2 * index)
    action node unknown
{-# INLINE forResults #-}

firstGroupsKey :: Int -> Int -> Int
firstGroupsKey site stages = pair site stages
{-# INLINE firstGroupsKey #-}

-- * Requests

-- | Ask for work that makes set nodes or locations, or that is not frequent. A
-- request has a kind, an apply site or zero, and a value.
sendRequest :: Partition -> Int -> Int -> Int -> IO ()
sendRequest me kind site = pushWords (partitionRequests me) (pair site kind)
{-# INLINE sendRequest #-}

escapeRequest, unknownRequest, overApplyRequest, growRequest, largeTagRequest, growLargeRequest, overApplyLargeRequest :: Int
-- | The value is a location that escapes.
escapeRequest = 0

-- | The large node gets an unknown location.
unknownRequest = 1

-- | The value is the tag of a closure that takes fewer argument groups than the
-- apply site has.
overApplyRequest = 2

-- | The value is a location that takes more argument groups than the apply site
-- has.
growRequest = 3

-- | The value is a new tag of the large node with its number of fields.
largeTagRequest = 4

-- | The value is the position in 'graphLargeTags' of a tag that takes more
-- argument groups than the apply site of the large node has.
growLargeRequest = 5

-- | The value is the number of groups of absorbed functions that take fewer
-- groups than the apply site of the large node has.
overApplyLargeRequest = 6
