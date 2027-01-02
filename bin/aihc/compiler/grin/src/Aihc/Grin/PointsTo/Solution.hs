{-# LANGUAGE BangPatterns #-}

-- | The sets of the points-to analysis after the solver ends, and the
-- analysis of the sharing.
--
-- The sets of a large program have tens of millions of locations. They stay in
-- the arrays of the solver, thus no step copies them to trees. The locations
-- of a set have no order.
module Aihc.Grin.PointsTo.Solution
  ( Solution,
    solutionNodes,
    solutionLocations,
    sharedLocations,
    singleEntryLocations,
    Sharing (..),
    readSolution,
    ownerNode,
    members,
    locationTagNumber,
    isSingleEntry,

    -- * What a set has
    SetKind,
    setKind,
    hasAny,
    isEmptySet,
    hasUnknown,
    hasUnknownValue,
    hasThunk,
    hasSharedThunk,
  )
where

import Aihc.Grin.PointsTo.Arrays
import Aihc.Grin.PointsTo.Graph
import Control.Monad (forM_, unless, when)
import Data.Bits (unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.Int (Int32)
import Data.Primitive.ByteArray (ByteArray, indexByteArray, unsafeFreezeByteArray)
import Data.Primitive.SmallArray (SmallArray, indexSmallArray, smallArrayFromListN)
import Data.Vector (Vector)
import Data.Vector qualified as Vector

data Solution = Solution
  { -- | The number of the set nodes.
    solutionNodes :: !Int,
    -- | The number of the locations.
    solutionLocations :: !Int,
    -- | The number of the locations that two references can reach.
    sharedLocations :: !Int,
    -- | The number of the thunks that one evaluation at most enters.
    singleEntryLocations :: !Int,
    solutionNodeRecords :: !ByteArray,
    solutionLocationRecords :: !ByteArray,
    solutionSets :: !(SmallArray ByteArray),
    -- | The 'SetKind' of each set node that has a set.
    solutionKinds :: !ByteArray,
    -- | The single-entry thunks as a set of bits.
    solutionSingleEntry :: !ByteArray
  }

-- | What the analysis of the sharing needs of the program.
data Sharing = Sharing
  { -- | The set nodes whose locations are all shared.
    sharingNodes :: ![Int],
    -- | The locations that are shared.
    sharingLocations :: ![Int],
    -- | For each tag of a thunk, the set nodes of the results of its function
    -- and of its evaluation.
    sharingResults :: !(Vector ([Int], [Int])),
    -- | Whether a computation can run more than one time.
    sharingCaptures :: !Bool
  }

-- | Read the sets of a graph. The solver must not change the graph after this
-- call.
--
-- A location is shared when two references to its node can exist. A shared
-- node holds each of its fields, and a shared thunk keeps its result after its
-- update. Thus the locations of these sets are shared too.
--
-- A thunk has a single entry when its location is not shared and its function
-- gives a value in weak-head normal form. Only such a thunk can go without an
-- update frame: nothing evaluates its result again.
readSolution :: Graph -> Sharing -> IO Solution
readSolution graph sharing = do
  nodeCount <- readCounter graph nodeCounter
  locationCount <- readCounter graph locationCounter
  nodes <- contents (graphNodes graph)
  locations <- contents (graphLocations graph)
  operands <- bufferContents (graphOperands graph)
  sets <- smallArrayFromListN partitionCount <$> mapM (poolContents . partitionSets . partition graph) [0 .. partitionCount - 1]
  shared <- newNumbers (memberWords locationCount) 0
  seen <- newNumbers (memberWords nodeCount) 0
  waiting <- newBuffer 1024
  let visitNode node0 = do
        node <- representative nodes node0
        new <- insertMember seen node
        when new (pushWord waiting node)
      visitLocation location = unless (location <= unknownValueLocation) $ do
        new <- insertMember shared location
        when new $ do
          tag <- readField locationTag locations location
          fields <- readField locationFields locations location
          fieldCount <- readHalf operands fields
          forRange (fields + 1) (fields + 1 + fieldCount) (\position -> readHalf operands position >>= visitNode)
          let (results, evaluation) = sharingResults sharing Vector.! tag
          mapM_ visitNode results
          mapM_ visitNode evaluation
      forSet node action = do
        set <- readField nodeSet nodes node
        size <- readField nodeSize nodes node
        let !array = indexSmallArray sets (ownerOf node)
        forRange set (set + size) (\position -> readHalf array position >>= action)
      close = do
        count <- bufferLength waiting
        unless (count == 0) $ do
          node <- bufferContents waiting >>= \numbers -> readWord numbers (count - 1)
          setBufferLength waiting (count - 1)
          forSet node visitLocation
          close
      forSets action = forBelow nodeCount $ \node -> do
        parent <- readField nodeParent nodes node
        when (parent == node) (action node)
  mapM_ visitNode (sharingNodes sharing)
  mapM_ visitLocation (sharingLocations sharing)
  close
  kinds <- newNumbers (nodeCount `unsafeShiftR` 1 + 1) 0
  let addKind node (SetKind bits) = do
        old <- readHalf kinds node
        writeHalf kinds node (old .|. bits)
  forSets $ \node -> forSet node $ \location ->
    if location <= unknownValueLocation
      then addKind node (if location == unknownLocation then hasUnknown else hasUnknownValue)
      else do
        result <- readField locationResult locations location
        addKind node (if result == isValue then hasValue else hasThunk)
  -- Whether the function of each tag gives only values.
  givesValues <- newNumbers (Vector.length (sharingResults sharing)) 0
  forM_ (Vector.indexed (sharingResults sharing)) $ \(tag, (results, _)) -> do
    found <- mapM (\node -> representative nodes node >>= readHalf kinds) results
    writeWord givesValues tag (if any (\bits -> SetKind bits `hasAny` (hasUnknown <> hasThunk)) found then 0 else 1)
  singleEntry <- newNumbers (memberWords locationCount) 0
  sharedCount <- newNumbers 1 0
  singleCount <- newNumbers 1 0
  let count counter = readWord counter 0 >>= \value -> writeWord counter 0 (value + 1)
  forRange (unknownValueLocation + 1) locationCount $ \location -> do
    isShared <- testMember shared location
    if isShared
      then count sharedCount
      else do
        result <- readField locationResult locations location
        unless (result == isValue || sharingCaptures sharing) $ do
          values <- readField locationTag locations location >>= readWord givesValues
          when (values == 1) $ do
            _ <- insertMember singleEntry location
            count singleCount
  forSets $ \node -> do
    bits <- readHalf kinds node
    when (SetKind bits `hasAny` hasThunk) $ forSet node $ \location -> do
      result <- readField locationResult locations location
      unless (location <= unknownValueLocation || result == isValue) $ do
        single <- testMember singleEntry location
        unless single (addKind node hasSharedThunk)
  Solution nodeCount locationCount
    <$> readWord sharedCount 0
    <*> readWord singleCount 0
    <*> unsafeFreezeByteArray nodes
    <*> unsafeFreezeByteArray locations
    <*> (smallArrayFromListN partitionCount <$> mapM (unsafeFreezeByteArray . indexSmallArray sets) [0 .. partitionCount - 1])
    <*> unsafeFreezeByteArray kinds
    <*> unsafeFreezeByteArray singleEntry

half :: ByteArray -> Int -> Int
half array index = fromIntegral (indexByteArray array index :: Int32)
{-# INLINE half #-}

fieldOf :: Field -> ByteArray -> Int -> Int
fieldOf field array index = half array (fieldPosition field index)
{-# INLINE fieldOf #-}

-- | The set node that has the set of a set node.
ownerNode :: Solution -> Int -> Int
ownerNode solution node
  | parent == node = node
  | otherwise = ownerNode solution parent
  where
    parent = fieldOf nodeParent (solutionNodeRecords solution) node

-- | The locations of a set node, in no order.
members :: Solution -> Int -> [Int]
members solution node0 = [half array position | position <- [start .. start + size - 1]]
  where
    node = ownerNode solution node0
    start = fieldOf nodeSet (solutionNodeRecords solution) node
    size = fieldOf nodeSize (solutionNodeRecords solution) node
    array = indexSmallArray (solutionSets solution) (ownerOf node)

-- | The tag of the node that a location holds. An unknown location has
-- 'noTag'.
locationTagNumber :: Solution -> Int -> Int
locationTagNumber solution = fieldOf locationTag (solutionLocationRecords solution)

-- | Whether one evaluation at most enters the thunk of a location.
isSingleEntry :: Solution -> Int -> Bool
isSingleEntry solution location = (indexByteArray (solutionSingleEntry solution) (location `unsafeShiftR` 6) :: Int) .&. (1 `unsafeShiftL` (location .&. 63)) /= 0

-- | The kinds of the locations that a set has.
newtype SetKind = SetKind Int

instance Semigroup SetKind where
  SetKind left <> SetKind right = SetKind (left .|. right)

hasAny :: SetKind -> SetKind -> Bool
hasAny (SetKind bits) (SetKind wanted) = bits .&. wanted /= 0

setKind :: Solution -> Int -> SetKind
setKind solution node = SetKind (half (solutionKinds solution) (ownerNode solution node))

isEmptySet :: SetKind -> Bool
isEmptySet (SetKind bits) = bits == 0

-- | The set has 'unknownLocation', 'unknownValueLocation', a location of a
-- value, a thunk, or a thunk that more than one evaluation can enter.
hasUnknown, hasUnknownValue, hasValue, hasThunk, hasSharedThunk :: SetKind
hasUnknown = SetKind 1
hasUnknownValue = SetKind 2
hasValue = SetKind 4
hasThunk = SetKind 8
hasSharedThunk = SetKind 16
