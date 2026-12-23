{-# LANGUAGE BangPatterns #-}

-- | The edge coverage of the runs.
--
-- A run writes one counter of one byte for each control-flow edge. See
-- @countFuzzEdge@ in the Lir lowering. A counter goes into one of eight
-- buckets: 1, 2, 3, 4 to 7, 8 to 15, 16 to 31, 32 to 127, and 128 or more. A
-- run is novel when an edge has a bucket that no earlier run gave to this
-- edge. These are the rules of AFL.
module Aihc.Fuzz.Coverage
  ( mapBytes,
    bucket,
    Trace,
    traceFromCounters,
    readTrace,
    traceFeatures,
    traceEdges,
    traceEdgeCount,
    traceWork,
    traceIsEmpty,
    emptyTrace,
    commonTrace,
    edgesOnly,
    Seen,
    newSeen,
    countersAreNovel,
    countersHaveTrace,
    traceIsNovel,
    addTrace,
    seenEdgeCount,
    cull,
  )
where

import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (runST)
import Data.Bits (complement, countTrailingZeros, shiftL, shiftR, (.&.), (.|.))
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Primitive.PrimArray
import Data.Word (Word32, Word64, Word8)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peekByteOff)
import GHC.Exts (RealWorld)

-- | The number of counters. It is @AIHC_FUZZ_MAP_BYTES@ of the runtime.
mapBytes :: Int
mapBytes = 1 `shiftL` 20

-- | The bucket of a counter: one bit, or zero for an edge that did not run.
bucket :: Word8 -> Word8
bucket count
  | count <= 2 = count
  | count == 3 = 4
  | count <= 7 = 8
  | count <= 15 = 16
  | count <= 31 = 32
  | count <= 127 = 64
  | otherwise = 128

-- | The edges of a run in ascending order, each with its bucket. An element
-- holds the number of the edge above the eight bits of the bucket.
newtype Trace = Trace (PrimArray Word32)
  deriving (Eq, Show)

emptyTrace :: Trace
emptyTrace = Trace (primArrayFromList [])

traceIsEmpty :: Trace -> Bool
traceIsEmpty trace = traceEdgeCount trace == 0

element :: Int -> Word8 -> Word32
element edge bits = (fromIntegral edge `shiftL` 8) .|. fromIntegral bits

elementEdge :: Word32 -> Int
elementEdge word = fromIntegral (word `shiftR` 8)

elementBits :: Word32 -> Word8
elementBits word = fromIntegral (word .&. 255)

-- | The trace of a list of edges and their counters.
traceFromCounters :: [(Int, Word8)] -> Trace
traceFromCounters counters =
  Trace (primArrayFromList [element edge (bucket count) | (edge, count) <- IntMap.toAscList (IntMap.fromList counters), count /= 0])

-- | Fold the counters that are not zero, in the order of the edges.
foldCounters :: Ptr Word8 -> (a -> Int -> Word8 -> IO a) -> a -> IO a
foldCounters counters step = goWord 0
  where
    size = mapBytes `div` 8
    goWord !start !accumulator = do
      index <- fromIntegral <$> nextWord (castPtr counters) (fromIntegral start) (fromIntegral size)
      if index >= size
        then pure accumulator
        else goByte (8 * index) (8 * index + 8) accumulator >>= goWord (index + 1)
    goByte !edge !end !accumulator
      | edge >= end = pure accumulator
      | otherwise = do
          count <- peekByteOff counters edge :: IO Word8
          if count == 0
            then goByte (edge + 1) end accumulator
            else step accumulator edge count >>= goByte (edge + 1) end

-- | The first word from the index that is not zero, or the size.
foreign import ccall unsafe "aihc_fuzz_next_word"
  nextWord :: Ptr Word64 -> Word64 -> Word64 -> IO Word64

-- | The trace of the counters of a run.
readTrace :: Ptr Word8 -> IO Trace
readTrace counters = do
  size <- foldCounters counters (\total _ _ -> pure (total + 1)) 0
  elements <- newPrimArray size
  _ <- foldCounters counters (\index edge count -> (index + 1) <$ writePrimArray elements index (element edge (bucket count))) 0
  Trace <$> unsafeFreezePrimArray elements

-- | The edges of a trace with their buckets. Each number stands for one edge
-- and one bucket.
traceFeatures :: Trace -> [Int]
traceFeatures (Trace elements) = map fromIntegral (primArrayToList elements)

traceEdges :: Trace -> [Int]
traceEdges (Trace elements) = map elementEdge (primArrayToList elements)

traceEdgeCount :: Trace -> Int
traceEdgeCount (Trace elements) = sizeofPrimArray elements

-- | An estimate of the work of the run: the sum of the smallest counts of
-- the buckets. The elapsed time is different in each run. This number is
-- not, so the decisions that use it are the same for the same seed.
traceWork :: Trace -> Int
traceWork (Trace elements) = foldlPrimArray' (\total word -> total + least (elementBits word)) 0 elements
  where
    least bits
      | bits <= 2 = fromIntegral bits
      | bits == 4 = 3
      | bits == 128 = 128
      | otherwise = fromIntegral bits `div` 2

-- | The part that two traces of one input have in common. An edge that is
-- not the same in the two runs depends on more than the input.
commonTrace :: Trace -> Trace -> Trace
commonTrace left@(Trace leftElements) (Trace rightElements)
  | leftElements == rightElements = left
  | otherwise = Trace (primArrayFromList (go (primArrayToList leftElements) (primArrayToList rightElements)))
  where
    go lefts@(l : ls) rights@(r : rs) =
      case compare l r of
        EQ -> l : go ls rs
        LT -> go ls rights
        GT -> go lefts rs
    go _ _ = []

-- | The trace with one bucket for all counts.
edgesOnly :: Trace -> Trace
edgesOnly (Trace elements) = Trace (mapPrimArray (\word -> element (elementEdge word) 1) elements)

-- | The buckets of each edge that the runs gave up to now.
newtype Seen = Seen (MutablePrimArray RealWorld Word8)

newSeen :: IO Seen
newSeen = do
  buckets <- newPrimArray mapBytes
  setPrimArray buckets 0 mapBytes 0
  pure (Seen buckets)

-- | Whether the counters of a run have an edge or a bucket that is new.
-- This test runs after each run, so it makes no trace.
countersAreNovel :: Seen -> Ptr Word8 -> IO Bool
countersAreNovel (Seen buckets) counters =
  foldCounters
    counters
    ( \novel edge count ->
        if novel
          then pure True
          else (\old -> bucket count .&. complement old /= 0) <$> readPrimArray buckets edge
    )
    False

-- | Whether the trace of the counters of a run is the given trace. This test
-- makes no trace.
countersHaveTrace :: Trace -> Ptr Word8 -> IO Bool
countersHaveTrace (Trace elements) counters =
  (== size)
    <$> foldCounters
      counters
      ( \index edge count ->
          -- The index stays at -1 after the first difference.
          pure (if index >= 0 && index < size && indexPrimArray elements index == element edge (bucket count) then index + 1 else -1)
      )
      0
  where
    size = sizeofPrimArray elements

traceIsNovel :: Seen -> Trace -> IO Bool
traceIsNovel (Seen buckets) (Trace elements) = go 0
  where
    go !index
      | index >= sizeofPrimArray elements = pure False
      | otherwise = do
          let word = indexPrimArray elements index
          old <- readPrimArray buckets (elementEdge word)
          if elementBits word .&. complement old /= 0 then pure True else go (index + 1)

-- | Add a trace, and give the number of edges that are new.
addTrace :: Seen -> Trace -> IO Int
addTrace (Seen buckets) (Trace elements) = go 0 0
  where
    go !index !new
      | index >= sizeofPrimArray elements = pure new
      | otherwise = do
          let word = indexPrimArray elements index
              edge = elementEdge word
          old <- readPrimArray buckets edge
          writePrimArray buckets edge (old .|. elementBits word)
          go (index + 1) (if old == 0 then new + 1 else new :: Int)

seenEdgeCount :: Seen -> IO Int
seenEdgeCount (Seen buckets) = go 0 0
  where
    go !edge !total
      | edge >= mapBytes = pure total
      | otherwise = do
          bits <- readPrimArray buckets edge
          go (edge + 1) (if bits == 0 then total else total + 1 :: Int)

-- | The positions of a small part of the traces that has each edge and each
-- bucket of all the traces. The traces must be in the order of preference.
--
-- The function starts with the features that the fewest traces have. For
-- each feature that no selected trace has, it selects the first trace with
-- the feature. This is the method of @afl-cmin@.
cull :: [Trace] -> [Int]
cull traces = runST $ do
  -- A map from each feature to a pair needs much more memory than these
  -- arrays, which have one element for each possible feature.
  counts <- newPrimArray featureSlots
  setPrimArray counts 0 featureSlots (0 :: Word32)
  firsts <- newPrimArray featureSlots
  setPrimArray firsts 0 featureSlots (0 :: Word32)
  forM_ (IntMap.toList numbered) $ \(position, trace) ->
    forM_ (traceFeatures trace) $ \feature -> do
      let slot = featureSlot feature
      count <- readPrimArray counts slot
      when (count == 0) (writePrimArray firsts slot (fromIntegral position))
      writePrimArray counts slot (count + 1)
  finalCounts <- unsafeFreezePrimArray counts
  finalFirsts <- unsafeFreezePrimArray firsts
  covered <- newPrimArray featureSlots
  setPrimArray covered 0 featureSlots (0 :: Word8)
  let used = [slot | slot <- [0 .. featureSlots - 1], indexPrimArray finalCounts slot /= 0]
      cover feature = writePrimArray covered (featureSlot feature) 1
      select !chosen slot = do
        done <- readPrimArray covered slot
        if done /= 0
          then pure chosen
          else do
            let position = fromIntegral (indexPrimArray finalFirsts slot)
            forM_ (traceFeatures (numbered IntMap.! position)) cover
            pure (IntSet.insert position chosen)
  IntSet.toAscList <$> foldM select IntSet.empty (sortOn (\slot -> (indexPrimArray finalCounts slot, indexPrimArray finalFirsts slot)) used)
  where
    numbered = IntMap.fromList (zip [0 ..] traces)

-- | The number of the possible features: each edge has eight buckets.
featureSlots :: Int
featureSlots = mapBytes * 8

-- | The position of a feature in an array of all the features. A bucket is
-- one bit of eight, so the position holds only the number of the bit.
featureSlot :: Int -> Int
featureSlot feature = (feature `shiftR` 8) * 8 + countTrailingZeros (fromIntegral feature :: Word8)
