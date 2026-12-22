{-# LANGUAGE BangPatterns #-}

-- | The queue of the inputs, and the selection of the next inputs. The
-- selection is the selection of AFL.
--
-- For each edge, the corpus keeps the best input with the edge. The best
-- input has the smallest product of length and work. The favored inputs are
-- a small set of best inputs that together have each edge. The fuzzer uses
-- them much more frequently than the other inputs.
module Aihc.Fuzz.Corpus
  ( Entry (..),
    Corpus,
    newCorpus,
    addEntry,
    replaceInput,
    markFuzzed,
    corpusEntries,
    corpusSize,
    favoredCount,
    lookupEntry,
    updateFavored,
    pickEntries,
  )
where

import Aihc.Fuzz.Coverage (Trace, emptyTrace, mapBytes, traceEdgeCount, traceEdges, traceWork)
import Aihc.Fuzz.Random (Draw, Seed, chance, runDraw)
import Control.Monad (forM_, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Primitive.PrimArray
import Data.Word (Word8)
import GHC.Exts (RealWorld)

data Entry = Entry
  { entryInput :: !ByteString,
    -- | The edges of the run. The corpus drops the trace of an entry that is
    -- not the best input of an edge.
    entryTrace :: !Trace,
    entryEdgeCount :: !Int,
    entryWork :: !Int,
    -- | The number of mutations between the first inputs and this input.
    entryDepth :: !Int,
    -- | The entry was in a round before.
    entryFuzzed :: !Bool,
    entryFavored :: !Bool
  }

data Corpus = Corpus
  { corpusMap :: !(IORef (IntMap Entry)),
    -- | The best entry of each edge, or -1.
    corpusBest :: !(MutablePrimArray RealWorld Int),
    -- | The cost of the best entry of each edge.
    corpusBestCost :: !(MutablePrimArray RealWorld Int),
    corpusBestChanged :: !(IORef Bool),
    -- | The next entry of the walk through the queue.
    corpusCursor :: !(IORef Int)
  }

newCorpus :: IO Corpus
newCorpus = do
  best <- newPrimArray mapBytes
  setPrimArray best 0 mapBytes (-1)
  cost <- newPrimArray mapBytes
  setPrimArray cost 0 mapBytes maxBound
  Corpus <$> newIORef IntMap.empty <*> pure best <*> pure cost <*> newIORef False <*> newIORef 0

-- | Add an input at the end of the queue, and give its number.
addEntry :: Corpus -> Int -> ByteString -> Trace -> IO Int
addEntry corpus depth input trace = do
  number <- IntMap.size <$> readIORef (corpusMap corpus)
  let entry =
        Entry
          { entryInput = input,
            entryTrace = trace,
            entryEdgeCount = traceEdgeCount trace,
            entryWork = traceWork trace,
            entryDepth = depth,
            entryFuzzed = False,
            entryFavored = False
          }
  modifyIORef' (corpusMap corpus) (IntMap.insert number entry)
  offerEntry corpus number entry
  pure number

-- | Make an entry the best entry of each edge for which it has the smallest
-- cost.
offerEntry :: Corpus -> Int -> Entry -> IO ()
offerEntry corpus number entry =
  forM_ (traceEdges (entryTrace entry)) $ \edge -> do
    old <- readPrimArray (corpusBestCost corpus) edge
    when (cost < old) $ do
      best <- readPrimArray (corpusBest corpus) edge
      writePrimArray (corpusBestCost corpus) edge cost
      when (best /= number) $ do
        writePrimArray (corpusBest corpus) edge number
        writeIORef (corpusBestChanged corpus) True
  where
    cost = entryCost entry

-- | The preference for an input. The length is one or more in the product,
-- so that the work of an empty input has a meaning.
entryCost :: Entry -> Int
entryCost entry = max 1 (BS.length (entryInput entry)) * max 1 (entryWork entry)

-- | Give an entry a shorter input with the same trace. The entry then has a
-- smaller cost, so it can become the best entry of more edges. An entry
-- without a trace is not the best entry of an edge, and it stays so.
replaceInput :: Corpus -> Int -> ByteString -> IO ()
replaceInput corpus number input = do
  entry <- (\old -> old {entryInput = input}) <$> lookupEntry corpus number
  modifyIORef' (corpusMap corpus) (IntMap.insert number entry)
  offerEntry corpus number entry

markFuzzed :: Corpus -> Int -> IO ()
markFuzzed corpus number =
  modifyIORef' (corpusMap corpus) (IntMap.adjust (\entry -> entry {entryFuzzed = True}) number)

corpusEntries :: Corpus -> IO (IntMap Entry)
corpusEntries = readIORef . corpusMap

corpusSize :: Corpus -> IO Int
corpusSize = fmap IntMap.size . corpusEntries

favoredCount :: Corpus -> IO Int
favoredCount = fmap (IntMap.size . IntMap.filter entryFavored) . corpusEntries

lookupEntry :: Corpus -> Int -> IO Entry
lookupEntry corpus number = (IntMap.! number) <$> corpusEntries corpus

-- | Select the favored entries again if the best entry of an edge changed.
-- The function goes through the edges. If no selected entry has the edge,
-- it selects the best entry of the edge.
updateFavored :: Corpus -> IO ()
updateFavored corpus = do
  changed <- readIORef (corpusBestChanged corpus)
  when changed $ do
    entries <- corpusEntries corpus
    covered <- newPrimArray mapBytes
    setPrimArray covered 0 mapBytes (0 :: Word8)
    let go !edge !best !favored
          | edge >= mapBytes = pure (best, favored)
          | otherwise = do
              number <- readPrimArray (corpusBest corpus) edge
              if number < 0
                then go (edge + 1) best favored
                else do
                  done <- readPrimArray covered edge
                  unless (done /= 0) $
                    forM_ (traceEdges (entryTrace (entries IntMap.! number))) $ \other ->
                      writePrimArray covered other 1
                  go (edge + 1) (IntSet.insert number best) (if done /= 0 then favored else IntSet.insert number favored)
    (best, favored) <- go 0 IntSet.empty IntSet.empty
    writeIORef (corpusMap corpus) $!
      IntMap.mapWithKey
        ( \number entry ->
            entry
              { entryFavored = IntSet.member number favored,
                entryTrace = if IntSet.member number best then entryTrace entry else emptyTrace
              }
        )
        entries
    writeIORef (corpusBestChanged corpus) False

-- | The entries of the next round, each with its number of mutated inputs.
-- The sum of these numbers is the size of the round.
--
-- The walk goes through the queue and starts again after the last entry. It
-- skips an entry with a probability of AFL. If a favored entry waits for
-- its first round, the walk skips 99% of the other entries. If no favored
-- entry waits, the walk skips 95% of the entries that are not favored and
-- had a round, and 75% of the entries that are not favored and had no
-- round.
pickEntries :: Corpus -> Seed -> Int -> IO [(Int, Int)]
pickEntries corpus seed size = do
  entries <- corpusEntries corpus
  cursor <- readIORef (corpusCursor corpus)
  let count = IntMap.size entries
      waiting = IntMap.keysSet (IntMap.filter (\entry -> entryFavored entry && not (entryFuzzed entry)) entries)
      average field = max 1 (sum (map field (IntMap.elems entries)) `div` max 1 count)
      averageWork = average entryWork
      averageEdges = average entryEdgeCount
      go :: Int -> Int -> IntSet.IntSet -> [(Int, Int)] -> Draw (Int, [(Int, Int)])
      go !position !left !pending picked
        | left <= 0 || count == 0 = pure (position, reverse picked)
        | otherwise = do
            let number = position `rem` count
                entry = entries IntMap.! number
                isPending = IntSet.member number pending
                skipPercent
                  | not (IntSet.null pending) = if isPending then 0 else 99
                  | entryFavored entry || count <= 10 = 0
                  | entryFuzzed entry || number `elem` map fst picked = 95
                  | otherwise = 75
            skip <- chance skipPercent
            if skip
              then go (position + 1) left pending picked
              else do
                let share = min left (energy averageWork averageEdges entry)
                go (position + 1) (left - share) (IntSet.delete number pending) ((number, share) : picked)
      (next, chosen) = runDraw seed (go cursor size waiting [])
  writeIORef (corpusCursor corpus) (if count == 0 then 0 else next `rem` count)
  pure chosen

-- | The number of mutated inputs that an entry gets in one round. An entry
-- with less work, more edges, or more mutations before it gets more.
energy :: Int -> Int -> Entry -> Int
energy averageWork averageEdges entry =
  max 16 (min 512 (64 * workFactor * edgeFactor * depthFactor `div` 64))
  where
    work = entryWork entry
    edges = entryEdgeCount entry
    -- Each factor is a number of quarters.
    workFactor
      | work > 4 * averageWork = 1
      | work > 2 * averageWork = 2
      | 4 * work < averageWork = 12
      | 2 * work < averageWork = 6
      | otherwise = 4
    edgeFactor
      | 2 * edges > 3 * averageEdges = 8
      | 2 * edges < averageEdges = 2
      | otherwise = 4
    depthFactor
      | entryDepth entry >= 8 = 12
      | entryDepth entry >= 4 = 8
      | otherwise = 4
