-- | A deterministic parallel map for the compiler passes.
--
-- Many passes walk each top-level declaration on its own. Such a walk is
-- a pure function of the declaration and of facts that the pass computes
-- one time for the whole program. 'parallelMap' applies such a function
-- to each element of a list on all the capabilities.
--
-- The result is the same list that 'map' gives. The number of threads
-- and the order in which the threads finish do not change it. Each
-- result is in normal form when the map returns it.
module Aihc.Util.Parallel
  ( parallelMap,
    parallelMapIO,
  )
where

import Control.Concurrent (forkIO, getNumCapabilities)
import Control.Concurrent.MVar (modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.DeepSeq (NFData, force)
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (forM, replicateM_)
import System.IO.Unsafe (unsafePerformIO)

-- | Apply a pure function to each element of a list, on all the
-- capabilities. The result is the result of 'map'. Each result is forced
-- to normal form on a worker thread.
--
-- A short list, or a run on one capability, gets 'map' with the same
-- forcing. If a result is an exception, the first exception in the order
-- of the list goes to the caller.
parallelMap :: (NFData b) => (a -> b) -> [a] -> [b]
parallelMap f inputs = unsafePerformIO $ do
  capabilities <- getNumCapabilities
  let chunks = chunksOf (chunkSize capabilities (length inputs)) inputs
  if capabilities <= 1 || length chunks <= 1
    then evaluate (force (map f inputs))
    else concat <$> runChunks capabilities (map (\chunk -> evaluate (force (map f chunk))) chunks)
{-# NOINLINE parallelMap #-}

-- | Run an action for each element of a list, on all the capabilities. The
-- results keep the order of the list. An exception of an action goes to the
-- caller, as in 'parallelMap'.
parallelMapIO :: (a -> IO b) -> [a] -> IO [b]
parallelMapIO action inputs = do
  capabilities <- getNumCapabilities
  concat <$> runChunks capabilities (map (mapM action) (chunksOf (chunkSize capabilities (length inputs)) inputs))

-- | The size of a chunk. Each capability gets approximately eight chunks,
-- so that a slow chunk does not hold the other threads. A chunk holds at
-- least one element.
chunkSize :: Int -> Int -> Int
chunkSize capabilities count = max 1 (count `div` (capabilities * 8))

chunksOf :: Int -> [a] -> [[a]]
chunksOf size values =
  case splitAt size values of
    ([], _) -> []
    (chunk, rest) -> chunk : chunksOf size rest

-- | Run the actions on the given number of threads, each action on the
-- next free thread. The results keep the order of the actions.
runChunks :: Int -> [IO value] -> IO [value]
runChunks threads actions = do
  results <- forM actions (const newEmptyMVar)
  queue <- newMVar (zip actions results)
  let worker = do
        next <- modifyMVar queue (\pending -> pure (drop 1 pending, take 1 pending))
        case next of
          [(action, result)] -> (try action >>= putMVar result) >> worker
          _ -> pure ()
  replicateM_ (max 1 (min threads (length actions))) (forkIO worker)
  outcomes <- mapM takeMVar results
  mapM (either (\err -> throwIO (err :: SomeException)) pure) outcomes
