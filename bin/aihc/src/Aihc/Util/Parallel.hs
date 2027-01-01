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
  ( evaluateBefore,
    evaluateInOrder,
    parallelMap,
    parallelMapIO,
    shareCells,
  )
where

import Control.Concurrent (forkIO, getNumCapabilities)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, swapMVar, takeMVar)
import Control.DeepSeq (NFData, force)
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (forM, replicateM_, void, when)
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
    else do
      -- A thread evaluates the results of a chunk, and this thread then
      -- reads them. Thus the action of a chunk names no mutable object, see
      -- 'Cells'. The evaluation of a failed chunk here gives its exception.
      let results = map (force . map f) chunks
      runActions capabilities (map (void . evaluate) results)
      concat <$> mapM evaluate results
{-# NOINLINE parallelMap #-}

-- | Evaluate each element of a list to weak head normal form, on all the
-- capabilities. The threads take the elements in the order of the list.
--
-- An element can read other elements. A thread that reads an element that
-- another thread evaluates waits for it. Thus each capability gets two
-- threads, and the elements that the others read must come first.
--
-- On one capability, or for a list of one element, the function does
-- nothing. An element that is an exception gives the exception to each
-- reader of the element.
evaluateInOrder :: [a] -> ()
evaluateInOrder elements = unsafePerformIO (runInOrder elements)
{-# NOINLINE evaluateInOrder #-}

-- | Evaluate each element as 'evaluateInOrder' does, and then the value.
--
-- The value can be strict in the elements. An optimizer can evaluate the
-- elements of such a value before a call of 'evaluateInOrder', one after
-- the other. Here the value is an argument that the function reads after an
-- effect.
evaluateBefore :: [a] -> value -> value
evaluateBefore elements value = unsafePerformIO (runInOrder elements >> evaluate value)
{-# NOINLINE evaluateBefore #-}

runInOrder :: [a] -> IO ()
runInOrder elements = do
  capabilities <- getNumCapabilities
  when (capabilities > 1 && not (null (drop 1 elements))) $
    runActions (2 * capabilities) (map (void . evaluate) elements)

-- | Run an action for each element of a list, on all the capabilities. The
-- results keep the order of the list. An exception of an action goes to the
-- caller, as in 'parallelMap'.
parallelMapIO :: (a -> IO b) -> [a] -> IO [b]
parallelMapIO action inputs = do
  capabilities <- getNumCapabilities
  results <- forM (chunksOf (chunkSize capabilities (length inputs)) inputs) (\chunk -> (,) chunk <$> newEmptyMVar)
  runActions capabilities [try (mapM action chunk) >>= putMVar result | (chunk, result) <- results]
  outcomes <- mapM (takeMVar . snd) results
  concat <$> mapM (either (\err -> throwIO (err :: SomeException)) pure) outcomes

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

-- | The mutable objects of one 'runActions' call.
--
-- The calls use the same cells again. The runtime gives a value to another
-- capability with a copy of the local data of the value. A local mutable
-- object cannot have a copy. Thus, when the actions or the threads named a
-- new cell, the runtime collected the local heap in place of the copy. That
-- took a fifth of the time of the inliner at @-O2@, because its actions
-- share all the facts of the program.
data Cells = Cells
  { -- | The actions that no thread took yet.
    cellsActions :: !(MVar [IO ()]),
    -- | The number of threads that did not end yet.
    cellsThreads :: !(MVar Int),
    -- | The signal of the last thread. The other threads give no signal:
    -- the runtime would start the calling thread while a worker uses its
    -- capability, and it would move all the data of the calling thread to
    -- another capability.
    cellsDone :: !(MVar ())
  }

-- | The cells that no call uses. The action list of each is empty.
freeCells :: MVar [Cells]
freeCells = unsafePerformIO (newMVar [])
{-# NOINLINE freeCells #-}

-- | Give the mutable objects that an action names to all the capabilities.
-- The action does not run.
--
-- A thread that gives its local data to other threads through new mutable
-- objects must call this function first, while the objects are empty. See
-- 'Cells'.
shareCells :: IO () -> IO ()
shareCells action = do
  modifyMVar_ sharedCells (const (pure [action]))
  modifyMVar_ sharedCells (const (pure []))

-- | The cells on their way to the other capabilities.
sharedCells :: MVar [IO ()]
sharedCells = unsafePerformIO (newMVar [])
{-# NOINLINE sharedCells #-}

-- | Run the actions on the given number of threads, each action on the
-- next free thread. The call returns when all the threads end. It ignores an
-- exception of an action.
--
-- A call that an asynchronous exception stops does not give its cells back,
-- because its threads continue to use them.
runActions :: Int -> [IO ()] -> IO ()
runActions threads actions = do
  reused <- modifyMVar freeCells (\free -> pure (drop 1 free, take 1 free))
  cells <- case reused of
    [cells] -> pure cells
    _ -> Cells <$> newMVar [] <*> newMVar 0 <*> newEmptyMVar
  let started = max 1 (min threads (length actions))
  _ <- swapMVar (cellsThreads cells) started
  _ <- swapMVar (cellsActions cells) actions
  replicateM_ started (forkIO (worker cells))
  takeMVar (cellsDone cells)
  modifyMVar_ freeCells (pure . (cells :))

-- | Run the actions of the cells until no action is left.
worker :: Cells -> IO ()
worker cells = do
  next <- modifyMVar (cellsActions cells) $ \pending ->
    pure $ case pending of
      [] -> ([], Nothing)
      action : rest -> (rest, Just action)
  case next of
    Just action -> do
      _ <- try action :: IO (Either SomeException ())
      worker cells
    Nothing -> do
      left <- modifyMVar (cellsThreads cells) (\count -> let left = count - 1 in left `seq` pure (left, left))
      when (left == 0) (putMVar (cellsDone cells) ())
