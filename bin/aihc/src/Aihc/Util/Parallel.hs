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
    evaluateWhenReady,
    parallelMap,
    parallelMapIO,
    shareCells,
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, getNumCapabilities)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, swapMVar, takeMVar)
import Control.DeepSeq (NFData, force)
import Control.Exception (SomeException, evaluate, throwIO, try)
import Control.Monad (forM, replicateM_, void, when)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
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

-- | Evaluate each element to weak head normal form, on all the
-- capabilities. Each element has the positions of the elements that it
-- reads, without duplicates. A thread takes the first element whose elements
-- are complete.
--
-- In a long chain of elements, each element reads the one before it. With
-- 'evaluateInOrder', all the threads can wait in such a chain while other
-- elements are ready.
--
-- The positions set only the order. An element can read an element whose
-- position it does not have. The thread then waits for that element.
evaluateWhenReady :: [([Int], a)] -> ()
evaluateWhenReady elements = unsafePerformIO $ do
  capabilities <- getNumCapabilities
  when (capabilities > 1 && not (null (drop 1 elements))) $
    runQueue (scheduledQueue capabilities [(positions, void (evaluate element)) | (positions, element) <- elements])
{-# NOINLINE evaluateWhenReady #-}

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
    cellsQueue :: !(MVar Queue),
    -- | The signal of the last thread. The other threads give no signal:
    -- the runtime would start the calling thread while a worker uses its
    -- capability, and it would move all the data of the calling thread to
    -- another capability.
    cellsDone :: !(MVar ())
  }

-- | The actions that no thread took yet, and the threads that run them.
data Queue = Queue
  { -- | The largest number of threads.
    queueLimit :: !Int,
    -- | The number of threads that did not end yet.
    queueThreads :: !Int,
    -- | The actions that do not wait for other actions, in their order.
    queueInOrder :: ![IO ()],
    -- | The actions of a schedule that wait for no other action, by position.
    queueReady :: !(IntMap (IO ())),
    -- | The actions of a schedule that wait for other actions.
    queueWaiting :: !(IntMap Waiting),
    -- | The actions that wait for the action of each position.
    queueUsers :: !(IntMap [Int])
  }

-- | An action with the number of actions that it waits for.
data Waiting = Waiting !Int !(IO ())

-- | A queue of actions that do not wait for other actions.
orderedQueue :: Int -> [IO ()] -> Queue
orderedQueue limit actions = Queue limit 0 actions IntMap.empty IntMap.empty IntMap.empty

-- | A queue of actions, each with the positions of the actions that must end
-- before it. The positions of one action are distinct.
scheduledQueue :: Int -> [([Int], IO ())] -> Queue
scheduledQueue limit actions =
  Queue
    { queueLimit = limit,
      queueThreads = 0,
      queueInOrder = [],
      queueReady = IntMap.fromDistinctAscList [(position, action) | (position, ([], action)) <- positioned],
      queueWaiting = IntMap.fromDistinctAscList [(position, Waiting (length earlier) action) | (position, (earlier@(_ : _), action)) <- positioned],
      queueUsers = IntMap.fromListWith (<>) [(used, [position]) | (position, (earlier, _)) <- positioned, used <- earlier]
    }
  where
    positioned = zip [0 ..] actions

-- | Take the next action that is ready, with its position in a schedule.
takeReady :: Queue -> Maybe (Maybe Int, IO (), Queue)
takeReady queue
  | action : rest <- queueInOrder queue = Just (Nothing, action, queue {queueInOrder = rest})
  | Just ((position, action), rest) <- IntMap.minViewWithKey (queueReady queue) = Just (Just position, action, queue {queueReady = rest})
  | otherwise = Nothing

-- | Take the first action that waits for other actions.
takeWaiting :: Queue -> Maybe (Maybe Int, IO (), Queue)
takeWaiting queue = do
  ((position, Waiting _ action), rest) <- IntMap.minViewWithKey (queueWaiting queue)
  Just (Just position, action, queue {queueWaiting = rest})

-- | Make the actions ready that waited only for the action of this position.
endAction :: Int -> Queue -> Queue
endAction position queue = List.foldl' release queue (IntMap.findWithDefault [] position (queueUsers queue))
  where
    release current user =
      case IntMap.lookup user (queueWaiting current) of
        Just (Waiting 1 action) -> current {queueReady = IntMap.insert user action (queueReady current), queueWaiting = IntMap.delete user (queueWaiting current)}
        Just (Waiting count action) -> current {queueWaiting = IntMap.insert user (Waiting (count - 1) action) (queueWaiting current)}
        Nothing -> current

-- | Count new threads for the actions that are ready. The result has the
-- number of the new threads.
addThreads :: Queue -> (Queue, Int)
addThreads queue = (queue {queueThreads = queueThreads queue + new}, new)
  where
    new = length (take (queueLimit queue - queueThreads queue) (map (const ()) (queueInOrder queue) <> map (const ()) (IntMap.elems (queueReady queue))))

-- | The cells that no call uses. The queue of each has no actions.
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
runActions :: Int -> [IO ()] -> IO ()
runActions threads actions = runQueue (orderedQueue threads actions)

-- | Run the actions of a queue as 'runActions' does.
--
-- A call that an asynchronous exception stops does not give its cells back,
-- because its threads continue to use them.
runQueue :: Queue -> IO ()
runQueue queue
  | threads == 0 = pure ()
  | otherwise = do
      reused <- modifyMVar freeCells (\free -> pure (drop 1 free, take 1 free))
      cells <- case reused of
        [cells] -> pure cells
        _ -> Cells <$> newMVar (orderedQueue 0 []) <*> newEmptyMVar
      _ <- swapMVar (cellsQueue cells) started
      replicateM_ threads (forkIO (worker cells Nothing))
      takeMVar (cellsDone cells)
      _ <- swapMVar (cellsQueue cells) (orderedQueue 0 [])
      modifyMVar_ freeCells (pure . (cells :))
  where
    (started, threads) = addThreads queue

-- | The next step of a thread.
data Step
  = -- | Start a number of new threads, and then run the action of a position.
    StepRun !Int !(Maybe Int) !(IO ())
  | -- | End. The field is true for the last thread.
    StepEnd !Bool

-- | Run the actions of the cells until no action is ready. The second
-- argument is the position of the action that the thread completed.
--
-- A thread that makes some actions ready starts more threads for them.
-- Thus a thread without an action ends, and it does not wait.
worker :: Cells -> Maybe Int -> IO ()
worker cells completed = do
  step <- modifyMVar (cellsQueue cells) $ \queue ->
    let updated = maybe id endAction completed queue
        -- An action of a schedule waits without an end only if the positions
        -- have a cycle. The last thread then takes it.
        final
          | queueThreads updated == 1 = takeWaiting updated
          | otherwise = Nothing
     in case takeReady updated <|> final of
          Just (position, action, rest) ->
            let (left, new) = addThreads rest
             in left `seq` new `seq` pure (left, StepRun new position action)
          Nothing ->
            let left = updated {queueThreads = queueThreads updated - 1}
             in left `seq` pure (left, StepEnd (queueThreads left == 0))
  case step of
    StepRun new position action -> do
      replicateM_ new (forkIO (worker cells Nothing))
      _ <- try action :: IO (Either SomeException ())
      worker cells position
    StepEnd lastThread -> when lastThread (putMVar (cellsDone cells) ())
