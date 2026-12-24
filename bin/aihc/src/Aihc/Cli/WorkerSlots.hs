-- | The processor slots of a task graph.
--
-- A task graph runs a task only on a thread that holds a slot. The number
-- of slots is the number of tasks that use the processor at one time.
-- A task that waits for the network, such as a lookup in a remote build
-- cache, gives its slot back with 'withoutWorkerSlot'. Another thread of
-- the graph can then start a different task on that slot.
--
-- A task that comes back from 'withoutWorkerSlot' takes a slot at once,
-- also when no slot is free. The count of free slots is then less than
-- zero, and no new task starts until it is more than zero again. Thus a
-- task never waits for a slot in the middle of its work. Such a wait could
-- stop the graph, because the tasks that hold the slots can wait for that
-- task.
module Aihc.Cli.WorkerSlots
  ( WorkerSlots,
    newWorkerSlots,
    workerSlotCount,
    takeWorkerSlot,
    giveWorkerSlot,
    withWorkerSlot,
    withoutWorkerSlot,
  )
where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (bracket_, finally)
import Control.Monad (when)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

data WorkerSlots = WorkerSlots
  { workerSlotCount :: !Int,
    -- | The free slots. The count is less than zero when more tasks use
    -- the processor than the limit permits.
    slotsFree :: !(TVar Int),
    -- | The numbers, from one to the count, of the slots that no thread
    -- holds.
    slotsFreeNumbers :: !(TVar (Set Int)),
    -- | The threads that hold a slot, and the number of each slot. A
    -- thread that takes a slot when no slot is free gets a number more
    -- than the count.
    slotHolders :: !(TVar (Map ThreadId Int))
  }

-- | Slots for a number of tasks at one time. The minimum is one slot.
newWorkerSlots :: Int -> IO WorkerSlots
newWorkerSlots requested = do
  let count = max 1 requested
  WorkerSlots count
    <$> newTVarIO count
    <*> newTVarIO (Set.fromList [1 .. count])
    <*> newTVarIO Map.empty

-- | Take a slot for a thread that starts a new task. The transaction
-- retries while no slot is free. The result is the number of the slot.
takeWorkerSlot :: WorkerSlots -> ThreadId -> STM Int
takeWorkerSlot slots thread = do
  free <- readTVar (slotsFree slots)
  when (free <= 0) retry
  holdSlot slots thread Nothing

-- | Give back the slot of a thread at the end of its task.
giveWorkerSlot :: WorkerSlots -> ThreadId -> STM ()
giveWorkerSlot slots thread = do
  _ <- releaseSlot slots thread
  pure ()

-- | Give back the slot of a thread. The result is the number of the slot,
-- or nothing when the thread holds no slot.
releaseSlot :: WorkerSlots -> ThreadId -> STM (Maybe Int)
releaseSlot slots thread = do
  holders <- readTVar (slotHolders slots)
  case Map.lookup thread holders of
    Nothing -> pure Nothing
    Just number -> do
      writeTVar (slotHolders slots) (Map.delete thread holders)
      modifyTVar' (slotsFree slots) (+ 1)
      when (number <= workerSlotCount slots) $
        modifyTVar' (slotsFreeNumbers slots) (Set.insert number)
      pure (Just number)

-- | Take a slot with no check of the free slots. The thread gets the
-- preferred number if that slot is free, else the lowest free number. When
-- no number is free, it gets the lowest number more than the count that no
-- other thread holds.
holdSlot :: WorkerSlots -> ThreadId -> Maybe Int -> STM Int
holdSlot slots thread preferred = do
  numbers <- readTVar (slotsFreeNumbers slots)
  holders <- readTVar (slotHolders slots)
  number <- case preferred of
    Just wanted | Set.member wanted numbers -> do
      writeTVar (slotsFreeNumbers slots) (Set.delete wanted numbers)
      pure wanted
    _ -> case Set.minView numbers of
      Just (lowest, rest) -> do
        writeTVar (slotsFreeNumbers slots) rest
        pure lowest
      Nothing -> do
        pure (firstAbsent (workerSlotCount slots + 1) (Set.fromList (Map.elems holders)))
  modifyTVar' (slotsFree slots) (subtract 1)
  writeTVar (slotHolders slots) (Map.insert thread number holders)
  pure number

-- | The lowest number from the start that the set does not have.
firstAbsent :: Int -> Set Int -> Int
firstAbsent number held
  | Set.member number held = firstAbsent (number + 1) held
  | otherwise = number

-- | Run an action of a thread that helps a task. The thread waits until a
-- slot is free, and holds it for the action. Thus the helpers use only the
-- slots that the tasks do not use. A task must not wait for a helper that
-- has no slot, because the tasks can hold all the slots.
withWorkerSlot :: WorkerSlots -> IO a -> IO a
withWorkerSlot slots action = do
  thread <- myThreadId
  bracket_ (atomically (takeWorkerSlot slots thread)) (atomically (giveWorkerSlot slots thread)) action

-- | Run an action that waits and uses almost no processor time. The thread
-- gives its slot back for the action, and then takes a slot again at once
-- when the action ends. It takes the same slot again if that slot is free.
-- On a thread that holds no slot, the action only runs. Thus a call inside
-- a call, or a call on a thread that is not a worker, has no effect on the
-- slots.
withoutWorkerSlot :: WorkerSlots -> IO a -> IO a
withoutWorkerSlot slots action = do
  thread <- myThreadId
  held <- atomically (releaseSlot slots thread)
  case held of
    Just number -> action `finally` atomically (holdSlot slots thread (Just number))
    Nothing -> action
