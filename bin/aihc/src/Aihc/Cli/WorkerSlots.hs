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
    withoutWorkerSlot,
  )
where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (finally)
import Control.Monad (when)
import Data.Set (Set)
import Data.Set qualified as Set

data WorkerSlots = WorkerSlots
  { workerSlotCount :: !Int,
    -- | The free slots. The count is less than zero when more tasks use
    -- the processor than the limit permits.
    slotsFree :: !(TVar Int),
    -- | The threads that hold a slot.
    slotHolders :: !(TVar (Set ThreadId))
  }

-- | Slots for a number of tasks at one time. The minimum is one slot.
newWorkerSlots :: Int -> IO WorkerSlots
newWorkerSlots requested = do
  let count = max 1 requested
  WorkerSlots count <$> newTVarIO count <*> newTVarIO Set.empty

-- | Take a slot for a thread that starts a new task. The transaction
-- retries while no slot is free.
takeWorkerSlot :: WorkerSlots -> ThreadId -> STM ()
takeWorkerSlot slots thread = do
  free <- readTVar (slotsFree slots)
  when (free <= 0) retry
  holdSlot slots thread

-- | Give back the slot of a thread at the end of its task.
giveWorkerSlot :: WorkerSlots -> ThreadId -> STM ()
giveWorkerSlot slots thread = do
  holders <- readTVar (slotHolders slots)
  when (Set.member thread holders) $ do
    writeTVar (slotHolders slots) (Set.delete thread holders)
    modifyTVar' (slotsFree slots) (+ 1)

-- | Take a slot with no check of the free slots.
holdSlot :: WorkerSlots -> ThreadId -> STM ()
holdSlot slots thread = do
  modifyTVar' (slotsFree slots) (subtract 1)
  modifyTVar' (slotHolders slots) (Set.insert thread)

-- | Run an action that waits and uses almost no processor time. The thread
-- gives its slot back for the action, and then takes a slot again at once
-- when the action ends. On a thread that holds no slot, the action only runs.
-- Thus a call inside a call, or a call on a thread that is not a worker,
-- has no effect on the slots.
withoutWorkerSlot :: WorkerSlots -> IO a -> IO a
withoutWorkerSlot slots action = do
  thread <- myThreadId
  held <- atomically $ do
    holders <- readTVar (slotHolders slots)
    if Set.member thread holders
      then giveWorkerSlot slots thread >> pure True
      else pure False
  if held
    then action `finally` atomically (holdSlot slots thread)
    else action
