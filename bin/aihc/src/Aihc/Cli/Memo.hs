-- | A table that runs the action of a key once, however many tasks ask
-- for it at the same time.
module Aihc.Cli.Memo
  ( newMemo,
  )
where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, mask, throwIO, try)
import Control.Monad (join)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The state of a key. A key that is not in the table has no owner.
--
-- The table holds the results themselves, and it has no variable for each
-- key. A new variable that goes into a shared table is mutable data, so the
-- runtime cannot copy it, and each one forces a garbage collection.
data MemoSlot value
  = -- | The owner of the key runs the action.
    MemoRunning
  | MemoDone (Either SomeException value)

-- | The first task to ask for a key runs the action; the others wait for
-- its result, and get its exception if it has one.
newMemo :: (Ord key) => IO (key -> IO value -> IO value)
newMemo = do
  table <- newTVarIO Map.empty
  pure (memoize table)

-- The owner masks from the claim of its key to the write of the result, so a
-- key that is in the table always gets a result or leaves the table. A task
-- that waits looks at the key again after each change of the table. There
-- are at most as many of these tasks as workers.
--
-- Most of the calls find a result. Such a call reads the table without a
-- transaction. A result stays in the table, thus an old table is sufficient.
memoize :: (Ord key) => TVar (Map key (MemoSlot value)) -> key -> IO value -> IO value
memoize table key action = do
  entries <- readTVarIO table
  case Map.lookup key entries of
    Just (MemoDone result) -> either throwIO pure result
    _ -> claim table key action

claim :: (Ord key) => TVar (Map key (MemoSlot value)) -> key -> IO value -> IO value
claim table key action =
  join $ mask $ \restore -> do
    found <- atomically $ do
      entries <- readTVar table
      case Map.lookup key entries of
        Just MemoRunning -> retry
        Just (MemoDone result) -> pure (Just result)
        Nothing -> do
          writeTVar table (Map.insert key MemoRunning entries)
          pure Nothing
    case found of
      Just result -> pure (either throwIO pure result)
      Nothing -> do
        result <- try (restore action)
        case result of
          Left exception
            -- A sibling task failed and the graph cancels this one. A task
            -- that waits must not report the cancellation in place of that
            -- failure. It claims the key and runs the action again.
            | isAsynchronous exception -> do
                atomically (modifyTVar' table (Map.delete key))
                pure (throwIO exception)
          _ -> do
            atomically (modifyTVar' table (Map.insert key (MemoDone result)))
            pure (either throwIO pure result)

isAsynchronous :: SomeException -> Bool
isAsynchronous exception =
  case fromException exception :: Maybe SomeAsyncException of
    Just _ -> True
    Nothing -> False
