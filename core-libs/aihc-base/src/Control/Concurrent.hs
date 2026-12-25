{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Green threads, bound threads, and the concurrency modules.
module Control.Concurrent
  ( module Control.Concurrent.MVar,
    module Control.Concurrent.Chan,
    module Control.Concurrent.QSem,
    module Control.Concurrent.QSemN,
    ThreadId,
    forkFinally,
    forkIO,
    forkIOWithUnmask,
    forkOn,
    forkOnWithUnmask,
    forkOS,
    forkOSWithUnmask,
    getNumCapabilities,
    setNumCapabilities,
    threadCapability,
    killThread,
    myThreadId,
    threadDelay,
    threadWaitRead,
    threadWaitReadSTM,
    threadWaitWrite,
    threadWaitWriteSTM,
    throwTo,
    yield,
    rtsSupportsBoundThreads,
    isCurrentThreadBound,
    runInBoundThread,
    runInUnboundThread,
    mkWeakThreadId,
  )
where

import Control.Concurrent.Chan
import Control.Concurrent.MVar
import Control.Concurrent.QSem
import Control.Concurrent.QSemN
import Control.Exception.Base (SomeException, mask, try, uninterruptibleMask_)
import GHC.Conc.IO (threadDelay, threadWaitRead, threadWaitReadSTM, threadWaitWrite, threadWaitWriteSTM)
import GHC.Conc.Sync (ThreadId (..), forkIO, getNumCapabilities, killThread, myThreadId, setNumCapabilities, threadCapability, throwTo, yield)
import GHC.IO (IO (..), throwIO, unsafeUnmask)
import GHC.IO.Unsafe (unsafePerformIO)
import GHC.Internal.Base (Monad (..), ($), (++))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Control.Monad.Fail (MonadFail (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.Data.Either (Either (..), either)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (ioError, userError)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Int (Int64)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Prim (Int#, RealWorld, State#, ThreadId#, mkWeakNoFinalizer#)
import GHC.Types (Int (I#))
import GHC.Weak (Weak (..))

-- | Run the action in a child thread. Give its result to the callback.
forkFinally :: IO a -> (Either SomeException a -> IO ()) -> IO ThreadId
forkFinally action callback =
  mask $ \restore -> forkIO (try (restore action) >>= callback)

-- | Run the action in a child thread. The action gets a function that
-- unmasks asynchronous exceptions.
forkIOWithUnmask :: ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkIOWithUnmask action = forkIO (action unsafeUnmask)

-- | Run the action in a child thread on the given capability. The runtime
-- has one capability, so this function ignores the number.
forkOn :: Int -> IO () -> IO ThreadId
forkOn _ = forkIO

-- | Run the action in a child thread on the given capability. See 'forkOn'
-- and 'forkIOWithUnmask'.
forkOnWithUnmask :: Int -> ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkOnWithUnmask _ = forkIOWithUnmask

-- | Run the action in a new bound thread. The thread runs only on its own
-- OS thread. Thus each foreign call of the thread runs on that OS thread.
-- The new thread starts with the masking state of its parent, as with
-- 'forkIO'.
forkOS :: IO () -> IO ThreadId
forkOS action
  | rtsSupportsBoundThreads = do
      ready <- newEmptyMVar
      -- The new thread waits until the runtime binds it. The yield then
      -- gives it to the scheduler, which runs it on its own OS thread.
      thread@(ThreadId threadId) <- forkIO (takeMVar ready >> yield >> action)
      bound <- bindThread threadId
      if bound
        then do
          putMVar ready ()
          return thread
        else do
          killThread thread
          failNonThreaded
  | otherwise = failNonThreaded

-- | Run the action in a new bound thread. See 'forkOS' and
-- 'forkIOWithUnmask'.
forkOSWithUnmask :: ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkOSWithUnmask action = forkOS (action unsafeUnmask)

-- | Whether the runtime supports bound threads. A host without threads,
-- such as WebAssembly, does not.
rtsSupportsBoundThreads :: Bool
rtsSupportsBoundThreads = unsafePerformIO supportsBoundThreads /= 0
{-# NOINLINE rtsSupportsBoundThreads #-}

foreign import ccall unsafe "aihc_rts_supports_bound_threads"
  supportsBoundThreads :: IO Int64

-- | Whether the current thread is bound. Only a thread of 'forkOS' is
-- bound. GHC binds the main thread too, but the aihc runtime does not.
isCurrentThreadBound :: IO Bool
isCurrentThreadBound = do
  ThreadId threadId <- myThreadId
  threadBound threadId

-- | Run the action in a bound thread. A bound thread runs the action
-- itself. Another thread runs the action in a new bound thread and waits
-- for its result. An exception of the action goes to the caller.
--
-- The call always ends after the action. As in GHC, a caller that waits for
-- a new thread takes no asynchronous exception before that, and the action
-- does not get it. An action in the thread of the caller gets it.
runInBoundThread :: IO a -> IO a
runInBoundThread action
  | rtsSupportsBoundThreads = do
      bound <- isCurrentThreadBound
      if bound
        then action
        else runInNewThread forkOS (\_ result -> uninterruptibleMask_ (takeMVar result)) action
  | otherwise = failNonThreaded

-- | Run the action in an unbound thread. A thread that is not bound runs
-- the action itself. A bound thread runs the action in a new thread and
-- waits for its result. An exception of the action goes to the caller.
--
-- The call always ends after the action. As in GHC, an asynchronous
-- exception of the caller goes to the action.
runInUnboundThread :: IO a -> IO a
runInUnboundThread action = do
  bound <- isCurrentThreadBound
  if bound then runInNewThread forkIO (forwardExceptions []) action else action

-- | Run the action in a thread of the fork function, and give its result.
-- The wait function must not end before the new thread writes the result.
runInNewThread ::
  (IO () -> IO ThreadId) ->
  (ThreadId -> MVar (Either SomeException a) -> IO (Either SomeException a)) ->
  IO a ->
  IO a
runInNewThread fork wait action = do
  result <- newEmptyMVar
  outcome <- mask $ \restore -> do
    child <- fork (try (restore action) >>= putMVar result)
    wait child result
  either throwIO return outcome

-- | Wait for the result of a thread. Give each asynchronous exception of
-- the caller to that thread, in the sequence of their arrival. The list has
-- the exceptions that the thread did not take yet. A different exception can
-- interrupt 'throwTo', and then the thread did not take the first one.
forwardExceptions :: [SomeException] -> ThreadId -> MVar a -> IO a
forwardExceptions [] child result =
  try (takeMVar result)
    >>= either (\exception -> forwardExceptions [exception] child result) return
forwardExceptions pending@(exception : rest) child result =
  try (throwTo child exception)
    >>= either
      (\next -> forwardExceptions (pending ++ [next]) child result)
      (\_ -> forwardExceptions rest child result)

-- | As in GHC, the error is an 'IOError'.
failNonThreaded :: IO a
failNonThreaded =
  ioError (userError "RTS doesn't support multiple OS threads (use ghc -threaded when linking)")

bindThread :: ThreadId# -> IO Bool
bindThread threadId =
  IO
    ( \state -> case aihcBindThread# threadId state of
        (# nextState, result #) -> (# nextState, I# result /= 0 #)
    )

threadBound :: ThreadId# -> IO Bool
threadBound threadId =
  IO
    ( \state -> case aihcThreadBound# threadId state of
        (# nextState, result #) -> (# nextState, I# result /= 0 #)
    )

-- | Bind a thread to a new OS thread. The result is zero when the host has
-- no threads.
foreign import prim aihcBindThread# :: ThreadId# -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | One when a thread is bound, and zero otherwise.
foreign import prim aihcThreadBound# :: ThreadId# -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | Make a weak pointer to a thread.
mkWeakThreadId :: ThreadId -> IO (Weak ThreadId)
mkWeakThreadId thread@(ThreadId rawThread) =
  IO
    ( \state ->
        case mkWeakNoFinalizer# rawThread thread state of
          (# nextState, weak #) -> (# nextState, Weak weak #)
    )
