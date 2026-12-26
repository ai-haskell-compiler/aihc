{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

-- | POSIX signal handlers.
--
-- The handler table below is the same as the table in GHC's
-- @GHC.Internal.Conc.Signal@: 'setHandler' records a handler for a signal
-- number, and 'runHandlers' finds the handler and runs it in a new thread.
--
-- The runtime calls the handlers. Its C signal handler records each
-- delivery, and its scheduler starts one thread for each delivery. That
-- thread runs 'dispatchSignal', which takes the delivery from the runtime
-- and calls 'runHandlersPtr'. 'setHandler' gives 'dispatchSignal' to the
-- runtime before @System.Posix.Signals@ installs the C handler.
--
-- A host without signals, for example WASI, never runs a handler.
module GHC.Internal.Conc.Signal
  ( Signal,
    HandlerFun,
    setHandler,
    runHandlers,
    runHandlersPtr,
  )
where

import GHC.Internal.Control.Monad (void, when)
import GHC.Internal.Data.Dynamic (Dynamic)
import GHC.Internal.Data.Maybe (isJust)
import GHC.Internal.Foreign.C.Types (CInt)
import GHC.Internal.Foreign.ForeignPtr (ForeignPtr, newForeignPtr)
import GHC.Internal.Foreign.Marshal.Alloc (alloca, finalizerFree)
import GHC.Internal.Foreign.Storable (peek)
import GHC.Internal.Conc.Sync (forkIO)
import GHC.Internal.IO (IO (..), mask, onException)
import GHC.Internal.IOArray (IOArray, newIOArray, unsafeReadIOArray, unsafeWriteIOArray)
import GHC.Internal.Int (Int64)
import GHC.Internal.Base (Maybe (..), Monad (..), ($))
import GHC.Internal.Base (errorWithoutStackTrace)
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Data.Bool (Bool (..), (&&))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.MVar (MVar, newMVar, putMVar, takeMVar)
import GHC.Prim (Int#, RealWorld, State#, seq#)
import GHC.Internal.Ptr (Ptr)
import GHC.Internal.Word (Word8)

-- | A signal number.
type Signal = CInt

-- | The highest signal number the handler table has room for.
maxSig :: Int
maxSig = 64

-- | A handler is passed the @siginfo_t@ the signal was delivered with.
type HandlerFun = ForeignPtr Word8 -> IO ()

-- | The installed handler for every signal number in @[0, 'maxSig']@.
--
-- As in GHC, an 'MVar' guards the array, because a handler thread reads it
-- while the program can change it. There is only one copy of this module,
-- thus the runtime does not share the array between copies of @base@, as
-- GHC's runtime does.
signalHandlers :: MVar (IOArray Int (Maybe (HandlerFun, Dynamic)))
signalHandlers = unsafePerformIO (newIOArray (0, maxSig) Nothing >>= newMVar)
{-# NOINLINE signalHandlers #-}

-- | Whether a signal number has a slot in 'signalHandlers'.
inTable :: Int -> Bool
inTable index = index >= 0 && index <= maxSig

-- | Run an action with the handler array, as 'Control.Concurrent.MVar.withMVar'
-- does. An exception in the action puts the array back.
withHandlers :: (IOArray Int (Maybe (HandlerFun, Dynamic)) -> IO a) -> IO a
withHandlers action =
  mask $ \restore -> do
    handlers <- takeMVar signalHandlers
    result <- restore (action handlers) `onException` putMVar signalHandlers handlers
    putMVar signalHandlers handlers
    return result

-- | Install @handler@ for @sig@, returning the handler it replaced.
setHandler :: Signal -> Maybe (HandlerFun, Dynamic) -> IO (Maybe (HandlerFun, Dynamic))
setHandler sig handler =
  let index = fromIntegral sig
   in if inTable index
        then do
          when (isJust handler) registerDispatch
          withHandlers $ \handlers -> do
            old <- unsafeReadIOArray handlers index
            unsafeWriteIOArray handlers index handler
            return old
        else errorWithoutStackTrace "GHC.Conc.setHandler: signal out of range"

-- | Run the handler installed for @sig@, if any, in a new thread.
runHandlers :: ForeignPtr Word8 -> Signal -> IO ()
runHandlers info sig =
  let index = fromIntegral sig
   in when (inTable index) $ withHandlers $ \handlers -> do
        handler <- unsafeReadIOArray handlers index
        case handler of
          Nothing -> return ()
          Just (run, _) -> void (forkIO (run info))

-- | 'runHandlers' for a @siginfo_t@ buffer we are handed ownership of.
-- 'finalizerFree' frees the buffer when no handler uses it.
runHandlersPtr :: Ptr Word8 -> Signal -> IO ()
runHandlersPtr info sig = do
  managed <- newForeignPtr finalizerFree info
  runHandlers managed sig

-- | The action of each thread that the runtime starts for a delivery: take
-- one delivery from the runtime and run its handler.
dispatchSignal :: IO ()
dispatchSignal = do
  (sig, info) <- alloca $ \slot -> do
    sig <- aihcSignalTake slot
    info <- peek slot
    return (sig, info)
  when (sig >= 0) (runHandlersPtr info (fromIntegral sig))

-- | Give 'dispatchSignal' to the runtime. The runtime keeps only the action
-- of the first call, and it ignores the later calls. The runtime applies
-- the action and does not evaluate it, thus the action is evaluated first.
registerDispatch :: IO ()
registerDispatch =
  case dispatchSignal of
    IO action -> IO (\state -> case seq# action state of (# evaluatedState, evaluated #) -> case aihcSetSignalDispatch# evaluated evaluatedState of (# next, _ #) -> (# next, () #))

foreign import prim aihcSetSignalDispatch# :: (State# RealWorld -> (# State# RealWorld, () #)) -> State# RealWorld -> (# State# RealWorld, Int# #)

foreign import ccall unsafe "aihc_signal_take" aihcSignalTake :: Ptr (Ptr Word8) -> IO Int64
