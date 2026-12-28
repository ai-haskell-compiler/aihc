module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (BlockedIndefinitelyOnSTM (..), try)
import Control.Monad (replicateM_)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import GHC.Conc (STM, TVar, atomically, newTVarIO, readTVar, retry, unsafeIOToSTM, writeTVar, yield)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock, hUnlock)
import System.Environment (getExecutablePath)
import System.IO (IOMode (ReadMode), openFile)

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall safe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO CSize

foreign import ccall unsafe "write" c_write :: CInt -> Ptr Word8 -> CSize -> IO CSize

foreign import ccall safe "usleep" c_usleep :: CUInt -> IO CInt

main :: IO ()
main = do
  pipeRead
  lockWait
  transactionWait
  waitRuns
  transactionDeadlock

-- The main thread reads a pipe in a safe call. Only the forked thread
-- writes to the pipe, so the read returns only when that thread runs
-- during the call.
pipeRead :: IO ()
pipeRead = allocaArray 2 $ \descriptors -> do
  _ <- c_pipe descriptors
  ends <- peekArray 2 descriptors
  case ends of
    [readEnd, writeEnd] -> do
      _ <- forkIO (with 42 (\byte -> () <$ c_write writeEnd byte 1))
      alloca $ \buffer -> do
        count <- c_read readEnd buffer 1
        value <- peek buffer
        print (count, value)
    _ -> fail "pipe gave no two descriptors"

-- The main thread holds a file lock, and the forked thread waits for the same
-- lock through a different descriptor. The main thread must run during that
-- wait, because only it can release the lock. The file is the executable, so
-- the program writes no file.
lockWait :: IO ()
lockWait = do
  path <- getExecutablePath
  held <- openFile path ReadMode
  wanted <- openFile path ReadMode
  hLock held ExclusiveLock
  locked <- newEmptyMVar
  _ <- forkIO (hLock wanted ExclusiveLock >> putMVar locked ())
  threadDelay 100000
  hUnlock held
  takeMVar locked
  putStrLn "lock taken"

-- The main thread waits in a transaction that retries. The forked thread
-- is in a safe call, and it commits after the call. Thus the wait must
-- not raise BlockedIndefinitelyOnSTM.
transactionWait :: IO ()
transactionWait = do
  done <- newTVarIO False
  _ <- forkIO (c_usleep 200000 >> atomically (writeTVar done True))
  atomically (readTVar done >>= \ready -> if ready then pure () else retry)
  putStrLn "transaction done"

-- The forked thread waits in a transaction that retries. The main thread
-- yields 100 times, and then it commits. A wait runs the transaction again
-- only after a commit, thus the transaction runs at most two times. A wait
-- that runs the transaction again at each schedule takes time from the
-- other threads, and it runs the transaction once for each yield.
waitRuns :: IO ()
waitRuns = do
  ready <- newTVarIO False
  runs <- newIORef (0 :: Int)
  waited <- newEmptyMVar
  _ <- forkIO $ do
    atomically (unsafeIOToSTM (modifyIORef runs (+ 1)) >> waitFor ready)
    putMVar waited ()
  replicateM_ 100 yield
  atomically (writeTVar ready True)
  takeMVar waited
  total <- readIORef runs
  putStrLn ("transaction runs at most two: " <> show (total <= 2))

-- Two threads wait in transactions that retry, and no thread can commit.
-- Each transaction raises BlockedIndefinitelyOnSTM, as in GHC.
transactionDeadlock :: IO ()
transactionDeadlock = do
  never <- newTVarIO False
  other <- newEmptyMVar
  _ <- forkIO (try (atomically (waitFor never)) >>= putMVar other . blocked)
  own <- try (atomically (waitFor never))
  forked <- takeMVar other
  putStrLn ("transactions blocked: " <> show (blocked own, forked))
  where
    blocked :: Either BlockedIndefinitelyOnSTM () -> Bool
    blocked = either (const True) (const False)

waitFor :: TVar Bool -> STM ()
waitFor variable = readTVar variable >>= \ready -> if ready then pure () else retry
