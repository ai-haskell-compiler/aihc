{-# LANGUAGE ForeignFunctionInterface #-}

module Main (main) where

import Control.Concurrent
  ( forkIO,
    forkOS,
    isCurrentThreadBound,
    rtsSupportsBoundThreads,
    runInBoundThread,
    runInUnboundThread,
    threadDelay,
    yield,
  )
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM, replicateM, replicateM_)
import Data.Word (Word64)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import System.Posix.Types (CSsize (..))

-- A bound thread of forkOS runs only on its own OS thread. Each thread
-- below reads the identifier of its OS thread before and after other
-- threads run, and after a safe call that blocks. The main thread runs
-- other threads at the same time. See "Bound threads" in
-- docs/multi-threaded-rts-design.md.

foreign import ccall unsafe "pthread_self" pthreadSelf :: IO Word64

foreign import ccall safe "usleep" usleep :: CUInt -> IO CInt

foreign import ccall unsafe "pipe" c_pipe :: Ptr CInt -> IO CInt

foreign import ccall safe "read" c_read :: CInt -> Ptr () -> CSize -> IO CSsize

foreign import ccall unsafe "write" c_write :: CInt -> Ptr () -> CSize -> IO CSsize

main :: IO ()
main = do
  print rtsSupportsBoundThreads
  isCurrentThreadBound >>= print
  mainOsThread <- pthreadSelf
  results <- newEmptyMVar
  let count = 4 :: Int
  replicateM_ count $
    forkOS $ do
      bound <- isCurrentThreadBound
      first <- pthreadSelf
      later <- forM [1 .. 20 :: Int] $ \_ -> do
        yield
        threadDelay 100
        pthreadSelf
      _ <- usleep 2000
      afterCall <- pthreadSelf
      putMVar results (bound, all (== first) (later ++ [afterCall]), first /= mainOsThread)
  -- Unbound threads run while the bound threads wait.
  counter <- newEmptyMVar
  replicateM_ count $ forkIO $ do
    replicateM_ 20 (yield >> threadDelay 100)
    putMVar counter ()
  replicateM_ count (takeMVar counter)
  outcomes <- replicateM count (takeMVar results)
  print (all (== (True, True, True)) outcomes)
  -- A bound thread that waits in a safe read does not stop the others: only
  -- the main thread writes to the pipe.
  descriptors <- allocaArray 2 $ \pair -> c_pipe pair >> peekArray 2 pair
  (input, output) <- case descriptors of
    [input, output] -> pure (input, output)
    _ -> fail "pipe gave no descriptors"
  started <- newEmptyMVar
  done <- newEmptyMVar
  _ <- forkOS $ allocaBytes 1 $ \buffer -> do
    putMVar started ()
    c_read input buffer 1 >>= putMVar done
  takeMVar started
  _ <- allocaBytes 1 $ \buffer -> c_write output buffer 1
  takeMVar done >>= print
  runInBoundThread isCurrentThreadBound >>= print
  runInBoundThread (runInUnboundThread isCurrentThreadBound) >>= print
