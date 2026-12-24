{-# LANGUAGE ScopedTypeVariables #-}

-- | Asynchronous exceptions: masking, throwTo to the running thread and to
-- waiting threads, a sender that waits for a masked target, timeout of a
-- pure loop, and the freeze of an interrupted thunk. See "Asynchronous
-- exceptions" in docs/exceptions.md.
module Main (main) where

import Control.Concurrent
import Control.Exception
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

report :: MVar String -> IO () -> IO ()
report done action = action `catch` \(e :: AsyncException) -> putMVar done ("caught " ++ show e)

-- | The number of times the evaluation of 'expensive' started.
{-# NOINLINE starts #-}
starts :: IORef Int
starts = unsafePerformIO (newIORef 0)

-- | The first size of the work. An 'IORef' gives it, so the shared thunk
-- in 'freeze' is a thunk of the local heap and not a static CAF. With
-- several capabilities, the runtime freezes only a thunk of the local heap.
{-# NOINLINE size #-}
size :: IORef Integer
size = unsafePerformIO (newIORef 1000)

-- | Work of size @n@.
{-# NOINLINE expensive #-}
expensive :: Integer -> Integer
expensive n = unsafePerformIO (modifyIORef starts (+ 1)) `seq` sum [1 .. n]

-- | Interrupt the evaluation of 'expensive' with a timeout, then evaluate
-- the same thunk again. The size of the work doubles until the timeout
-- interrupts the evaluation. Thus, the test does not depend on the speed
-- of the code. For example, -O0 LLVM code is approximately 30 times
-- slower than -O2 code.
freeze :: Integer -> IO ()
freeze n = do
  writeIORef starts 0
  let shared = expensive n
  first <- timeout 20000 (evaluate shared)
  case first of
    Just _ -> freeze (2 * n)
    Nothing -> do
      total <- evaluate shared
      print (total == n * (n + 1) `div` 2)
      print =<< readIORef starts

main :: IO ()
main = do
  -- The masking states.
  print =<< getMaskingState
  mask_ (print =<< getMaskingState)
  uninterruptibleMask_ (print =<< getMaskingState)
  mask (\restore -> restore (print =<< getMaskingState))
  throwIO (userError "handler") `catch` \(_ :: IOException) -> print =<< getMaskingState
  print =<< getMaskingState

  -- A throwTo to the running thread raises at once.
  me <- myThreadId
  throwTo me ThreadKilled `catch` \(e :: AsyncException) -> putStrLn ("self: " ++ show e)

  -- A thread that waits in an MVar takes the exception.
  done <- newEmptyMVar
  box <- newEmptyMVar :: IO (MVar ())
  ready <- newEmptyMVar
  waiter <- forkIO $ report done (putMVar ready () >> takeMVar box)
  takeMVar ready
  killThread waiter
  putStrLn =<< takeMVar done

  -- An uninterruptible mask holds through a wait. The exception comes at
  -- the unmask, and the sender waits until then.
  gate <- newEmptyMVar
  events <- newMVar []
  let note s = modifyMVar_ events (pure . (s :))
  masked <- forkIO $ report done $ do
    uninterruptibleMask_ (putMVar ready () >> takeMVar gate >> note "masked work finished")
    note "not reached"
  takeMVar ready
  _ <- forkIO (threadDelay 20000 >> note "release" >> putMVar gate ())
  killThread masked
  note "kill returned"
  putStrLn =<< takeMVar done
  mapM_ putStrLn . reverse =<< readMVar events

  -- An interruptible mask lets a wait take the exception.
  interruptibleWaiter <- forkIO $ report done $ mask_ (putMVar ready () >> takeMVar box)
  takeMVar ready
  killThread interruptibleWaiter
  putStrLn =<< takeMVar done

  -- A throwTo to a finished thread returns.
  finished <- forkIO (pure ())
  threadDelay 1000
  killThread finished
  putStrLn "finished target"

  -- A throwTo to a thread that did not start ends only that thread. With
  -- one capability, the target does not start before the throwTo.
  unstarted <- forkIO (putStrLn "not reached")
  killThread unstarted
  threadDelay 1000
  putStrLn "unstarted target"

  -- bracket releases on an asynchronous exception.
  released <- newEmptyMVar
  started <- newEmptyMVar
  user <- forkIO $ bracket (pure ()) (\_ -> putMVar released "released") (\_ -> putMVar started () >> threadDelay 10000000)
  takeMVar started
  killThread user
  putStrLn =<< takeMVar released

  -- timeout stops a pure loop.
  print =<< timeout 20000 (evaluate (length [1 :: Integer ..]))
  print =<< timeout 1000000 (pure (42 :: Int))

  -- A handler for synchronous exceptions does not catch the timeout. Many
  -- libraries have such a handler.
  let synchronous e = case fromException e of
        Just (SomeAsyncException _) -> Nothing
        Nothing -> Just e
  print =<< timeout 20000 (handleJust synchronous (\e -> putStrLn ("caught " ++ show e)) (threadDelay 10000000))

  -- An interrupted evaluation is frozen. The next evaluation continues it
  -- and does not start it again.
  freeze =<< readIORef size
