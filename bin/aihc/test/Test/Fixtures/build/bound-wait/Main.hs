module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad (void, when)
import Data.IORef
import GHC.Conc (ThreadStatus (..), threadStatus)

-- Another thread sends an exception to the thread that waits for
-- runInBoundThread or runInUnboundThread, while the action still runs.
-- Each line shows an event. The call must return after the action ended.

main :: IO ()
main = do
  -- The bound case: the exception waits until the action ended.
  bound <- start forkIO runInBoundThread
  sender <- forkIO (throwTo (caller bound) (ErrorCall "stop"))
  waits <- isBlocked sender
  putStrLn ("bound: the exception waits: " ++ show waits)
  putMVar (gate bound) ()
  takeMVar (events bound) >>= putStrLn . ("bound: " ++)
  -- The unbound case: the action gets the exception.
  unbound <- start forkOS runInUnboundThread
  void (forkIO (throwTo (caller unbound) (ErrorCall "stop")))
  takeMVar (events unbound) >>= putStrLn . ("unbound: " ++)
  putMVar (gate unbound) ()
  takeMVar (events unbound) >>= putStrLn . ("unbound: " ++)
  twoExceptions >>= putStrLn . ("two exceptions: " ++)

data Call = Call {caller :: ThreadId, gate :: MVar (), events :: MVar String}

start :: (IO () -> IO ThreadId) -> (IO () -> IO ()) -> IO Call
start fork run = do
  started <- newEmptyMVar
  opened <- newEmptyMVar
  seen <- newEmptyMVar
  ended <- newIORef False
  let action = do
        putMVar started ()
        takeMVar opened `catch` \exception -> do
          putMVar seen ("the action got " ++ show (exception :: ErrorCall))
          uninterruptibleMask_ (takeMVar opened)
          writeIORef ended True
          throwIO exception
        writeIORef ended True
  thread <- fork $ do
    outcome <- try (run action)
    after <- readIORef ended
    putMVar seen ("the call gave " ++ show (outcome :: Either ErrorCall ()) ++ ", after the action: " ++ show after)
  takeMVar started
  pure (Call thread opened seen)

-- | Wait until the thread stops running. True when it is blocked.
isBlocked :: ThreadId -> IO Bool
isBlocked thread = do
  status <- threadStatus thread
  case status of
    ThreadRunning -> yield >> isBlocked thread
    ThreadBlocked _ -> pure True
    _ -> pure False

-- | The caller of runInUnboundThread gets two exceptions while the action
-- cannot take one. The second exception interrupts the call when it gives
-- the first exception to the action. Then the action takes both exceptions,
-- in the sequence of their arrival, and ends.
twoExceptions :: IO String
twoExceptions = do
  started <- newEmptyMVar
  opened <- newEmptyMVar
  never <- newEmptyMVar :: IO (MVar ())
  done <- newEmptyMVar
  received <- newIORef []
  let receive first count =
        when (count > (0 :: Int)) $
          ( do
              when first (uninterruptibleMask_ (putMVar started () >> takeMVar opened))
              takeMVar never
          )
            `catch` \(ErrorCall message) -> modifyIORef received (message :) >> receive False (count - 1)
  thread <- forkOS $ do
    outcome <- try (runInUnboundThread (receive True 2))
    after <- readIORef received
    putMVar done (show (outcome :: Either ErrorCall ()) ++ ", the action got " ++ show (reverse after))
  takeMVar started
  sendAndWait thread "first"
  sendAndWait thread "second"
  putMVar opened ()
  takeMVar done

-- | Send an exception. Wait until the thread has it and is blocked again.
sendAndWait :: ThreadId -> String -> IO ()
sendAndWait thread message = do
  throwTo thread (ErrorCall message)
  void (isBlocked thread)
