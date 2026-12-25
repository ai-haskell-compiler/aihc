module Main (main) where

import Control.Concurrent (MVar, forkIO, getNumCapabilities, killThread, mkWeakThreadId, myThreadId, newEmptyMVar, putMVar, takeMVar, yield)
import Control.Exception (mask_, throwIO)
import Control.Monad (replicateM, replicateM_, unless)
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef)
import Data.Maybe (isNothing)
import Foreign.Concurrent (addForeignPtrFinalizer, newForeignPtr)
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, mallocForeignPtr, withForeignPtr)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (peek, poke)
import GHC.Conc (BlockReason (BlockedOnException), ThreadStatus (ThreadBlocked), threadStatus)
import System.Mem (performMajorGC, performMinorGC)
import System.Mem.Weak (Weak, deRefWeak, mkWeak)

-- Each part makes a weak pointer whose key only a helper can reach. A
-- finalizer fills an MVar. Thus the main thread waits until the finalizer
-- ran. If no collection finds the dead key, the wait does not end.

-- A key and a value that refers to the key, as in a cache of references.
data Node = Node (IORef Int)

-- The value refers to the key, so only the key keeps the value alive.
newNode :: MVar String -> String -> IO (Weak Node)
newNode done name = do
  key <- newIORef 1
  _ <- mkWeakIORef key (putMVar done name)
  mkWeak key (Node key) Nothing
{-# NOINLINE newNode #-}

-- The finalizer refers to the key. The key stays alive for the finalizer,
-- but the weak pointer is dead.
newFinalizerKey :: MVar String -> IO ()
newFinalizerKey done = do
  key <- newIORef (2 :: Int)
  _ <- mkWeakIORef key (readIORef key >>= \value -> putMVar done ("finalizer key " <> show value))
  return ()
{-# NOINLINE newFinalizerKey #-}

-- Only the finalizer of the outer weak pointer reaches the inner weak
-- pointer. Both keys die in one collection, thus both weak pointers are
-- dead when the finalizer runs.
newPair :: MVar String -> IO ()
newPair done = do
  inner <- newIORef 6
  innerWeak <- mkWeak inner inner Nothing
  outer <- newIORef (7 :: Int)
  _ <- mkWeakIORef outer (deRefWeak innerWeak >>= putMVar done . ("inner " <>) . state)
  return ()
{-# NOINLINE newPair #-}

-- The key of the second weak pointer is only in the value of the first
-- weak pointer. The first key is alive, so the second weak pointer is
-- alive too.
newChain :: IORef Int -> IO (Weak (IORef Int))
newChain first = do
  second <- newIORef 3
  _ <- mkWeak first second Nothing
  mkWeak second second Nothing
{-# NOINLINE newChain #-}

-- The key goes to gen2 before it dies.
newOld :: MVar String -> IO (IORef Int, Weak (IORef Int))
newOld done = do
  key <- newIORef 4
  weak <- mkWeakIORef key (putMVar done "old")
  return (key, weak)
{-# NOINLINE newOld #-}

-- The key survives one minor collection, thus it goes to gen1.
newSurvivor :: IO (IORef Int, Weak (IORef Int))
newSurvivor = do
  key <- newIORef 8
  weak <- mkWeak key key Nothing
  return (key, weak)
{-# NOINLINE newSurvivor #-}

-- A foreign pointer that dies runs its finalizers. The last one that was
-- added runs first.
newForeign :: MVar String -> IO ()
newForeign done = do
  pointer <- newForeignPtr nullPtr (putMVar done "foreign first")
  addForeignPtrFinalizer pointer (putMVar done "foreign second")
{-# NOINLINE newForeign #-}

-- A finalizer can read the memory of its foreign pointer.
newMalloc :: MVar String -> IO (ForeignPtr Int)
newMalloc done = do
  pointer <- mallocForeignPtr
  withForeignPtr pointer $ \address -> do
    poke address 9
    addForeignPtrFinalizer pointer (peek address >>= \value -> putMVar done ("malloc " <> show value))
  return pointer
{-# NOINLINE newMalloc #-}

-- The finalizer lets another thread kill the finalizer thread. The kill waits
-- while the finalizer masks it. The exception of the finalizer then ends the
-- mask in the finalizer thread itself, outside each finalizer.
newKilled :: MVar String -> IO ()
newKilled done = do
  key <- newIORef (0 :: Int)
  _ <- mkWeakIORef key $ mask_ $ do
    finalizerThread <- myThreadId
    killer <- forkIO (killThread finalizerThread >> putMVar done "killed")
    let wait = do
          status <- threadStatus killer
          unless (status == ThreadBlocked BlockedOnException) (yield >> wait)
    wait
    throwIO (userError "end of the finalizer")
  return ()
{-# NOINLINE newKilled #-}

-- No reference to the threads stays after they end. A capability that has no
-- work must not keep the last thread that it ran. The end of a thread comes
-- after its putMVar, thus the wait can need more than one collection.
waitThreads :: IO ()
waitThreads = do
  ended <- newEmptyMVar
  threads <- replicateM 100 (forkIO (putMVar ended ()) >>= mkWeakThreadId)
  replicateM_ 100 (takeMVar ended)
  let wait = do
        performMajorGC
        dead <- mapM (fmap isNothing . deRefWeak) threads
        unless (and dead) (yield >> wait)
  wait
{-# NOINLINE waitThreads #-}

state :: Maybe a -> String
state = maybe "dead" (const "alive")

main :: IO ()
main = do
  -- With several capabilities, a weak object is global, so its key goes to
  -- gen2 when the weak object is made. Then only a gen2 cycle finds the key
  -- dead.
  capabilities <- getNumCapabilities
  let youngGC = if capabilities == 1 then performMinorGC else performMajorGC
  done <- newEmptyMVar
  -- A young key dies in a minor collection.
  node <- newNode done "young"
  youngGC
  takeMVar done >>= putStrLn
  deRefWeak node >>= putStrLn . state
  -- The finalizer can read its key.
  newFinalizerKey done
  youngGC
  takeMVar done >>= putStrLn
  -- A finalizer cannot make a dead weak pointer alive again.
  newPair done
  youngGC
  takeMVar done >>= putStrLn
  -- A key that is alive keeps its weak pointer and the chain behind it.
  first <- newIORef 5
  chain <- newChain first
  performMinorGC
  performMajorGC
  deRefWeak chain >>= putStrLn . state
  readIORef first >>= print
  -- An old key dies at the end of a gen2 cycle.
  (key, old) <- newOld done
  performMajorGC
  performMajorGC
  readIORef key >>= print
  deRefWeak old >>= putStrLn . state
  performMajorGC
  takeMVar done >>= putStrLn
  deRefWeak old >>= putStrLn . state
  -- A key in gen1 dies in a later minor collection, as in GHC.
  (survivor, survivorWeak) <- newSurvivor
  youngGC
  readIORef survivor >>= print
  youngGC
  deRefWeak survivorWeak >>= putStrLn . state
  -- The finalizers of a foreign pointer run after it dies.
  newForeign done
  youngGC
  takeMVar done >>= putStrLn
  takeMVar done >>= putStrLn
  -- A foreign pointer stays alive in withForeignPtr. Its finalizer runs one
  -- time, although the program and the collector both finalize it.
  allocated <- newMalloc done
  withForeignPtr allocated $ \address -> do
    performMajorGC
    peek address >>= print
  finalizeFirst <- newEmptyMVar
  addForeignPtrFinalizer allocated (putMVar finalizeFirst ())
  _ <- forkIO (finalizeForeignPtr allocated)
  takeMVar finalizeFirst
  takeMVar done >>= putStrLn
  performMajorGC
  newForeign done
  youngGC
  takeMVar done >>= putStrLn
  takeMVar done >>= putStrLn
  -- The collector finalizes the pointer that the program does not finalize.
  _ <- newMalloc done
  youngGC
  takeMVar done >>= putStrLn
  -- After a kill of the finalizer thread, a later finalizer still runs.
  newKilled done
  youngGC
  takeMVar done >>= putStrLn
  _ <- newNode done "after the kill"
  youngGC
  takeMVar done >>= putStrLn
  -- Each thread that ended is dead, also with several capabilities.
  waitThreads
  putStrLn "threads"
