module Main (main) where

import Control.Concurrent (MVar, getNumCapabilities, newEmptyMVar, putMVar, takeMVar)
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef)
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
