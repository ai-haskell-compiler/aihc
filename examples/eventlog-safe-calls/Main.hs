{-# LANGUAGE ForeignFunctionInterface #-}

module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_, replicateM_)
import Data.Bits (shiftL, (.|.))
import Data.Char (ord)
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Debug.Trace (flushEventLog)
import Foreign.C.Types (CInt (..), CUInt (..))
import System.IO (IOMode (ReadMode), hGetContents, withBinaryFile)

-- A safe foreign call can give its capability to another OS thread, which
-- then runs a different thread there. The eventlog must stop the thread of
-- the call first, or a capability seems to run two threads. The busy
-- threads give the capabilities work during each call. They stop after the
-- last call, thus the run time does not depend on the speed of the CPU. The
-- program then reads its own eventlog and checks that each capability runs
-- at most one thread at a time.

foreign import ccall safe "usleep" c_usleep :: CUInt -> IO CInt

main :: IO ()
main = do
  done <- newEmptyMVar
  stop <- newIORef False
  forM_ [1 .. 4 :: Int] $ \seed -> forkIO $ do
    busy stop seed
    putMVar done ()
  replicateM_ 20 (c_usleep 2000)
  atomicWriteIORef stop True
  replicateM_ 4 (takeMVar done)
  flushEventLog
  withBinaryFile "example.eventlog" ReadMode $ \handle -> do
    contents <- hGetContents handle
    putStrLn (check (map ord contents))

-- Compute until the flag is set.
busy :: IORef Bool -> Int -> IO ()
busy stop seed = do
  let total = sum [x * seed `mod` 7 | x <- [1 .. 1000 :: Int]]
  finished <- total `seq` readIORef stop
  if finished then pure () else busy stop seed

-- Read a big-endian number of the given byte count.
number :: Int -> [Int] -> Int
number count bytes = foldl (\acc byte -> acc `shiftL` 8 .|. byte) 0 (take count bytes)

-- Each list maps a key to a value. The newest entry comes first.
type Table = [(Int, Int)]

without :: Int -> Table -> Table
without key = filter ((/= key) . fst)

check :: [Int] -> String
check bytes = types [] (drop 8 bytes) -- "hdrb" and "hetb"
  where
    -- Each event type: "etb\0", the number, the size, the description, the
    -- extra information, and "ete\0".
    types sizes input
      | number 4 input == 0x65746200 =
          let afterMarker = drop 4 input
              code = number 2 afterMarker
              size = number 2 (drop 2 afterMarker)
              descriptionLength = number 4 (drop 4 afterMarker)
              afterDescription = drop (8 + descriptionLength) afterMarker
              extraLength = number 4 afterDescription
              next = drop (4 + extraLength + 4) afterDescription
           in types ((code, size) : sizes) next
      | otherwise = events sizes (drop 12 input) (-1) [] -- "hete", "hdre", "datb"
      -- The events. A block marker gives the capability of the events up to
      -- the next block marker. The state is the thread that runs on each
      -- capability.
    events sizes input capability running = case input of
      [] -> "consistent"
      _
        | code == 0xffff -> "consistent"
        | code == 18 ->
            events sizes (drop 24 input) (number 2 (drop 22 input)) running
        | code == 1 -> case lookup capability running of
            Just other -> "capability runs two threads: " ++ show (other, thread)
            Nothing -> continue ((capability, thread) : running)
        | code == 2 -> case lookup capability running of
            Just other | other == thread -> continue (without capability running)
            _ -> "stop of a thread that does not run: " ++ show thread
        | otherwise -> continue running
        where
          code = number 2 input
          payload = drop 10 input
          thread = number 4 payload
          size = case lookup code sizes of
            Just 0xffff -> 2 + number 2 payload
            Just fixed -> fixed
            Nothing -> error ("unknown event type " ++ show code)
          eventBytes = 10 + size
          continue = events sizes (drop eventBytes input) capability
