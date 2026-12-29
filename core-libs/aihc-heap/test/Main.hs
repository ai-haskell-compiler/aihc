-- SPDX-License-Identifier: Unlicense
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import GHC.Exts
import GHC.Exts.Heap
import GHC.Exts.Heap.Constants (wORD_SIZE)
import GHC.Exts.Stack (decodeStack)
import GHC.IO (IO (..))
import GHC.MVar (MVar (..), newEmptyMVar)
import GHC.Stack.CloneStack (StackSnapshot)
import System.Environment (getArgs)
import System.Mem (performGC)

-- | Run an action and report whether it raised an exception.
raises :: IO a -> IO Bool
raises action = do
  result <- try (action >>= evaluate)
  pure $ case result of
    Left (_ :: SomeException) -> True
    Right _ -> False

expect :: String -> Bool -> IO ()
expect label ok = if ok then pure () else error (label ++ " failed")

-- | AIHC has no value of this type. The decoder must raise an exception
-- before it reads the argument.
noSnapshot :: StackSnapshot
noSnapshot = error "no stack snapshot"

data Mixed = Mixed Int# Bool Word#

data Array a = Array (Array# a)

data Bytes = Bytes ByteArray#

-- | The optimizer must not calculate the value of a call.
opaque :: Int -> Int
opaque n = n * 2
{-# NOINLINE opaque #-}

lazyPair :: Int -> (Int, Int)
lazyPair n = (opaque n, n)
{-# NOINLINE lazyPair #-}

adder :: Int -> Int -> Int
adder n m = opaque n + m
{-# NOINLINE adder #-}

-- | Describe the target of the indirections. The collector can remove an
-- indirection at any time.
describe :: Box -> IO Closure
describe box = do
  closure <- getBoxedClosureData box
  case closure of
    IndClosure {indirectee = target} -> describe target
    _ -> pure closure

shape :: Box -> IO String
shape box = do
  closure <- describe box
  case closure of
    ConstrClosure {} -> pure "constructor"
    FunClosure {} -> pure "function"
    ThunkClosure {} -> pure "thunk"
    MutArrClosure {} -> pure "array"
    ArrWordsClosure {} -> pure "bytes"
    UnsupportedClosure {} -> pure "unsupported"
    _ -> pure "other"

objects :: IO ()
objects = do
  n <- length <$> getArgs
  -- An evaluation changes a thunk into a value. The inspection does not.
  let pair@(first, _) = lazyPair (n + 3)
  _ <- evaluate pair
  closure <- describe (asBox pair)
  case closure of
    ConstrClosure {ptrArgs = [a, _], dataArgs = []} -> do
      expect "thunk" . (== "thunk") =<< shape a
      expect "second look" . (== "thunk") =<< shape a
      _ <- evaluate first
      expect "evaluated thunk" . (== "constructor") =<< shape a
      performGC
      expect "evaluated thunk after a collection" . (== "constructor") =<< shape a
    _ -> error "pair decoded incorrectly"
  let !(I# unboxed) = n + 7
      !mixed = Mixed unboxed (n == 0) 9##
  mixedClosure <- describe (asBox mixed)
  expect "unboxed fields" (length (allClosures mixedClosure) == 1 && dataArgs mixedClosure == [7, 9])
  expect "function" . (== "function") =<< shape (asBox (adder n))
  let partial = map (,,) [n]
  _ <- evaluate (length (map (\f -> f `seq` ()) partial))
  constructorFunction <- evaluate (head partial)
  expect "partial constructor" . (== "function") =<< shape (asBox constructorFunction)
  Array array <- IO $ \s -> case newArray# 3# (opaque n) s of
    (# s1, mutable #) -> case unsafeFreezeArray# mutable s1 of
      (# s2, frozen #) -> (# s2, Array frozen #)
  arrayClosure <- getClosureData array
  shapes <- mapM shape (allClosures arrayClosure)
  expect "array" (shapes == ["thunk", "thunk", "thunk"])
  Bytes bytes <- IO $ \s -> case newByteArray# 9# s of
    (# s1, mutable #) -> case setByteArray# mutable 0# 9# 1# s1 of
      s2 -> case unsafeFreezeByteArray# mutable s2 of
        (# s3, frozen #) -> (# s3, Bytes frozen #)
  bytesClosure <- getClosureData bytes
  case bytesClosure of
    ArrWordsClosure {bytes = 9, arrWords = [0x0101010101010101, 1]} -> pure ()
    _ -> error "byte array decoded incorrectly"
  variable <- newEmptyMVar :: IO (MVar Int)
  MVarBox content <- pure (toMVarBox variable)
  expect "MVar" . (== "unsupported") =<< shape content

data MVarBox = MVarBox Box

toMVarBox :: MVar a -> MVarBox
toMVarBox (MVar variable) = MVarBox (Box (unsafeCoerce# variable))

main :: IO ()
main = do
  expect "wORD_SIZE" (wORD_SIZE == 8)
  expect "decodeStack raises" =<< raises (decodeStack noSnapshot)
  expect "peekItbl raises" =<< raises (peekItbl undefined)
  objects
  case 5 of
    I# n -> do
      closure <- getClosureData n
      case closure of
        IntClosure {intVal = 5} -> pure ()
        _ -> error "unboxed Int decoded incorrectly"
