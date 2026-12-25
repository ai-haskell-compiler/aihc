{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE MagicHash #-}

-- | Utilities for marshalling values.
module GHC.Internal.Foreign.Marshal.Utils
  ( with,
    new,
    fromBool,
    toBool,
    maybeNew,
    maybeWith,
    maybePeek,
    withMany,
    copyBytes,
    moveBytes,
    fillBytes,
  )
where

import GHC.Internal.Foreign.C.Types (CInt (..), CSize (..))
import GHC.Internal.Foreign.Marshal.Alloc (alloca, malloc)
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.IO (IO)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Base (Maybe (..), Monad (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Ptr (Ptr (..), nullPtr)
import GHC.Internal.Word (Word8 (..))

-- | Write a value to a temporary block and run an action with a pointer to it.
with :: (Storable a) => a -> (Ptr a -> IO b) -> IO b
with value action =
  alloca (\pointer -> poke pointer value >> action pointer)

-- | Allocate a block with 'malloc' and write a value to it.
-- The caller must free the block with 'free'.
new :: (Storable a) => a -> IO (Ptr a)
new value = do
  pointer <- malloc
  poke pointer value
  return pointer

-- | Give 1 for 'True' and 0 for 'False'.
fromBool :: (Num a) => Bool -> a
fromBool False = 0
fromBool True = 1

-- | Give 'False' for zero and 'True' for any other number.
toBool :: (Eq a, Num a) => a -> Bool
toBool value = value /= 0

-- | Make a pointer from a value with the given function.
-- Return the null pointer for 'Nothing'.
maybeNew :: (a -> IO (Ptr b)) -> Maybe a -> IO (Ptr b)
maybeNew _ Nothing = return nullPtr
maybeNew make (Just value) = make value

-- | Run an action with a pointer from a value and the given function.
-- Use the null pointer for 'Nothing'.
maybeWith :: (a -> (Ptr b -> IO c) -> IO c) -> Maybe a -> (Ptr b -> IO c) -> IO c
maybeWith _ Nothing action = action nullPtr
maybeWith wrap (Just value) action = wrap value action

-- | Read a value through a pointer, or give 'Nothing' for a null pointer.
maybePeek :: (Ptr a -> IO b) -> Ptr a -> IO (Maybe b)
maybePeek peekValue pointer
  | pointer == nullPtr = return Nothing
  | otherwise = peekValue pointer >>= \value -> return (Just value)

-- | Apply a function to each element of a list and collect the results.
-- Run the final action with the list of all results.
withMany :: (a -> (b -> result) -> result) -> [a] -> ([b] -> result) -> result
withMany _ [] action = action []
withMany wrap (value : values) action =
  wrap value (\marshalled -> withMany wrap values (\rest -> action (marshalled : rest)))

-- | Copy bytes between two regions that do not overlap.
copyBytes :: Ptr a -> Ptr a -> Int -> IO ()
copyBytes destination@(Ptr _) source@(Ptr _) count@(I# _)
  | count <= 0 = return ()
  | otherwise = c_memcpy destination source (fromIntegral count)

-- | Copy bytes between two regions that can overlap.
moveBytes :: Ptr a -> Ptr a -> Int -> IO ()
moveBytes destination@(Ptr _) source@(Ptr _) count@(I# _)
  | count <= 0 = return ()
  | otherwise = c_memmove destination source (fromIntegral count)

-- | Set every byte of a region to the given value.
fillBytes :: Ptr a -> Word8 -> Int -> IO ()
fillBytes destination@(Ptr _) byte@(W8# _) count@(I# _)
  | count <= 0 = return ()
  | otherwise = c_memset destination (fromIntegral byte) (fromIntegral count)

foreign import capi unsafe "string.h memcpy"
  c_memcpy :: Ptr a -> Ptr a -> CSize -> IO ()

foreign import capi unsafe "string.h memmove"
  c_memmove :: Ptr a -> Ptr a -> CSize -> IO ()

foreign import capi unsafe "string.h memset"
  c_memset :: Ptr a -> CInt -> CSize -> IO ()
