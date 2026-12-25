-- | Boxed mutable arrays in the 'IO' monad.
module GHC.Internal.IOArray
  ( IOArray (..),
    newIOArray,
    unsafeReadIOArray,
    unsafeWriteIOArray,
  )
where

import GHC.Internal.Arr (Ix, STArray, newSTArray, unsafeReadSTArray, unsafeWriteSTArray)
import GHC.Internal.IO (IO, stToIO)
import GHC.Internal.Int (Int)
import GHC.Internal.Base (Functor (fmap))
import GHC.Prim (RealWorld)

-- | A mutable, non-strict boxed array in the 'IO' monad.
-- It wraps an 'STArray' in the state thread of 'RealWorld'.
newtype IOArray i e = IOArray (STArray RealWorld i e)

-- | Make a mutable array in which each slot holds the given element.
-- If the range of the bounds is negative, this function raises an error.
newIOArray :: (Ix i) => (i, i) -> e -> IO (IOArray i e)
newIOArray bounds initial = stToIO (fmap IOArray (newSTArray bounds initial))

-- | Read the element at an offset. The offset is not checked.
unsafeReadIOArray :: IOArray i e -> Int -> IO e
unsafeReadIOArray (IOArray array) index = stToIO (unsafeReadSTArray array index)

-- | Write an element at an offset. The offset is not checked.
unsafeWriteIOArray :: IOArray i e -> Int -> e -> IO ()
unsafeWriteIOArray (IOArray array) index value = stToIO (unsafeWriteSTArray array index value)
