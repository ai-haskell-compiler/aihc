{-# LANGUAGE MagicHash #-}

module Main (main) where

import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Storable (pokeByteOff)
import GHC.Num.Integer (integerFromAddr)
import GHC.Ptr (Ptr (..))

-- Read the same memory before and after a write to it. The two reads have
-- the same arguments, but they must give different values.
readTwice :: Ptr Word8 -> IO (Integer, Integer)
readTwice buffer@(Ptr address) = do
  pokeByteOff buffer 0 (1 :: Word8)
  before <- integerFromAddr 1## address 1#
  pokeByteOff buffer 0 (2 :: Word8)
  after <- integerFromAddr 1## address 1#
  pure (before, after)

main :: IO ()
main = allocaBytes 1 readTwice >>= print
