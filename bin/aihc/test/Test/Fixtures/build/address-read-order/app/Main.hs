{-# LANGUAGE MagicHash #-}

-- | Read a number from a buffer, write new bytes to the buffer, and read
-- the number again. The two reads must give different numbers.
module Main (main) where

import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr (..))
import Foreign.Storable (pokeByteOff)
import GHC.IO (IO (..))
import GHC.Num.Integer (integerFromAddr#)

readNumber :: Ptr Word8 -> IO Integer
readNumber (Ptr address) = IO (integerFromAddr# 2## address 1#)

main :: IO ()
main = do
  pair <- allocaBytes 2 $ \buffer -> do
    pokeByteOff buffer 0 (1 :: Word8)
    pokeByteOff buffer 1 (2 :: Word8)
    first <- readNumber buffer
    pokeByteOff buffer 0 (3 :: Word8)
    pokeByteOff buffer 1 (4 :: Word8)
    second <- readNumber buffer
    pure (first, second)
  print pair
