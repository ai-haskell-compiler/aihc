{-# LANGUAGE ForeignFunctionInterface #-}

-- | The era of the heap census by era, as in GHC.
--
-- Each heap object of a program built with @aihc build --profile@ records
-- the era of its allocation. The RTS option @-he@ then gives the live bytes
-- of each era. The era starts at one. Era zero is for the objects that have
-- no era, for example the static objects.
--
-- A program without @--profile@ keeps the era, but its objects do not
-- record it.
module GHC.Profiling.Eras
  ( setUserEra,
    getUserEra,
    incrementUserEra,
  )
where

import GHC.Internal.IO (IO (..))
import GHC.Internal.Word (Word (..))

-- | Set the era of the next allocations.
foreign import ccall unsafe "setUserEra"
  setUserEra :: Word -> IO ()

-- | Get the era of the next allocations.
foreign import ccall unsafe "getUserEra"
  getUserEra :: IO Word

-- | Add a number to the era, and give the new era.
foreign import ccall unsafe "incrementUserEra"
  incrementUserEra :: Word -> IO Word
