{-# LANGUAGE DerivingStrategies #-}

-- | The mode in which a program opens a file.
module GHC.Internal.IO.IOMode
  ( IOMode (..),
  )
where

import GHC.Internal.Enum (Bounded, Enum)
import GHC.Internal.Classes (Eq, Ord)
import GHC.Internal.Show (Show)

-- | The mode in which a program opens a file.
data IOMode
  -- | Open the file for reading.
  = ReadMode
  -- | Open the file for writing.
  | WriteMode
  -- | Open the file for writing at the end of the file.
  | AppendMode
  -- | Open the file for reading and writing.
  | ReadWriteMode
  deriving stock (Eq, Ord, Enum, Bounded, Show)
