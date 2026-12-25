{-# LANGUAGE DeriveGeneric #-}

-- | Byte order of the target.
module GHC.Internal.ByteOrder
  ( ByteOrder (..),
    targetByteOrder,
  )
where

import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Generics (Generic)
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..))

-- | The byte order of a machine.
-- 'BigEndian' puts the most significant byte first.
-- 'LittleEndian' puts the least significant byte first.
data ByteOrder
  = BigEndian
  | LittleEndian
  deriving (Eq, Ord, Bounded, Enum, Read, Show, Generic)

-- | All supported targets are little endian.
targetByteOrder :: ByteOrder
targetByteOrder = LittleEndian
