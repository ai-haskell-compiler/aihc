{-# LANGUAGE DeriveGeneric #-}

-- | Byte order of the target.
module GHC.Internal.ByteOrder
  ( ByteOrder (..),
    targetByteOrder,
  )
where

import GHC.Generics (Generic)
import Prelude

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
