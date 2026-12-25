{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Operations on the bits of a value.
module GHC.Internal.Data.Bits
  ( Bits (..),
    FiniteBits (..),
    bitDefault,
    testBitDefault,
    popCountDefault,
    toIntegralSized,
    oneBits,
    (.^.),
    (.>>.),
    (.<<.),
    (!>>.),
    (!<<.),
    And (And),
    getAnd,
    Ior (Ior),
    getIor,
    Xor (Xor),
    getXor,
    Iff (Iff),
    getIff,
  )
where

import GHC.Internal.Bits
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Int (Int (..))

-- | A value with all bits set.
-- This is the complement of 'zeroBits'.
oneBits :: (FiniteBits a) => a
oneBits = complement zeroBits

-- | Bitwise exclusive or.
-- This is 'xor' as an operator.
(.^.) :: (Bits a) => a -> a -> a
(.^.) = xor

infixl 6 .^.

-- | Shift right by a number of bits.
-- This is 'shiftR' as an operator.
(.>>.) :: (Bits a) => a -> Int -> a
(.>>.) = shiftR

infixl 8 .>>.

-- | Shift left by a number of bits.
-- This is 'shiftL' as an operator.
(.<<.) :: (Bits a) => a -> Int -> a
(.<<.) = shiftL

infixl 8 .<<.

-- | Shift right by a number of bits.
-- This is 'unsafeShiftR' as an operator.
(!>>.) :: (Bits a) => a -> Int -> a
(!>>.) = unsafeShiftR

infixl 8 !>>.

-- | Shift left by a number of bits.
-- This is 'unsafeShiftL' as an operator.
(!<<.) :: (Bits a) => a -> Int -> a
(!<<.) = unsafeShiftL

infixl 8 !<<.

-- | A wrapper for a value.
-- The 'Bits' and 'FiniteBits' instances are those of the wrapped type.
newtype And a = And a
  deriving newtype (Eq, Bits, FiniteBits)

-- | Get the value out of an 'And' wrapper.
getAnd :: And a -> a
getAnd (And value) = value

-- | A wrapper for a value.
-- The 'Bits' and 'FiniteBits' instances are those of the wrapped type.
newtype Ior a = Ior a
  deriving newtype (Eq, Bits, FiniteBits)

-- | Get the value out of an 'Ior' wrapper.
getIor :: Ior a -> a
getIor (Ior value) = value

-- | A wrapper for a value.
-- The 'Bits' and 'FiniteBits' instances are those of the wrapped type.
newtype Xor a = Xor a
  deriving newtype (Eq, Bits, FiniteBits)

-- | Get the value out of an 'Xor' wrapper.
getXor :: Xor a -> a
getXor (Xor value) = value

-- | A wrapper for a value.
-- The 'Bits' and 'FiniteBits' instances are those of the wrapped type.
newtype Iff a = Iff a
  deriving newtype (Eq, Bits, FiniteBits)

-- | Get the value out of an 'Iff' wrapper.
getIff :: Iff a -> a
getIff (Iff value) = value
