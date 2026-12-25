{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Haskell types that stand for C types.
module GHC.Internal.Foreign.C.Types
  ( CBool (..),
    CChar (..),
    CClock (..),
    CDouble (..),
    CFile,
    CFloat (..),
    CFpos,
    CInt (..),
    CIntMax (..),
    CIntPtr (..),
    CJmpBuf,
    CLLong (..),
    CLong (..),
    CPtrdiff (..),
    CSChar (..),
    CSUSeconds (..),
    CShort (..),
    CSigAtomic (..),
    CSize (..),
    CTime (..),
    CUChar (..),
    CUInt (..),
    CUIntMax (..),
    CUIntPtr (..),
    CULLong (..),
    CULong (..),
    CUSeconds (..),
    CUShort (..),
    CWchar (..),
  )
where

import GHC.Internal.Data.Bits (Bits, FiniteBits)
import GHC.Internal.Int (Int16, Int32, Int64, Int8)
import GHC.Internal.Word (Word16, Word32, Word64, Word8)
import GHC.Internal.Foreign.C.Types.Repr
  ( CIntPtrRep,
    CLongRep,
    CPtrdiffRep,
    CSizeRep,
    CUIntPtrRep,
    CULongRep,
  )
import GHC.Internal.Base (id)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Float (Floating, RealFloat, double2Float, float2Double)
import GHC.Internal.Foreign.Storable (Storable)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read)
import GHC.Internal.Real (Fractional, Integral (..), Real (..), RealFrac, realToFrac)
import GHC.Internal.Show (Show)
import GHC.Types (Double, Float)

-- | The Haskell type for the C type bool.
newtype CBool = CBool Word8
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type char.
newtype CChar = CChar Int8
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type clock_t.
newtype CClock = CClock Word64
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type double.
newtype CDouble = CDouble Double
  deriving newtype (Eq, Ord, Show, Read, Enum, Num, Real, Fractional, Floating, RealFrac, RealFloat, Storable)

-- | The Haskell type for the C type FILE.
data CFile = CFile

-- | The Haskell type for the C type float.
newtype CFloat = CFloat Float
  deriving newtype (Eq, Ord, Show, Read, Enum, Num, Real, Fractional, Floating, RealFrac, RealFloat, Storable)

-- 'realToFrac' goes through 'Rational', and a 'Rational' has no NaN,
-- infinity, or negative zero. Thus, these rules convert a C floating point
-- value directly, as GHC does. Then a NaN stays a NaN when it goes to C.
{-# RULES
"realToFrac/Double->CDouble" realToFrac = CDouble
"realToFrac/Float->CDouble" realToFrac = \value -> CDouble (float2Double value)
"realToFrac/CDouble->Double" realToFrac = \(CDouble value) -> value
"realToFrac/CDouble->Float" realToFrac = \(CDouble value) -> double2Float value
"realToFrac/CDouble->CDouble" realToFrac = id :: CDouble -> CDouble
"realToFrac/CDouble->CFloat" realToFrac = \(CDouble value) -> CFloat (double2Float value)
"realToFrac/Float->CFloat" realToFrac = CFloat
"realToFrac/Double->CFloat" realToFrac = \value -> CFloat (double2Float value)
"realToFrac/CFloat->Float" realToFrac = \(CFloat value) -> value
"realToFrac/CFloat->Double" realToFrac = \(CFloat value) -> float2Double value
"realToFrac/CFloat->CFloat" realToFrac = id :: CFloat -> CFloat
"realToFrac/CFloat->CDouble" realToFrac = \(CFloat value) -> CDouble (float2Double value)
  #-}

-- | The Haskell type for the C type fpos_t.
data CFpos = CFpos

-- | The Haskell type for the C type int.
newtype CInt = CInt Int32
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type intmax_t.
newtype CIntMax = CIntMax Int64
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type intptr_t.
newtype CIntPtr = CIntPtr CIntPtrRep
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type jmp_buf.
data CJmpBuf = CJmpBuf

-- | The Haskell type for the C type long long.
newtype CLLong = CLLong Int64
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type long.
newtype CLong = CLong CLongRep
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type ptrdiff_t.
newtype CPtrdiff = CPtrdiff CPtrdiffRep
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type signed char.
newtype CSChar = CSChar Int8
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type suseconds_t.
newtype CSUSeconds = CSUSeconds Int32
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type short.
newtype CShort = CShort Int16
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type sig_atomic_t.
newtype CSigAtomic = CSigAtomic Int32
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type size_t.
newtype CSize = CSize CSizeRep
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type time_t.
newtype CTime = CTime Int64
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type unsigned char.
newtype CUChar = CUChar Word8
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type unsigned int.
newtype CUInt = CUInt Word32
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type uintmax_t.
newtype CUIntMax = CUIntMax Word64
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type uintptr_t.
newtype CUIntPtr = CUIntPtr CUIntPtrRep
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type unsigned long long.
newtype CULLong = CULLong Word64
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type unsigned long.
newtype CULong = CULong CULongRep
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type useconds_t.
newtype CUSeconds = CUSeconds Word32
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type unsigned short.
newtype CUShort = CUShort Word16
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)

-- | The Haskell type for the C type wchar_t.
newtype CWchar = CWchar Int32
  deriving newtype (Eq, Ord, Show, Read, Enum, Bounded, Num, Real, Integral, Bits, FiniteBits, Storable)
