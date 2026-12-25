{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}

-- | Pointers, function pointers and integers that have the size of a pointer.
module GHC.Internal.Foreign.Ptr
  ( Ptr,
    FunPtr,
    nullPtr,
    nullFunPtr,
    castPtr,
    plusPtr,
    minusPtr,
    alignPtr,
    castFunPtr,
    castFunPtrToPtr,
    castPtrToFunPtr,
    freeHaskellFunPtr,
    IntPtr (..),
    WordPtr (..),
    ptrToIntPtr,
    intPtrToPtr,
    ptrToWordPtr,
    wordPtrToPtr,
  )
where

import GHC.Internal.Bits (Bits, FiniteBits)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Foreign.Storable (Storable)
import GHC.Internal.IO (IO)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Num (Num (..))
import GHC.Prim (addr2Int#, int2Addr#, int2Word#, word2Int#)
import GHC.Internal.Ptr
  ( FunPtr (..),
    Ptr (..),
    alignPtr,
    castFunPtr,
    castFunPtrToPtr,
    castPtr,
    castPtrToFunPtr,
    minusPtr,
    nullFunPtr,
    nullPtr,
    plusPtr,
  )
import GHC.Internal.Read (Read)
import GHC.Internal.Real (Integral (..), Real (..))
import GHC.Internal.Show (Show)
import GHC.Internal.Word (Word (..))

-- | Free a function pointer that Haskell made.
foreign import ccall unsafe "aihc_free_haskell_fun_ptr" freeHaskellFunPtr :: FunPtr a -> IO ()

-- | A signed integer that has the size of a pointer.
newtype IntPtr = IntPtr Int
  deriving newtype (Eq, Ord, Enum, Bounded, Num, Real, Integral, Storable, Bits, FiniteBits, Read, Show)

-- | An unsigned integer that has the size of a pointer.
newtype WordPtr = WordPtr Word
  deriving newtype (Eq, Ord, Enum, Bounded, Num, Real, Integral, Storable, Bits, FiniteBits, Read, Show)

-- | Change a pointer to a signed integer with the same address.
ptrToIntPtr :: Ptr a -> IntPtr
ptrToIntPtr (Ptr address) = IntPtr (I# (addr2Int# address))

-- | Change a signed integer to a pointer with the same address.
intPtrToPtr :: IntPtr -> Ptr a
intPtrToPtr (IntPtr (I# value)) = Ptr (int2Addr# value)

-- | Change a pointer to an unsigned integer with the same address.
ptrToWordPtr :: Ptr a -> WordPtr
ptrToWordPtr (Ptr address) = WordPtr (W# (int2Word# (addr2Int# address)))

-- | Change an unsigned integer to a pointer with the same address.
wordPtrToPtr :: WordPtr -> Ptr a
wordPtrToPtr (WordPtr (W# value)) = Ptr (int2Addr# (word2Int# value))
