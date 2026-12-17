{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}

-- | Pointers, function pointers and integers that have the size of a pointer.
module Foreign.Ptr
  ( Ptr (..),
    FunPtr (..),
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

import Foreign.Storable (Storable)
import GHC.Bits (Bits, FiniteBits)
import GHC.Enum (Bounded (..), Enum (..))
import GHC.IO (IO)
import GHC.Int (Int (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Num (Num (..))
import GHC.Prim (addr2Int#, int2Addr#, int2Word#, word2Int#)
import GHC.Ptr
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
import GHC.Read (Read)
import GHC.Real (Integral (..), Real (..))
import GHC.Show (Show)
import GHC.Word (Word (..))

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
