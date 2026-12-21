{-# LANGUAGE MagicHash #-}

-- | Pointers to memory and pointers to functions.
module GHC.Internal.Ptr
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
  )
where

import Data.Kind (Type)
import GHC.Classes (Eq (..), Ord (..))
import GHC.Internal.Int (Int (..))
import GHC.Prim (Addr#, Int#, Word#, addr2Int#, eqAddr#, int2Word#, ltAddr#, minusAddr#, nullAddr#, plusAddr#, quotWord#, remWord#, word2Int#, (-#))
import GHC.Internal.Show (Show (..), ShowS, intToDigit)
import GHC.Types (Bool (..), Ordering (..))

-- | The element type is an ordinary lifted type, as in @base@. The kind
-- signature keeps @Ptr@ monokinded: this module is @GHC2021@, so without it
-- @PolyKinds@ would infer @forall k. k -> Type@ and a @Ptr a@ written in one
-- module would not match a @Ptr a@ written in another.
data Ptr (a :: Type) = Ptr Addr#

-- | A pointer to a function.
data FunPtr (a :: Type) = FunPtr Addr#

-- | The null pointer.
nullPtr :: Ptr a
nullPtr = Ptr nullAddr#

-- | The null function pointer.
nullFunPtr :: FunPtr a
nullFunPtr = FunPtr nullAddr#

-- | Change the type of a pointer.
-- The address does not change.
castPtr :: Ptr a -> Ptr b
castPtr (Ptr address) = Ptr address

-- | Move a pointer by a number of bytes.
plusPtr :: Ptr a -> Int -> Ptr b
plusPtr (Ptr address) (I# offset) = Ptr (plusAddr# address offset)

-- | Give the difference in bytes between two pointers.
minusPtr :: Ptr a -> Ptr b -> Int
minusPtr (Ptr left) (Ptr right) = I# (minusAddr# left right)

-- | Round a pointer up to the next multiple of the alignment.
alignPtr :: Ptr a -> Int -> Ptr a
alignPtr pointer@(Ptr address) (I# alignment) =
  case word2Int# (remWord# (int2Word# (addr2Int# address)) (int2Word# alignment)) of
    0# -> pointer
    remainder -> Ptr (plusAddr# address (alignment -# remainder))

-- | Change the type of a function pointer.
-- The address does not change.
castFunPtr :: FunPtr a -> FunPtr b
castFunPtr (FunPtr address) = FunPtr address

-- | Change a function pointer to a pointer.
-- The address does not change.
castFunPtrToPtr :: FunPtr a -> Ptr b
castFunPtrToPtr (FunPtr address) = Ptr address

-- | Change a pointer to a function pointer.
-- The address does not change.
castPtrToFunPtr :: Ptr a -> FunPtr b
castPtrToFunPtr (Ptr address) = FunPtr address

-- | Pointers compare by the address they hold; the phantom element type plays
-- no part.
instance Eq (Ptr a) where
  Ptr left == Ptr right = addressEquals left right

-- | Pointers compare by the address that they hold.
instance Ord (Ptr a) where
  compare (Ptr left) (Ptr right) = compareAddress left right

-- | Function pointers are equal when they hold the same address.
instance Eq (FunPtr a) where
  FunPtr left == FunPtr right = addressEquals left right

-- | Function pointers compare by the address that they hold.
instance Ord (FunPtr a) where
  compare (FunPtr left) (FunPtr right) = compareAddress left right

instance Show (Ptr a) where
  showsPrec _ (Ptr address) = showsAddress address

instance Show (FunPtr a) where
  showsPrec _ (FunPtr address) = showsAddress address

-- | The aihc machine word has 64 bits. Use all 16 hexadecimal digits.
showsAddress :: Addr# -> ShowS
showsAddress address suffix =
  '0' : 'x' : showsAddressDigits 16# (int2Word# (addr2Int# address)) suffix

showsAddressDigits :: Int# -> Word# -> ShowS
showsAddressDigits 0# _ suffix = suffix
showsAddressDigits count value suffix =
  showsAddressDigits
    (count -# 1#)
    (quotWord# value 16##)
    (intToDigit (I# (word2Int# (remWord# value 16##))) : suffix)

addressEquals :: Addr# -> Addr# -> Bool
addressEquals left right =
  case eqAddr# left right of
    0# -> False
    _ -> True

compareAddress :: Addr# -> Addr# -> Ordering
compareAddress left right =
  case eqAddr# left right of
    0# -> case ltAddr# left right of
      0# -> GT
      _ -> LT
    _ -> EQ
