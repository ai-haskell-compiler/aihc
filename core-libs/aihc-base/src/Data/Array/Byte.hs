{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnboxedTuples #-}

module Data.Array.Byte
  ( ByteArray (..),
    MutableByteArray (..),
  )
where

import Data.Data (Data (..), mkNoRepType)
import Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Classes (Eq (..), Ord (..))
import GHC.Enum (Bounded (..))
import GHC.Err (errorWithoutStackTrace)
import GHC.Internal.Base (Monad (..), id, map, otherwise, (.))
import GHC.Internal.Num (Num (..))
import GHC.IsList (IsList (..))
import GHC.Prim (ByteArray#, Int#, MutableByteArray#, compareByteArrays#, copyByteArray#, indexWord8Array#, newByteArray#, quotInt#, remInt#, sizeofByteArray#, unsafeFreezeByteArray#, word2Int#, word8ToWord#, writeWord8Array#, (*#), (+#), (<#), (==#))
import GHC.Real (Integral (..))
import GHC.ST (ST (..), runST)
import GHC.Show (Show (..), ShowS, intToDigit, showChar, showString)
import GHC.Types (Bool (..), Int (..), Ordering (..), isTrue#)
import GHC.Word (Word8 (..))
import Data.Proxy (Proxy (..))
import GHC.Internal.Data.Typeable (tyConModule, tyConPackage, typeRep, typeRepTyCon)
import GHC.Internal.TH.Lift (Lift (..))
import GHC.Internal.TH.Syntax (Exp (..), Lit (..), Type (ConT), mkNameG_tc, mkNameG_v, unsafeCodeCoerce)

-- | Lifted wrapper for an immutable primitive byte array.
--
-- The primitive 'ByteArray#' is unlifted, so it cannot be stored directly in
-- ordinary lifted data structures.  This wrapper is the public representation
-- used by @base@ and packages such as @deepseq@.
data ByteArray = ByteArray ByteArray#

-- | Lifted wrapper for a mutable primitive byte array in state thread @s@.
--
-- Keeping @s@ on both layers prevents a mutable array from escaping the state
-- thread that owns it.
data MutableByteArray s = MutableByteArray (MutableByteArray# s)

-- | The length of a byte array in bytes.
sizeofByteArray :: ByteArray -> Int
sizeofByteArray (ByteArray bytes#) = I# (sizeofByteArray# bytes#)

-- | Compare two byte arrays as @base@ does. The order is not
-- lexicographic: a shorter array is less than a longer array. Only arrays
-- of the same length are compared by their bytes.
compareByteArrays :: ByteArray -> ByteArray -> Ordering
compareByteArrays left@(ByteArray left#) right@(ByteArray right#) =
  case (sizeofByteArray left, sizeofByteArray right) of
    (I# leftLength#, I# rightLength#)
      | isTrue# (leftLength# ==# rightLength#) ->
          let result# = compareByteArrays# left# 0# right# 0# leftLength#
           in if isTrue# (result# <# 0#)
                then LT
                else if isTrue# (result# ==# 0#) then EQ else GT
      | otherwise -> compare (I# leftLength#) (I# rightLength#)

-- | Repeat the bytes of an array a positive number of times.
replicateByteArray :: Int -> ByteArray -> ByteArray
replicateByteArray (I# count#) (ByteArray src#) =
  case sizeofByteArray# src# of
    len# ->
      runST
        ( ST
            ( \s0 ->
                case newByteArray# (count# *# len#) s0 of
                  (# s1, marr# #) ->
                    let copy i# s =
                          if isTrue# (i# <# count#)
                            then copy (i# +# 1#) (copyByteArray# src# 0# marr# (i# *# len#) len# s)
                            else s
                     in case copy 0# s1 of
                          s2 -> case unsafeFreezeByteArray# marr# s2 of
                            (# s3, arr# #) -> (# s3, ByteArray arr# #)
            )
        )

-- | Concatenate byte arrays by copying each one into a fresh array.
concatByteArrays :: [ByteArray] -> ByteArray
concatByteArrays arrays =
  case totalLength arrays 0# of
    n# ->
      runST
        ( ST
            ( \s0 ->
                case newByteArray# n# s0 of
                  (# s1, marr# #) ->
                    let copy _ [] s = s
                        copy offset# (ByteArray src# : rest) s =
                          case sizeofByteArray# src# of
                            len# -> copy (offset# +# len#) rest (copyByteArray# src# 0# marr# offset# len# s)
                     in case copy 0# arrays s1 of
                          s2 -> case unsafeFreezeByteArray# marr# s2 of
                            (# s3, arr# #) -> (# s3, ByteArray arr# #)
            )
        )
  where
    totalLength [] acc# = acc#
    totalLength (ByteArray arr# : rest) acc# = totalLength rest (acc# +# sizeofByteArray# arr#)

instance Semigroup ByteArray where
  left <> right = concatByteArrays [left, right]

  -- As in @base@, a multiplier less than 1 gives the empty array.
  stimes count bytes
    | total < 1 = concatByteArrays []
    | total <= toInteger (maxBound :: Int) = replicateByteArray (fromInteger total) bytes
    | otherwise = errorWithoutStackTrace "Data.Array.Byte#stimes: Integral overflow"
    where
      total = toInteger count

instance Monoid ByteArray where
  mempty = concatByteArrays []
  mconcat = concatByteArrays

instance Eq ByteArray where
  left == right = case compareByteArrays left right of
    EQ -> True
    _ -> False

instance Ord ByteArray where
  compare = compareByteArrays

instance IsList ByteArray where
  type Item ByteArray = Word8
  fromList bytes = fromListN (lengthList bytes) bytes
  fromListN (I# n#) bytes =
    runST
      ( ST
          ( \s0 ->
              case newByteArray# n# s0 of
                (# s1, marr# #) ->
                  let fill _ [] s = s
                      fill i# (W8# byte# : rest) s = fill (i# +# 1#) rest (writeWord8Array# marr# i# byte# s)
                   in case fill 0# bytes s1 of
                        s2 -> case unsafeFreezeByteArray# marr# s2 of
                          (# s3, arr# #) -> (# s3, ByteArray arr# #)
          )
      )
  toList bytes@(ByteArray arr#) = go 0#
    where
      !(I# n#) = sizeofByteArray bytes
      go i# =
        if isTrue# (i# <# n#)
          then W8# (indexWord8Array# arr# i#) : go (i# +# 1#)
          else []

lengthList :: [a] -> Int
lengthList = go 0
  where
    go :: Int -> [b] -> Int
    go n [] = n
    go n (_ : rest) = go (n + 1) rest

-- | Render a byte array the way @base@ does: a bracketed, comma-separated
-- list of two-digit hexadecimal bytes, for example @[0x00, 0xff]@.
instance Show ByteArray where
  showsPrec _ bytes@(ByteArray arr#) = showChar '[' . go 0#
    where
      !(I# n#) = sizeofByteArray bytes
      go i# =
        if isTrue# (i# <# n#)
          then
            (if isTrue# (i# ==# 0#) then id else showString ", ")
              . showHexByte (word2Int# (word8ToWord# (indexWord8Array# arr# i#)))
              . go (i# +# 1#)
          else showChar ']'

-- | Show one byte as @0x@ followed by exactly two hexadecimal digits.
showHexByte :: Int# -> ShowS
showHexByte value# =
  showString "0x"
    . showChar (intToDigit (I# (quotInt# value# 16#)))
    . showChar (intToDigit (I# (remInt# value# 16#)))

-- | A byte array has no generic representation.
instance Data ByteArray where
  toConstr _ = errorWithoutStackTrace "Data.Array.Byte.toConstr"
  gunfold _ _ _ = errorWithoutStackTrace "Data.Array.Byte.gunfold"
  dataTypeOf _ = mkNoRepType "Data.Array.Byte.ByteArray"

-- | GHC lifts a byte array through the primitive bytes literal. This
-- standin gives the list of the bytes to 'fromList' of the 'IsList'
-- instance, with a signature for the type. A datatype with a byte array
-- field, for example @ShortByteString@, derives its own instance from it.
instance Lift ByteArray where
  liftTyped x = unsafeCodeCoerce (lift x)
  lift bytes =
    return
      ( SigE
          (AppE (VarE fromListName) (ListE (map (LitE . IntegerL . toInteger) (toList bytes))))
          (ConT byteArrayName)
      )
    where
      byteArrayTyCon = typeRepTyCon (typeRep (Proxy :: Proxy ByteArray))
      -- 'fromList' is in aihc-internal, the package of 'Exp'.
      internalTyCon = typeRepTyCon (typeRep (Proxy :: Proxy Exp))
      fromListName = mkNameG_v (tyConPackage internalTyCon) "GHC.Internal.IsList" "fromList"
      byteArrayName = mkNameG_tc (tyConPackage byteArrayTyCon) (tyConModule byteArrayTyCon) "ByteArray"
