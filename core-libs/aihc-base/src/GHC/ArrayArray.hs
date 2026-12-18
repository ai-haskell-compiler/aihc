{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedNewtypes #-}

-- | Arrays of unlifted arrays, as a wrapper around 'Array#' of 'ByteArray#'.
-- A 'ByteArray#' element can also hold an 'ArrayArray#' or a
-- 'MutableArrayArray#'. The operations on those elements cast the element.
module GHC.ArrayArray
  ( ArrayArray# (..),
    MutableArrayArray# (..),
    newArrayArray#,
    unsafeFreezeArrayArray#,
    sizeofArrayArray#,
    sizeofMutableArrayArray#,
    indexByteArrayArray#,
    indexArrayArrayArray#,
    readByteArrayArray#,
    readMutableByteArrayArray#,
    readArrayArrayArray#,
    readMutableArrayArrayArray#,
    writeByteArrayArray#,
    writeMutableByteArrayArray#,
    writeArrayArrayArray#,
    writeMutableArrayArrayArray#,
    copyArrayArray#,
    copyMutableArrayArray#,
    sameArrayArray#,
    sameMutableArrayArray#,
  )
where

import GHC.Prim
import Aihc.Prim.Ops (unsafeCoerce#)
import GHC.Prim.PtrEq (sameMutableArray#)
import GHC.Types (Type, UnliftedType)

-- | An immutable array of unlifted arrays.
type ArrayArray# :: UnliftedType
newtype ArrayArray# = ArrayArray# (Array# ByteArray#)

type role MutableArrayArray# nominal

-- | A mutable array of unlifted arrays in the state thread @s@.
type MutableArrayArray# :: Type -> UnliftedType
newtype MutableArrayArray# s = MutableArrayArray# (MutableArray# s ByteArray#)

-- | Allocate an array. Each element is an empty 'ByteArray#' until a write
-- replaces it.
newArrayArray# :: Int# -> State# s -> (# State# s, MutableArrayArray# s #)
newArrayArray# size s0 =
  case newByteArray# 0# s0 of
    (# s1, emptyBytes #) -> case unsafeFreezeByteArray# emptyBytes s1 of
      (# s2, empty #) -> case newArray# size empty s2 of
        (# s3, array #) -> (# s3, MutableArrayArray# array #)

-- | Make an immutable array from a mutable array without a copy.
-- Do not write to the mutable array after this call.
unsafeFreezeArrayArray# :: MutableArrayArray# s -> State# s -> (# State# s, ArrayArray# #)
unsafeFreezeArrayArray# (MutableArrayArray# array) s0 =
  case unsafeFreezeArray# array s0 of
    (# s1, frozen #) -> (# s1, ArrayArray# frozen #)

-- | Get the number of elements of an array.
sizeofArrayArray# :: ArrayArray# -> Int#
sizeofArrayArray# (ArrayArray# array) = sizeofArray# array

-- | Get the number of elements of a mutable array.
sizeofMutableArrayArray# :: MutableArrayArray# s -> Int#
sizeofMutableArrayArray# (MutableArrayArray# array) = sizeofMutableArray# array

-- | Get the element at an index as a 'ByteArray#'. The index is not checked.
indexByteArrayArray# :: ArrayArray# -> Int# -> ByteArray#
indexByteArrayArray# (ArrayArray# array) index =
  case indexArray# array index of
    (# element #) -> element

-- | Get the element at an index as an 'ArrayArray#'.
-- The element must be an 'ArrayArray#'. The index is not checked.
indexArrayArrayArray# :: ArrayArray# -> Int# -> ArrayArray#
indexArrayArrayArray# (ArrayArray# array) index =
  case indexArray# array index of
    (# element #) -> unsafeCoerce# element

-- | Read the element at an index as a 'ByteArray#'. The index is not checked.
readByteArrayArray# :: MutableArrayArray# s -> Int# -> State# s -> (# State# s, ByteArray# #)
readByteArrayArray# (MutableArrayArray# array) = readArray# array

-- | Read the element at an index as a 'MutableByteArray#'.
-- The element must be a 'MutableByteArray#'. The index is not checked.
readMutableByteArrayArray# :: MutableArrayArray# s -> Int# -> State# s -> (# State# s, MutableByteArray# s #)
readMutableByteArrayArray# (MutableArrayArray# array) index s0 =
  case readArray# array index s0 of
    (# s1, element #) -> (# s1, unsafeCoerce# element #)

-- | Read the element at an index as an 'ArrayArray#'.
-- The element must be an 'ArrayArray#'. The index is not checked.
readArrayArrayArray# :: MutableArrayArray# s -> Int# -> State# s -> (# State# s, ArrayArray# #)
readArrayArrayArray# (MutableArrayArray# array) index s0 =
  case readArray# array index s0 of
    (# s1, element #) -> (# s1, unsafeCoerce# element #)

-- | Read the element at an index as a 'MutableArrayArray#'.
-- The element must be a 'MutableArrayArray#'. The index is not checked.
readMutableArrayArrayArray# :: MutableArrayArray# s -> Int# -> State# s -> (# State# s, MutableArrayArray# s #)
readMutableArrayArrayArray# (MutableArrayArray# array) index s0 =
  case readArray# array index s0 of
    (# s1, element #) -> (# s1, unsafeCoerce# element #)

-- | Write a 'ByteArray#' at an index. The index is not checked.
writeByteArrayArray# :: MutableArrayArray# s -> Int# -> ByteArray# -> State# s -> State# s
writeByteArrayArray# (MutableArrayArray# array) = writeArray# array

-- | Write a 'MutableByteArray#' at an index. The index is not checked.
writeMutableByteArrayArray# :: MutableArrayArray# s -> Int# -> MutableByteArray# s -> State# s -> State# s
writeMutableByteArrayArray# (MutableArrayArray# array) index element =
  writeArray# array index (unsafeCoerce# element)

-- | Write an 'ArrayArray#' at an index. The index is not checked.
writeArrayArrayArray# :: MutableArrayArray# s -> Int# -> ArrayArray# -> State# s -> State# s
writeArrayArrayArray# (MutableArrayArray# array) index element =
  writeArray# array index (unsafeCoerce# element)

-- | Write a 'MutableArrayArray#' at an index. The index is not checked.
writeMutableArrayArrayArray# :: MutableArrayArray# s -> Int# -> MutableArrayArray# s -> State# s -> State# s
writeMutableArrayArrayArray# (MutableArrayArray# array) index element =
  writeArray# array index (unsafeCoerce# element)

-- | Copy elements from an array to a mutable array.
-- The arguments are the source, the source offset, the target,
-- the target offset, and the number of elements.
copyArrayArray# :: ArrayArray# -> Int# -> MutableArrayArray# s -> Int# -> Int# -> State# s -> State# s
copyArrayArray# (ArrayArray# source) sourceOffset (MutableArrayArray# target) =
  copyArray# source sourceOffset target

-- | Copy elements from a mutable array to a mutable array.
-- The arguments are the source, the source offset, the target,
-- the target offset, and the number of elements.
copyMutableArrayArray# :: MutableArrayArray# s -> Int# -> MutableArrayArray# s -> Int# -> Int# -> State# s -> State# s
copyMutableArrayArray# (MutableArrayArray# source) sourceOffset (MutableArrayArray# target) =
  copyMutableArray# source sourceOffset target

-- | Compare two arrays by pointer. The result is @1#@ if the pointers are equal.
sameArrayArray# :: ArrayArray# -> ArrayArray# -> Int#
sameArrayArray# (ArrayArray# left) (ArrayArray# right) = reallyUnsafePtrEquality# left right

-- | Test if two mutable arrays are the same array.
-- The result is @1#@ if they are the same.
sameMutableArrayArray# :: MutableArrayArray# s -> MutableArrayArray# s -> Int#
sameMutableArrayArray# (MutableArrayArray# left) (MutableArrayArray# right) = sameMutableArray# left right
