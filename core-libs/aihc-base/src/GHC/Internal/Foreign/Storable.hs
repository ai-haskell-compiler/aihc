{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The class of types that have a fixed layout in memory.
module GHC.Internal.Foreign.Storable
  ( Storable (..),
  )
where

import GHC.Internal.Base (Monad (..))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Err (undefined)
import GHC.Internal.Foreign.Storable.Repr (PtrRep, ptrFromRep, ptrToRep)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..), Int16 (..), Int32 (..), Int64 (..), Int8 (..))
import GHC.Internal.Num (Num (..))
import GHC.Prim
  ( chr#,
    int16ToInt#,
    int2Word#,
    int32ToInt#,
    int64ToInt#,
    int8ToInt#,
    intToInt16#,
    intToInt32#,
    intToInt64#,
    intToInt8#,
    ord#,
    readWord16OffAddr#,
    readWord32OffAddr#,
    readWord64OffAddr#,
    readWord8OffAddr#,
    readWord8OffAddrAsDouble#,
    readWord8OffAddrAsFloat#,
    word16ToWord#,
    word2Int#,
    word32ToWord#,
    word64ToWord#,
    word8ToWord#,
    wordToWord16#,
    wordToWord32#,
    wordToWord64#,
    wordToWord8#,
    writeWord16OffAddr#,
    writeWord32OffAddr#,
    writeWord64OffAddr#,
    writeWord8OffAddr#,
    writeWord8OffAddrAsDouble#,
    writeWord8OffAddrAsFloat#,
  )
import GHC.Internal.Ptr (FunPtr (..), Ptr (..), castPtr, plusPtr)
import GHC.Internal.Real (Integral, Ratio, denominator, numerator, (%))
import GHC.Internal.Stable (StablePtr, castPtrToStablePtr, castStablePtrToPtr)
import GHC.Internal.Word (Word (..), Word16 (..), Word32 (..), Word64 (..), Word8 (..))
import GHC.Types (Bool (..), Char (..), Double (..), Float (..))

-- | A type that a program can read from and write to memory.
class Storable a where
  -- | The size of a value in bytes.
  -- The argument gives only the type.
  sizeOf :: a -> Int
  -- | The alignment of a value in bytes.
  -- The argument gives only the type.
  alignment :: a -> Int
  -- | Read the element at the given index from an array.
  peekElemOff :: Ptr a -> Int -> IO a
  -- | Write a value as the element at the given index of an array.
  pokeElemOff :: Ptr a -> Int -> a -> IO ()
  -- | Read a value at the given offset in bytes from a pointer.
  peekByteOff :: Ptr b -> Int -> IO a
  -- | Write a value at the given offset in bytes from a pointer.
  pokeByteOff :: Ptr b -> Int -> a -> IO ()
  -- | Read a value from a pointer.
  peek :: Ptr a -> IO a
  -- | Write a value to a pointer.
  poke :: Ptr a -> a -> IO ()

  -- These defaults are the same as in GHC base. Each cycle of defaults
  -- goes through the byte offset methods, thus an instance can define
  -- only peekByteOff and pokeByteOff.
  peekElemOff address index = peekByteOff address (index * sizeOf (pointerElement address))
  pokeElemOff address index value = pokeByteOff address (index * sizeOf value) value
  peekByteOff address offset = peek (address `plusPtr` offset)
  pokeByteOff address offset = poke (address `plusPtr` offset)
  peek address = peekElemOff address 0
  poke address = pokeElemOff address 0

pointerElement :: Ptr a -> a
pointerElement _ = undefined

instance Storable Word8 where
  sizeOf _ = 1
  alignment _ = 1
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord8OffAddr# address index state of
            (# readState, value #) -> (# readState, W8# value #)
      )
  pokeElemOff (Ptr address) (I# index) (W8# value) =
    IO
      ( \state ->
          case writeWord8OffAddr# address index value state of
            nextState -> (# nextState, () #)
      )

instance Storable Word16 where
  sizeOf _ = 2
  alignment _ = 2
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord16OffAddr# address index state of
            (# readState, value #) -> (# readState, W16# value #)
      )
  pokeElemOff (Ptr address) (I# index) (W16# value) =
    IO
      ( \state ->
          case writeWord16OffAddr# address index value state of
            nextState -> (# nextState, () #)
      )

instance Storable Word32 where
  sizeOf _ = 4
  alignment _ = 4
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord32OffAddr# address index state of
            (# readState, value #) -> (# readState, W32# value #)
      )
  pokeElemOff (Ptr address) (I# index) (W32# value) =
    IO
      ( \state ->
          case writeWord32OffAddr# address index value state of
            nextState -> (# nextState, () #)
      )

instance Storable Word64 where
  sizeOf _ = 8
  alignment _ = 8
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord64OffAddr# address index state of
            (# readState, value #) -> (# readState, W64# value #)
      )
  pokeElemOff (Ptr address) (I# index) (W64# value) =
    IO
      ( \state ->
          case writeWord64OffAddr# address index value state of
            nextState -> (# nextState, () #)
      )

instance Storable Word where
  sizeOf _ = 8
  alignment _ = 8
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord64OffAddr# address index state of
            (# readState, value #) -> (# readState, W# (word64ToWord# value) #)
      )
  pokeElemOff (Ptr address) (I# index) (W# value) =
    IO
      ( \state ->
          case writeWord64OffAddr# address index (wordToWord64# value) state of
            nextState -> (# nextState, () #)
      )

instance Storable Int where
  sizeOf _ = 8
  alignment _ = 8
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord64OffAddr# address index state of
            (# readState, value #) -> (# readState, I# (word2Int# (word64ToWord# value)) #)
      )
  pokeElemOff (Ptr address) (I# index) (I# value) =
    IO
      ( \state ->
          case writeWord64OffAddr# address index (wordToWord64# (int2Word# value)) state of
            nextState -> (# nextState, () #)
      )

-- | The signed types have no dedicated address primops, so they round-trip
-- through the unsigned accessor of the same width and narrow back to the
-- signed representation.
instance Storable Int8 where
  sizeOf _ = 1
  alignment _ = 1
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord8OffAddr# address index state of
            (# readState, value #) -> (# readState, I8# (intToInt8# (word2Int# (word8ToWord# value))) #)
      )
  pokeElemOff (Ptr address) (I# index) (I8# value) =
    IO
      ( \state ->
          case writeWord8OffAddr# address index (wordToWord8# (int2Word# (int8ToInt# value))) state of
            nextState -> (# nextState, () #)
      )

instance Storable Int16 where
  sizeOf _ = 2
  alignment _ = 2
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord16OffAddr# address index state of
            (# readState, value #) -> (# readState, I16# (intToInt16# (word2Int# (word16ToWord# value))) #)
      )
  pokeElemOff (Ptr address) (I# index) (I16# value) =
    IO
      ( \state ->
          case writeWord16OffAddr# address index (wordToWord16# (int2Word# (int16ToInt# value))) state of
            nextState -> (# nextState, () #)
      )

instance Storable Int32 where
  sizeOf _ = 4
  alignment _ = 4
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord32OffAddr# address index state of
            (# readState, value #) -> (# readState, I32# (intToInt32# (word2Int# (word32ToWord# value))) #)
      )
  pokeElemOff (Ptr address) (I# index) (I32# value) =
    IO
      ( \state ->
          case writeWord32OffAddr# address index (wordToWord32# (int2Word# (int32ToInt# value))) state of
            nextState -> (# nextState, () #)
      )

instance Storable Int64 where
  sizeOf _ = 8
  alignment _ = 8
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord64OffAddr# address index state of
            (# readState, value #) -> (# readState, I64# (intToInt64# (word2Int# (word64ToWord# value))) #)
      )
  pokeElemOff (Ptr address) (I# index) (I64# value) =
    IO
      ( \state ->
          case writeWord64OffAddr# address index (wordToWord64# (int2Word# (int64ToInt# value))) state of
            nextState -> (# nextState, () #)
      )

-- | 'Float' has no dedicated address primop, so the unaligned byte-offset
-- accessors carry the four-byte IEEE payload.
instance Storable Float where
  sizeOf _ = 4
  alignment _ = 4
  peekElemOff address index = peekByteOff address (index * 4)
  pokeElemOff address index = pokeByteOff address (index * 4)
  peekByteOff (Ptr address) (I# offset) =
    IO
      ( \state ->
          case readWord8OffAddrAsFloat# address offset state of
            (# readState, value #) -> (# readState, F# value #)
      )
  pokeByteOff (Ptr address) (I# offset) (F# value) =
    IO
      ( \state ->
          case writeWord8OffAddrAsFloat# address offset value state of
            nextState -> (# nextState, () #)
      )

instance Storable Double where
  sizeOf _ = 8
  alignment _ = 8
  peekElemOff address index = peekByteOff address (index * 8)
  pokeElemOff address index = pokeByteOff address (index * 8)
  peekByteOff (Ptr address) (I# offset) =
    IO
      ( \state ->
          case readWord8OffAddrAsDouble# address offset state of
            (# readState, value #) -> (# readState, D# value #)
      )
  pokeByteOff (Ptr address) (I# offset) (D# value) =
    IO
      ( \state ->
          case writeWord8OffAddrAsDouble# address offset value state of
            nextState -> (# nextState, () #)
      )

instance Storable Char where
  sizeOf _ = 4
  alignment _ = 4
  peekElemOff (Ptr address) (I# index) =
    IO
      ( \state ->
          case readWord32OffAddr# address index state of
            (# readState, value #) -> (# readState, C# (chr# (word2Int# (word32ToWord# value))) #)
      )
  pokeElemOff (Ptr address) (I# index) (C# value) =
    IO
      ( \state ->
          case writeWord32OffAddr# address index (wordToWord32# (int2Word# (ord# value))) state of
            nextState -> (# nextState, () #)
      )

-- | A pointer is stored in the width a C structure gives it, which
-- 'PtrRep' states for the platform.
instance Storable (Ptr a) where
  sizeOf _ = sizeOf (undefined :: PtrRep)
  alignment _ = alignment (undefined :: PtrRep)
  peekElemOff address index =
    peekElemOff (castPtr address) index >>= \value -> return (Ptr (ptrFromRep value))
  pokeElemOff address index (Ptr value) =
    pokeElemOff (castPtr address) index (ptrToRep value)

-- | A function pointer is stored as its machine address, like 'Ptr'.
instance Storable (FunPtr a) where
  sizeOf _ = sizeOf (undefined :: Ptr ())
  alignment _ = alignment (undefined :: Ptr ())
  peekElemOff address index =
    peekElemOff (castPtr address) index >>= \(Ptr value) -> return (FunPtr value)
  pokeElemOff address index (FunPtr value) =
    pokeElemOff (castPtr address) index (Ptr value)

-- | A stable pointer is stored as the address that 'castStablePtrToPtr'
-- gives.
instance Storable (StablePtr a) where
  sizeOf _ = sizeOf (undefined :: Ptr ())
  alignment _ = alignment (undefined :: Ptr ())
  peekElemOff address index =
    peekElemOff (castPtr address) index >>= \pointer -> return (castPtrToStablePtr pointer)
  pokeElemOff address index value =
    pokeElemOff (castPtr address) index (castStablePtrToPtr value)

-- | GHC stores a 'Bool' as a C @int@: four bytes, zero for 'False' and one
-- for 'True'. Each value other than zero reads back as 'True'.
instance Storable Bool where
  sizeOf _ = 4
  alignment _ = 4
  peekElemOff address index =
    peekElemOff (castPtr address) index >>= \value -> return (value /= (0 :: Int32))
  pokeElemOff address index value =
    pokeElemOff (castPtr address) index (boolToInt32 value)

boolToInt32 :: Bool -> Int32
boolToInt32 False = 0
boolToInt32 True = 1

-- | The unit type takes no bytes.
instance Storable () where
  sizeOf _ = 0
  alignment _ = 1
  peek _ = return ()
  poke _ _ = return ()

-- | A ratio is stored as its numerator and then its denominator. A read
-- reduces the ratio with '%', as GHC does.
instance (Storable a, Integral a) => Storable (Ratio a) where
  sizeOf value = 2 * sizeOf (ratioComponent value)
  alignment value = alignment (ratioComponent value)
  peek address = do
    let components = castPtr address
    top <- peek components
    bottom <- peekElemOff components 1
    return (top % bottom)
  poke address value = do
    let components = castPtr address
    poke components (numerator value)
    pokeElemOff components 1 (denominator value)

ratioComponent :: Ratio a -> a
ratioComponent _ = undefined
