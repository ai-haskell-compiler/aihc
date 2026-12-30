{-# LANGUAGE OverloadedStrings #-}

-- | Tables from the names of primitives to Lir operations.
module Aihc.Lir.Lower.PrimitiveTable
  ( byteSwapMask,
    binaryPrimitives,
    keepsWidth,
    narrowNotPrimitives,
    narrowBinaryPrimitives,
    comparisonPrimitives,
    addressComparisonPrimitives,
    fencePrimitives,
    byteArrayCopyPrimitives,
    limbKernelPrimitives,
    byteArrayToAddrPrimitives,
    objectFieldPrimitives,
    arrayLoadPrimitives,
    arrayStorePrimitives,
    escapingRuntimeSentinels,
    arrayCasPrimitives,
    ByteArrayIndexing (..),
    byteArrayLoadPrimitives,
    byteArrayStorePrimitives,
    addressLoadPrimitives,
    addressStorePrimitives,
    narrowPrimitives,
    bitCountPrimitives,
    narrowBitCountPrimitives,
    byteSwapPrimitives,
    floatBinaryPrimitives,
    floatMulAddPrimitives,
    floatUnaryPrimitives,
    floatComparisonPrimitives,
    intToFloatPrimitives,
    floatToIntPrimitives,
    byteArrayFreezePrimitives,
    boxedArrayFreezePrimitives,
    identityPrimitives,
  )
where

import Aihc.Lir.Lower.Layout (arrayLengthOffset, byteArraySizeOffset, stableNameHashOffset, threadIdOffset)
import Aihc.Lir.Syntax
import Data.Text (Text)

-- | The mask of one stage of a 64-bit byte or bit swap. The mask keeps every
-- other block of @stage@ bits.
byteSwapMask :: Integer -> Integer
byteSwapMask stage = sum [(2 ^ stage - 1) * 2 ^ (2 * stage * block) | block <- [0 .. 64 `div` (2 * stage) - 1]]

binaryPrimitives :: [(Text, BinaryOp)]
binaryPrimitives =
  [ ("+#", Add),
    ("-#", Sub),
    ("*#", Mul),
    ("plusWord#", Add),
    ("minusWord#", Sub),
    ("timesWord#", Mul),
    ("quotWord#", DivU),
    ("remWord#", RemU),
    ("quotInt#", DivS),
    ("remInt#", RemS),
    ("and#", And),
    ("or#", Or),
    ("xor#", Xor),
    ("and64#", And),
    ("or64#", Or),
    ("xor64#", Xor),
    ("plusWord64#", Add),
    ("subWord64#", Sub),
    ("timesWord64#", Mul),
    ("quotWord64#", DivU),
    ("remWord64#", RemU),
    -- An Int64# fills a word register on each target, as an Int# does.
    ("plusInt64#", Add),
    ("subInt64#", Sub),
    ("timesInt64#", Mul),
    ("quotInt64#", DivS),
    ("remInt64#", RemS),
    ("uncheckedIShiftL64#", Shl),
    ("uncheckedIShiftRA64#", ShrS),
    ("uncheckedIShiftRL64#", ShrU),
    ("andI#", And),
    ("orI#", Or),
    ("xorI#", Xor),
    ("uncheckedShiftL#", Shl),
    ("uncheckedShiftRL#", ShrU),
    ("uncheckedIShiftL#", Shl),
    ("uncheckedIShiftRA#", ShrS),
    ("uncheckedIShiftRL#", ShrU),
    ("uncheckedShiftL64#", Shl),
    ("uncheckedShiftRL64#", ShrU),
    ("pdep#", Pdep),
    ("pext#", Pext)
  ]

-- | Binary operations whose result is a sized integer. The operation runs
-- at the width of a word and the result keeps only its low bits, which is
-- how a @Word16#@ or @Word32#@ shift or a sized addition wraps. The low
-- bits then widen again: a sized word widens with zeros and a sized int
-- widens with its sign. The operations that 'keepsWidth' names skip the
-- narrow and the widen.
-- | Whether a sized operation on two values of its width gives a value
-- of that width without a narrow. A sized value sits in a word register
-- extended to the word, with zeros for a sized word and with its sign for
-- a sized int. A bitwise operation on two such values gives the same
-- extension, and a logical right shift of a zero-extended value keeps its
-- zeros. An addition, a multiplication or a left shift can carry into the
-- bits above the width, so it narrows.
keepsWidth :: BinaryOp -> ConvertOp -> Bool
keepsWidth op extend =
  case op of
    And -> True
    Or -> True
    Xor -> True
    ShrU -> extend == ZExt
    _ -> False

-- | The complement of a sized word, with the mask of its width. The
-- exclusive or with the mask flips the bits of the width and keeps the
-- bits above it zero.
narrowNotPrimitives :: [(Text, Integer)]
narrowNotPrimitives = [("notWord8#", 0xff), ("notWord16#", 0xffff), ("notWord32#", 0xffffffff)]

narrowBinaryPrimitives :: [(Text, (BinaryOp, Type, ConvertOp))]
narrowBinaryPrimitives =
  [(name, (op, ty, ZExt)) | (name, (op, ty)) <- unsignedPrimitives]
    <> [(name, (op, ty, SExt)) | (name, (op, ty)) <- signedPrimitives]
  where
    unsignedPrimitives =
      [ ("uncheckedShiftLWord8#", (Shl, I8)),
        ("uncheckedShiftRLWord8#", (ShrU, I8)),
        ("uncheckedShiftLWord16#", (Shl, I16)),
        ("uncheckedShiftRLWord16#", (ShrU, I16)),
        ("uncheckedShiftLWord32#", (Shl, I32)),
        ("uncheckedShiftRLWord32#", (ShrU, I32)),
        ("andWord8#", (And, I8)),
        ("orWord8#", (Or, I8)),
        ("xorWord8#", (Xor, I8)),
        ("andWord16#", (And, I16)),
        ("orWord16#", (Or, I16)),
        ("xorWord16#", (Xor, I16)),
        ("andWord32#", (And, I32)),
        ("orWord32#", (Or, I32)),
        ("xorWord32#", (Xor, I32))
      ]
        <> [ (prefix <> "Word" <> width <> "#", (op, ty))
           | (width, ty) <- [("8", I8), ("16", I16), ("32", I32)],
             (prefix, op) <- [("plus", Add), ("sub", Sub), ("times", Mul)]
           ]
    signedPrimitives =
      [ (prefix <> "Int" <> width <> "#", (op, ty))
      | (width, ty) <- [("8", I8), ("16", I16), ("32", I32)],
        (prefix, op) <- [("plus", Add), ("sub", Sub), ("times", Mul)]
      ]

comparisonPrimitives :: [(Text, CompareOp)]
comparisonPrimitives =
  [ (prefix <> "Word" <> width <> "#", op)
  | width <- ["8", "16", "32"],
    (prefix, op) <- [("eq", Eq), ("ne", Ne), ("lt", LtU), ("le", LeU), ("gt", GtU), ("ge", GeU)]
  ]
    -- A sized integer keeps its sign in the full word. Thus a signed
    -- comparison of the full word gives the result of the narrow comparison.
    <> [ (prefix <> "Int" <> width <> "#", op)
       | width <- ["8", "16", "32"],
         (prefix, op) <- [("eq", Eq), ("ne", Ne), ("lt", LtS), ("le", LeS), ("gt", GtS), ("ge", GeS)]
       ]
    <> [ ("<#", LtS),
         ("==#", Eq),
         (">#", GtS),
         (">=#", GeS),
         ("<=#", LeS),
         ("/=#", Ne),
         ("eqWord#", Eq),
         ("neWord#", Ne),
         ("ltWord#", LtU),
         ("leWord#", LeU),
         ("gtWord#", GtU),
         ("geWord#", GeU),
         ("eqWord64#", Eq),
         ("neWord64#", Ne),
         ("ltWord64#", LtU),
         ("leWord64#", LeU),
         ("gtWord64#", GtU),
         ("geWord64#", GeU),
         ("eqInt64#", Eq),
         ("neInt64#", Ne),
         ("ltInt64#", LtS),
         ("leInt64#", LeS),
         ("gtInt64#", GtS),
         ("geInt64#", GeS),
         ("eqChar#", Eq),
         ("neChar#", Ne),
         ("ltChar#", LtU),
         ("leChar#", LeU),
         ("gtChar#", GtU),
         ("geChar#", GeU)
       ]

-- | Comparisons of two addresses. An address compares as an unsigned number.
-- The identity tests of the mutable heap objects belong here too: two
-- arrays or two references are the same exactly when they are one object,
-- so the test is a pointer comparison and needs no runtime call.
addressComparisonPrimitives :: [(Text, CompareOp)]
addressComparisonPrimitives =
  [ ("reallyUnsafePtrEquality#", Eq),
    ("sameMutableArray#", Eq),
    ("sameSmallMutableArray#", Eq),
    ("sameMutableByteArray#", Eq),
    ("sameMutVar#", Eq),
    ("sameTVar#", Eq),
    ("sameMVar#", Eq),
    ("eqStableName#", Eq),
    ("eqAddr#", Eq),
    ("neAddr#", Ne),
    ("ltAddr#", LtU),
    ("leAddr#", LeU),
    ("gtAddr#", GtU),
    ("geAddr#", GeU)
  ]

-- | The copies between two byte arrays, each with the memory helper of the
-- C runtime that does the copy. Only the non-overlapping copy can use a
-- copy that does not permit an overlap.
-- | The Cmm entities of @foreign import prim@ that are only a fence, with
-- the order of each fence.
fencePrimitives :: [(Text, MemoryOrder)]
fencePrimitives =
  [ ("hs_atomic_primops_store_load_barrier", SeqCst),
    ("hs_atomic_primops_load_load_barrier", Acquire),
    ("hs_atomic_primops_write_barrier", Release)
  ]

byteArrayCopyPrimitives :: [(Text, Text)]
byteArrayCopyPrimitives =
  [ ("copyByteArray#", "aihc_memory_move"),
    ("copyMutableByteArray#", "aihc_memory_move"),
    ("copyMutableByteArrayNonOverlapping#", "aihc_memory_copy")
  ]

-- | The limb kernels of Integer arithmetic, each with its runtime kernel
-- in aihc_limbs.c. Each primitive takes the destination array, the limb
-- index of the destination, the source array, the limb index of the source,
-- the limb count, and the multiplier limb. It gives the carry limb.
limbKernelPrimitives :: [(Text, Text)]
limbKernelPrimitives =
  [ ("aihcLimbsMul#", "aihc_limbs_mul_1"),
    ("aihcLimbsMulAdd#", "aihc_limbs_addmul_1")
  ]

-- | The copies from a byte array to an address.
byteArrayToAddrPrimitives :: [Text]
byteArrayToAddrPrimitives = ["copyByteArrayToAddr#", "copyMutableByteArrayToAddr#"]

-- | Reads of one field of a runtime object. Each entry gives the type of
-- the field and its byte offset.
objectFieldPrimitives :: [(Text, (Type, Integer))]
objectFieldPrimitives =
  [ ("sizeofArray#", (I64, arrayLengthOffset)),
    ("sizeofMutableArray#", (I64, arrayLengthOffset)),
    ("sizeofSmallArray#", (I64, arrayLengthOffset)),
    ("sizeofSmallMutableArray#", (I64, arrayLengthOffset)),
    ("getSizeofSmallMutableArray#", (I64, arrayLengthOffset)),
    ("sizeofByteArray#", (I64, byteArraySizeOffset)),
    ("sizeofMutableByteArray#", (I64, byteArraySizeOffset)),
    ("getSizeofMutableByteArray#", (I64, byteArraySizeOffset)),
    ("stableNameToInt#", (I64, stableNameHashOffset)),
    ("aihcThreadIdNumber#", (I64, threadIdOffset))
  ]

-- | Reads and writes of one element of a boxed array. The small-array
-- family shares the boxed-array representation.
arrayLoadPrimitives, arrayStorePrimitives :: [Text]
arrayLoadPrimitives = ["indexArray#", "readArray#", "indexSmallArray#", "readSmallArray#"]

arrayStorePrimitives = ["writeArray#", "writeSmallArray#"]

-- | The runtime calls that can be an escape, and the result each gives when
-- its promotion needs a collection. GC-GRIN puts a store safepoint before
-- each of them.
escapingRuntimeSentinels :: [(Text, Operand)]
escapingRuntimeSentinels =
  [ ("tryPutMVar#", OperandLiteral (LitInt 2)),
    ("makeStableName#", OperandLiteral LitNull),
    ("aihcWeakNew#", OperandLiteral LitNull),
    ("aihcWeakSetForeignFinalizers#", OperandLiteral (LitInt 2)),
    ("copyArray#", OperandLiteral (LitInt 1)),
    ("copyMutableArray#", OperandLiteral (LitInt 1)),
    ("copySmallArray#", OperandLiteral (LitInt 1)),
    ("copySmallMutableArray#", OperandLiteral (LitInt 1)),
    ("stmCommit#", OperandLiteral (LitInt 2))
  ]

-- | The compare and swap of one element of a boxed array.
arrayCasPrimitives :: [Text]
arrayCasPrimitives = ["casArray#", "casSmallArray#"]

-- | How a byte-array primitive names an element: by an index that counts
-- elements of the element width, or by a byte offset.
data ByteArrayIndexing = ElementIndex | ByteOffset
  deriving (Eq, Show)

-- | Each byte-array read gives its element width, index form, and extension.
byteArrayLoadPrimitives :: [(Text, (Type, ByteArrayIndexing, ConvertOp))]
byteArrayLoadPrimitives =
  [ ("indexWordArray#", (I64, ElementIndex, ZExt)),
    ("readWordArray#", (I64, ElementIndex, ZExt)),
    ("indexIntArray#", (I64, ElementIndex, SExt)),
    ("readIntArray#", (I64, ElementIndex, SExt)),
    ("indexInt8Array#", (I8, ElementIndex, SExt)),
    ("readInt8Array#", (I8, ElementIndex, SExt)),
    ("indexInt16Array#", (I16, ElementIndex, SExt)),
    ("readInt16Array#", (I16, ElementIndex, SExt)),
    ("indexInt32Array#", (I32, ElementIndex, SExt)),
    ("readInt32Array#", (I32, ElementIndex, SExt)),
    ("indexInt64Array#", (I64, ElementIndex, SExt)),
    ("readInt64Array#", (I64, ElementIndex, SExt)),
    ("indexWord8Array#", (I8, ElementIndex, ZExt)),
    ("readWord8Array#", (I8, ElementIndex, ZExt)),
    ("indexWord16Array#", (I16, ElementIndex, ZExt)),
    ("readWord16Array#", (I16, ElementIndex, ZExt)),
    ("indexWord32Array#", (I32, ElementIndex, ZExt)),
    ("readWord32Array#", (I32, ElementIndex, ZExt)),
    ("indexWord64Array#", (I64, ElementIndex, ZExt)),
    ("readWord64Array#", (I64, ElementIndex, ZExt)),
    ("indexCharArray#", (I8, ByteOffset, ZExt)),
    ("readCharArray#", (I8, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWord16#", (I16, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord16#", (I16, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWord32#", (I32, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord32#", (I32, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWord64#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsInt64#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord64#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsInt64#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsChar#", (I8, ByteOffset, ZExt)),
    ("readWord8ArrayAsChar#", (I8, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWideChar#", (I32, ByteOffset, ZExt)),
    ("readWord8ArrayAsWideChar#", (I32, ByteOffset, ZExt)),
    ("indexWord8ArrayAsInt#", (I64, ByteOffset, SExt)),
    ("readWord8ArrayAsInt#", (I64, ByteOffset, SExt)),
    ("indexWord8ArrayAsWord#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsInt16#", (I16, ByteOffset, SExt)),
    ("readWord8ArrayAsInt16#", (I16, ByteOffset, SExt)),
    ("indexWord8ArrayAsInt32#", (I32, ByteOffset, SExt)),
    ("readWord8ArrayAsInt32#", (I32, ByteOffset, SExt)),
    ("indexWord8ArrayAsFloat#", (I32, ByteOffset, ZExt)),
    ("readWord8ArrayAsFloat#", (I32, ByteOffset, ZExt)),
    ("indexWord8ArrayAsDouble#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsDouble#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsAddr#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsAddr#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsStablePtr#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsStablePtr#", (I64, ByteOffset, ZExt)),
    ("indexWideCharArray#", (I32, ElementIndex, ZExt)),
    ("readWideCharArray#", (I32, ElementIndex, ZExt)),
    -- A Float# value travels as its bit pattern in the low 32 bits and a
    -- Double# value as its 64-bit pattern, as for the address reads.
    ("indexFloatArray#", (I32, ElementIndex, ZExt)),
    ("readFloatArray#", (I32, ElementIndex, ZExt)),
    ("indexDoubleArray#", (I64, ElementIndex, ZExt)),
    ("readDoubleArray#", (I64, ElementIndex, ZExt)),
    ("indexAddrArray#", (I64, ElementIndex, ZExt)),
    ("readAddrArray#", (I64, ElementIndex, ZExt)),
    ("indexStablePtrArray#", (I64, ElementIndex, ZExt)),
    ("readStablePtrArray#", (I64, ElementIndex, ZExt))
  ]

-- | Writes of one element of a byte array, with the widths and indexing of
-- 'byteArrayLoadPrimitives'.
byteArrayStorePrimitives :: [(Text, (Type, ByteArrayIndexing))]
byteArrayStorePrimitives =
  [ ("writeWordArray#", (I64, ElementIndex)),
    ("writeIntArray#", (I64, ElementIndex)),
    ("writeInt8Array#", (I8, ElementIndex)),
    ("writeInt16Array#", (I16, ElementIndex)),
    ("writeInt32Array#", (I32, ElementIndex)),
    ("writeInt64Array#", (I64, ElementIndex)),
    ("writeWord8Array#", (I8, ElementIndex)),
    ("writeWord16Array#", (I16, ElementIndex)),
    ("writeWord32Array#", (I32, ElementIndex)),
    ("writeWord64Array#", (I64, ElementIndex)),
    ("writeCharArray#", (I8, ByteOffset)),
    ("writeWord8ArrayAsWord16#", (I16, ByteOffset)),
    ("writeWord8ArrayAsWord32#", (I32, ByteOffset)),
    ("writeWord8ArrayAsWord64#", (I64, ByteOffset)),
    ("writeWord8ArrayAsInt64#", (I64, ByteOffset)),
    ("writeWord8ArrayAsChar#", (I8, ByteOffset)),
    ("writeWord8ArrayAsWideChar#", (I32, ByteOffset)),
    ("writeWord8ArrayAsInt#", (I64, ByteOffset)),
    ("writeWord8ArrayAsWord#", (I64, ByteOffset)),
    ("writeWord8ArrayAsInt16#", (I16, ByteOffset)),
    ("writeWord8ArrayAsInt32#", (I32, ByteOffset)),
    ("writeWord8ArrayAsFloat#", (I32, ByteOffset)),
    ("writeWord8ArrayAsDouble#", (I64, ByteOffset)),
    ("writeWord8ArrayAsAddr#", (I64, ByteOffset)),
    ("writeWord8ArrayAsStablePtr#", (I64, ByteOffset)),
    ("writeWideCharArray#", (I32, ElementIndex)),
    ("writeFloatArray#", (I32, ElementIndex)),
    ("writeDoubleArray#", (I64, ElementIndex)),
    ("writeAddrArray#", (I64, ElementIndex)),
    ("writeStablePtrArray#", (I64, ElementIndex))
  ]

-- | Reads of memory at an address. Each entry gives the width of the value,
-- the size of one index step in bytes, and how the value widens to a word:
-- a signed element sign-extends, every other element zero-extends.
addressLoadPrimitives :: [(Text, (Type, Integer, ConvertOp))]
addressLoadPrimitives =
  [ ("indexWord8OffAddr#", (I8, 1, ZExt)),
    ("readWord8OffAddr#", (I8, 1, ZExt)),
    ("indexWord16OffAddr#", (I16, 2, ZExt)),
    ("readWord16OffAddr#", (I16, 2, ZExt)),
    ("indexWord32OffAddr#", (I32, 4, ZExt)),
    ("readWord32OffAddr#", (I32, 4, ZExt)),
    ("indexWord64OffAddr#", (I64, 8, ZExt)),
    ("readWord64OffAddr#", (I64, 8, ZExt)),
    ("indexWord8OffAddrAsWord16#", (I16, 1, ZExt)),
    ("readWord8OffAddrAsWord16#", (I16, 1, ZExt)),
    ("indexWord8OffAddrAsWord32#", (I32, 1, ZExt)),
    ("readWord8OffAddrAsWord32#", (I32, 1, ZExt)),
    ("indexWord8OffAddrAsWord64#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsInt64#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsWord64#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsInt64#", (I64, 1, ZExt)),
    -- A Float# value travels as its bit pattern in the low 32 bits and a
    -- Double# value as its 64-bit pattern, thus the float accessors reuse
    -- the word accessors of the same width.
    ("indexWord8OffAddrAsFloat#", (I32, 1, ZExt)),
    ("readWord8OffAddrAsFloat#", (I32, 1, ZExt)),
    ("indexWord8OffAddrAsDouble#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsDouble#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsChar#", (I8, 1, ZExt)),
    ("readWord8OffAddrAsChar#", (I8, 1, ZExt)),
    ("indexWord8OffAddrAsWideChar#", (I32, 1, ZExt)),
    ("readWord8OffAddrAsWideChar#", (I32, 1, ZExt)),
    ("indexWord8OffAddrAsInt#", (I64, 1, SExt)),
    ("readWord8OffAddrAsInt#", (I64, 1, SExt)),
    ("indexWord8OffAddrAsWord#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsWord#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsInt16#", (I16, 1, SExt)),
    ("readWord8OffAddrAsInt16#", (I16, 1, SExt)),
    ("indexWord8OffAddrAsInt32#", (I32, 1, SExt)),
    ("readWord8OffAddrAsInt32#", (I32, 1, SExt)),
    ("indexWord8OffAddrAsAddr#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsAddr#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsStablePtr#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsStablePtr#", (I64, 1, ZExt)),
    ("indexFloatOffAddr#", (I32, 4, ZExt)),
    ("readFloatOffAddr#", (I32, 4, ZExt)),
    ("indexDoubleOffAddr#", (I64, 8, ZExt)),
    ("readDoubleOffAddr#", (I64, 8, ZExt)),
    ("indexWordOffAddr#", (I64, 8, ZExt)),
    ("readWordOffAddr#", (I64, 8, ZExt)),
    ("indexIntOffAddr#", (I64, 8, ZExt)),
    ("readIntOffAddr#", (I64, 8, ZExt)),
    ("indexInt64OffAddr#", (I64, 8, ZExt)),
    ("readInt64OffAddr#", (I64, 8, ZExt)),
    ("indexAddrOffAddr#", (I64, 8, ZExt)),
    ("readAddrOffAddr#", (I64, 8, ZExt)),
    ("indexStablePtrOffAddr#", (I64, 8, ZExt)),
    ("readStablePtrOffAddr#", (I64, 8, ZExt)),
    ("indexWideCharOffAddr#", (I32, 4, ZExt)),
    ("readWideCharOffAddr#", (I32, 4, ZExt)),
    ("indexInt8OffAddr#", (I8, 1, SExt)),
    ("readInt8OffAddr#", (I8, 1, SExt)),
    ("indexInt16OffAddr#", (I16, 2, SExt)),
    ("readInt16OffAddr#", (I16, 2, SExt)),
    ("indexInt32OffAddr#", (I32, 4, SExt)),
    ("readInt32OffAddr#", (I32, 4, SExt))
  ]

-- | Writes of memory at an address, with the same widths and index steps as
-- the reads.
addressStorePrimitives :: [(Text, (Type, Integer))]
addressStorePrimitives =
  [ ("writeWord8OffAddr#", (I8, 1)),
    ("writeWord16OffAddr#", (I16, 2)),
    ("writeWord32OffAddr#", (I32, 4)),
    ("writeWord64OffAddr#", (I64, 8)),
    ("writeWord8OffAddrAsWord16#", (I16, 1)),
    ("writeWord8OffAddrAsWord32#", (I32, 1)),
    ("writeWord8OffAddrAsWord64#", (I64, 1)),
    ("writeWord8OffAddrAsInt64#", (I64, 1)),
    ("writeWord8OffAddrAsFloat#", (I32, 1)),
    ("writeWord8OffAddrAsDouble#", (I64, 1)),
    ("writeWord8OffAddrAsChar#", (I8, 1)),
    ("writeWord8OffAddrAsWideChar#", (I32, 1)),
    ("writeWord8OffAddrAsInt#", (I64, 1)),
    ("writeWord8OffAddrAsWord#", (I64, 1)),
    ("writeWord8OffAddrAsInt16#", (I16, 1)),
    ("writeWord8OffAddrAsInt32#", (I32, 1)),
    ("writeWord8OffAddrAsAddr#", (I64, 1)),
    ("writeWord8OffAddrAsStablePtr#", (I64, 1)),
    ("writeInt8OffAddr#", (I8, 1)),
    ("writeInt16OffAddr#", (I16, 2)),
    ("writeInt32OffAddr#", (I32, 4)),
    ("writeInt64OffAddr#", (I64, 8)),
    ("writeIntOffAddr#", (I64, 8)),
    ("writeWordOffAddr#", (I64, 8)),
    ("writeAddrOffAddr#", (I64, 8)),
    ("writeStablePtrOffAddr#", (I64, 8)),
    ("writeFloatOffAddr#", (I32, 4)),
    ("writeDoubleOffAddr#", (I64, 8)),
    ("writeWideCharOffAddr#", (I32, 4))
  ]

-- | Conversions to a narrow integer. The result keeps the width of a word.
-- A word narrows without a sign and an integer keeps its sign. A sign cast
-- between a narrow word and a narrow integer is also a narrow conversion.
narrowPrimitives :: [(Text, (Type, ConvertOp))]
narrowPrimitives =
  [ ("wordToWord8#", (I8, ZExt)),
    ("wordToWord16#", (I16, ZExt)),
    ("wordToWord32#", (I32, ZExt)),
    ("intToInt8#", (I8, SExt)),
    ("intToInt16#", (I16, SExt)),
    ("intToInt32#", (I32, SExt)),
    ("word8ToInt8#", (I8, SExt)),
    ("word16ToInt16#", (I16, SExt)),
    ("word32ToInt32#", (I32, SExt)),
    ("int8ToWord8#", (I8, ZExt)),
    ("int16ToWord16#", (I16, ZExt)),
    ("int32ToWord32#", (I32, ZExt))
  ]

-- | Byte swaps. The value moves left by the given number of bits first, thus
-- one 64-bit swap gives the result of every width.
-- | The bit counts of a @Word#@. Lir has one operation for each, so no
-- target calls the runtime for them.
bitCountPrimitives :: [(Text, UnaryOp)]
bitCountPrimitives =
  [ ("clz#", Clz),
    ("ctz#", Ctz),
    ("popCnt#", Popcount),
    ("clz64#", Clz),
    ("ctz64#", Ctz),
    ("popCnt64#", Popcount)
  ]

-- | The bit counts of the low bits of a @Word#@, with the width in bits.
narrowBitCountPrimitives :: [(Text, (UnaryOp, Integer))]
narrowBitCountPrimitives =
  [ (name <> width <> "#", (op, bits))
  | (width, bits) <- [("8", 8), ("16", 16), ("32", 32)],
    (name, op) <- [("clz", Clz), ("ctz", Ctz), ("popCnt", Popcount)]
  ]

byteSwapPrimitives :: [(Text, Integer)]
byteSwapPrimitives =
  [ ("byteSwap16#", 48),
    ("byteSwap32#", 32),
    ("byteSwap64#", 0),
    ("byteSwap#", 0)
  ]

floatBinaryPrimitives :: [(Text, (FloatBinaryOp, Type))]
floatBinaryPrimitives =
  [ ("plusFloat#", (FAdd, F32)),
    ("minusFloat#", (FSub, F32)),
    ("timesFloat#", (FMul, F32)),
    ("+##", (FAdd, F64)),
    ("-##", (FSub, F64)),
    ("*##", (FMul, F64)),
    ("divideFloat#", (FDiv, F32)),
    ("/##", (FDiv, F64))
  ]

-- | The fused multiply-add primitives: the type, whether the product is
-- negated, and whether the addend is negated. A negation is exact, thus
-- each primitive is one rounding of the exact result, as in GHC.
floatMulAddPrimitives :: [(Text, (Type, Bool, Bool))]
floatMulAddPrimitives =
  [ ("fmaddFloat#", (F32, False, False)),
    ("fmsubFloat#", (F32, False, True)),
    ("fnmaddFloat#", (F32, True, False)),
    ("fnmsubFloat#", (F32, True, True)),
    ("fmaddDouble#", (F64, False, False)),
    ("fmsubDouble#", (F64, False, True)),
    ("fnmaddDouble#", (F64, True, False)),
    ("fnmsubDouble#", (F64, True, True))
  ]

floatUnaryPrimitives :: [(Text, (FloatUnaryOp, Type))]
floatUnaryPrimitives =
  [ ("negateFloat#", (FNeg, F32)),
    ("fabsFloat#", (FAbs, F32)),
    ("negateDouble#", (FNeg, F64)),
    ("fabsDouble#", (FAbs, F64)),
    ("sqrtFloat#", (FSqrt, F32)),
    ("sqrtDouble#", (FSqrt, F64))
  ]

floatComparisonPrimitives :: [(Text, (CompareOp, Type))]
floatComparisonPrimitives =
  [ ("gtFloat#", (FGt, F32)),
    ("geFloat#", (FGe, F32)),
    ("ltFloat#", (FLt, F32)),
    ("leFloat#", (FLe, F32)),
    ("eqFloat#", (Eq, F32)),
    ("neFloat#", (Ne, F32)),
    (">##", (FGt, F64)),
    (">=##", (FGe, F64)),
    ("<##", (FLt, F64)),
    ("<=##", (FLe, F64)),
    ("==##", (Eq, F64)),
    ("/=##", (Ne, F64))
  ]

intToFloatPrimitives :: [(Text, Type)]
intToFloatPrimitives =
  [ ("int2Float#", F32),
    ("int2Double#", F64)
  ]

-- | Conversions of a float to an integer. GHC gives no result outside the
-- range of an integer. Lir has no undefined behavior, thus the conversion
-- traps there.
floatToIntPrimitives :: [(Text, Type)]
floatToIntPrimitives =
  [ ("float2Int#", F32),
    ("double2Int#", F64)
  ]

-- | The info table that each freeze or thaw of a byte array stores.
byteArrayFreezePrimitives :: [(Text, Text)]
byteArrayFreezePrimitives =
  [ ("unsafeFreezeByteArray#", "aihc_frozen_byte_array_info"),
    ("unsafeThawByteArray#", "aihc_byte_array_info")
  ]

boxedArrayFreezePrimitives :: [(Text, Text)]
boxedArrayFreezePrimitives =
  [ ("unsafeFreezeArray#", "aihc_frozen_array_info"),
    ("unsafeFreezeSmallArray#", "aihc_frozen_array_info"),
    ("unsafeThawArray#", "aihc_array_info"),
    ("unsafeThawSmallArray#", "aihc_array_info")
  ]

identityPrimitives :: [Text]
identityPrimitives =
  [ "anyToAddr#",
    "addrToAny#",
    "int2Word#",
    "word2Int#",
    "word8ToWord#",
    "word32ToWord#",
    "word64ToWord#",
    "wordToWord64#",
    "word64ToInt64#",
    "int64ToWord64#",
    "word16ToWord#",
    "ord#",
    "chr#",
    "castFloatToWord32#",
    "castWord32ToFloat#",
    "castDoubleToWord64#",
    "castWord64ToDouble#",
    "int8ToInt#",
    "int16ToInt#",
    "int32ToInt#",
    "intToInt64#",
    "int64ToInt#"
  ]
