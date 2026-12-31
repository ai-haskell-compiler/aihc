{-# LANGUAGE OverloadedStrings #-}

-- | The lowering of primitive calls.
module Aihc.Lir.Lower.Primitive
  ( bindVars,
    compilePrimitive,
    inlineAllocationWords,
  )
where

import Aihc.Grin.Primitive (uncheckedByteArrayPrimitive, uncheckedByteArrayWords)
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerError (..), ModuleSettings (..))
import Aihc.Lir.Lower.Layout (arrayElementsOffset, arrayLengthOffset, byteArrayPayloadOffset, byteArraySizeOffset, headerPointerTag, mutVarContentsOffset, mvarFullOffset, repType, slotAddress, typeWidth)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.PrimitiveTable (ByteArrayIndexing (..), addressComparisonPrimitives, addressLoadPrimitives, addressStorePrimitives, arrayCasPrimitives, arrayLoadPrimitives, arrayStorePrimitives, binaryPrimitives, bitCountPrimitives, boxedArrayFreezePrimitives, byteArrayCopyPrimitives, byteArrayFreezePrimitives, byteArrayLoadPrimitives, byteArrayStorePrimitives, byteArrayToAddrPrimitives, byteSwapMask, byteSwapPrimitives, comparisonPrimitives, escapingRuntimeSentinels, fencePrimitives, floatBinaryPrimitives, floatComparisonPrimitives, floatMulAddPrimitives, floatToIntPrimitives, floatUnaryPrimitives, identityPrimitives, intToFloatPrimitives, keepsWidth, limbKernelPrimitives, narrowBinaryPrimitives, narrowBitCountPrimitives, narrowNotPrimitives, narrowPrimitives, objectFieldPrimitives)
import Aihc.Lir.Lower.Monad (FunctionCtx (..), Helper (..), LowerM, Typed (..), ValueEnv, beginBlock, beginColdBlock, coerce, coerceTo, emit, emitValue, envSettings, failWith, fresh, freshLabel, materialize, pointerTagsM, pointerValue, requireExternData, terminate)
import Aihc.Lir.Lower.Helper (requireHelper)
import Aihc.Lir.Lower.Object (callRuntime, callSynced, currentCapability, eraWords, heapAddress, loadConstructorIndex, loadPointerTag, loadSlot, pointerAddress, storePauseTop, storeSlot)
import Aihc.Lir.Lower.Instrument (countCoverageTick)
import Aihc.Lir.Lower.Allocate (bumpAllocate, emitBarrier, escapeCollectWhen)
import Aihc.Lir.Lower.Foreign (compileRuntimeCall)
import Aihc.Lir.Syntax
import Aihc.Native (NativeRuntimeCall (..), nativeRuntimePrimitiveCall)
import Control.Monad (foldM, forM, forM_, when)
import Data.Bits (countTrailingZeros, popCount)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Word (Word64)

-- | The write barrier before a pointer store into an existing object.
-- A store into the local nursery needs no runtime call.
-- Its aligned base and size come from the capability of the stack chunk.
-- The call allocates nothing and reads no context, so it needs no sync.
-- | The write barrier of a store into an object. The cold call also takes
-- the value that the site stores, so the runtime can count an escape.
emitWriteBarrier :: FunctionCtx -> Operand -> Operand -> LowerM Operand
emitWriteBarrier ctx object = emitBarrier ctx object Nothing

-- | The write barrier of a store into a boxed array. The cold call takes
-- the index of the element: a large array keeps a card for each run of
-- elements, and the runtime marks the card of the store.
emitWriteBarrierAt :: FunctionCtx -> Operand -> Operand -> Operand -> LowerM Operand
emitWriteBarrierAt ctx object index = emitBarrier ctx object (Just index)

-- | The order of two byte ranges of one length, as minus one, zero, or one,
-- with the sign of @memcmp@. The loop compares eight bytes at a time while
-- eight or more remain, so it never reads past either range, and then one
-- byte at a time. At the first word that differs, the lowest set bit of the
-- difference gives the first byte that differs, because the loads are
-- little endian.
compareBytesInline :: Operand -> Operand -> Operand -> LowerM Operand
compareBytesInline left right count = do
  wordLoop <- freshLabel "compare_words"
  wordBody <- freshLabel "compare_word"
  wordNext <- freshLabel "compare_word_next"
  wordDiff <- freshLabel "compare_word_diff"
  byteLoop <- freshLabel "compare_bytes"
  byteBody <- freshLabel "compare_byte"
  byteNext <- freshLabel "compare_byte_next"
  byteDiff <- freshLabel "compare_byte_diff"
  done <- freshLabel "compare_done"
  let int value = OperandLiteral (LitInt value)
      at base index = do
        address <- emitValue "address" Ptr (PtrAdd base index)
        pure (byteAddress (typedOperand address) 0)
  terminate (Jump (Target wordLoop [int 0]))
  wordIndex <- fresh "index"
  beginBlock wordLoop [(wordIndex, I64)]
  remaining <- emitValue "remaining" I64 (Binary Sub I64 count (OperandVar wordIndex))
  wide <- emitValue "wide" I1 (Compare GeU I64 (typedOperand remaining) (int 8))
  terminate (Branch (typedOperand wide) (Target wordBody []) (Target byteLoop [OperandVar wordIndex]))
  beginBlock wordBody []
  leftAddress <- at left (OperandVar wordIndex)
  rightAddress <- at right (OperandVar wordIndex)
  leftWord <- emitValue "left_word" I64 (Load I64 leftAddress (byteAlignment 1))
  rightWord <- emitValue "right_word" I64 (Load I64 rightAddress (byteAlignment 1))
  sameWord <- emitValue "same_word" I1 (Compare Eq I64 (typedOperand leftWord) (typedOperand rightWord))
  terminate (Branch (typedOperand sameWord) (Target wordNext []) (Target wordDiff []))
  beginBlock wordNext []
  nextWord <- emitValue "index" I64 (Binary Add I64 (OperandVar wordIndex) (int 8))
  terminate (Jump (Target wordLoop [typedOperand nextWord]))
  beginBlock wordDiff []
  difference <- emitValue "difference" I64 (Binary Xor I64 (typedOperand leftWord) (typedOperand rightWord))
  lowest <- emitValue "lowest" I64 (Unary Ctz I64 (typedOperand difference))
  shift <- emitValue "shift" I64 (Binary And I64 (typedOperand lowest) (int (-8)))
  leftShifted <- emitValue "left_shifted" I64 (Binary ShrU I64 (typedOperand leftWord) (typedOperand shift))
  rightShifted <- emitValue "right_shifted" I64 (Binary ShrU I64 (typedOperand rightWord) (typedOperand shift))
  leftDiffByte <- emitValue "left_byte" I64 (Binary And I64 (typedOperand leftShifted) (int 255))
  rightDiffByte <- emitValue "right_byte" I64 (Binary And I64 (typedOperand rightShifted) (int 255))
  wordLess <- emitValue "less" I1 (Compare LtU I64 (typedOperand leftDiffByte) (typedOperand rightDiffByte))
  wordOrder <- emitValue "order" I64 (Select I64 (typedOperand wordLess) (int (-1)) (int 1))
  terminate (Jump (Target done [typedOperand wordOrder]))
  byteIndex <- fresh "index"
  beginBlock byteLoop [(byteIndex, I64)]
  finished <- emitValue "finished" I1 (Compare Eq I64 (OperandVar byteIndex) count)
  terminate (Branch (typedOperand finished) (Target done [int 0]) (Target byteBody []))
  beginBlock byteBody []
  leftByteAddress <- at left (OperandVar byteIndex)
  rightByteAddress <- at right (OperandVar byteIndex)
  leftByte <- emitValue "left_byte" I8 (Load I8 leftByteAddress (byteAlignment 1))
  rightByte <- emitValue "right_byte" I8 (Load I8 rightByteAddress (byteAlignment 1))
  sameByte <- emitValue "same_byte" I1 (Compare Eq I8 (typedOperand leftByte) (typedOperand rightByte))
  terminate (Branch (typedOperand sameByte) (Target byteNext []) (Target byteDiff []))
  beginBlock byteNext []
  nextByte <- emitValue "index" I64 (Binary Add I64 (OperandVar byteIndex) (int 1))
  terminate (Jump (Target byteLoop [typedOperand nextByte]))
  beginBlock byteDiff []
  byteLess <- emitValue "less" I1 (Compare LtU I8 (typedOperand leftByte) (typedOperand rightByte))
  byteOrder <- emitValue "order" I64 (Select I64 (typedOperand byteLess) (int (-1)) (int 1))
  terminate (Jump (Target done [typedOperand byteOrder]))
  order <- fresh "order"
  beginBlock done [(order, I64)]
  pure (OperandVar order)

-- | The single result of one extern C call.
-- | The largest copy or fill of a byte array, in bytes, that runs as a
-- loop in place. A larger one calls the memory helper of the C runtime.
-- A C call makes every live value move to a preserved register or to the
-- stack, and the C library chooses its method at run time, so the loop is
-- faster for the small arrays of most programs, such as the 'STUArray' of
-- a regex-tdfa match.
smallByteArrayLimit :: Integer
smallByteArrayLimit = 128

-- | Copy the bytes of one byte array range to another. A small copy runs
-- as a loop of words and then a loop of bytes. A move whose destination is
-- after its source can overlap it, so it calls the helper, which copies
-- such a range from its end.
smallByteArrayCopy :: Bool -> Text -> Operand -> Operand -> Operand -> LowerM ()
smallByteArrayCopy overlaps helper to from bytes = do
  directionLabel <- freshLabel "copy_direction"
  callLabel <- freshLabel "copy_call"
  wordLabel <- freshLabel "copy_word"
  wordBodyLabel <- freshLabel "copy_word_body"
  byteLabel <- freshLabel "copy_byte"
  byteBodyLabel <- freshLabel "copy_byte_body"
  doneLabel <- freshLabel "copy_done"
  small <- emitValue "copy_small" I1 (Compare LeU I64 bytes (OperandLiteral (LitInt smallByteArrayLimit)))
  terminate (Branch (typedOperand small) (Target directionLabel []) (Target callLabel []))
  beginBlock directionLabel []
  if overlaps
    then do
      toWord <- emitValue "copy_to" I64 (PtrToInt to)
      fromWord <- emitValue "copy_from" I64 (PtrToInt from)
      forward <- emitValue "copy_forward" I1 (Compare LeU I64 (typedOperand toWord) (typedOperand fromWord))
      terminate (Branch (typedOperand forward) (Target wordLabel [zero]) (Target callLabel []))
    else terminate (Jump (Target wordLabel [zero]))
  beginColdBlock callLabel []
  _ <- callRuntime helper [Ptr, Ptr, I64] [] [to, from, bytes]
  terminate (Jump (Target doneLabel []))
  index <- fresh "copy_index"
  beginBlock wordLabel [(index, I64)]
  next <- emitValue "copy_next" I64 (Binary Add I64 (OperandVar index) (OperandLiteral (LitInt 8)))
  fits <- emitValue "copy_fits" I1 (Compare LeU I64 (typedOperand next) bytes)
  terminate (Branch (typedOperand fits) (Target wordBodyLabel []) (Target byteLabel [OperandVar index]))
  beginBlock wordBodyLabel []
  wordFrom <- at from (OperandVar index)
  wordTo <- at to (OperandVar index)
  value <- emitValue "copy_value" I64 (Load I64 wordFrom (byteAlignment 1))
  emit [] (Store I64 (typedOperand value) wordTo (byteAlignment 1))
  terminate (Jump (Target wordLabel [typedOperand next]))
  byteIndex <- fresh "copy_byte_index"
  beginBlock byteLabel [(byteIndex, I64)]
  more <- emitValue "copy_more" I1 (Compare LtU I64 (OperandVar byteIndex) bytes)
  terminate (Branch (typedOperand more) (Target byteBodyLabel []) (Target doneLabel []))
  beginBlock byteBodyLabel []
  byteFrom <- at from (OperandVar byteIndex)
  byteTo <- at to (OperandVar byteIndex)
  byte <- emitValue "copy_byte" I8 (Load I8 byteFrom (byteAlignment 1))
  emit [] (Store I8 (typedOperand byte) byteTo (byteAlignment 1))
  nextByte <- emitValue "copy_next_byte" I64 (Binary Add I64 (OperandVar byteIndex) (OperandLiteral (LitInt 1)))
  terminate (Jump (Target byteLabel [typedOperand nextByte]))
  beginBlock doneLabel []
  where
    zero = OperandLiteral (LitInt 0)
    at base offset = do
      pointer <- emitValue "byte_address" Ptr (PtrAdd base offset)
      pure (Address (typedOperand pointer) 0 0 [] HeapRegion)

-- | Fill a byte array range with one byte. A small fill stores words of
-- the byte and then single bytes. See 'smallByteArrayCopy'.
smallByteArraySet :: Operand -> Operand -> Operand -> LowerM ()
smallByteArraySet to byte bytes = do
  loopLabel <- freshLabel "fill_loop"
  callLabel <- freshLabel "fill_call"
  wordLabel <- freshLabel "fill_word"
  wordBodyLabel <- freshLabel "fill_word_body"
  byteLabel <- freshLabel "fill_byte"
  byteBodyLabel <- freshLabel "fill_byte_body"
  doneLabel <- freshLabel "fill_done"
  small <- emitValue "fill_small" I1 (Compare LeU I64 bytes (OperandLiteral (LitInt smallByteArrayLimit)))
  terminate (Branch (typedOperand small) (Target loopLabel []) (Target callLabel []))
  beginColdBlock callLabel []
  _ <- callRuntime "aihc_memory_set" [Ptr, I64, I64] [] [to, byte, bytes]
  terminate (Jump (Target doneLabel []))
  beginBlock loopLabel []
  -- The word and the byte of a fixed fill value are literals.
  (repeated, narrow) <- case byte of
    OperandLiteral (LitInt value) ->
      let low = value `mod` 256
          wordFill = low * 0x0101010101010101
          signed bits wide = if wide >= 2 ^ (bits - 1 :: Int) then wide - 2 ^ bits else wide
       in pure (OperandLiteral (LitInt (signed 64 wordFill)), OperandLiteral (LitInt (signed 8 low)))
    _ -> do
      low <- emitValue "fill_low" I64 (Binary And I64 byte (OperandLiteral (LitInt 255)))
      wordFill <- emitValue "fill_pattern" I64 (Binary Mul I64 (typedOperand low) (OperandLiteral (LitInt 0x0101010101010101)))
      narrow <- emitValue "fill_narrow" I8 (Convert Trunc I64 (typedOperand low) I8)
      pure (typedOperand wordFill, typedOperand narrow)
  terminate (Jump (Target wordLabel [zero]))
  index <- fresh "fill_index"
  beginBlock wordLabel [(index, I64)]
  next <- emitValue "fill_next" I64 (Binary Add I64 (OperandVar index) (OperandLiteral (LitInt 8)))
  fits <- emitValue "fill_fits" I1 (Compare LeU I64 (typedOperand next) bytes)
  terminate (Branch (typedOperand fits) (Target wordBodyLabel []) (Target byteLabel [OperandVar index]))
  beginBlock wordBodyLabel []
  wordTo <- at to (OperandVar index)
  emit [] (Store I64 repeated wordTo (byteAlignment 1))
  terminate (Jump (Target wordLabel [typedOperand next]))
  byteIndex <- fresh "fill_byte_index"
  beginBlock byteLabel [(byteIndex, I64)]
  more <- emitValue "fill_more" I1 (Compare LtU I64 (OperandVar byteIndex) bytes)
  terminate (Branch (typedOperand more) (Target byteBodyLabel []) (Target doneLabel []))
  beginBlock byteBodyLabel []
  byteTo <- at to (OperandVar byteIndex)
  emit [] (Store I8 narrow byteTo (byteAlignment 1))
  nextByte <- emitValue "fill_next_byte" I64 (Binary Add I64 (OperandVar byteIndex) (OperandLiteral (LitInt 1)))
  terminate (Jump (Target byteLabel [typedOperand nextByte]))
  beginBlock doneLabel []
  where
    zero = OperandLiteral (LitInt 0)
    at base offset = do
      pointer <- emitValue "byte_address" Ptr (PtrAdd base offset)
      pure (Address (typedOperand pointer) 0 0 [] HeapRegion)

-- | Bind the result variables of a direct expression, converting each value
-- to the representation of its variable.
bindVars :: ValueEnv -> [GrinVar] -> [Typed] -> LowerM ValueEnv
bindVars env vars values
  | length vars /= length values = failWith (LowerUnsupportedExpression "direct expression result arity")
  | otherwise = do
      bound <- forM (zip vars values) $ \(var, value) -> do
        typed <- coerceTo (repType (grinVarRuntimeRep var)) value
        pure (var, typed)
      pure (Map.fromList bound `Map.union` env)

-- Primitives

compilePrimitive :: FunctionCtx -> ValueEnv -> [GrinVar] -> GrinRep -> Text -> [GrinValue] -> LowerM ValueEnv
compilePrimitive ctx env vars runtimeRep name arguments =
  case (name, arguments) of
    ("compactGetFirstBlock#", [owner]) ->
      compactBlockResult "aihc_compact_get_first_block" [owner]
    ("compactGetNextBlock#", [owner, previous]) ->
      compactBlockResult "aihc_compact_get_next_block" [owner, previous]
    ("compactFixupPointers#", [first, oldRoot]) -> do
      firstAddress <- pointerValue ctx env first
      oldAddress <- pointerValue ctx env oldRoot
      slot <- compactResultSlot
      capability <- currentCapability
      owner <- callSynced capability "aihc_compact_fixup_pointers" [Ptr, Ptr, Ptr, Ptr] [Ptr] [capability, firstAddress, oldAddress, slot]
      newAddress <- loadSlot AnyRegion "compact_root" Ptr slot 0
      bind [Typed owner Ptr, newAddress]
    -- A reservation before the call covers the array, so the array starts
    -- at the heap pointer. The header has the same two slots that
    -- aihc_byte_array_initialize writes: the info table and the size. The
    -- payload follows the header, and it stays uninitialized.
    (_, [GrinLitValue (GrinLitInt _ size)])
      | name == uncheckedByteArrayPrimitive -> do
          let words' = uncheckedByteArrayWords size
          array <- bumpAllocate (fromInteger words')
          let object = typedOperand array
              literal = OperandLiteral . LitInt
              info = Symbol "aihc_byte_array_info"
          requireExternData info
          storeSlot HeapRegion Ptr (OperandLiteral (LitSymbol info)) object 0
          storeSlot HeapRegion I64 (literal size) object byteArraySizeOffset
          bind [array]
    -- The charge of a movable byte array with the alignment of a word is
    -- two header slots and the payload, which has one byte or more. A small
    -- size needs no check, thus the code computes the charge itself. The
    -- runtime checks each other size, and it fails for a negative size,
    -- which is a large unsigned number here.
    ("aihcByteArrayWords#", [size, GrinLitValue (GrinLitInt _ 0), GrinLitValue (GrinLitInt _ 8)]) -> do
      bytes <- word size
      let literal = OperandLiteral . LitInt
      rounded <- emitValue "rounded" I64 (Binary Add I64 bytes (literal 23))
      slots <- emitValue "slots" I64 (Binary ShrU I64 (typedOperand rounded) (literal 3))
      empty <- emitValue "empty" I1 (Compare Eq I64 bytes (literal 0))
      charge <- emitValue "charge" I64 (Select I64 (typedOperand empty) (literal (uncheckedByteArrayWords 0)) (typedOperand slots))
      plain <- emitValue "plain" I1 (Compare LeU I64 bytes (literal (8 * inlineAllocationWords)))
      checked <- freshLabel "byte_array_checked"
      charged <- freshLabel "byte_array_charged"
      result <- fresh "words"
      terminate (Branch (typedOperand plain) (Target charged [typedOperand charge]) (Target checked []))
      beginColdBlock checked []
      checkedCharge <- callRuntime "aihc_byte_array_words" [I64, I64, I64] [I64] [bytes, literal 0, literal 8]
      terminate (Jump (Target charged [checkedCharge]))
      beginBlock charged [(result, I64)]
      bind [Typed (OperandVar result) I64]
    -- The header of a movable byte array is the info table and the size.
    -- The helper before the allocation has checked the size.
    ("aihcInitByteArray#", [memory, size, GrinLitValue (GrinLitInt _ 0), _]) -> do
      object <- pointerValue ctx env memory
      bytes <- word size
      let info = Symbol "aihc_byte_array_info"
      requireExternData info
      storeSlot HeapRegion Ptr (OperandLiteral (LitSymbol info)) object 0
      storeSlot HeapRegion I64 bytes object byteArraySizeOffset
      bind [Typed object Ptr]
    -- A shrink keeps the array where it is. A shrink to the current size
    -- changes nothing. For a smaller size, the words that the array gives
    -- up become zero, which a heap walk skips, and then a release store
    -- publishes the new size. The runtime reports a size above the current
    -- size. A negative size is a large unsigned number, thus the same
    -- compare finds it.
    ("shrinkMutableByteArray#", [array, size])
      | null vars -> do
          object <- pointerValue ctx env array
          bytes <- word size
          let literal = OperandLiteral . LitInt
              -- The bytes of the object: the header and the payload, which
              -- has one byte or more, up to the end of its last word.
              objectBytes base occupied = do
                empty <- emitValue (base <> "_empty") I1 (Compare Eq I64 occupied (literal 0))
                extra <- emitValue (base <> "_extra") I64 (Convert ZExt I1 (typedOperand empty) I64)
                payload <- emitValue (base <> "_payload") I64 (Binary Add I64 occupied (typedOperand extra))
                unrounded <- emitValue (base <> "_unrounded") I64 (Binary Add I64 (typedOperand payload) (literal 23))
                emitValue (base <> "_bytes") I64 (Binary And I64 (typedOperand unrounded) (literal (-8)))
          current <- emitValue "size" I64 (Load I64 (heapAddress object byteArraySizeOffset) (byteAlignment 8))
          same <- emitValue "same" I1 (Compare Eq I64 bytes (typedOperand current))
          smaller <- freshLabel "shrink_smaller"
          invalid <- freshLabel "shrink_invalid"
          valid <- freshLabel "shrink_valid"
          done <- freshLabel "shrink_done"
          terminate (Branch (typedOperand same) (Target done []) (Target smaller []))
          beginBlock smaller []
          grows <- emitValue "grows" I1 (Compare GtU I64 bytes (typedOperand current))
          terminate (Branch (typedOperand grows) (Target invalid []) (Target valid []))
          beginColdBlock invalid []
          _ <- callRuntime "aihc_byte_array_shrink" [Ptr, I64] [I64] [object, bytes]
          terminate (Trap "invalid byte array shrink")
          beginBlock valid []
          oldBytes <- objectBytes "old" (typedOperand current)
          newBytes <- objectBytes "new" bytes
          freed <- emitValue "freed" I64 (Binary Sub I64 (typedOperand oldBytes) (typedOperand newBytes))
          end <- emitValue "freed_start" Ptr (PtrAdd object (typedOperand newBytes))
          -- With 'moduleHeapEras', the era word follows the payload. It
          -- moves to the new end, and the old era word becomes zero, as in
          -- aihc_byte_array_shrink.
          eras <- eraWords
          if eras /= 0
            then do
              oldEnd <- emitValue "old_end" Ptr (PtrAdd object (typedOperand oldBytes))
              era <- loadSlot HeapRegion "era" I64 (typedOperand oldEnd) 0
              smallByteArraySet (typedOperand end) (literal 0) (typedOperand freed)
              storeSlot HeapRegion I64 (literal 0) (typedOperand oldEnd) 0
              storeSlot HeapRegion I64 (typedOperand era) (typedOperand end) 0
            else smallByteArraySet (typedOperand end) (literal 0) (typedOperand freed)
          emit [] (StoreAtomic Release I64 bytes (heapAddress object byteArraySizeOffset))
          terminate (Jump (Target done []))
          beginBlock done []
          pure env
    -- An arithmetic shift rounds down.
    ("divInt#", [left, GrinLitValue (GrinLitInt _ divisor)])
      | divisor > 0,
        divisor < 2 ^ (63 :: Int),
        popCount divisor == 1 -> do
          leftOperand <- word left
          result <- emitValue "result" I64 (Binary ShrS I64 leftOperand (OperandLiteral (LitInt (toInteger (countTrailingZeros (fromInteger divisor :: Word64))))))
          bind [result]
    -- For a positive divisor, @x `div` d@ is @s xor ((x xor s) `quot` d)@,
    -- where @s@ is 0, or -1 when @x@ is negative. The dividend @x xor s@ is
    -- not negative, so its quotient needs no correction.
    ("divInt#", [left, GrinLitValue (GrinLitInt _ divisor)])
      | divisor > 0,
        divisor < 2 ^ (63 :: Int) -> do
          leftOperand <- word left
          sign <- emitValue "sign" I64 (Binary ShrS I64 leftOperand (OperandLiteral (LitInt 63)))
          magnitude <- emitValue "magnitude" I64 (Binary Xor I64 leftOperand (typedOperand sign))
          quotient <- emitValue "quotient" I64 (Binary DivS I64 (typedOperand magnitude) (OperandLiteral (LitInt divisor)))
          result <- emitValue "result" I64 (Binary Xor I64 (typedOperand quotient) (typedOperand sign))
          bind [result]
    ("divInt#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      quotient <- emitValue "quotient" I64 (Binary DivS I64 leftOperand rightOperand)
      -- The multiplication is much faster than a second division
      -- instruction.
      multiple <- emitValue "multiple" I64 (Binary Mul I64 (typedOperand quotient) rightOperand)
      remainder <- emitValue "remainder" I64 (Binary Sub I64 leftOperand (typedOperand multiple))
      signs <- emitValue "signs" I64 (Binary Xor I64 leftOperand rightOperand)
      opposite <- emitValue "opposite" I1 (Compare LtS I64 (typedOperand signs) (OperandLiteral (LitInt 0)))
      nonzero <- emitValue "nonzero" I1 (Compare Ne I64 (typedOperand remainder) (OperandLiteral (LitInt 0)))
      adjust <- emitValue "adjust" I1 (Binary And I1 (typedOperand opposite) (typedOperand nonzero))
      rounded <- emitValue "rounded" I64 (Binary Sub I64 (typedOperand quotient) (OperandLiteral (LitInt 1)))
      result <- emitValue "result" I64 (Select I64 (typedOperand adjust) (typedOperand rounded) (typedOperand quotient))
      bind [result]
    (_, [left, right])
      | Just op <- lookup name binaryPrimitives -> do
          leftOperand <- word left
          rightOperand <- word right
          result <- emitValue "result" I64 (Binary op I64 leftOperand rightOperand)
          bind [result]
      | Just (op, ty, extend) <- lookup name narrowBinaryPrimitives -> do
          leftOperand <- word left
          rightOperand <- word right
          if keepsWidth op extend
            then do
              result <- emitValue "result" I64 (Binary op I64 leftOperand rightOperand)
              bind [result]
            else do
              wide <- emitValue "wide" I64 (Binary op I64 leftOperand rightOperand)
              narrow <- emitValue "narrow" ty (Convert Trunc I64 (typedOperand wide) ty)
              result <- emitValue "result" I64 (Convert extend ty (typedOperand narrow) I64)
              bind [result]
      | Just op <- lookup name comparisonPrimitives -> do
          leftOperand <- word left
          rightOperand <- word right
          flag <- emitValue "flag" I1 (Compare op I64 leftOperand rightOperand)
          result <- widen flag
          bind [result]
      | Just op <- lookup name addressComparisonPrimitives -> do
          leftOperand <- pointerValue ctx env left
          rightOperand <- pointerValue ctx env right
          flag <- emitValue "flag" I1 (Compare op Ptr leftOperand rightOperand)
          result <- widen flag
          bind [result]
      | Just (op, ty) <- lookup name floatBinaryPrimitives -> do
          leftOperand <- floatOperand ty left
          rightOperand <- floatOperand ty right
          result <- emitValue "result" ty (FloatBinary op ty leftOperand rightOperand)
          bits <- floatBits ty result
          bind [bits]
      | Just (op, ty) <- lookup name floatComparisonPrimitives -> do
          leftOperand <- floatOperand ty left
          rightOperand <- floatOperand ty right
          flag <- emitValue "flag" I1 (Compare op ty leftOperand rightOperand)
          result <- widen flag
          bind [result]
    ("compareByteArrays#", [left, leftOffset, right, rightOffset, count])
      | not checkPrimBounds -> do
          leftArray <- pointerValue ctx env left
          rightArray <- pointerValue ctx env right
          leftContents <- byteArrayPayload "left_contents" leftArray
          rightContents <- byteArrayPayload "right_contents" rightArray
          leftIndex <- word leftOffset
          rightIndex <- word rightOffset
          leftBytes <- emitValue "left_bytes" Ptr (PtrAdd (typedOperand leftContents) leftIndex)
          rightBytes <- emitValue "right_bytes" Ptr (PtrAdd (typedOperand rightContents) rightIndex)
          lengthOperand <- word count
          result <- compareBytesInline (typedOperand leftBytes) (typedOperand rightBytes) lengthOperand
          bind [Typed result I64]
    ("compareInt#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      less <- emitValue "less" I1 (Compare LtS I64 leftOperand rightOperand) >>= widen
      greater <- emitValue "greater" I1 (Compare GtS I64 leftOperand rightOperand) >>= widen
      result <- emitValue "result" I64 (Binary Sub I64 (typedOperand greater) (typedOperand less))
      bind [result]
    (_, [value])
      | Just mask <- lookup name narrowNotPrimitives -> do
          operand <- word value
          result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt mask)))
          bind [result]
    -- The argument is an evaluated value, so its info table is the one of
    -- its constructor, and the table holds the constructor index.
    (_, [value])
      | name `elem` ["dataToTagSmall#", "dataToTagLarge#"] -> do
          tags <- pointerTagsM
          pointer <- pointerValue ctx env value
          if tags && isJust (envEnumeration (ctxEnv ctx))
            then do
              -- The tag gives each index below six, and the info table
              -- each other index.
              largeLabel <- freshLabel "large_index"
              indexLabel <- freshLabel "index"
              tag <- loadPointerTag pointer
              small <- emitValue "small_index" I64 (Binary Sub I64 (typedOperand tag) (OperandLiteral (LitInt 1)))
              large <- emitValue "large" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt headerPointerTag)))
              terminate (Branch (typedOperand large) (Target largeLabel []) (Target indexLabel [typedOperand small]))
              beginBlock largeLabel []
              stored <- loadConstructorIndex (ctxEnv ctx) headerPointerTag pointer
              terminate (Jump (Target indexLabel [typedOperand stored]))
              index <- fresh "constructor_index"
              beginBlock indexLabel [(index, I64)]
              bind [Typed (OperandVar index) I64]
            else do
              object <- pointerAddress pointer
              index <- loadConstructorIndex (ctxEnv ctx) 0 object
              bind [index]
    -- The first argument is an evaluated value of a constructor with boxed
    -- fields only. The fields start after the header word.
    ("aihcDataField#", [value, position]) -> do
      object <- pointerValue ctx env value >>= pointerAddress
      offset <- word position >>= \index -> emitValue "field_offset" I64 (Binary Mul I64 index (OperandLiteral (LitInt 8)))
      slot <- emitValue "field_slot" Ptr (PtrAdd object (typedOperand offset))
      field <- loadSlot HeapRegion "field" I64 (typedOperand slot) 8
      bind [field]
    ("not#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt (-1))))
      bind [result]
    ("not64#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt (-1))))
      bind [result]
    ("notI#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt (-1))))
      bind [result]
    -- A bit reversal is a byte swap that continues down to single bits.
    (_, [value]) | name == "bitReverse#" || name == "bitReverse64#" -> do
      operand <- word value
      result <- foldM swapStage operand [32, 16, 8, 4, 2, 1]
      bind [Typed result I64]
    ("negateInt64#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Sub I64 (OperandLiteral (LitInt 0)) operand)
      bind [result]
    ("negateInt#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Sub I64 (OperandLiteral (LitInt 0)) operand)
      bind [result]
    ("addIntC#", [left, right]) -> signedCarry Add left right
    ("subIntC#", [left, right]) -> signedCarry Sub left right
    ("addWordC#", [left, right]) -> unsignedCarry AddCarry left right
    -- The carry comes first, as a word.
    ("plusWord2#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      low <- fresh "low"
      carry <- fresh "carry"
      emit [low, carry] (Wide AddCarry I64 leftOperand rightOperand)
      high <- widen (Typed (OperandVar carry) I1)
      bind [high, Typed (OperandVar low) I64]
    ("subWordC#", [left, right]) -> unsignedCarry SubBorrow left right
    ("timesWord2#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      low <- fresh "low"
      high <- fresh "high"
      emit [low, high] (Wide MulWideU I64 leftOperand rightOperand)
      bind [Typed (OperandVar high) I64, Typed (OperandVar low) I64]
    -- The high half is necessary when it is not the sign extension of the low
    -- half.
    ("timesInt2#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      low <- fresh "low"
      high <- fresh "high"
      emit [low, high] (Wide MulWideS I64 leftOperand rightOperand)
      sign <- emitValue "sign" I64 (Binary ShrS I64 (OperandVar low) (OperandLiteral (LitInt 63)))
      needed <- emitValue "needed" I1 (Compare Ne I64 (OperandVar high) (typedOperand sign))
      neededWord <- widen needed
      bind [neededWord, Typed (OperandVar high) I64, Typed (OperandVar low) I64]
    ("quotRemWord#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      quotient <- emitValue "quotient" I64 (Binary DivU I64 leftOperand rightOperand)
      remainder <- emitValue "remainder" I64 (Binary RemU I64 leftOperand rightOperand)
      bind [quotient, remainder]
    ("quotRemWord2#", [high, low, divisor]) -> do
      highOperand <- word high
      lowOperand <- word low
      divisorOperand <- word divisor
      quotient <- fresh "quotient"
      remainder <- fresh "remainder"
      emit [quotient, remainder] (QuotRemWide I64 highOperand lowOperand divisorOperand)
      bind [Typed (OperandVar quotient) I64, Typed (OperandVar remainder) I64]
    ("nullAddr#", []) -> bind [Typed (OperandLiteral LitNull) Ptr]
    ("realWorld#", [])
      | null vars && null (runtimeRepComponents runtimeRep) -> pure env
    ("plusAddr#", [address, offset]) -> do
      base <- pointerValue ctx env address
      delta <- word offset
      result <- emitValue "address" Ptr (PtrAdd base delta)
      bind [result]
    ("minusAddr#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      result <- emitValue "result" I64 (Binary Sub I64 leftOperand rightOperand)
      bind [result]
    ("remAddr#", [address, divisor]) -> do
      addressOperand <- word address
      divisorOperand <- word divisor
      result <- emitValue "result" I64 (Binary RemS I64 addressOperand divisorOperand)
      bind [result]
    ("addr2Int#", [address]) -> do
      operand <- word address
      bind [Typed operand I64]
    ("int2Addr#", [value]) -> do
      operand <- pointerValue ctx env value
      bind [Typed operand Ptr]
    -- The conversions between a lifted pointer, an unlifted pointer, and an
    -- address keep the bits. The collector does not trace an address.
    (_, [value])
      | name `elem` ["aihcUnliftedToLifted#", "aihcLiftedToUnlifted#", "aihcUnliftedToAddr#", "aihcLiftedToAddr#", "aihcAddrToUnlifted#", "aihcAddrToLifted#"] -> do
          operand <- pointerValue ctx env value
          bind [Typed operand Ptr]
    ("cstringLength#", [address]) -> do
      operand <- pointerValue ctx env address
      helper <- requireHelper HelperCStringLength
      result <- emitValue "length" I64 (Call helper [operand])
      bind [result]
    -- GRIN GC used this operand to preserve its lifetime.
    -- No runtime instruction is necessary.
    ("touch#", [_])
      | null vars -> pure env
    -- A tick box of program coverage. See "Aihc.Fc.Coverage".
    ("hpcTick#", [GrinLitValue (GrinLitAddr moduleName), GrinLitValue (GrinLitInt _ hash), GrinLitValue (GrinLitInt _ count), GrinLitValue (GrinLitInt _ index)])
      | index >= 0 && index < count -> do
          countCoverageTick moduleName hash count index
          bind [Typed (OperandLiteral (LitInt 0)) I64 | _ <- vars]
    ("float2Double#", [value]) -> do
      operand <- floatOperand F32 value
      result <- emitValue "result" F64 (Convert FpExt F32 operand F64)
      bits <- floatBits F64 result
      bind [bits]
    ("double2Float#", [value]) -> do
      operand <- floatOperand F64 value
      result <- emitValue "result" F32 (Convert FpTrunc F64 operand F32)
      bits <- floatBits F32 result
      bind [bits]
    -- As in GHC, the atomic addition is sequentially consistent, and the result
    -- is the old value.
    ("fetchAddWordAddr#", [address, value]) -> do
      target <- pointerValue ctx env address
      operand <- word value
      old <- emitValue "old" I64 (AtomicRmw AtomicAdd SeqCst I64 operand (byteAddress target 0))
      bind [old]
    (_, [address, index])
      | Just (ty, scale, extend) <- lookup name addressLoadPrimitives -> do
          target <- addressElement address index scale
          value <- emitValue "value" ty (Load ty (byteAddress target 0) (byteAlignment 1))
          result <- if ty == I64 then pure value else emitValue "value" I64 (Convert extend ty (typedOperand value) I64)
          bind [result]
    (_, [left, right, addend])
      | Just (ty, negateProduct, negateAddend) <- lookup name floatMulAddPrimitives -> do
          let negated True operand = typedOperand <$> emitValue "negated" ty (FloatUnary FNeg ty operand)
              negated False operand = pure operand
          leftOperand <- floatOperand ty left >>= negated negateProduct
          rightOperand <- floatOperand ty right
          addendOperand <- floatOperand ty addend >>= negated negateAddend
          result <- emitValue "result" ty (FloatMulAdd ty leftOperand rightOperand addendOperand)
          bits <- floatBits ty result
          bind [bits]
    (_, [address, index, value])
      | Just (ty, scale) <- lookup name addressStorePrimitives -> do
          target <- addressElement address index scale
          operand <- word value
          narrow <- if ty == I64 then pure operand else typedOperand <$> emitValue "narrow" ty (Convert Trunc I64 operand ty)
          emit [] (Store ty narrow (byteAddress target 0) (byteAlignment 1))
          bind []
    -- The freeze and the thaw of a byte array change only its info table.
    -- A promotion copies a frozen byte array and collects for a mutable one.
    -- A pinned array never moves, thus it keeps its one table.
    (_, [value])
      | Just table <- lookup name byteArrayFreezePrimitives -> do
          typed <- materialize ctx env value
          let object = typedOperand typed
          pinned <- byteArrayIsPinned AnyRegion object
          movable <- symbolWord (Symbol table)
          pinnedInfo <- symbolWord pinnedByteArrayInfo
          info <- emitValue "info" I64 (Select I64 (typedOperand pinned) (typedOperand pinnedInfo) (typedOperand movable))
          storeSlot AnyRegion I64 (typedOperand info) object 0
          bind [typed]
      | Just table <- lookup name boxedArrayFreezePrimitives -> do
          typed <- materialize ctx env value
          info <- symbolWord (Symbol table)
          storeSlot AnyRegion I64 (typedOperand info) (typedOperand typed) 0
          bind [typed]
      | name `elem` ["byteArrayContents#", "mutableByteArrayContents#"] -> do
          base <- pointerValue ctx env value
          contents <- byteArrayPayload "contents" base
          bind [contents]
      | name `elem` ["isByteArrayPinned#", "isMutableByteArrayPinned#"] -> do
          base <- pointerValue ctx env value
          pinned <- byteArrayIsPinned HeapRegion base
          result <- emitValue "pinned" I64 (Convert ZExt I1 (typedOperand pinned) I64)
          bind [result]
      | name `elem` identityPrimitives -> do
          typed <- materialize ctx env value
          bind [typed]
      | Just (ty, op) <- lookup name narrowPrimitives -> do
          operand <- word value
          narrow <- emitValue "narrow" ty (Convert Trunc I64 operand ty)
          result <- emitValue "result" I64 (Convert op ty (typedOperand narrow) I64)
          bind [result]
      | Just shift <- lookup name byteSwapPrimitives -> do
          operand <- word value
          result <- byteSwap shift operand
          bind [result]
      | Just op <- lookup name bitCountPrimitives -> do
          operand <- word value
          result <- emitValue "count" I64 (Unary op I64 operand)
          bind [result]
      | Just (op, bits) <- lookup name narrowBitCountPrimitives -> do
          operand <- word value
          -- The bits above the width must not count. A leading count sees
          -- them as zeros and removes them from the count. A trailing count
          -- stops at a set bit just above the width.
          prepared <-
            if op == Ctz
              then emitValue "bounded" I64 (Binary Or I64 operand (OperandLiteral (LitInt (2 ^ bits))))
              else emitValue "masked" I64 (Binary And I64 operand (OperandLiteral (LitInt (2 ^ bits - 1))))
          count <- emitValue "count" I64 (Unary op I64 (typedOperand prepared))
          result <-
            if op == Clz
              then emitValue "count" I64 (Binary Sub I64 (typedOperand count) (OperandLiteral (LitInt (64 - bits))))
              else pure count
          bind [result]
      | Just (op, ty) <- lookup name floatUnaryPrimitives -> do
          operand <- floatOperand ty value
          result <- emitValue "result" ty (FloatUnary op ty operand)
          bits <- floatBits ty result
          bind [bits]
      | Just ty <- lookup name intToFloatPrimitives -> do
          operand <- word value
          result <- emitValue "result" ty (Convert IToFS I64 operand ty)
          bits <- floatBits ty result
          bind [bits]
      | Just ty <- lookup name floatToIntPrimitives -> do
          operand <- floatOperand ty value
          result <- emitValue "result" I64 (Convert FToIS ty operand I64)
          bind [result]
    -- The runtime objects below keep the layouts that docs/lir.md fixes
    -- for the Lir runtime units, so their accessors are loads and stores
    -- rather than runtime calls. Every field is one eight-byte slot on
    -- every target.
    -- The contents of a reference can be stored by another capability.
    ("readMutVar#", [reference]) -> do
      base <- pointerValue ctx env reference
      value <- emitValue "field" I64 (LoadDependent I64 (heapAddress base mutVarContentsOffset))
      bind [value]
    (_, [object])
      | Just (ty, offset) <- lookup name objectFieldPrimitives -> do
          base <- pointerValue ctx env object
          value <- emitValue "field" ty (Load ty (heapAddress base offset) (byteAlignment 8))
          bind [value]
    ("writeMutVar#", [reference, value]) -> do
      base <- pointerValue ctx env reference
      operand <- word value >>= emitWriteBarrier ctx base
      emit [] (StoreAtomic Release I64 operand (heapAddress base mutVarContentsOffset))
      bind []
    -- casMutVar# gives a failure flag, one when the contents differed from
    -- the expected value, and the final contents.
    ("casMutVar#", [reference, expected, replacement]) -> do
      base <- pointerValue ctx env reference
      expectedOperand <- word expected
      replacementOperand <- word replacement >>= emitWriteBarrier ctx base
      current <- emitValue "current" I64 (CompareSwap SeqCst I64 expectedOperand replacementOperand (heapAddress base mutVarContentsOffset))
      matches <- emitValue "matches" I1 (Compare Eq I64 (typedOperand current) expectedOperand)
      final <- emitValue "final" I64 (Select I64 (typedOperand matches) replacementOperand (typedOperand current))
      unchanged <- emitValue "unchanged" I1 (Compare Ne I64 (typedOperand current) expectedOperand) >>= widen
      bind [unchanged, final]
    ("isEmptyMVar#", [mvar]) -> do
      full <- mvarFull mvar
      empty <- emitValue "empty" I1 (Compare Eq I64 (typedOperand full) (OperandLiteral (LitInt 0))) >>= widen
      bind [empty]
    -- tryReadMVar# and tryTakeMVar# each give a flag and the contents. The
    -- runtime call gives the contents, or null for an empty variable, so
    -- both come from one state of the variable while another capability
    -- can change it. The caller must not look at the null placeholder, but
    -- the collector may find it in a frame slot.
    (_, [mvar])
      | name `elem` ["tryReadMVar#", "tryTakeMVar#"],
        Just tryCall <- nativeRuntimePrimitiveCall name -> do
          contents <- compileRuntimeCall ctx env tryCall [mvar]
          flag <- emitValue "flag" I1 (Compare Ne I64 (typedOperand contents) (OperandLiteral (LitInt 0))) >>= widen
          bind [flag, contents]
    -- A memory barrier of the atomic-primops package is one fence. In GHC,
    -- each barrier is a Cmm function that the package supplies.
    (_, [])
      | Just order <- lookup name fencePrimitives -> do
          emit [] (Fence order)
          bind []
    -- The atomic primitives of an Int# element are sequentially consistent.
    ("atomicReadIntArray#", [array, index]) -> do
      address <- byteArrayElement array index I64 ElementIndex
      value <- emitValue "value" I64 (LoadAtomic SeqCst I64 (byteAddress address 0))
      bind [value]
    ("atomicWriteIntArray#", [array, index, value]) -> do
      address <- byteArrayElement array index I64 ElementIndex
      operand <- word value
      emit [] (StoreAtomic SeqCst I64 operand (byteAddress address 0))
      bind []
    (_, [array, index])
      | name `elem` arrayLoadPrimitives -> do
          slot <- arrayElement array index
          value <- emitValue "element" I64 (LoadDependent I64 (heapAddress slot arrayElementsOffset))
          bind [value]
      | Just (ty, indexing, extension) <- lookup name byteArrayLoadPrimitives -> do
          address <- byteArrayElement array index ty indexing
          value <- emitValue "value" ty (Load ty (byteAddress address 0) (byteAlignment 1))
          result <- if ty == I64 then pure value else emitValue "value" I64 (Convert extension ty (typedOperand value) I64)
          bind [result]
    (_, [array, index, value])
      | name `elem` arrayStorePrimitives -> do
          base <- pointerValue ctx env array
          indexOperand <- word index
          operand <- word value >>= emitWriteBarrierAt ctx base indexOperand
          slot <- arrayElement array index
          emit [] (StoreAtomic Release I64 operand (heapAddress slot arrayElementsOffset))
          bind []
      | Just (ty, indexing) <- lookup name byteArrayStorePrimitives -> do
          address <- byteArrayElement array index ty indexing
          operand <- word value
          narrow <- if ty == I64 then pure operand else typedOperand <$> emitValue "narrow" ty (Convert Trunc I64 operand ty)
          emit [] (Store ty narrow (byteAddress address 0) (byteAlignment 1))
          bind []
    -- casArray# and casSmallArray# give a failure flag and the final
    -- element, as casMutVar# does for the contents of a reference.
    (_, [array, index, expected, replacement])
      | name `elem` arrayCasPrimitives -> do
          base <- pointerValue ctx env array
          indexOperand <- word index
          expectedOperand <- word expected
          replacementOperand <- word replacement >>= emitWriteBarrierAt ctx base indexOperand
          slot <- arrayElement array index
          current <- emitValue "current" I64 (CompareSwap SeqCst I64 expectedOperand replacementOperand (heapAddress slot arrayElementsOffset))
          matches <- emitValue "matches" I1 (Compare Eq I64 (typedOperand current) expectedOperand)
          final <- emitValue "final" I64 (Select I64 (typedOperand matches) replacementOperand (typedOperand current))
          unchanged <- emitValue "unchanged" I1 (Compare Ne I64 (typedOperand current) expectedOperand) >>= widen
          bind [unchanged, final]
    -- The bulk byte-array operations are address arithmetic and one call of
    -- the memory helper of the C runtime. As in GHC, the ranges are
    -- unchecked unless the bounds checks are on.
    (_, [source, sourceOffset, destination, destinationOffset, count])
      | Just helper <- lookup name byteArrayCopyPrimitives -> do
          from <- byteArrayRange source sourceOffset count
          to <- byteArrayRange destination destinationOffset count
          bytes <- word count
          smallByteArrayCopy (helper == "aihc_memory_move") helper to from bytes
          bind []
    (_, [array, offset, address, count])
      | name `elem` byteArrayToAddrPrimitives -> do
          from <- byteArrayRange array offset count
          to <- pointerValue ctx env address
          bytes <- word count
          _ <- callRuntime "aihc_memory_copy" [Ptr, Ptr, I64] [] [to, from, bytes]
          bind []
    ("copyAddrToByteArray#", [address, array, offset, count]) -> do
      from <- pointerValue ctx env address
      to <- byteArrayRange array offset count
      bytes <- word count
      _ <- callRuntime "aihc_memory_copy" [Ptr, Ptr, I64] [] [to, from, bytes]
      bind []
    -- A limb kernel of Integer arithmetic is one call of the runtime
    -- kernel. The indices and the count are in limbs of eight bytes.
    (_, [destination, destinationIndex, source, sourceIndex, count, multiplier])
      | Just kernel <- lookup name limbKernelPrimitives -> do
          to <- limbRange destination destinationIndex count
          from <- limbRange source sourceIndex count
          limbs <- word count
          factor <- word multiplier
          carry <- callRuntime kernel [Ptr, Ptr, I64, I64] [I64] [to, from, limbs, factor]
          bind [Typed carry I64]
    -- The square of Integer arithmetic. The kernel writes the payload of
    -- the result array and reads the payload of the source array.
    ("aihcLimbsSquare#", [result, source, size]) -> do
      resultLimbs <- byteArrayPayloadOf result
      sourceLimbs <- byteArrayPayloadOf source
      sizeOperand <- word size
      _ <- callRuntime "aihc_limbs_square" [Ptr, Ptr, I64] [] [resultLimbs, sourceLimbs, sizeOperand]
      bind []
    -- The schoolbook division of Integer arithmetic. The kernel reads and
    -- writes the payloads of the arrays, and the arguments say which limbs.
    ("aihcLimbsDivide#", [quotient, dividend, top, divisor, divisorSize, inverse, wantQuotient]) -> do
      quotientLimbs <- byteArrayPayloadOf quotient
      dividendLimbs <- byteArrayPayloadOf dividend
      divisorLimbs <- byteArrayPayloadOf divisor
      operands <- mapM word [top, divisorSize, inverse, wantQuotient]
      case operands of
        [topOperand, sizeOperand, inverseOperand, flagOperand] -> do
          _ <- callRuntime "aihc_limbs_divide" [Ptr, Ptr, I64, Ptr, I64, I64, I64] [] [quotientLimbs, dividendLimbs, topOperand, divisorLimbs, sizeOperand, inverseOperand, flagOperand]
          bind []
        _ -> failWith (LowerUnsupportedExpression "aihcLimbsDivide# operands")
    ("setByteArray#", [array, offset, count, value]) -> do
      to <- byteArrayRange array offset count
      bytes <- word count
      byte <- word value
      smallByteArraySet to byte bytes
      bind []
    _
      | Just runtimeCall <- nativeRuntimePrimitiveCall name -> do
          let sentinel = lookup name escapingRuntimeSentinels
          forM_ sentinel $ \_ -> currentCapability >>= storePauseTop
          result <- compileRuntimeCall ctx env runtimeCall arguments
          -- A runtime call that can be an escape gives a sentinel when its
          -- promotion needs a collection, and it stored nothing then.
          forM_ sentinel $ \value -> do
            flag <- emitValue "runtime_escape" I1 (Compare Eq (typedType result) (typedOperand result) value)
            escapeCollectWhen ctx flag
          case nativeRuntimeCallResultCount runtimeCall of
            0 | null vars -> pure env
            1 -> bind [result]
            _ -> failWith (LowerUnsupportedExpression ("runtime primitive result arity " <> name))
      | otherwise -> failWith (LowerUnsupportedPrimitive name)
  where
    compactResultSlot = maybe (failWith (LowerUnsupportedExpression "compact primitive has no result slot")) pure (ctxCompactResult ctx)
    compactBlockResult symbol values = do
      addresses <- mapM (pointerValue ctx env) values
      slot <- compactResultSlot
      address <- callRuntime symbol (replicate (length addresses + 1) Ptr) [Ptr] (addresses <> [slot])
      used <- loadSlot AnyRegion "compact_used" I64 slot 0
      bind [Typed address Ptr, used]
    bind = bindVars env vars
    word value = materialize ctx env value >>= coerce I64
    widen (Typed flag _) = emitValue "wide" I64 (Convert ZExt I1 flag I64)
    -- Whether an MVar holds a value, as a word: its flag is one byte.
    mvarFull mvar = do
      base <- pointerValue ctx env mvar
      flag <- emitValue "full" I8 (LoadAtomic Acquire I8 (heapAddress base mvarFullOffset))
      emitValue "full" I64 (Convert ZExt I8 (typedOperand flag) I64)
    checkPrimBounds = moduleCheckPrimBounds (envSettings (ctxEnv ctx))
    -- Leave the current block for one whose entry means the bounds check
    -- passed. The other successor reports the failure and never returns.
    boundsCheck invalid failure message = do
      failed <- freshLabel "out_of_bounds"
      inside <- freshLabel "inside"
      terminate (Branch invalid (Target failed []) (Target inside []))
      beginColdBlock failed []
      _ <- callRuntime failure [] [] []
      terminate (Trap message)
      beginBlock inside []
    -- The slot of element @index@ of a boxed array. As in GHC, the index
    -- is unchecked unless the bounds checks are on; then a negative index
    -- is a huge unsigned one, thus one comparison rejects both it and an
    -- index at or beyond the length.
    arrayElement array index = do
      base <- pointerValue ctx env array
      offset <- word index
      when checkPrimBounds $ do
        count <- emitValue "count" I64 (Load I64 (heapAddress base arrayLengthOffset) (byteAlignment 8))
        invalid <- emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand count))
        boundsCheck (typedOperand invalid) "aihc_array_bounds_fail" "boxed-array index is out of bounds"
      scaled <- emitValue "offset" I64 (Binary Mul I64 offset (OperandLiteral (LitInt 8)))
      typedOperand <$> emitValue "slot" Ptr (PtrAdd base (typedOperand scaled))
    -- The address of an element of a byte array. An element index counts
    -- elements of the width of @ty@, so it scales by that width; a byte
    -- offset is used as it is. As in GHC, neither is checked unless the
    -- bounds checks are on; then an element index is in bounds below the
    -- size divided by the width, and a byte offset when the element it
    -- starts fits before the size. The contents are a separate allocation,
    -- so the address is read last.
    byteArrayElement array index ty indexing = do
      base <- pointerValue ctx env array
      offset <- word index
      let width = typeWidth ty
          literal = OperandLiteral . LitInt
      when checkPrimBounds $ do
        size <- emitValue "size" I64 (Load I64 (heapAddress base byteArraySizeOffset) (byteAlignment 8))
        invalid <-
          case indexing of
            ElementIndex
              | width == 1 -> emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand size))
              | otherwise -> do
                  limit <- emitValue "limit" I64 (Binary DivU I64 (typedOperand size) (literal width))
                  emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand limit))
            ByteOffset
              | width == 1 -> emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand size))
              | otherwise -> do
                  pastEnd <- emitValue "past_end" I1 (Compare GtU I64 offset (typedOperand size))
                  remaining <- emitValue "remaining" I64 (Binary Sub I64 (typedOperand size) offset)
                  tooLong <- emitValue "too_long" I1 (Compare GtU I64 (literal width) (typedOperand remaining))
                  emitValue "invalid" I1 (Binary Or I1 (typedOperand pastEnd) (typedOperand tooLong))
        boundsCheck (typedOperand invalid) "aihc_byte_array_bounds_fail" "byte array access is out of bounds"
      -- A literal element index gives a literal byte offset, so the address
      -- needs no multiplication at run time.
      byteOffset <-
        case offset of
          _
            | indexing == ByteOffset || width == 1 -> pure offset
          OperandLiteral (LitInt count) -> pure (literal (count * width))
          _ -> typedOperand <$> emitValue "offset" I64 (Binary Mul I64 offset (literal width))
      contents <- byteArrayPayload "contents" base
      typedOperand <$> emitValue "address" Ptr (PtrAdd (typedOperand contents) byteOffset)
    -- The address of the @count@ bytes at byte @offset@ of a byte array.
    -- With the bounds checks on, both values must be non-negative and the
    -- range must end at or before the size. A negative value is a huge
    -- unsigned one, thus the unsigned comparisons reject it too.
    byteArrayRange array offset count = do
      start <- word offset
      bytes <- word count
      byteArrayRange' array start bytes
    byteArrayRange' array start bytes = do
      base <- pointerValue ctx env array
      when checkPrimBounds $ do
        size <- emitValue "size" I64 (Load I64 (heapAddress base byteArraySizeOffset) (byteAlignment 8))
        pastEnd <- emitValue "past_end" I1 (Compare GtU I64 start (typedOperand size))
        remaining <- emitValue "remaining" I64 (Binary Sub I64 (typedOperand size) start)
        tooLong <- emitValue "too_long" I1 (Compare GtU I64 bytes (typedOperand remaining))
        invalid <- emitValue "invalid" I1 (Binary Or I1 (typedOperand pastEnd) (typedOperand tooLong))
        boundsCheck (typedOperand invalid) "aihc_byte_array_bounds_fail" "byte array access is out of bounds"
      contents <- byteArrayPayload "contents" base
      typedOperand <$> emitValue "address" Ptr (PtrAdd (typedOperand contents) start)
    -- The address of the payload of a byte array.
    byteArrayPayloadOf array = do
      base <- pointerValue ctx env array
      typedOperand <$> byteArrayPayload "contents" base
    -- The address of @count@ limbs at limb @index@ of a byte array.
    limbRange array index count = do
      start <- word index >>= scaleLimbs
      bytes <- word count >>= scaleLimbs
      byteArrayRange' array start bytes
    scaleLimbs operand = case operand of
      OperandLiteral (LitInt limbs) -> pure (OperandLiteral (LitInt (limbs * 8)))
      _ -> typedOperand <$> emitValue "bytes" I64 (Binary Mul I64 operand (OperandLiteral (LitInt 8)))
    -- The address of element @index@ of the given width. Every access uses
    -- alignment one, because the source can give an unaligned address.
    addressElement address index scale = do
      base <- pointerValue ctx env address
      offset <- word index
      scaled <-
        if scale == 1
          then pure offset
          else typedOperand <$> emitValue "offset" I64 (Binary Mul I64 offset (OperandLiteral (LitInt scale)))
      typedOperand <$> emitValue "address" Ptr (PtrAdd base scaled)
    -- A Float# value travels as its bit pattern in the low 32 bits and a
    -- Double# value as its 64-bit pattern.
    floatOperand ty value = do
      operand <- word value
      case ty of
        F32 -> do
          narrow <- emitValue "bits" I32 (Convert Trunc I64 operand I32)
          typedOperand <$> emitValue "float" F32 (Convert Bitcast I32 (typedOperand narrow) F32)
        _ -> typedOperand <$> emitValue "double" F64 (Convert Bitcast I64 operand F64)
    floatBits ty (Typed operand _) =
      case ty of
        F32 -> do
          bits <- emitValue "bits" I32 (Convert Bitcast F32 operand I32)
          emitValue "result" I64 (Convert ZExt I32 (typedOperand bits) I64)
        _ -> emitValue "result" I64 (Convert Bitcast F64 operand I64)
    -- A byte swap of a narrow value moves the value to the high bytes first,
    -- thus one 64-bit swap gives every width.
    byteSwap shift operand = do
      shifted <-
        if shift == 0
          then pure operand
          else typedOperand <$> emitValue "shifted" I64 (Binary Shl I64 operand (OperandLiteral (LitInt shift)))
      result <- foldM swapStage shifted [32, 16, 8]
      pure (Typed result I64)
    swapStage value stage = do
      let mask = OperandLiteral (LitInt (byteSwapMask stage))
      high <- emitValue "swapped" I64 (Binary ShrU I64 value (OperandLiteral (LitInt stage)))
      highPart <- emitValue "swapped" I64 (Binary And I64 (typedOperand high) mask)
      lowPart <- emitValue "swapped" I64 (Binary And I64 value mask)
      low <- emitValue "swapped" I64 (Binary Shl I64 (typedOperand lowPart) (OperandLiteral (LitInt stage)))
      typedOperand <$> emitValue "swapped" I64 (Binary Or I64 (typedOperand highPart) (typedOperand low))
    signedCarry op left right = do
      leftOperand <- word left
      rightOperand <- word right
      result <- emitValue "result" I64 (Binary op I64 leftOperand rightOperand)
      -- Signed overflow: the sign of the result differs from both operands
      -- for addition, and from the left operand and the negated right operand
      -- for subtraction.
      firstBits <- emitValue "bits" I64 (Binary Xor I64 (if op == Add then typedOperand result else leftOperand) (if op == Add then leftOperand else rightOperand))
      secondBits <- emitValue "bits" I64 (Binary Xor I64 (if op == Add then typedOperand result else leftOperand) (if op == Add then rightOperand else typedOperand result))
      overflow <- emitValue "overflow" I64 (Binary And I64 (typedOperand firstBits) (typedOperand secondBits))
      flag <- emitValue "flag" I64 (Binary ShrU I64 (typedOperand overflow) (OperandLiteral (LitInt 63)))
      bind [result, flag]
    unsignedCarry op left right = do
      leftOperand <- word left
      rightOperand <- word right
      result <- fresh "result"
      carry <- fresh "carry"
      emit [result, carry] (Wide op I64 leftOperand rightOperand)
      flag <- widen (Typed (OperandVar carry) I1)
      bind [Typed (OperandVar result) I64, flag]

-- | The largest object, in heap slots, that compiled code takes from the
-- nursery itself when the size is not fixed. It is far below the size of a
-- large object of the runtime, which gets regions of its own.
inlineAllocationWords :: Integer
inlineAllocationWords = 2048

-- | The payload of a byte array. It always follows the two header slots,
-- thus its address needs no load.
byteArrayPayload :: Text -> Operand -> LowerM Typed
byteArrayPayload base array = emitValue base Ptr (PtrAdd array (OperandLiteral (LitInt byteArrayPayloadOffset)))

-- | The info table of each pinned byte array. A movable byte array has one
-- of the two other tables, thus this table alone tells that an array is
-- pinned. A byte array header never has a tag.
pinnedByteArrayInfo :: Symbol
pinnedByteArrayInfo = Symbol "aihc_pinned_byte_array_info"

-- | Whether the byte array at an address has the pinned table.
byteArrayIsPinned :: Region -> Operand -> LowerM Typed
byteArrayIsPinned region object = do
  header <- emitValue "header" I64 (Load I64 (slotAddress region object 0) (byteAlignment 8))
  pinnedInfo <- symbolWord pinnedByteArrayInfo
  emitValue "is_pinned" I1 (Compare Eq I64 (typedOperand header) (typedOperand pinnedInfo))

-- | The address of a runtime data symbol as a word.
symbolWord :: Symbol -> LowerM Typed
symbolWord symbol = do
  requireExternData symbol
  emitValue "symbol" I64 (PtrToInt (OperandLiteral (LitSymbol symbol)))
