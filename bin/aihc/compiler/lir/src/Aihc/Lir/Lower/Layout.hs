{-# LANGUAGE OverloadedStrings #-}

-- | The layout of runtime objects, info tables and capabilities, and the
-- names of symbols.
module Aihc.Lir.Lower.Layout
  ( repType,
    ApplyShape,
    applyShapeName,
    functionSymbol,
    constructorInfoSymbol,
    globalSymbol,
    numberedName,
    slotAddress,
    capabilityExitCodeOffset,
    capabilityHeapNextOffset,
    capabilityHeapLimitOffset,
    capabilityStackNextOffset,
    capabilityPauseTopOffset,
    capabilityProfileCodeOffset,
    capabilityProfileFrameOffset,
    capabilityStackLimitOffset,
    capabilityIndexOffset,
    capabilityReplaySlotsOffset,
    replayArgumentLimit,
    capabilityHeapStartOffset,
    capabilityNurseryBytesOffset,
    stackChunkBytes,
    stackChunkForwardBytes,
    headerTagBit,
    headerKindShift,
    headerNumberShift,
    infoAlignment,
    enterStubSymbol,
    updateFrameInfo,
    replayArgumentSlot,
    replaySrtMarker,
    coverageRegisteredOffset,
    tickyTableCountsOffset,
    tickyLineBytes,
    stackCheckWordLimit,
    constructorPointerTag,
    closurePointerTag,
    headerPointerTag,
    arrayLengthOffset,
    arrayElementsOffset,
    mutVarContentsOffset,
    byteArraySizeOffset,
    byteArrayPayloadOffset,
    mvarFullOffset,
    stableNameHashOffset,
    threadIdOffset,
    typeWidth,
    finishedSymbol,
    finalInfo,
    topInfo,
    threadDoneInfo,
    enterThunkSymbol,
    enterClosureShapes,
    enterClosureSymbol,
    programInfosSymbol,
    infoWordFieldCount,
    infoBackendEntryIndex,
    infoNextOffset,
    infoHasNext,
    infoFieldCountOffset,
    infoRemainingArityByte,
    infoFrameKindByte,
    infoNeedsEvalByte,
    infoObjectKindByte,
    infoConstructorIndexOffset,
    infoFieldCountLimit,
    infoConstructorIndexLimit,
    objectKindNeedsEval,
    infoConstructorIndexField,
    needsEvalEnter,
    needsEvalFollow,
    infoByteFieldLimit,
    runtimeObjectNode,
    runtimeObjectClosure,
    runtimeObjectThunk,
    runtimeObjectPartialConstructor,
    runtimeObjectIndirection,
    runtimeObjectThread,
    runtimeObjectBlackholeQueue,
    normalizedLiteralInteger,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerTarget (..))
import Aihc.Lir.Syntax
import Aihc.Native (renderLinkedConstructorInfoSymbol, renderLinkedFunctionSymbol, renderLinkedGlobalSymbol)
import Control.Monad (when)
import Control.Monad.ST (ST)
import Data.Bits (bit)
import Data.Char (ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as TA
import Data.Text.Internal qualified as TI

-- Types

-- | The Lir type of one runtime representation.
repType :: GrinRep -> Type
repType runtimeRep =
  case runtimeRep of
    BoxedRep _ -> Ptr
    AddrRep -> Ptr
    _ -> I64

-- | The arguments of one group of an apply helper. Each argument has its
-- Lir type and says whether it is a root of the collector. An @Addr#@ has
-- the type 'Ptr', but it is not a root: it can point into a pinned byte
-- array or outside the heap. The frame that an over-saturated application
-- pushes holds the arguments of the other groups, and its pointer map comes
-- from these flags.
type ApplyShape = [(Type, Bool)]

-- | A root is @p@, another pointer is @a@, and every other type is @i@.
applyShapeName :: ApplyShape -> Text
applyShapeName = T.pack . map letter
  where
    letter (ty, root)
      | ty /= Ptr = 'i'
      | root = 'p'
      | otherwise = 'a'

-- | The Lir symbol of one GRIN function.
functionSymbol :: FunctionName -> Symbol
functionSymbol (FunctionName name) = Symbol ("aihc_f_" <> renderLinkedFunctionSymbol name)

constructorInfoSymbol :: Text -> Int -> Symbol
constructorInfoSymbol name remaining = Symbol (renderLinkedConstructorInfoSymbol name remaining)

globalSymbol :: Text -> Symbol
globalSymbol = Symbol . renderLinkedGlobalSymbol

-- | A base name, an underscore, and a number in decimal. The lowering makes
-- a name for each value and each label, so the name goes into one buffer of
-- its size, with no string and no intermediate text between.
numberedName :: Text -> Int -> Text
numberedName base@(TI.Text array offset len) number
  | number < 0 = base <> "_" <> T.pack (show number)
  | otherwise = TI.Text (TA.run fill) 0 size
  where
    digits = decimalWidth number
    size = len + 1 + digits
    fill :: ST s (TA.MArray s)
    fill = do
      target <- TA.new size
      TA.copyI len target 0 array offset
      TA.unsafeWrite target len 95
      writeDigits target (size - 1) number
      pure target
    writeDigits :: TA.MArray s -> Int -> Int -> ST s ()
    writeDigits target index value = do
      TA.unsafeWrite target index (fromIntegral (48 + value `rem` 10))
      when (value >= 10) (writeDigits target (index - 1) (value `quot` 10))

-- | The count of decimal digits of a number that is not negative.
decimalWidth :: Int -> Int
decimalWidth = go 1
  where
    go width value
      | value < 10 = width
      | otherwise = go (width + 1) (value `quot` 10)

-- | The address of a slot in the given region.
slotAddress :: Region -> Operand -> Integer -> Address
slotAddress region object offset = inRegion region (byteAddress object offset)

-- | The exit-code field follows the machine pointer.
capabilityExitCodeOffset :: LowerTarget -> Integer
capabilityExitCodeOffset = toInteger . lowerWordSize

-- | The bump pointer of the heap, the field after the exit code. A pointer
-- field, so its offset follows the target word size.
capabilityHeapNextOffset :: LowerTarget -> Integer
capabilityHeapNextOffset target = capabilityExitCodeOffset target + toInteger (lowerWordSize target)

-- | The end of the space the bump pointer runs into, the field after it. A
-- reservation compares the two itself and only calls the runtime when the
-- words it wants do not fit.
capabilityHeapLimitOffset :: LowerTarget -> Integer
capabilityHeapLimitOffset target = capabilityHeapNextOffset target + toInteger (lowerWordSize target)

-- | The first free byte of the stack of the running thread, the field after
-- the end of the space. The field holds the stack pointer only while a C
-- call can read it. See 'Context'.
capabilityStackNextOffset :: LowerTarget -> Integer
capabilityStackNextOffset target = capabilityHeapLimitOffset target + toInteger (lowerWordSize target)

-- | The top frame of a promotion, after the nursery size. See
-- 'storePauseTop'.
capabilityPauseTopOffset :: LowerTarget -> Integer
capabilityPauseTopOffset target = 6 * toInteger (lowerWordSize target) + 16

-- | The code of the function that started last, after the top frame of a
-- promotion. Only a unit with cost centres stores it: the descriptor of the
-- cost centre. See 'storeCostCentreEntry'.
capabilityProfileCodeOffset :: LowerTarget -> Integer
capabilityProfileCodeOffset target = capabilityPauseTopOffset target + toInteger (lowerWordSize target)

-- | The continuation of the function that started last, after its code.
capabilityProfileFrameOffset :: LowerTarget -> Integer
capabilityProfileFrameOffset target = capabilityProfileCodeOffset target + toInteger (lowerWordSize target)

-- | The end of the stack chunk of the running thread, after the continuation
-- of the profile. A push compares the new stack pointer with it. See
-- 'Context'.
capabilityStackLimitOffset :: LowerTarget -> Integer
capabilityStackLimitOffset target = capabilityProfileFrameOffset target + toInteger (lowerWordSize target)

-- | The position of the capability in the array of the machine, after the
-- end of the stack chunk. The ticky counters read it. See 'countTickyEntry'.
capabilityIndexOffset :: LowerTarget -> Integer
capabilityIndexOffset target = capabilityStackLimitOffset target + toInteger (lowerWordSize target)

-- | The replay slots, after the position of the capability: the code of a
-- function and its arguments. See 'HelperCollectReplay'.
capabilityReplaySlotsOffset :: LowerTarget -> Integer
capabilityReplaySlotsOffset target = capabilityIndexOffset target + 8

-- | The most arguments of a function that can run again from its entry. The
-- capability has a slot for each of them and for the code. See
-- AIHC_REPLAY_ARGUMENT_LIMIT in the runtime.
replayArgumentLimit :: Int
replayArgumentLimit = 128

-- | The nursery base follows the stack pointer.
capabilityHeapStartOffset :: LowerTarget -> Integer
capabilityHeapStartOffset target = 5 * toInteger (lowerWordSize target)

-- | The nursery size follows seven pointer fields, with 8-byte alignment.
capabilityNurseryBytesOffset :: LowerTarget -> Integer
capabilityNurseryBytesOffset target = 6 * toInteger (lowerWordSize target) + 8

-- | The size and the alignment of a thread stack chunk. See
-- @aihc_runtime_internal.h@.
stackChunkBytes :: Integer
stackChunkBytes = 4096

-- | The forward frame that the slow path of a push puts at the start of a
-- new chunk: a header and the parent in the chunk below. Must agree with
-- @AIHC_STACK_CHUNK_FORWARD_BYTES@.
stackChunkForwardBytes :: Integer
stackChunkForwardBytes = 16

-- | The bit that is one in a tag word and zero in the address of an info
-- table.
headerTagBit :: Integer
headerTagBit = 4

headerKindShift, headerNumberShift :: Int
headerKindShift = 4

headerNumberShift = 15

-- | The alignment of an info table on each target. Bit two of the address of
-- a table is thus zero. A one there tells the runtime that a header is a tag
-- word. See 'headerTagWord'.
infoAlignment :: Integer
infoAlignment = 8

enterStubSymbol :: Symbol -> Symbol
enterStubSymbol info = Symbol (unSymbol info <> "_e")

-- | The info table of an update frame, which the runtime defines.
updateFrameInfo :: Symbol
updateFrameInfo = Symbol "aihc_lir_cps_update_info"

-- | The slot of the first argument in a replay closure. The slots before it
-- hold the header, the index of the continuation, the code, and the static
-- reference table. @AIHC_REPLAY_FIRST_ARGUMENT@ in the runtime is the same
-- slot as a field index, so it is one less.
replayArgumentSlot :: Int
replayArgumentSlot = 4

-- | The runtime marker that a replay info table holds in place of a static
-- reference table. The collector then reads the table of the object from
-- its third slot. See @aihc_object_srt@ in the runtime.
replaySrtMarker :: Symbol
replaySrtMarker = Symbol "aihc_replay_srt"

-- | The offset of the word after the fields of @HpcModuleInfo@: the name,
-- the count and the hash, the counters, the @from_file@ flag, and the
-- next table.
coverageRegisteredOffset :: Integer
coverageRegisteredOffset = 40

tickyTableCountsOffset :: Integer
tickyTableCountsOffset = 32

-- | The cache line of the Apple M-series cores. Each counter row starts on
-- its own line, so two capabilities do not write the same line.
tickyLineBytes :: Integer
tickyLineBytes = 128

-- | The most words of frames that a reservation can check, with the frame
-- that the function takes. A function with more words checks each push. The
-- words must fit in the high bits of the word that the collection gets, and
-- in an empty stack chunk.
stackCheckWordLimit :: Integer
stackCheckWordLimit = 200

-- | The tag of a pointer to a saturated constructor: the index plus one, or
-- seven for an index of six or more. The reader of a seven reads the header.
constructorPointerTag :: Int -> Integer
constructorPointerTag index = min headerPointerTag (toInteger index + 1)

-- | The tag of a pointer to a function closure: the remaining arity in
-- argument groups, or seven for more. A closure always wants one group or
-- more: 'nodePointerTag' refuses one that wants none.
closurePointerTag :: Int -> Integer
closurePointerTag arity = min headerPointerTag (toInteger arity)

-- | The tag that says only that the object is a value. A pointer to a
-- partial application of a constructor always has it.
headerPointerTag :: Integer
headerPointerTag = 7

-- The layouts of the runtime objects, as docs/lir.md fixes them for the
-- Lir runtime units. A boxed array holds its length in its first field and
-- its elements after it; a mutable reference is a boxed array of one
-- element. A byte array holds its size and then the address of its
-- contents. An MVar holds a one-byte full flag and then its value, which
-- aihc_runtime.c asserts. A stable name holds its hash in its third slot.

arrayLengthOffset, arrayElementsOffset, mutVarContentsOffset :: Integer
arrayLengthOffset = 8

arrayElementsOffset = 16

mutVarContentsOffset = arrayElementsOffset

byteArraySizeOffset, byteArrayPayloadOffset :: Integer
byteArraySizeOffset = 8

byteArrayPayloadOffset = 16

mvarFullOffset :: Integer
mvarFullOffset = 8

stableNameHashOffset :: Integer
stableNameHashOffset = 16

-- | The number of a thread. It is directly after the header of the thread
-- object, and both fields are eight bytes on every target.
threadIdOffset :: Integer
threadIdOffset = 8

-- | The width in bytes of an integer element.
typeWidth :: Type -> Integer
typeWidth ty =
  case ty of
    I8 -> 1
    I16 -> 2
    I32 -> 4
    _ -> 8

-- | The word the exit function sets when the capability halts.
finishedSymbol :: Symbol
finishedSymbol = Symbol "aihc_lir_finished"

finalInfo, topInfo, threadDoneInfo :: Symbol
finalInfo = Symbol "aihc_lir_final_info"

topInfo = Symbol "aihc_lir_top_info"

threadDoneInfo = Symbol "aihc_lir_thread_done_info"

-- | The symbols through which the runtime enters the thunks and the closures
-- of the program. The closure functions are for one more argument group: no
-- value, a word, and an object.
enterThunkSymbol :: Symbol
enterThunkSymbol = Symbol "aihc_program_enter_thunk"

enterClosureShapes :: [ApplyShape]
enterClosureShapes = [[], [(I64, False)], [(Ptr, True)]]

enterClosureSymbol :: ApplyShape -> Symbol
enterClosureSymbol shape = Symbol ("aihc_program_enter_closure_" <> applyShapeName shape)

-- | The array of the info tables of the tag words. Its first word is the
-- largest number. The runtime reads it. See 'headerTagWord'.
programInfosSymbol :: Symbol
programInfosSymbol = Symbol "aihc_program_infos"

-- | The word fields of an info table precede its byte fields. See the
-- "Info tables" section of @docs/lir.md@.
infoWordFieldCount, infoBackendEntryIndex :: Int
infoWordFieldCount = 4

infoBackendEntryIndex = 2

-- | The byte offset of the next word of an info table, after the eight bytes
-- of the byte fields. Only a table for which 'infoHasNext' holds has it.
infoNextOffset :: LowerTarget -> Integer
infoNextOffset target = toInteger (lowerWordSize target * infoWordFieldCount + 8)

-- | Whether an info table has the next word: a partial constructor names the
-- table of its saturated constructor, and a closure that takes two or more
-- argument groups names the table after one more group. Other tables do not
-- have the word, so most tables are one word smaller.
infoHasNext :: Int -> Int -> Bool
infoHasNext objectKind remainingArity =
  objectKind == runtimeObjectPartialConstructor
    || (objectKind == runtimeObjectClosure && remainingArity >= 2)

-- | The fields of an info table after the word fields, as byte offsets from
-- the end of the word fields. The field count and the constructor index
-- are 16-bit fields. The other fields are bytes.
infoFieldCountOffset, infoRemainingArityByte, infoFrameKindByte, infoObjectKindByte, infoNeedsEvalByte, infoConstructorIndexOffset :: Int
infoFieldCountOffset = 0

infoRemainingArityByte = 2

infoFrameKindByte = 3

infoNeedsEvalByte = 4

infoObjectKindByte = 5

infoConstructorIndexOffset = 6

-- | The largest field count that an info table holds.
infoFieldCountLimit :: Int
infoFieldCountLimit = 65535

-- | The largest constructor index that an info table holds. The next value
-- is 'infoNotValueIndex', which the runtime reads as no constructor.
infoConstructorIndexLimit :: Int
infoConstructorIndexLimit = 65534

-- | The needs_eval byte of an info table: 'needsEvalFollow' for an
-- indirection, 'needsEvalEnter' for a thunk and a blackhole, and 0 for a
-- value.
objectKindNeedsEval :: Int -> Integer
objectKindNeedsEval kind
  | toInteger kind == runtimeObjectIndirection = needsEvalFollow
  | toInteger kind `elem` [toInteger runtimeObjectThunk, runtimeObjectBlackhole] = needsEvalEnter
  | otherwise = 0

-- | The constructor_index field of an info table. A table that is not a
-- value has 'infoNotValueIndex' there. A thunk header can carry the two low
-- bits, and the inline evaluation check reads the needs_eval byte through
-- the header without a mask. With bit zero, the check reads the object
-- kind, and with bit one, it reads a byte of this field. Each of these
-- bytes is not zero in a table that is not a value, so the check goes to
-- the slow branch. Only a thunk header carries the bits.
infoConstructorIndexField :: Int -> Int -> Integer
infoConstructorIndexField kind index
  | objectKindNeedsEval kind /= 0 = infoNotValueIndex
  | otherwise = toInteger index

infoNotValueIndex :: Integer
infoNotValueIndex = 65535

needsEvalEnter, needsEvalFollow :: Integer
needsEvalEnter = 1

needsEvalFollow = 2

-- | The largest count a byte field of an info table holds.
infoByteFieldLimit :: Int
infoByteFieldLimit = 255

runtimeObjectNode, runtimeObjectClosure, runtimeObjectThunk, runtimeObjectPartialConstructor :: Int
runtimeObjectNode = 0

runtimeObjectClosure = 1

runtimeObjectThunk = 2

runtimeObjectPartialConstructor = 3

runtimeObjectIndirection, runtimeObjectBlackhole, runtimeObjectThread, runtimeObjectBlackholeQueue :: Integer
runtimeObjectIndirection = 4

runtimeObjectBlackhole = 5

runtimeObjectThread = 7

runtimeObjectBlackholeQueue = 15

normalizedLiteralInteger :: GrinLiteral -> Maybe Integer
normalizedLiteralInteger literal =
  case literal of
    GrinLitInt runtimeRep value -> Just (normalizeScalar runtimeRep value)
    GrinLitChar _ value -> Just (toInteger (ord value))
    _ -> Nothing

normalizeScalar :: GrinRep -> Integer -> Integer
normalizeScalar runtimeRep integer =
  case runtimeRep of
    IntRep -> signed 64
    Int8Rep -> signed 8
    Int16Rep -> signed 16
    Int32Rep -> signed 32
    Int64Rep -> signed 64
    WordRep -> unsigned 64
    Word8Rep -> unsigned 8
    Word16Rep -> unsigned 16
    Word32Rep -> unsigned 32
    Word64Rep -> unsigned 64
    _ -> integer
  where
    modulus width = bit width :: Integer
    -- Most literals are small, and this test makes no new number.
    unsigned width
      | integer >= 0 && integer <= 127 = integer
      | otherwise = integer `mod` modulus width
    signed width
      | integer >= 0 && integer <= 127 = integer
      | otherwise =
          let value = unsigned width
           in if value >= bit (width - 1) then value - modulus width else value
