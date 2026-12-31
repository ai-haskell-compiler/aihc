{-# LANGUAGE OverloadedStrings #-}

-- | Loads and stores of object fields, headers, info tables and
-- capability fields.
module Aihc.Lir.Lower.Object
  ( loadSlot,
    loadField,
    loadSlotDependent,
    storeSlot,
    heapAddress,
    loadObjectInfo,
    loadObjectHeaderDependent,
    loadConstructorInfo,
    heapInfoTable,
    headerIsTagWord,
    loadConstructorIndex,
    headerTable,
    loadInfoByte,
    loadInfoFieldCount,
    loadInfoCode,
    capabilityOperand,
    loadHeapLimit,
    loadStackLimit,
    currentCapability,
    beginSafepoint,
    storePauseTop,
    storeContext,
    loadHeapContext,
    loadContext,
    chunkEnd,
    syncCapability,
    reloadHeap,
    callSynced,
    infoHeader,
    headerForm,
    callRuntime,
    heapPlace,
    eraWords,
    storeEra,
    tagPointer,
    loadPointerTag,
    maskPointer,
    pointerAddress,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (FrameWord (..), LowerTarget (..), ModuleSettings (..))
import Aihc.Lir.Lower.Layout (capabilityHeapLimitOffset, capabilityHeapNextOffset, capabilityPauseTopOffset, capabilityStackLimitOffset, capabilityStackNextOffset, headerKindShift, headerNumberShift, headerPointerTag, headerTagBit, infoConstructorIndexOffset, infoFieldCountOffset, infoWordFieldCount, programInfosSymbol, repType, slotAddress, stackChunkBytes)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Monad (Context (..), FunctionCtx (..), LowerM, LowerState (..), Safepoint (..), Typed (..), UnitState (..), ValueEnv, beginBlock, currentContext, emit, emitValue, fresh, freshLabel, getsUnit, pointerTagsM, pointerValue, requireExtern, requireExternData, setContext, targetM, terminate, varBase)
import Aihc.Lir.Syntax
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)

-- | A slot is 8 bytes on every target. A pointer that lives in a slot
-- travels through @i64@ on a 32-bit target, so the high bytes of the slot
-- are always zero. The region says whether the slot is a field of a heap
-- object or a slot of a frame on the stack of a thread. A slot that can be
-- either, such as the stored field an enter stub of a shared shape loads,
-- is in no region.
loadSlot :: Region -> Text -> Type -> Operand -> Integer -> LowerM Typed
loadSlot region base ty object offset = do
  target <- targetM
  if lowerWordSize target == 8 || ty `notElem` [Ptr, Code]
    then emitValue base ty (Load ty (slotAddress region object offset) (byteAlignment 8))
    else do
      word <- emitValue base I64 (Load I64 (slotAddress region object offset) (byteAlignment 8))
      emitValue base ty (PtrFromInt (typedOperand word))

-- | Load the field of an object that has the given representation. A
-- 'Word32Rep' field is a 32-bit load that is zero-extended. The store wrote
-- the whole slot with zero high bits, so the result is the same as a 64-bit
-- load. The extension shows the zero high bits to the Lir passes. Then
-- 'Aihc.Lir.Simplify.simplifyRotations' can replace shifts of the value with
-- a rotate.
loadField :: Region -> Text -> GrinRep -> Operand -> Integer -> LowerM Typed
loadField region base runtimeRep object offset =
  case runtimeRep of
    Word32Rep -> do
      narrow <- loadSlot region base I32 object offset
      emitValue base I64 (Convert ZExt I32 (typedOperand narrow) I64)
    _ -> loadSlot region base (repType runtimeRep) object offset

-- | A slot load that orders each later load through its result: the
-- header and field zero of an object that another capability can update.
-- See "Memory model" in docs/multi-threaded-rts-design.md.
loadSlotDependent :: Region -> Text -> Type -> Operand -> Integer -> LowerM Typed
loadSlotDependent region base ty object offset = do
  target <- targetM
  if lowerWordSize target == 8 || ty `notElem` [Ptr, Code]
    then emitValue base ty (LoadDependent ty (slotAddress region object offset))
    else do
      word <- emitValue base I64 (LoadDependent I64 (slotAddress region object offset))
      emitValue base ty (PtrFromInt (typedOperand word))

storeSlot :: Region -> Type -> Operand -> Operand -> Integer -> LowerM ()
storeSlot region ty value pointer distance = do
  target <- targetM
  (object, start) <- heapPlace pointer
  let offset = start + distance
  if lowerWordSize target == 8 || ty `notElem` [Ptr, Code]
    then emit [] (Store ty value (slotAddress region object offset) (byteAlignment 8))
    else do
      word <- emitValue "slot" I64 (PtrToInt value)
      emit [] (Store I64 (typedOperand word) (slotAddress region object offset) (byteAlignment 8))

-- | The address of a field of a heap object.
heapAddress :: Operand -> Integer -> Address
heapAddress = slotAddress HeapRegion

-- | Thunk headers carry evaluation and waiter bits in their low two bits.
-- Every info table has at least four-byte alignment, including on wasm32.
loadObjectInfo :: Region -> Operand -> LowerM Typed
loadObjectInfo StackRegion object = do
  target <- targetM
  case lowerFrameWord target of
    FrameWordInfo -> snd <$> loadObjectHeader StackRegion object
    FrameWordCode -> do
      -- A pause sets a bit in the word of a frame. See AIHC_FRAME_PROCESSED.
      word <- loadSlot StackRegion "header_word" I64 object 0
      codeWord <- emitValue "code_word" I64 (Binary And I64 (typedOperand word) (OperandLiteral (LitInt (-8))))
      code <- emitValue "code_address" Ptr (PtrFromInt (typedOperand codeWord))
      narrow <- emitValue "info_offset" I32 (LoadInvariant I32 (byteAddress (typedOperand code) (-4)) (byteAlignment 4))
      offset <- emitValue "info_offset" I64 (Convert SExt I32 (typedOperand narrow) I64)
      emitValue "header" Ptr (PtrAdd (typedOperand code) (typedOperand offset))
loadObjectInfo region object = snd <$> loadObjectHeader region object

-- | The header word of an object, with its two low bits, and its info table.
-- The region is the one of the object: a frame is on the stack.
loadObjectHeader :: Region -> Operand -> LowerM (Typed, Typed)
loadObjectHeader region object = loadSlot region "header_word" I64 object 0 >>= headerTable

-- | The header word and the info table of an object that another capability
-- can claim or update. The load does not order the load of field zero after
-- it, because that address does not depend on the header word. The inline
-- evaluation check therefore has an acquire fence before it reads field
-- zero.
loadObjectHeaderDependent :: Region -> Operand -> LowerM (Typed, Typed)
loadObjectHeaderDependent region object = loadSlotDependent region "header_word" I64 object 0 >>= headerTable

-- | The info table of an evaluated constructor. Only a thunk header carries
-- the two low bits, so the header of a constructor or a closure needs no
-- mask. The pointer has the given tag.
loadConstructorInfo :: Integer -> Operand -> LowerM Typed
loadConstructorInfo tag object = do
  header <- loadSlot HeapRegion "header_word" I64 object (negate tag)
  emitValue "header" Ptr (PtrFromInt (typedOperand header))

-- | The info table of a header word of a heap object. In a program with an
-- enumeration, the header can be a tag word, and then the array of the program
-- gives the table. See 'headerTagWord'.
heapInfoTable :: LowerEnv -> Operand -> LowerM Typed
heapInfoTable env word
  | isNothing (envEnumeration env) = snd <$> headerTable (Typed word I64)
  | otherwise = do
      target <- targetM
      numberedLabel <- freshLabel "info_numbered"
      addressLabel <- freshLabel "info_address"
      doneLabel <- freshLabel "info_done"
      isTagWord <- headerIsTagWord word
      terminate (Branch isTagWord (Target numberedLabel []) (Target addressLabel []))
      beginBlock numberedLabel []
      number <- emitValue "info_number" I64 (Binary ShrU I64 word (OperandLiteral (LitInt (toInteger headerNumberShift))))
      offset <- emitValue "info_offset" I64 (Binary Mul I64 (typedOperand number) (OperandLiteral (LitInt (toInteger (lowerWordSize target)))))
      requireExternData programInfosSymbol
      place <- emitValue "info_place" Ptr (PtrAdd (OperandLiteral (LitSymbol programInfosSymbol)) (typedOperand offset))
      numbered <- emitValue "header" Ptr (LoadInvariant Ptr (byteAddress (typedOperand place) 0) (wordAlignment 1))
      terminate (Jump (Target doneLabel [typedOperand numbered]))
      beginBlock addressLabel []
      (_, address) <- headerTable (Typed word I64)
      terminate (Jump (Target doneLabel [typedOperand address]))
      result <- fresh "header"
      beginBlock doneLabel [(result, Ptr)]
      pure (Typed (OperandVar result) Ptr)

headerIsTagWord :: Operand -> LowerM Operand
headerIsTagWord word = do
  bit' <- emitValue "tag_word_bit" I64 (Binary And I64 word (OperandLiteral (LitInt headerTagBit)))
  typedOperand <$> emitValue "tag_word" I1 (Compare Ne I64 (typedOperand bit') (OperandLiteral (LitInt 0)))

-- | The number of the constructor of an evaluated value in its data
-- declaration. The object is behind a pointer with the given tag, and the
-- pointer does not give the number.
loadConstructorIndex :: LowerEnv -> Integer -> Operand -> LowerM Typed
loadConstructorIndex env tag object
  | isNothing (envEnumeration env) = loadConstructorInfo tag object >>= loadInfoConstructorIndex . typedOperand
  | otherwise = do
      header <- loadSlot HeapRegion "header_word" I64 object (negate tag)
      heapInfoTable env (typedOperand header) >>= loadInfoConstructorIndex . typedOperand

headerTable :: Typed -> LowerM (Typed, Typed)
headerTable header = do
  info <- emitValue "info_word" I64 (Binary And I64 (typedOperand header) (OperandLiteral (LitInt (-4))))
  table <- emitValue "header" Ptr (PtrFromInt (typedOperand info))
  pure (header, table)

-- | Byte field @index@ of an info table as an @i64@. The byte fields follow
-- the word fields. An info table never changes, so the loads of its fields
-- are invariant loads. The header word of the object is not: an update
-- rewrites it.
loadInfoByte :: Text -> Operand -> Int -> LowerM Typed
loadInfoByte base header index = do
  target <- targetM
  let offset = toInteger (lowerWordSize target * infoWordFieldCount + index)
  value <- emitValue base I8 (LoadInvariant I8 (byteAddress header offset) (byteAlignment 1))
  emitValue base I64 (Convert ZExt I8 (typedOperand value) I64)

-- | A 16-bit field of an info table, at a byte offset after the word fields.
loadInfoHalf :: Text -> Operand -> Int -> LowerM Typed
loadInfoHalf base header index = do
  target <- targetM
  let offset = toInteger (lowerWordSize target * infoWordFieldCount + index)
  value <- emitValue base I16 (LoadInvariant I16 (byteAddress header offset) (byteAlignment 2))
  emitValue base I64 (Convert ZExt I16 (typedOperand value) I64)

-- | The field count of an info table.
loadInfoFieldCount :: Text -> Operand -> LowerM Typed
loadInfoFieldCount base header = loadInfoHalf base header infoFieldCountOffset

-- | The constructor index of an info table. It follows the byte fields.
loadInfoConstructorIndex :: Operand -> LowerM Typed
loadInfoConstructorIndex header = loadInfoHalf "constructor_index" header infoConstructorIndexOffset

-- | A @code@ field of an info table.
loadInfoCode :: Text -> Operand -> Int -> LowerM Typed
loadInfoCode base header index = do
  target <- targetM
  let width = lowerWordSize target
  emitValue base Code (LoadInvariant Code (byteAddress header (toInteger (width * index))) (wordAlignment 1))

-- Context

-- | The capability of the running thread, a parameter of the context.
capabilityOperand :: Context -> LowerM Operand
capabilityOperand = pure . contextBase

-- | Load the heap limit from the capability. A remote store to the field
-- makes the next heap check fail.
loadHeapLimit :: Context -> LowerM Operand
loadHeapLimit context = do
  target <- targetM
  typedOperand <$> emitValue "hp_limit" Ptr (Load Ptr (byteAddress (contextBase context) (capabilityHeapLimitOffset target)) (wordAlignment 1))

-- | Load the stack limit from the capability.
loadStackLimit :: Context -> LowerM Operand
loadStackLimit context = do
  target <- targetM
  typedOperand <$> emitValue "sp_limit" Ptr (Load Ptr (byteAddress (contextBase context) (capabilityStackLimitOffset target)) (wordAlignment 1))

currentCapability :: LowerM Operand
currentCapability = currentContext >>= capabilityOperand

-- | The block of a store safepoint. Its parameters are the live roots and
-- the heap context, and the store follows it. See 'Safepoint'.
beginSafepoint :: FunctionCtx -> ValueEnv -> [GrinVar] -> Maybe GrinValue -> [GrinValue] -> LowerM ValueEnv
beginSafepoint ctx env vars top roots = do
  rootOperands <- mapM (pointerValue ctx env) roots
  -- A frame does not move, so the operand stays valid after a collection.
  topOperand <- traverse (pointerValue ctx env) top
  context <- currentContext
  label <- freshLabel "safepoint"
  parameters <- mapM (fresh . varBase) vars
  heap <- fresh "hp"
  terminate (Jump (Target label (rootOperands <> [contextHeap context])))
  beginBlock label ([(parameter, Ptr) | parameter <- parameters] <> [(heap, Ptr)])
  setContext context {contextHeap = OperandVar heap}
  modify' (\state -> state {stateSafepoint = Just (Safepoint label (map OperandVar parameters) topOperand)})
  pure (Map.fromList [(var, Typed (OperandVar parameter) Ptr) | (var, parameter) <- zip vars parameters] `Map.union` env)

-- | Give the capability the top frame of the thread before a call whose
-- promotion runs the pause walk from it. A null top frame makes the
-- promotion collect for a young thunk.
storePauseTop :: Operand -> LowerM ()
storePauseTop capability = do
  target <- targetM
  top <- gets (maybe Nothing safepointTop . stateSafepoint)
  emit [] (Store Ptr (fromMaybe (OperandLiteral LitNull) top) (byteAddress capability (capabilityPauseTopOffset target)) (wordAlignment 1))

-- | Give the capability the heap pointer and the stack pointer before a C call
-- that can read them.
storeContext :: Operand -> Context -> LowerM ()
storeContext capability context = do
  target <- targetM
  emit [] (Store Ptr (contextHeap context) (byteAddress capability (capabilityHeapNextOffset target)) (wordAlignment 1))
  emit [] (Store Ptr (contextStack context) (byteAddress capability (capabilityStackNextOffset target)) (wordAlignment 1))

-- | Load the heap pointer of the capability after a C call that can
-- allocate or collect.
loadHeapContext :: Operand -> Context -> LowerM Context
loadHeapContext capability context = do
  target <- targetM
  heap <- emitValue "hp" Ptr (Load Ptr (byteAddress capability (capabilityHeapNextOffset target)) (wordAlignment 1))
  pure context {contextHeap = typedOperand heap}

-- | Load the whole context of the capability, where C code gives control to
-- Haskell code. The runtime keeps the stack limit of the capability.
loadContext :: Operand -> LowerM Context
loadContext capability = do
  target <- targetM
  stack <- emitValue "sp" Ptr (Load Ptr (byteAddress capability (capabilityStackNextOffset target)) (wordAlignment 1))
  loadHeapContext capability (Context (OperandLiteral LitNull) (typedOperand stack) capability)

-- | The end of the stack chunk that holds an address.
chunkEnd :: Operand -> LowerM Operand
chunkEnd address = do
  word <- emitValue "chunk_word" I64 (PtrToInt address)
  last' <- emitValue "chunk_last" I64 (Binary Or I64 (typedOperand word) (OperandLiteral (LitInt (stackChunkBytes - 1))))
  end <- emitValue "chunk_end" I64 (Binary Add I64 (typedOperand last') (OperandLiteral (LitInt 1)))
  typedOperand <$> emitValue "sp_limit" Ptr (PtrFromInt (typedOperand end))

-- | Store the context of the code under construction to the capability.
syncCapability :: Operand -> LowerM ()
syncCapability capability = currentContext >>= storeContext capability

-- | Load the heap pointer into the context of the code under construction.
reloadHeap :: Operand -> LowerM ()
reloadHeap capability = currentContext >>= loadHeapContext capability >>= setContext

-- | A C call that can allocate, collect, or read the stack pointer. The
-- capability gets the context before the call, and the heap pointer comes
-- back after it. A C call without the capability cannot see
-- the context, so it needs neither step.
callSynced :: Operand -> Text -> [Type] -> [Type] -> [Operand] -> LowerM Operand
callSynced capability name parameters results arguments = do
  syncCapability capability
  result <- callRuntime name parameters results arguments
  reloadHeap capability
  pure result

-- | The header of a new object of an info table: the tag word, or the address
-- of the table.
infoHeader :: LowerEnv -> Symbol -> Typed
infoHeader env symbol = case Map.lookup symbol (envHeaderWords env) of
  Just word -> Typed (OperandLiteral (LitInt word)) I64
  Nothing -> Typed (OperandLiteral (LitSymbol symbol)) Ptr

headerForm :: Integer -> Int -> Integer
headerForm state kind = headerTagBit + state + 2 ^ headerKindShift * toInteger kind

-- | Call an extern C function, and give its single result. If the function
-- does not have exactly one result, the operand is null.
callRuntime :: Text -> [Type] -> [Type] -> [Operand] -> LowerM Operand
callRuntime name parameters results arguments = do
  let symbol = Symbol name
      signature = Signature parameters results CConvention
  requireExtern symbol parameters results
  -- A unit declares a symbol with one signature. Two foreign imports can
  -- give one C function different types: network declares memset with no
  -- result, and regex-posix uses its result. A call with a different
  -- signature goes through the address of the symbol with its own
  -- signature. A direct call would use the signature of the extern, and
  -- the backend would then not write the result.
  declared <- getsUnit (Map.lookup symbol . unitCallSignatures)
  let operation
        | declared == Just signature = Call symbol arguments
        | otherwise = CallIndirect (OperandLiteral (LitSymbol symbol)) arguments signature
  case results of
    [ty] -> typedOperand <$> emitValue "result" ty operation
    _ -> do
      vars <- mapM (const (fresh "result")) results
      emit vars operation
      pure (OperandLiteral LitNull)

-- | The base of a pointer and its distance from the base. See
-- 'stateHeapPlaces'.
heapPlace :: Operand -> LowerM (Operand, Integer)
heapPlace operand = case operand of
  OperandVar var -> gets (Map.findWithDefault (operand, 0) var . stateHeapPlaces)
  _ -> pure (operand, 0)

-- | The era words of each heap object: one with 'moduleHeapEras', and zero
-- otherwise.
eraWords :: LowerM Integer
eraWords = getsUnit (\unit -> if moduleHeapEras (unitSettings unit) then 1 else 0)

-- | Store the era of the runtime in the era word of a new heap object. The
-- era word is at the given byte offset of the object. See
-- 'moduleHeapEras'.
storeEra :: Operand -> Operand -> LowerM ()
storeEra object offset = do
  let era = Symbol "aihc_heap_era"
  requireExternData era
  value <- loadSlot AnyRegion "era" I64 (OperandLiteral (LitSymbol era)) 0
  slot <- emitValue "era_slot" Ptr (PtrAdd object offset)
  storeSlot HeapRegion I64 (typedOperand value) (typedOperand slot) 0

-- | A pointer to a new object with its tag.
tagPointer :: Integer -> Typed -> LowerM Typed
tagPointer tag object
  | tag == 0 = pure object
  | otherwise = do
      (base, distance) <- heapPlace (typedOperand object)
      emitValue "tagged" Ptr (PtrAdd base (OperandLiteral (LitInt (distance + tag))))

-- | The tag of a pointer as a word.
loadPointerTag :: Operand -> LowerM Typed
loadPointerTag object = maskPointer "pointer_tag" headerPointerTag object

maskPointer :: Text -> Integer -> Operand -> LowerM Typed
maskPointer base mask object = do
  word <- emitValue "pointer_word" I64 (PtrToInt object)
  emitValue base I64 (Binary And I64 (typedOperand word) (OperandLiteral (LitInt mask)))

-- | The address of an object behind a pointer with a tag that the code does
-- not know.
pointerAddress :: Operand -> LowerM Operand
pointerAddress object = do
  tags <- pointerTagsM
  if tags
    then do
      word <- maskPointer "address_word" (negate (headerPointerTag + 1)) object
      typedOperand <$> emitValue "address" Ptr (PtrFromInt (typedOperand word))
    else pure object
