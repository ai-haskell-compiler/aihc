{-# LANGUAGE OverloadedStrings #-}

-- | The evaluation of thunks, and the updates after it.
module Aihc.Lir.Lower.Force
  ( compileEvaluated,
    enumeratedEntry,
    enterClosure,
    compileCpsUpdate,
    compileForceDispatch,
    compileForceEntry,
    forcedFramesFit,
    enterForced,
    functionTarget,
  )
where

import Aihc.Grin.Cps (Enumeration (..), SlotClass (..))
import Aihc.Grin.Gc (nodeWords)
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerError (..))
import Aihc.Lir.Lower.Layout (ApplyShape, capabilityHeapStartOffset, capabilityNurseryBytesOffset, infoBackendEntryIndex, infoObjectKindByte, runtimeObjectThunk)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Program (inParameterOrder)
import Aihc.Lir.Lower.Monad (Context (..), FunctionCtx (..), Helper (..), LowerM, Typed (..), ValueEnv, beginBlock, beginColdBlock, branchWith, contextOperands, contextTypes, currentContext, emitValue, failWith, freshLabel, pointerValue, targetM, terminate)
import Aihc.Lir.Lower.Helper (helperWord, requireHelper)
import Aihc.Lir.Lower.Object (currentCapability, eraWords, infoHeader, loadHeapLimit, loadInfoByte, loadInfoCode, loadObjectInfo, loadSlot, loadSlotDependent, loadStackLimit, storeSlot, tagPointer)
import Aihc.Lir.Lower.Transfer (continueTransfer)
import Aihc.Lir.Lower.Info (nodeInfoSymbol, nodePointerTag, updateFrameWord)
import Aihc.Lir.Lower.Allocate (allocateNode, initializeFields)
import Aihc.Lir.Lower.Check (evaluatedChecks, headerFormOf)
import Aihc.Lir.Syntax
import Control.Monad (forM_)
import Data.Map.Strict qualified as Map

-- | The end of an evaluation of an object that is not a thunk of the
-- program. An evaluated thunk and an indirection give their value, and a
-- constructor that replaced a thunk gets its tag. The states of a thunk and
-- the fence are as in 'compileIfWhnfWith'. Each other object goes to the
-- runtime: the evaluation must wait for the owner of a claimed thunk, or
-- continue an interrupted evaluation. The functions that enter thunks share
-- this code, because each of them needs it. An evaluation calls such a
-- function only with a pointer without a tag, so this code does not test it.
compileEvaluated :: Operand -> Operand -> LowerM ()
compileEvaluated value continuation = do
  headerWord <- loadSlotDependent HeapRegion "header_word" I64 value 0
  form <- headerFormOf headerWord
  evaluatedChecks headerWord form value continuation

-- | The function that enters the closures of the program that need one more
-- argument group of the given shape. See 'Enumeration'.
enumeratedEntry :: LowerEnv -> ApplyShape -> Maybe FunctionName
enumeratedEntry env shape = envEnumeration env >>= Map.lookup (map argumentClass shape) . enumerationClosures
  where
    argumentClass (ty, root)
      | ty /= Ptr = SlotWord
      | root = SlotObject
      | otherwise = SlotAddress

-- | Call the function of 'enumeratedEntry'.
enterClosure :: LowerEnv -> Context -> FunctionName -> Operand -> Operand -> [Operand] -> LowerM ()
enterClosure env context entry function continuation arguments = do
  target <- functionTarget env entry
  terminate (TailCall target (contextOperands context <> inParameterOrder env entry (function : arguments <> [continuation])))

-- | The end of a thunk that updates itself with a new node. When the thunk is
-- in the nursery of this capability and no thread claimed it, the node
-- replaces the thunk, and the code allocates nothing. The header of the
-- thunk is then exactly the info table. Another evaluation can also have
-- replaced the thunk, and then the header is a different table. In each
-- other case the node is a new object, and the runtime updates the thunk.
compileCpsUpdate :: FunctionCtx -> ValueEnv -> FunctionName -> [GrinValue] -> GrinNode -> LowerM ()
compileCpsUpdate ctx env entry place node = do
  eras <- eraWords
  let thunkInfo = if eras == 0 then Map.lookup entry (envUpdatingThunks (ctxEnv ctx)) else Nothing
  tag <- nodePointerTag (ctxEnv ctx) node
  info <- nodeInfoSymbol (ctxEnv ctx) node
  let allocated = do
        (object, parent) <- allocateNode ctx env node
        initializeFields ctx env object parent node
        tagPointer tag object
      replace thunk continuation otherLabel = case thunkInfo of
        Nothing -> terminate (Jump (Target otherLabel []))
        Just (symbol, thunkWords) -> do
          target <- targetM
          youngLabel <- freshLabel "update_young"
          placeLabel <- freshLabel "update_place"
          let Typed own ty = infoHeader (ctxEnv ctx) symbol
          header <- loadSlot HeapRegion "thunk_header" ty thunk 0
          unclaimed <- emitValue "unclaimed" I1 (Compare Eq ty (typedOperand header) own)
          terminate (Branch (typedOperand unclaimed) (Target youngLabel []) (Target otherLabel []))
          beginBlock youngLabel []
          capability <- currentCapability
          thunkWord <- emitValue "thunk_word" I64 (PtrToInt thunk)
          start <- emitValue "nursery_start" Ptr (Load Ptr (byteAddress capability (capabilityHeapStartOffset target)) (wordAlignment 1))
          startWord <- emitValue "nursery_start_word" I64 (PtrToInt (typedOperand start))
          offset <- emitValue "nursery_offset" I64 (Binary Xor I64 (typedOperand thunkWord) (typedOperand startWord))
          bytes <- emitValue "nursery_bytes" I64 (Load I64 (byteAddress capability (capabilityNurseryBytesOffset target)) (byteAlignment 8))
          young <- emitValue "young" I1 (Compare LtU I64 (typedOperand offset) (typedOperand bytes))
          terminate (Branch (typedOperand young) (Target placeLabel []) (Target otherLabel []))
          beginBlock placeLabel []
          branchWith $ do
            let Typed header' headerType = infoHeader (ctxEnv ctx) info
            storeSlot HeapRegion headerType header' thunk 0
            initializeFields ctx env (Typed thunk Ptr) Nothing node
            -- The rest of the thunk becomes zero words, as in aihc_update. A
            -- walk of the nursery reads each other word as a header.
            forM_ [nodeWords (envThunkLayout (ctxEnv ctx)) node .. thunkWords - 1] $ \index ->
              storeSlot HeapRegion I64 (OperandLiteral (LitInt 0)) thunk (toInteger (8 * index))
            tagged <- tagPointer tag (Typed thunk Ptr)
            continueTransfer continuation [tagged]
  otherLabel <- freshLabel "update_other"
  case place of
    [thunkValue, continuationValue] -> do
      thunk <- pointerValue ctx env thunkValue
      continuation <- pointerValue ctx env continuationValue
      replace thunk continuation otherLabel
      beginColdBlock otherLabel []
      result <- allocated
      update <- requireHelper HelperCpsUpdate
      context <- currentContext
      terminate (TailCall update (contextOperands context <> [continuation, thunk, typedOperand result]))
    [frameValue] -> do
      frame <- pointerValue ctx env frameValue
      -- The first frame of a stack chunk is a forward frame, which names
      -- the update frame.
      updateLabel <- freshLabel "update_frame"
      Typed updateWord updateType <- updateFrameWord
      -- The code address of a frame that a pause processed is different. The
      -- other branch is correct for each frame.
      word <- if updateType == Code then loadSlot StackRegion "code" Code frame 0 else loadObjectInfo StackRegion frame
      isUpdate <- emitValue "update" I1 (Compare Eq updateType (typedOperand word) updateWord)
      terminate (Branch (typedOperand isUpdate) (Target updateLabel []) (Target otherLabel []))
      beginBlock updateLabel []
      continuation <- loadSlot StackRegion "parent" Ptr frame 8
      thunk <- loadSlot StackRegion "thunk" Ptr frame 16
      replace (typedOperand thunk) (typedOperand continuation) otherLabel
      beginColdBlock otherLabel []
      result <- allocated
      continueTransfer frame [result]
    _ -> failWith (LowerUnsupportedExpression "internal: the place of an update has one or two values")

-- | The slow branch of 'compileForce' in a program with an enumeration. It
-- pushes the frame of the continuation and calls the function that enters
-- the thunks of the evaluation.
compileForceDispatch :: FunctionCtx -> FunctionName -> Context -> Operand -> Typed -> Symbol -> [Typed] -> LowerM ()
compileForceDispatch ctx entry context object info helper fields = do
  enter <- functionTarget (ctxEnv ctx) entry
  enterLabel <- freshLabel "force_enter"
  helperLabel <- freshLabel "force_helper"
  (end, fits) <- forcedFramesFit (EvalEnter entry) context (length fields)
  terminate (Branch (typedOperand fits) (Target enterLabel []) (Target helperLabel []))
  beginColdBlock helperLabel []
  target <- targetM
  words' <- mapM (helperWord target) fields
  terminate (TailCall helper (contextOperands context <> (object : typedOperand info : words')))
  beginBlock enterLabel []
  let stack = contextStack context
  storeSlot StackRegion (typedType info) (typedOperand info) stack 0
  forM_ (zip [1 :: Int ..] fields) $ \(index, field) ->
    storeSlot StackRegion (typedType field) (typedOperand field) stack (toInteger (8 * index))
  terminate (TailCall enter (contextOperands context {contextStack = typedOperand end} <> inParameterOrder (ctxEnv ctx) entry [object, stack]))

-- | The slow branch of 'compileForce' with the fast paths of evaluation:
-- the direct entry of a thunk that no thread claimed, and the helper for
-- any other object.
compileForceEntry :: GrinEvalUpdate -> Context -> Operand -> Typed -> Symbol -> [Typed] -> (Typed, Typed) -> LowerM ()
compileForceEntry update context object info helper fields (headerWord, header) = do
  thunkLabel <- freshLabel "force_thunk"
  stackLabel <- freshLabel "force_stack"
  enterLabel <- freshLabel "force_enter"
  helperLabel <- freshLabel "force_helper"
  -- A heap forwarding header has bit one alone, but no mutator sees it.
  -- Both claim states set bit zero. The object-kind check follows this test.
  tag <- emitValue "tag" I64 (Binary And I64 (typedOperand headerWord) (OperandLiteral (LitInt 1)))
  unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
  terminate (Branch (typedOperand unclaimed) (Target thunkLabel []) (Target helperLabel []))
  beginBlock thunkLabel []
  kind <- loadInfoByte "kind" (typedOperand header) infoObjectKindByte
  isThunk <- emitValue "thunk" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectThunk))))
  terminate (Branch (typedOperand isThunk) (Target stackLabel []) (Target helperLabel []))
  beginBlock stackLabel []
  (end, fits) <- forcedFramesFit update context (length fields)
  terminate (Branch (typedOperand fits) (Target enterLabel []) (Target helperLabel []))
  beginColdBlock helperLabel []
  target <- targetM
  words' <- mapM (helperWord target) fields
  terminate (TailCall helper (contextOperands context <> (object : typedOperand info : words')))
  beginBlock enterLabel []
  enterForced update context object info fields header (typedOperand end)

-- | One check for the frame of a continuation with the given number of
-- fields and the update frame. The results are the stack pointer after the two
-- frames, and whether they fit in the stack chunk and the heap pointer is not
-- above the heap limit.
forcedFramesFit :: GrinEvalUpdate -> Context -> Int -> LowerM (Typed, Typed)
forcedFramesFit update context fieldCount = do
  let updateWords = case update of
        EvalUpdate -> 3
        EvalSingleEntry -> 0
        EvalEnter _ -> 0
  end <- emitValue "sp" Ptr (PtrAdd (contextStack context) (OperandLiteral (LitInt (8 * toInteger (1 + fieldCount + updateWords)))))
  stackLimit <- loadStackLimit context
  stackFits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
  -- The entry of a thunk is a safepoint, as in GHC. A tick or an
  -- interrupt stores zero to the heap limit, and the helper then reaches
  -- the entry check of the evaluation helper, where the thread can
  -- switch or take an asynchronous exception and continue later. A function
  -- that enters thunks has this test. See 'enterThunkChecks'.
  case update of
    EvalEnter _ -> pure (end, stackFits)
    _ -> do
      heapLimit <- loadHeapLimit context
      heapFits <- emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
      fits <- emitValue "fits" I1 (Binary And I1 (typedOperand stackFits) (typedOperand heapFits))
      pure (end, fits)

-- | Push the frame of a continuation with the given first word and fields,
-- push the update frame, and enter a thunk that no thread claimed. The frames
-- fit, and the last operand is the stack pointer after them. See
-- 'forcedFramesFit'.
enterForced :: GrinEvalUpdate -> Context -> Operand -> Typed -> [Typed] -> Typed -> Operand -> LowerM ()
enterForced update context object info fields header end = do
  let frameWords = 1 + length fields
      stack = contextStack context
  storeSlot StackRegion (typedType info) (typedOperand info) stack 0
  forM_ (zip [0 :: Int ..] fields) $ \(index, field) ->
    storeSlot StackRegion (typedType field) (typedOperand field) stack (toInteger (8 * (index + 1)))
  continuation <- case update of
    EvalSingleEntry -> pure stack
    EvalEnter _ -> pure stack
    EvalUpdate -> do
      Typed updateWord updateType <- updateFrameWord
      frame <- typedOperand <$> emitValue "update" Ptr (PtrAdd stack (OperandLiteral (LitInt (8 * toInteger frameWords))))
      storeSlot StackRegion updateType updateWord frame 0
      storeSlot StackRegion Ptr stack frame 8
      storeSlot StackRegion Ptr object frame 16
      pure frame
  entry <- loadInfoCode "entry" (typedOperand header) infoBackendEntryIndex
  terminate
    ( TailCallIndirect
        (typedOperand entry)
        (contextOperands context {contextStack = end} <> [object, continuation])
        (Signature (contextTypes <> [Ptr, Ptr]) [] AihcConvention)
    )

functionTarget :: LowerEnv -> FunctionName -> LowerM Symbol
functionTarget env name = maybe (failWith (LowerMissingFunction name)) pure (Map.lookup name (envFunctionSymbols env))
