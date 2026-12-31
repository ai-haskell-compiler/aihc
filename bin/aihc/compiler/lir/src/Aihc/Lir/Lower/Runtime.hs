{-# LANGUAGE OverloadedStrings #-}

-- | The bodies of the helper functions, and the unit that a runtime shares.
module Aihc.Lir.Lower.Runtime
  ( runLower,
    runtimeLirUnit,
    runtimeShapeItems,
    generateHelper,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..), continuationFrameKindCode)
import Aihc.Grin.Gc (GcGrinProgram, entryGcProgram, gcGrinProgram)
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (FrameWord (..), LowerError (..), LowerOptions (..), LowerTarget (..), ModuleSettings (..), UnitKind (..), defaultModuleSettings, libraryOptions)
import Aihc.Lir.Lower.Layout (ApplyShape, capabilityReplaySlotsOffset, enterStubSymbol, finishedSymbol, headerPointerTag, infoBackendEntryIndex, infoFrameKindByte, infoNeedsEvalByte, infoNextOffset, infoObjectKindByte, infoRemainingArityByte, needsEvalEnter, needsEvalFollow, runtimeObjectClosure, runtimeObjectIndirection, slotAddress)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Monad (Context (..), Helper (..), LowerM, LowerState (..), LowerUnit (..), Typed (..), UnitState (..), beginBlock, beginColdBlock, contextOperands, contextTypes, emit, emitValue, externItems, failWith, finishFunction, fresh, freshContext, freshLabel, getsUnit, pointerTagsM, setContext, targetM, terminate, wordType)
import Aihc.Lir.Lower.BuildEnv (initialLowerState, lowerEnvironment)
import Aihc.Lir.Lower.Helper (applyFrameInfoSymbol, firstWordType, helperSymbol, requireHelper, runtimeShapeHelpers, sharedWithEnumeration)
import Aihc.Lir.Lower.Object (callRuntime, capabilityOperand, chunkEnd, eraWords, heapInfoTable, loadContext, loadHeapContext, loadHeapLimit, loadInfoByte, loadInfoCode, loadInfoFieldCount, loadObjectInfo, loadPointerTag, loadSlot, loadSlotDependent, loadStackLimit, pointerAddress, storeContext, storeEra, storeSlot)
import Aihc.Lir.Lower.Transfer (jumpToFrame, resumeTransfer)
import Aihc.Lir.Lower.Info (ContinuationSpec (..), continuationInfoItems, frameWord)
import Aihc.Lir.Lower.Allocate (pushStackFrame)
import Aihc.Lir.Lower.Force (compileEvaluated, enterClosure, enterForced, enumeratedEntry, forcedFramesFit)
import Aihc.Lir.Resolve (mergeDeclarations, renderLoadError)
import Aihc.Lir.Syntax
import Control.Monad (foldM, forM, forM_, unless, when)
import Control.Monad.Trans.State.Strict (runStateT)
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | Run a lowering action for one program and collect the emitted items, the
-- shared helpers, and the extern declarations.
runLower :: LowerOptions -> GcGrinProgram -> (LowerUnit -> LowerM value) -> Either LowerError (value, [Item])
runLower options gcProgram action = do
  let env = lowerEnvironment options gcProgram
  (value, final) <- runStateT (action (LowerUnit env (gcGrinProgram gcProgram)) <* generateHelpers env Set.empty) (initialLowerState options env gcProgram)
  pure (value, externItems (stateUnit final) <> reverse (stateItemsRev final))

-- | A Lir unit of the runtime as a build compiles it, from the unit that the
-- source files give. The flag is 'moduleHeapEras'. The unit with the
-- evaluation helpers also gets the 'runtimeShapeHelpers'.
runtimeLirUnit :: LowerTarget -> Bool -> Module -> Either LowerError Module
runtimeLirUnit target heapEras lirModule
  | definesEval lirModule = do
      helpers <- runtimeShapeItems target heapEras
      let Module items = unit'
      Module <$> either (Left . LowerUnsupportedExpression . T.pack . renderLoadError) Right (mergeDeclarations (items <> helpers))
  | otherwise = pure unit'
  where
    unit' = frameWordRuntimeUnit target . pointerTagsRuntimeUnit target $ (if heapEras then heapErasRuntimeUnit lirModule else lirModule)
    definesEval (Module items) = helperSymbol HelperEval `elem` [functionName function | ItemFunction function <- items]

-- | The code of the 'runtimeShapeHelpers' with the declarations that it
-- needs. The flag is 'moduleHeapEras'.
runtimeShapeItems :: LowerTarget -> Bool -> Either LowerError [Item]
runtimeShapeItems target heapEras = do
  gcProgram <- either (Left . LowerCpsError . T.pack . show) Right entryGcProgram
  let options = libraryOptions target defaultModuleSettings {moduleHeapEras = heapEras}
  snd <$> runLower options gcProgram (\(LowerUnit env _) -> mapM_ (generateHelper env) (Set.toAscList runtimeShapeHelpers))

-- | A runtime Lir unit of a build with 'moduleHeapEras'. Its constant
-- @AIHC_ERA_WORDS@ becomes one, so the runtime units give each heap object
-- its era word, as the C runtime and the compiled code do. See
-- core-libs/aihc-rts/native/aihc_constants.lir.
heapErasRuntimeUnit :: Module -> Module
heapErasRuntimeUnit (Module items) = Module (map withEraWord items)
  where
    withEraWord item = case item of
      ItemConstant constant
        | constantName constant == Symbol "AIHC_ERA_WORDS" -> ItemConstant constant {constantValue = ConstantInt 1}
      _ -> item

-- | A runtime Lir unit with the frames of the target. The source has the
-- frames of 'FrameWordCode', but @AIHC_FRAME_CODE@ is zero there.
--
-- With 'FrameWordCode', the constant becomes one, and the code of the forward
-- frame gets the 'lowerForwardedValues'. With 'FrameWordInfo', no function
-- names its info table, and the unit has no code for the forward frame.
frameWordRuntimeUnit :: LowerTarget -> Module -> Module
frameWordRuntimeUnit target (Module items) = Module $ case lowerFrameWord target of
  FrameWordCode -> map withCode items
  FrameWordInfo -> mapMaybe withInfo items
  where
    forwardEntry = Symbol "aihc_lir_chunk_forward_entry"
    withCode item = case item of
      ItemConstant constant
        | constantName constant == Symbol "AIHC_FRAME_CODE" -> ItemConstant constant {constantValue = ConstantInt 1}
      ItemFunction function
        | functionName function == forwardEntry ->
            ItemFunction
              function
                { functionParameters = functionParameters function <> forwarded,
                  functionBlocks = [block {blockTerminator = forward (blockTerminator block)} | block <- functionBlocks function]
                }
      _ -> item
    withInfo item = case item of
      ItemFunction function
        | functionName function == forwardEntry -> Nothing
        | otherwise -> Just (ItemFunction function {functionInfo = Nothing})
      ItemData object -> Just (ItemData object {dataFields = [if field == DataCode (Just forwardEntry) then DataCode Nothing else field | field <- dataFields object]})
      _ -> Just item
    forwarded = [(Var ("value_" <> T.pack (show index)), ty) | (index, ty) <- zip [1 :: Int ..] (lowerForwardedValues target)]
    forward terminator = case terminator of
      TailCallIndirect code arguments signature ->
        TailCallIndirect code (arguments <> map (OperandVar . fst) forwarded) signature {signatureParameters = signatureParameters signature <> map snd forwarded}
      _ -> terminator

-- | A runtime Lir unit of a target with pointer tags. See
-- core-libs/aihc-rts/native/aihc_constants.lir.
pointerTagsRuntimeUnit :: LowerTarget -> Module -> Module
pointerTagsRuntimeUnit target lirModule@(Module items)
  | lowerPointerTags target = Module (map withTags items)
  | otherwise = lirModule
  where
    withTags item = case item of
      ItemConstant constant
        | constantName constant == Symbol "AIHC_POINTER_TAG_BITS" -> ItemConstant constant {constantValue = ConstantInt headerPointerTag}
        | constantName constant == Symbol "AIHC_POINTER_ADDRESS_BITS" -> ItemConstant constant {constantValue = ConstantInt (negate (headerPointerTag + 1))}
      _ -> item

-- Helpers

-- | Generate every requested helper. A helper can request further helpers,
-- so repeat until no request is new.
generateHelpers :: LowerEnv -> Set Helper -> LowerM ()
generateHelpers env done = do
  requested <- getsUnit unitHelpers
  let pending = Set.toAscList (requested `Set.difference` done)
  unless (null pending) $ do
    mapM_ (generateHelper env) pending
    generateHelpers env (done `Set.union` Set.fromList pending)

generateHelper :: LowerEnv -> Helper -> LowerM ()
generateHelper env helper =
  case helper of
    -- The exit function records that the capability halted and returns to the
    -- function that started the capability.
    HelperExit -> do
      beginBlock (Label "entry") []
      when (lowerUnitKind (envOptions env) == ExecutableUnit) $
        emit [] (Store I64 (OperandLiteral (LitInt 1)) (byteAddress (OperandLiteral (LitSymbol finishedSymbol)) 0) (byteAlignment 8))
      terminate (Return [])
      finishFunction symbol Internal [] [] AihcConvention
    HelperContinue shape -> do
      (context, contextParameters) <- freshContext
      continuation <- fresh "continuation"
      values <- forM shape $ \ty -> (,ty) <$> fresh "value"
      beginBlock (Label "entry") []
      terminate (Jump (Target (Label "loop") [OperandVar continuation]))
      current <- fresh "current"
      beginBlock (Label "loop") [(current, Ptr)]
      header <- loadHeader StackRegion (OperandVar current)
      -- A continuation is never an indirection, because frames live on
      -- thread stacks and only a thunk is updated. The one frame without an
      -- entry is a forward frame, which passes the values to its parent,
      -- so a null entry is the only check.
      entry <- loadInfoCode "entry" header infoBackendEntryIndex
      isForward <- emitValue "forward" I1 (Compare Eq Code (typedOperand entry) (OperandLiteral LitNull))
      terminate (Branch (typedOperand isForward) (Target (Label "forward") []) (Target (Label "enter") []))
      beginColdBlock (Label "forward") []
      frame <- loadInfoByte "frame" header infoFrameKindByte
      isForwardFrame <- emitValue "forward_frame" I1 (Compare Eq I64 (typedOperand frame) (OperandLiteral (LitInt (toInteger (continuationFrameKindCode (Just ContinuationFrameForward))))))
      terminate (Branch (typedOperand isForwardFrame) (Target (Label "parent") []) (Target (Label "invalid") []))
      beginColdBlock (Label "parent") []
      parent <- loadSlot StackRegion "parent" Ptr (OperandVar current) 8
      terminate (Jump (Target (Label "loop") [typedOperand parent]))
      beginColdBlock (Label "invalid") []
      terminate (Trap "continuation has no entry")
      beginBlock (Label "enter") []
      -- Entering a frame pops it and every frame above it: the frame is
      -- the new stack pointer. The stack pointer is a value of its own, so
      -- the frame can stay in the register of the object argument and only
      -- the copy moves.
      stack <- emitValue "sp" Ptr (PtrAdd (OperandVar current) (OperandLiteral (LitInt 0)))
      stackLimit <- chunkEnd (OperandVar current)
      -- A frame in a lower chunk than the stack pointer was in makes that
      -- chunk young again: new frames go above it. The runtime then sets
      -- the stack limit to the end of that chunk. See aihc_stack_enter_chunk.
      currentLimit <- loadStackLimit context
      sameChunk <- emitValue "same_chunk" I1 (Compare Eq Ptr stackLimit currentLimit)
      enterFrame <- freshLabel "enter_frame"
      enterChunk <- freshLabel "enter_chunk"
      terminate (Branch (typedOperand sameChunk) (Target enterFrame []) (Target enterChunk []))
      beginColdBlock enterChunk []
      capability <- capabilityOperand context
      _ <- callRuntime "aihc_stack_enter_chunk" [Ptr, Ptr] [] [capability, OperandVar current]
      terminate (Jump (Target enterFrame []))
      beginBlock enterFrame []
      let entered = context {contextStack = typedOperand stack}
      terminate
        ( TailCallIndirect
            (typedOperand entry)
            (contextOperands entered <> (OperandVar current : [OperandVar var | (var, _) <- values]))
            (Signature (contextTypes <> (Ptr : shape)) [] AihcConvention)
        )
      finishFunction symbol Internal (contextParameters <> ((continuation, Ptr) : values)) [] AihcConvention
    HelperApply [shape] -> do
      target <- targetM
      let word = toInteger (lowerWordSize target)
      (context, contextParameters) <- freshContext
      function <- fresh "function"
      continuation <- fresh "continuation"
      values <- forM shape $ \(ty, _) -> (,ty) <$> fresh "value"
      beginBlock (Label "entry") []
      arguments <- if null shape then pure (OperandLiteral LitNull) else typedOperand <$> emitValue "arguments" Ptr (StackAlloc (toInteger (8 * length shape)) (byteAlignment 8))
      continuationSlot <- typedOperand <$> emitValue "slot" Ptr (StackAlloc word (wordAlignment 1))
      terminate (Jump (Target (Label "loop") [OperandVar function]))
      current <- fresh "current"
      beginBlock (Label "loop") [(current, Ptr)]
      object <- pointerAddress (OperandVar current)
      header <- loadHeapHeader object
      kind <- loadInfoByte "kind" header infoObjectKindByte
      isIndirection <- emitValue "indirection" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt runtimeObjectIndirection)))
      terminate (Branch (typedOperand isIndirection) (Target (Label "indirection") []) (Target (Label "apply") []))
      beginBlock (Label "indirection") []
      next <- loadSlot HeapRegion "next" Ptr object 8
      terminate (Jump (Target (Label "loop") [typedOperand next]))
      beginBlock (Label "apply") []
      arity <- loadInfoByte "arity" header infoRemainingArityByte
      isClosure <- emitValue "closure" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectClosure))))
      isSaturated <- emitValue "saturated" I1 (Compare Eq I64 (typedOperand arity) (OperandLiteral (LitInt 1)))
      isFast <- emitValue "fast" I1 (Binary And I1 (typedOperand isClosure) (typedOperand isSaturated))
      terminate (Branch (typedOperand isFast) (Target (Label "fast") []) (Target (Label "other") []))
      beginBlock (Label "other") []
      isPartial <- emitValue "partial" I1 (Compare GtU I64 (typedOperand arity) (OperandLiteral (LitInt 1)))
      takesMore <- emitValue "takes_more" I1 (Binary And I1 (typedOperand isClosure) (typedOperand isPartial))
      terminate (Branch (typedOperand takesMore) (Target (Label "partial") []) (Target (Label "slow") []))
      beginBlock (Label "partial") []
      applyPartial env context object (OperandVar continuation) header 1 values (Label "slow")
      beginBlock (Label "fast") []
      let supplied = [OperandVar var | (var, _) <- values]
      case enumeratedEntry env shape of
        Just entry -> enterClosure env context entry (OperandVar current) (OperandVar continuation) supplied
        Nothing
          | isJust (envEnumeration env) -> terminate (Trap "the program has no closure for this application")
          | otherwise -> do
              entry <- loadInfoCode "entry" header infoBackendEntryIndex
              terminate
                ( TailCallIndirect
                    (typedOperand entry)
                    (contextOperands context <> (OperandVar current : OperandVar continuation : supplied))
                    (Signature (contextTypes <> (Ptr : Ptr : map fst shape)) [] AihcConvention)
                )
      beginBlock (Label "slow") []
      forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
        storeSlot AnyRegion ty (OperandVar var) arguments (toInteger (8 * index))
      capability <- capabilityOperand context
      applySlow capability context current continuation continuationSlot arguments 1 (length shape)
      finishFunction symbol linkage (contextParameters <> ((function, Ptr) : (continuation, Ptr) : values)) [] AihcConvention
    -- Several groups, as the eval/apply model of GHC does it. A closure
    -- whose remaining arity equals the group count takes every value in its
    -- entry. A closure that takes k < n groups gets the first k groups, and
    -- a frame that holds the other groups becomes its continuation. Any
    -- other function goes to the runtime, which builds one partial
    -- application.
    HelperApply groups -> do
      target <- targetM
      let word = toInteger (lowerWordSize target)
          count = length groups
      (context, contextParameters) <- freshContext
      function <- fresh "function"
      continuation <- fresh "continuation"
      valueGroups <- forM groups (mapM (\(ty, _) -> (,ty) <$> fresh "value"))
      let values = concat valueGroups
      beginBlock (Label "entry") []
      arguments <- if null values then pure (OperandLiteral LitNull) else typedOperand <$> emitValue "arguments" Ptr (StackAlloc (toInteger (8 * length values)) (byteAlignment 8))
      continuationSlot <- typedOperand <$> emitValue "slot" Ptr (StackAlloc word (wordAlignment 1))
      terminate (Jump (Target (Label "loop") [OperandVar function]))
      current <- fresh "current"
      beginBlock (Label "loop") [(current, Ptr)]
      object <- pointerAddress (OperandVar current)
      header <- loadHeapHeader object
      kind <- loadInfoByte "kind" header infoObjectKindByte
      isIndirection <- emitValue "indirection" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt runtimeObjectIndirection)))
      terminate (Branch (typedOperand isIndirection) (Target (Label "indirection") []) (Target (Label "apply") []))
      beginBlock (Label "indirection") []
      next <- loadSlot HeapRegion "next" Ptr object 8
      terminate (Jump (Target (Label "loop") [typedOperand next]))
      beginBlock (Label "apply") []
      isClosure <- emitValue "closure" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectClosure))))
      terminate (Branch (typedOperand isClosure) (Target (Label "arity") []) (Target (Label "slow") []))
      beginBlock (Label "arity") []
      arity <- loadInfoByte "arity" header infoRemainingArityByte
      terminate
        ( Switch
            I64
            (typedOperand arity)
            ( SwitchCase (toInteger count) (Target (Label "exact") [])
                : [SwitchCase (toInteger taken) (Target (overLabel (if isJust (envEnumeration env) then 1 else taken)) []) | taken <- [1 .. count - 1]]
            )
            (Just (Target (Label "more") []))
        )
      beginBlock (Label "more") []
      takesMore <- emitValue "takes_more" I1 (Compare GtU I64 (typedOperand arity) (OperandLiteral (LitInt (toInteger count))))
      terminate (Branch (typedOperand takesMore) (Target (Label "partial") []) (Target (Label "slow") []))
      beginBlock (Label "partial") []
      applyPartial env context object (OperandVar continuation) header count values (Label "slow")
      let enter supplied = do
            entry <- loadInfoCode "entry" header infoBackendEntryIndex
            pure $ \entered into ->
              terminate
                ( TailCallIndirect
                    (typedOperand entry)
                    (contextOperands entered <> (OperandVar current : into : [OperandVar var | (var, _) <- supplied]))
                    (Signature (contextTypes <> (Ptr : Ptr : map snd supplied)) [] AihcConvention)
                )
          -- The functions of an enumeration take one group. Thus an
          -- application of several groups applies them one after the other.
          -- The alternatives of compiled code take several groups at once,
          -- and this path is for the other applications.
          enterFirst supplied = do
            first <- requireHelper (HelperApply (take 1 groups))
            pure $ \entered into ->
              terminate (TailCall first (contextOperands entered <> (OperandVar current : into : [OperandVar var | (var, _) <- supplied])))
          enumerated = isJust (envEnumeration env)
          over taken = do
            beginBlock (overLabel taken) []
            let (supplied, held) = splitAt taken valueGroups
            call <- (if enumerated then enterFirst else enter) (concat supplied)
            applyOverSaturated context (OperandVar continuation) held (drop taken groups) call
      beginBlock (Label "exact") []
      if enumerated
        then terminate (Jump (Target (overLabel 1) []))
        else do
          call <- enter values
          call context (OperandVar continuation)
      if enumerated then over 1 else mapM_ over [1 .. count - 1]
      beginBlock (Label "slow") []
      forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
        storeSlot AnyRegion ty (OperandVar var) arguments (toInteger (8 * index))
      capability <- capabilityOperand context
      applySlow capability context current continuation continuationSlot arguments count (length values)
      finishFunction symbol linkage (contextParameters <> ((function, Ptr) : (continuation, Ptr) : values)) [] AihcConvention
    -- The frame applies the function that arrives to the groups it holds,
    -- with the parent as the continuation.
    HelperApplyFrame groups -> do
      continuationInfoItems (ContinuationSpec (applyFrameInfoSymbol groups) symbol ((Ptr, True) : concat groups) [Ptr] ContinuationFrameNormal)
      (context, contextParameters) <- freshContext
      parent <- fresh "parent"
      values <- forM (concat groups) $ \(ty, _) -> (,ty) <$> fresh "value"
      applied <- fresh "applied"
      beginBlock (Label "entry") []
      apply <- requireHelper (HelperApply groups)
      terminate (TailCall apply (contextOperands context <> (OperandVar applied : OperandVar parent : [OperandVar var | (var, _) <- values])))
      finishFunction symbol Internal (contextParameters <> ((parent, Ptr) : values <> [(applied, Ptr)])) [] AihcConvention
    -- The roots are the arguments that the replay info table names. Every
    -- other argument does not move. The function makes its reservation again
    -- when it runs.
    HelperCollectReplay shape -> do
      target <- targetM
      (context, contextParameters) <- freshContext
      values <- forM shape $ \ty -> (,ty) <$> fresh "value"
      info <- fresh "info"
      code <- fresh "code"
      srt <- fresh "srt"
      words' <- fresh "words"
      beginBlock (Label "entry") []
      capability <- capabilityOperand context
      let slots = capabilityReplaySlotsOffset target
      emit [] (Store Code (OperandVar code) (slotAddress AnyRegion capability slots) (byteAlignment 8))
      forM_ (zip [1 :: Int ..] values) $ \(index, (value, ty)) ->
        storeSlot AnyRegion ty (OperandVar value) capability (slots + toInteger (8 * index))
      storeContext capability context
      -- The runtime gives a resumption when a tick or an asynchronous
      -- exception waits for this thread. It then put the slots into a
      -- replay closure, which holds the state of the function so it can
      -- continue later.
      resume <- callRuntime "aihc_heap_collect_replay" [Ptr, I64, Ptr, Ptr] [Ptr] [capability, OperandVar words', OperandVar srt, OperandVar info]
      suspended <- emitValue "suspended" I1 (Compare Ne Ptr resume (OperandLiteral LitNull))
      suspendLabel <- freshLabel "suspend"
      enterLabel <- freshLabel "enter"
      terminate (Branch (typedOperand suspended) (Target suspendLabel []) (Target enterLabel []))
      beginColdBlock suspendLabel []
      resumeTransfer capability resume
      beginBlock enterLabel []
      -- The runtime can continue the stack in the next chunk.
      collected <- loadContext capability
      enter <- requireHelper (HelperReplayEntry shape)
      terminate (TailCall enter (contextOperands collected))
      finishFunction symbol linkage (contextParameters <> values <> [(code, Code), (srt, Ptr), (words', I64), (info, Ptr)]) [] AihcConvention
    HelperReplayEntry shape -> do
      target <- targetM
      (context, contextParameters) <- freshContext
      beginBlock (Label "entry") []
      capability <- capabilityOperand context
      let slots = capabilityReplaySlotsOffset target
      arguments <- forM (zip [1 :: Int ..] shape) $ \(index, ty) ->
        typedOperand <$> loadSlot AnyRegion "argument" ty capability (slots + toInteger (8 * index))
      code <- emitValue "code" Code (Load Code (slotAddress AnyRegion capability slots) (byteAlignment 8))
      terminate (TailCallIndirect (typedOperand code) (contextOperands context <> arguments) (Signature (contextTypes <> shape) [] AihcConvention))
      finishFunction symbol linkage contextParameters [] AihcConvention
    HelperEvaluated -> do
      (context, contextParameters) <- freshContext
      value <- fresh "value"
      continuation <- fresh "continuation"
      beginBlock (Label "entry") []
      setContext context
      compileEvaluated (OperandVar value) (OperandVar continuation)
      finishFunction symbol linkage (contextParameters <> [(value, Ptr), (continuation, Ptr)]) [] AihcConvention
    HelperPushEval shape -> do
      (context, contextParameters) <- freshContext
      value <- fresh "value"
      info <- fresh "info"
      fields <- forM shape $ \ty -> (,ty) <$> fresh "field"
      beginBlock (Label "entry") []
      pushEval HelperEvalSlow context value info fields
      finishFunction symbol linkage (contextParameters <> [(value, Ptr), (info, infoType)] <> fields) [] AihcConvention
    -- See 'compileForce'.
    HelperForce update shape -> do
      (context, contextParameters) <- freshContext
      value <- fresh "value"
      info <- fresh "info"
      fields <- forM shape $ \ty -> (,ty) <$> fresh "field"
      beginBlock (Label "entry") []
      -- A thunk that no thread claimed is the usual object. The byte is read
      -- without a mask of the header, as in 'compileIfWhnfWith'. A header
      -- with a tag bit does not give the byte of such a thunk.
      thunkLabel <- freshLabel "force_thunk"
      enterLabel <- freshLabel "force_enter"
      otherLabel <- freshLabel "force_other"
      headerWord <- loadSlotDependent HeapRegion "header_word" I64 (OperandVar value) 0
      header <- emitValue "header" Ptr (PtrFromInt (typedOperand headerWord))
      needsEval <- loadInfoByte "needs_eval" (typedOperand header) infoNeedsEvalByte
      isThunk <- emitValue "thunk" I1 (Compare Eq I64 (typedOperand needsEval) (OperandLiteral (LitInt needsEvalEnter)))
      terminate (Branch (typedOperand isThunk) (Target thunkLabel []) (Target otherLabel []))
      beginBlock thunkLabel []
      (framesEnd, framesFit) <- forcedFramesFit update context (length shape)
      terminate (Branch (typedOperand framesFit) (Target enterLabel []) (Target otherLabel []))
      beginBlock enterLabel []
      enterForced update context (OperandVar value) (Typed (OperandVar info) infoType) [Typed (OperandVar field) ty | (field, ty) <- fields] header (typedOperand framesEnd)
      beginBlock otherLabel []
      -- An evaluated thunk and an indirection give field zero. If that object
      -- is a value and the frame fits, the helper pushes the frame and enters
      -- it. The states of a thunk, the fence, and the safepoint are as in
      -- @aihc_lir_eval.
      followLabel <- freshLabel "force_follow"
      valueLabel <- freshLabel "force_value"
      returnLabel <- freshLabel "force_return"
      evalLabel <- freshLabel "force_eval"
      follows <- emitValue "follows" I1 (Compare Eq I64 (typedOperand needsEval) (OperandLiteral (LitInt needsEvalFollow)))
      terminate (Branch (typedOperand follows) (Target followLabel []) (Target evalLabel []))
      beginBlock followLabel []
      emit [] (Fence Acquire)
      word <- loadSlotDependent HeapRegion "word" Ptr (OperandVar value) 8
      -- A pointer with a tag is a value, and its header is not at offset zero.
      -- A value without a tag needs one, which the evaluation helper computes.
      tags <- pointerTagsM
      isValue <-
        if tags
          then do
            wordTag <- loadPointerTag (typedOperand word)
            emitValue "word_tagged" I1 (Compare Ne I64 (typedOperand wordTag) (OperandLiteral (LitInt 0)))
          else do
            wordHeaderWord <- loadSlotDependent HeapRegion "header_word" I64 (typedOperand word) 0
            wordHeader <- emitValue "header" Ptr (PtrFromInt (typedOperand wordHeaderWord))
            wordNeedsEval <- loadInfoByte "needs_eval" (typedOperand wordHeader) infoNeedsEvalByte
            emitValue "value" I1 (Compare Eq I64 (typedOperand wordNeedsEval) (OperandLiteral (LitInt 0)))
      terminate (Branch (typedOperand isValue) (Target valueLabel []) (Target evalLabel []))
      beginBlock valueLabel []
      let stack = contextStack context
      end <- emitValue "sp" Ptr (PtrAdd stack (OperandLiteral (LitInt (8 * toInteger (1 + length shape)))))
      stackLimit <- loadStackLimit context
      stackFits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
      heapLimit <- loadHeapLimit context
      heapFits <- emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
      fits <- emitValue "fits" I1 (Binary And I1 (typedOperand stackFits) (typedOperand heapFits))
      terminate (Branch (typedOperand fits) (Target returnLabel []) (Target evalLabel []))
      beginBlock returnLabel []
      storeSlot StackRegion infoType (OperandVar info) stack 0
      forM_ (zip [1 :: Int ..] fields) $ \(index, (field, ty)) ->
        storeSlot StackRegion ty (OperandVar field) stack (toInteger (8 * index))
      frameEntry <- if infoType == Code then pure (OperandVar info) else typedOperand <$> loadInfoCode "entry" (OperandVar info) infoBackendEntryIndex
      jumpToFrame frameEntry context stack [word]
      beginBlock evalLabel []
      pushEval (if update == EvalSingleEntry then HelperEvalSingleEntry else HelperEval) context value info fields
      finishFunction symbol linkage (contextParameters <> [(value, Ptr), (info, infoType)] <> fields) [] AihcConvention
    _ -> failWith (LowerUnsupportedExpression "internal: shared helper requested a local definition")
  where
    symbol = helperSymbol helper
    infoType = firstWordType (lowerTarget (envOptions env))
    -- The runtime unit exports the shapes that it has for all modules.
    linkage
      | isJust (envEnumeration env) && not (sharedWithEnumeration helper) = Internal
      | helper `Set.member` runtimeShapeHelpers = Export
      | otherwise = Internal
    loadHeader region object = typedOperand <$> loadObjectInfo region object
    loadHeapHeader object = do
      word <- loadSlot HeapRegion "header_word" I64 object 0
      typedOperand <$> heapInfoTable env (typedOperand word)
    pushEval helperEval context value info fields = do
      -- The first field of the frame is its parent continuation.
      let given = case fields of
            (field, _) : _ -> OperandVar field
            [] -> OperandLiteral LitNull
      (frame, parent, pushed) <- pushStackFrame context (1 + length fields) given
      storeSlot StackRegion infoType (OperandVar info) frame 0
      forM_ (zip [0 :: Int ..] fields) $ \(index, (field, ty)) ->
        storeSlot StackRegion ty (if index == 0 then parent else OperandVar field) frame (toInteger (8 * (index + 1)))
      eval <- requireHelper helperEval
      terminate (TailCall eval (contextOperands pushed <> [OperandVar value, frame]))
    overLabel taken = Label ("over_" <> T.pack (show taken))

-- | The slow path of an apply helper: the runtime applies the function to
-- the values in the argument array, and the result goes to the continuation
-- the runtime leaves in the continuation slot. The runtime can allocate and
-- collect, so the capability gets the context first.
applySlow :: Operand -> Context -> Var -> Var -> Operand -> Operand -> Int -> Int -> LowerM ()
applySlow capability context current continuation continuationSlot arguments groups count = do
  -- The continuation slot is a C pointer variable, not a heap slot.
  emit [] (Store Ptr (OperandVar continuation) (byteAddress continuationSlot 0) (wordAlignment 1))
  storeContext capability context
  applied <- callRuntime "aihc_apply_slow" [Ptr, Ptr, I64, I64, Ptr, Ptr] [Ptr] [capability, OperandVar current, OperandLiteral (LitInt (toInteger groups)), OperandLiteral (LitInt (toInteger count)), arguments, continuationSlot]
  collected <- loadHeapContext capability context
  adjusted <- emitValue "adjusted" Ptr (Load Ptr (byteAddress continuationSlot 0) (wordAlignment 1))
  continue <- requireHelper (HelperContinue [Ptr])
  terminate (TailCall continue (contextOperands collected <> [typedOperand adjusted, applied]))

-- | The block of an apply helper for a closure that takes more groups than
-- the application supplies. The result is the closure of the next stage:
-- an object with the fields of the closure and then the supplied values.
-- The info table of each stage names the table of the next stage, and
-- each table gives the number of fields of its object.
--
-- The block builds the object when it fits below the heap limit. Then no
-- collection runs, and no value moves. If the object does not fit, the
-- runtime builds it. See aihc_apply_slow.
applyPartial :: LowerEnv -> Context -> Operand -> Operand -> Operand -> Int -> [(Var, Type)] -> Label -> LowerM ()
applyPartial env context function continuation header groups values slow = do
  target <- targetM
  let nextStage current = typedOperand <$> emitValue "next_header" Ptr (LoadInvariant Ptr (byteAddress current (infoNextOffset target)) (wordAlignment 1))
  next <- foldM (\current _ -> nextStage current) header [1 .. groups]
  held <- loadInfoFieldCount "held" header
  total <- loadInfoFieldCount "total" next
  heldBytes <- emitValue "held_bytes" I64 (Binary Shl I64 (typedOperand held) (OperandLiteral (LitInt 3)))
  heldEnd <- emitValue "held_end" I64 (Binary Add I64 (typedOperand heldBytes) (OperandLiteral (LitInt 8)))
  totalBytes <- emitValue "total_bytes" I64 (Binary Shl I64 (typedOperand total) (OperandLiteral (LitInt 3)))
  -- With 'moduleHeapEras', the object has one more word, its era word.
  eras <- eraWords
  size <- emitValue "size" I64 (Binary Add I64 (typedOperand totalBytes) (OperandLiteral (LitInt (8 + 8 * eras))))
  end <- emitValue "hp" Ptr (PtrAdd (contextHeap context) (typedOperand size))
  heapLimit <- loadHeapLimit context
  fits <- emitValue "heap_fits" I1 (Compare LeU Ptr (typedOperand end) heapLimit)
  build <- freshLabel "partial_build"
  copy <- freshLabel "partial_copy"
  field <- freshLabel "partial_field"
  done <- freshLabel "partial_done"
  terminate (Branch (typedOperand fits) (Target build []) (Target slow []))
  beginBlock build []
  let object = contextHeap context
  -- In a program with an enumeration, the table has the tag word in place of
  -- an entry.
  if isJust (envEnumeration env)
    then do
      let ty = wordType target
      entry <- emitValue "next_word" ty (LoadInvariant ty (byteAddress next (toInteger (lowerWordSize target * infoBackendEntryIndex))) (wordAlignment 1))
      word <- if ty == I64 then pure entry else emitValue "next_word" I64 (Convert ZExt ty (typedOperand entry) I64)
      storeSlot HeapRegion I64 (typedOperand word) object 0
    else storeSlot HeapRegion Ptr next object 0
  when (eras /= 0) $ do
    eraOffset <- emitValue "era_offset" I64 (Binary Add I64 (typedOperand totalBytes) (OperandLiteral (LitInt 8)))
    storeEra object (typedOperand eraOffset)
  terminate (Jump (Target copy [OperandLiteral (LitInt 8)]))
  offset <- fresh "offset"
  beginBlock copy [(offset, I64)]
  more <- emitValue "more" I1 (Compare LtU I64 (OperandVar offset) (typedOperand heldEnd))
  terminate (Branch (typedOperand more) (Target field []) (Target done []))
  beginBlock field []
  source <- emitValue "source" Ptr (PtrAdd function (OperandVar offset))
  word <- loadSlot HeapRegion "field" I64 (typedOperand source) 0
  destination <- emitValue "destination" Ptr (PtrAdd object (OperandVar offset))
  storeSlot HeapRegion I64 (typedOperand word) (typedOperand destination) 0
  following <- emitValue "offset" I64 (Binary Add I64 (OperandVar offset) (OperandLiteral (LitInt 8)))
  terminate (Jump (Target copy [typedOperand following]))
  beginBlock done []
  supplied <- emitValue "supplied" Ptr (PtrAdd object (typedOperand heldEnd))
  forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
    storeSlot HeapRegion ty (OperandVar var) (typedOperand supplied) (toInteger (8 * index))
  continue <- requireHelper (HelperContinue [Ptr])
  tags <- pointerTagsM
  result <-
    if tags
      then do
        arity <- loadInfoByte "next_arity" next infoRemainingArityByte
        few <- emitValue "few" I1 (Compare LtU I64 (typedOperand arity) (OperandLiteral (LitInt headerPointerTag)))
        tag <- emitValue "closure_tag" I64 (Select I64 (typedOperand few) (typedOperand arity) (OperandLiteral (LitInt headerPointerTag)))
        typedOperand <$> emitValue "tagged" Ptr (PtrAdd object (typedOperand tag))
      else pure object
  terminate (TailCall continue (contextOperands context {contextHeap = typedOperand end} <> [continuation, result]))

-- | The block of an apply helper for a closure that takes fewer groups than
-- the application supplies. It pushes a frame that holds the other groups
-- on the stack of the thread, then enters the closure with the groups it
-- takes. A push does not collect, so no value moves.
applyOverSaturated :: Context -> Operand -> [[(Var, Type)]] -> [ApplyShape] -> (Context -> Operand -> LowerM ()) -> LowerM ()
applyOverSaturated context continuation held heldShapes call = do
  let heldValues = concat held
  _ <- requireHelper (HelperApplyFrame heldShapes)
  (frame, parent, pushed) <- pushStackFrame context (2 + length heldValues) continuation
  target <- targetM
  let info = applyFrameInfoSymbol heldShapes
      word = frameWord target info (enterStubSymbol info)
  storeSlot StackRegion (typedType word) (typedOperand word) frame 0
  storeSlot StackRegion Ptr parent frame 8
  forM_ (zip [0 :: Int ..] heldValues) $ \(index, (var, ty)) ->
    storeSlot StackRegion ty (OperandVar var) frame (toInteger (8 * (index + 2)))
  call pushed frame
