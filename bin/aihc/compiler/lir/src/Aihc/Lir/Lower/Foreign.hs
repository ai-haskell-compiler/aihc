{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Foreign calls, callbacks and foreign exports.
module Aihc.Lir.Lower.Foreign
  ( protectedForeignCall,
    lowerCallbackPool,
    lowerForeignExportEntry,
    compileRuntimeCall,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..))
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerError (..), LowerTarget (..))
import Aihc.Lir.Lower.Layout (ApplyShape, globalSymbol, repType)
import Aihc.Lir.Lower.Monad (FunctionCtx (..), Helper (..), LowerM, Typed (..), ValueEnv, addressAsCode, beginBlock, coerce, contextOperands, emit, emitItem, emitValue, failWith, finishFunction, fresh, freshContext, materialize, pointerValue, requireExtern, requireExternData, staticPointer, targetM, terminate)
import Aihc.Lir.Lower.Helper (requireHelper)
import Aihc.Lir.Lower.Object (callRuntime, callSynced, capabilityOperand, currentCapability, loadContext, loadSlot, reloadHeap, storeContext, storeSlot, syncCapability)
import Aihc.Lir.Lower.Info (ContinuationSpec (..), continuationInfoItems, useSrt)
import Aihc.Lir.Syntax
import Aihc.Native (NativeRuntimeCall (..), renderLinkedFunctionSymbol)
import Control.Monad (forM_, when, zipWithM)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The shape of one group of an application.
applyShape :: [GrinRep] -> ApplyShape
applyShape reps = [(repType rep, isPointerRuntimeRep rep) | rep <- reps]

-- | A foreign call gives one value, or none for a C procedure.
compileForeignCall :: FunctionCtx -> ValueEnv -> GrinForeignCall -> [GrinValue] -> LowerM [Typed]
compileForeignCall ctx env foreignCall arguments =
  case grinForeignCallTarget foreignCall of
    GrinForeignExport -> failWith (LowerUnsupportedExpression "a foreign export is not called")
    -- An address import materializes the symbol address instead of calling it.
    GrinForeignAddress
      | null arguments -> do
          let symbol = Symbol (grinForeignCallSymbol foreignCall)
          requireExternData symbol
          pure [Typed (OperandLiteral (LitSymbol symbol)) Ptr]
      | otherwise -> failWith (LowerUnsupportedExpression "address foreign import with arguments")
    -- The function is declared with its own signature, because a target
    -- such as wasm tells a function from data when it links.
    GrinForeignFunctionAddress pointee
      | null arguments -> do
          target <- targetM
          let symbol = Symbol (grinForeignCallSymbol foreignCall)
              (parameters, results) = runtimeCallSignatureFor target False pointee
          requireExtern symbol parameters results
          slot <- maybe (failWith (LowerUnsupportedExpression "function address has no code slot")) pure (ctxCodeSlot ctx)
          emit [] (Store Code (OperandLiteral (LitSymbol symbol)) (byteAddress slot 0) (wordAlignment 1))
          address <- emitValue "function_address" Ptr (Load Ptr (byteAddress slot 0) (wordAlignment 1))
          pure [Typed (typedOperand address) Ptr]
      | otherwise -> failWith (LowerUnsupportedExpression "address foreign import with arguments")
    GrinForeignFunction -> compileCCall ctx env False foreignCall arguments
    GrinForeignUnsafeFunction -> compileCCall ctx env False foreignCall arguments
    GrinForeignDynamic -> compileCCall ctx env False foreignCall arguments
    GrinForeignUnsafeDynamic -> compileCCall ctx env False foreignCall arguments
    -- A callback registration neither allocates nor reads the stack
    -- pointer.
    GrinForeignWrapper _ -> case arguments of
      [closure] -> do
        operand <- pointerValue ctx env closure
        capability <- currentCapability
        result <-
          callRuntime
            "aihc_callback_create"
            [Ptr, Ptr, Ptr, I64]
            [Ptr]
            [capability, operand, OperandLiteral (LitSymbol (callbackPoolSymbol foreignCall)), OperandLiteral (LitInt callbackPoolSize)]
        pure [Typed result Ptr]
      _ -> failWith (LowerUnsupportedExpression "callback creation requires one closure")

-- | Spill live heap pointers while C can call Haskell and collect.
--
-- An unsafe call of a named C function is a plain C call. It cannot call
-- Haskell, so it cannot collect, and it keeps the capability, so no other
-- capability collects while it runs. Thus it needs no root spill and no
-- foreign frame. An unsafe dynamic call keeps the frame: a function pointer
-- can be a Haskell callback, and the frame lets the runtime refuse to enter
-- it.
protectedForeignCall :: FunctionCtx -> ValueEnv -> GrinForeignCall -> [GrinValue] -> LowerM ([Typed], ValueEnv)
protectedForeignCall ctx env call arguments = case grinForeignCallTarget call of
  GrinForeignAddress -> (,env) <$> compileForeignCall ctx env call arguments
  GrinForeignFunctionAddress _ -> (,env) <$> compileForeignCall ctx env call arguments
  GrinForeignWrapper _ -> (,env) <$> compileForeignCall ctx env call arguments
  GrinForeignUnsafeFunction -> (,env) <$> compileForeignCall ctx env call arguments
  target -> do
    let roots = [(var, value) | (var, value) <- Map.toAscList env, isPointerRuntimeRep (grinVarRuntimeRep var)]
        allowed = target `notElem` [GrinForeignUnsafeFunction, GrinForeignUnsafeDynamic]
    array <- case (roots, ctxRoots ctx) of
      ([], _) -> pure (OperandLiteral LitNull)
      (_, Just array) -> pure array
      _ -> failWith (LowerUnsupportedExpression "foreign call has no root array")
    mapM_ (\(index, (_, value)) -> storeSlot AnyRegion Ptr (typedOperand value) array (8 * index)) (zip [0 ..] roots)
    frame <- maybe (failWith (LowerUnsupportedExpression "foreign call has no stack frame")) pure (ctxForeignFrame ctx)
    -- A callback runs Haskell code on the stack of this thread, above the
    -- stack pointer, and it can allocate and collect. It gives the stack
    -- back as it found it, so only the heap context comes back.
    capability <- currentCapability
    syncCapability capability
    srt <- useSrt ctx
    _ <-
      callRuntime
        "aihc_foreign_enter"
        [Ptr, Ptr, Ptr, I64, Ptr, I64]
        []
        [capability, frame, array, OperandLiteral (LitInt (toInteger (length roots))), srt, OperandLiteral (LitInt (if allowed then 1 else 0))]
    results <- compileForeignCall ctx env call arguments
    _ <- callRuntime "aihc_foreign_leave" [Ptr, Ptr] [] [capability, frame]
    reloadHeap capability
    relocated <- mapM (\(index, (var, _)) -> (var,) <$> loadSlot AnyRegion "foreign_root" Ptr array (8 * index)) (zip [0 ..] roots)
    pure (results, Map.fromList relocated `Map.union` env)

callbackPoolSize :: Integer
callbackPoolSize = 64

callbackPoolSymbol :: GrinForeignCall -> Symbol
callbackPoolSymbol call = Symbol ("aihc_callbacks_" <> renderLinkedFunctionSymbol (grinForeignCallName call))

-- | Each entry has a distinct address and a slot with a protected closure.
lowerCallbackPool :: GrinForeignCall -> GrinForeignSignature -> LowerM ()
lowerCallbackPool call signature = do
  let Symbol pool = callbackPoolSymbol call
      stop = Symbol (pool <> "_stop")
      info = Symbol (pool <> "_info")
      entries = [Symbol (pool <> "_" <> T.pack (show index)) | index <- [0 .. callbackPoolSize - 1]]
  target <- targetM
  emitItem (ItemData (DataItem (Symbol pool) Internal True (toInteger (lowerWordSize target)) 0 (concatMap (\entry -> [DataCode (Just entry), DataNull, DataNull, DataNull]) entries)))
  callbackStopFunction info stop signature
  forM_ entries $ \entry ->
    callbackEntryFunction entry Internal signature $ \frame ->
      () <$ callRuntime "aihc_callback_enter" [Ptr, Code, Ptr] [] [frame, OperandLiteral (LitSymbol entry), OperandLiteral (LitSymbol info)]

-- | The C function of a foreign export. Its name is the symbol of the
-- export. It applies the closure in the public global that the name of the
-- call names, as a callback entry applies the closure of its slot.
lowerForeignExportEntry :: GrinForeignCall -> LowerM ()
lowerForeignExportEntry call = do
  let symbol = grinForeignCallSymbol call
      signature = grinForeignCallSignature call
      stop = Symbol ("aihc_export_" <> symbol <> "_stop")
      info = Symbol ("aihc_export_" <> symbol <> "_info")
      closure = globalSymbol (grinForeignCallName call)
  requireExternData closure
  callbackStopFunction info stop signature
  callbackEntryFunction (Symbol symbol) Export signature $ \frame -> do
    function <- staticPointer closure
    () <$ callRuntime "aihc_callback_export_enter" [Ptr, Ptr, Ptr] [] [frame, function, OperandLiteral (LitSymbol info)]

-- | The stop frame of a callback gives the context back to the capability:
-- the foreign call that ran the callback loads the heap context from there.
--
-- The stop frame goes above the frames of the thread that made the foreign
-- call, in the same stack chunk. A collector walks the frames of a chunk
-- through their parent fields, and it records that it scanned all frames
-- below the first frame it walked. Thus the stop frame has one pointer
-- field: the top frame of that thread, or null. The runtime fills it.
callbackStopFunction :: Symbol -> Symbol -> GrinForeignSignature -> LowerM ()
callbackStopFunction info stop signature = do
  let resultTypes = map repType (grinForeignCallResultReps signature)
  continuationInfoItems (ContinuationSpec info stop [(Ptr, True)] resultTypes ContinuationFrameStop)
  (context, contextParameters) <- freshContext
  parent <- fresh "parent"
  values <- mapM (\ty -> (,ty) <$> fresh "result") resultTypes
  beginBlock (Label "entry") []
  result <- case values of
    [(value, ty)] -> coerce I64 (Typed (OperandVar value) ty)
    [] -> pure (OperandLiteral (LitInt 0))
    _ -> failWith (LowerUnsupportedExpression "a callback has too many results")
  capability <- capabilityOperand context
  storeContext capability context
  _ <- callRuntime "aihc_callback_return" [Ptr, I64] [] [capability, result]
  terminate (Return [])
  finishFunction stop Internal (contextParameters <> ((parent, Ptr) : values)) [] AihcConvention

-- | A C function that runs a Haskell callback. The enter action fills the
-- callback frame: the capability, the closure, and the stop frame.
callbackEntryFunction :: Symbol -> Linkage -> GrinForeignSignature -> (Operand -> LowerM ()) -> LowerM ()
callbackEntryFunction entry linkage signature enter = do
  target <- targetM
  let rawShape = applyShape (grinForeignOperandReps signature)
      (parameters, results) = runtimeCallSignatureFor target False signature
  arguments <- mapM (\ty -> (,ty) <$> fresh "argument") parameters
  beginBlock (Label "entry") []
  frame <- typedOperand <$> emitValue "callback_frame" Ptr (StackAlloc 64 (byteAlignment 8))
  enter frame
  capability <- callRuntime "aihc_callback_machine" [Ptr] [Ptr] [frame]
  closure <- callRuntime "aihc_callback_closure" [Ptr] [Ptr] [frame]
  continuation <- callRuntime "aihc_callback_continuation" [Ptr] [Ptr] [frame]
  converted <- zipWithM (\foreignTy (value, ty) -> extendForeignResult foreignTy (Typed (OperandVar value) ty)) (grinForeignArgumentTypes signature) arguments
  apply <- requireHelper (HelperApply [rawShape])
  context <- loadContext capability
  emit [] (Call apply (contextOperands context <> (closure : continuation : map typedOperand converted)))
  result <- callRuntime "aihc_callback_leave" [Ptr] [I64] [frame]
  returned <- mapM (\ty -> coerce ty (Typed result I64)) results
  terminate (Return returned)
  finishFunction entry linkage arguments results CConvention

compileRuntimeCall :: FunctionCtx -> ValueEnv -> NativeRuntimeCall -> [GrinValue] -> LowerM Typed
compileRuntimeCall ctx env runtimeCall arguments = do
  results <- compileCCall ctx env (nativeRuntimeCallPassMachine runtimeCall) (nativeRuntimeCallForeignCall runtimeCall) arguments
  case results of
    [result] -> pure result
    _ -> failWith (LowerUnsupportedExpression "runtime call without a result")

compileCCall :: FunctionCtx -> ValueEnv -> Bool -> GrinForeignCall -> [GrinValue] -> LowerM [Typed]
compileCCall ctx env passMachine foreignCall arguments = do
  target <- targetM
  let signature = grinForeignCallSignature foreignCall
      dynamic = grinForeignCallTarget foreignCall `elem` [GrinForeignDynamic, GrinForeignUnsafeDynamic]
      (parameters, results) =
        if dynamic
          then
            let (parameters', results') = runtimeCallSignatureFor target False signature {grinForeignArgumentTypes = drop 1 (grinForeignArgumentTypes signature)}
             in (Ptr : parameters', results')
          else runtimeCallSignatureFor target passMachine signature
  when (length arguments /= length (grinForeignArgumentTypes signature)) $ failWith (LowerUnsupportedExpression "foreign call arity mismatch")
  values <- mapM (materialize ctx env) arguments
  operands <- zipWithM coerce (drop (fromEnum passMachine) parameters) values
  resultOperand <-
    if grinForeignCallTarget foreignCall `elem` [GrinForeignDynamic, GrinForeignUnsafeDynamic]
      then case operands of
        pointer : rest -> do
          code <- addressAsCode ctx pointer
          case results of
            [] -> emit [] (CallIndirect code rest (Signature (drop 1 parameters) results CConvention)) >> pure (OperandLiteral (LitInt 0))
            [resultType] -> typedOperand <$> emitValue "dynamic_result" resultType (CallIndirect code rest (Signature (drop 1 parameters) results CConvention))
            _ -> failWith (LowerUnsupportedExpression "a dynamic call has too many results")
        _ -> failWith (LowerUnsupportedExpression "a dynamic call requires a function pointer")
      else do
        capability <- if passMachine then currentCapability else pure (OperandLiteral LitNull)
        if passMachine && grinForeignCallSymbol foreignCall `Set.notMember` contextFreeRuntimeCalls
          then callSynced capability (grinForeignCallSymbol foreignCall) parameters results (capability : operands)
          else callRuntime (grinForeignCallSymbol foreignCall) parameters results ([capability | passMachine] <> operands)
  case results of
    [result] -> (: []) <$> extendForeignResult (grinForeignResultType signature) (Typed resultOperand result)
    _ -> pure []

-- | The runtime calls that take the capability but neither allocate nor read
-- the stack pointer. The capability does not need the context for them.
contextFreeRuntimeCalls :: Set Text
contextFreeRuntimeCalls = Set.fromList ["aihc_my_thread_id", "aihc_array_copy"]

runtimeCallSignatureFor :: LowerTarget -> Bool -> GrinForeignSignature -> ([Type], [Type])
runtimeCallSignatureFor target passMachine signature =
  ([Ptr | passMachine] <> argumentTypes (fromEnum passMachine) (grinForeignArgumentTypes signature), maybeToList (foreignResultType (grinForeignResultType signature)))
  where
    argumentTypes _ [] = []
    argumentTypes integers (ty : rest) =
      let ordinary = foreignType ty
          next = integers + if isFloatType ordinary then 0 else 1
          actual
            | lowerPackedCStack target && integers >= 8 = case ty of
                GrinForeignInt8 -> I8
                GrinForeignWord8 -> I8
                GrinForeignInt16 -> I16
                GrinForeignWord16 -> I16
                _ -> ordinary
            | otherwise = ordinary
       in actual : argumentTypes next rest

-- | Narrow C register arguments use extension to 32 bits. GRIN stores them
-- with extension to 64 bits, so their low 32 bits hold the C value.
-- Apple ARM64 stack arguments retain their original width instead.
foreignType :: GrinForeignType -> Type
foreignType ty =
  case ty of
    GrinForeignInt -> I64
    GrinForeignInt8 -> I32
    GrinForeignInt16 -> I32
    GrinForeignInt32 -> I32
    GrinForeignInt64 -> I64
    GrinForeignWord -> I64
    GrinForeignWord8 -> I32
    GrinForeignWord16 -> I32
    GrinForeignWord32 -> I32
    GrinForeignWord64 -> I64
    GrinForeignFloat -> F32
    GrinForeignDouble -> F64
    GrinForeignAddr -> Ptr
    GrinForeignHeapObject -> Ptr
    GrinForeignClosure -> Ptr
    GrinForeignVoid -> I32

foreignResultType :: GrinForeignType -> Maybe Type
foreignResultType ty =
  case ty of
    GrinForeignVoid -> Nothing
    _ -> Just (foreignType ty)

-- | Extend a narrow C result to 64 bits from its own width, because the high
-- bits of a narrow result register are unspecified.
extendForeignResult :: GrinForeignType -> Typed -> LowerM Typed
extendForeignResult foreignTy (Typed operand actual) =
  case (foreignTy, actual) of
    (GrinForeignInt8, I8) -> emitValue "foreign_result" I64 (Convert SExt I8 operand I64)
    (GrinForeignInt16, I16) -> emitValue "foreign_result" I64 (Convert SExt I16 operand I64)
    (GrinForeignWord8, I8) -> emitValue "foreign_result" I64 (Convert ZExt I8 operand I64)
    (GrinForeignWord16, I16) -> emitValue "foreign_result" I64 (Convert ZExt I16 operand I64)
    (GrinForeignInt8, I32) -> extend SExt I8
    (GrinForeignInt16, I32) -> extend SExt I16
    (GrinForeignInt32, I32) -> emitValue "foreign_result" I64 (Convert SExt I32 operand I64)
    (GrinForeignWord8, I32) -> extend ZExt I8
    (GrinForeignWord16, I32) -> extend ZExt I16
    (GrinForeignWord32, I32) -> emitValue "foreign_result" I64 (Convert ZExt I32 operand I64)
    -- The float result returns to the integer slot it came from.
    (GrinForeignDouble, F64) -> emitValue "foreign_result" I64 (Convert Bitcast F64 operand I64)
    (GrinForeignFloat, F32) -> do
      bits <- emitValue "foreign_bits" I32 (Convert Bitcast F32 operand I32)
      emitValue "foreign_result" I64 (Convert ZExt I32 (typedOperand bits) I64)
    _ -> pure (Typed operand actual)
  where
    extend op narrowTy = do
      narrowed <- emitValue "foreign_narrow" narrowTy (Convert Trunc I32 operand narrowTy)
      emitValue "foreign_result" I64 (Convert op narrowTy (typedOperand narrowed) I64)
