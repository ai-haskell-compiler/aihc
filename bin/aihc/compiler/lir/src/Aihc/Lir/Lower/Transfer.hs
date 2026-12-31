{-# LANGUAGE OverloadedStrings #-}

-- | The transfer of control to a continuation frame.
module Aihc.Lir.Lower.Transfer
  ( continueTagged,
    continueTransfer,
    enterParentFrame,
    jumpToFrame,
    resumeTransfer,
    compileCpsPrimitive,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (FrameWord (..), LowerError (..), LowerTarget (..))
import Aihc.Lir.Lower.Layout (infoBackendEntryIndex, repType)
import Aihc.Lir.Lower.Monad (Context (..), FunctionCtx (..), Helper (..), LowerM, Typed (..), ValueEnv, beginBlock, beginColdBlock, branchWith, coerce, coerceTo, contextOperands, contextTypes, currentContext, emitValue, failWith, freshLabel, materialize, pointerValue, targetM, terminate)
import Aihc.Lir.Lower.Helper (requireHelper)
import Aihc.Lir.Lower.Object (callRuntime, currentCapability, loadInfoCode, loadObjectInfo, loadPointerTag, loadSlot, reloadHeap, syncCapability)
import Aihc.Lir.Syntax
import Aihc.Native (NativeCpsCall (..), NativeCpsTransfer (..), nativeCpsPrimitiveCall)
import Control.Monad (when, zipWithM)
import Data.Text (Text)

-- | Give a pointer with a tag, which is a value, to a continuation. Another
-- pointer goes to the block with the given label.
continueTagged :: Operand -> Operand -> Label -> LowerM ()
continueTagged value continuation otherLabel = do
  valueLabel <- freshLabel "eval_value"
  tag <- loadPointerTag value
  tagged <- emitValue "tagged" I1 (Compare Ne I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
  terminate (Branch (typedOperand tagged) (Target valueLabel []) (Target otherLabel []))
  beginBlock valueLabel []
  branchWith (continueTransfer continuation [Typed value Ptr])

-- | Give values to a continuation frame. The usual frame has an entry and is
-- in the chunk of the stack pointer, and the code enters it here with one
-- indirect call: this return site then has its own branch history. A
-- forward frame, or a frame in a lower chunk, goes to the continue helper in
-- a cold block.
continueTransfer :: Operand -> [Typed] -> LowerM ()
continueTransfer continuation values = do
  target <- targetM
  context <- currentContext
  when (lowerFrameWord target == FrameWordInfo) $ do
    continue <- requireHelper (HelperContinue (map typedType values))
    header <- typedOperand <$> loadObjectInfo StackRegion continuation
    entry <- loadInfoCode "entry" header infoBackendEntryIndex
    slow <- freshLabel "continue_slow"
    enter <- freshLabel "continue_enter"
    -- A forward frame has no entry and goes to the helper. The helper follows
    -- it, sets the stack limit of the entered chunk, and makes the chunk
    -- young again.
    isForward <- emitValue "forward" I1 (Compare Eq Code (typedOperand entry) (OperandLiteral LitNull))
    terminate (Branch (typedOperand isForward) (Target slow []) (Target enter []))
    beginColdBlock slow []
    terminate (TailCall continue (contextOperands context <> (continuation : map typedOperand values)))
    beginBlock enter []
    jumpToFrame (typedOperand entry) context continuation values
  -- The code of a forward frame does the work of the helper.
  when (lowerFrameWord target == FrameWordCode) $
    enterParentFrame context continuation values

-- | Give values to a frame whose first word is the address of its code. The
-- frame is in the chunk of the stack pointer: a chunk boundary has a forward
-- frame, whose code enters the lower chunk.
enterParentFrame :: Context -> Operand -> [Typed] -> LowerM ()
enterParentFrame context frame values = do
  entry <- loadSlot StackRegion "entry" Code frame 0
  jumpToFrame (typedOperand entry) context frame values

-- | Enter the code of a frame. The entry pops the frame and every frame above
-- it: the frame is the new stack pointer.
jumpToFrame :: Operand -> Context -> Operand -> [Typed] -> LowerM ()
jumpToFrame entry context frame values =
  terminate
    ( TailCallIndirect
        entry
        (contextOperands context {contextStack = frame} <> (frame : map typedOperand values))
        (Signature (contextTypes <> (Ptr : map typedType values)) [] AihcConvention)
    )

-- | Give control to the scheduler. The C call that selected the resumption
-- had the context of the capability, and the resumption loads the context of
-- the thread it runs.
resumeTransfer :: Operand -> Operand -> LowerM ()
resumeTransfer capability resume = do
  helper <- requireHelper HelperResume
  terminate (TailCall helper [capability, resume])

compileCpsPrimitive :: FunctionCtx -> ValueEnv -> GrinRep -> Text -> [GrinValue] -> GrinValue -> LowerM ()
compileCpsPrimitive ctx env runtimeRep name arguments continuation =
  case nativeCpsPrimitiveCall name of
    Just runtimeCall | nativeCpsCallOperandCount runtimeCall == length arguments -> do
      continuationOperand <- pointerValue ctx env continuation
      values <- mapM (materialize ctx env) arguments
      let (parameterTypes, resultType) = cpsCallSignature name
      operands <- zipWithM coerce parameterTypes values
      capability <- currentCapability
      let symbol = nativeCpsCallSymbol runtimeCall
          callArguments = capability : operands <> [continuationOperand | nativeCpsCallPassContinuation runtimeCall]
          callParameters = Ptr : parameterTypes <> [Ptr | nativeCpsCallPassContinuation runtimeCall]
      -- A CPS runtime call may collect, and it does so without the calling
      -- function's static reference table: the only code that runs after the
      -- call is the transfer below, which passes heap objects and touches no
      -- static object of this function. Keep it that way.
      syncCapability capability
      result <- callRuntime symbol callParameters [resultType] callArguments
      case nativeCpsCallTransfer runtimeCall of
        NativeCpsEnterContinuation -> do
          reloadHeap capability
          let resultRep = case runtimeRepComponents runtimeRep of
                rep : _ -> rep
                [] -> IntRep
          value <- coerceTo (repType resultRep) (Typed result resultType)
          continueTransfer continuationOperand [value]
        NativeCpsResumeScheduler -> resumeTransfer capability result
    _ -> failWith (LowerUnsupportedExpression ("CPS primitive call " <> name))

-- | The C parameter types after the capability, and the C result type, of each
-- CPS runtime call.
cpsCallSignature :: Text -> ([Type], Type)
cpsCallSignature name =
  case name of
    "fork#" -> ([Ptr], I64)
    "newMVar#" -> ([], Ptr)
    "putMVar#" -> ([Ptr, I64], Ptr)
    "readMVar#" -> ([Ptr], Ptr)
    "takeMVar#" -> ([Ptr], Ptr)
    "yield#" -> ([], Ptr)
    "noDuplicate#" -> ([], Ptr)
    "aihcControl0#" -> ([Ptr, Ptr], Ptr)
    "aihcResume#" -> ([Ptr, Ptr], Ptr)
    "killThread#" -> ([Ptr, Ptr], Ptr)
    _ -> ([Ptr], Ptr)
