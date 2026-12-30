{-# LANGUAGE OverloadedStrings #-}

-- | The entry points of an executable, and the entries through info tables.
module Aihc.Lir.Lower.Entry
  ( lowerExecutableMain,
    lowerWasip3Entry,
    lowerEnumerationEntries,
    indirectEntryItems,
    indirectEntryUnit,
    threadDoneContinuation,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..), Enumeration (..))
import Aihc.Grin.Gc (GcGrinProgram, entryGcProgram)
import Aihc.Lir.Lower.Options (LowerError (..), LowerTarget (..), ModuleSettings (..), defaultModuleSettings, libraryOptions)
import Aihc.Lir.Lower.Layout (ApplyShape, capabilityExitCodeOffset, enterClosureShapes, enterClosureSymbol, enterThunkSymbol, finalInfo, finishedSymbol, globalSymbol, infoBackendEntryIndex, threadDoneInfo, topInfo)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Monad (Context (..), Helper (..), LowerM, LowerState (..), Typed (..), UnitState (..), beginBlock, branchWith, contextOperands, contextTypes, emit, emitItem, emitValue, finishFunction, fresh, freshContext, freshLabel, getsUnit, requireExternData, setContext, staticPointer, targetM, terminate)
import Aihc.Lir.Lower.Helper (requireHelper)
import Aihc.Lir.Lower.Object (callRuntime, capabilityOperand, loadContext, loadInfoCode, loadObjectInfo, loadPointerTag, pointerAddress, storeContext, storeSlot)
import Aihc.Lir.Lower.Transfer (continueTransfer)
import Aihc.Lir.Lower.Info (ContinuationSpec (..), continuationInfoItems, programInfosItem)
import Aihc.Lir.Lower.Allocate (allocateContinuation)
import Aihc.Lir.Lower.Force (enterClosure, enumeratedEntry)
import Aihc.Lir.Lower.Runtime (runLower)
import Aihc.Lir.Syntax
import Aihc.Native (executableEntryName)
import Control.Monad (forM, forM_, unless, void, when)
import Control.Monad.Trans.State.Strict (modify')
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- Executable entry

-- | The @main@ of the executable and the special continuations: the top
-- continuation applies the evaluated entry, the final continuation halts,
-- the update continuation is the GC-GRIN update function, and the thread
-- done continuation returns to the scheduler. @main@ hands the arguments
-- and the environment to the runtime before the capability starts, and it
-- reports the runtime statistics when the capability halts. An exit through
-- @aihc_exit_process@ reports them itself.
--
-- The default RTS options of the executable are data of the entry unit:
-- one string for each option, each ended by a zero byte. @main@ gives them
-- to the runtime before the arguments, thus an option of the command line
-- replaces a default option. An executable without default options has no
-- such data and no such call.
lowerExecutableMain :: [Text] -> GcGrinProgram -> LowerM ()
lowerExecutableMain runtimeOptions gcProgram = do
  entryItems gcProgram
  let optionBytes = BS.concat [TE.encodeUtf8 option <> BS.singleton 0 | option <- runtimeOptions]
      optionsSymbol = Symbol "aihc_lir_default_rts_options"
  unless (null runtimeOptions) $
    emitItem (ItemData (DataItem optionsSymbol Internal False 1 0 [DataBytes optionBytes]))
  argc <- fresh "argc"
  argv <- fresh "argv"
  beginBlock (Label "entry") []
  capability <- callRuntime "aihc_machine_initialize" [] [Ptr] []
  unless (null runtimeOptions) $
    void (callRuntime "aihc_runtime_default_options" [Ptr, I64] [] [OperandLiteral (LitSymbol optionsSymbol), OperandLiteral (LitInt (toInteger (BS.length optionBytes)))])
  _ <- callRuntime "aihc_program_arguments_initialize" [I32, Ptr] [] [OperandVar argc, OperandVar argv]
  _ <- callRuntime "aihc_program_environment_initialize" [] [] []
  profilingCostCentres <- getsUnit (moduleProfileCostCentres . unitSettings)
  when profilingCostCentres $
    void (callRuntime "aihc_cost_profile_start" [Ptr] [] [capability])
  _ <- startMachine
  _ <- callRuntime "aihc_runtime_statistics_report" [] [] []
  terminate (Return [OperandLiteral (LitInt 0)])
  finishFunction (Symbol "main") Export [(argc, I32), (argv, Ptr)] [I32] CConvention

-- | The WASI P3 entry unit. The P3 driver initializes the program
-- arguments, calls @aihc_lir_program_start@, and calls
-- @aihc_lir_program_resume@ with the scheduler resumption of every
-- completed IO request. Both return one when the program has halted and zero
-- when every thread waits for IO.
lowerWasip3Entry :: GcGrinProgram -> LowerM ()
lowerWasip3Entry gcProgram = do
  entryItems gcProgram
  do
    beginBlock (Label "entry") []
    -- The start reads the environment of the program, as the main function
    -- of a native executable does. The engine of Template Haskell also
    -- starts the program here, with no P3 driver.
    _ <- callRuntime "aihc_program_environment_initialize" [] [] []
    _ <- startMachine
    finished <- loadFinished
    terminate (Return [finished])
    finishFunction (Symbol "aihc_lir_program_start") Export [] [I32] CConvention
  do
    resume <- fresh "resume"
    beginBlock (Label "entry") []
    helper <- requireHelper HelperResume
    capability <- callRuntime "aihc_machine_initialize" [] [Ptr] []
    emit [] (Call helper [capability, OperandVar resume])
    finished <- loadFinished
    terminate (Return [finished])
    finishFunction (Symbol "aihc_lir_program_resume") Export [(resume, Ptr)] [I32] CConvention
  where
    loadFinished = do
      flag <- emitValue "finished" I64 (Load I64 (byteAddress (OperandLiteral (LitSymbol finishedSymbol)) 0) (byteAlignment 8))
      typedOperand <$> emitValue "finished" I32 (Convert Trunc I64 (typedOperand flag) I32)

-- | The special continuations of an executable: the top continuation
-- applies the evaluated entry, the final continuation halts, and the thread done
-- continuation returns to the scheduler.
entryItems :: GcGrinProgram -> LowerM ()
entryItems _ = do
  requireExternData (globalSymbol executableEntryName)
  continuationInfoItems (ContinuationSpec finalInfo finalTarget [] [Ptr] ContinuationFrameStop)
  continuationInfoItems (ContinuationSpec topInfo topTarget [(Ptr, True)] [Ptr] ContinuationFrameNormal)
  continuationInfoItems (ContinuationSpec threadDoneInfo threadDoneTarget [] [Ptr] ContinuationFrameStop)
  emitItem (ItemData (DataItem finishedSymbol Internal True 8 0 [DataInt I64 0]))
  -- The top continuation applies the evaluated entry action to no arguments
  -- with the final continuation.
  do
    (context, contextParameters) <- freshContext
    final <- fresh "final"
    result <- fresh "result"
    beginBlock (Label "entry") []
    apply <- requireHelper (HelperApply [[]])
    terminate (TailCall apply (contextOperands context <> [OperandVar result, OperandVar final]))
    finishFunction topTarget Internal (contextParameters <> [(final, Ptr), (result, Ptr)]) [] AihcConvention
  -- The exit function and the statistics read the context of the capability.
  do
    (context, contextParameters) <- freshContext
    value <- fresh "value"
    beginBlock (Label "entry") []
    capability <- capabilityOperand context
    storeContext capability context
    entry <- callRuntime "aihc_halt" [Ptr] [Code] [capability]
    terminate (TailCallIndirect entry [] (Signature [] [] AihcConvention))
    finishFunction finalTarget Internal (contextParameters <> [(value, Ptr)]) [] AihcConvention
  threadDoneContinuation threadDoneTarget
  where
    finalTarget = Symbol "aihc_lir_final_continuation"
    topTarget = Symbol "aihc_lir_top_continuation"
    threadDoneTarget = Symbol "aihc_lir_thread_done_continuation"

-- | Define the entry functions of the runtime with the functions of the
-- enumeration.
lowerEnumerationEntries :: LowerEnv -> Enumeration -> LowerM ()
lowerEnumerationEntries env enumeration = do
  -- A collection can follow an evaluated thunk to its value.
  runtimeEntry enterThunkSymbol [] $ \context object continuation _ -> do
    valueLabel <- freshLabel "enter_value"
    enterLabel <- freshLabel "enter_object"
    tag <- loadPointerTag object
    isObject <- emitValue "is_object" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
    terminate (Branch (typedOperand isObject) (Target enterLabel []) (Target valueLabel []))
    beginBlock valueLabel []
    branchWith (continueTransfer continuation [Typed object Ptr])
    beginBlock enterLabel []
    enterClosure env context (enumerationThunks enumeration) object continuation []
  target <- targetM
  let infos = envNumberedInfos env
      largest = maybe 0 fst (Map.lookupMax infos)
  emitItem (programInfosItem target [maybe DataNull (`DataSymbol` 0) (Map.lookup number infos) | number <- [1 .. largest]])
  forM_ enterClosureShapes $ \shape ->
    runtimeEntry (enterClosureSymbol shape) shape $ \context function continuation arguments ->
      case enumeratedEntry env shape of
        Just entry -> enterClosure env context entry function continuation arguments
        Nothing -> terminate (Trap "the program has no closure for this application")

-- | Define the entry functions of the runtime for a program without an
-- enumeration. Each function reads the entry from the info table.
indirectEntryItems :: LowerM ()
indirectEntryItems = do
  target <- targetM
  emitItem (programInfosItem target [])
  runtimeEntry enterThunkSymbol [] (indirect [])
  forM_ enterClosureShapes $ \shape -> runtimeEntry (enterClosureSymbol shape) shape (indirect shape)
  where
    indirect shape context object continuation arguments = do
      address <- pointerAddress object
      header <- loadObjectInfo HeapRegion address
      entry <- loadInfoCode "entry" (typedOperand header) infoBackendEntryIndex
      terminate (TailCallIndirect (typedOperand entry) (contextOperands context <> (object : continuation : arguments)) (Signature (contextTypes <> (Ptr : Ptr : map fst shape)) [] AihcConvention))

-- | 'indirectEntryItems' as a unit, for a program that has no entry unit.
indirectEntryUnit :: LowerTarget -> Either LowerError Module
indirectEntryUnit target = do
  gcProgram <- either (Left . LowerCpsError . T.pack . show) Right entryGcProgram
  Module . snd <$> runLower (libraryOptions target defaultModuleSettings) gcProgram (const indirectEntryItems)

runtimeEntry :: Symbol -> ApplyShape -> (Context -> Operand -> Operand -> [Operand] -> LowerM ()) -> LowerM ()
runtimeEntry symbol shape body = do
  (context, contextParameters) <- freshContext
  setContext context
  object <- fresh "object"
  continuation <- fresh "continuation"
  values <- forM shape $ \(ty, _) -> (,ty) <$> fresh "value"
  beginBlock (Label "entry") []
  body context (OperandVar object) (OperandVar continuation) [OperandVar var | (var, _) <- values]
  modify' (\state -> state {stateContext = Nothing})
  finishFunction symbol Export (contextParameters <> ((object, Ptr) : (continuation, Ptr) : values)) [] AihcConvention

-- | Create the capability and its continuations and evaluate the entry. The
-- call returns when the capability halts or when every thread waits for IO.
startMachine :: LowerM Operand
startMachine = do
  target <- targetM
  exit <- requireHelper HelperExit
  let entryGlobal = globalSymbol executableEntryName
  capability <- callRuntime "aihc_machine_new" [I64] [Ptr] [OperandLiteral (LitInt 0)]
  final <- allocateContinuation capability finalInfo 1
  top <- allocateContinuation capability topInfo 2
  storeSlot StackRegion Ptr final top 8
  threadDone <- allocateContinuation capability threadDoneInfo 1
  _ <- callRuntime "aihc_set_thread_done_continuation" [Ptr, Ptr] [] [capability, threadDone]
  -- The halt path returns through the exit function to the caller.
  emit [] (Store Code (OperandLiteral (LitSymbol exit)) (byteAddress capability (capabilityExitCodeOffset target)) (wordAlignment 1))
  emit [] (Store I64 (OperandLiteral (LitInt 0)) (byteAddress (OperandLiteral (LitSymbol finishedSymbol)) 0) (byteAlignment 8))
  eval <- requireHelper HelperEval
  context <- loadContext capability
  entry <- staticPointer entryGlobal
  emit [] (Call eval (contextOperands context <> [entry, top]))
  pure capability

-- | The continuation that a finished thread enters. Exported for harnesses
-- that build their own entry.
threadDoneContinuation :: Symbol -> LowerM ()
threadDoneContinuation target = do
  (context, contextParameters) <- freshContext
  value <- fresh "value"
  beginBlock (Label "entry") []
  capability <- capabilityOperand context
  storeContext capability context
  resume <- callRuntime "aihc_thread_done" [Ptr] [Ptr] [capability]
  helper <- requireHelper HelperResume
  terminate (TailCall helper [capability, resume])
  finishFunction target Internal (contextParameters <> [(value, Ptr)]) [] AihcConvention
