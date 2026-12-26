{-# LANGUAGE OverloadedStrings #-}

-- | Lower a nullary GRIN function through Lir with a test driver that
-- records its raw result through the heap snapshot runtime.
module Test.Lir.Observed
  ( lowerObservedProgram,
    stressModule,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..))
import Aihc.Grin.Gc
import Aihc.Grin.Syntax
import Aihc.Lir.Lower
import Aihc.Lir.Syntax
import Control.Monad (forM, forM_, when)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Test.Native.Observed (renderObservedMetadata)

-- | The Lir module of the observed program and the C metadata of the
-- snapshot runtime.
lowerObservedProgram :: LowerTarget -> Bool -> FunctionName -> GcGrinProgram -> Either LowerError (Module, Text)
lowerObservedProgram target gcStress entryName gcProgram = do
  entryFunction <- maybe (Left (LowerMissingFunction entryName)) Right (find ((== entryName) . grinFunctionName) (grinFunctions program))
  case Map.lookup entryName (gcFunctionContinuations gcProgram) of
    Just continuation | grinFunctionParameters entryFunction == [continuation] -> pure ()
    _ -> Left (LowerUnsupportedExpression "observed entry function must have only its CPS continuation")
  resultReps <-
    maybe
      (Left (LowerUnsupportedExpression "observed entry function must place its result"))
      Right
      (resultRepComponents (grinFunctionResultRep entryFunction))
  let resultTypes = map repType resultReps
  metadata <-
    renderObservedMetadata
      LowerUnsupportedRuntimeRep
      observedFunctionLabel
      (\name -> unSymbol (constructorInfoSymbol name 0))
      id
      program {grinFunctions = filter hasEntry (grinFunctions program)}
      resultReps
  (_, items) <- runLower options gcProgram $ \env -> do
    lowerUnitItems env
    continuationInfoItems (ContinuationSpec threadDoneInfo threadDoneTarget [] [Ptr] ContinuationFrameStop)
    threadDoneContinuation threadDoneTarget
    indirectEntryItems
    continuationInfoItems (ContinuationSpec snapshotInfo snapshotTarget [] resultTypes ContinuationFrameStop)
    snapshotContinuation resultTypes
    observedMain
  let original = Module items
  observed <- if gcStress then stressModule target original else pure original
  when (gcStress && forceCollection original == original) $
    Left (LowerUnsupportedExpression "GC stress fixture has no generated reservation")
  pure (observed, metadata)
  where
    program = gcGrinProgram gcProgram
    -- Abstract forwarding frames have info tables but no code entries.
    hasEntry function = Map.lookup (grinFunctionName function) (gcContinuationFrames gcProgram) /= Just ContinuationFrameForward
    options = LowerOptions {lowerUnitKind = LibraryUnit, lowerExposeFunctions = True, lowerTarget = target, lowerCheckPrimBounds = False, lowerProfileAllocations = False, lowerTicky = False, lowerFuzz = False, lowerProfileCostCentres = False, lowerInfoTableMap = False, lowerCopyContinuations = True, lowerInlineForce = True, lowerHeapEras = False, lowerSimplify = True}
    threadDoneInfo = Symbol "aihc_lir_thread_done_info"
    observedFunctionLabel name = pure (unSymbol (functionSymbol name))
    threadDoneTarget = Symbol "aihc_lir_thread_done_continuation"
    snapshotInfo = Symbol "aihc_lir_snapshot_info"
    snapshotTarget = Symbol "aihc_lir_snapshot_result"
    -- The snapshot continuation stores the result values in a buffer and
    -- hands them to the snapshot runtime, then returns to main. The
    -- snapshot reads the heap, so the machine gets the context first.
    snapshotContinuation resultTypes = do
      (context, contextParameters) <- freshContext
      values <- forM resultTypes $ \ty -> (,ty) <$> fresh "value"
      beginBlock (Label "entry") []
      machine <- capabilityOperand context
      storeContext machine context
      buffer <- fresh "buffer"
      emit [buffer] (StackAlloc (toInteger (8 * max 1 (length resultTypes))) (byteAlignment 8))
      forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
        storeSlot AnyRegion ty (OperandVar var) (OperandVar buffer) (toInteger (8 * index))
      requireExtern (Symbol "aihc_snapshot_dump_result") [I64, Ptr, Ptr] []
      emit [] (Call (Symbol "aihc_snapshot_dump_result") [OperandLiteral (LitInt (toInteger (length resultTypes))), OperandVar buffer, machine])
      terminate (Return [])
      finishFunction snapshotTarget Internal (contextParameters <> values) [] AihcConvention
    observedMain = do
      argc <- fresh "argc"
      argv <- fresh "argv"
      beginBlock (Label "entry") []
      requireExtern (Symbol "aihc_program_arguments_initialize") [I32, Ptr] []
      emit [] (Call (Symbol "aihc_program_arguments_initialize") [OperandVar argc, OperandVar argv])
      requireExtern (Symbol "aihc_machine_new") [I64] [Ptr]
      machine <- fresh "machine"
      emit [machine] (Call (Symbol "aihc_machine_new") [OperandLiteral (LitInt 0)])
      -- Both continuations capture nothing, so they are one word each: the
      -- driver reserves the two and takes them the way compiled code does.
      requireExtern (Symbol "aihc_ensure_heap") [Ptr, I64, I64, Ptr, Ptr] []
      emit [] (Call (Symbol "aihc_ensure_heap") [OperandVar machine, OperandLiteral (LitInt 2), OperandLiteral (LitInt 0), OperandLiteral LitNull, OperandLiteral LitNull])
      threadDone <- allocateContinuation (OperandVar machine) threadDoneInfo 1
      requireExtern (Symbol "aihc_set_thread_done_continuation") [Ptr, Ptr] []
      emit [] (Call (Symbol "aihc_set_thread_done_continuation") [OperandVar machine, threadDone])
      snapshot <- allocateContinuation (OperandVar machine) snapshotInfo 1
      requireExtern (Symbol "aihc_reset_heap_allocated_bytes") [Ptr] []
      emit [] (Call (Symbol "aihc_reset_heap_allocated_bytes") [OperandVar machine])
      context <- loadContext (OperandVar machine)
      emit [] (Call (functionSymbol entryName) (contextOperands context <> [snapshot]))
      terminate (Return [OperandLiteral (LitInt 0)])
      finishFunction (Symbol "main") Export [(argc, I32), (argv, Ptr)] [I32] CConvention

-- | A module with a forced collection at each reservation. See
-- 'forceCollection'.
stressModule :: LowerTarget -> Module -> Either LowerError Module
stressModule target (Module items) = do
  helpers <- runtimeShapeItems target False
  pure (forceCollection (Module (items <> usedReplayHelpers items helpers)))

-- | The replay helpers of the runtime that a module declares, with the
-- declarations of their callees. 'forceCollection' changes the code of a
-- helper, so the module needs its own copy.
usedReplayHelpers :: [Item] -> [Item] -> [Item]
usedReplayHelpers items helpers = used <> concatMap calleeDeclaration helpers
  where
    present = declared <> [functionName function | ItemFunction function <- items]
    declared = [externFunctionName external | ItemExternFunction external <- items]
    used = [item | item@(ItemFunction function) <- helpers, isReplayHelper (functionName function), functionName function `elem` declared]
    callees = concatMap itemCallees used
    itemCallees item = case item of
      ItemFunction function ->
        [symbol | block <- functionBlocks function, TailCall symbol _ <- [blockTerminator block]]
          <> [symbol | block <- functionBlocks function, Instruction _ (Call symbol _) <- blockInstructions block]
      _ -> []
    -- The runtime unit defines the callees, also those that are helpers of a
    -- shape.
    calleeDeclaration item = case item of
      ItemExternFunction external | needed (externFunctionName external) -> [item]
      ItemFunction function | needed (functionName function) -> [ItemExternFunction (ExternFunction (functionName function) (functionSignature function))]
      _ -> []
    needed symbol = symbol `elem` callees && symbol `notElem` present

isReplayHelper :: Symbol -> Bool
isReplayHelper symbol = "aihc_lir_collect_replay_" `T.isPrefixOf` unSymbol symbol

-- | Change only test output. Select the collector path of each generated
-- reservation and call the explicit collector. A block refill is insufficient.
-- Identify collector blocks by their call, not their label.
--
-- The collector path of a reservation that runs its function again from
-- the entry is a tail call to a replay helper. A forced path there would
-- run the function again without end, so a flag selects it every second
-- time: the helper sets the flag before it enters the function again, and
-- the reservation clears the flag and takes the collector path only when
-- the flag was clear. The stack check that can follow the reservation keeps
-- its branch.
--
-- A replay helper does not know which arguments are roots. The replay info
-- table that it takes knows, and the name of the table shows them. Thus
-- each helper becomes one copy for each table that a call gives to it.
forceCollection :: Module -> Module
forceCollection (Module items) =
  Module (map collectorDeclaration (take 1 collectorDeclarations) <> [replayFlagItem | any usesReplay items] <> concatMap forceItem items)
  where
    collectorDeclarations = filter isCollectorDeclaration items
    isCollectorDeclaration (ItemExternFunction external) =
      externFunctionName external `elem` [Symbol "aihc_heap_collect", Symbol "aihc_heap_collect_replay", Symbol "aihc_heap_allocate"]
    isCollectorDeclaration _ = False
    collectorDeclaration (ItemExternFunction external) = ItemExternFunction external {externFunctionName = Symbol "aihc_gc_collect", externFunctionSignature = Signature [Ptr, I64, I64, Ptr, Ptr] [] CConvention}
    collectorDeclaration item = item
    replayFlag = Symbol "aihc_test_replay_collected"
    replayFlagItem = ItemData (DataItem replayFlag Internal True 8 0 [DataInt I64 0])
    flagAddress = byteAddress (OperandLiteral (LitSymbol replayFlag)) 0
    usesReplay item = not (null (replayCalls item))
    -- The helper and the shape of the info table of each replay call.
    replayCalls item = case item of
      ItemFunction function -> [call | block <- functionBlocks function, Just call <- [replayCall (blockTerminator block)]]
      _ -> []
    replayCall terminator = case terminator of
      TailCall symbol arguments
        | isReplayHelper symbol,
          OperandLiteral (LitSymbol (Symbol info)) : _ <- reverse arguments,
          Just shape <- T.stripPrefix "aihc_lir_replay_info_" info ->
            Just (symbol, shape)
      _ -> Nothing
    shapes = Set.toAscList (Set.fromList (concatMap replayCalls items))
    copyName symbol shape = Symbol (unSymbol symbol <> "_roots_" <> shape)
    forceItem (ItemFunction function)
      | isReplayHelper (functionName function) =
          [ ItemFunction
              function
                { functionName = copyName symbol shape,
                  functionLinkage = Internal,
                  functionBlocks = map (setFlag . forceBlock . collectReplay (T.unpack shape)) (functionBlocks function)
                }
          | (symbol, shape) <- shapes,
            symbol == functionName function
          ]
      | otherwise =
          [ItemFunction function {functionBlocks = map (nameCopy . forceBlock) (functionBlocks function)}]
      where
        nameCopy block = case (blockTerminator block, replayCall (blockTerminator block)) of
          (TailCall _ arguments, Just (symbol, shape)) -> block {blockTerminator = TailCall (copyName symbol shape) arguments}
          _ -> block
        collectors =
          [ blockLabel block
          | block <- functionBlocks function,
            Instruction _ (Call (Symbol "aihc_heap_collect") _) <- blockInstructions block
          ]
        replays =
          [ blockLabel block
          | block <- functionBlocks function,
            TailCall symbol _ <- [blockTerminator block],
            isReplayHelper symbol
          ]
        forceBlock block =
          case blockTerminator block of
            Branch _ whenTrue whenFalse
              | targetLabel whenFalse `elem` collectors -> forced {blockTerminator = Jump whenFalse}
              | targetLabel whenTrue `elem` collectors -> forced {blockTerminator = Jump whenTrue}
              | "stack_check" `T.isPrefixOf` unLabel (blockLabel block) -> forced
              | targetLabel whenFalse `elem` replays -> alternate whenTrue whenFalse
              | targetLabel whenTrue `elem` replays -> alternate whenFalse whenTrue
            _ -> forced
          where
            forced = block {blockInstructions = concatMap forceInstruction (blockInstructions block)}
            flagValue = Var ("stress_flag_" <> unLabel (blockLabel block))
            flagSet = Var ("stress_flag_set_" <> unLabel (blockLabel block))
            alternate reserved collect =
              forced
                { blockInstructions =
                    blockInstructions forced
                      <> [ Instruction [flagValue] (Load I64 flagAddress (byteAlignment 8)),
                           Instruction [flagSet] (Compare Ne I64 (OperandVar flagValue) (OperandLiteral (LitInt 0))),
                           Instruction [] (Store I64 (OperandLiteral (LitInt 0)) flagAddress (byteAlignment 8))
                         ],
                  blockTerminator = Branch (OperandVar flagSet) reserved collect
                }
        setFlag block =
          case blockTerminator block of
            TailCall symbol _ | "aihc_lir_replay_entry_" `T.isPrefixOf` unSymbol symbol -> block {blockInstructions = blockInstructions block <> [Instruction [] (Store I64 (OperandLiteral (LitInt 1)) flagAddress (byteAlignment 8))]}
            _ -> block
    forceItem item = [item]
    -- The first stores of a replay helper put the code and the arguments
    -- into the replay slots. The shape of the info table says which
    -- arguments are roots. Collect with these slots as roots before the call of the
    -- runtime, which only refills the block.
    collectReplay shape block =
      block {blockInstructions = concatMap collect (blockInstructions block)}
      where
        slots = drop 1 [address | Instruction [] (Store _ _ address _) <- blockInstructions block]
        roots = zip [0 :: Integer ..] [address | ('p', address) <- zip shape slots]
        array = Var "stress_roots"
        words' = Var "stress_words"
        element index = byteAddress (OperandVar array) (8 * index)
        root index = Var ("stress_root_" <> T.pack (show index))
        moved index = Var ("stress_moved_" <> T.pack (show index))
        collect instruction = case instruction of
          Instruction _ (Call (Symbol "aihc_heap_collect_replay") (capability : packedWords : srt : _)) ->
            [Instruction [array] (StackAlloc (8 * max 1 (toInteger (length roots))) (byteAlignment 8))]
              <> concat [[Instruction [root index] (Load Ptr address (byteAlignment 8)), Instruction [] (Store Ptr (OperandVar (root index)) (element index) (byteAlignment 8))] | (index, address) <- roots]
              <> [ Instruction [words'] (Binary And I64 packedWords (OperandLiteral (LitInt (2 ^ (48 :: Int) - 1)))),
                   Instruction [] (Call (Symbol "aihc_gc_collect") [capability, OperandVar words', OperandLiteral (LitInt (toInteger (length roots))), OperandVar array, srt])
                 ]
              <> concat [[Instruction [moved index] (Load Ptr (element index) (byteAlignment 8)), Instruction [] (Store Ptr (OperandVar (moved index)) address (byteAlignment 8))] | (index, address) <- roots]
              <> [instruction]
          _ -> [instruction]
    -- The forced collection takes no interrupt, so the result that says
    -- the thread continues is zero.
    forceInstruction (Instruction results (Call (Symbol "aihc_heap_collect") arguments)) =
      Instruction [] (Call (Symbol "aihc_gc_collect") arguments) : [Instruction [result] (PtrFromInt (OperandLiteral (LitInt 0))) | result <- results]
    forceInstruction instruction@(Instruction _ (Call (Symbol "aihc_heap_allocate") (capability : _ : _ : arguments))) =
      [ Instruction [] (Call (Symbol "aihc_gc_collect") (capability : OperandLiteral (LitInt 0) : arguments)),
        instruction
      ]
    forceInstruction instruction = [instruction]
