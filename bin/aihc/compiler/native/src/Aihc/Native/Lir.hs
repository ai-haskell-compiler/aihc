-- | Architecture-neutral LIR walk for the native backends.
--
-- Each backend supplies encoding and register names. This module walks
-- traps, data, globals, frames, slot elision, blocks, terminators, and
-- instructions.
module Aihc.Native.Lir
  ( BranchTest (..),
    CArgumentLocation (..),
    Ctx (..),
    Fused (..),
    Fusion (..),
    Layout (..),
    Location (..),
    MoveSource (..),
    NativePlatform (..),
    NativeBackend (..),
    NativeM,
    ObjectState (..),
    SlotEffect (..),
    Source (..),
    cArgumentLayoutWith,
    cTailCallFrame,
    cTailNeedsCall,
    calleeSignature,
    canonicalInteger,
    compileNativeStatements,
    compileNativeTo,
    legalizeFunction,
    selectNativeItem,
    finishNativeTo,
    SelectionState,
    initialSelectionState,
    isStub,
    functionPlace,
    referenceTrap,
    releaseHeldJump,
    selectionTrapOrder,
    selectionTraps,
    displaceSource,
    elideSlotReloadsWith,
    frameBytes,
    freshLabel,
    home,
    literalBits,
    log2,
    minimumSigned,
    operandIn,
    operandSource,
    operandTo,
    overflowBytes,
    overflowSlot,
    parallelMove,
    trapLabel,
    trapStubLabel,
    typeBytes,
    unsupported,
  )
where

import Aihc.Lir.Division (lowerConstantDivision, lowerWideDivision)
import Aihc.Lir.Inline (prepareCheckedModule, prepareModule)
import Aihc.Lir.RegAlloc (readCounts)
import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend
  ( BranchTest (..),
    CArgumentLocation (..),
    Ctx (..),
    Fused (..),
    Fusion (..),
    Layout (..),
    Location (..),
    MoveSource (..),
    NativeBackend (..),
    NativeM,
    NativePlatform (..),
    ObjectState (..),
    SelectionState (..),
    SlotEffect (..),
    Source (..),
    frameBytes,
    freshLabel,
    unsupported,
  )
import Aihc.Native.Lir.Data (compileData, compileGlobal, compileInfoSources, log2, typeBytes, wordBytes)
import Aihc.Native.Lir.Frame (coldCallSaves, elideSlotReloadsWith, functionEntry, functionHeader, functionLabels, hasBlockFrame, overflowBytes, overflowSlot)
import Aihc.Native.Lir.Fuse (fuseCompare, selectFusions, selectRotatedOperands)
import Aihc.Native.Lir.Instruction (cTailCallFrame, cTailNeedsCall, compileInstruction, compileTerminator)
import Aihc.Native.Lir.Operand
  ( cArgumentLayoutWith,
    calleeSignature,
    canonicalInteger,
    displaceSource,
    home,
    literalBits,
    minimumSigned,
    operandIn,
    operandSource,
    operandTo,
    parallelMove,
  )
import Aihc.Native.Lir.Prepare
  ( directCalls,
    forwardCopies,
    jumpArgumentInPlace,
    layoutBlocks,
    nonNullCode,
    prepareFunction,
    releaseStatements,
    sinkStackAllocations,
  )
import Aihc.Native.Lir.Stub (isStub, stubBody, stubShape)
import Aihc.Native.Lir.Trap (functionTrapTrampolines, referenceTrap, renderTraps, selectionTrapOrder, selectionTraps, trapLabel, trapStubLabel)
import Aihc.Native.Object (Name (..), SectionRole (..))
import Control.Monad (forM)
import Control.Monad.Trans.State.Strict (StateT (..), gets, modify, runStateT)
import Data.Either (fromRight)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

-- | Lint the module, then walk its items.
compileNativeStatements :: (Ord register) => NativeBackend statement register error -> Module -> Either error [statement]
compileNativeStatements = compileNativeStatementsWith True

-- | Walk the items of the module, after linting it when asked to. The
-- compiler lowers Lir it generated itself and lints it only under
-- @--lint@; a hand-written unit is always linted.
compileNativeStatementsWith :: (Ord register) => Bool -> NativeBackend statement register error -> Module -> Either error [statement]
compileNativeStatementsWith lint backend lirModule = concat <$> sequence (compileNativeChunksWith lint backend lirModule)

-- | The statements of the module in chunks: one per function, in order,
-- and one for the traps, the data and the globals. A chunk is produced
-- only when the consumer asks for it, so an assembler that folds each
-- chunk in before taking the next keeps one function's statements alive
-- rather than the whole module's. A failed chunk is the last one.
compileNativeChunksWith :: (Ord register) => Bool -> NativeBackend statement register error -> Module -> [Either error [statement]]
compileNativeChunksWith lint backend lirModule =
  case prepared of
    Right _ -> functionChunks (initialSelectionState backend) [legalizeFunction backend function | ItemFunction function <- items]
    Left errors -> [Left (nbLintErrors backend errors)]
  where
    functionChunks state remaining =
      case remaining of
        function : rest ->
          case selectNativeFunction backend signatures function state of
            Left err -> [Left err]
            Right (statements, next) -> Right statements : functionChunks next rest
        [] ->
          case runStateT (renderTraps backend) (selectionObject state) of
            Left err -> [Left err]
            Right (trapStatements, _) -> [Right (heldJump backend state <> trapStatements <> dataStatements <> globalStatements <> infoSourceStatements <> nbAfterObject backend)]
    dataStatements = concatMap (compileData backend) [dataItem | ItemData dataItem <- items]
    globalStatements = concatMap (compileGlobal backend) [global | ItemGlobal global <- items]
    infoSourceStatements = concatMap (compileInfoSources backend) [symbol | ItemInfoSources symbol <- items]
    prepared = if lint then prepareCheckedModule wordBytes lirModule else Right (prepareModule wordBytes lirModule)
    Module items = fromRight (Module []) prepared
    signatures =
      Map.fromList
        ( [(functionName function, functionSignature function) | ItemFunction function <- items]
            <> [(externFunctionName external, externFunctionSignature external) | ItemExternFunction external <- items]
        )

initialObjectState :: NativeBackend statement register error -> ObjectState
initialObjectState backend =
  ObjectState
    { objectTraps = Map.empty,
      objectNextLabel = 0,
      objectNextId = 0,
      objectLocalTraps = isJust (nbTrapTrampoline backend),
      objectFunctionIndex = 0,
      objectFunctionTraps = Map.empty,
      objectTrapOrder = [],
      objectSlotCalls = Set.empty
    }

initialSelectionState :: NativeBackend statement register error -> SelectionState statement
initialSelectionState backend = SelectionState {selectionObject = initialObjectState backend, selectionStubs = Map.empty, selectionHeldJump = Nothing}

-- | Consume each statement before selection proceeds to the next instruction.
compileNativeTo :: (Monad m, Ord register) => Bool -> NativeBackend statement register error -> (statement -> m ()) -> m () -> Module -> m (Either error ())
{-# INLINEABLE compileNativeTo #-}
compileNativeTo lint backend output endFunction lirModule =
  case prepared of
    Left errors -> pure (Left (nbLintErrors backend errors))
    Right _ -> go (initialSelectionState backend) functions
  where
    prepared = if lint then prepareCheckedModule wordBytes lirModule else Right (prepareModule wordBytes lirModule)
    Module items = fromRight (Module []) prepared
    functions = [ItemFunction (legalizeFunction backend function) | ItemFunction function <- items]
    signatures = Map.fromList ([(functionName function, functionSignature function) | ItemFunction function <- items] <> [(externFunctionName external, externFunctionSignature external) | ItemExternFunction external <- items])
    go state remaining = case remaining of
      [] -> do
        result <- finishNativeTo backend output state
        case result of
          Left err -> pure (Left err)
          Right () -> do
            mapM_ (mapM_ output . compileData backend) [value | ItemData value <- items]
            mapM_ (mapM_ output . compileGlobal backend) [value | ItemGlobal value <- items]
            mapM_ (mapM_ output . compileInfoSources backend) [symbol | ItemInfoSources symbol <- items]
            mapM_ output (nbAfterObject backend)
            pure (Right ())
      item : rest -> do
        result <- compileNativeItemTo backend output signatures item state
        either (pure . Left) (\next -> endFunction >> go next rest) result

-- | Compile one item with the declarations available at its boundary.
compileNativeItemTo :: (Monad m, Ord register) => NativeBackend statement register error -> (statement -> m ()) -> Map Symbol Signature -> Item -> SelectionState statement -> m (Either error (SelectionState statement))
{-# INLINEABLE compileNativeItemTo #-}
compileNativeItemTo backend output signatures item state = case selectNativeItem backend signatures item state of
  Left err -> pure (Left err)
  Right (statements, next) -> mapM_ output statements >> pure (Right next)

-- | A function with only the operations that instruction selection takes.
legalizeFunction :: NativeBackend statement register error -> Function -> Function
legalizeFunction backend = fromMaybe id (nbLegalize backend)

-- | The statements of one item and the next state. The selection of
-- a function ends when the result is in weak head normal form. See
-- 'selectFunction'.
selectNativeItem :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Item -> SelectionState statement -> Either error ([statement], SelectionState statement)
{-# INLINEABLE selectNativeItem #-}
selectNativeItem backend signatures item state = case item of
  ItemFunction function -> selectNativeFunction backend signatures function state
  ItemData value -> Right (compileData backend value `after` state)
  ItemGlobal value -> Right (compileGlobal backend value `after` state)
  ItemInfoSources symbol -> Right (compileInfoSources backend symbol `after` state)
  _ -> Right ([], state)
  where
    after statements state' = (heldJump backend state' <> statements, state' {selectionHeldJump = Nothing})

-- | The jump that the last stub still needs, when its target does not
-- follow it.
heldJump :: NativeBackend statement register error -> SelectionState statement -> [statement]
heldJump backend state =
  concat [[nbSection backend TextSection, nbJump backend (SymbolName target)] | Just target <- [selectionHeldJump state]]

-- | Select one function. Each shape of stub is selected one time. A later
-- stub of the shape differs only in its name, its linkage, and its target.
--
-- The jump at the end of a stub waits for the next item. When that item is
-- the target of the stub, the stub runs into it: the target has no
-- alignment, and its symbol starts no atom, so the linker keeps the two
-- together. Before each other item, the jump is written.
selectNativeFunction :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Function -> SelectionState statement -> Either error ([statement], SelectionState statement)
{-# INLINEABLE selectNativeFunction #-}
selectNativeFunction backend signatures function state@(SelectionState object stubs _) =
  case stubShape signatures function of
    Nothing -> do
      (statements, next) <- selected
      Right (placed <> drop (length header) statements, SelectionState next stubs Nothing)
    Just (target, shape) -> case Map.lookup shape stubs of
      Just body -> known target stubs body
      Nothing
        | Just body <- stubBody backend signatures function shape -> known target (Map.insert shape body stubs) body
        | otherwise -> do
            (statements, next) <- selected
            let body = List.init (drop (length header) statements)
            Right (placed <> body, SelectionState next (Map.insert shape body stubs) (Just (nbSymbol backend target)))
  where
    known target shapes body =
      -- The entry block takes one label number, and no statement names it.
      let next = object {objectNextId = objectNextId object + 1, objectFunctionIndex = objectFunctionIndex object + 1, objectFunctionTraps = Map.empty}
       in Right (placed <> body, SelectionState next shapes (Just (nbSymbol backend target)))
    header = functionHeader backend function
    placed = functionPlace backend function state <> functionEntry backend function
    selected = do
      (statements, next) <- selectFunction backend signatures (objectFunctionIndex object) function object
      Right (statements, next {objectFunctionIndex = objectFunctionIndex object + 1})

-- | The statements before the prologue of a function, with the jump of a
-- held stub when the stub does not run into the function.
functionPlace :: NativeBackend statement register error -> Function -> SelectionState statement -> [statement]
functionPlace backend function state
  | selectionHeldJump state == Just symbol && isNothing (functionInfo function) = [nbGlobal backend symbol | functionLinkage function == Export] <> [nbInnerLabel backend symbol]
  | otherwise = heldJump backend state <> functionLabels backend function
  where
    symbol = nbSymbol backend (functionName function)

-- | The state after the statements of 'functionPlace'.
releaseHeldJump :: SelectionState statement -> SelectionState statement
releaseHeldJump state = state {selectionHeldJump = Nothing}

finishNativeTo :: (Monad m) => NativeBackend statement register error -> (statement -> m ()) -> SelectionState statement -> m (Either error ())
finishNativeTo backend output state = case runStateT (renderTraps backend) (selectionObject state) of
  Left err -> pure (Left err)
  Right (statements, _) -> mapM_ output (heldJump backend state <> statements) >> pure (Right ())

-- Functions

-- | The statements of one function and the next object state. The list is
-- lazy: the reload filter of 'releaseStatements' runs as the caller reads
-- the list.
selectFunction :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Int -> Function -> ObjectState -> Either error ([statement], ObjectState)
{-# INLINEABLE selectFunction #-}
selectFunction backend signatures index input state =
  case runStateT selection state of
    Left err -> Left err
    Right (chunks, next) -> Right (releaseStatements backend (concat chunks), next)
  where
    forwarded = forwardCopies (lowerWideDivision (isJust (nbQuotRemWide backend)) (lowerConstantDivision input))
    (lowered, allocations) = sinkStackAllocations forwarded
    -- The reads are counted once. A pass that removes a value of one read
    -- names it, and the count of every other value stays the same.
    forwardedReads = readCounts lowered
    (rotated, rotations, rotatedReads) =
      if isJust (nbRotatedBinary backend)
        then let (rotatedFunction, counts, removed) = selectRotatedOperands forwardedReads lowered in (rotatedFunction, counts, foldr MonoidMap.nullify forwardedReads removed)
        else (lowered, Map.empty, forwardedReads)
    (function, fusions, removedByFusion) = selectFusions backend rotatedReads rotated
    functionReads = foldr MonoidMap.nullify rotatedReads removedByFusion
    -- The statements of the function, in order, in one list for each step.
    selection = do
      (prepared, prefix) <- prepareFunction backend signatures index functionReads allocations function
      let ctx = prepared {ctxRotations = rotations, ctxFusions = fusions}
          blocks = functionBlocks function
          -- The number of the first instruction of each block. The
          -- allocation numbers the instructions in the source order.
          firsts = scanl (+) 0 (map (length . blockInstructions) blocks)
          placed = layoutBlocks (zip blocks firsts)
          nonNull = nonNullCode function
      direct <- directCalls backend ctx blocks
      modify (\current -> current {objectSlotCalls = Set.empty})
      blockChunks <- forM (zip3 (True : repeat False) placed (map (Just . fst) (drop 1 placed) <> [Nothing])) $ \(entry, (block, first), next) -> do
        let (instructions, fused) = fuseCompare backend ctx (blockInstructions block) (blockTerminator block)
            framed = hasBlockFrame ctx (blockLabel block)
            lastNumber = first + length instructions - 1
            -- The instructions of a block frame see the slots in the red
            -- zone above the frame.
            bias = if framed then nbBlockFrameDrop backend (layoutSize (ctxLayout ctx)) else 0
            blockCtx = ctx {ctxSlotBias = bias}
            tailCtx = jumpArgumentInPlace blockCtx (blockInstructions block) instructions (blockTerminator block)
            terminatorCtx = tailCtx {ctxDirectCalls = direct, ctxNonNullCode = Map.findWithDefault Set.empty (blockLabel block) nonNull, ctxSlotBias = 0}
        selected <- forM (zip [first ..] instructions) $ \(number, instruction) ->
          let instructionCtx = if number == lastNumber then tailCtx else blockCtx
           in coldCallSaves backend instructionCtx number <$> compileInstruction backend instructionCtx instruction
        terminator <- compileTerminator backend terminatorCtx (blockLabel <$> next) fused (blockTerminator block)
        pure . (,) (blockLabel block) $
          [nbLabel backend (ctxLabels ctx Map.! blockLabel block) | not entry]
            : (if framed then nbBlockFrameEnter backend (layoutSize (ctxLayout ctx)) else [])
            : selected
            <> [ if framed then nbBlockFrameLeave backend (layoutSize (ctxLayout ctx)) else [],
                 terminator
               ]
      trampolines <- functionTrapTrampolines backend
      -- A block with only a call that is also in the slots of the one branch
      -- table that names the block has no reader.
      slotCalls <- gets objectSlotCalls
      let uses = Map.fromListWith (+) [(targetLabel target, 1 :: Int) | not (Set.null slotCalls), block <- blocks, target <- terminatorTargets (blockTerminator block)]
          unread label = Set.member label slotCalls && Map.lookup label uses == Just 1
      pure (prefix : concat [chunks | (label, chunks) <- blockChunks, not (unread label)] <> [trampolines])
