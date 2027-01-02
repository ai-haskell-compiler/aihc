{-# LANGUAGE OverloadedStrings #-}

-- | The body of a function: its blocks, its control flow, and its frame.
module Aihc.Wasm.Lir.Function
  ( compileFunction,
  )
where

import Aihc.Lir.Division (lowerWideDivision)
import Aihc.Lir.Resolve (resolvedSwitchCaseValue)
import Aihc.Lir.Syntax
import Aihc.Wasm.ControlFlow (ControlFlow (..), analyzeControlFlow)
import Aihc.Wasm.Lir.Instruction (allocationAddress, compileInstruction, guardCallee, leadingOperands, push)
import Aihc.Wasm.Lir.Locals (assignLocals, deferredInstructions, operandVars, valueReaders)
import Aihc.Wasm.Lir.Module (hidesExports)
import Aihc.Wasm.Lir.Monad
  ( Ctx (..),
    Fn (..),
    Frame (..),
    FunctionState (..),
    Line (..),
    LocalOp (..),
    M,
    ModuleState (..),
    Slot (..),
    WasmLirError (..),
    addLine,
    emit,
    emitLabel,
    emitLocal,
    known,
    setVar,
    stackPointer,
    symbolText,
    trap,
    unsupported,
    withOperands,
  )
import Aihc.Wasm.Lir.Type (prefix, renderSignature, typeBytes, wordBytes)
import Control.Monad (forM_, unless, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, modify', put, runStateT)
import Data.Functor.Const (Const (..))
import Data.List (elemIndex)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

compileFunction :: Ctx -> Function -> StateT ModuleState (Either WasmLirError) [Text]
compileFunction ctx input = do
  let function = lowerWideDivision False input
  moduleState <- get
  let parameters = functionParameters function
      blocks = functionBlocks function
      definitionTypes = Map.fromList (concat [blockParameters block | block <- blocks] <> concat [resultTypes ctx instruction | block <- blocks, instruction <- blockInstructions block])
      allocations = [(var, size, alignmentInBytes wordBytes alignment) | block <- take 1 blocks, Instruction [var] (StackAlloc size alignment) <- blockInstructions block]
      (allocs, frameEnd) = placeAllocations allocations
      frameSize = ((frameEnd + 15) `div` 16) * 16
      hasFrame = not (null allocations)
      readers = valueReaders blocks
      uses = MonoidMap.map fst readers
      candidates =
        Set.fromList
          [ var
          | block <- blocks,
            Instruction [var] _ <- blockInstructions block,
            all (== blockLabel block) (snd (MonoidMap.get var readers))
          ]
      fn =
        Fn
          { fnCtx = ctx,
            fnFunction = function,
            fnTypes = Map.fromList parameters <> definitionTypes,
            fnUses = uses,
            fnCandidates = candidates,
            fnDeferred = deferredInstructions uses candidates blocks,
            fnBlocks = Map.fromList [(blockLabel block, block) | block <- blocks],
            fnBlockIndex = Map.fromList (zip (map blockLabel blocks) [0 ..]),
            fnBlockParameters = MonoidMap.fromList [(blockLabel block, blockParameters block) | block <- blocks],
            fnFrame =
              if hasFrame
                then
                  Just
                    Frame
                      { frameSize = frameSize,
                        frameBlocks = blockFrameLabels (Map.fromList [(var, size) | (var, size, _) <- allocations]) blocks
                      }
                else Nothing,
            fnAllocs = allocs
          }
      name = symbolText ctx (functionName function)
      initial =
        FunctionState
          { functionModule = moduleState,
            functionLinesRev = [],
            functionPending = [],
            functionSkip = [],
            functionConsumed = Set.empty,
            functionCopies = 0,
            functionClean = True
          }
  ((), final) <- lift (runStateT (functionBody fn) initial)
  put (functionModule final) {moduleUsesStack = moduleUsesStack (functionModule final) || hasFrame}
  let (localTypes, body) = assignLocals fn (functionConsumed final) (reverse (functionLinesRev final))
  pure
    ( [ "\t.section\t.text." <> name <> ",\"\",@",
        "\t.type\t" <> name <> ",@function"
      ]
        <> ["\t.hidden\t" <> name | functionLinkage function == Export, hidesExports ctx]
        <> ["\t.globl\t" <> name | functionLinkage function == Export]
        <> [ name <> ":",
             "\t.functype\t" <> name <> " " <> renderSignature (functionSignature function)
           ]
        <> ["\t.local\t" <> T.intercalate ", " localTypes | not (null localTypes)]
        <> body
        <> ["\tend_function", ""]
    )

-- | The blocks that use the stack allocations, when each of them can make
-- a frame of its own.
--
-- A block frame is at the same address as a frame for the whole function.
-- Between two block frames the memory is below the stack pointer, and only
-- a call writes there. Thus one of these two conditions must be true:
--
-- * Each block that makes a call uses the memory, so it has a frame. Then
--   no code writes the memory between two block frames.
-- * The memory keeps no value from one block to another. Each use of the
--   memory in a block reads only bytes that the block wrote before. A load
--   reads its bytes. Any other use, such as a call that gets the address,
--   can read all of the memory, and after it every byte counts as written.
--
-- A terminator must not use the memory, because the block removes its
-- frame before it.
blockFrameLabels :: Map Var Integer -> [Block] -> Maybe (Set Label)
blockFrameLabels sizes blocks
  | any (any isAllocation . terminatorVars . blockTerminator) blocks = Nothing
  | all (`Set.member` labels) callers || all (selfContained . blockInstructions) users = Just labels
  | otherwise = Nothing
  where
    isAllocation var = Map.member var sizes
    users = [block | block <- blocks, any (any isAllocation . operationVars) (uses block)]
    labels = Set.fromList (map blockLabel users)
    callers = [blockLabel block | block <- blocks, any isCall (uses block)]
    isCall operation = case operation of
      Call _ _ -> True
      CallIndirect {} -> True
      _ -> False
    uses block = [operation | Instruction _ operation <- blockInstructions block, not (isStackAlloc operation)]
    isStackAlloc operation = case operation of
      StackAlloc _ _ -> True
      _ -> False
    selfContained = go MonoidMap.empty
    go _ [] = True
    go written (Instruction _ operation : rest) =
      case operation of
        StackAlloc _ _ -> go written rest
        Load ty address _
          | Just (var, bytes) <- allocationBytes ty address ->
              all (`Set.member` MonoidMap.get var written) bytes && go written rest
        Store ty value address _
          | Just (var, bytes) <- allocationBytes ty address,
            not (any isAllocation (operandVars value)) ->
              go (MonoidMap.adjust (Set.union (Set.fromList bytes)) var written) rest
        _ ->
          let escaped = filter isAllocation (operationVars operation)
           in all (complete written) escaped && go (foldr fill written escaped) rest
    allocationBytes ty address =
      case addressBase address of
        OperandVar var
          | isAllocation var ->
              let start = addressByteOffset wordBytes address
               in Just (var, [start .. start + accessBytes ty - 1])
        _ -> Nothing
    complete written var = Set.fromList [0 .. sizes Map.! var - 1] `Set.isSubsetOf` MonoidMap.get var written
    fill var = MonoidMap.set var (Set.fromList [0 .. sizes Map.! var - 1])
    operationVars = getConst . forOperationOperands (Const . operandVars)
    terminatorVars = getConst . forTerminatorOperands (Const . operandVars)

-- | The bytes of one memory access. A @ptr@ and a @code@ value are one
-- word.
accessBytes :: Type -> Integer
accessBytes ty
  | ty `elem` [Ptr, Code] = wordBytes
  | otherwise = toInteger (typeBytes ty)

placeAllocations :: [(Var, Integer, Integer)] -> (Map Var Int, Int)
placeAllocations = go Map.empty 0
  where
    go placed next [] = (placed, next)
    go placed next ((var, size, alignment) : rest) =
      let start = roundUp (fromInteger alignment) next
       in go (Map.insert var start placed) (start + fromInteger size) rest
    roundUp alignment value = ((value + alignment - 1) `div` alignment) * alignment

-- | The types of the results of an instruction, for the local declarations.
resultTypes :: Ctx -> Instruction -> [(Var, Type)]
resultTypes ctx (Instruction results operation) =
  zip results $ case operation of
    Binary _ ty _ _ -> [ty]
    Unary _ ty _ -> [ty]
    Wide op ty _ _ -> if op `elem` [AddCarry, SubBorrow] then [ty, I1] else [ty, ty]
    QuotRemWide ty _ _ _ -> [ty, ty]
    Compare {} -> [I1]
    FloatBinary _ ty _ _ -> [ty]
    FloatUnary _ ty _ -> [ty]
    FloatMulAdd ty _ _ _ -> [ty]
    Convert _ _ _ to -> [to]
    PtrToInt _ -> [I64]
    PtrFromInt _ -> [Ptr]
    Select ty _ _ _ -> [ty]
    Load ty _ _ -> [ty]
    Store {} -> []
    LoadAtomic _ ty _ -> [ty]
    StoreAtomic {} -> []
    LoadDependent ty _ -> [ty]
    LoadInvariant ty _ _ -> [ty]
    CompareSwap _ ty _ _ _ -> [ty]
    AtomicRmw _ _ ty _ _ -> [ty]
    Fence _ -> []
    PtrAdd _ _ -> [Ptr]
    StackAlloc _ _ -> [Ptr]
    GlobalGet symbol -> [Map.findWithDefault I64 symbol (ctxGlobals ctx)]
    GlobalSet _ _ -> []
    Call symbol _ -> maybe [] signatureResults (Map.lookup symbol (ctxSignatures ctx))
    CallIndirect _ _ signature -> signatureResults signature

-- | The prologue and the bodies of the blocks.
functionBody :: Fn -> M ()
functionBody fn = do
  forM_ (fnFrame fn) $ \frame -> when (isNothing (frameBlocks frame)) (enterFrame frame)
  let blocks = functionBlocks (fnFunction fn)
  case (blocks, analyzeControlFlow blocks) of
    (entry : _, Just flow) -> structuredTree fn flow [] (blockLabel entry)
    _ -> dispatchBody fn

-- | A construct around the current point of the code. A branch names its
-- target by the depth of the construct in the list, innermost first.
data Enclosing
  = EnclosingIf
  | -- | A @loop@ whose start is the code of the block.
    EnclosingLoop !Label
  | -- | A @block@ whose end is followed by the code of the block.
    EnclosingBlock !Label
  deriving (Eq)

-- | The code of a block and of the blocks that it immediately dominates.
structuredTree :: Fn -> ControlFlow -> [Enclosing] -> Label -> M ()
structuredTree fn flow context label
  | Set.member label (flowLoopHeaders flow) = do
      emit "loop"
      within (EnclosingLoop label : context)
      emit "end_loop"
      -- No path leaves the loop at its end. The validator cannot know
      -- this, and a function with results must not reach its end.
      emit "unreachable"
  | otherwise = within context
  where
    within enclosing = nodeWithin fn flow enclosing label (Map.findWithDefault [] label (flowMergeChildren flow))

-- | The code of a block in one @block@ for each of its merge children. The
-- first child has the largest reverse postorder number, so its @block@ is
-- the outermost one, and its code comes last.
nodeWithin :: Fn -> ControlFlow -> [Enclosing] -> Label -> [Label] -> M ()
nodeWithin fn flow context label children =
  case children of
    child : rest -> do
      emit "block"
      nodeWithin fn flow (EnclosingBlock child : context) label rest
      emit "end_block"
      structuredTree fn flow context child
    [] -> do
      block <- maybe (unsupported ("unknown block " <> unLabel label)) pure (Map.lookup label (fnBlocks fn))
      blockCode fn block (\opened -> structuredBranch fn flow (replicate opened EnclosingIf <> context) label)

-- | A backward edge continues its loop. A forward edge to a merge node
-- leaves the @block@ that the merge node follows. Any other forward edge is
-- the only one to its target, so the code of the target goes here.
structuredBranch :: Fn -> ControlFlow -> [Enclosing] -> Label -> Target -> M ()
structuredBranch fn flow context source target = do
  assignParameters fn target
  continueAt
  where
    label = targetLabel target
    order block = Map.findWithDefault 0 block (flowOrder flow)
    continueAt
      | order label <= order source = branchOut (EnclosingLoop label)
      | Set.member label (flowMergeNodes flow) = branchOut (EnclosingBlock label)
      | otherwise = structuredTree fn flow context label
    branchOut enclosing =
      case elemIndex enclosing context of
        Just depth -> emit ("br\t" <> T.show depth)
        Nothing -> unsupported ("no construct encloses the jump to " <> unLabel label)

-- | One loop around one nested block per Lir block, with a @br_table@ on
-- the current block index. Only an irreducible function uses it.
dispatchBody :: Fn -> M ()
dispatchBody fn = do
  let blocks = functionBlocks (fnFunction fn)
      count = length blocks
  emit "loop"
  forM_ [1 .. count] $ \_ -> emit "block"
  emitLocal LocalGet SlotState
  emit ("br_table\t{" <> T.intercalate ", " (map T.show ([0 .. count - 1] <> [count - 1])) <> "}")
  forM_ (zip [0 ..] blocks) $ \(index, block) -> do
    emit "end_block"
    blockCode fn block (\opened -> jumpTo fn (count - 1 - index + opened))
  emit "end_loop"
  emit "unreachable"

-- | Run the code of a terminator that pushes these operands first. The
-- other values on the operand stack go into their locals, because the
-- stack must be empty at a branch.
withTerminatorOperands :: [Operand] -> M () -> M ()
withTerminatorOperands operands action =
  withOperands operands $ do
    modify' $ \state -> state {functionPending = []}
    action

-- | Restore the shadow stack pointer before the function leaves, when one
-- frame lasts for the whole function. A block frame is already removed.
leaveFunctionFrame :: Fn -> M ()
leaveFunctionFrame fn =
  forM_ (fnFrame fn) $ \frame -> when (isNothing (frameBlocks frame)) (leaveFrame frame)

-- | The instructions and the terminator of one block. A block with a frame
-- of its own makes the frame first and computes the address of each stack
-- allocation. It removes the frame before its terminator.
blockCode :: Fn -> Block -> (Int -> Target -> M ()) -> M ()
blockCode fn block jump = do
  emitLabel ("# " <> unLabel (blockLabel block))
  let blockFrame = [frame | Just frame <- [fnFrame fn], Just labels <- [frameBlocks frame], Set.member (blockLabel block) labels]
  forM_ blockFrame $ \frame -> do
    enterFrame frame
    forM_ (Map.toAscList (fnAllocs fn)) $ \(var, offset) -> do
      allocationAddress offset
      setVar fn var
  setClean
  forM_ (blockInstructions block) $ \instruction@(Instruction results operation) ->
    unless (any (`Map.member` fnDeferred fn) results) $
      withOperands (leadingOperands operation) (compileInstruction fn instruction)
  mapM_ leaveFrame blockFrame
  setClean
  compileTerminator fn jump (blockTerminator block)

-- | Record that the operand stack holds exactly the pending values, after
-- code that keeps the stack as it was.
setClean :: M ()
setClean = modify' $ \state -> state {functionClean = True}

-- | Move the shadow stack pointer below the frame and keep the new value.
enterFrame :: Frame -> M ()
enterFrame frame = do
  emit ("global.get\t" <> stackPointer)
  emit ("i32.const\t" <> T.show (frameSize frame))
  emit "i32.sub"
  emitLocal LocalTee SlotFrame
  emit ("global.set\t" <> stackPointer)

-- | Restore the shadow stack pointer.
leaveFrame :: Frame -> M ()
leaveFrame frame = do
  emitLocal LocalGet SlotFrame
  emit ("i32.const\t" <> T.show (frameSize frame))
  emit "i32.add"
  emit ("global.set\t" <> stackPointer)

-- | Assign the parameters of the target. All arguments are on the stack
-- before the first assignment, so an argument can name a parameter.
--
-- A copy from a local to the same local does nothing, but the locals are
-- not known yet. Thus each copy from a local has a tag on its two lines, so
-- that 'assignLocals' can remove them.
assignParameters :: Fn -> Target -> M ()
assignParameters fn (Target label arguments) = do
  let parameters = MonoidMap.get label (fnBlockParameters fn)
  tags <- zipWithM copyArgument (map snd parameters) arguments
  forM_ (reverse (zip parameters tags)) $ \((var, _), tag) ->
    case tag of
      Just copy -> known fn var >> addLine (LineCopy LocalSet var copy)
      Nothing -> setVar fn var
  where
    copyArgument ty argument = do
      state <- get
      case argument of
        OperandVar var
          | take 1 (functionSkip state) /= [var],
            not (Map.member var (fnDeferred fn)) -> do
              known fn var
              let copy = functionCopies state
              put state {functionPending = filter (/= var) (functionPending state), functionCopies = copy + 1}
              addLine (LineCopy LocalGet var copy)
              pure (Just copy)
        _ -> push fn ty argument >> pure Nothing

-- | Assign the parameters of the target and continue the dispatch loop.
-- The depth is the number of labels between the current point and the loop.
jumpTo :: Fn -> Int -> Target -> M ()
jumpTo fn depth target = do
  assignParameters fn target
  emit ("i32.const\t" <> T.show (Map.findWithDefault 0 (targetLabel target) (fnBlockIndex fn)))
  emitLocal LocalSet SlotState
  emit ("br\t" <> T.show depth)

-- | The terminator of a block. The code of a jump never continues after
-- it, so a branch needs no @else@. The jump function takes the number of
-- @if@ constructs that the terminator opened around the jump.
compileTerminator :: Fn -> (Int -> Target -> M ()) -> Terminator -> M ()
compileTerminator fn jump terminator =
  case terminator of
    Jump target -> withTerminatorOperands (targetArguments target) (jump 0 target)
    Branch condition whenTrue whenFalse -> withTerminatorOperands [condition] $ do
      push fn I1 condition
      emit "if"
      jump 1 whenTrue
      emit "end_if"
      jump 0 whenFalse
    Switch ty scrutinee cases fallback -> withTerminatorOperands (if null cases then maybe [] targetArguments fallback else [scrutinee]) $ do
      forM_ cases $ \switchCase -> do
        push fn ty scrutinee
        push fn ty (OperandLiteral (LitInt (resolvedSwitchCaseValue switchCase)))
        emit (prefix ty <> ".eq")
        emit "if"
        jump 1 (switchCaseTarget switchCase)
        emit "end_if"
      case fallback of
        Just target -> jump 0 target
        Nothing -> trap "switch without a matching case"
    Return values -> do
      leaveFunctionFrame fn
      setClean
      let results = zip (functionResults (fnFunction fn)) values
      withTerminatorOperands (map snd results) $ do
        forM_ results (uncurry (push fn))
        emit "return"
    TailCall symbol arguments -> do
      let signature = Map.findWithDefault (Signature [] [] AihcConvention) symbol (ctxSignatures (fnCtx fn))
      leaveFunctionFrame fn
      setClean
      let pushed = zip (signatureParameters signature) arguments
      withTerminatorOperands (map snd pushed) $ do
        forM_ pushed (uncurry (push fn))
        emit ("return_call\t" <> symbolText (fnCtx fn) symbol)
    TailCallIndirect target arguments signature -> withTerminatorOperands [target] $ do
      guardCallee fn target
      leaveFunctionFrame fn
      forM_ (zip (signatureParameters signature) arguments) (uncurry (push fn))
      push fn Code target
      emit ("return_call_indirect\t__indirect_function_table, " <> renderSignature signature)
    Trap message -> withTerminatorOperands [] (trap message)
