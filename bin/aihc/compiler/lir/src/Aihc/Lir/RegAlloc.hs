-- | A linear-scan register allocator over Lir functions.
--
-- The allocator is target-independent. A backend describes the registers it
-- is willing to give away and receives, for every value of the function,
-- either one of those registers or the verdict that the value stays in a
-- frame slot.
--
-- The registers come in two classes. A volatile register is clobbered by
-- every call and costs nothing to use. A preserved register survives a C
-- call, because the C callee saves it, and is clobbered by an aihc call,
-- because an aihc function saves nothing. So a value that lives across a C
-- call takes a preserved register, a value that lives across an aihc call
-- goes to a frame slot, and everything else takes whatever is free. No
-- interval is ever split, and no register is ever pre-colored.
--
-- A call in a cold block is the exception. It is a slow path, such as a
-- collection, and the fast path around it should not pay for it. So a cold
-- call does not restrict the registers of the values that live across it.
-- Instead, the allocation tells the backend what to save around the call:
-- the register of each value that is live after the call and that the call
-- clobbers, and the place that keeps the value during the call. That place
-- is a preserved register that nothing holds at the call, when the call
-- preserves it and it costs nothing, and otherwise a frame slot. A value
-- that lives across a cold call and has no hint of its own prefers a
-- preserved register, because it then needs no save at all.
--
-- The intervals are conservative. A value gets one contiguous interval from
-- the lowest to the highest position at which it is live, with no holes and
-- no splitting, so a value that dies and revives inside the span keeps its
-- register throughout. That costs registers on a wide function and buys
-- independence from the block order: the result is correct whatever order
-- the blocks arrive in and whatever the loops look like.
--
-- A hint is a register the scan tries first. Parameters, call arguments,
-- call results, and returned values are hinted with the register the
-- convention puts them in. The argument of a jump and the block parameter
-- it reaches are partners: each prefers the register the other already has,
-- and failing that the register the other was hinted with. Last, a result
-- prefers the register of an operand of its own instruction, which is free
-- exactly when the operand dies there; on a two-operand machine that is the
-- difference between one instruction and two. A hint that is not free at
-- the time is dropped, so hints cost nothing in correctness and buy most of
-- the moves that a convention would otherwise need.
--
-- Memory is the constraint the design obeys, because the compiler runs the
-- allocator on every function of every module. A pass that builds one small
-- container for each instruction costs more than the scan itself. So
-- 'encodeFunction' numbers the values and the blocks and flattens the
-- function into unboxed arrays in one walk. After that no pass holds a list
-- or a persistent map: a set of values is a row of bits, an interval is two
-- positions in an array, and the scan keeps its state in mutable arrays.
-- The names come back only in the result.
module Aihc.Lir.RegAlloc
  ( Allocation (..),
    Registers (..),
    RegisterTables,
    registerTables,
    allocateRegistersFor,
    Interval (..),
    functionIntervals,
    readCounts,
    operationReads,
    terminatorReads,
  )
where

import Aihc.Lir.Flat
import Aihc.Lir.Names
import Aihc.Lir.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Control.Applicative (Const (..))
import Control.Monad (unless, when, (>=>))
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray)
import Data.Array.Unboxed (Array, UArray, elems, listArray)
import Data.Bits (complement, countTrailingZeros, shiftL, unsafeShiftL, (.&.), (.|.))
import Data.Foldable (for_, traverse_)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (elemIndex, foldl')
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.STRef (modifySTRef', newSTRef, readSTRef, writeSTRef)

-- | Where every value of one function lives.
data Allocation register = Allocation
  { -- | The values that live in a register.
    allocationRegisters :: !(Map Var register),
    -- | The values that live in a frame slot, in the order the function
    -- defines them. The backend gives each one a slot.
    allocationSpills :: ![Var],
    -- | The live interval of each value in a frame slot, in the order of
    -- 'allocationSpills'. The backend shares slots between intervals that
    -- do not overlap, and the allocation has the intervals already.
    allocationSpillIntervals :: ![Interval],
    -- | The registers the allocator handed out, in pool order. The backend
    -- saves the preserved ones among them when its convention asks for it.
    allocationUsed :: ![register],
    -- | What each cold call saves, by the number of the call among the
    -- instructions of the function in block order: the register of each
    -- value that lives across the call and that the call clobbers, with
    -- the register that keeps the value during the call, or 'Nothing' for a
    -- frame slot. The backend copies the values there before the call, and
    -- back after it has placed the results.
    allocationColdSaves :: !(IntMap [(register, Maybe register)])
  }
  deriving (Eq, Show)

-- | The live interval of one value: the lowest and the highest position at
-- which it is live. Positions number the function in block order.
data Interval = Interval
  { intervalVar :: !Var,
    intervalStart :: !Int,
    intervalEnd :: !Int
  }
  deriving (Eq, Show)

-- | The registers a backend offers and what the calls of a function do to
-- them.
data Registers register = Registers
  { -- | The registers every call clobbers, in preference order.
    registersVolatile :: ![register],
    -- | The registers a C call preserves and an aihc call clobbers, in
    -- preference order.
    registersPreserved :: ![register],
    -- | Whether a preserved register costs the function a save and a
    -- restore. It does under the C convention, where the caller expects the
    -- register back, and it does not under the aihc convention.
    registersPreservedCost :: !Bool,
    -- | The register that carries parameter and argument number @i@ under
    -- the given convention of the target, when one does. The two
    -- conventions can use different registers.
    registersArgument :: !(CallingConvention -> Int -> Maybe register),
    -- | The register that carries result number @i@ of a call and of a
    -- return, when one does.
    registersResult :: !(Int -> Maybe register),
    -- | Whether the backend stores and loads two registers with one
    -- instruction. Then a cold call keeps what it saves in the frame, two
    -- values at a time, and a save costs half as much as two moves.
    registersPairedSaves :: !Bool
  }

-- | 'Registers' in the form that the allocator reads. A backend makes these
-- tables one time, and all its functions share them.
data RegisterTables register = RegisterTables
  { -- | The registers by pool index.
    tablePool :: !(Array Int register),
    tablePoolSize :: !Int,
    -- | How many registers at the front of the pool are volatile.
    tableVolatileCount :: !Int,
    tablePreservedCost :: !Bool,
    tablePairedSaves :: !Bool,
    -- | The pool index of the register that carries each argument under each
    -- convention, and of the register that carries each result, or -1.
    tableAihcArguments :: !(Int -> Int),
    tableCArguments :: !(Int -> Int),
    tableResults :: !(Int -> Int)
  }

registerTables :: (Eq register) => Registers register -> RegisterTables register
registerTables target =
  RegisterTables
    { tablePool = boxedArray poolSize pool,
      tablePoolSize = poolSize,
      tableVolatileCount = min poolSize (length (registersVolatile target)),
      tablePreservedCost = registersPreservedCost target,
      tablePairedSaves = registersPairedSaves target,
      tableAihcArguments = carrier (registersArgument target AihcConvention),
      tableCArguments = carrier (registersArgument target CConvention),
      tableResults = carrier (registersResult target)
    }
  where
    -- The allocator keeps a set of registers in one word. No target has more
    -- than 62 registers, so the limit removes no register of a target.
    pool = take 62 (registersVolatile target <> registersPreserved target)
    poolSize = length pool
    carrier which = memoise (maybe (-1) indexOf . which)
    indexOf register = fromMaybe (-1) (elemIndex register pool)

-- | Assign the registers of the target to the values of the function. The
-- signatures resolve the convention of every direct call.
allocateRegistersFor :: RegisterTables register -> Map Symbol Signature -> Function -> Allocation register
allocateRegistersFor target signatures function =
  Allocation
    { allocationRegisters =
        Map.fromDistinctAscList
          [ (boxedAt (encNames encoded) value, boxedAt registers register)
          | value <- [0 .. encValues encoded - 1],
            let register = assigned ! value,
            register >= 0
          ],
      allocationSpills = [boxedAt (encNames encoded) value | value <- spilled],
      allocationSpillIntervals = [Interval {intervalVar = boxedAt (encNames encoded) value, intervalStart = starts ! value, intervalEnd = ends ! value} | value <- spilled],
      allocationUsed = [boxedAt registers index | index <- [0 .. tablePoolSize target - 1], flagAt used index],
      allocationColdSaves =
        IntMap.fromList
          [ (number, [(boxedAt registers register, if keeper < 0 then Nothing else Just (boxedAt registers keeper)) | (register, keeper) <- saves])
          | (number, saves) <- callSaves
          ]
    }
  where
    registers = tablePool target
    arguments convention = case convention of
      AihcConvention -> tableAihcArguments target
      CConvention -> tableCArguments target
    encoded = encodeFunction arguments (tableResults target) signatures function
    spilled = [value | value <- elems (encDefinitions encoded), assigned ! value < 0]
    (assigned, used, callSaves, starts, ends) =
      runAllocation encoded (tablePoolSize target) (tableVolatileCount target) (tablePreservedCost target) (tablePairedSaves target)

-- | The live interval of every value of the function, in name order.
functionIntervals :: Function -> [Interval]
functionIntervals function =
  [ Interval {intervalVar = boxedAt (encNames encoded) value, intervalStart = starts ! value, intervalEnd = ends ! value}
  | value <- [0 .. encValues encoded - 1]
  ]
  where
    encoded = encodeFunction (const unhinted) unhinted Map.empty function
    unhinted _ = -1
    (starts, ends) = runST (functionSpans encoded >>= \(starts', ends', _) -> pure (starts', ends'))

-- | The answer of a function on the first positions, in a table.
memoise :: (Int -> Int) -> Int -> Int
memoise carrier =
  let !table = listArray (0, limit) (map carrier [0 .. limit]) :: UArray Int Int
   in \position -> if position <= limit then table ! position else carrier position
  where
    limit = 15

-- Encoding

-- | A function with its values, blocks, instructions, and positions
-- numbered, and every list of the function flattened into an array.
data Encoded = Encoded
  { -- | Every value of the function by its rank among the names, so that the
    -- number order is the name order.
    encNames :: !(Array Int Var),
    encValues :: !Int,
    -- | One position more than the highest position of the function.
    encPositions :: !Int,
    encBlocks :: !Int,
    -- | How many terminators restore the saved registers: a return or a tail
    -- call. A trap does not return, so it restores nothing.
    encExits :: !Int,
    -- | The parameters of the function, in order.
    encParameters :: {-# UNPACK #-} !(UArray Int Int),
    -- | Every value the function defines, in the order the text defines it.
    encDefinitions :: {-# UNPACK #-} !(UArray Int Int),
    -- | Every position is distinct and the positions of a block are a
    -- contiguous run, so the whole block sits between its start and its end.
    -- A block ends one position after its terminator.
    encBlockStart :: {-# UNPACK #-} !(UArray Int Int),
    encBlockTerminator :: {-# UNPACK #-} !(UArray Int Int),
    -- | The instructions of block @i@ are the numbers from
    -- @encBlockInstructions ! i@ up to @encBlockInstructions ! (i + 1)@.
    encBlockInstructions :: {-# UNPACK #-} !(UArray Int Int),
    -- | The convention of the callee of a call: 'callNone', 'callAihc',
    -- 'callC', 'callColdAihc', or 'callColdC'.
    encInstructionCall :: {-# UNPACK #-} !(UArray Int Int),
    -- | One row for each block.
    encBlockParameters :: {-# UNPACK #-} !Rows,
    encTerminatorReads :: {-# UNPACK #-} !Rows,
    encTargets :: {-# UNPACK #-} !Rows,
    -- | One row for each instruction. A read appears in order and with
    -- repeats.
    encResults :: {-# UNPACK #-} !Rows,
    encReads :: {-# UNPACK #-} !Rows,
    -- | One row for each target: the value each jump argument carries, or -1
    -- for a literal.
    encTargetArguments :: {-# UNPACK #-} !Rows,
    -- | The instruction that defines each value, or -1 for a parameter.
    encDefiner :: {-# UNPACK #-} !(UArray Int Int),
    -- | The register a convention suggests for a value, as pairs of a value
    -- and a pool index. The parameters and the calls come first, and the
    -- terminators follow.
    encCallHints :: {-# UNPACK #-} !(UArray Int Int),
    encExitHints :: {-# UNPACK #-} !(UArray Int Int),
    -- | The result and the operand of each conversion between a pointer and
    -- an integer, as pairs. A conversion does not change the bits, so the
    -- two values are partners like a jump argument and its block parameter.
    encCopyPairs :: {-# UNPACK #-} !(UArray Int Int),
    -- | One for a cold block and zero for another block.
    encBlockCold :: {-# UNPACK #-} !(UArray Int Int)
  }

-- | A cold call is a call in a cold block.
callNone, callAihc, callC, callColdAihc, callColdC :: Int
callNone = 0
callAihc = 1
callC = 2
callColdAihc = 3
callColdC = 4

{-# INLINE isColdCall #-}
isColdCall :: Int -> Bool
isColdCall convention = convention >= callColdAihc

-- | Whether the convention of an instruction in a range passes a test.
{-# INLINE anyCall #-}
anyCall :: (Int -> Bool) -> Encoded -> Int -> Int -> Bool
anyCall test encoded first end = go first
  where
    go !number = number < end && (test (encInstructionCall encoded ! number) || go (number + 1))

-- | Run an action on every block, and on every instruction of one block.
forBlocks :: Encoded -> (Int -> ST s ()) -> ST s ()
forBlocks encoded = forUpTo (encBlocks encoded)

-- | The action receives the number of the instruction and its position.
{-# INLINE forBlockInstructions #-}
forBlockInstructions :: Encoded -> Int -> (Int -> Int -> ST s ()) -> ST s ()
forBlockInstructions encoded index act = go (encBlockInstructions encoded ! index) (encBlockStart encoded ! index + 1)
  where
    go !number !position =
      when
        (number < encBlockInstructions encoded ! (index + 1))
        (act number position >> go (number + 1) (position + 1))

-- | Run an action on every hint: a value, and the pool index the convention
-- suggests for it.
forHints :: Encoded -> (Int -> Int -> ST s ()) -> ST s ()
forHints encoded act = pairs (encCallHints encoded) >> pairs (encExitHints encoded)
  where
    pairs table = forUpTo (lengthOf table `div` 2) (\at -> strictPair act (table ! (2 * at)) (table ! (2 * at + 1)))

-- | Run an action on the result and the operand of every conversion between
-- a pointer and an integer.
forCopyPairs :: Encoded -> (Int -> Int -> ST s ()) -> ST s ()
forCopyPairs encoded act = forUpTo (lengthOf pairs `div` 2) (\at -> strictPair act (pairs ! (2 * at)) (pairs ! (2 * at + 1)))
  where
    pairs = encCopyPairs encoded

-- | Run an action on every value a jump copies, with the block parameter it
-- reaches.
forJumpPairs :: Encoded -> (Int -> Int -> ST s ()) -> ST s ()
forJumpPairs encoded act =
  forBlocks encoded $ \index ->
    forUpTo (rowTo targets index - rowFrom targets index) $ \step -> do
      let at = rowFrom targets index + step
          successor = rowAt targets at
          count = min (rowTo arguments at - rowFrom arguments at) (rowTo parameters successor - rowFrom parameters successor)
      forUpTo count $ \position -> do
        let value = rowAt arguments (rowFrom arguments at + position)
        when (value >= 0) (strictPair act value (rowAt parameters (rowFrom parameters successor + position)))
  where
    targets = encTargets encoded
    arguments = encTargetArguments encoded
    parameters = encBlockParameters encoded

-- | Give two evaluated numbers to an action. An action that the compiler
-- does not inline otherwise receives a thunk for each number.
{-# INLINE strictPair #-}
strictPair :: (Int -> Int -> ST s ()) -> Int -> Int -> ST s ()
strictPair act !first !second = act first second

-- | Number the function and flatten it, in one walk of the blocks. The
-- carriers give the pool index the convention puts an argument or a result
-- in, or -1 when it names no register. The argument carrier depends on the
-- convention of the callee, or of the function for its parameters.
encodeFunction :: (CallingConvention -> Int -> Int) -> (Int -> Int) -> Map Symbol Signature -> Function -> Encoded
encodeFunction argumentCarrier resultCarrier signatures function = runST $ do
  let blocks = functionBlocks function
      blockCount = length blocks
      instructionCount = foldl' (\total block -> total + length (blockInstructions block)) 0 blocks
      parameterCount = length (functionParameters function)
      labels = Map.fromList (zip (map blockLabel blocks) [0 :: Int ..])
  !names <- newNames (instructionCount + parameterCount)
  !exitCount <- newInts 1 0
  !blockStart <- newInts blockCount 0
  !terminatorPositions <- newInts blockCount 0
  !blockRanges <- newInts (blockCount + 1) 0
  !conventions <- newInts instructionCount callNone
  !parameters <- newInts parameterCount 0
  !parameterTable <- newTable blockCount 4
  !terminatorReadTable <- newTable blockCount 8
  !targetTable <- newTable blockCount 4
  !resultTable <- newTable instructionCount (instructionCount + 4)
  !readTable <- newTable instructionCount (2 * instructionCount + 4)
  !argumentTable <- newTable 4 4
  !callHints <- newIntBuffer 4
  !exitHints <- newIntBuffer 4
  !copies <- newIntBuffer 4
  let intern = nameNumber names
      internOperand operand =
        case operand of
          OperandVar var -> intern var
          OperandLiteral _ -> pure (-1)
      pushRead table operand = do
        !value <- internOperand operand
        when (value >= 0) (pushValue table value)
      pushHint buffer carrier position var = intern var >>= pushHintValue buffer carrier position
      hintOperands buffer carrier operands =
        forEach operands $ \position operand ->
          case operand of
            OperandVar var -> pushHint buffer carrier position var
            OperandLiteral _ -> pure ()
      goInstruction cold first offset (Instruction results operation) = do
        let number = first + offset
        openRow resultTable
        traverse_ (intern >=> pushValue resultTable) results
        openRow readTable
        forOperationOperands (pushRead readTable) operation
        let callee arguments convention = do
              writeInt conventions number ((if cold then coldConvention else id) (conventionOf convention))
              hintOperands callHints (argumentCarrier convention) arguments
              forEach results (pushHint callHints resultCarrier)
        case (operation, results) of
          (Call symbol arguments, _) -> callee arguments (symbolConvention symbol)
          (CallIndirect _ arguments signature, _) -> callee arguments (signatureConvention signature)
          (PtrToInt (OperandVar source), [result]) -> copy result source
          (PtrFromInt (OperandVar source), [result]) -> copy result source
          _ -> pure ()
      copy result source = do
        !resultValue <- intern result
        !sourceValue <- intern source
        pushInt copies resultValue
        pushInt copies sourceValue
      goBlock index start block = do
        writeInt blockStart index start
        openRow parameterTable
        traverse_ (\(var, _) -> intern var >>= pushValue parameterTable) (blockParameters block)
        !first <- readInt blockRanges index
        forEach (blockInstructions block) (goInstruction (blockCold block) first)
        writeInt blockRanges (index + 1) (first + length (blockInstructions block))
        let terminator = blockTerminator block
            terminatorPosition = start + 1 + length (blockInstructions block)
        writeInt terminatorPositions index terminatorPosition
        openRow terminatorReadTable
        forTerminatorOperands (pushRead terminatorReadTable) terminator
        openRow targetTable
        traverse_
          ( \jump -> do
              pushValue targetTable (labels Map.! targetLabel jump)
              openRow argumentTable
              traverse_ (internOperand >=> pushValue argumentTable) (targetArguments jump)
          )
          (terminatorTargets terminator)
        when (restoresRegisters terminator) (addTo exitCount 0 1)
        case terminator of
          TailCall symbol arguments -> hintOperands exitHints (argumentCarrier (symbolConvention symbol)) arguments
          TailCallIndirect _ arguments signature -> hintOperands exitHints (argumentCarrier (signatureConvention signature)) arguments
          Return values -> hintOperands exitHints resultCarrier values
          _ -> pure ()
        pure (terminatorPosition + 2)
      goBlocks _ start [] = pure start
      goBlocks index start (block : rest) = goBlock index start block >>= \next -> goBlocks (index + 1) next rest
  forEach (functionParameters function) $ \position (var, _) -> do
    !value <- intern var
    writeInt parameters position value
    pushHintValue callHints (argumentCarrier (functionConvention function)) position value
  _ <- goBlocks 0 1 blocks
  -- The values take their rank in name order.
  (nameArray, ranks) <- namesInOrder names
  let valueCount = lengthOf ranks
  forUpTo parameterCount (\at -> readInt parameters at >>= writeInt parameters at . (ranks !))
  !blockParameterRows <- freezeTableRanked ranks parameterTable
  !terminatorReadRows <- freezeTableRanked ranks terminatorReadTable
  !resultRows <- freezeTableRanked ranks resultTable
  !readRows <- freezeTableRanked ranks readTable
  !argumentRows <- freezeTableRanked ranks argumentTable
  !targetRows <- freezeTable targetTable
  !callHintPairs <- freezeBufferRanked 2 ranks callHints
  !exitHintPairs <- freezeBufferRanked 2 ranks exitHints
  !copyPairs <- freezeBufferRanked 1 ranks copies
  !blockRangesFrozen <- freezeInts blockRanges
  -- The values the function defines, in the order the text defines them,
  -- and the instruction that defines each one.
  !definitions <- newInts valueCount 0
  !definitionCount <- newInts 1 0
  !definer <- newInts valueCount (-1)
  let take' value = readInt definitionCount 0 >>= \at -> writeInt definitions at value >> writeInt definitionCount 0 (at + 1)
  forUpTo parameterCount (readInt parameters >=> take')
  forUpTo blockCount $ \index -> do
    forRow blockParameterRows index take'
    forUpTo (blockRangesFrozen ! (index + 1) - blockRangesFrozen ! index) $ \offset ->
      forRow resultRows (blockRangesFrozen ! index + offset) $ \value -> do
        take' value
        writeInt definer value (blockRangesFrozen ! index + offset)
  lastTerminator <- if blockCount == 0 then pure (-1) else readInt terminatorPositions (blockCount - 1)
  Encoded nameArray valueCount (lastTerminator + 2) blockCount
    <$> readInt exitCount 0
    <*> freezeInts parameters
    <*> freezeInts definitions
    <*> freezeInts blockStart
    <*> freezeInts terminatorPositions
    <*> pure blockRangesFrozen
    <*> freezeInts conventions
    <*> pure blockParameterRows
    <*> pure terminatorReadRows
    <*> pure targetRows
    <*> pure resultRows
    <*> pure readRows
    <*> pure argumentRows
    <*> freezeInts definer
    <*> pure callHintPairs
    <*> pure exitHintPairs
    <*> pure copyPairs
    <*> pure (listArray (0, blockCount - 1) [if blockCold block then 1 else 0 | block <- blocks])
  where
    conventionOf callee =
      case callee of
        AihcConvention -> callAihc
        CConvention -> callC
    coldConvention convention = if convention == callAihc then callColdAihc else callColdC
    symbolConvention symbol = maybe AihcConvention signatureConvention (Map.lookup symbol signatures)
    restoresRegisters terminator =
      case terminator of
        Return _ -> True
        TailCall _ _ -> True
        TailCallIndirect {} -> True
        _ -> False

-- | Remember that the convention suggests a register for a value.
pushHintValue :: IntBuffer s -> (Int -> Int) -> Int -> Int -> ST s ()
pushHintValue buffer carrier position value =
  when (carrier position >= 0) (pushInt buffer value >> pushInt buffer (carrier position))

-- Intervals

-- | The lowest and the highest position at which each value is live.
--
-- A value is relevant at its definition, at each of its uses, at the start of
-- every block it is live into, and at the end of every block it is live out
-- of. The interval spans the lowest to the highest of those positions, which
-- covers every point at which the value is live whatever the block order.
-- The live-in and the live-out sets come back too.
functionSpans :: Encoded -> ST s (UArray Int Int, UArray Int Int, Maybe (Live s))
functionSpans encoded = do
  !starts <- newInts (encValues encoded) (-1)
  !ends <- newInts (encValues encoded) (-1)
  -- A parameter is defined before the first block.
  forUpTo (lengthOf (encParameters encoded)) (touch starts ends 0 . (encParameters encoded !))
  live <- liveness encoded
  -- The walk visits the positions in order.
  forBlocks encoded $ \index -> do
    let !start = encBlockStart encoded ! index
        !terminator = encBlockTerminator encoded ! index
        !end = terminator + 1
    touchRow starts ends start (encBlockParameters encoded) index
    traverse_ (\sets -> forLive sets liveIn index (touch starts ends start)) live
    forBlockInstructions encoded index $ \number position -> do
      touchRow starts ends position (encResults encoded) number
      touchRow starts ends position (encReads encoded) number
    touchRow starts ends terminator (encTerminatorReads encoded) index
    traverse_ (\sets -> forLive sets liveOut index (touch starts ends end)) live
  (,,) <$> freezeInts starts <*> freezeInts ends <*> pure live

-- | Make an interval include a position. The position is not lower than each
-- position that the interval has. A start of -1 is an empty interval.
{-# INLINE touch #-}
touch :: STUArray s Int Int -> STUArray s Int Int -> Int -> Int -> ST s ()
touch starts ends position value = do
  !start <- readInt starts value
  when (start < 0) (writeInt starts value position)
  writeInt ends value position

-- | Make the interval of each value of a row include a position.
touchRow :: STUArray s Int Int -> STUArray s Int Int -> Int -> Rows -> Int -> ST s ()
touchRow !starts !ends !position !rows !index = forRow rows index (touch starts ends position)

-- | The values that are live at the start and at the end of each block. A
-- value that no block reads before it writes it is live at no boundary, so
-- the sets number only the other values.
data Live s = Live
  { -- | The value of each number in the sets, in value order.
    liveValues :: {-# UNPACK #-} !(UArray Int Int),
    liveIn :: {-# UNPACK #-} !(Bits s),
    liveOut :: {-# UNPACK #-} !(Bits s)
  }

-- | Run an action on every value of one set, lowest first.
{-# INLINE forLive #-}
forLive :: Live s -> (Live s -> Bits s) -> Int -> (Int -> ST s ()) -> ST s ()
forLive live side index act = forBits (side live) index (\number -> act $! liveValues live ! number)

-- | The sets of 'Live'.
--
-- A jump argument is a read of the block that jumps, and a block parameter
-- is a write of the block that receives it, made before anything in the
-- block reads it.
liveness :: Encoded -> ST s (Maybe (Live s))
liveness encoded
  -- A function whose blocks jump nowhere has nothing live across a block
  -- boundary: a block parameter is a definition, and a use of something a
  -- block does not define is a parameter, which is defined before the first
  -- block.
  | rowsSize (encTargets encoded) == 0 = pure Nothing
  | otherwise = do
      let blockCount = encBlocks encoded
          valueCount = encValues encoded
      -- The values a block reads before it writes them. The mark of a value
      -- is the last block that wrote it or that has it in its row.
      !upward <- newTable blockCount 8
      !marks <- newInts valueCount (-1)
      !numbers <- newInts valueCount (-1)
      forBlocks encoded $ \index -> do
        openRow upward
        let written value = writeInt marks value index
            readValue value = do
              !mark <- readInt marks value
              when (mark /= index) $ do
                writeInt marks value index
                writeInt numbers value 0
                pushValue upward value
        forRow (encBlockParameters encoded) index written
        forBlockInstructions encoded index $ \number _ -> do
          forRow (encReads encoded) number readValue
          forRow (encResults encoded) number written
        forRow (encTerminatorReads encoded) index readValue
      !upwardRows <- freezeTable upward
      !crossing <- newIntBuffer 16
      forUpTo valueCount $ \value -> do
        !crosses <- readInt numbers value
        when (crosses == 0) (bufferLength crossing >>= writeInt numbers value >> pushInt crossing value)
      !values <- freezeBuffer crossing
      let newSets = newBits blockCount (lengthOf values)
      !reads' <- newSets
      !writes <- newSets
      !ins <- newSets
      !outs <- newSets
      -- The time of the last change of each live-in set.
      !changes <- newInts blockCount (-1)
      let written index value = do
            !number <- readInt numbers value
            when (number >= 0) (setBit writes index number)
          targets = encTargets encoded
          changedSince time at end
            | at >= end = pure False
            | otherwise = readInt changes (rowAt targets at) >>= \change -> if change >= time then pure True else changedSince time (at + 1) end
          -- A sweep visits the blocks from the last to the first. A block
          -- has the result of the previous sweep if no set of a successor
          -- changed after the block was visited there.
          sweep !time !index !changed
            | index < 0 = pure changed
            | otherwise = do
                stale <- if time < blockCount then pure True else changedSince (time - blockCount) (rowFrom targets index) (rowTo targets index)
                here <- if stale then update index else pure False
                when here (writeInt changes index time)
                sweep (time + 1) (index - 1) (changed || here)
          update index = do
            forRow targets index (unionRow outs index ins)
            flowRow ins outs writes reads' index
          converge !time = sweep time (blockCount - 1) False >>= \changed -> when changed (converge (time + blockCount))
      forBlocks encoded $ \index -> do
        forRow upwardRows index (\value -> readInt numbers value >>= setBit reads' index)
        forRow (encBlockParameters encoded) index (written index)
        forBlockInstructions encoded index (\number _ -> forRow (encResults encoded) number (written index))
      converge 0
      pure (Just (Live values ins outs))

-- Allocation

-- | The bit of a register in a set of registers. A set is one word, so the
-- pool has at most 62 registers.
{-# INLINE registerBit #-}
registerBit :: Int -> Int
registerBit register = 1 `unsafeShiftL` register

-- | The registers from an index up to a limit, as a set.
registerBits :: Int -> Int -> Int
registerBits from limit = registerBit limit - registerBit from

-- | The first register of a set, or -1.
{-# INLINE lowestRegister #-}
lowestRegister :: Int -> Int
lowestRegister registers = if registers == 0 then -1 else countTrailingZeros registers

-- | An additional condition for a register that a search finds.
type Weight s = Maybe (Int -> ST s Bool)

-- | The first usable register among the entries of a row, or -1.
searchHints :: Weight s -> Int -> Rows -> Int -> ST s Int
searchHints weight !usable !rows !index = go (rowFrom rows index) (rowTo rows index)
  where
    go !at !end
      | at >= end = pure (-1)
      | usable .&. registerBit register == 0 = go (at + 1) end
      | otherwise = weighed weight register (go (at + 1) end)
      where
        register = rowAt rows at

-- | The first usable register that a value of a row has, or -1.
searchAssigned :: STUArray s Int Int -> Weight s -> Int -> Rows -> Int -> ST s Int
searchAssigned !assigned weight !usable !rows !index = go (rowFrom rows index) (rowTo rows index)
  where
    go !at !end
      | at >= end = pure (-1)
      | otherwise = do
          !register <- readInt assigned (rowAt rows at)
          if register < 0 || usable .&. registerBit register == 0
            then go (at + 1) end
            else weighed weight register (go (at + 1) end)

-- | The first usable hint of a value of a row, or -1.
searchPartnerHints :: Weight s -> Int -> Rows -> Rows -> Int -> ST s Int
searchPartnerHints weight !usable !hints !rows !index = go (rowFrom rows index) (rowTo rows index)
  where
    go !at !end
      | at >= end = pure (-1)
      | otherwise = searchHints weight usable hints (rowAt rows at) `orElse` go (at + 1) end

-- | The register when its weight permits it, or the result of the rest of
-- the search.
{-# INLINE weighed #-}
weighed :: Weight s -> Int -> ST s Int -> ST s Int
weighed weight register rest = case weight of
  Nothing -> pure register
  Just allows -> allows register >>= \allowed -> if allowed then pure register else rest

-- | Walk the intervals in order of their start and hand out registers, by
-- pool index. The result gives the pool index of every value, or -1 when the
-- value stays in a frame slot, the registers the scan handed out, and the
-- saves of the cold calls (see 'coldSaves').
--
-- An interval that outlives another may take its register once that one has
-- expired. A hint of the value that is free is taken first, then the
-- register of a partner already placed, then a hint of a partner, then the
-- register of an operand that just died, then the first free register of
-- the pool. A value that lives across a cold call looks at the preserved
-- registers before the operand and the rest of the pool. When nothing
-- acceptable is free, the acceptable interval that reaches furthest goes to
-- a frame slot; it is the one whose register would sit idle the longest.
runAllocation :: Encoded -> Int -> Int -> Bool -> Bool -> (UArray Int Int, UArray Int Int, [(Int, [(Int, Int)])], UArray Int Int, UArray Int Int)
runAllocation encoded poolSize volatileCount preservedCost pairedSaves = runST $ do
  let valueCount = encValues encoded
  (starts, ends, live) <- functionSpans encoded
  (crossed, coldCrossings) <- callCrossings encoded live
  -- The counts are read here before the parameters below change them.
  !counted <- accessCounts encoded
  !earns <- earnedRegisters encoded preservedCost counted >>= freezeInts
  !hints <- buildRows valueCount (forHints encoded)
  -- A parameter without an argument register arrives in a stack slot. In
  -- that slot it costs no load at the entry, and a tail call that passes it
  -- on in the same slot costs no store, so it is the cheaper value to spill.
  forUpTo (lengthOf (encParameters encoded)) $ \at -> do
    let parameter = encParameters encoded ! at
    when (rowTo hints parameter == rowFrom hints parameter) $
      readInt counted parameter >>= writeInt counted parameter . max 0 . subtract 2
  !costs <- freezeInts counted
  !partners <- buildRows valueCount (\act -> forJumpPairs encoded act >> forJumpPairs encoded (flip act) >> forCopyPairs encoded act >> forCopyPairs encoded (flip act))
  !order <- orderByStart encoded starts hints partners
  !assigned <- newInts valueCount (-1)
  !used <- newFlags poolSize False
  -- The values in registers, in the order their intervals end, and one bit
  -- for each free register.
  !active <- newInts poolSize 0
  !activeCount <- newInts 1 0
  !freeRegisters <- newInts 1 (registerBits 0 poolSize)
  let crossesCold value = coldCrossings ! value > 0
      volatileBits = registerBits 0 volatileCount
      preservedBits = registerBits volatileCount poolSize
      -- One bit for each register that a value may live in.
      acceptedBits value
        | crossed ! value .&. crossesAihc /= 0 = 0
        | crossed ! value .&. crossesC /= 0 = preserved
        | otherwise = volatileBits .|. preserved
        where
          preserved = if flagAt earns value then preservedBits else 0
      -- The active intervals that end before this one starts give their
      -- registers back. An interval that ends exactly where the next begins
      -- does so too: the value an instruction consumes hands its register to
      -- the value the instruction defines, which every instruction a backend
      -- selects has to tolerate. A value that never lived past its own
      -- definition keeps its register, so two values one instruction defines
      -- never share.
      expire !position = do
        !count <- readInt activeCount 0
        let finished !index !free
              | index >= count = dropActive 0 index count free
              | otherwise = do
                  !value <- readInt active index
                  let !end = ends ! value
                  if end < position || (end == position && starts ! value < end)
                    then readInt assigned value >>= \register -> finished (index + 1) (free .|. registerBit register)
                    else when (index > 0) (dropActive 0 index count free)
        readInt freeRegisters 0 >>= finished 0
      -- Take a run of values out of the active list, close the gap, and set
      -- the free registers.
      dropActive !at !gone !count !free = do
        forUpTo (count - at - gone) (\step -> readInt active (at + gone + step) >>= writeInt active (at + step))
        writeInt activeCount 0 (count - gone)
        writeInt freeRegisters 0 free
      -- The active list stays sorted by end; a new interval goes before the
      -- ones that end where it ends.
      activate !value !register = do
        !count <- readInt activeCount 0
        let !end = ends ! value
            place !index
              | index >= count = insertAt index
              | otherwise = readInt active index >>= \other -> if end <= ends ! other then insertAt index else place (index + 1)
            insertAt !at = do
              forDownFrom count (at + 1) (\index -> readInt active (index - 1) >>= writeInt active index)
              writeInt active at value
        place 0
        writeInt activeCount 0 (count + 1)
        !free <- readInt freeRegisters 0
        writeInt freeRegisters 0 (free .&. complement (registerBit register))
        writeFlag used register True
        writeInt assigned value register
      -- The register for a value, or -1. The first search looks at the
      -- hints of the value, then at the registers of its partners, then at
      -- the hints of its partners. A value that lives across a cold call and
      -- takes no hint prefers a preserved register. When none is free, the
      -- value needs a save in each volatile register, so a hint is again the
      -- best choice.
      preferred !value !usable
        | usable == 0 = pure (-1)
        | otherwise =
            hinted (crossesCold value) value usable
              `orElse` ( if crossesCold value
                           then pure (lowestRegister (usable .&. preservedBits)) `orElse` hinted False value usable
                           else pure (-1)
                       )
              `orElse` assignedOperand value usable
              `orElse` pure (lowestRegister usable)
      assignedOperand value usable
        | definer < 0 = pure (-1)
        | otherwise = searchAssigned assigned (weightOf (crossesCold value) value) usable (encReads encoded) definer
        where
          definer = encDefiner encoded ! value
      hinted weigh value usable =
        searchHints weight usable hints value
          `orElse` searchAssigned assigned weight usable partners value
          `orElse` searchPartnerHints weight usable hints partners value
        where
          weight = weightOf weigh value
      weightOf weigh value = if weigh then pays value else Nothing
      -- Whether a hint pays for itself. A volatile register of a value that
      -- lives across cold calls costs a save and a restore at each of them,
      -- so a hint takes one only when it spares enough moves elsewhere: at
      -- the sites the convention names it for, and at the jumps to and from
      -- its partners. Not every such site would have cost a move, so the
      -- sites must be at least one and a half times the instructions that
      -- the saves cost: two moves, or one instruction when the backend
      -- pairs them. This factor gave the smallest examples.
      pays value = Just $ \register ->
        if register >= volatileCount
          then pure True
          else do
            let crossings = coldCrossings ! value
                own = countRow hints value register
            placed <- countPlaced value register
            let partnerHints = sumRow partners value (\partner -> countRow hints partner register)
            pure (2 * (own + placed + partnerHints) >= 3 * (if pairedSaves then 1 else 2) * crossings)
      countPlaced value register = go (rowFrom partners value) 0
        where
          go !at !total
            | at >= rowTo partners value = pure total
            | otherwise = readInt assigned (rowAt partners at) >>= \other -> go (at + 1) (if other == register then total + 1 else total)
      -- The acceptable interval with the fewest touches for its length loses
      -- its register: a spilled value costs a memory access at each touch,
      -- and a long interval holds its register for long. The new value
      -- itself goes to a frame slot when no active interval has fewer
      -- touches for its length. Of two equal values, the one that reaches
      -- further loses, so that its register serves more of the function.
      -- The active list is sorted by end, so the walk from the end finds
      -- that one first.
      density value = (costs ! value * 1024) `quot` (ends ! value - starts ! value + 1)
      spill !value !accepted = do
        !count <- readInt activeCount 0
        let !own = density value
            victim !index !best !bestDensity
              | index < 0 = when (best >= 0) (replace best bestDensity)
              | otherwise = do
                  !candidate <- readInt active index
                  !register <- readInt assigned candidate
                  let !candidateDensity = density candidate
                  if accepted .&. registerBit register /= 0 && (best < 0 || candidateDensity < bestDensity)
                    then victim (index - 1) index candidateDensity
                    else victim (index - 1) best bestDensity
            replace !at !loserDensity = do
              !loser <- readInt active at
              when (loserDensity < own || (loserDensity == own && ends ! loser > ends ! value)) $ do
                !register <- readInt assigned loser
                writeInt assigned loser (-1)
                !free <- readInt freeRegisters 0
                dropActive at 1 count (free .|. registerBit register)
                activate value register
        victim (count - 1) (-1) 0
  forUpTo valueCount $ \at -> do
    let !value = order ! at
        !accepted = acceptedBits value
    expire (starts ! value)
    !free <- readInt freeRegisters 0
    !register <- preferred value (free .&. accepted)
    if register >= 0 then activate value register else when (accepted /= 0) (spill value accepted)
  -- The scan sees each value as one interval, but a value is often dead
  -- in parts of it. A spilled value can then still share a register with
  -- the values that hold it, when no two of them are ever live at the same
  -- position. The most used spilled values look for such a register first.
  spilledValues <- spilledWithCost assigned costs valueCount
  unless (null spilledValues) $ do
    ranges <- liveRanges encoded live
    held <- newSTRef (IntMap.empty :: IntMap Occupied)
    forUpTo valueCount $ \value -> do
      !register <- readInt assigned value
      when (register >= 0) (modifySTRef' held (occupy register (boxedAt ranges value)))
    let candidates value =
          [rowAt hints at | at <- [rowFrom hints value .. rowTo hints value - 1]]
            <> [0 .. poolSize - 1]
        place value = do
          occupied <- readSTRef held
          let own = boxedAt ranges value
              try [] = pure ()
              try (register : rest)
                | register < 0 = try rest
                | otherwise = do
                    if acceptedBits value .&. registerBit register /= 0 && not (rangesConflict own (IntMap.findWithDefault IntMap.empty register occupied))
                      then do
                        writeInt assigned value register
                        writeFlag used register True
                        writeSTRef held (occupy register own occupied)
                      else try rest
          try (candidates value)
    mapM_ place (List.sortOn (\value -> negate (costs ! value)) spilledValues)
  saves <- coldSaves encoded poolSize volatileCount preservedCost pairedSaves starts ends order live assigned used
  (,,,,) <$> freezeInts assigned <*> freezeInts used <*> pure saves <*> pure starts <*> pure ends

-- | The values in a frame slot that the function touches, lowest first.
spilledWithCost :: STUArray s Int Int -> UArray Int Int -> Int -> ST s [Int]
spilledWithCost assigned costs valueCount = go (valueCount - 1) []
  where
    go !value found
      | value < 0 = pure found
      | costs ! value <= 0 = go (value - 1) found
      | otherwise = do
          !register <- readInt assigned value
          go (value - 1) (if register < 0 then value : found else found)

-- | The positions where each value is live, as sorted ranges from a
-- definition or a block start to a use or a block end. A value that is
-- never used has one range of one position at its definition.
liveRanges :: Encoded -> Maybe (Live s) -> ST s (Array Int [(Int, Int)])
liveRanges encoded live = do
  let valueCount = encValues encoded
  !open <- newInts valueCount (-1)
  found <- newSTRef (IntMap.empty :: IntMap [(Int, Int)])
  let emit value from to = modifySTRef' found (IntMap.insertWith (<>) value [(from, to)])
  forUpTo (lengthOf (encParameters encoded)) (\at -> emit (encParameters encoded ! at) 0 0)
  forBlocks encoded $ \index -> do
    let !start = encBlockStart encoded ! index
        !terminator = encBlockTerminator encoded ! index
        !end = terminator + 1
    members <- newSTRef []
    instructions <- newSTRef []
    let enter value stop = do
          !current <- readInt open value
          when (current < 0) (writeInt open value stop >> modifySTRef' members (value :))
        close value from = do
          !current <- readInt open value
          if current >= 0
            then emit value from current >> writeInt open value (-1)
            else emit value from from
    traverse_ (\sets -> forLive sets liveOut index (\value -> enter value end)) live
    forRow (encTerminatorReads encoded) index (\value -> enter value terminator)
    forBlockInstructions encoded index (\number position -> modifySTRef' instructions ((number, position) :))
    readSTRef instructions
      >>= traverse_
        ( \(number, position) -> do
            forRow (encResults encoded) number (\value -> close value position)
            forRow (encReads encoded) number (\value -> enter value position)
        )
    forRow (encBlockParameters encoded) index (\value -> close value start)
    readSTRef members
      >>= traverse_
        ( \value -> do
            !current <- readInt open value
            when (current >= 0) (emit value start current >> writeInt open value (-1))
        )
  table <- readSTRef found
  pure (listArray (0, valueCount - 1) [List.sort (IntMap.findWithDefault [] value table) | value <- [0 .. valueCount - 1]])

-- | The live ranges that a register holds: the end of each range by its
-- start.
--
-- No two of these ranges overlap. Two of them can only touch, and then the
-- range that ends at the position started earlier. This is why the ends are
-- in the same order as the starts, and 'rangesConflict' depends on it:
--
-- * The scan gives a register to a value only after the interval of the
--   last holder ended by this rule, or after the last holder lost the
--   register for its full interval. The live ranges of a value are in its
--   interval.
-- * The live ranges of one value are in different blocks, or the value is
--   dead between them.
-- * 'occupy' adds the ranges of a spilled value only when 'rangesConflict'
--   finds no conflict.
--
-- A change that lets two values share a register for a different reason
-- must also change 'rangesConflict'.
type Occupied = IntMap Int

occupy :: Int -> [(Int, Int)] -> IntMap Occupied -> IntMap Occupied
occupy register ranges = IntMap.alter (Just . add . fromMaybe IntMap.empty) register
  where
    add held = foldl' (\ends (from, to) -> IntMap.insertWith max from to ends) held ranges

-- | Whether a live range shares a position with a range that the register
-- holds. A range that ends where the other starts shares nothing when it
-- started earlier: the instruction there reads the first value and defines
-- the second. The search starts at the last range that starts before
-- the end of this one. It stops at the first range that ends before this one
-- starts, because all ranges before that range end earlier. A walk of all
-- ranges of the register for each value was quadratic.
rangesConflict :: [(Int, Int)] -> Occupied -> Bool
rangesConflict ranges occupied = any conflicts ranges
  where
    conflicts (from, to) = search to
      where
        search limit =
          case IntMap.lookupLE limit occupied of
            Just (from', to')
              | to' < from -> False
              | to == from' && from < to -> search (from' - 1)
              | to' == from && from' < to' -> search (from' - 1)
              | otherwise -> True
            Nothing -> False

-- | The saves of every cold call, by the number of the call: the pool index
-- of each value that lives across the call in a register the call clobbers,
-- with the pool index of the register that keeps it during the call, or -1
-- for a frame slot.
--
-- The values come from the live-out sets and a walk back through the block,
-- so a save is exact where the interval is not: a value whose interval only
-- spans the call is dead there, and its register may go. A preserved
-- register keeps a value when the call is a C call, no interval holds the
-- register at the call, and the register costs the function nothing more:
-- the convention does not charge for it, or the function saves it already.
coldSaves :: Encoded -> Int -> Int -> Bool -> Bool -> UArray Int Int -> UArray Int Int -> UArray Int Int -> Maybe (Live s) -> STUArray s Int Int -> STUArray s Int Int -> ST s [(Int, [(Int, Int)])]
coldSaves encoded poolSize volatileCount preservedCost pairedSaves starts ends order live assigned used
  | not (any isColdCall (elems (encInstructionCall encoded))) = pure []
  | otherwise = do
      let valueCount = encValues encoded
          -- A mask holds the preserved registers, one bit each.
          keepers = min 62 (poolSize - volatileCount)
      -- The preserved registers free at each cold call, found by a sweep
      -- over the intervals in order of their start. Each register remembers
      -- the furthest end of the intervals it has held so far.
      !free <- newInts (lengthOf (encInstructionCall encoded)) 0
      !reach <- newInts poolSize minBound
      !cursor <- newInts 1 0
      forBlocks encoded $ \index ->
        forBlockInstructions encoded index $ \number position ->
          when (isColdCall (encInstructionCall encoded ! number)) $ do
            let admit = do
                  !at <- readInt cursor 0
                  when (at < valueCount && starts ! (order ! at) <= position) $ do
                    let value = order ! at
                    !register <- readInt assigned value
                    when (register >= 0) (readInt reach register >>= writeInt reach register . max (ends ! value))
                    writeInt cursor 0 (at + 1)
                    admit
            admit
            forUpTo keepers $ \bit -> do
              let register = volatileCount + bit
              held <- (>= position) <$> readInt reach register
              saved <- if preservedCost then readFlag used register else pure True
              when (not held && saved) (addTo free number (1 `shiftL` bit))
      -- The values live after each cold call, from a walk back through
      -- every block that has one.
      !scratch <- newBits 1 valueCount
      result <- newSTRef []
      forBlocks encoded $ \index -> do
        let first = encBlockInstructions encoded ! index
            end = encBlockInstructions encoded ! (index + 1)
        when (anyCall isColdCall encoded first end) $ do
          clearRow scratch 0
          traverse_ (\sets -> forLive sets liveOut index (setBit scratch 0)) live
          forRow (encTerminatorReads encoded) index (setBit scratch 0)
          forDownFrom (end - 1) first $ \number -> do
            forRow (encResults encoded) number (clearBit scratch 0)
            let convention = encInstructionCall encoded ! number
            when (isColdCall convention) $ do
              clobbered <- newSTRef []
              forBits scratch 0 $ \value -> do
                !register <- readInt assigned value
                when (register >= 0 && (convention == callColdAihc || register < volatileCount)) $
                  modifySTRef' clobbered (register :)
              registers <- reverse <$> readSTRef clobbered
              -- Paired saves go to the frame two at a time, so only the
              -- odd one out takes a register, which may spare the frame a
              -- slot.
              let count = length registers
                  allowed
                    | pairedSaves = count `mod` 2
                    | otherwise = count
              mask <- if convention == callColdC then readInt free number else pure 0
              let place _ _ [] = pure []
                  place left bits (register : rest)
                    | left > 0 && bits /= 0 = do
                        let bit = countTrailingZeros bits
                        writeFlag used (volatileCount + bit) True
                        ((register, volatileCount + bit) :) <$> place (left - 1) (bits .&. complement (1 `shiftL` bit)) rest
                    | otherwise = ((register, -1) :) <$> place left bits rest
              pairs <- place allowed mask registers
              when (count > 0) (modifySTRef' result ((number, pairs) :))
            forRow (encReads encoded) number (setBit scratch 0)
      readSTRef result

-- | How many entries of a row equal a number.
{-# INLINE countRow #-}
countRow :: Rows -> Int -> Int -> Int
countRow rows index number = go (rowFrom rows index) 0
  where
    go !at !total
      | at >= rowTo rows index = total
      | otherwise = go (at + 1) (if rowAt rows at == number then total + 1 else total)

-- | The sum of a function over the entries of a row.
{-# INLINE sumRow #-}
sumRow :: Rows -> Int -> (Int -> Int) -> Int
sumRow rows index count = go (rowFrom rows index) 0
  where
    go !at !total
      | at >= rowTo rows index = total
      | otherwise = go (at + 1) (total + count (rowAt rows at))

-- | The calls each value lives across: a bit for a hot aihc call and a bit
-- for a hot C call, and the number of the cold calls.
--
-- A value lives across a call when the call does not define it and the
-- value is live after the call. The test uses the live-out sets and a walk
-- back through each block, so it is exact where the interval is not. A
-- value whose interval only spans a call is dead after it on every path
-- through the call, so the call may clobber its register. A call that ends
-- in a trap, such as the call that reports a missing case alternative,
-- leaves nothing live and so restricts no value.
callCrossings :: Encoded -> Maybe (Live s) -> ST s (UArray Int Int, UArray Int Int)
callCrossings encoded live = do
  let valueCount = encValues encoded
  !crossed <- newInts valueCount 0
  !cold <- newInts valueCount 0
  !scratch <- newBits 1 valueCount
  forBlocks encoded $ \index -> do
    let first = encBlockInstructions encoded ! index
        end = encBlockInstructions encoded ! (index + 1)
    when (anyCall (/= callNone) encoded first end) $ do
      clearRow scratch 0
      traverse_ (\sets -> forLive sets liveOut index (setBit scratch 0)) live
      forRow (encTerminatorReads encoded) index (setBit scratch 0)
      forDownFrom (end - 1) first $ \number -> do
        forRow (encResults encoded) number (clearBit scratch 0)
        let convention = encInstructionCall encoded ! number
        when (convention /= callNone) $
          forBits scratch 0 $ \value ->
            if isColdCall convention
              then addTo cold value 1
              else readInt crossed value >>= writeInt crossed value . (.|. if convention == callAihc then crossesAihc else crossesC)
        forRow (encReads encoded) number (setBit scratch 0)
  (,) <$> freezeInts crossed <*> freezeInts cold

crossesAihc, crossesC :: Int
crossesAihc = 1
crossesC = 2

-- | The first of two searches that finds a register.
{-# INLINE orElse #-}
orElse :: ST s Int -> ST s Int -> ST s Int
orElse first second = first >>= \register -> if register >= 0 then pure register else second

-- | Whether a value earns the register it would take.
--
-- A value in a frame slot costs one memory access per definition and per use.
-- A value in a register costs none of those, and instead the prologue saves
-- the register once and every exit restores it. So the register pays for
-- itself once the value is touched more often than the function has exits
-- plus the one save.
--
-- Several values that share a register pay the save and the restores once
-- between them, so a value that clears the bar alone is never a loss and a
-- register that several values share is a gain beyond what the bar counts.
-- The counts come from 'accessCounts'.
earnedRegisters :: Encoded -> Bool -> STUArray s Int Int -> ST s (STUArray s Int Int)
earnedRegisters encoded preservedCost counts = do
  !earns <- newFlags (encValues encoded) True
  when preservedCost $
    forUpTo (encValues encoded) $ \value -> do
      !count <- readInt counts value
      writeFlag earns value (count > 1 + encExits encoded)
  pure earns

-- | How often the function touches each value, weighted by the loops that
-- enclose the touch: once where it defines it, and once for every place it
-- reads it. A value read twice by one instruction counts twice, because
-- instruction selection reads it twice.
accessCounts :: Encoded -> ST s (STUArray s Int Int)
accessCounts encoded = do
  !depths <- loopDepths encoded
  !counts <- newInts (encValues encoded) 0
  forBlocks encoded $ \index -> do
    !depth <- readInt depths index
    -- A touch inside a loop happens once for every turn of the loop, so it
    -- counts for more. The weight is a power of ten per loop that encloses
    -- the block, which is the usual guess in the absence of a profile, and
    -- it is capped so that a deep nest cannot overflow the count.
    -- A cold block is a slow path, so its touches count for nothing. Then
    -- a value that only a slow path touches cannot take the register of a
    -- value that the fast path touches, and a value that the fast path
    -- touches only a little is the first that the fast path keeps.
    let weight
          | encBlockCold encoded ! index == 1 = 0
          | otherwise = loopWeight depth
        add value = addTo counts value weight
    forRow (encBlockParameters encoded) index add
    forBlockInstructions encoded index $ \number _ -> do
      forRow (encResults encoded) number add
      forRow (encReads encoded) number add
    forRow (encTerminatorReads encoded) index add
  -- A parameter arrives before the first block.
  forUpTo (lengthOf (encParameters encoded)) (\at -> addTo counts (encParameters encoded ! at) 1)
  pure counts

-- | Ten to the power of the loop depth, at most a thousand.
loopWeight :: Int -> Int
loopWeight depth
  | depth <= 0 = 1
  | depth == 1 = 10
  | depth == 2 = 100
  | otherwise = 1000

-- | How many loops enclose each block. An edge whose target does not come
-- after its source closes a loop, and the target is its head. The body of
-- the loop is the head and each block that reaches the source of the edge
-- without a pass through the head: a natural loop. A block that leaves the
-- loop, such as a tail call or a cold path, is not in the body, so its
-- touches do not count as touches in the loop. An edge back to a block
-- that the order breaks apart from its loop gives a smaller body, which
-- costs a little code quality and no correctness: the depth only weights
-- the count of touches.
loopDepths :: Encoded -> ST s (STUArray s Int Int)
loopDepths encoded
  -- Most functions have no loop, and then no block needs a walk.
  | hasBackEdge 0 = loopBodies encoded
  | otherwise = newInts (encBlocks encoded) 0
  where
    targets = encTargets encoded
    hasBackEdge !index = index < encBlocks encoded && (goesBack index (rowFrom targets index) || hasBackEdge (index + 1))
    goesBack !index !at = at < rowTo targets index && (rowAt targets at <= index || goesBack index (at + 1))

-- | 'loopDepths' for a function that has a loop.
loopBodies :: Encoded -> ST s (STUArray s Int Int)
loopBodies encoded = do
  let blockCount = encBlocks encoded
  !predecessors <- buildRows blockCount (\act -> forBlocks encoded (\index -> forRow (encTargets encoded) index (`act` index)))
  !depths <- newInts blockCount 0
  -- The mark of each block is the number of the last back edge that put
  -- it in a body, so that a block counts once for each loop.
  !marks <- newInts blockCount (-1)
  !stack <- newInts (max 1 blockCount) 0
  !edge <- newInts 1 0
  forBlocks encoded $ \source ->
    forRow (encTargets encoded) source $ \head' ->
      when (head' <= source) $ do
        !number <- readInt edge 0
        writeInt edge 0 (number + 1)
        writeInt marks head' number
        addTo depths head' 1
        let visit block top = do
              !mark <- readInt marks block
              if mark == number
                then pure top
                else do
                  writeInt marks block number
                  addTo depths block 1
                  writeInt stack top block
                  pure (top + 1)
            drain top
              | top <= 0 = pure ()
              | otherwise = do
                  !block <- readInt stack (top - 1)
                  let push at next
                        | at >= rowTo predecessors block = pure next
                        | otherwise = visit (rowAt predecessors at) next >>= push (at + 1)
                  next <- push (rowFrom predecessors block) (top - 1)
                  drain next
        start <- visit source 0
        drain start
  pure depths

-- | The values in the order the scan visits them: by the start of the
-- interval, then the values that lead, then the number of the value.
--
-- A value with a hint of its own, or with a partner placed before it, has a
-- claim on a register. It leads, so it goes before the values that are
-- defined at the same position and have no claim.
orderByStart :: Encoded -> UArray Int Int -> Rows -> Rows -> ST s (UArray Int Int)
orderByStart encoded starts hints partners = do
  let positionCount = encPositions encoded
      parameterCount = lengthOf (encParameters encoded)
      earlier value at
        | at >= rowTo partners value = False
        | otherwise = starts ! rowAt partners at < starts ! value || earlier value (at + 1)
      leads value = rowTo hints value > rowFrom hints value || earlier value (rowFrom partners value)
  -- The parameters come first, in their order: a parameter that must move
  -- to a preserved register then cannot take the register an earlier
  -- parameter arrives in. The other values follow by start.
  !isParameter <- newFlags (encValues encoded) False
  forUpTo parameterCount (\at -> writeFlag isParameter (encParameters encoded ! at) True)
  !leadCursor <- newInts (positionCount + 1) 0
  !restCursor <- newInts (positionCount + 1) 0
  let cursorFor value = if leads value then leadCursor else restCursor
      forOthers act = forUpTo (encValues encoded) $ \value -> do
        parameter <- readFlag isParameter value
        unless parameter (act value)
  forOthers (\value -> addTo (cursorFor value) (starts ! value) 1)
  !total <- newInts 1 parameterCount
  forUpTo (positionCount + 1) $ \position -> do
    !leaders <- readInt leadCursor position
    !rest <- readInt restCursor position
    !placed <- readInt total 0
    writeInt leadCursor position placed
    writeInt restCursor position (placed + leaders)
    writeInt total 0 (placed + leaders + rest)
  !order <- newInts (encValues encoded) 0
  forUpTo parameterCount (\at -> writeInt order at (encParameters encoded ! at))
  forOthers $ \value -> do
    !at <- readInt (cursorFor value) (starts ! value)
    writeInt (cursorFor value) (starts ! value) (at + 1)
    writeInt order at value
  freezeInts order

-- Uses

-- | How many times the function reads each value, unweighted.
--
-- Each Lir pass that removes or rewrites an instruction counts the reads
-- again, so the count must be cheap. Thus 'Occurrences.countST' does the
-- counting.
readCounts :: Function -> MonoidMap Var (Sum Int)
readCounts function = Occurrences.countST $ \yield -> do
  let count operand =
        case operand of
          OperandVar var -> yield var
          OperandLiteral _ -> pure ()
  for_ (functionBlocks function) $ \block -> do
    for_ (blockInstructions block) (forOperationOperands count . instructionOperation)
    forTerminatorOperands count (blockTerminator block)

-- | Every read of a value by one operation, in order and with repeats.
operationReads :: Operation -> [Var]
operationReads = getConst . forOperationOperands (Const . operandVar)

-- | Every read of a value by one terminator, in order and with repeats.
terminatorReads :: Terminator -> [Var]
terminatorReads = getConst . forTerminatorOperands (Const . operandVar)

operandVar :: Operand -> [Var]
operandVar operand =
  case operand of
    OperandVar var -> [var]
    OperandLiteral _ -> []
