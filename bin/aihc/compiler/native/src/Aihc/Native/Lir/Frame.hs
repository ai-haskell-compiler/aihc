{-# LANGUAGE OverloadedStrings #-}

-- | The stack frame of a function: its layout, its slots, and its
-- prologue.
module Aihc.Native.Lir.Frame
  ( overflowBytes,
    overflowSlot,
    StackArea (..),
    functionHeader,
    functionEntry,
    functionLabels,
    elideSlotReloadsWith,
    slotStep,
    functionLayout,
    hasBlockFrame,
    isCall,
    functionPrologue,
    coldCallSaves,
  )
where

import Aihc.Lir.RegAlloc (Allocation (..), Interval (..), allocateRegistersFor, operationReads, terminatorReads)
import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend
  ( Ctx (..),
    Held,
    Layout (..),
    Location (..),
    MoveSource (..),
    NativeBackend (..),
    NativeM,
    SlotEffect (..),
    SlotStep (..),
    Source (..),
    frameBytes,
    unsupported,
  )
import Aihc.Native.Lir.Operand (home, parallelMove)
import Aihc.Native.Object (Name (..), SectionRole (..))
import Control.Monad (when)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set

-- | The bytes of the stack block that carries the aihc arguments after the
-- argument registers.
overflowBytes :: NativeBackend statement register error -> Int -> Int
overflowBytes backend count =
  ((max 0 (count - length (nbAihcArgumentRegisters backend)) * 8 + 15) `div` 16) * 16

-- | The byte offset in a stack block of the given size of the argument at
-- the given position after the argument registers. See 'nbOverflowHomes'.
overflowSlot :: NativeBackend statement register error -> Int -> Int -> Int
overflowSlot backend bytes position
  | nbOverflowHomes backend = bytes - 8 * (position + 1)
  | otherwise = 8 * position

-- | One stack allocation: its size, its alignment, and the values that hold
-- its address.
data StackArea = StackArea !Integer !Integer ![Var]

-- | The statements before the prologue of a function.
functionHeader :: NativeBackend statement register error -> Function -> [statement]
functionHeader backend function = functionLabels backend function <> functionEntry backend function

-- | The first statements after the label of the code of a frame.
functionEntry :: NativeBackend statement register error -> Function -> [statement]
functionEntry backend function = maybe [] (const (nbInfoEntry backend)) (functionInfo function)

-- | The alignment and the label of a function, and the statements between
-- them.
functionLabels :: NativeBackend statement register error -> Function -> [statement]
functionLabels backend function =
  [nbSection backend TextSection, nbAlign backend (maybe id (const (max 3)) (functionInfo function) (nbCodeAlign backend))]
    <> [nbGlobal backend symbol | functionLinkage function == Export]
    -- The prefix has its own symbol, and the symbol of the function starts no
    -- atom. Thus the linker keeps the two together.
    <> case functionInfo function of
      Just info -> [nbLabel backend (SymbolName (symbol <> "_i"))] <> nbInfoPrefix backend symbol (nbSymbol backend info) <> [nbInnerLabel backend symbol]
      Nothing -> [nbLabel backend (SymbolName symbol)]
  where
    symbol = nbSymbol backend (functionName function)

-- | Drop a read that the destination register already holds, and a store
-- of what the slot already holds.
elideSlotReloadsWith :: (statement -> Maybe SlotEffect) -> [statement] -> [statement]
elideSlotReloadsWith asCode = go IntMap.empty
  where
    go _ [] = []
    go held (statement : rest) =
      let SlotStep keep next = slotStep held (asCode statement)
       in if keep then statement : go next rest else go next rest

slotStep :: Held -> Maybe SlotEffect -> SlotStep
slotStep held effect = case effect of
  Nothing -> SlotStep True IntMap.empty
  Just Forgets -> SlotStep True IntMap.empty
  Just (LoadsSlot register offset) -> reads' register (FromSlot offset)
  Just (MovesRegister destination source)
    | IntMap.lookup source held == Just (FromRegister destination) -> SlotStep False held
    | otherwise -> reads' destination (FromRegister source)
  Just (StoresSlot register offset)
    | IntMap.lookup register held == Just (FromSlot offset) -> SlotStep False held
    | otherwise -> SlotStep True (IntMap.insert register (FromSlot offset) (forgetSource (FromSlot offset) held))
  Just (WritesSlot offset) -> SlotStep True (forgetSource (FromSlot offset) held)
  Just (Writes registers) -> SlotStep True (foldr invalidate held registers)
  where
    reads' register source
      | IntMap.lookup register held == Just source = SlotStep False held
      | otherwise = SlotStep True (IntMap.insert register source (invalidate register held))
    invalidate register = forgetSource (FromRegister register) . IntMap.delete register

-- | Remove the registers whose contents came from a source. Most of the time
-- there is no such register, and the state stays as it is.
forgetSource :: Source -> Held -> Held
forgetSource source held
  | IntMap.foldr (\other found -> other == source || found) False held = IntMap.filter (/= source) held
  | otherwise = held

functionLayout :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> [StackArea] -> Function -> NativeM error (Layout register)
functionLayout backend signatures allocations function = do
  let blocks = functionBlocks function
      convention = functionConvention function
      allocation = allocateRegistersFor (nbRegistersFor backend convention function) signatures function
      calls = [operation | block <- blocks, Instruction _ operation <- blockInstructions block, isCall operation]
      callsAihc = any ((== AihcConvention) . callConvention signatures) calls
      savedRegisters =
        case convention of
          AihcConvention -> []
          CConvention
            | callsAihc -> nbPreservedRegisters backend
            | otherwise -> [register | register <- allocationUsed allocation, register `elem` nbPreservedRegisters backend]
      registerCount = length (nbAihcArgumentRegisters backend)
      -- A spilled aihc parameter after the argument registers keeps its
      -- incoming slot. See 'nbOverflowHomes'.
      overflowParameters
        | nbOverflowHomes backend && convention == AihcConvention =
            Map.fromList [(var, index - registerCount) | (index, (var, _)) <- zip [0 ..] (functionParameters function), index >= registerCount]
        | otherwise = Map.empty
      incomingHomes = [(var, position) | var <- allocationSpills allocation, Just position <- [Map.lookup var overflowParameters]]
      slots = Map.map (* 8) (shareSlots function [interval | interval <- allocationSpillIntervals allocation, Map.notMember (intervalVar interval) overflowParameters])
      slotCount = Set.size (Set.fromList (Map.elems slots))
      -- The cold calls share one area of the frame. Each call puts what it
      -- saves there in order, so that the slots are next to each other. A
      -- block frame starts the area where its stack allocations would start.
      coldArea = maximum (0 : [length [() | (_, Nothing) <- saves] | saves <- IntMap.elems (allocationColdSaves allocation)])
      coldBase
        | isJust blockFrames = nbBlockFrameBase backend
        | otherwise = 8 * slotCount
      coldSaves = IntMap.map (placeColdSaves coldBase) (allocationColdSaves allocation)
      slotsEnd = 8 * (slotCount + coldArea)
      saved = zip savedRegisters [slotsEnd, slotsEnd + 8 ..]
      tailCallFrame = nbTailCallFrame backend signatures function
      -- The spill slots of a function with block frames are in the red
      -- zone. Each block frame goes below them. A function with stack
      -- allocations keeps one frame.
      slotsInRedZone = not (Map.null slots) && 8 * slotCount <= nbRedZone backend && null allocations
      blockFrames
        | convention == AihcConvention,
          Map.null slots || slotsInRedZone,
          null incomingHomes,
          not (null calls),
          not tailCallFrame =
            blockFrameLabels (Set.fromList [var | StackArea _ _ addresses <- allocations, var <- addresses]) blocks
        | otherwise = Nothing
      allocsStart
        | isJust blockFrames = coldBase + 8 * coldArea
        | otherwise = slotsEnd + 8 * length saved
  allocs <- placeAllocations backend allocsStart allocations
  let end = case Map.elems allocs of
        [] -> allocsStart
        placed -> maximum [offset + allocated | (offset, allocated) <- placed]
      redZoneSlotBytes = if isJust blockFrames then 8 * slotCount else 0
      -- A block frame also goes below the slots in the red zone.
      grow candidate
        | redZoneSlotBytes == 0 || nbBlockFrameDrop backend candidate >= end + redZoneSlotBytes = candidate
        | otherwise = grow (candidate + 16)
      size = grow (((end + 15) `div` 16) * 16)
  case nbMaxFrameBytes backend of
    Just limit | size > limit -> unsupported backend ("function " <> unSymbol (functionName function) <> " needs a frame larger than 32000 bytes")
    _ -> pure ()
  let layout =
        Layout
          { layoutRegisters = allocationRegisters allocation,
            layoutSlots = if isJust blockFrames then Map.map (subtract redZoneSlotBytes) slots else slots,
            layoutSaved = saved,
            layoutColdSaves = coldSaves,
            layoutAllocs = allocs,
            layoutSize = size,
            layoutFramed = isNothing blockFrames && (size > 0 || not (null calls) || tailCallFrame),
            layoutBlockFrames = blockFrames
          }
      incoming = overflowBytes backend (length (functionParameters function))
      -- The slots go below the stack pointer, so the function needs no frame.
      redZone =
        convention == AihcConvention
          && null calls
          && null allocations
          && coldArea == 0
          && not (Map.null slots)
          && 8 * slotCount <= nbRedZone backend
      placed
        | redZone =
            layout
              { layoutSlots = Map.map (subtract (8 * slotCount)) slots,
                layoutSize = 0,
                layoutFramed = False,
                layoutBlockFrames = Nothing
              }
        | otherwise = layout
  pure placed {layoutSlots = Map.union (layoutSlots placed) (Map.fromList [(var, incomingSlot backend placed incoming position) | (var, position) <- incomingHomes])}

-- | Give each spilled value the number of a frame slot.
--
-- Two values share a slot when their live intervals do not overlap. A jump
-- argument and the block parameter that it reaches prefer the same slot.
-- Then the jump moves nothing. Without this, a jump from a block with many
-- spilled values copied each one from its slot to the slot of the
-- parameter, with a load and a store.
--
-- A jump writes its parameters before the block that receives them
-- starts, so the write is outside the interval of the parameter. The write
-- is safe all the same: a value that is live after the jump is live at the
-- start of the block, and its interval then overlaps the interval of the
-- parameter. The register allocator gives its registers by the same rule.
--
-- The intervals come from the register allocator, in the order in which the
-- function defines the values.
shareSlots :: Function -> [Interval] -> Map Var Int
shareSlots function intervals
  | length spilled < 2 = Map.fromList (zip spilled [0 ..])
  | otherwise = scan (List.sortOn (\(_, (start, _)) -> start) ordered) Map.empty [] 0 Map.empty
  where
    spilled = map intervalVar intervals
    spilledSet = Set.fromList spilled
    -- The definition order breaks ties between equal starts.
    ordered = [(intervalVar interval, (intervalStart interval, intervalEnd interval)) | interval <- intervals]
    partners =
      Map.fromListWith
        (<>)
        ( concat
            [ [(argument, [parameter]), (parameter, [argument])]
            | block <- functionBlocks function,
              target <- terminatorTargets (blockTerminator block),
              Just receiver <- [Map.lookup (targetLabel target) parametersOf],
              (OperandVar argument, parameter) <- zip (targetArguments target) receiver,
              Set.member argument spilledSet,
              Set.member parameter spilledSet
            ]
        )
    parametersOf = Map.fromList [(blockLabel block, map fst (blockParameters block)) | block <- functionBlocks function]
    -- The active slots by the end of the interval that holds each one, with
    -- the number of the values before it, the free slots, and the next new
    -- slot. The slot that a later value took is the first free slot.
    scan pending active free next assigned =
      case pending of
        [] -> assigned
        (var, (start, end)) : rest ->
          let (expired, still) = Map.spanAntitone ((< start) . fst) active
              free' = map snd (List.sortOn (negate . fst) [(number, slot') | ((_, number), slot') <- Map.toList expired]) <> free
              preferred = [partnerSlot | partner <- Map.findWithDefault [] var partners, Just partnerSlot <- [Map.lookup partner assigned], partnerSlot `elem` free']
              (slot, free'', next') = case preferred <> free' of
                chosen : _ -> (chosen, List.delete chosen free', next)
                [] -> (next, free', next + 1)
           in scan rest (Map.insert (end, Map.size assigned) slot still) free'' next' (Map.insert var slot assigned)

-- | The blocks that make a call, when each of them can have a frame of its
-- own instead of a frame for the full function.
--
-- An aihc function preserves no register and ends in a tail call, so it
-- needs a frame only for its spill slots, for the return address across a
-- call, and for the stack allocations. When it has no spill slots, only a
-- block that makes a call needs the frame. That block makes the frame at
-- its start and removes it before its terminator, so the path that does not
-- call has no frame setup at all. Each block frame has the same layout, so
-- a stack allocation is at the same address in each of them.
--
-- An instruction that uses a stack allocation must be in a block that
-- calls, because only there is the memory above the stack pointer. A
-- terminator must not use one. Otherwise, the function keeps a frame for
-- its full body. The memory keeps its contents from one block frame to the
-- next, because the code between two block frames writes nothing below the
-- stack pointer. A signal handler on the same stack can write there, but
-- each producer of stack.alloc writes and reads the memory in one block.
blockFrameLabels :: Set Var -> [Block] -> Maybe (Set Label)
blockFrameLabels allocations blocks
  | all allowed blocks = Just callers
  | otherwise = Nothing
  where
    callers = Set.fromList [blockLabel block | block <- blocks, any (isCall . instructionOperation) (blockInstructions block)]
    allowed block =
      not (any allocation (terminatorReads (blockTerminator block)))
        && ( blockLabel block `Set.member` callers
               || not (any (any allocation . operationReads . instructionOperation) (blockInstructions block))
           )
    allocation = (`Set.member` allocations)

-- | Whether the block has a frame of its own.
hasBlockFrame :: Ctx register -> Label -> Bool
hasBlockFrame ctx label = maybe False (Set.member label) (layoutBlockFrames (ctxLayout ctx))

isCall :: Operation -> Bool
isCall operation =
  case operation of
    Call _ _ -> True
    CallIndirect {} -> True
    _ -> False

callConvention :: Map Symbol Signature -> Operation -> CallingConvention
callConvention signatures operation =
  case operation of
    Call symbol _ -> maybe AihcConvention signatureConvention (Map.lookup symbol signatures)
    CallIndirect _ _ signature -> signatureConvention signature
    _ -> AihcConvention

placeAllocations :: NativeBackend statement register error -> Int -> [StackArea] -> NativeM error (Map Var (Int, Int))
placeAllocations backend = go Map.empty
  where
    go placed _ [] = pure placed
    go placed next (StackArea size alignment addresses : rest) = do
      when (alignment > 16) $ unsupported backend "stack.alloc alignment above 16"
      let start = roundUp (fromInteger alignment) next
      go (foldr (`Map.insert` (start, fromInteger size)) placed addresses) (start + fromInteger size) rest
    roundUp alignment value = ((value + alignment - 1) `div` alignment) * alignment

functionPrologue :: (Eq register) => NativeBackend statement register error -> Ctx register -> NativeM error [statement]
functionPrologue backend ctx = do
  let parameters = functionParameters function
      moves =
        case functionConvention function of
          AihcConvention ->
            parallelMove
              backend
              [ (home ctx var, SourceLocation (parameterLocation index))
              | (index, (var, _)) <- zip [0 ..] parameters
              ]
          CConvention -> nbCParameterMoves backend ctx
  pure
    ( nbPrologueFrame backend (layoutFramed layout) (layoutSize layout)
        <> saveRegisters backend ctx
        <> moves
    )
  where
    function = ctxFunction ctx
    layout = ctxLayout ctx
    parameterLocation index
      | index < length (nbAihcArgumentRegisters backend) = LocRegister (nbAihcArgumentRegisters backend !! index)
      | otherwise = LocSlot (incomingSlot backend layout (ctxIncomingOverflow ctx) (index - length (nbAihcArgumentRegisters backend)))

-- | The offset above the stack pointer of an incoming aihc argument after
-- the argument registers.
incomingSlot :: NativeBackend statement register error -> Layout register -> Int -> Int -> Int
incomingSlot backend layout incoming position =
  frameBytes backend layout + nbReturnAddressGap backend + overflowSlot backend incoming position

saveRegisters :: NativeBackend statement register error -> Ctx register -> [statement]
saveRegisters backend ctx =
  [nbSaveReg backend register offset | (register, offset) <- layoutSaved (ctxLayout ctx)]

-- | Give the saves of one cold call that go to the frame the slots of the
-- area from an offset on, in order.
placeColdSaves :: Int -> [(register, Maybe register)] -> [(register, Location register)]
placeColdSaves = go
  where
    go _ [] = []
    go next ((register, Just keeper) : rest) = (register, LocRegister keeper) : go next rest
    go next ((register, Nothing) : rest) = (register, LocSlot next) : go (next + 8) rest

-- | Put the saves of a cold call around its statements. The saves come
-- first, before the argument moves overwrite anything. The values come back
-- last, after the results have left the result registers, which a value
-- may have occupied. A value goes to its own register or slot, so the
-- moves are independent of one another.
coldCallSaves :: (Eq register) => NativeBackend statement register error -> Ctx register -> Int -> [statement] -> [statement]
coldCallSaves backend ctx number statements =
  case IntMap.lookup number (layoutColdSaves (ctxLayout ctx)) of
    Nothing -> statements
    Just saves ->
      concat [nbMove backend keeper register | (register, LocRegister keeper) <- saves]
        <> nbStoreSlots backend [(register, offset) | (register, LocSlot offset) <- saves]
        <> statements
        <> concat [nbMove backend register keeper | (register, LocRegister keeper) <- saves]
        <> nbLoadSlots backend [(register, offset) | (register, LocSlot offset) <- saves]
