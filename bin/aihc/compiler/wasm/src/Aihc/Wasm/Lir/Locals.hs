{-# LANGUAGE OverloadedStrings #-}

-- | The locals of a function: the instructions that need none, and the
-- values that can share one.
module Aihc.Wasm.Lir.Locals
  ( valueReaders,
    deferredInstructions,
    operandVars,
    assignLocals,
  )
where

import Aihc.Lir.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Aihc.Wasm.Lir.Monad (Fn (..), Line (..), LocalOp (..), Slot (..))
import Aihc.Wasm.Lir.Type (wasmType)
import Data.Functor.Const (Const (..))
import Data.List (elemIndex, foldl', sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The number of reads of each value and the blocks that read it. The
-- result of a compare-and-swap or of an atomic operation is also read by
-- the code of its own instruction.
valueReaders :: [Block] -> MonoidMap Var (Sum Int, Set Label)
valueReaders blocks =
  MonoidMap.fromList
    [ (var, (1, Set.singleton (blockLabel block)))
    | block <- blocks,
      var <-
        concat
          [ operationReads results operation
          | Instruction results operation <- blockInstructions block
          ]
          <> terminatorReads (blockTerminator block)
    ]
  where
    operationReads results operation =
      getConst (forOperationOperands (Const . operandVars) operation)
        <> case operation of
          CompareSwap {} -> results <> results
          AtomicRmw {} -> results <> results
          _ -> []

-- | The instructions that the code of their only reader computes, by
-- result. Such an instruction has no effect and cannot trap. Its result is
-- a candidate that only one instruction of the block reads. A load can wait
-- only when no instruction writes memory before the reader runs. The reader
-- runs when its own reader runs, if it also waits.
deferredInstructions :: MonoidMap Var (Sum Int) -> Set Var -> [Block] -> Map Var Instruction
deferredInstructions uses candidates = Map.unions . map blockDeferred
  where
    blockDeferred block =
      let instructions = blockInstructions block
          indexed = zip [0 :: Int ..] instructions
          readers =
            Map.fromList
              ( [(var, index) | (index, Instruction _ operation) <- indexed, var <- getConst (forOperationOperands (Const . operandVars) operation)]
                  <> [(var, length instructions) | var <- terminatorReads (blockTerminator block)]
              )
          writes = Set.fromList [index | (index, Instruction _ operation) <- indexed, writesMemory operation]
          step (index, instruction@(Instruction results operation)) (deferred, roots) =
            case results of
              [var]
                | deferrable operation,
                  MonoidMap.get var uses == 1,
                  Set.member var candidates,
                  Just reader <- Map.lookup var readers,
                  reader > index,
                  root <- Map.findWithDefault reader reader roots,
                  not (readsMemory operation) || maybe True (>= root) (Set.lookupGT index writes) ->
                    (Map.insert var instruction deferred, Map.insert index root roots)
              _ -> (deferred, roots)
       in fst (foldr step (Map.empty, Map.empty) indexed)
    deferrable operation =
      case operation of
        Binary op _ _ _ -> op `notElem` [DivS, DivU, RemS, RemU, Pdep, Pext]
        Unary {} -> True
        Compare {} -> True
        FloatBinary {} -> True
        FloatUnary {} -> True
        FloatMulAdd {} -> True
        Convert op _ _ _ -> op `notElem` [FToIS, FToIU]
        PtrToInt _ -> True
        PtrFromInt _ -> True
        Select {} -> True
        PtrAdd _ _ -> True
        _ -> readsMemory operation
    readsMemory operation =
      case operation of
        Load {} -> True
        LoadDependent {} -> True
        LoadInvariant {} -> True
        _ -> False
    writesMemory operation =
      case operation of
        Store {} -> True
        StoreAtomic {} -> True
        CompareSwap {} -> True
        AtomicRmw {} -> True
        Fence _ -> True
        Call _ _ -> True
        CallIndirect {} -> True
        _ -> False

terminatorReads :: Terminator -> [Var]
terminatorReads = getConst . forTerminatorOperands (Const . operandVars)

operandVars :: Operand -> [Var]
operandVars operand = case operand of
  OperandVar var -> [var]
  OperandLiteral _ -> []

-- | Give each local an index, and render the body with the indices. The
-- result is also the types of the local declarations after the parameters.
--
-- A value that an instruction read from the operand stack needs a
-- @local.tee@ only when other code reads it from its local. A value that
-- stays in a local needs a @local.set@, or a @drop@ when no code reads it.
assignLocals :: Fn -> Set Var -> [Line] -> ([Text], [Text])
assignLocals fn consumed body = (map snd declared, map render resolved)
  where
    readVars = Set.fromList ([var | LineLocal LocalGet (SlotVar var) <- body] <> [var | LineCopy LocalGet var _ <- body])
    unresolved = concatMap resolve body
    resolve line =
      case line of
        LineDef var
          | Set.member var consumed -> [Right (LocalTee, SlotVar var, Nothing) | Set.member var readVars]
          | Set.member var readVars -> [Right (LocalSet, SlotVar var, Nothing)]
          | otherwise -> [Left "\tdrop"]
        LineLocal op slot -> [Right (op, slot, Nothing)]
        LineCopy op var copy -> [Right (op, SlotVar var, Just copy)]
        LineText text -> [Left text]
    -- A copy is useless when the argument and the parameter share a local.
    copySlots = Map.fromListWith (<>) [(copy, [slotId slot]) | Right (_, slot, Just copy) <- unresolved]
    useless = Map.keysSet (Map.filter sameSlot copySlots)
    sameSlot slots = case slots of
      [one, two] -> one == two
      _ -> False
    resolved =
      combineTee
        [ fmap (\(op, slot, _) -> (op, slot)) item
        | item <- unresolved,
          case item of
            Right (_, _, Just copy) -> not (Set.member copy useless)
            _ -> True
        ]
    combineTee items =
      case items of
        Right (LocalSet, slot) : Right (LocalGet, slot') : rest
          | slot == slot' -> Right (LocalTee, slot) : combineTee rest
        item : rest -> item : combineTee rest
        [] -> []
    parameters = functionParameters (fnFunction fn)
    parameterCount = length parameters
    used = Set.fromList [slot | Right (_, slot, _) <- unresolved]
    values = Set.fromList [var | SlotVar var <- Set.toList used] <> Set.fromList (map fst parameters)
    blocks = functionBlocks (fnFunction fn)
    definitions =
      [ var
      | block <- blocks,
        var <- map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block),
        Set.member var values
      ]
    valueType var = wasmType (Map.findWithDefault I64 var (fnTypes fn))
    (coloring, slotTypes) =
      colorLocals
        (interference fn values)
        (copyPartners blocks)
        [(var, wasmType ty) | (var, ty) <- parameters]
        [(var, valueType var) | var <- definitions]
        (Map.keysSet (fnAllocs fn))
    special = [slot | slot <- Set.toList used, not (isVar slot)]
    isVar slot = case slot of
      SlotVar _ -> True
      _ -> False
    specialIds = Map.fromList (zip special [Map.size slotTypes ..])
    specialType slot = case slot of
      SlotScratch ty -> ty
      _ -> "i32"
    slotId slot = case slot of
      SlotVar var -> Map.findWithDefault 0 var coloring
      _ -> Map.findWithDefault 0 slot specialIds
    types = slotTypes <> Map.fromList [(index, specialType slot) | (slot, index) <- Map.toList specialIds]
    counts :: MonoidMap Int (Sum Int)
    counts = Occurrences.count [slotId slot | Right (_, slot) <- resolved]
    -- The most used locals take the indices that encode in one byte. Each
    -- of the two groups is sorted by type, so that the declarations are a
    -- few runs of one type.
    others = sortOn (negate . flip MonoidMap.get counts) [index | index <- Map.keys types, index >= parameterCount, MonoidMap.nonNullKey index counts]
    (hot, cold) = splitAt (max 0 (128 - parameterCount)) others
    byType = sortOn (typeOrder . (types Map.!))
    declared = [(index, types Map.! index) | index <- byType hot <> byType cold]
    indices = Map.fromList (zip [0 .. parameterCount - 1] [0 ..] <> zip (map fst declared) [parameterCount ..])
    typeOrder ty = fromMaybe 4 (elemIndex ty ["i32", "i64", "f32", "f64"])
    render item =
      case item of
        Left text -> text
        Right (op, slot) ->
          "\t" <> localOpName op <> "\t" <> T.show (Map.findWithDefault 0 (slotId slot) indices)
    localOpName op = case op of
      LocalGet -> "local.get"
      LocalSet -> "local.set"
      LocalTee -> "local.tee"

-- | The arguments of the jumps to each block parameter, and the reverse.
copyPartners :: [Block] -> MonoidMap Var [Var]
copyPartners blocks =
  MonoidMap.fromListWith
    (flip (<>))
    ( concat
        [ [(parameter, [argument]), (argument, [parameter])]
        | block <- blocks,
          Target label arguments <- terminatorTargets (blockTerminator block),
          Just target <- [Map.lookup label labels],
          (parameter, OperandVar argument) <- zip (map fst (blockParameters target)) arguments
        ]
    )
  where
    labels = Map.fromList [(blockLabel block, block) | block <- blocks]

-- | Give each value a local of its type that no value which interferes with
-- it has. The parameters keep their own locals, and the other values can
-- share them. A value in the unique set gets a local of its own. A value
-- takes the local of a copy partner when it can, so that the copy does
-- nothing. The result maps each value to a local and each local to its
-- type.
colorLocals :: MonoidMap Var (Set Var) -> MonoidMap Var [Var] -> [(Var, Text)] -> [(Var, Text)] -> Set Var -> (Map Var Int, Map Int Text)
colorLocals adjacency partners parameters values unique =
  let (coloring, slots) = foldl' place (Map.fromList initial, Map.fromList [(index, (ty, Set.singleton var, False)) | (var, index, ty) <- numbered]) values
   in (coloring, Map.map (\(ty, _, _) -> ty) slots)
  where
    numbered = [(var, index, ty) | ((var, ty), index) <- zip parameters [0 ..]]
    initial = [(var, index) | (var, index, _) <- numbered]
    place (coloring, slots) (var, ty)
      | Map.member var coloring = (coloring, slots)
      | otherwise =
          let neighbours = MonoidMap.get var adjacency
              fits (ty', members, closed) = ty' == ty && not closed && Set.disjoint members neighbours
              preferred = [index | partner <- MonoidMap.get var partners, Just index <- [Map.lookup partner coloring], Just slot <- [Map.lookup index slots], fits slot]
              free = [index | not (Set.member var unique), index <- preferred <> [index | (index, slot) <- Map.toList slots, fits slot]]
           in case free of
                index : _ -> (Map.insert var index coloring, Map.adjust (\(ty', members, closed) -> (ty', Set.insert var members, closed)) index slots)
                [] ->
                  let index = Map.size slots
                   in (Map.insert var index coloring, Map.insert index (ty, Set.singleton var, Set.member var unique) slots)

-- | The pairs of values in the set that must not share a local, from the
-- liveness of the values in the Lir function.
--
-- A value interferes with each value that is live after its instruction,
-- and the results of one instruction interfere with each other. A
-- compare-and-swap, an atomic operation, and a wide operation write a
-- result before they read all of their operands, so the result also
-- interferes with the operands. The jump to a block writes its parameters
-- at the end of the jump, so they interfere with each value that is live
-- into the block.
interference :: Fn -> Set Var -> MonoidMap Var (Set Var)
interference fn locals = foldl' blockEdges MonoidMap.empty blocks
  where
    function = fnFunction fn
    blocks = functionBlocks function
    restrict = Set.filter (`Set.member` locals)
    readsOf = restrict . Set.fromList
    parametersOf label = map fst (MonoidMap.get label (fnBlockParameters fn))
    liveIn = liveness MonoidMap.empty
    liveInOf label = MonoidMap.get label liveIn
    liveOut block = Set.unions [liveInOf (targetLabel target) | target <- terminatorTargets (blockTerminator block)]
    instructionReads (Instruction _ operation) = readsOf (getConst (forOperationOperands (Const . operandVars) operation))
    -- The values that are live into each block, without its parameters.
    liveness live =
      let live' = foldr (\block acc -> MonoidMap.set (blockLabel block) (blockLiveIn acc block) acc) live blocks
       in if live' == live then live else liveness live'
    blockLiveIn live block =
      let out = Set.unions [MonoidMap.get (targetLabel target) live | target <- terminatorTargets (blockTerminator block)]
          start = foldr transfer (Set.union out (readsOf (terminatorReads (blockTerminator block)))) (blockInstructions block)
       in Set.difference start (Set.fromList (map fst (blockParameters block)))
    transfer instruction@(Instruction results _) after =
      Set.union (Set.difference after (Set.fromList results)) (instructionReads instruction)
    blockEdges edges block =
      let targetEdges =
            foldl'
              (\acc target -> let written = parametersOf (targetLabel target) in addEdges written (Set.union (readsOf written) (liveInOf (targetLabel target))) acc)
              edges
              (terminatorTargets (blockTerminator block))
          end = Set.union (liveOut block) (readsOf (terminatorReads (blockTerminator block)))
          steps = [instructionStep instruction | instruction@(Instruction results _) <- blockInstructions block, not (any (`Map.member` fnDeferred fn) results)] <> [groupStep [] Set.empty False (terminatorReads (blockTerminator block))]
          (start, instructionEdges) = foldr edgeStep (end, targetEdges) steps
          parameters = map fst (blockParameters block)
       in addEdges parameters (Set.union start (readsOf parameters)) instructionEdges
    -- An instruction and the deferred instructions that its code computes,
    -- as one step: the results, the reads, and whether a result is written
    -- before all reads.
    instructionStep instruction@(Instruction results operation) =
      let early = case operation of
            Wide {} -> True
            CompareSwap {} -> True
            AtomicRmw {} -> True
            _ -> False
       in groupStep results (instructionReads instruction) early (getConst (forOperationOperands (Const . operandVars) operation))
    groupStep results direct early readVars =
      let group = deferredGroup readVars
          groupResults = concat [rs | Instruction rs _ <- group]
          groupReads = Set.unions (map instructionReads group)
       in (results <> groupResults, Set.difference (Set.union direct groupReads) (Set.fromList groupResults), early || not (null group))
    deferredGroup readVars =
      [ instruction'
      | var <- readVars,
        Just instruction@(Instruction _ operation) <- [Map.lookup var (fnDeferred fn)],
        instruction' <- instruction : deferredGroup (getConst (forOperationOperands (Const . operandVars) operation))
      ]
    edgeStep (results, inputs, early) (after, acc) =
      let written = addEdges results (Set.union after (readsOf results)) acc
          final = if early then addEdges results inputs written else written
       in (Set.union (Set.difference after (Set.fromList results)) inputs, final)
    addEdges vars others acc = foldl' (addEdge others) acc vars
    addEdge others acc var
      | Set.member var locals =
          let others' = Set.delete var others
           in Set.foldl' (flip (MonoidMap.adjust (Set.insert var))) (MonoidMap.adjust (Set.union others') var acc) others'
      | otherwise = acc
