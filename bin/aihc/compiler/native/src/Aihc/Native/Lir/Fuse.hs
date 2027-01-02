-- | The combination of a comparison, a load, or a rotation with the
-- instruction that uses it.
module Aihc.Native.Lir.Fuse
  ( fuseCompare,
    selectFusions,
    selectRotatedOperands,
  )
where

import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend (Ctx (..), Fused (..), Fusion (..), NativeBackend (..))
import Aihc.Native.Lir.Data (wordBytes)
import Control.Applicative ((<|>))
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

-- Blocks

fuseCompare :: NativeBackend statement register error -> Ctx register -> [Instruction] -> Terminator -> ([Instruction], Maybe Fused)
fuseCompare backend ctx instructions terminator =
  case (reverse instructions, terminator) of
    (Instruction [var] (Compare op ty (OperandVar masked) (OperandLiteral (LitInt 0))) : Instruction [maskVar] (Binary And maskTy value (OperandLiteral (LitInt mask))) : before, Branch (OperandVar condition) _ _)
      | nbCanFuseBitTest backend,
        op `elem` [Eq, Ne],
        condition == var,
        masked == maskVar,
        ty == maskTy,
        ty `elem` [I32, I64],
        MonoidMap.get var (ctxReads ctx) == 1,
        MonoidMap.get masked (ctxReads ctx) == 1,
        Just test <- maskTest op ty mask ->
          let (kept, tested) = beforeConversion before value
           in (reverse kept, Just (test tested))
    (Instruction [var] (Compare op ty left right) : before, Branch (OperandVar condition) _ _)
      | condition == var,
        MonoidMap.get var (ctxReads ctx) == 1,
        not (isFloatType ty) || nbCanFuseFloatCompare backend op ->
          case loadedOperand before left right of
            Just (kept, base, offset, other, onLeft) -> (reverse kept, Just (FusedLoadCompare op ty base offset other onLeft))
            Nothing -> (reverse before, Just (Fused op ty left right))
    _ -> (instructions, Nothing)
  where
    maskTest op ty mask
      | Just bit <- lookup mask [(2 ^ n, n) | n <- [0 .. if ty == I32 then 31 else 63]] = Just (\value -> FusedBit op ty value bit)
      | nbCanFuseMaskTest backend mask = Just (\value -> FusedMask op ty value mask)
      | otherwise = Nothing
    -- A pointer and its word have the same bits, so the test reads the
    -- pointer. The conversion comes directly before the mask, so the pointer
    -- stays live up to the test.
    beforeConversion before value = case (value, before) of
      (OperandVar word, Instruction [converted] (PtrToInt pointer@(OperandVar _)) : rest)
        | word == converted, MonoidMap.get word (ctxReads ctx) == 1 -> (rest, pointer)
      _ -> (before, value)
    -- The instructions are in reverse order. The load must come directly
    -- before the compare: 'selectFusions' moves it there before the
    -- allocation, so the base of the address stays live up to the compare.
    loadedOperand before left right
      | not (nbCanFuseLoadCompare backend) = Nothing
      | otherwise = case (fromLoad before left, fromLoad before right) of
          (Just (kept, base, offset), _) -> Just (kept, base, offset, right, True)
          (_, Just (kept, base, offset)) -> Just (kept, base, offset, left, False)
          _ -> Nothing
    fromLoad before operand = case (operand, before) of
      (OperandVar loaded, instruction : rest)
        | MonoidMap.get loaded (ctxReads ctx) == 1,
          Map.notMember loaded (ctxFusions ctx),
          [loaded] == instructionResults instruction,
          Just address <- fusibleLoad (instructionOperation instruction) ->
            Just (rest, addressBase address, addressByteOffset wordBytes address)
      _ -> Nothing
    fusibleLoad operation = case operation of
      Load ty address _ | ty == compareType -> Just address
      LoadInvariant ty address _ | ty == compareType -> Just address
      _ -> Nothing
    compareType = case reverse instructions of
      Instruction _ (Compare _ ty _ _) : _ -> ty
      _ -> F64

-- | Whether an operation can write memory or run other code. A load cannot
-- move past one.
writesMemory :: Operation -> Bool
writesMemory operation = case operation of
  Store {} -> True
  StoreAtomic {} -> True
  CompareSwap {} -> True
  AtomicRmw {} -> True
  Fence {} -> True
  GlobalSet {} -> True
  Call {} -> True
  CallIndirect {} -> True
  _ -> False

-- | The integer types that a compare can read from memory.
loadCompareType :: Type -> Bool
loadCompareType ty = ty `elem` [I8, I16, I32, I64, Ptr, Code]

-- | Move a load that only the compare of the branch reads to the place
-- directly before the compare. See 'nbCanFuseLoadCompare'. The move is
-- safe only when no instruction between the two writes memory or calls.
placeCompareLoad :: (Var -> Bool) -> Block -> Block
placeCompareLoad useOnce block =
  case (reverse (blockInstructions block), blockTerminator block) of
    (compare'@(Instruction [condition] (Compare _ ty left right)) : before, Branch (OperandVar branched) _ _)
      | condition == branched,
        useOnce condition,
        loadCompareType ty,
        Just reordered <- place ty left before <|> place ty right before ->
          block {blockInstructions = reverse (compare' : reordered)}
    _ -> block
  where
    place ty operand before = case operand of
      OperandVar loaded | useOnce loaded -> go ty loaded [] before
      _ -> Nothing
    go ty loaded later remaining = case remaining of
      instruction : rest
        | [loaded] == instructionResults instruction ->
            case instructionOperation instruction of
              Load loadTy _ _ | loadTy == ty -> Just (instruction : reverse later <> rest)
              LoadInvariant loadTy _ _ | loadTy == ty -> Just (instruction : reverse later <> rest)
              _ -> Nothing
        | writesMemory (instructionOperation instruction) -> Nothing
        | otherwise -> go ty loaded (instruction : later) rest
      [] -> Nothing

-- | Join instructions of one block that one machine instruction can do.
--
-- A left shift by a constant that only an addition reads becomes an operand
-- of the addition. A pointer addition that only a load reads becomes the
-- address of the load: the load is then a pointer addition at the position
-- of the load, and the side table gives the type. A carry or a borrow that
-- only an addition reads, through a zero extension, stays in the flags: the
-- addition moves to the position after the operation that makes the carry,
-- and reads the carry directly. The value it adds to must be a value that is
-- ready there, not a literal: a backend can load a literal with an
-- instruction that changes the flags.
-- Each rewrite keeps the reads that the allocation must see. The result
-- names the values whose one read a rewrite took with their definition:
-- the reads of every other value stay as the counts give them.
selectFusions :: NativeBackend statement register error -> MonoidMap Var (Sum Int) -> Function -> (Function, Map Var Fusion, [Var])
selectFusions backend uses function = (function {functionBlocks = [block | (block, _, _) <- selected]}, Map.unions [table | (_, table, _) <- selected], concat [removed | (_, _, removed) <- selected])
  where
    useOnce v = MonoidMap.get v uses == 1
    selected = map selectBlock (functionBlocks function)
    selectBlock block =
      let (shifted, shifts, removedShifts) = maybe (blockInstructions block, Map.empty, []) (\(accepts, _) -> selectShifts accepts (blockInstructions block)) (nbShiftedAdd backend)
          (loaded, table, removedLoads) = maybe (shifted, shifts, []) (\(accepts, _) -> selectLoads accepts shifts shifted) (nbIndexedLoad backend)
          (carried, carries, removedCarries) = if isJust (nbCarryIncrement backend) then selectCarries loaded else (loaded, Map.empty, [])
          placed = if nbCanFuseLoadCompare backend then placeCompareLoad useOnce block {blockInstructions = carried} else block {blockInstructions = carried}
       in (placed, Map.union table carries, removedShifts <> removedLoads <> removedCarries)
    selectShifts accepts instructions
      | Map.null definitions = (instructions, Map.empty, [])
      | otherwise = (concatMap rewrite instructions, Map.map (\(_, _, count) -> FusedShift count) matches, Set.toList removed)
      where
        definitions = Map.fromList [(v, operation) | Instruction [v] operation@(Binary Shl I64 (OperandVar _) (OperandLiteral (LitInt _))) <- instructions]
        shift (OperandVar s)
          | useOnce s,
            Just (Binary Shl I64 index@(OperandVar _) (OperandLiteral (LitInt count))) <- Map.lookup s definitions,
            count >= 1,
            count <= 63,
            accepts (fromInteger count) =
              Just (s, index, fromInteger count)
        shift _ = Nothing
        match operation =
          case operation of
            PtrAdd base offset -> do
              (s, index, count) <- shift offset
              Just (PtrAdd base index, s, count)
            Binary Add I64 left right ->
              ( do
                  (s, index, count) <- shift right
                  Just (Binary Add I64 left index, s, count)
              )
                <|> ( do
                        (s, index, count) <- shift left
                        Just (Binary Add I64 right index, s, count)
                    )
            _ -> Nothing
        matches = Map.fromList [(v, found) | Instruction [v] operation <- instructions, Just found <- [match operation]]
        removed = Set.fromList [s | (_, s, _) <- Map.elems matches]
        rewrite (Instruction [v] _)
          | Just (operation, _, _) <- Map.lookup v matches = [Instruction [v] operation]
          | Set.member v removed = []
        rewrite instruction = [instruction]
    selectLoads accepts shifts instructions
      | Map.null definitions = (instructions, shifts, [])
      | otherwise = (concatMap rewrite instructions, foldr Map.delete (Map.union (Map.mapMaybe snd matches) shifts) (Set.toList removed), Set.toList removed)
      where
        definitions = Map.fromList [(v, operation) | Instruction [v] operation@PtrAdd {} <- instructions]
        match (Load ty location@Address {addressBase = OperandVar address} alignment)
          | useOnce address,
            Just (PtrAdd base (OperandLiteral (LitInt offset))) <- Map.lookup address definitions =
              Just (address, Load ty location {addressBase = base, addressOffset = addressOffset location + offset} alignment, Nothing, Nothing)
        match (Load ty (Address (OperandVar address) loadOffset 0 [] _) _)
          | useOnce address,
            not (isFloatType ty),
            ty /= I1,
            Just operation <- Map.lookup address definitions,
            count <- case Map.lookup address shifts of
              Just (FusedShift shift) -> shift
              _ -> 0 =
              -- A base that is itself a constant offset from another base
              -- folds into the displacement of the address.
              case operation of
                PtrAdd (OperandVar inner) index
                  | Just (PtrAdd outer (OperandLiteral (LitInt constant))) <- Map.lookup inner definitions,
                    accepts ty count (constant + loadOffset) ->
                      Just (address, PtrAdd outer index, Just (FusedLoad ty count (constant + loadOffset)), if useOnce inner then Just inner else Nothing)
                _
                  | accepts ty count loadOffset ->
                      Just (address, operation, Just (FusedLoad ty count loadOffset), Nothing)
                _ -> Nothing
        match _ = Nothing
        matches = Map.fromList [(v, (operation, fusion)) | Instruction [v] load <- instructions, Just (_, operation, fusion, _) <- [match load]]
        removed = Set.fromList (concat [address : maybeToList inner | Instruction [_] load <- instructions, Just (address, _, _, inner) <- [match load]])
        rewrite (Instruction [v] _)
          | Just (operation, _) <- Map.lookup v matches = [Instruction [v] operation]
          | Set.member v removed = []
        rewrite instruction = [instruction]
    -- The widened value loses its definition and its read. The addition
    -- keeps its result and moves.
    selectCarries instructions
      | Map.null widened = (instructions, Map.empty, [])
      | otherwise = (reverse kept, table, [w | w <- Set.toList dropped, Map.member w widened])
      where
        defined = Set.fromList (concatMap instructionResults instructions)
        widened = Map.fromList [(c, w) | Instruction [w] (Convert ZExt I1 (OperandVar c) I64) <- instructions, useOnce c, useOnce w]
        additions = Map.fromListWith (<>) [(w, [(r, other)]) | Instruction [r] (Binary Add I64 left right) <- instructions, (OperandVar w, other) <- [(left, right), (right, left)]]
        (kept, table, _, dropped) = foldl' step ([], Map.empty, Set.empty, Set.empty) instructions
        step (done, fusions, ready, skipped) instruction@(Instruction results operation) =
          case (results, operation) of
            (_, _) | any (`Set.member` skipped) results -> (done, fusions, ready, skipped)
            ([_, c], Wide op I64 _ _)
              | op `elem` [AddCarry, SubBorrow],
                Just w <- Map.lookup c widened,
                (r, value) : _ <- [candidate | candidate@(r, value@(OperandVar _)) <- Map.findWithDefault [] w additions, not (Set.member r skipped), available (Set.union ready (Set.fromList results)) value] ->
                  ( Instruction [r] (Binary Add I64 value (OperandVar c)) : instruction : done,
                    Map.insert c FusedFlags (Map.insert r (FusedIncrement op) fusions),
                    Set.insert r (foldr Set.insert ready results),
                    Set.insert w (Set.insert r skipped)
                  )
            _ -> (instruction : done, fusions, foldr Set.insert ready results, skipped)
        available ready value =
          case value of
            OperandVar v -> Set.member v ready || not (Set.member v defined)
            OperandLiteral _ -> True

-- | Select a single-use rotate as a logical operand within one block.
-- The allocation input reads the rotate source at its new use position.
-- The side table retains the count for instruction emission.
-- The result names the rotates that the rewrites removed: each had the one
-- read that its operand now has.
selectRotatedOperands :: MonoidMap Var (Sum Int) -> Function -> (Function, Map Var Int, [Var])
selectRotatedOperands uses function = (function {functionBlocks = [block | (block, _, _) <- selected]}, Map.unions [counts | (_, counts, _) <- selected], concat [removed | (_, _, removed) <- selected])
  where
    selected = map selectBlock (functionBlocks function)
    selectBlock block
      | Map.null definitions = (block, Map.empty, [])
      | otherwise = (block {blockInstructions = concatMap rewrite (blockInstructions block)}, counts, Set.toList removed)
      where
        definitions = Map.fromList [(v, operation) | Instruction [v] operation@(Binary rotation _ _ (OperandLiteral (LitInt _))) <- blockInstructions block, rotation == RotL || rotation == RotR]
        matches = Map.fromList [(v, (operation, ty, left, source, rotated, count)) | Instruction [v] (Binary operation ty a b) <- blockInstructions block, operation `elem` [And, Or, Xor], ty `elem` [I32, I64], Just (left, source, rotated, count) <- [match ty a b <|> match ty b a]]
        counts = Map.map (\(_, _, _, _, _, count) -> count) matches
        removed = Set.fromList [rotated | (_, _, _, _, rotated, _) <- Map.elems matches]
        rewrite instruction@(Instruction [v] _) = case Map.lookup v matches of
          Just (operation, ty, left, source, _, _) -> [Instruction [v] (Binary operation ty left source)]
          Nothing | Set.member v removed -> []
          Nothing -> [instruction]
        rewrite instruction = [instruction]
        match ty left (OperandVar rotated) = do
          Binary operation operandTy source (OperandLiteral (LitInt amount)) <- Map.lookup rotated definitions
          if operandTy == ty && operation `elem` [RotL, RotR] && MonoidMap.get rotated uses == 1
            then Just (left, source, rotated, fromInteger ((if operation == RotL then negate amount else amount) `mod` toInteger (typeBits ty)))
            else Nothing
        match _ _ _ = Nothing
