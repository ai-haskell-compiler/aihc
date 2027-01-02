-- | Simplify Boolean switches, rotate expressions, arithmetic widths, and
-- repeated computations before register allocation.
module Aihc.Lir.Simplify
  ( foldConstantMasks,
    simplifyBooleanBranches,
    threadBranches,
    simplifyRotations,
    simplifyWidths,
    simplifyMultiplications,
    eliminateCommonSubexpressions,
    eliminateRedundantBlockParameters,
    sinkLoads,
    delayLoads,
    simplifyFunction,
  )
where

import Aihc.Lir.RegAlloc (operationReads, readCounts, terminatorReads)
import Aihc.Lir.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Control.Applicative ((<|>))
import Control.Monad (foldM, mfilter)
import Data.Bits (popCount)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IntMap.Strict qualified as IntMap
import Data.List (foldl')
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text qualified as T

-- | The Lir passes that run on each function after the lowering, in order.
-- Most passes read the counts of the reads of each value. The counts of
-- a function hold until a pass changes it, so a pass that gives the
-- function back as it is leaves the counts for the next pass.
--
-- 'sameObject' can be false for a function that did not change. The answer
-- depends on the compiler that built this module. Thus it can only save
-- work, and it must not change the result. If it does, the stages of the
-- self-compile give different programs.
simplifyFunction :: Function -> Function
simplifyFunction function0 =
  let function1 = narrowExtendedCompares (eliminateCommonSubexpressions (simplifyMultiplications function0))
      !(!function2, counts2) = eliminateDeadInstructions (readCounts function1) function1
      (threaded, threadedCounts) = step threadDecidedSwitches (function2, counts2)
      -- The lowering can also leave a block that no path reaches. Thus this
      -- step always runs, and not only after a pass that made a new object.
      !reached = dropUnreachedBlocks (branchOnOrders threadedCounts threaded)
      !(!direct, directCounts)
        | sameObject function2 reached = (function2, counts2)
        | otherwise = eliminateDeadInstructions (readCounts reached) reached
      (function3, counts3) = step duplicateInvariantLoads (direct, directCounts)
      (function4, counts4) = if sameObject direct function3 then (direct, directCounts) else eliminateDeadInstructions counts3 function3
      (function5, counts5) = step splitConditionBranches (function4, counts4)
      (function6, counts6) = step simplifyBooleanBranches (function5, counts5)
      (function7, counts7) = step (const simplifyRotations) (function6, counts6)
   in delayLoads (sinkLoads (simplifyWidths counts7 function7))
  where
    -- The counts of the result are the counts in hand when the pass gives
    -- the function back, and are counted again otherwise, when a later
    -- pass reads them.
    step pass (function, counts) =
      let !function' = pass counts function
       in (function', if sameObject function function' then counts else readCounts function')

-- | Move a load to the branch that reads its value.
--
-- A match loads all fields of a constructor, but often only one branch
-- reads them. On the other branches, the load is not necessary, and the
-- value keeps a register or a slot. When only one successor of a block
-- needs the value, and the block is the only predecessor of that successor,
-- the load goes to the start of the successor. It can go further down by the
-- same rule.
--
-- A load does not go past an operation that can write memory or start a
-- collection. The function is in static single assignment form, so the base
-- of the address is defined at the new place.
--
-- A load from a stack allocation stays. The native back ends give a function
-- a frame only in the blocks that call or that use a stack allocation. A read
-- in one more block could give the function a frame for its full body.
sinkLoads :: Function -> Function
sinkLoads function
  | null moves = function
  | otherwise = function {functionBlocks = map rebuild blocks}
  where
    blocks = functionBlocks function
    blockOf = Map.fromList [(blockLabel block, block) | block <- blocks]
    successors = Map.map (Set.toList . Set.fromList . map targetLabel . terminatorTargets . blockTerminator) blockOf
    predecessors = Map.fromListWith (<>) [(to, [from]) | (from, targets) <- Map.toList successors, to <- targets]
    entry = map blockLabel (take 1 blocks)
    -- The number of reads of each value in each block.
    reads0 =
      Map.fromListWith
        (Map.unionWith (+))
        [ (var, Map.singleton (blockLabel block) (1 :: Int))
        | block <- blocks,
          var <- concatMap (operationReads . instructionOperation) (blockInstructions block) <> terminatorReads (blockTerminator block)
        ]
    still = Set.fromList [blockLabel block | block <- blocks, not (any (isBarrier . instructionOperation) (blockInstructions block))]
    -- The later instruction of a block moves first. Then the base of its
    -- address can follow it, when the base is also a load.
    (_, moves) = foldl' visit (reads0, []) [block | block <- reverse blocks, length (Map.findWithDefault [] (blockLabel block) successors) > 1]
    visit state block =
      foldl' (move (blockLabel block)) state (takeWhile (not . isBarrier . instructionOperation) (reverse (blockInstructions block)))
    move from state@(reads', moved) instruction = case instruction of
      Instruction [var] operation
        | Just base <- sinkable operation,
          Just readers <- Map.lookup var reads',
          Map.notMember from readers,
          Just to <- descend readers from ->
            let leave = Map.update (\count -> if count > 1 then Just (count - 1) else Nothing) from
                follow = Map.insertWith (+) to 1 . leave
             in (foldr (Map.adjust follow) reads' base, (var, (to, instruction)) : moved)
      _ -> state
    -- The last block that the load can reach through a branch that needs it.
    descend readers from = go Nothing from
      where
        needed = foldl' reach Set.empty (Map.keys readers)
        reach seen label
          | label == from || Set.member label seen = seen
          | otherwise = foldl' reach (Set.insert label seen) (Map.findWithDefault [] label predecessors)
        go found label = case Map.findWithDefault [] label successors of
          targets
            | [to] <- filter (`Set.member` needed) targets,
              Map.lookup to predecessors == Just [label],
              to `notElem` entry ->
                let found' = if length targets > 1 then Just to else found
                 in if Map.member to readers || Set.notMember to still then found' else go found' to
          _ -> found
    sinkable operation = case operation of
      Load _ address _ -> baseOf address
      LoadInvariant _ address _ -> baseOf address
      _ -> Nothing
    baseOf address = case addressBase address of
      OperandVar var
        | Set.member var stackAddresses -> Nothing
        | otherwise -> Just [var]
      _ -> Just []
    stackAddresses = Set.fromList [var | block <- blocks, Instruction [var] (StackAlloc _ _) <- blockInstructions block]
    movedVars = Set.fromList (map fst moves)
    -- The last moved load comes first, because a later load can read it.
    arrivals = Map.fromListWith (flip (<>)) [(to, [instruction]) | (_, (to, instruction)) <- moves]
    rebuild block =
      block
        { blockInstructions =
            Map.findWithDefault [] (blockLabel block) arrivals
              <> [instruction | instruction <- blockInstructions block, not (any (`Set.member` movedVars) (instructionResults instruction))]
        }

-- | Whether an operation can write memory, order the accesses to memory, or
-- start a collection.
isBarrier :: Operation -> Bool
isBarrier operation = case operation of
  Call _ _ -> True
  CallIndirect {} -> True
  Store {} -> True
  StoreAtomic {} -> True
  LoadAtomic {} -> True
  LoadDependent {} -> True
  CompareSwap {} -> True
  AtomicRmw {} -> True
  Fence _ -> True
  GlobalSet _ _ -> True
  _ -> False

-- | Move each load of a block to the first instruction that reads its value.
--
-- A record update loads all fields of the old record and then stores them in
-- the new record. When all loads come first, each field has its own register
-- at the same time. A target has about 13 registers for values, thus the
-- other fields go to the machine stack and back. With each load directly
-- before its store, the update needs one register.
--
-- A load does not go past an operation that can change its location. The
-- regions show that a heap store does not change a frame, and that a frame
-- store does not change a heap object. A store that initializes a new object
-- has the allocation pointer as its base. It does not change an object that
-- has its address from a different parameter or from memory.
--
-- The pass is for the functions of the lowering. The first parameter of such
-- a function is the allocation pointer. The pass changes only a block with
-- 'crowdedLoads' loads or more, because a block with fewer loads has
-- sufficient registers.
delayLoads :: Function -> Function
delayLoads function
  | functionConvention function == AihcConvention,
    (allocation, _) : parameters <- functionParameters function,
    any crowded (functionBlocks function) =
      function {functionBlocks = map (\block -> if crowded block then delay allocation (old parameters) block else block) (functionBlocks function)}
  | otherwise = function
  where
    crowded block = length (take crowdedLoads (filter (isLoad . instructionOperation) (blockInstructions block))) == crowdedLoads
    isLoad operation = case operation of
      Load {} -> True
      _ -> False
    stackAddresses = Set.fromList [var | block <- functionBlocks function, Instruction [var] (StackAlloc _ _) <- blockInstructions block]
    -- The values that are not addresses in a new object.
    old parameters =
      Set.fromList (map fst parameters <> [var | block <- functionBlocks function, Instruction [var] (Load Ptr _ _) <- blockInstructions block])
    delay allocation olds block =
      let (waiting, done) = foldl' step (Waiting Map.empty IntMap.empty 0, []) (blockInstructions block)
       in block {blockInstructions = reverse (snd (releaseAll waiting done))}
      where
        step (waiting, done) instruction
          | Instruction [var] operation@(Load _ address _) <- instruction,
            movable address =
              -- The base of the address can also wait.
              let (waiting', done') = release (operationReads operation) (waiting, done)
               in (hold var instruction waiting', done')
          | otherwise =
              let operation = instructionOperation instruction
                  (waiting', done') = release (operationReads operation) (waiting, done)
                  (waiting'', done'')
                    | IntMap.null (waitingLoads waiting') || not (isBarrier operation) = (waiting', done')
                    | Store _ _ address _ <- operation = release [var | (var, loaded) <- loadsOf waiting', conflict address loaded] (waiting', done')
                    | otherwise = releaseAll waiting' done'
               in (waiting'', instruction : done'')
        movable address = case addressBase address of
          OperandVar var -> Set.notMember var stackAddresses
          OperandLiteral _ -> True
        loadsOf waiting = [(var, address) | Instruction [var] (Load _ address _) <- IntMap.elems (waitingLoads waiting)]
        conflict stored loaded
          | addressRegion stored == AnyRegion || addressRegion loaded == AnyRegion = True
          | addressRegion stored /= addressRegion loaded = False
          | addressRegion stored == HeapRegion, addressBase stored == OperandVar allocation = not (isOld (addressBase loaded))
          | otherwise = True
        isOld base = case base of
          OperandVar var -> Set.member var olds
          OperandLiteral _ -> True
    hold var instruction (Waiting places loads next) = Waiting (Map.insert var next places) (IntMap.insert next instruction loads) (next + 1)
    release vars state = foldl' releaseOne state vars
    releaseOne (Waiting places loads next, done) var =
      case Map.lookup var places of
        Just place | Just instruction <- IntMap.lookup place loads -> (Waiting (Map.delete var places) (IntMap.delete place loads) next, instruction : done)
        _ -> (Waiting places loads next, done)
    releaseAll (Waiting _ loads next) done = (Waiting Map.empty IntMap.empty next, reverse (IntMap.elems loads) <> done)

-- | The loads that 'delayLoads' did not put in the block again: the number of
-- the load of each value, the loads by number, and the next number.
data Waiting = Waiting
  { _waitingPlaces :: !(Map.Map Var Int),
    waitingLoads :: !(IntMap.IntMap Instruction),
    _waitingNext :: !Int
  }

-- | The number of loads that needs more registers than a target has. With a
-- limit of 8, the string-metrics benchmark ran 1.8% more instructions.
crowdedLoads :: Int
crowdedLoads = 14

-- | Remove the code that a constant of the target switches off. A runtime
-- unit tests a mask that is zero on some targets, such as the pointer tag
-- bits, or a count that is zero. Without this pass, each such target keeps
-- the test and the branch.
--
-- The pass changes only a function that has a mask of zero or of all bits,
-- or a compare of two constants. It gives their values to their readers,
-- makes a jump from a branch on a constant, drops the blocks that nothing
-- reaches, and joins a block with the one block that jumps to it. The
-- function is in SSA form, thus the substitution can cover the whole
-- function.
foldConstantMasks :: Function -> Function
foldConstantMasks function
  | not (any (any (trigger . instructionOperation) . blockInstructions) (functionBlocks function)) = function
  | otherwise = clean (settle function)
  where
    trigger operation = case operation of
      Binary And _ _ _ -> isJust (known operation)
      Compare {} -> isJust (known operation)
      _ -> False
    known operation = case operation of
      Binary And _ _ (OperandLiteral (LitInt 0)) -> Just (OperandLiteral (LitInt 0))
      Binary And I64 value (OperandLiteral (LitInt mask))
        | mask `mod` 2 ^ (64 :: Int) == 2 ^ (64 :: Int) - 1 -> Just value
      Compare Eq ty (OperandLiteral (LitInt left)) (OperandLiteral (LitInt right)) -> Just (boolean (sameLiteral ty left right))
      Compare Ne ty (OperandLiteral (LitInt left)) (OperandLiteral (LitInt right)) -> Just (boolean (not (sameLiteral ty left right)))
      PtrAdd base (OperandLiteral (LitInt 0)) -> Just base
      _ -> Nothing
    -- One word has a signed and an unsigned literal, such as -1 and
    -- 18446744073709551615 for an I64.
    sameLiteral ty left right = (left - right) `mod` (2 ^ typeBits ty) == 0
    boolean value = OperandLiteral (LitInt (if value then 1 else 0))
    settle current
      | Map.null values = current
      | otherwise = settle current {functionBlocks = map (rewrite values) (functionBlocks current)}
      where
        -- A pointer that goes to an integer and back is the same pointer.
        integers = Map.fromList [(result, value) | block <- functionBlocks current, Instruction [result] (PtrToInt value) <- blockInstructions block]
        values =
          Map.fromList
            [ (result, value)
            | block <- functionBlocks current,
              Instruction [result] operation <- blockInstructions block,
              Just value <- [known operation <|> roundTrip integers operation]
            ]
    roundTrip integers operation = case operation of
      PtrFromInt (OperandVar word) -> Map.lookup word integers
      _ -> Nothing
    -- A value can name another folded value, thus the lookup repeats.
    resolve values operand = case operand of
      OperandVar var | Just value <- Map.lookup var values -> resolve values value
      _ -> operand
    rewrite values block =
      block
        { blockInstructions =
            [ instruction {instructionOperation = mapOperation (resolve values) (instructionOperation instruction)}
            | instruction <- blockInstructions block,
              not (any (`Map.member` values) (instructionResults instruction))
            ],
          blockTerminator = jump (mapTerminator (resolve values) id Return (blockTerminator block))
        }
    jump terminator = case terminator of
      Branch (OperandLiteral (LitInt value)) whenTrue whenFalse -> Jump (if value /= 0 then whenTrue else whenFalse)
      _ -> terminator
    clean current =
      let reached = reach (functionBlocks current)
          kept = current {functionBlocks = [block | block <- functionBlocks current, Set.member (blockLabel block) reached]}
          joined = join kept
       in if length (functionBlocks joined) == length (functionBlocks current)
            then fst (eliminateDeadInstructions (readCounts joined) joined)
            else clean joined
    -- A join can give a constant to a branch. Then other blocks have no
    -- entry, thus 'clean' repeats until no block goes away.
    -- Join a block with the one block that jumps to it. The later passes and
    -- the backends see the condition of a branch only in its own block.
    join current =
      case [ (blockLabel block, target, next)
           | block <- functionBlocks current,
             Jump target <- [blockTerminator block],
             targetLabel target /= blockLabel block,
             next <- drop 1 (functionBlocks current),
             blockLabel next == targetLabel target,
             MonoidMap.get (blockLabel next) entries == 1,
             length (blockParameters next) == length (targetArguments target)
           ] of
        [] -> current
        (label, target, next) : _ ->
          let arguments = Map.fromList (zip (map fst (blockParameters next)) (targetArguments target))
              append block
                | blockLabel block == label = block {blockInstructions = blockInstructions block <> blockInstructions next, blockTerminator = blockTerminator next}
                | otherwise = block
           in join current {functionBlocks = [rewrite arguments (append block) | block <- functionBlocks current, blockLabel block /= blockLabel next]}
      where
        entries = foldMap (\target -> MonoidMap.singleton (targetLabel target) (1 :: Sum Int)) (concatMap (terminatorTargets . blockTerminator) (functionBlocks current))
    reach [] = Set.empty
    reach blocks@(entry : _) = go Set.empty [blockLabel entry]
      where
        targets = Map.fromList [(blockLabel block, map targetLabel (terminatorTargets (blockTerminator block))) | block <- blocks]
        go seen [] = seen
        go seen (label : rest)
          | Set.member label seen = go seen rest
          | otherwise = go (Set.insert label seen) (Map.findWithDefault [] label targets <> rest)

-- | Drop each instruction whose results nothing reads and whose operation
-- has no effect. The result has the counts of the reads that stay. A drop
-- can make another instruction dead. Thus the pass takes the reads of a
-- dropped instruction off the counts, and it visits the instructions from
-- the last one to the first one. A value usually comes before its reads in
-- this order of the blocks. If a dead instruction stays, the pass runs
-- again. A load is pure here: the lowering reads a field only from an
-- object it knows. A division and a conversion stay, because they can trap.
eliminateDeadInstructions :: MonoidMap Var (Sum Int) -> Function -> (Function, MonoidMap Var (Sum Int))
eliminateDeadInstructions uses function
  -- Most functions have no dead instruction.
  | not (any (any (removable uses) . blockInstructions) (functionBlocks function)) = (function, uses)
  | otherwise =
      let (uses', blocks) = List.mapAccumR dropDead uses (functionBlocks function)
       in eliminateDeadInstructions uses' function {functionBlocks = blocks}
  where
    unread counts instruction = all (`MonoidMap.nullKey` counts) (instructionResults instruction)
    removable counts instruction = pure' (instructionOperation instruction) && unread counts instruction
    dropDead counts block =
      let (counts', instructions) = foldr visit (counts, []) (blockInstructions block)
       in (counts', block {blockInstructions = instructions})
    visit instruction (counts, kept)
      | removable counts instruction = (List.foldl' release counts (operationReads (instructionOperation instruction)), kept)
      | otherwise = (counts, instruction : kept)
    release counts var = MonoidMap.set var (MonoidMap.get var counts - 1) counts
    pure' operation = case operation of
      Binary op _ _ _ -> op `notElem` [DivS, DivU, RemS, RemU]
      Unary {} -> True
      Wide {} -> True
      Compare {} -> True
      FloatBinary {} -> True
      FloatUnary {} -> True
      FloatMulAdd {} -> True
      Convert op _ _ _ -> op `elem` [SExt, ZExt, Trunc, Bitcast, FpExt, FpTrunc]
      PtrToInt {} -> True
      PtrFromInt {} -> True
      Select {} -> True
      Load {} -> True
      LoadInvariant {} -> True
      PtrAdd {} -> True
      GlobalGet {} -> True
      _ -> False

-- | Compare a zero-extended value with a constant at the narrow width when
-- the constant fits it. A signed compare of such a value with a constant
-- that is not negative is the unsigned compare. The extension can then die,
-- and the backend can compare the narrow value where it was loaded.
narrowExtendedCompares :: Function -> Function
narrowExtendedCompares function
  | Map.null extensions = function
  | otherwise = function {functionBlocks = map narrowBlock (functionBlocks function)}
  where
    extensions =
      Map.fromList
        [ (wide, (narrowTy, narrow))
        | block <- functionBlocks function,
          Instruction [wide] (Convert ZExt narrowTy narrow _) <- blockInstructions block,
          narrowTy `elem` [I8, I16, I32]
        ]
    narrowBlock block = block {blockInstructions = map narrowInstruction (blockInstructions block)}
    narrowInstruction instruction =
      case instructionOperation instruction of
        Compare op _ (OperandVar wide) (OperandLiteral (LitInt constant))
          | Just (narrowTy, narrow) <- Map.lookup wide extensions,
            Just op' <- narrowed op narrowTy constant ->
              instruction {instructionOperation = Compare op' narrowTy narrow (OperandLiteral (LitInt constant))}
        Compare op _ (OperandLiteral (LitInt constant)) (OperandVar wide)
          | Just (narrowTy, narrow) <- Map.lookup wide extensions,
            Just op' <- narrowed op narrowTy constant ->
              instruction {instructionOperation = Compare op' narrowTy (OperandLiteral (LitInt constant)) narrow}
        _ -> instruction
    narrowed op narrowTy constant
      | constant < 0 || constant >= 2 ^ typeBits narrowTy = Nothing
      | otherwise = case op of
          LtS -> Just LtU
          LeS -> Just LeU
          GtS -> Just GtU
          GeS -> Just GeU
          _ | op `elem` [Eq, Ne, LtU, LeU, GtU, GeU] -> Just op
          _ -> Nothing

-- | Give each compare its own copy of an invariant load when every reader of
-- the load is a compare with a constant. Invariant memory does not change,
-- so the copy reads the same value, and the base of the address dominates
-- each compare because the load does. A backend can then compare each copy
-- in memory. The original load dies.
duplicateInvariantLoads :: MonoidMap Var (Sum Int) -> Function -> Function
duplicateInvariantLoads uses function
  | Map.null candidates = function
  | otherwise = function {functionBlocks = snd (List.mapAccumL copyBlock (0 :: Int) (functionBlocks function))}
  where
    definitions =
      Map.fromList
        [ (var, operation)
        | block <- functionBlocks function,
          Instruction [var] operation@(LoadInvariant ty _ _) <- blockInstructions block,
          ty `elem` [I8, I16, I32, I64, Ptr, Code]
        ]
    compareReads =
      Occurrences.count
        [ var
        | block <- functionBlocks function,
          Instruction _ (Compare _ _ left right) <- blockInstructions block,
          (OperandVar var, OperandLiteral _) <- [(left, right), (right, left)]
        ]
    candidates =
      Map.filterWithKey (\var _ -> MonoidMap.get var uses > 1 && MonoidMap.get var compareReads == MonoidMap.get var uses) definitions
    names = Set.fromList (map (unVar . fst) (functionParameters function) <> [unVar name | block <- functionBlocks function, name <- map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block)])
    fresh count (Var base) =
      let candidate n = base <> "$load" <> T.show n
          search n
            | Set.member (candidate n) names = search (n + 1)
            | otherwise = (n + 1, Var (candidate n))
       in search count
    copyBlock count block =
      let (count', instructions) = List.mapAccumL copyInstruction count (blockInstructions block)
       in (count', block {blockInstructions = concat instructions})
    copyInstruction count instruction =
      case instructionOperation instruction of
        Compare op ty left right
          | Just (var, load, side) <- loaded left right ->
              let (count', copy) = fresh count var
                  operation = if side then Compare op ty (OperandVar copy) right else Compare op ty left (OperandVar copy)
               in (count', [Instruction [copy] load, instruction {instructionOperation = operation}])
        _ -> (count, [instruction])
    loaded left right =
      case (left, right) of
        (OperandVar var, OperandLiteral _) | Just load <- Map.lookup var candidates -> Just (var, load, True)
        (OperandLiteral _, OperandVar var) | Just load <- Map.lookup var candidates -> Just (var, load, False)
        _ -> Nothing

-- | Split a branch on the conjunction or the disjunction of two Booleans
-- into two branches. A target computes each Boolean with a compare and a
-- set instruction, and the branch then tests their combination. Two
-- branches test the two compares directly. The second Boolean goes to a new
-- block: its compare moves there when only the conjunction reads it, and
-- so does a load that only that compare reads, when nothing after the load
-- in the block writes memory. The compare of the first Boolean moves to the
-- end of the block. Thus each compare is next to its branch.
splitConditionBranches :: MonoidMap Var (Sum Int) -> Function -> Function
splitConditionBranches uses function
  | not (any splittable (functionBlocks function)) = function
  | otherwise = function {functionBlocks = concatMap (split (0 :: Int)) (functionBlocks function)}
  where
    useOnce var = MonoidMap.get var uses == 1
    labels = Set.fromList (map blockLabel (functionBlocks function))
    splittable block = case combination block of
      Just _ -> True
      Nothing -> False
    combination block =
      case blockTerminator block of
        Branch (OperandVar condition) whenTrue whenFalse
          | Instruction [joined] (Binary op I1 (OperandVar first) (OperandVar second)) : before <- reverse (blockInstructions block),
            joined == condition,
            op `elem` [And, Or],
            useOnce joined,
            first /= second ->
              Just (op, first, second, before, whenTrue, whenFalse)
        _ -> Nothing
    split count block =
      case combination block of
        Nothing -> [block]
        Just (op, first, second, before, whenTrue, whenFalse) ->
          let label = freshLabel count (blockLabel block)
              -- The instructions are in reverse order.
              (secondCode, rest) = takeDefinition second (reverse before)
              (firstCode, kept) = takeDefinition first rest
              next = Target label []
              (onTrue, onFalse) = if op == And then (next, whenFalse) else (whenTrue, next)
              head' = block {blockInstructions = kept <> firstCode, blockTerminator = Branch (OperandVar first) onTrue onFalse}
              tail' =
                Block
                  { blockLabel = label,
                    blockParameters = [],
                    blockInstructions = secondCode,
                    blockTerminator = Branch (OperandVar second) whenTrue whenFalse,
                    blockCold = blockCold block
                  }
           in head' : split (count + 1) tail'
    freshLabel count (Label base) =
      let candidate n = Label (base <> "$next" <> T.show n)
          search n
            | Set.member (candidate n) labels = search (n + 1)
            | otherwise = candidate n
       in search count
    -- The compare that defines a Boolean, with the load that only it reads,
    -- out of the instructions in program order. A definition that is not a
    -- compare of one use stays where it is.
    takeDefinition var instructions =
      case break (defines var) instructions of
        (earlier, definition@(Instruction _ (Compare _ _ left right)) : later)
          | useOnce var ->
              let (loads, earlier') = takeLoads [left, right] earlier later
               in (loads <> [definition], earlier' <> later)
        _ -> ([], instructions)
    -- A load moves past each instruction after it, so none of them may
    -- write memory.
    takeLoads operands instructions after =
      case [var | OperandVar var <- operands, useOnce var] of
        [] -> ([], instructions)
        candidates ->
          case break (\instruction -> any (`defines` instruction) candidates) instructions of
            (earlier, load@(Instruction _ operation) : later)
              | isLoad operation,
                not (any writes (later <> after)) ->
                  ([load], earlier <> later)
            _ -> ([], instructions)
    defines var instruction = instructionResults instruction == [var]
    isLoad operation = case operation of
      Load {} -> True
      LoadInvariant {} -> True
      _ -> False
    writes instruction = case instructionOperation instruction of
      Store {} -> True
      StoreAtomic {} -> True
      CompareSwap {} -> True
      AtomicRmw {} -> True
      Fence {} -> True
      GlobalSet {} -> True
      Call {} -> True
      CallIndirect {} -> True
      _ -> False

-- | Send a jump that decides the switch of its destination straight to the
-- destination of the switch. The block of the switch holds only a few
-- compares of its parameters, and nothing after it reads their results. The
-- jump gives a constant for each parameter that the block reads. The inline
-- comparison of two byte arrays gives this shape: each of its ends knows the
-- order, and the code after it tests the order again.
--
-- A jump can also give a choice between two constants. When each of them
-- decides the switch, the jump becomes a branch on the condition of the
-- choice.
--
-- The pass looks at each jump one time, and it does not look at the new
-- jump again. Thus it ends, also when the block is the head of a loop. The
-- block has no effect, no call, and no collection. Thus a jump past it
-- leaves out only the compares.
threadDecidedSwitches :: MonoidMap Var (Sum Int) -> Function -> Function
threadDecidedSwitches uses function
  | Map.null deciders = function
  | not (any (isJust . threadBlock) blocks) = function
  | otherwise = function {functionBlocks = map (\block -> fromMaybe block (threadBlock block)) blocks}
  where
    blocks = functionBlocks function
    deciders = Map.fromList [(blockLabel block, block) | block <- drop 1 blocks, decides block]
    decides block =
      case blockTerminator block of
        Switch I64 (OperandVar _) _ (Just _) ->
          not (blockCold block)
            && not (null (blockParameters block))
            && all (foldable . instructionOperation) (blockInstructions block)
            && all local (map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block))
          where
            local var = MonoidMap.get var uses == MonoidMap.get var reads'
            reads' = readCounts function {functionBlocks = [block]}
        _ -> False
    foldable operation = case operation of
      Compare op I64 _ _ -> op `elem` [Eq, Ne, LtS, GtS]
      Convert ZExt I1 _ I64 -> True
      Binary Sub I64 _ _ -> True
      _ -> False
    threadBlock block =
      case blockTerminator block of
        Jump target
          | Just chosen <- thread target -> Just block {blockTerminator = Jump chosen}
          | Instruction [choice] (Select _ condition whenTrue whenFalse) : before <- reverse (blockInstructions block),
            MonoidMap.get choice uses == 1,
            Just chosenTrue <- thread (give choice whenTrue target),
            Just chosenFalse <- thread (give choice whenFalse target) ->
              Just block {blockInstructions = reverse before, blockTerminator = Branch condition chosenTrue chosenFalse}
        Branch condition whenTrue whenFalse
          | isJust (thread whenTrue) || isJust (thread whenFalse) ->
              Just block {blockTerminator = Branch condition (fromMaybe whenTrue (thread whenTrue)) (fromMaybe whenFalse (thread whenFalse))}
        _ -> Nothing
    give var value target = target {targetArguments = [if argument == OperandVar var then value else argument | argument <- targetArguments target]}
    thread target = do
      block <- Map.lookup (targetLabel target) deciders
      let arguments = Map.fromList (zip (map fst (blockParameters block)) (targetArguments target))
      known <- foldM evaluate arguments (blockInstructions block)
      case blockTerminator block of
        Switch _ scrutinee cases (Just fallback) -> do
          value <- constant known scrutinee
          chosen <- decide value cases fallback
          Just chosen {targetArguments = map (resolve known) (targetArguments chosen)}
        _ -> Nothing
    evaluate known instruction =
      case instruction of
        Instruction [result] operation -> do
          value <- case operation of
            Compare op _ left right -> compareConstants op <$> constant known left <*> constant known right
            -- A true Boolean can also have the spelling -1.
            Convert _ _ operand _ -> mfilter (`elem` [0, 1]) (constant known operand)
            Binary _ _ left right -> (-) <$> constant known left <*> constant known right
            _ -> Nothing
          Just (Map.insert result (OperandLiteral (LitInt value)) known)
        _ -> Nothing
    compareConstants op left right = case op of
      Eq -> toInteger (fromEnum (left == right))
      Ne -> toInteger (fromEnum (left /= right))
      LtS -> toInteger (fromEnum (left < right))
      _ -> toInteger (fromEnum (left > right))
    resolve known operand = case operand of
      OperandVar var -> Map.findWithDefault operand var known
      OperandLiteral _ -> operand
    -- Only a value that is the same as a signed and as an unsigned word, or
    -- a small negative one, thus its spelling is its value.
    constant known operand = case resolve known operand of
      OperandLiteral (LitInt value) | value >= -(2 ^ (31 :: Int)), value < 2 ^ (31 :: Int) -> Just value
      _ -> Nothing

-- | Drop each block that no path from the entry reaches. A pass that changes
-- the destination of a jump can leave such a block. It costs code.
dropUnreachedBlocks :: Function -> Function
dropUnreachedBlocks function
  | all isReached blocks = function
  | otherwise = function {functionBlocks = filter isReached blocks}
  where
    blocks = functionBlocks function
    isReached block = Set.member (blockLabel block) reached
    destinations = Map.fromList [(blockLabel block, map targetLabel (terminatorTargets (blockTerminator block))) | block <- blocks]
    reached = visit Set.empty (map blockLabel (take 1 blocks))
    visit seen labels = case labels of
      [] -> seen
      label : rest
        | Set.member label seen -> visit seen rest
        | otherwise -> visit (Set.insert label seen) (Map.findWithDefault [] label destinations <> rest)

-- | The destination of a switch for a value. A case on a symbol, or on a
-- value with more than one spelling, gives no answer.
decide :: Integer -> [SwitchCase] -> Target -> Maybe Target
decide value cases fallback = do
  targets <- traverse literalCase cases
  Just (fromMaybe fallback (lookup value targets))
  where
    literalCase switchCase = case switchCase of
      SwitchCase literal target | literal >= -(2 ^ (31 :: Int)), literal < 2 ^ (31 :: Int) -> Just (literal, target)
      _ -> Nothing

-- | Make branches from a switch on the order of two values. The order is
-- minus one, zero, or one, as the difference of two Booleans. The branches
-- test the two values directly, so the order itself is not necessary.
--
-- The two compares have the same integer or pointer type, the same
-- signedness, and the same operands in the same sequence. A compare of
-- floating values stays as it is, because a NaN is not less, equal, or
-- greater.
--
-- The test for less comes first and the test for greater comes second. Equal
-- comes last, because a search in a tree finds it at most one time. When less
-- and greater have the same destination, one test for equal is sufficient.
branchOnOrders :: MonoidMap Var (Sum Int) -> Function -> Function
branchOnOrders uses function
  | all (isNothing . order) blocks = function
  | otherwise = function {functionBlocks = concatMap expand blocks}
  where
    blocks = functionBlocks function
    labels = Set.fromList (map blockLabel blocks)
    useOnce var = MonoidMap.get var uses == 1
    order block =
      case blockTerminator block of
        Switch I64 (OperandVar scrutinee) cases (Just fallback)
          | Instruction [difference] (Binary Sub I64 (OperandVar greaterWord) (OperandVar lessWord)) : before <- reverse (blockInstructions block),
            difference == scrutinee,
            useOnce difference,
            Just (Convert ZExt I1 (OperandVar greater) I64, before1) <- takeDefinition greaterWord before,
            Just (Convert ZExt I1 (OperandVar less) I64, before2) <- takeDefinition lessWord before1,
            Just (Compare greaterOp ty left right, before3) <- takeDefinition greater before2,
            Just (Compare lessOp ty' left' right', before4) <- takeDefinition less before3,
            (lessOp, greaterOp) `elem` [(LtS, GtS), (LtU, GtU)],
            (ty, left, right) == (ty', left', right'),
            Just [whenLess, whenEqual, whenGreater] <- traverse (\value -> decide value cases fallback) [-1, 0, 1] ->
              Just (reverse before4, \op -> Compare op ty left right, (less, lessOp), (greater, greaterOp), (whenLess, whenEqual, whenGreater))
        _ -> Nothing
    -- The one definition of a value that has one read, and the other
    -- instructions.
    takeDefinition var instructions
      | useOnce var =
          case break ((== [var]) . instructionResults) instructions of
            (later, Instruction _ operation : earlier) -> Just (operation, later <> earlier)
            _ -> Nothing
      | otherwise = Nothing
    -- The two Booleans of the order give their names to the new ones.
    expand block =
      case order block of
        Nothing -> [block]
        Just (code, test, (less, lessOp), (greater, greaterOp), (whenLess, whenEqual, whenGreater))
          | whenLess == whenGreater -> [branch Eq whenEqual whenLess]
          | whenEqual == whenGreater -> [branch lessOp whenLess whenEqual]
          | whenLess == whenEqual -> [branch greaterOp whenGreater whenLess]
          | otherwise ->
              [ branch lessOp whenLess (Target next []),
                Block
                  { blockLabel = next,
                    blockParameters = [],
                    blockInstructions = [Instruction [greater] (test greaterOp)],
                    blockTerminator = Branch (OperandVar greater) whenGreater whenEqual,
                    blockCold = blockCold block
                  }
              ]
          where
            next = freshLabel (blockLabel block)
            branch op whenTrue whenFalse =
              block
                { blockInstructions = code <> [Instruction [less] (test op)],
                  blockTerminator = Branch (OperandVar less) whenTrue whenFalse
                }
    freshLabel (Label base) = search (0 :: Int)
      where
        search n
          | Set.member candidate labels = search (n + 1)
          | otherwise = candidate
          where
            candidate = Label (base <> "$order" <> T.show n)

-- | A zero extension from i1 can only produce zero or one.
-- Keep the extension if another instruction or an edge argument reads it.
-- Keep switches without both destinations, because their other path traps.
simplifyBooleanBranches :: MonoidMap Var (Sum Int) -> Function -> Function
simplifyBooleanBranches uses function
  | all isNothing simplified = function
  | otherwise = function {functionBlocks = zipWith fromMaybe (functionBlocks function) simplified}
  where
    simplified = map simplifyBlock (functionBlocks function)
    simplifyBlock block =
      case blockTerminator block of
        Switch ty (OperandVar scrutinee) cases fallback
          | Instruction [wide] (Convert ZExt I1 condition wideType) : before <- reverse (blockInstructions block),
            wide == scrutinee,
            wideType == ty,
            Just targets <- traverse literalCase cases,
            Just whenTrue <- lookup 1 targets <|> fallback,
            Just whenFalse <- lookup 0 targets <|> fallback ->
              Just
                block
                  { blockInstructions =
                      if MonoidMap.get wide uses == 1
                        then reverse before
                        else blockInstructions block,
                    blockTerminator = Branch condition whenTrue whenFalse
                  }
        _ -> Nothing
    literalCase (SwitchCase value target) = Just (value, target)
    literalCase (SwitchCaseConstant _ _) = Nothing

-- | Send a jump past a block that only tests what the jump gives to it. An
-- inline function that returns a Boolean gives this shape: its returns jump
-- to the block after the call, which branches on the result.
--
-- * A jump that gives a constant goes straight to the destination of the
--   branch.
-- * Any other jump becomes a copy of the branch. The compare that makes the
--   Boolean is then next to its branch, and a target uses the flags of the
--   compare. With the jump, the target stores the Boolean in a register and
--   tests it again.
-- * A jump or a branch to a block that only jumps goes to the destination of
--   that block.
--
-- The block can also have one compare of its parameters. Nothing after the
-- block reads its parameters or the result of the compare, thus a path past
-- the block leaves no read without a definition. The block keeps its other
-- predecessors, and goes when it has none.
threadBranches :: Function -> Function
threadBranches function
  | Map.null deciders && Map.null forwarders = function
  | otherwise = dropUnreachedBlocks function {functionBlocks = map threadBlock blocks}
  where
    blocks = functionBlocks function
    uses = readCounts function
    deciders = Map.fromList [(blockLabel block, decider) | block <- drop 1 blocks, Just decider <- [asDecider block]]
    asDecider block =
      case blockTerminator block of
        Branch (OperandVar condition) whenTrue whenFalse
          | instructions <- blockInstructions block,
            all (isCompare . instructionOperation) instructions,
            length instructions <= 1,
            condition `elem` map fst (blockParameters block) <> concatMap instructionResults instructions,
            isLocal block ->
              Just (map fst (blockParameters block), instructions, condition, whenTrue, whenFalse)
        _ -> Nothing
    forwarders =
      Map.fromList
        [ (blockLabel block, (map fst (blockParameters block), target))
        | block <- drop 1 blocks,
          null (blockInstructions block),
          not (blockCold block),
          Jump target <- [blockTerminator block],
          isLocal block
        ]
    isCompare operation = case operation of
      Compare {} -> True
      _ -> False
    -- Whether only the block itself reads the values that it defines.
    isLocal block = all local (map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block))
      where
        local var = MonoidMap.get var uses == MonoidMap.get var inside
        inside = readCounts function {functionBlocks = [block]}
    threadBlock block =
      case blockTerminator block of
        Jump target
          | Just (parameters, instructions, condition, whenTrue, whenFalse) <- Map.lookup (targetLabel threaded) deciders,
            targetLabel threaded /= blockLabel block,
            length (targetArguments threaded) == length parameters ->
              let results = concatMap instructionResults instructions
                  renamed = Map.fromList [(var, OperandVar (freshVar (blockLabel block) var)) | var <- results]
                  substitution = renamed <> Map.fromList (zip parameters (targetArguments threaded))
                  copied instruction =
                    Instruction
                      { instructionResults = map (freshVar (blockLabel block)) (instructionResults instruction),
                        instructionOperation = mapOperation (substitute substitution) (instructionOperation instruction)
                      }
               in block
                    { blockInstructions = blockInstructions block <> map copied instructions,
                      blockTerminator = Branch (substitute substitution (OperandVar condition)) (thread (redirect substitution whenTrue)) (thread (redirect substitution whenFalse))
                    }
          | otherwise -> block {blockTerminator = Jump threaded}
          where
            threaded = thread target
        Branch condition whenTrue whenFalse -> block {blockTerminator = Branch condition (thread whenTrue) (thread whenFalse)}
        Switch ty scrutinee cases fallback ->
          block {blockTerminator = Switch ty scrutinee [switchCase {switchCaseTarget = thread (switchCaseTarget switchCase)} | switchCase <- cases] (fmap thread fallback)}
        _ -> block
    thread = follow (4 :: Int)
    -- The blocks that only jump can make a cycle, so the walk has a limit.
    follow fuel target
      | fuel <= 0 = target
      | Just (parameters, next) <- Map.lookup (targetLabel target) forwarders,
        length (targetArguments target) == length parameters =
          follow (fuel - 1) (redirect (Map.fromList (zip parameters (targetArguments target))) next)
      | Just (parameters, [], condition, whenTrue, whenFalse) <- Map.lookup (targetLabel target) deciders,
        length (targetArguments target) == length parameters,
        substitution <- Map.fromList (zip parameters (targetArguments target)),
        Just (OperandLiteral (LitInt value)) <- Map.lookup condition substitution =
          follow (fuel - 1) (redirect substitution (if value /= 0 then whenTrue else whenFalse))
      | otherwise = target
    redirect substitution target = target {targetArguments = map (substitute substitution) (targetArguments target)}
    substitute substitution operand = case operand of
      OperandVar var -> Map.findWithDefault operand var substitution
      OperandLiteral _ -> operand
    -- The copy in a block has the label of that block in its name.
    freshVar label var = unused (Var (unVar var <> "$" <> unLabel label))
    unused var
      | Set.member var occupied = unused (Var (unVar var <> "_"))
      | otherwise = var
    occupied = Set.fromList (map fst (functionParameters function) <> concat [map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block) | block <- blocks])

-- | Replace complementary constant shifts with a rotate before register allocation.
-- A wide expression can use a narrow rotate only when its source has zero high bits.
simplifyRotations :: Function -> Function
simplifyRotations function
  -- Each match starts at an or. Most functions have none.
  | not (any (any isOr . blockInstructions) (functionBlocks function)) = function
  -- No match: every block is as it was, and no instruction is a candidate.
  | Set.null candidates = function
  | otherwise = rewritten {functionBlocks = map clean (functionBlocks rewritten)}
  where
    isOr instruction = case instructionOperation instruction of
      Binary Or _ _ _ -> True
      _ -> False
    selected = map simplify (functionBlocks function)
    rewritten = function {functionBlocks = map fst selected}
    candidates = Set.unions (map snd selected)
    uses = readCounts rewritten
    occupied = Set.fromList (map fst (functionParameters function) <> concat [map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block) | block <- functionBlocks function])
    fresh result = unused (Var (unVar result <> "_rotate"))
    unused v
      | Set.member v occupied = unused (Var (unVar v <> "_"))
      | otherwise = v
    clean block = block {blockInstructions = fst (foldr remove ([], uses) (blockInstructions block))}
    remove instruction@(Instruction [v] operation) (rest, counts)
      | Set.member v candidates,
        MonoidMap.nullKey v counts =
          (rest, counts `MonoidMap.minus` Occurrences.count (operationReads operation))
      | otherwise = (instruction : rest, counts)
    remove instruction (rest, counts) = (instruction : rest, counts)
    simplify block = (block {blockInstructions = concatMap rewrite (blockInstructions block)}, removed)
      where
        definitions = Map.fromList [(v, op) | Instruction [v] op <- blockInstructions block]
        matches = Map.fromList [(v, result) | Instruction [v] (Binary Or ty a b) <- blockInstructions block, Just result <- [match ty a b <|> match ty b a <|> wideMatch ty a b <|> wideMatch ty b a]]
        removed = Set.fromList [v | (_, _, _, _, obsolete) <- Map.elems matches, v <- obsolete]
        rewrite instruction@(Instruction [v] _) = case Map.lookup v matches of
          Just (ty, source, count, Nothing, _) -> [Instruction [v] (Binary RotR ty source (OperandLiteral (LitInt count)))]
          Just (ty, source, count, Just wide, _) ->
            let result = fresh v
             in [Instruction [result] (Binary RotR ty source (OperandLiteral (LitInt count))), Instruction [v] (Convert ZExt ty (OperandVar result) wide)]
          Nothing -> [instruction]
        rewrite instruction = [instruction]
        match ty (OperandVar l) (OperandVar r) = do
          Binary ShrU lt x (OperandLiteral (LitInt right)) <- Map.lookup l definitions
          Binary Shl rt y (OperandLiteral (LitInt left)) <- Map.lookup r definitions
          let width = toInteger (typeBits ty)
              count = right `mod` width
          if lt == ty && rt == ty && x == y && (left + right) `mod` width == 0
            then Just (ty, x, count, Nothing, [l, r])
            else Nothing
        match _ _ _ = Nothing
        wideMatch wide (OperandVar l) (OperandVar r) = do
          Convert ZExt ty (OperandVar narrow) wide' <- Map.lookup l definitions
          Convert Trunc wide'' (OperandVar shifted) ty' <- Map.lookup narrow definitions
          Binary Shl shiftTy x@(OperandVar source) (OperandLiteral (LitInt left)) <- Map.lookup shifted definitions
          Binary ShrU rightTy y (OperandLiteral (LitInt right)) <- Map.lookup r definitions
          Convert ZExt sourceTy value sourceWide <- Map.lookup source definitions
          let width = toInteger (typeBits ty)
              wideWidth = toInteger (typeBits wide)
              leftCount = left `mod` wideWidth
              rightCount = right `mod` wideWidth
          if wide == wide' && wide == wide'' && wide == shiftTy && wide == rightTy && wide == sourceWide && ty == ty' && ty == sourceTy && x == y && leftCount > 0 && rightCount > 0 && leftCount + rightCount == width
            then Just (ty, value, rightCount, Just wide, [l, narrow, shifted, r, source])
            else Nothing
        wideMatch _ _ _ = Nothing

-- | Use 32-bit arithmetic when a truncation discards the high bits.
-- Only modular operations permit this transformation. Division and shifts do not.
-- Keep wide operations with other users to avoid duplicate arithmetic.
-- Do not replace one result truncation with two operand truncations.
--
-- The definition table holds only the instructions that a rewrite reads: a
-- modular wide operation and a zero extension from 32 bits. When no block
-- changes, the reads of the rewritten function are the reads of the input.
simplifyWidths :: MonoidMap Var (Sum Int) -> Function -> Function
simplifyWidths uses function
  -- Each rewrite starts at a truncation to 32 bits, at an operand with a zero
  -- extension from 32 bits, or at two literals. Most functions have none.
  | not (any (any starts . blockInstructions) (functionBlocks function)),
    not (any (any dead . blockInstructions) (functionBlocks function)) =
      function
  -- No block changes and no candidate is dead: the function is as it was.
  | not changed && not (any (`MonoidMap.nullKey` remaining) (Set.toList candidates)) = function
  | otherwise = rewritten {functionBlocks = map clean (functionBlocks rewritten)}
  where
    starts instruction = case instructionOperation instruction of
      Convert Trunc I64 _ I32 -> True
      Convert ZExt I32 _ I64 -> True
      Binary _ I64 (OperandLiteral _) (OperandLiteral _) -> True
      _ -> False
    dead instruction = case instruction of
      Instruction [v] operation -> removable operation && MonoidMap.nullKey v uses
      _ -> False
    occupied = Set.fromList (map fst (functionParameters function) <> concat [map fst (blockParameters block) <> concatMap instructionResults (blockInstructions block) | block <- functionBlocks function])
    (blocks, changed) = mapAccumLBlocks occupied (functionBlocks function)
    rewritten = function {functionBlocks = blocks}
    candidates = Set.fromList [v | block <- functionBlocks function, Instruction [v] op <- blockInstructions block, removable op]
    remaining = if changed then readCounts rewritten else uses
    clean block = block {blockInstructions = fst (foldr remove ([], remaining) (blockInstructions block))}
    remove (Instruction [v] operation) (rest, counts)
      | Set.member v candidates,
        MonoidMap.nullKey v counts =
          (rest, counts `MonoidMap.minus` Occurrences.count (operationReads operation))
    remove instruction (rest, counts) = (instruction : rest, counts)
    modular op = op `elem` [Add, Sub, Mul, And, Or, Xor]
    removable (Binary op I64 _ _) = modular op
    removable (Convert op _ _ _) = op `elem` [Trunc, ZExt]
    removable _ = False
    mapAccumLBlocks _ [] = ([], False)
    mapAccumLBlocks names (block : rest) =
      let definitions = foldl' define Map.empty (blockInstructions block)
          (instructions, _, names', blockChanged) = foldl' rewrite ([], definitions, names, False) (blockInstructions block)
          (blocks', restChanged) = mapAccumLBlocks names' rest
       in (block {blockInstructions = reverse instructions} : blocks', blockChanged || restChanged)
    define defs (Instruction [result] op)
      | tabled op = Map.insert result op defs
    define defs _ = defs
    tabled op =
      case op of
        Binary binary I64 _ _ -> modular binary
        Convert ZExt I32 _ I64 -> True
        _ -> False
    rewrite (before, definitions, names, seen) instruction@(Instruction [v] operation) =
      case operation of
        Convert Trunc I64 (OperandVar wide) I32
          | Just (Binary op I64 a b) <- Map.lookup wide definitions,
            modular op,
            MonoidMap.get wide uses == 1,
            cheapOperand definitions a || cheapOperand definitions b ->
              let (leftCode, left, names') = narrowOperand definitions names v "_left" a
                  (rightCode, right, names'') = narrowOperand definitions names' v "_right" b
               in append (leftCode <> rightCode <> [Instruction [v] (Binary op I32 left right)]) names'' True
        Binary op I64 a b
          | op `elem` [And, Or, Xor],
            Just left <- narrowValue definitions a,
            Just right <- narrowValue definitions b ->
              let (result, names') = fresh names v "_word"
               in append [Instruction [result] (Binary op I32 left right), Instruction [v] (Convert ZExt I32 (OperandVar result) I64)] names' True
        _ -> append [instruction] names seen
      where
        append code names' seen' = (reverse code <> before, foldl' define definitions code, names', seen')
    rewrite (before, definitions, names, seen) instruction = (instruction : before, definitions, names, seen)
    narrowValue definitions (OperandVar v)
      | Just (Convert ZExt I32 source I64) <- Map.lookup v definitions = Just source
    narrowValue _ operand@(OperandLiteral (LitInt value))
      | value >= 0 && value < 2 ^ (32 :: Int) = Just operand
    narrowValue _ _ = Nothing
    cheapOperand _ (OperandLiteral (LitInt _)) = True
    cheapOperand definitions operand = isJust (narrowValue definitions operand)
    narrowOperand definitions names _ _ operand
      | Just value <- narrowValue definitions operand = ([], value, names)
    narrowOperand _ names _ _ (OperandLiteral (LitInt value)) = ([], OperandLiteral (LitInt (value `mod` 2 ^ (32 :: Int))), names)
    narrowOperand _ names v suffix operand =
      let (result, names') = fresh names v suffix
       in ([Instruction [result] (Convert Trunc I64 operand I32)], OperandVar result, names')
    fresh names v suffix =
      let result = unused (Var (unVar v <> "_width" <> suffix))
          unused candidate
            | Set.member candidate names = unused (Var (unVar candidate <> "_"))
            | otherwise = candidate
       in (result, Set.insert result names)

-- | Replace a multiplication by a power of two with a left shift. Both give
-- the same result modulo the width of the type. Replace an unsigned division
-- by a power of two with a right shift, and the unsigned remainder with a
-- mask. A division instruction is much slower than a shift, and a divisor
-- that is not zero cannot trap.
simplifyMultiplications :: Function -> Function
simplifyMultiplications function
  | not (any (any candidate . blockInstructions) (functionBlocks function)) = function
  | otherwise = function {functionBlocks = map simplifyBlock (functionBlocks function)}
  where
    -- Most functions have no such operation.
    candidate instruction = case instructionOperation instruction of
      Binary op _ _ _ -> op `elem` [Mul, DivU, RemU]
      _ -> False
    simplifyBlock block = block {blockInstructions = map simplify (blockInstructions block)}
    simplify instruction@(Instruction results operation) =
      case operation of
        Binary Mul ty value (OperandLiteral (LitInt factor))
          | Just count <- power ty factor -> Instruction results (Binary Shl ty value (OperandLiteral (LitInt count)))
        Binary Mul ty (OperandLiteral (LitInt factor)) value
          | Just count <- power ty factor -> Instruction results (Binary Shl ty value (OperandLiteral (LitInt count)))
        Binary DivU ty value (OperandLiteral (LitInt divisor))
          | Just count <- power ty divisor -> Instruction results (Binary ShrU ty value (OperandLiteral (LitInt count)))
        Binary RemU ty value (OperandLiteral (LitInt divisor))
          | Just _ <- power ty divisor -> Instruction results (Binary And ty value (OperandLiteral (LitInt (divisor - 1))))
        _ -> instruction
    power ty factor
      | factor > 1,
        factor < 2 ^ typeBits ty,
        popCount factor == 1 =
          Just (toInteger (length (takeWhile (< factor) (iterate (* 2) 1))))
      | otherwise = Nothing

-- | Use the value of an earlier instruction of the same block in place of a
-- later instruction that computes the same value.
--
-- A pure operation gives the same value for the same operands. A load gives
-- the value of an earlier load of the same location when no instruction
-- between the two can write that location. A store can write only its own
-- region, and a store with no region can write any region. A call, a fence,
-- and an atomic access can write any location, or order the later loads
-- after an access of another thread.
--
-- The earlier instruction is in the same block as the later one and comes
-- before it, thus it dominates each use of the later value. Thus the
-- substitution can cover the whole function.
eliminateCommonSubexpressions :: Function -> Function
eliminateCommonSubexpressions function
  | Map.null replacements = function
  | otherwise = function {functionBlocks = map substitute blocks}
  where
    (blocks, replacements) = foldr visit ([], Map.empty) (functionBlocks function)
    visit block (done, replaced) =
      let (instructions, replaced') = eliminate replaced block
       in (block {blockInstructions = instructions} : done, replaced')
    operand replaced value =
      case value of
        OperandVar v -> Map.findWithDefault value v replaced
        OperandLiteral _ -> value
    substitute block =
      block
        { blockInstructions = [instruction {instructionOperation = mapOperation (operand replacements) (instructionOperation instruction)} | instruction <- blockInstructions block],
          blockTerminator = mapTerminator (operand replacements) id Return (blockTerminator block)
        }
    eliminate replaced0 block = go replaced0 Map.empty MonoidMap.empty [] (blockInstructions block)
      where
        go replaced _ _ kept [] = (reverse kept, replaced)
        go replaced pure' loads kept (instruction0@(Instruction results operation0) : rest) =
          let (operation, instruction)
                | Map.null replaced = (operation0, instruction0)
                | otherwise =
                    let changed = mapOperation (operand replaced) operation0
                     in (changed, Instruction results changed)
              reuse earlier =
                go (foldl' (\table (v, u) -> Map.insert v (OperandVar u) table) replaced (zip results earlier)) pure' loads kept rest
           in case operation of
                _
                  | isPure operation,
                    not (null results) ->
                      case Map.lookup operation pure' of
                        Just earlier -> reuse earlier
                        Nothing -> go replaced (Map.insert operation results pure') loads (instruction : kept) rest
                Load _ address _
                  | not (null results) ->
                      -- The address of an equal load is in the same region.
                      case lookup operation (MonoidMap.get (addressRegion address) loads) of
                        Just earlier -> reuse earlier
                        Nothing -> go replaced pure' (MonoidMap.adjust ((operation, results) :) (addressRegion address) loads) (instruction : kept) rest
                Store _ _ address _
                  | addressRegion address /= AnyRegion ->
                      go replaced pure' (MonoidMap.nullify AnyRegion (MonoidMap.nullify (addressRegion address) loads)) (instruction : kept) rest
                _
                  | writesMemory operation -> go replaced pure' MonoidMap.empty (instruction : kept) rest
                  | otherwise -> go replaced pure' loads (instruction : kept) rest
    isPure operation =
      case operation of
        Binary {} -> True
        Unary {} -> True
        Wide {} -> True
        QuotRemWide {} -> True
        Compare {} -> True
        FloatBinary {} -> True
        FloatUnary {} -> True
        FloatMulAdd {} -> True
        Convert {} -> True
        PtrToInt {} -> True
        PtrFromInt {} -> True
        Select {} -> True
        PtrAdd {} -> True
        LoadInvariant {} -> True
        _ -> False
    writesMemory operation =
      case operation of
        Store {} -> True
        LoadAtomic {} -> True
        StoreAtomic {} -> True
        LoadDependent {} -> True
        CompareSwap {} -> True
        AtomicRmw {} -> True
        Fence {} -> True
        GlobalSet {} -> True
        Call {} -> True
        CallIndirect {} -> True
        _ -> False

-- | Remove each block parameter that receives the same value on every edge
-- into its block, and use that value in place of the parameter.
--
-- A parameter can also receive itself, or another parameter that the pass
-- removes for the same reason. This is the shape of a loop that
-- 'Aihc.Lir.Inline.mergeTailCallees' makes: the merged blocks jump to each
-- other and pass the values that do not change. Each such value then needs
-- only one home in the register allocator, and a jump of the loop moves only
-- the values that change.
--
-- The value is a variable. Each edge into the block gives it, thus the
-- definition of the value is on each path to the block, and it dominates
-- each use of the parameter. A literal stays a parameter, because some
-- operands take only a variable.
--
-- Only a block in a cycle of the control flow loses parameters. A value that
-- a loop passes on lives across the loop anyway. A block after the loop
-- keeps its parameters: the interval of a register allocator that keeps no
-- holes would otherwise reach from the loop to the block, across the code
-- between them.
eliminateRedundantBlockParameters :: Function -> Function
eliminateRedundantBlockParameters function
  | Map.null replacements = function
  | otherwise = function {functionBlocks = map rewrite (functionBlocks function)}
  where
    blocks = functionBlocks function
    parameterLists = MonoidMap.fromList [(blockLabel block, map fst (blockParameters block)) | block <- blocks]
    cyclic =
      Set.fromList
        [ label
        | CyclicSCC labels <- stronglyConnComp [(block, blockLabel block, map targetLabel (terminatorTargets (blockTerminator block))) | block <- blocks],
          label <- map blockLabel labels,
          -- The entry block also starts the function, without a jump.
          Just label /= fmap blockLabel (listToMaybe blocks)
        ]
    candidates = Set.fromList [parameter | (label, names) <- MonoidMap.toList parameterLists, Set.member label cyclic, parameter <- names]
    -- The values that each parameter receives. A literal is 'Nothing'.
    incoming =
      Map.fromListWith
        (<>)
        [ (parameter, [variable argument])
        | block <- blocks,
          target <- terminatorTargets (blockTerminator block),
          let names = MonoidMap.get (targetLabel target) parameterLists,
          length names == length (targetArguments target),
          (parameter, argument) <- zip names (targetArguments target)
        ]
    variable argument = case argument of
      OperandVar var -> Just var
      OperandLiteral _ -> Nothing
    parameters = concat parameterLists
    replacements = settle Map.empty
    settle current =
      let next = List.foldl' remove current parameters
       in if Map.size next == Map.size current then current else settle next
    remove current parameter
      | Map.member parameter current || not (Set.member parameter candidates) = current
      | otherwise =
          case Set.toList (Set.delete (Just parameter) (Set.fromList (map (fmap (resolve current)) (Map.findWithDefault [] parameter incoming)))) of
            [Just value] -> Map.insert parameter value current
            _ -> current
    resolve current var = maybe var (resolve current) (Map.lookup var current)
    operand value = case value of
      OperandVar var -> OperandVar (resolve replacements var)
      OperandLiteral _ -> value
    kept var = not (Map.member var replacements)
    keepArguments target
      | length names == length (targetArguments target) =
          target {targetArguments = [argument | (name, argument) <- zip names (targetArguments target), kept name]}
      | otherwise = target
      where
        names = MonoidMap.get (targetLabel target) parameterLists
    rewrite block =
      block
        { blockParameters = filter (kept . fst) (blockParameters block),
          blockInstructions = [instruction {instructionOperation = mapOperation operand (instructionOperation instruction)} | instruction <- blockInstructions block],
          blockTerminator = mapTargets keepArguments (mapTerminator operand id Return (blockTerminator block))
        }
    mapTargets change terminator = case terminator of
      Jump target -> Jump (change target)
      Branch condition whenTrue whenFalse -> Branch condition (change whenTrue) (change whenFalse)
      Switch ty scrutinee cases fallback -> Switch ty scrutinee [switchCase {switchCaseTarget = change (switchCaseTarget switchCase)} | switchCase <- cases] (fmap change fallback)
      other -> other
