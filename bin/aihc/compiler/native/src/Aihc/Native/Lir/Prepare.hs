{-# LANGUAGE OverloadedStrings #-}

-- | The changes of a LIR function before the selection: its stack areas,
-- its null checks, and the order of its blocks.
module Aihc.Native.Lir.Prepare
  ( directCalls,
    releaseStatements,
    jumpArgumentInPlace,
    nonNullCode,
    forwardCopies,
    sinkStackAllocations,
    layoutBlocks,
    prepareFunction,
  )
where

import Aihc.Lir.RegAlloc (operationReads, terminatorReads)
import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend (Ctx (..), Held, Layout (..), NativeBackend (..), NativeM, ObjectState (..), SlotEffect (..), SlotStep (..), nextLabelId)
import Aihc.Native.Lir.Data (wordBytes)
import Aihc.Native.Lir.Frame (StackArea (..), functionHeader, functionLayout, functionPrologue, isCall, overflowBytes, slotStep)
import Aihc.Native.Lir.Instruction (compileTerminator, switchTableThreshold)
import Aihc.Native.Object (Name (..))
import Control.Applicative ((<|>))
import Control.Monad (forM)
import Control.Monad.Trans.State.Strict (modify)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | The blocks that only call another function, with no argument to move and
-- no frame to leave. A slot of a branch table jumps directly to such a
-- function. The result is empty in a function without a large switch.
directCalls :: (Eq register) => NativeBackend statement register error -> Ctx register -> [Block] -> NativeM error (Map Label Name)
directCalls backend ctx blocks
  | isJust (nbBranchTable backend), or [length cases >= switchTableThreshold | Switch _ _ cases _ <- map blockTerminator blocks] = Map.fromList . catMaybes <$> mapM call blocks
  | otherwise = pure Map.empty
  where
    call block = case blockTerminator block of
      TailCall symbol _
        | null (blockInstructions block),
          null (blockParameters block) -> do
            statements <- compileTerminator backend ctx Nothing Nothing (blockTerminator block)
            pure (if length statements == 1 then Just (blockLabel block, SymbolName (nbSymbol backend symbol)) else Nothing)
      _ -> pure Nothing

-- | The statements that go to the output. A statement that only repeats a
-- value that its register already holds goes away. A statement that the
-- backend can combine with the statement before it becomes part of it.
releaseStatements :: NativeBackend statement register error -> [statement] -> [statement]
releaseStatements backend statements = maybe id combineAdjacent (nbCombine backend) (release segments (segmentStates (isJust (nbBranchTargets backend)) segments))
  where
    segments = splitSegments backend statements
    release (Segment _ label steps : rest) (held : states) = maybe id (:) label (keepSteps held steps (release rest states))
    release _ _ = []
    keepSteps held steps after = case steps of
      [] -> after
      Step statement effect _ _ : rest ->
        let SlotStep keep next = slotStep held effect
         in if keep then statement : keepSteps next rest after else keepSteps next rest after

-- | Join each statement with the statement before it when the function can.
combineAdjacent :: (statement -> statement -> Maybe statement) -> [statement] -> [statement]
combineAdjacent combine statements = case statements of
  [] -> []
  first : rest -> go first rest
  where
    go previous [] = [previous]
    go previous (statement : rest) = case combine previous statement of
      Just combined -> go combined rest
      Nothing -> previous : go statement rest

-- | A local label with the statements up to the next local label. The first
-- segment of a function has no label, and its number is -1.
data Segment statement = Segment !Int !(Maybe statement) ![Step statement]

-- | A statement, what it does to the registers and the slots, the numbers of
-- the local labels it can branch to, and whether the next statement can
-- follow it.
data Step statement = Step !statement !(Maybe SlotEffect) ![Int] !Bool

splitSegments :: NativeBackend statement register error -> [statement] -> [Segment statement]
splitSegments backend = go (-1) Nothing []
  where
    -- The steps of the open segment are in reverse order.
    go number label steps statements = case statements of
      [] -> [Segment number label (reverse steps)]
      statement : rest -> case nbLabelName backend statement of
        Just (LocalName number' _) -> Segment number label (reverse steps) : go number' (Just statement) [] rest
        _ -> let !current = step statement in go number label (current : steps) rest
    step statement = case nbBranchTargets backend >>= ($ statement) of
      Just (names, continues) -> Step statement (nbAsCode backend statement) [number | LocalName number _ <- names] continues
      Nothing -> Step statement (nbAsCode backend statement) [] True

-- | What the reload pass knows at the start of each segment: what is true on
-- every path to its label. A path is the fall-through from the statement
-- before the label, or a branch to it. The walk starts with nothing known
-- for a label that only later branches go to, and repeats until the result
-- does not change. When the walk does not settle, or when the backend does
-- not give the targets of its branches, a label gets nothing.
--
-- The result of a segment depends only on the state at its start. Thus a
-- walk computes a segment again only if that state is not the state of the
-- last walk.
segmentStates :: Bool -> [Segment statement] -> [Held]
segmentStates followsBranches segments
  | not followsBranches = nothingKnown
  | [_] <- segments = nothingKnown
  | otherwise = settle (8 :: Int) IntMap.empty (map (const Nothing) segments)
  where
    nothingKnown = map (const IntMap.empty) segments
    settle budget incoming before
      | budget <= 0 = nothingKnown
      | otherwise =
          let walked = walk incoming (Just IntMap.empty) segments before
              incoming' = IntMap.unionsWith meet [branches | Walked _ branches _ <- walked]
           in if incoming' == incoming then [start | Walked start _ _ <- walked] else settle (budget - 1) incoming' (map Just walked)
    walk incoming current (Segment number _ steps : rest) (last' : before) =
      let start = case (current, IntMap.lookup number incoming) of
            (Just here, Just there) -> meet here there
            (Just here, Nothing) -> here
            (Nothing, Just there) -> there
            (Nothing, Nothing) -> IntMap.empty
          walked = case last' of
            Just same@(Walked start' _ _) | start' == start -> same
            _ -> walkSegment start steps
          Walked _ _ end = walked
       in walked : walk incoming end rest before
    walk _ _ _ _ = []
    walkSegment start = go IntMap.empty start
      where
        go branches held steps = case steps of
          [] -> Walked start branches (Just held)
          Step _ effect targets continues : rest ->
            let branches' = foldr (\target -> IntMap.insertWith meet target held) branches targets
                SlotStep _ next = slotStep held effect
             in if continues then go branches' next rest else Walked start branches' Nothing
    meet = IntMap.mergeWithKey (\_ left right -> if left == right then Just left else Nothing) (const IntMap.empty) (const IntMap.empty)

-- | The result of the walk of one segment: the state at its start, the
-- states that its branches give to their labels, and the state at its end
-- when the next segment can follow it.
data Walked = Walked !Held !(IntMap.IntMap Held) !(Maybe Held)

-- | Put the result of the last instruction of a block in the register of
-- the block parameter that a jump gives it to, when nothing else reads the
-- result. The jump then moves nothing for it.
--
-- A loop that adds one to its index computes the new index in a register
-- of its own, because the old index stays live to the end of the loop in
-- the conservative intervals of the allocator. The jump back to the head
-- then copies the new index to the register of the old one. The register of
-- the parameter holds the old value only, and nothing after the last
-- instruction reads it, unless another argument of the jump does. Thus the
-- instruction can write the new value there directly.
jumpArgumentInPlace :: (Eq register) => Ctx register -> [Instruction] -> [Instruction] -> Terminator -> Ctx register
jumpArgumentInPlace ctx original instructions terminator =
  case (reverse instructions, terminator) of
    (Instruction [result] operation : _, Jump (Target label arguments))
      | plainOperation operation,
        not (null original),
        instructionResults (last original) == [result],
        MonoidMap.get result (ctxReads ctx) == 1,
        Map.notMember result (ctxFusions ctx),
        Map.notMember result (ctxRotations ctx),
        [index] <- [index | (index, OperandVar argument) <- zip [0 :: Int ..] arguments, argument == result],
        (parameter, _) : _ <- drop index (MonoidMap.get label (ctxBlockParameters ctx)),
        Just target <- Map.lookup parameter registers,
        Just current <- Map.lookup result registers,
        current /= target,
        and [Map.lookup other registers /= Just target | (position, OperandVar other) <- zip [0 :: Int ..] arguments, position /= index] ->
          ctx {ctxLayout = (ctxLayout ctx) {layoutRegisters = Map.insert result target registers}}
    _ -> ctx
  where
    registers = layoutRegisters (ctxLayout ctx)
    plainOperation operation =
      case operation of
        Binary {} -> True
        PtrAdd {} -> True
        _ -> False

-- | The code values that each block knows are not null. A value is known
-- in a block when each path into the block takes the branch of a comparison
-- of the value with null that excludes null. An indirect tail call of a known
-- value needs no null check. The analysis meets the sets of the
-- predecessors until no set changes. The entry block knows no value.
--
-- The results of 'invariantCode' are also known values, in each block.
--
-- The analysis starts with every block unknown and visits the blocks in
-- order. A block whose set changes puts its successors at the front of the
-- list. The sets only shrink, so the list empties at the greatest solution.
nonNullCode :: Function -> Map Label (Set Var)
nonNullCode function
  -- With no null test, or with only the entry block, each block knows no
  -- value. A caller reads a missing block as one that knows no value.
  | Map.null nullTests || length blocks < 2 =
      if Set.null invariant then Map.empty else Map.fromList [(blockLabel block, invariant) | block <- blocks]
  | otherwise = Map.map (maybe invariant (Set.union invariant)) (solve (Map.fromList [(blockLabel block, Nothing) | block <- blocks]) (map blockLabel blocks))
  where
    blocks = functionBlocks function
    entryLabel = blockLabel <$> take 1 blocks
    invariant = invariantCode function
    nullTests =
      Map.fromList
        [ (result, (op, tested))
        | block <- blocks,
          Instruction [result] (Compare op Code left right) <- blockInstructions block,
          op == Eq || op == Ne,
          Just tested <- [nullOperand left right]
        ]
    nullOperand left right = case (left, right) of
      (OperandVar var, OperandLiteral LitNull) -> Just var
      (OperandLiteral LitNull, OperandVar var) -> Just var
      _ -> Nothing
    edges terminator = case terminator of
      Branch (OperandVar condition) whenTrue whenFalse
        | Just (op, tested) <- Map.lookup condition nullTests,
          targetLabel whenTrue /= targetLabel whenFalse ->
            [ (targetLabel whenTrue, [tested | op == Ne]),
              (targetLabel whenFalse, [tested | op == Eq])
            ]
      _ -> [(targetLabel target, []) | target <- terminatorTargets terminator]
    predecessors =
      Map.fromListWith
        (<>)
        [ (to, [(blockLabel block, Set.fromList proved)])
        | block <- blocks,
          (to, proved) <- edges (blockTerminator block)
        ]
    successors =
      Map.fromListWith
        (flip (<>))
        [ (blockLabel block, [to])
        | block <- blocks,
          (to, _) <- edges (blockTerminator block)
        ]
    solve known pending =
      case pending of
        [] -> known
        label : rest
          | next == Map.findWithDefault Nothing label known -> solve known rest
          | otherwise -> solve (Map.insert label next known) (Map.findWithDefault [] label successors <> rest)
          where
            next = value known label
    value known label
      | [label] == entryLabel = Just Set.empty
      | otherwise =
          case [Set.union proved set | (from, proved) <- Map.findWithDefault [] label predecessors, Just set <- [Map.findWithDefault Nothing from known]] of
            [] -> Nothing
            sets -> Just (foldr1 Set.intersection sets)

-- | Read the source of a copy where the program reads the copy, and drop
-- the copy. A copy is a conversion between a pointer and an integer, or a
-- pointer addition of zero. On a native target a pointer and an integer are
-- the same register, so the copy is a move. The register allocator cannot
-- give the copy the register of its source when the source stays live, and
-- then it emits the move. The function is in static single assignment form,
-- so the source is defined at each read of the copy.
forwardCopies :: Function -> Function
forwardCopies function
  | Map.null copies = function
  | otherwise =
      function
        { functionBlocks =
            [ block
                { blockInstructions =
                    [ Instruction results (mapOperation operand operation)
                    | Instruction results operation <- blockInstructions block,
                      not (any (`Map.member` copies) results)
                    ],
                  blockTerminator = mapTerminator operand id Return (blockTerminator block)
                }
            | block <- functionBlocks function
            ]
        }
  where
    copies =
      Map.fromList
        [ (result, source)
        | block <- functionBlocks function,
          Instruction [result] operation <- blockInstructions block,
          Just source <- [copySource operation]
        ]
    copySource operation = case operation of
      PtrToInt (OperandVar source) -> Just source
      PtrFromInt (OperandVar source) -> Just source
      PtrAdd (OperandVar source) (OperandLiteral (LitInt 0)) -> Just source
      _ -> Nothing
    resolve var = maybe var resolve (Map.lookup var copies)
    operand value = case value of
      OperandVar var -> OperandVar (resolve var)
      _ -> value

-- | Compute the address of a stack allocation where the code reads it.
--
-- The address is the stack pointer and a constant. Thus a block that reads
-- the address computes it before the first read, and computes it again after
-- each call. No path pays for an address that only another path reads, and
-- no address needs a register or a slot across a call. Each computation is a
-- @stack.alloc@ with a value of its own, and the result names these values
-- for each area.
--
-- An allocation that no instruction reads goes away. The lowering gives each
-- function with a heap reservation an array for the roots of a collection,
-- and a function whose collections all replay through the arguments never
-- reads it. An unread allocation with an alignment that the frame cannot
-- give stays, so that the backend still reports it.
sinkStackAllocations :: Function -> (Function, [StackArea])
sinkStackAllocations function
  | Map.null allocations = (function, [])
  | otherwise =
      ( function {functionBlocks = blocks},
        [ StackArea size alignment addresses
        | (var, (size, alignment)) <- Map.toAscList allocations,
          addresses@(_ : _) <- [[var | unreadable alignment] <> Map.findWithDefault [] var copies]
        ]
      )
  where
    allocations =
      Map.fromList
        [ (var, (size, alignmentInBytes wordBytes alignment))
        | block <- functionBlocks function,
          Instruction [var] (StackAlloc size alignment) <- blockInstructions block
        ]
    unreadable alignment = alignment > 16
    (copies, blocks) = List.mapAccumL sinkBlock Map.empty (functionBlocks function)
    sinkBlock made block =
      let ((made', live), instructions) = List.mapAccumL sinkInstruction (made, Map.empty) (blockInstructions block)
          terminator = blockTerminator block
          ((made'', live'), addresses) = require (made', live) (terminatorReads terminator)
       in ( made'',
            block
              { blockInstructions = concat instructions <> addresses,
                blockTerminator = mapTerminator (operand live') id Return terminator
              }
          )
    sinkInstruction state@(made, live) instruction = case instruction of
      Instruction [_] (StackAlloc _ alignment)
        | unreadable (alignmentInBytes wordBytes alignment) -> (state, [instruction])
        | otherwise -> (state, [])
      Instruction results operation ->
        let ((made', live'), addresses) = require (made, live) (operationReads operation)
            after = if isCall operation then Map.empty else live'
         in ((made', after), addresses <> [Instruction results (mapOperation (operand live') operation)])
    -- Compute each address that the reads need and that no value holds.
    require state reads' =
      let (state', added) = List.mapAccumL compute state (List.nub (filter (`Map.member` allocations) reads')) in (state', concat added)
    compute state@(made, live) var = case Map.lookup var allocations of
      Just (size, alignment)
        | Map.notMember var live ->
            let earlier = Map.findWithDefault [] var made
                -- No other name in Lir has a space.
                copy = Var (unVar var <> " " <> T.show (length earlier))
             in ((Map.insert var (copy : earlier) made, Map.insert var copy live), [Instruction [copy] (StackAlloc size (byteAlignment alignment))])
      _ -> (state, [])
    operand live value = case value of
      OperandVar var | Just copy <- Map.lookup var live -> OperandVar copy
      _ -> value

-- | Put the blocks in the order of emission: the entry block, then the
-- other blocks that are not cold, then the cold blocks. The cold blocks keep
-- the source order. Thus the hot path is dense in the instruction cache, and a
-- branch to a cold block jumps forward, out of the hot path.
--
-- Only the emission order changes. The allocation sees the source order,
-- because an interval that reaches a cold block at the end of the function
-- would keep its register through all of the hot code.
layoutBlocks :: [(Block, a)] -> [(Block, a)]
layoutBlocks blocks = case indexed of
  entry : rest -> map snd (chain Set.empty (entry : filter (not . cold) rest) <> filter cold rest)
  [] -> []
  where
    -- Each block has its position as its identity, so that two blocks with
    -- the same label both go to the output, and the object reports the
    -- duplicate label.
    indexed = zip [0 :: Int ..] blocks
    cold = blockCold . fst . snd
    byLabel = Map.fromListWith (\_ first -> first) [(blockLabel block, item) | item@(_, (block, _)) <- indexed]
    -- Put the hot blocks in chains. After a block, put the hot successor
    -- that its terminator goes to without a branch, if it has no place yet.
    -- Thus a jump to that successor becomes a fall-through. When the chain
    -- stops, it continues with the first hot block in the source order that
    -- has no place.
    chain placed pending = case dropWhile ((`Set.member` placed) . fst) pending of
      [] -> []
      first : others -> follow placed first others
    follow placed item@(position, (block, _)) pending =
      let placed' = Set.insert position placed
          successor = nextInChain placed' block
          -- A jump to a loop header puts the body of the loop first. The
          -- body then falls through to the header at its end, and the
          -- header branches back to the body. Thus each iteration takes one
          -- branch, and only the entry to the loop takes a jump.
          rotated = case (blockTerminator block, successor) of
            (Jump _, Just header) -> loopBody placed' header
            _ -> Nothing
       in item : maybe (chain placed' pending) (\next -> follow placed' next pending) (rotated <|> successor)
    nextInChain placed block =
      List.find
        (\next@(position, _) -> not (cold next) && Set.notMember position placed)
        [next | target <- chainTargets block, Just next <- [Map.lookup (targetLabel target) byLabel]]
    chainTargets block = case blockTerminator block of
      Jump target -> [target]
      Branch _ whenTrue whenFalse -> [whenFalse, whenTrue]
      Switch _ _ _ (Just fallback) -> [fallback]
      _ -> []
    -- The successor of a header whose chain comes back to the header with a
    -- jump.
    loopBody placed (headerPosition, (header, _)) = case blockTerminator header of
      Branch _ whenTrue whenFalse ->
        List.find
          (\body@(position, (block, _)) -> not (cold body) && Set.notMember position inside && returns (Set.insert position inside) block (64 :: Int))
          [body | target <- [whenFalse, whenTrue], Just body <- [Map.lookup (targetLabel target) byLabel]]
      _ -> Nothing
      where
        inside = Set.insert headerPosition placed
        returns seen block budget
          | budget <= 0 = False
          | Jump target <- blockTerminator block, targetLabel target == blockLabel header = True
          | otherwise = case nextInChain seen block of
              Just (position, (next, _)) -> returns (Set.insert position seen) next (budget - 1)
              Nothing -> False

prepareFunction :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Int -> MonoidMap Var (Sum Int) -> [StackArea] -> Function -> NativeM error (Ctx register, [statement])
prepareFunction backend signatures index functionReads allocations function = do
  modify (\state -> state {objectFunctionIndex = index, objectFunctionTraps = Map.empty, objectTrapOrder = []})
  layout <- functionLayout backend signatures allocations function
  let blocks = functionBlocks function
  labels <-
    Map.fromList
      <$> forM
        (zip [0 :: Int ..] blocks)
        ( \(position, block) -> do
            identifier <- nextLabelId
            pure (blockLabel block, LocalName identifier (".Llir_" <> T.show index <> "_" <> T.show position))
        )
  let ctx =
        Ctx
          { ctxPlatform = nbPlatform backend,
            ctxFunction = function,
            ctxLayout = layout,
            ctxLabels = labels,
            ctxDirectCalls = Map.empty,
            ctxBlockParameters = MonoidMap.fromList [(blockLabel block, blockParameters block) | block <- blocks],
            ctxSignatures = signatures,
            ctxIncomingOverflow = case functionConvention function of
              AihcConvention -> overflowBytes backend (length (functionParameters function))
              CConvention -> 0,
            ctxReads = functionReads,
            ctxRotations = Map.empty,
            ctxFusions = Map.empty,
            ctxNonNullCode = Set.empty,
            ctxSlotBias = 0
          }
  prologue <- functionPrologue backend ctx
  pure
    ( ctx,
      functionHeader backend function <> prologue
    )
