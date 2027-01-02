{-# LANGUAGE OverloadedStrings #-}

-- | The selection of instructions and terminators.
module Aihc.Native.Lir.Instruction
  ( compileTerminator,
    switchTableThreshold,
    compileInstruction,
    cTailNeedsCall,
    cTailCallFrame,
  )
where

import Aihc.Lir.Resolve (resolvedSwitchCaseValue)
import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend
  ( BranchTest (..),
    Ctx (..),
    Fused (..),
    Fusion (..),
    Layout (..),
    Location (..),
    NativeBackend (..),
    NativeM,
    ObjectState (..),
    freshLabel,
    unsupported,
  )
import Aihc.Native.Lir.Data (wordBytes)
import Aihc.Native.Lir.Operand (blockArgumentMoves, canonicalInteger, leftOperand, operandIn, operandSource, operandTo, parallelMove, resultIn)
import Aihc.Native.Lir.Trap (trapLabel)
import Aihc.Native.Object (Name (..))
import Control.Monad (forM, when)
import Control.Monad.Trans.State.Strict (modify)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set

compileTerminator :: (Eq register) => NativeBackend statement register error -> Ctx register -> Maybe Label -> Maybe Fused -> Terminator -> NativeM error [statement]
compileTerminator backend ctx next fused terminator =
  case terminator of
    Jump target -> do
      moves <- blockArgumentMoves backend ctx target
      pure (moves <> branchTo target)
    Branch condition whenTrue whenFalse -> do
      (setup, test) <- nbConditionTest backend ctx fused condition
      trueMoves <- blockArgumentMoves backend ctx whenTrue
      falseMoves <- blockArgumentMoves backend ctx whenFalse
      if null trueMoves && isNext whenFalse
        then do
          -- The false target follows, so the branch goes to the true target
          -- when the condition holds. The moves of the false edge come after
          -- the branch, so the path to the next block takes no jump.
          branch <- btWhen test (labelOf whenTrue)
          pure (setup <> branch <> falseMoves)
        else do
          falseLabel <- if null falseMoves then pure (labelOf whenFalse) else freshLabel "else"
          unlessBranch <- btUnless test falseLabel
          pure
            ( setup
                <> unlessBranch
                <> trueMoves
                <> [nbJump backend (labelOf whenTrue) | not (null falseMoves) || not (isNext whenTrue)]
                <> (if null falseMoves then [] else nbLabel backend falseLabel : falseMoves <> branchTo whenFalse)
            )
    Switch ty scrutinee cases fallback -> do
      let (loads, register) = operandIn backend ctx 0 ty (nbScratchLeft backend) scrutinee
      edges <- forM cases $ \switchCase -> do
        moves <- blockArgumentMoves backend ctx (switchCaseTarget switchCase)
        label <-
          if null moves
            then pure (labelOf (switchCaseTarget switchCase))
            else freshLabel "case"
        pure (switchCase, label, moves)
      let bodies =
            concat
              [ nbLabel backend label : moves <> [nbJump backend (labelOf (switchCaseTarget switchCase))]
              | (switchCase, label, moves) <- edges,
                not (null moves)
              ]
          -- The moves of the cases come between the fallback edge and the
          -- next block. Then the edge needs its jump.
          branchToFallback target = [nbJump backend (labelOf target) | not (isNext target && null bodies)]
      -- The tests go to the no-match label when no case matches. It is the
      -- fallback block itself when the edge to it moves no value.
      (noMatch, fallbackLines) <-
        case fallback of
          Just target -> do
            moves <- blockArgumentMoves backend ctx target
            if null moves
              then pure (labelOf target, branchToFallback target)
              else do
                label <- freshLabel "switch_default"
                pure (label, nbLabel backend label : moves <> branchToFallback target)
          Nothing -> do
            stub <- trapLabel "switch without a matching case"
            pure (stub, [nbJump backend stub])
      checks <- switchChecks backend ctx ty register noMatch [(canonicalInteger ty (resolvedSwitchCaseValue switchCase), label) | (switchCase, label, _) <- edges]
      pure (loads <> checks <> fallbackLines <> bodies)
    Return values -> do
      when (length values > length (nbResultRegisters backend)) $ unsupported backend "return of more than eight values"
      let moves =
            parallelMove
              backend
              [ (LocRegister register, operandSource ctx ty value)
              | (ty, register, value) <- zip3 (functionResults function) (nbResultRegisters backend) values
              ]
      pure (moves <> nbCReturnFloat backend (functionConvention function) (functionResults function) <> nbLeaveFrame backend ctx 0 <> nbReturn backend ctx)
    TailCall symbol arguments ->
      let signature = Map.lookup symbol (ctxSignatures ctx)
       in nbTailCall backend ctx (Left (nbSymbol backend symbol)) (maybe AihcConvention signatureConvention signature) (maybe [] signatureParameters signature) arguments
    TailCallIndirect target arguments signature ->
      nbTailCall backend ctx (Right target) (signatureConvention signature) (signatureParameters signature) arguments
    Trap message -> do
      stub <- trapLabel message
      pure [nbJump backend stub]
  where
    function = ctxFunction ctx
    labelOf target = ctxLabels ctx Map.! targetLabel target
    isNext target = Just (targetLabel target) == next
    branchTo target = [nbJump backend (labelOf target) | not (isNext target)]

-- | The tests of a switch. They go to the label of the matching case. When
-- no case matches, they go to the no-match label or continue after the
-- tests, and the code after the tests goes to that label too. A switch with few
-- cases compares the value with each case in turn. A switch with more cases
-- does a binary search on the unsigned values: each step compares the value
-- with the middle case once, and goes to that case, to the lower half, or to
-- the upper half. Thus a switch of @n@ cases does about @log2 n@ compares.
switchChecks :: NativeBackend statement register error -> Ctx register -> Type -> register -> Name -> [(Integer, Name)] -> NativeM error [statement]
switchChecks backend ctx ty register noMatch cases = do
  let sorted = Map.toAscList (Map.fromListWith (\_ first -> first) cases)
  case (sorted, nbBranchTable backend) of
    ((low, _) : _, Just dispatch)
      | length sorted >= switchTableThreshold,
        let high = fst (last sorted),
        high - low < toInteger (switchTableDensity * length sorted),
        let slots = fromInteger (high - low + 1),
        -- A backend can refuse a table, and then no label gets a number.
        isJust (dispatch ctx ty register low slots noMatch noMatch) -> do
          table <- freshLabel "switch_table"
          let targets = Map.fromList sorted
              slotLabel value = Map.findWithDefault noMatch value targets
              -- The call of a slot block goes in the slot.
              calls = Map.fromList [(ctxLabels ctx Map.! label, (label, name)) | (label, name) <- Map.toList (ctxDirectCalls ctx)]
              slotTarget name = maybe name snd (Map.lookup name calls)
          modify (\state -> state {objectSlotCalls = foldr (Set.insert . fst) (objectSlotCalls state) (mapMaybe (`Map.lookup` calls) (Map.elems targets))})
          case dispatch ctx ty register low slots noMatch table of
            Just lines' -> pure (lines' <> [nbLabel backend table] <> [nbTableJump backend (slotTarget (slotLabel value)) | value <- [low .. high]])
            Nothing -> searchOrChain sorted
    _ -> searchOrChain sorted
  where
    searchOrChain sorted
      | length sorted < switchSearchThreshold = pure (chain cases)
      | otherwise = search True sorted
    chain entries = concat [nbCompareAndBranches backend ctx ty register value [(Eq, label)] | (value, label) <- entries]
    search isLast entries
      | length entries < switchSearchThreshold =
          pure (chain entries <> [nbJump backend noMatch | not isLast])
      | otherwise =
          case splitAt (length entries `div` 2) entries of
            (lower, (pivot, label) : upper) -> do
              lowerLabel <- freshLabel "switch_lower"
              upperLines <- search False upper
              lowerLines <- search isLast lower
              pure
                ( nbCompareAndBranches backend ctx ty register pivot [(Eq, label), (LtU, lowerLabel)]
                    <> upperLines
                    <> [nbLabel backend lowerLabel]
                    <> lowerLines
                )
            (lower, []) -> pure (chain lower <> [nbJump backend noMatch | not isLast])

-- | A switch with this many distinct cases or more does a binary search.
switchSearchThreshold :: Int
switchSearchThreshold = 5

-- | A switch with this many distinct cases or more uses a branch table when
-- the backend has one and the cases are dense: the table has fewer than
-- 'switchTableDensity' slots for each case.
switchTableThreshold, switchTableDensity :: Int
switchTableThreshold = 6
switchTableDensity = 3

compileInstruction :: (Eq register) => NativeBackend statement register error -> Ctx register -> Instruction -> NativeM error [statement]
compileInstruction backend ctx (Instruction results operation) =
  case operation of
    Binary op ty left right ->
      single $ \dst -> do
        let (loads, a) = leftOperand backend ctx ty dst left [right]
        body <- case (results, nbRotatedBinary backend) of
          ([result], Just select)
            | Just count <- Map.lookup result (ctxRotations ctx) ->
                let (rightLoads, b) = operandIn backend ctx 0 ty (nbScratchRight backend) right
                 in pure (rightLoads <> select op ty dst a b count)
          ([result], _)
            | Just (FusedShift count) <- Map.lookup result (ctxFusions ctx),
              Just (_, shiftedAdd) <- nbShiftedAdd backend ->
                let (rightLoads, b) = operandIn backend ctx 0 ty (nbScratchRight backend) right
                 in pure (rightLoads <> shiftedAdd dst a b count)
            | Just (FusedIncrement wideOp) <- Map.lookup result (ctxFusions ctx),
              Just (_, increment) <- nbCarryIncrement backend ->
                pure (increment wideOp dst a)
          _ -> nbBinary backend ctx op ty dst a right
        pure (loads <> body)
    Unary op ty value ->
      single $ \dst -> do
        let (loads, a) = leftOperand backend ctx ty dst value []
        pure (loads <> nbUnary backend op ty dst a)
    Wide op ty left right -> do
      let (loads, a) = operandIn backend ctx 0 ty (nbScratchLeft backend) left
          (loads', b) = operandIn backend ctx 0 ty (nbScratchRight backend) right
      case (results, nbCarryIncrement backend) of
        ([_, carry], Just (flags, _))
          | Map.lookup carry (ctxFusions ctx) == Just FusedFlags ->
              pair $ \low _ -> pure (loads <> loads' <> flags op ty low a b)
        _ -> pair $ \low high -> pure (loads <> loads' <> nbWide backend op ty low high a b)
    QuotRemWide _ high low divisor ->
      case nbQuotRemWide backend of
        Just divide -> pair $ \q r -> divide ctx q r high low divisor
        Nothing -> unsupported backend "wide division reached instruction selection"
    Compare op ty left right ->
      single $ \dst -> pure (nbCompare backend ctx op ty dst left right)
    FloatBinary op ty left right -> do
      let (loads, a) = operandIn backend ctx 0 ty (nbScratchLeft backend) left
          (loads', b) = operandIn backend ctx 0 ty (nbScratchRight backend) right
      single $ \dst -> pure (loads <> loads' <> nbFloatBinary backend op ty dst a b)
    FloatUnary op ty value -> do
      let (loads, a) = operandIn backend ctx 0 ty (nbScratchLeft backend) value
      single $ \dst -> pure (loads <> nbFloatUnary backend op ty dst a)
    FloatMulAdd ty left right addend ->
      single $ \dst -> pure (nbFloatMulAdd backend ctx ty dst left right addend)
    Convert op from value to -> do
      let (loads, a) = operandIn backend ctx 0 from (nbScratchLeft backend) value
      single $ \dst -> do
        body <- nbConvert backend ctx op from to dst a
        pure (loads <> body)
    PtrToInt value -> single $ \dst -> pure (operandTo backend ctx Ptr dst value)
    PtrFromInt value -> single $ \dst -> pure (operandTo backend ctx Ptr dst value)
    Select ty condition left right -> single $ \dst -> pure (nbSelect backend ctx ty dst condition left right)
    Load ty address _ ->
      single $ \dst -> pure (nbLoad backend ctx ty (addressBase address) (addressByteOffset wordBytes address) dst)
    Store ty value address _ ->
      pure (nbStore backend ctx ty value (addressBase address) (addressByteOffset wordBytes address))
    LoadAtomic order ty address ->
      single $ \dst -> pure (nbLoadAtomic backend ctx order ty (addressBase address) (addressByteOffset wordBytes address) dst)
    LoadDependent ty address ->
      single $ \dst -> pure (nbLoad backend ctx ty (addressBase address) (addressByteOffset wordBytes address) dst)
    LoadInvariant ty address _ ->
      single $ \dst -> pure (nbLoad backend ctx ty (addressBase address) (addressByteOffset wordBytes address) dst)
    StoreAtomic order ty value address ->
      pure (nbStoreAtomic backend ctx order ty value (addressBase address) (addressByteOffset wordBytes address))
    CompareSwap order ty expected replacement address ->
      single $ \dst -> nbCompareSwap backend ctx order ty dst expected replacement (addressBase address) (addressByteOffset wordBytes address)
    AtomicRmw op order ty value address ->
      single $ \dst -> nbAtomicRmw backend ctx op order ty dst value (addressBase address) (addressByteOffset wordBytes address)
    Fence order -> pure (nbFence backend order)
    PtrAdd base offset -> do
      let (loads, a) = operandIn backend ctx 0 Ptr (nbScratchLeft backend) base
      case (results, nbShiftedAdd backend, nbIndexedLoad backend) of
        ([result], Just (_, shiftedAdd), _)
          | Just (FusedShift count) <- Map.lookup result (ctxFusions ctx) ->
              let (loads', b) = operandIn backend ctx 0 I64 (nbScratchRight backend) offset
               in single $ \dst -> pure (loads <> loads' <> shiftedAdd dst a b count)
        ([result], _, Just (_, indexed))
          | Just (FusedLoad ty count displacement) <- Map.lookup result (ctxFusions ctx) ->
              let (loads', b) = operandIn backend ctx 0 I64 (nbScratchRight backend) offset
               in single $ \dst -> pure (loads <> loads' <> indexed ty dst a b count displacement)
        _ -> single $ \dst -> pure (loads <> nbPtrAdd backend ctx a offset dst)
    StackAlloc _ _ ->
      case results of
        [var]
          | Just (offset, _) <- Map.lookup var (layoutAllocs (ctxLayout ctx)) ->
              single $ \dst -> pure (nbStackAddr backend dst offset)
        _ -> unsupported backend "stack.alloc without a placed result"
    GlobalGet symbol ->
      single $ \dst -> pure (nbGlobalLoad backend dst (nbSymbol backend symbol))
    GlobalSet symbol value -> do
      let (loads, a) = operandIn backend ctx 0 I64 (nbScratchLeft backend) value
      pure (loads <> nbGlobalStore backend a (nbSymbol backend symbol))
    Call symbol arguments -> nbCall backend ctx (Left symbol) arguments results
    CallIndirect target arguments signature -> nbCallIndirect backend ctx target arguments signature results
  where
    single body =
      case results of
        [var] -> do
          let (dst, store) = resultIn backend ctx (nbScratchLeft backend) var
          lines' <- body dst
          pure (lines' <> store)
        _ -> unsupported backend "instruction result count"
    pair body =
      case results of
        [first, second] -> do
          let (low, storeLow) = resultIn backend ctx (nbScratchLeft backend) first
              (high, storeHigh) = resultIn backend ctx (nbScratchRight backend) second
          lines' <- body low high
          pure (lines' <> storeLow <> storeHigh)
        _ -> unsupported backend "instruction result count"

-- | A C tail call reuses the stack argument area of the caller only when
-- that area is large enough. Otherwise, the function calls and returns. The
-- first argument gives the bytes of the area for the argument types.
cTailNeedsCall :: ([Type] -> Int) -> Function -> [Type] -> Bool
cTailNeedsCall areaBytes function parameterTypes = areaBytes parameterTypes > available
  where
    available = case functionConvention function of
      CConvention -> areaBytes (map snd (functionParameters function))
      AihcConvention -> 0

-- | Whether the function needs a frame for a C tail call that calls and
-- returns.
cTailCallFrame :: ([Type] -> Int) -> Map Symbol Signature -> Function -> Bool
cTailCallFrame areaBytes signatures function = any needsFrame (functionBlocks function)
  where
    needsFrame block = case blockTerminator block of
      TailCall symbol _ -> maybe False cFrame (Map.lookup symbol signatures)
      TailCallIndirect _ _ signature -> cFrame signature
      _ -> False
    cFrame signature = signatureConvention signature == CConvention && cTailNeedsCall areaBytes function (signatureParameters signature)
