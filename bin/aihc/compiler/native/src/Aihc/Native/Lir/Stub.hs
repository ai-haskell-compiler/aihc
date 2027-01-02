{-# LANGUAGE OverloadedStrings #-}

-- | The functions that only move their arguments and jump.
module Aihc.Native.Lir.Stub
  ( isStub,
    stubShape,
    stubBody,
  )
where

import Aihc.Lir.Syntax
import Aihc.Native.Lir.Backend (Ctx (..), Layout (..), NativeBackend (..), StubLoad (..), StubMove (..), StubShape (..))
import Aihc.Native.Lir.Data (wordBytes)
import Aihc.Native.Lir.Prepare (releaseStatements)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

-- | Whether a function only loads values and gives them to a tail call. The
-- selection has its own path for most of these functions.
isStub :: Function -> Bool
isStub function = case functionBlocks function of
  [block] | TailCall _ _ <- blockTerminator block -> all isLoad (blockInstructions block)
  _ -> False
  where
    isLoad (Instruction _ operation) = case operation of
      Load {} -> True
      _ -> False

-- | The target and the shape of a stub: a function that only loads values and
-- gives them to one direct tail call. Almost half of the functions of a
-- module are such entries of closures and frames, and they have few shapes.
stubShape :: Map Symbol Signature -> Function -> Maybe (Symbol, StubShape)
stubShape signatures function
  | [block] <- functionBlocks function,
    TailCall target arguments <- blockTerminator block,
    functionConvention function == AihcConvention,
    null (functionResults function),
    null (blockParameters block),
    -- The register allocator gives another weight to a cold block, and the
    -- shape does not contain this property.
    not (blockCold block),
    maybe True ((== AihcConvention) . signatureConvention) (Map.lookup target signatures) =
      let parameters = functionParameters function
          number numbers operand = case operand of
            OperandVar var -> Map.lookup var numbers
            OperandLiteral _ -> Nothing
          go !numbers loads [] = do
            passed <- mapM (number numbers) arguments
            Just (target, StubShape (map snd parameters) (reverse loads) passed (Map.elems numbers))
          go !numbers loads (instruction : rest) = case instruction of
            Instruction [result] (Load ty address alignment) -> do
              base <- number numbers (addressBase address)
              go (Map.insert result (Map.size numbers) numbers) (StubLoad base ty address {addressBase = OperandLiteral LitNull} alignment : loads) rest
            _ -> Nothing
       in go (Map.fromList (zip (map fst parameters) [0 ..])) [] (blockInstructions block)
  | otherwise = Nothing

-- | The statements of a stub before its jump, when all its values fit in
-- registers.
--
-- The register allocator gives a value one register for its full life. A
-- supplied value can hold the register of a stored value up to the jump.
-- Then the allocator loads the stored value into another register, and the
-- jump moves it. Here, the loads and the moves are one group in one order,
-- so each value goes directly into its argument register.
stubBody :: (Eq register) => NativeBackend statement register error -> Map Symbol Signature -> Function -> StubShape -> Maybe [statement]
stubBody backend signatures function (StubShape parameters loads arguments _)
  | parameterCount <= length registers,
    length arguments <= length registers,
    -- An address with a large offset can need the cycle scratch register on
    -- arm64. A small offset does not, also if it is negative or not aligned.
    and [base < parameterCount && abs (addressByteOffset wordBytes address) < 4096 | StubLoad base _ address _ <- loads],
    -- One load for each stored value, and one argument for each load.
    List.sort (filter (>= parameterCount) arguments) == map fst numberedLoads =
      Just (releaseStatements backend (concatMap emit (ordered (moves <> stored))))
  | otherwise = Nothing
  where
    registers = nbAihcArgumentRegisters backend
    parameterCount = length parameters
    incoming = IntMap.fromList (zip [0 .. parameterCount - 1] registers)
    destinations = IntMap.fromList [(argument, register) | (argument, register) <- zip arguments registers, argument >= parameterCount]
    numberedLoads = zip [parameterCount ..] loads
    moves =
      [ StubMove destination source
      | (argument, destination) <- zip arguments registers,
        Just source <- [IntMap.lookup argument incoming],
        source /= destination
      ]
    -- The loads keep their order, so a backend can join two of them.
    stored =
      [ StubLoadInto destination ty source (addressByteOffset wordBytes address)
      | (number, StubLoad base ty address _) <- numberedLoads,
        Just destination <- [IntMap.lookup number destinations],
        Just source <- [IntMap.lookup base incoming]
      ]
    ordered pending = case pending of
      [] -> []
      first : _ -> case break (isReady pending) pending of
        (before, ready : after) -> ready : ordered (before <> after)
        -- Each destination is the source of another entry. The entries are
        -- then cycles that have no entry in common. The scratch register
        -- breaks one cycle, and it is free again at the end of that cycle.
        (_, []) -> StubMove scratch (destinationOf first) : ordered (map (readFrom (destinationOf first)) pending)
    isReady pending entry = length [() | other <- pending, sourceOf other == destinationOf entry] == (if sourceOf entry == destinationOf entry then 1 else 0)
    scratch = nbCycleScratch backend
    destinationOf entry = case entry of
      StubMove destination _ -> destination
      StubLoadInto destination _ _ _ -> destination
    sourceOf entry = case entry of
      StubMove _ source -> source
      StubLoadInto _ _ source _ -> source
    readFrom saved entry
      | sourceOf entry /= saved = entry
      | otherwise = case entry of
          StubMove destination _ -> StubMove destination scratch
          StubLoadInto destination ty _ offset -> StubLoadInto destination ty scratch offset
    emit entry = case entry of
      StubMove destination source -> nbMove backend destination source
      StubLoadInto destination ty source offset -> nbLoad backend (baseIn source) ty (OperandVar baseVar) offset destination
    baseVar = Var "base"
    -- The load reads only the register of its base from the context.
    baseIn register =
      Ctx
        { ctxPlatform = nbPlatform backend,
          ctxFunction = function,
          ctxLayout =
            Layout
              { layoutRegisters = Map.singleton baseVar register,
                layoutSlots = Map.empty,
                layoutSaved = [],
                layoutColdSaves = IntMap.empty,
                layoutAllocs = Map.empty,
                layoutSize = 0,
                layoutFramed = False,
                layoutBlockFrames = Nothing
              },
          ctxLabels = Map.empty,
          ctxDirectCalls = Map.empty,
          ctxBlockParameters = MonoidMap.empty,
          ctxSignatures = signatures,
          ctxIncomingOverflow = 0,
          ctxReads = MonoidMap.empty,
          ctxRotations = Map.empty,
          ctxFusions = Map.empty,
          ctxNonNullCode = Set.empty,
          ctxSlotBias = 0
        }
