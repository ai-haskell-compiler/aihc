{-# LANGUAGE OverloadedStrings #-}

-- | The helper functions that the lowering calls: their signatures and
-- their requests.
module Aihc.Lir.Lower.Helper
  ( helperSymbol,
    replayShapeName,
    applyFrameInfoSymbol,
    requireHelper,
    sharedWithEnumeration,
    runtimeShapeHelpers,
    helperShape,
    helperWord,
    firstWordType,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (FrameWord (..), LowerTarget (..))
import Aihc.Lir.Lower.Layout (ApplyShape, applyShapeName)
import Aihc.Lir.Lower.Monad (Helper (..), LowerM, Typed (..), UnitState (..), contextTypes, emitValue, getsUnit, modifyUnit, targetM)
import Aihc.Lir.Syntax
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

helperSymbol :: Helper -> Symbol
helperSymbol helper =
  Symbol $ case helper of
    HelperEval -> "aihc_lir_eval"
    HelperEvalSlow -> "aihc_lir_eval_slow"
    HelperEvaluated -> "aihc_lir_evaluated"
    HelperEvalSingleEntry -> "aihc_lir_eval_single_entry"
    HelperCpsUpdate -> "aihc_lir_cps_update"
    HelperResume -> "aihc_lir_resume"
    HelperExit -> "aihc_lir_exit"
    HelperCStringLength -> "aihc_lir_cstring_length"
    HelperContinue shape -> "aihc_lir_continue_" <> shapeName shape
    HelperApply groups -> "aihc_lir_apply_" <> groupsName groups
    HelperApplyFrame groups -> "aihc_lir_apply_frame_" <> groupsName groups
    HelperContinueSlot -> "aihc_lir_continue_slot"
    HelperApplySlot -> "aihc_lir_apply_slot"
    HelperCollectReplay shape -> "aihc_lir_collect_replay_" <> wordsName shape
    HelperReplayEntry shape -> "aihc_lir_replay_entry_" <> wordsName shape
    HelperReplayClosure -> "aihc_lir_replay_enter"
    HelperForce update shape ->
      "aihc_lir_force_"
        <> (case update of EvalUpdate -> ""; _ -> "single_")
        <> wordsName shape
    HelperPushEval shape -> "aihc_lir_push_eval_" <> wordsName shape
  where
    wordsName shape = replayShapeName [(ty, True) | ty <- shape]

shapeName :: [Type] -> Text
shapeName = T.pack . map letter
  where
    letter ty = if ty == Ptr then 'p' else 'i'

-- | A root is @p@, another pointer is @a@, a code address is @c@, and
-- every other type has its own letter.
replayShapeName :: [(Type, Bool)] -> Text
replayShapeName shape = if null shape then "v" else T.pack (map letter shape)
  where
    letter (ty, root) = case ty of
      Ptr -> if root then 'p' else 'a'
      Code -> 'c'
      I1 -> 'b'
      I8 -> 'h'
      I16 -> 's'
      I32 -> 'w'
      I64 -> 'i'
      F32 -> 'f'
      F64 -> 'd'

-- | One group keeps the name of its shape. Several groups separate their
-- shapes with underscores and name an empty group @v@, so the two forms
-- cannot give the same name.
groupsName :: [ApplyShape] -> Text
groupsName groups =
  case groups of
    [shape] -> applyShapeName shape
    _ -> T.intercalate "_" (map groupName groups)
  where
    groupName shape = if null shape then "v" else applyShapeName shape

-- | The info table of the frame an over-saturated application pushes for
-- the given argument groups.
applyFrameInfoSymbol :: [ApplyShape] -> Symbol
applyFrameInfoSymbol groups = Symbol ("aihc_lir_apply_frame_" <> groupsName groups <> "_info")

requireHelper :: Helper -> LowerM Symbol
requireHelper helper = do
  let symbol = helperSymbol helper
  target <- targetM
  enumerated <- getsUnit unitEnumerated
  case if enumerated && not (sharedWithEnumeration helper) then Nothing else sharedHelperSignature target helper of
    Just signature ->
      modifyUnit $ \unit ->
        unit
          { unitExterns = Map.insert symbol signature (unitExterns unit),
            -- A signature of the unit comes before an extern.
            unitCallSignatures = if Map.member symbol (unitSignatures unit) then unitCallSignatures unit else Map.insert symbol signature (unitCallSignatures unit)
          }
    Nothing ->
      modifyUnit $ \unit ->
        unit
          { unitHelpers = Set.insert helper (unitHelpers unit),
            unitSignatures = Map.insert symbol (helperSignature target helper) (unitSignatures unit),
            unitCallSignatures = Map.insert symbol (helperSignature target helper) (unitCallSignatures unit)
          }
  pure symbol

-- | A helper that runs Haskell code takes the context first. The resumption
-- of the scheduler takes the capability and its resumption. The exit
-- function takes no parameter.
helperSignature :: LowerTarget -> Helper -> Signature
helperSignature target helper = case helper of
  HelperEval -> running [Ptr, Ptr]
  HelperEvalSlow -> running [Ptr, Ptr]
  HelperEvaluated -> running [Ptr, Ptr]
  HelperEvalSingleEntry -> running [Ptr, Ptr]
  HelperCpsUpdate -> running [Ptr, Ptr, Ptr]
  HelperResume -> signature [Ptr, Ptr] []
  HelperContinue shape -> running (Ptr : shape)
  HelperApply groups -> running (Ptr : Ptr : map fst (concat groups))
  -- The frame stores its parent and the values of the groups. The applied
  -- function arrives after them.
  HelperApplyFrame groups -> running (Ptr : map fst (concat groups) <> [Ptr])
  HelperExit -> signature [] []
  HelperContinueSlot -> running [Ptr, I64]
  HelperApplySlot -> running [Ptr, Ptr, I64]
  -- The arguments of the function come first, so they can stay where the
  -- function received them. The code of the function, its static reference
  -- table, the words, and the replay info table follow them.
  HelperCollectReplay shape -> running (shape <> [Code, Ptr, I64, Ptr])
  HelperReplayEntry _ -> running []
  HelperReplayClosure -> running [Ptr, Ptr]
  HelperForce _ shape -> running (Ptr : firstWordType target : shape)
  HelperPushEval shape -> running (Ptr : firstWordType target : shape)
  HelperCStringLength -> Signature [Ptr] [I64] CConvention
  where
    signature parameters results = Signature parameters results AihcConvention
    running parameters = signature (contextTypes <> parameters) []

-- | The runtime Lir unit defines these fixed signatures.
sharedHelperSignature :: LowerTarget -> Helper -> Maybe Signature
sharedHelperSignature target helper =
  case helper of
    HelperExit -> Nothing
    HelperContinue shape | not (common shape) -> Nothing
    HelperApply [shape] | commonApply shape -> Just (helperSignature target helper)
    HelperApply _ -> shaped
    HelperApplyFrame _ -> Nothing
    HelperCollectReplay _ -> shaped
    HelperReplayEntry _ -> shaped
    HelperForce _ _ -> shaped
    HelperPushEval _ -> Nothing
    HelperEvaluated -> Nothing
    _ -> Just (helperSignature target helper)
  where
    common shape = shape `elem` [[], [Ptr], [I64]]
    commonApply shape = shape `elem` [[], [(Ptr, True)], [(I64, False)]]
    shaped
      | helper `Set.member` runtimeShapeHelpers = Just (helperSignature target helper)
      | otherwise = Nothing

-- | Whether a program with an enumeration uses the copy of the runtime unit.
-- An application there enters a closure through the functions of the program,
-- and the runtime unit has no enumeration. Thus the program has its own copy
-- of the applications in 'runtimeApplyGroups'.
sharedWithEnumeration :: Helper -> Bool
sharedWithEnumeration helper = case helper of
  HelperApply _ -> helper `Set.notMember` runtimeShapeHelpers
  _ -> True

-- | The helpers that push a frame or replay a function with a usual number
-- of words, and the frequent applications. The runtime unit has the only copy
-- of each of them, and
-- 'runtimeLirUnit' makes the code. Each word has the type 'Ptr'. A helper of
-- another shape stays in the module that uses it. A target with 64-bit
-- pointers needs the local copies only above the limit, because
-- 'helperShape' gives each word the type 'Ptr' there.
runtimeShapeHelpers :: Set Helper
runtimeShapeHelpers =
  Set.fromList $
    [make (replicate count Ptr) | count <- [0 .. runtimeShapeLimit], make <- [HelperForce EvalUpdate, HelperCollectReplay, HelperReplayEntry]]
      <> map HelperApply runtimeApplyGroups

-- | The argument groups of the frequent applications. Each argument is a
-- root, or the first arguments are addresses, as in an application of a
-- function to a string literal. The runtime files give the applications to
-- no argument, one root, and one integer. The frames that these helpers push
-- are private to the runtime unit. A module with its own apply helper has
-- its own frames.
runtimeApplyGroups :: [[ApplyShape]]
runtimeApplyGroups =
  [replicate count root | count <- [2 .. grinApplyGroupLimit]]
    <> [replicate addresses address <> replicate roots root | addresses <- [1, 2], roots <- [0, 1]]
  where
    root = [(Ptr, True)]
    address = [(Ptr, False)]

-- | The most words of a helper that the runtime unit has. In the @aihc@
-- program at @-O1@, 97% of the code of these helpers is within this limit.
runtimeShapeLimit :: Int
runtimeShapeLimit = 48

-- | The types that a helper of 'runtimeShapeHelpers' uses for values of the
-- given types. A pointer and an integer of 64 bits use the same registers and
-- the same slots on a target with 64-bit pointers. Thus one helper serves
-- each mix of them, and the callers convert the integers. See 'helperWord'.
-- WebAssembly checks the types of a call and has pointers of 32 bits, so
-- the types stay as they are there. Only the shapes without an integer then
-- use the copy of the runtime unit.
helperShape :: LowerTarget -> [Type] -> [Type]
helperShape target
  | lowerWordSize target == 8 = map (\ty -> if ty == I64 then Ptr else ty)
  | otherwise = id

-- | A value as an argument of a helper with a 'helperShape'.
helperWord :: LowerTarget -> Typed -> LowerM Operand
helperWord target value
  | typedType value == I64, helperShape target [I64] == [Ptr] = typedOperand <$> emitValue "word" Ptr (PtrFromInt (typedOperand value))
  | otherwise = pure (typedOperand value)

-- | The type of the first word of a frame.
firstWordType :: LowerTarget -> Type
firstWordType target = case lowerFrameWord target of
  FrameWordCode -> Code
  FrameWordInfo -> Ptr
