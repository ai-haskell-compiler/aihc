{-# LANGUAGE OverloadedStrings #-}

-- | The checks of a value before a case: evaluation, and the constructor of
-- the value.
module Aihc.Lir.Lower.Check
  ( evalWith,
    headerFormOf,
    evaluatedChecks,
    alternativesObject,
    checkThunkFields,
    bindCaseAlternative,
    objectTagChecks,
    enterThunkChecks,
    headerMatches,
    pointerTagChecks,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Gc (ThunkLayout (..))
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Layout (constructorPointerTag, headerNumberShift, headerPointerTag, headerTagBit, infoNeedsEvalByte, needsEvalFollow, repType, runtimeObjectNode, runtimeObjectThunk)
import Aihc.Lir.Lower.Env (ConstructorStage (..), LowerEnv (..), RuntimeInfoKey (..))
import Aihc.Lir.Lower.Program (constructorSwitchThreshold, tableCompareLimit)
import Aihc.Lir.Lower.Monad (Context (..), Helper (..), LowerM, Typed (..), ValueEnv, beginBlock, beginColdBlock, branchWith, coerceTo, currentContext, emit, emitValue, freshLabel, pointerTagsM, runningArguments, terminate, varBase)
import Aihc.Lir.Lower.Helper (requireHelper)
import Aihc.Lir.Lower.Object (headerForm, headerIsTagWord, infoHeader, loadConstructorIndex, loadField, loadHeapLimit, loadInfoByte, loadPointerTag, loadSlot, loadSlotDependent, maskPointer, pointerAddress)
import Aihc.Lir.Lower.Transfer (continueTagged, continueTransfer)
import Aihc.Lir.Lower.Info (nodePayloadShift)
import Aihc.Lir.Syntax
import Control.Monad (forM, unless)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Evaluate a value with a helper of the runtime.
evalWith :: Helper -> Operand -> Operand -> LowerM ()
evalWith helper value continuation = do
  eval <- requireHelper helper
  running <- runningArguments
  terminate (TailCall eval (running <> [value, continuation]))

-- | The bits of the state and the kind of a header word, and the bit of a tag
-- word.
headerFormOf :: Typed -> LowerM Typed
headerFormOf headerWord = emitValue "header_form" I64 (Binary And I64 (typedOperand headerWord) (OperandLiteral (LitInt (headerForm 3 3))))

-- | 'compileEvaluated' for an object with the given header word and its
-- 'headerFormOf'.
evaluatedChecks :: Typed -> Typed -> Operand -> Operand -> LowerM ()
evaluatedChecks headerWord form value continuation = do
  followLabel <- freshLabel "eval_follow"
  plainLabel <- freshLabel "eval_plain"
  retagLabel <- freshLabel "eval_retag"
  otherLabel <- freshLabel "eval_other"
  addressLabel <- freshLabel "eval_address"
  tableLabel <- freshLabel "eval_table"
  evaluated <- emitValue "evaluated" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 1 runtimeObjectThunk))))
  terminate (Branch (typedOperand evaluated) (Target followLabel []) (Target plainLabel []))
  beginBlock followLabel []
  emit [] (Fence Acquire)
  word <- loadSlotDependent HeapRegion "word" Ptr value 8
  continueTagged (typedOperand word) continuation otherLabel
  beginBlock plainLabel []
  plain <- emitValue "plain" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 0 runtimeObjectNode))))
  terminate (Branch (typedOperand plain) (Target retagLabel []) (Target addressLabel []))
  beginBlock retagLabel []
  shifted <- emitValue "tag_shifted" I64 (Binary ShrU I64 (typedOperand headerWord) (OperandLiteral (LitInt (toInteger headerNumberShift))))
  tag <- emitValue "tag" I64 (Binary And I64 (typedOperand shifted) (OperandLiteral (LitInt headerPointerTag)))
  retagged <- emitValue "tagged" Ptr (PtrAdd value (typedOperand tag))
  branchWith (continueTransfer continuation [retagged])
  -- An indirection has the address of its info table.
  beginBlock addressLabel []
  isTagWord <- headerIsTagWord (typedOperand headerWord)
  terminate (Branch isTagWord (Target otherLabel []) (Target tableLabel []))
  beginBlock tableLabel []
  header <- emitValue "header" Ptr (PtrFromInt (typedOperand headerWord))
  needsEval <- loadInfoByte "needs_eval" (typedOperand header) infoNeedsEvalByte
  follows <- emitValue "follows" I1 (Compare Eq I64 (typedOperand needsEval) (OperandLiteral (LitInt needsEvalFollow)))
  terminate (Branch (typedOperand follows) (Target followLabel []) (Target otherLabel []))
  beginColdBlock otherLabel []
  evalWith HelperEvalSlow value continuation

-- | The scrutinee for the tests and the fields of tag alternatives. A pointer
-- to a closure has a pointer tag, and these alternatives use the address
-- without it.
alternativesObject :: [GrinAlt] -> Typed -> LowerM Typed
alternativesObject alternatives typed
  | or [True | GrinTagAlt GrinClosure {} <- map grinAltCon alternatives] = Typed <$> pointerAddress (typedOperand typed) <*> pure Ptr
  | otherwise = pure typed

-- | Test that no thread claimed or updated a thunk before the code loaded its
-- fields. Without an owner word, the owner or the value replaces the first
-- field. The writer takes the state Claiming before it writes the field, thus
-- a header without a claim after the loads shows that the loads are correct.
-- The last argument gives the label for a thunk that changed, and the code of
-- that label. A thunk of 'envUnclaimedThunks' needs no test.
checkThunkFields :: LowerEnv -> FunctionName -> Operand -> LowerM (Label, LowerM ()) -> LowerM ()
checkThunkFields env name object stale
  | envThunkLayout env == OwnerWord || Set.member name (envUnclaimedThunks env) = pure ()
  | otherwise = do
      emit [] (Fence Acquire)
      word <- loadSlotDependent HeapRegion "header_word" I64 object 0
      form <- headerFormOf word
      unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 0 runtimeObjectThunk))))
      (staleLabel, staleCode) <- stale
      loadedLabel <- freshLabel "thunk_loaded"
      terminate (Branch (typedOperand unclaimed) (Target loadedLabel []) (Target staleLabel []))
      staleCode
      beginBlock loadedLabel []

-- | The environment of an alternative: its fields, loaded from the
-- scrutinee when the alternative uses them.
bindCaseAlternative :: ThunkLayout -> GrinAlt -> Typed -> ValueEnv -> LowerM ValueEnv
bindCaseAlternative layout alternative typed env' =
  case grinAltCon alternative of
    GrinDataAlt _ constructorIndex -> do
      tags <- pointerTagsM
      let live = freeExprVars (grinAltRhs alternative)
          tag = if tags then constructorPointerTag constructorIndex else 0
      bound <- forM [(index, field) | (index, field) <- zip [0 :: Int ..] (grinAltBinders alternative), field `Set.member` live] $ \(index, field) -> do
        let ty = repType (grinVarRuntimeRep field)
        value <- loadSlot HeapRegion (varBase field) ty (typedOperand typed) (toInteger (8 * (index + 1)) - tag)
        pure (field, value)
      pure (Map.fromList bound `Map.union` env')
    GrinTagAlt tag -> do
      let live = freeExprVars (grinAltRhs alternative)
          shift = nodePayloadShift layout tag (length (grinAltBinders alternative))
      bound <- forM [(index, field) | (index, field) <- zip [0 :: Int ..] (grinAltBinders alternative), field `Set.member` live] $ \(index, field) -> do
        value <- loadField HeapRegion (varBase field) (grinVarRuntimeRep field) (typedOperand typed) (toInteger (8 * (index + 1 + shift)))
        pure (field, value)
      pure (Map.fromList bound `Map.union` env')
    GrinLitAlt _ -> pure env'
    GrinDefaultAlt -> do
      bound <- forM (grinAltBinders alternative) $ \field -> do
        value <- coerceTo (repType (grinVarRuntimeRep field)) typed
        pure (field, value)
      pure (Map.fromList bound `Map.union` env')

-- | Go to the label of the tag of a thunk or of a closure. The object has
-- the address without a pointer tag. Few tables compare the header, which is
-- different from each table when a thread claimed the thunk. More tables use
-- the number of the tag, which is in the table when the program has an
-- enumeration. A tag without a table has no object.
objectTagChecks :: LowerEnv -> Operand -> [(GrinNodeTag, Label)] -> Label -> LowerM ()
objectTagChecks env object tests fallback = do
  word <- loadSlot HeapRegion "header_word" I64 object 0
  if length (objectTagSymbols env tests) <= tableCompareLimit || isNothing (envEnumeration env)
    then headerTagChecks env word tests fallback
    else do
      bits <- emitValue "claim_bits" I64 (Binary And I64 (typedOperand word) (OperandLiteral (LitInt (3 + headerTagBit))))
      unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand bits) (OperandLiteral (LitInt headerTagBit)))
      numbered <- freshLabel "numbered"
      terminate (Branch (typedOperand unclaimed) (Target numbered []) (Target fallback []))
      beginBlock numbered []
      headerTagChecks env word tests fallback

-- | The tests of a function that enters thunks. The object has no pointer
-- tag. The function is a safepoint for each object, because a site of an
-- evaluation does not test the heap limit. A loop that reads an evaluated
-- thunk again and again can have no other safepoint. A thunk that no thread
-- claimed goes to its entry. Each other object ends the evaluation. The function that enters all thunks has a copy
-- of that code, because many evaluations get an object that has a value.
enterThunkChecks :: LowerEnv -> Bool -> Operand -> Operand -> [(GrinNodeTag, Label)] -> Label -> LowerM ()
enterThunkChecks env entersAll object continuation tests fallback = do
  runLabel <- freshLabel "enter_run"
  pauseLabel <- freshLabel "enter_pause"
  thunkLabel <- freshLabel "enter_thunk"
  otherLabel <- freshLabel "enter_other"
  context <- currentContext
  heapLimit <- loadHeapLimit context
  heapFits <- emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
  terminate (Branch (typedOperand heapFits) (Target runLabel []) (Target pauseLabel []))
  beginColdBlock pauseLabel []
  evalWith HelperEvalSlow object continuation
  beginBlock runLabel []
  word <- loadSlotDependent HeapRegion "header_word" I64 object 0
  form <- headerFormOf word
  unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 0 runtimeObjectThunk))))
  terminate (Branch (typedOperand unclaimed) (Target thunkLabel []) (Target otherLabel []))
  beginBlock otherLabel []
  if entersAll
    then branchWith (evaluatedChecks word form object continuation)
    else terminate (Jump (Target fallback []))
  beginBlock thunkLabel []
  headerTagChecks env word tests fallback

-- | The info tables of the tags that a case tests, with the labels.
objectTagSymbols :: LowerEnv -> [(GrinNodeTag, Label)] -> [(Symbol, Label)]
objectTagSymbols env tests = [(symbol, label) | (infos, label) <- distinct Set.empty tables, symbol <- infos]
  where
    tables = [(infos, label) | (tag, label) <- tests, infos@(_ : _) <- [tagInfos tag]]
    -- The merge of functions can give one tag to two alternatives.
    distinct _ [] = []
    distinct seen (entry@(infos, _) : rest)
      | Set.member (take 1 infos) seen = distinct seen rest
      | otherwise = entry : distinct (Set.insert (take 1 infos) seen) rest
    tagInfos tag =
      case tag of
        GrinThunk name -> Map.findWithDefault [] (name, Nothing) (envTagInfos env)
        GrinClosure name layouts -> Map.findWithDefault [] (name, Just (length layouts)) (envTagInfos env)
        GrinConstructor {} -> []

-- | Go to the label of a header word. See 'objectTagChecks'. When the tests
-- are many, no thread claimed the object.
headerTagChecks :: LowerEnv -> Typed -> [(GrinNodeTag, Label)] -> Label -> LowerM ()
headerTagChecks env word tests fallback =
  if length symbols <= tableCompareLimit || isNothing (envEnumeration env)
    then compareTables word symbols
    else do
      number <- emitValue "tag_number" I64 (Binary ShrU I64 (typedOperand word) (OperandLiteral (LitInt (toInteger headerNumberShift))))
      terminate (Switch I64 (typedOperand number) [SwitchCase value (Target label []) | (value, label) <- numbers] (Just (Target fallback [])))
  where
    symbols = objectTagSymbols env tests
    numbers = [(header `div` 2 ^ headerNumberShift, label) | (symbol, label) <- symbols, Just header <- [Map.lookup symbol (envHeaderWords env)]]
    compareTables header checks =
      case checks of
        [] -> terminate (Jump (Target fallback []))
        (symbol, label) : rest -> do
          matches <- headerMatches env header symbol
          next <- if null rest then pure fallback else freshLabel "check"
          terminate (Branch (typedOperand matches) (Target label []) (Target next []))
          unless (null rest) $ do
            beginBlock next []
            compareTables header rest

-- | Whether a header word is the one of a new object of an info table.
headerMatches :: LowerEnv -> Typed -> Symbol -> LowerM Typed
headerMatches env word symbol = case infoHeader env symbol of
  Typed own I64 -> emitValue "matches" I1 (Compare Eq I64 (typedOperand word) own)
  Typed own _ -> do
    header <- emitValue "header" Ptr (PtrFromInt (typedOperand word))
    emitValue "matches" I1 (Compare Eq Ptr (typedOperand header) own)

-- | Go to the label of the constructor of a value, by the tag of its
-- pointer. The second argument has each constructor that can get here, if the
-- case names all of them. A pointer with tag seven has a constructor with an
-- index of six or more, and its table gives the index.
pointerTagChecks :: LowerEnv -> Operand -> Maybe [Int] -> [(Text, Int, Label)] -> Label -> LowerM ()
pointerTagChecks env object possible tests fallback
  | length tests >= constructorSwitchThreshold = do
      tag <- loadPointerTag object
      withLargeLabel $ \large ->
        terminate (Switch I64 (typedOperand tag) [SwitchCase value (Target label []) | (value, label) <- small <> large] (Just (Target fallback [])))
  | otherwise = withLargeLabel (\large -> go possibleTags (small <> large))
  where
    small = [(constructorPointerTag index, label) | (_, index, label) <- tests, constructorPointerTag index /= headerPointerTag]
    larger = [(name, index, label) | (name, index, label) <- tests, constructorPointerTag index == headerPointerTag]
    possibleTags = map constructorPointerTag <$> possible
    -- The low three bits of the number are the pointer tag.
    numberGroupShift = toInteger headerNumberShift + 3
    withLargeLabel dispatch
      | null larger = dispatch []
      | otherwise = do
          largeLabel <- freshLabel "large_index"
          () <- dispatch [(headerPointerTag, largeLabel)]
          beginBlock largeLabel []
          if isJust (envEnumeration env)
            then do
              -- The number of the constructor is in the header. A constructor
              -- without a number has no object.
              header <- loadSlot HeapRegion "header_word" I64 object (negate headerPointerTag)
              number <- emitValue "constructor_number" I64 (Binary ShrU I64 (typedOperand header) (OperandLiteral (LitInt numberGroupShift)))
              let cases =
                    [ SwitchCase (word `div` 2 ^ numberGroupShift) (Target label [])
                    | (name, _, label) <- larger,
                      Just symbol <- [Map.lookup (ConstructorRuntimeInfo name SaturatedConstructor) (envInfoSymbols env)],
                      Just word <- [Map.lookup symbol (envHeaderWords env)]
                    ]
              terminate (if null cases then Jump (Target fallback []) else Switch I64 (typedOperand number) cases (Just (Target fallback [])))
            else do
              index <- loadConstructorIndex env headerPointerTag object
              terminate (Switch I64 (typedOperand index) [SwitchCase (toInteger constructorIndex) (Target label []) | (_, constructorIndex, label) <- larger] (Just (Target fallback [])))
    go _ [] = terminate (Jump (Target fallback []))
    go tags ((value, label) : rest) = do
      let others = Set.toList . Set.delete value . Set.fromList <$> tags
      matches <- tagTest value others
      next <- if null rest then pure fallback else freshLabel "check"
      terminate (Branch (typedOperand matches) (Target label []) (Target next []))
      unless (null rest) $ do
        beginBlock next []
        go others rest
    -- One bit is sufficient when it is different in each other tag that can
    -- get here.
    tagTest value others
      | Just known <- others,
        single : _ <- [candidate | candidate <- [1, 2, 4], all (\other -> hasBit candidate other /= hasBit candidate value) known] = do
          masked <- maskPointer "tag_bit" single object
          emitValue "matches" I1 (Compare (if hasBit single value then Ne else Eq) I64 (typedOperand masked) (OperandLiteral (LitInt 0)))
      | otherwise = do
          tag <- loadPointerTag object
          emitValue "matches" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt value)))
    hasBit single value = odd (value `div` single)
