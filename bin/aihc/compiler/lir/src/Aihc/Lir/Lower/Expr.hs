{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The lowering of GRIN expressions and bindings.
module Aihc.Lir.Lower.Expr
  ( isCompactResult,
    compileExpr,
  )
where

import Aihc.Fc.Fold (isCheapPrimitive)
import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Cps (Enumeration (..))
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (HostKind (..), LowerError (..), LowerTarget (..), ModuleSettings (..))
import Aihc.Lir.Lower.Layout (closurePointerTag, headerPointerTag, infoBackendEntryIndex, infoNeedsEvalByte, infoObjectKindByte, infoRemainingArityByte, needsEvalFollow, normalizedLiteralInteger, repType, runtimeObjectBlackholeQueue, runtimeObjectClosure, runtimeObjectThread)
import Aihc.Lir.Lower.Env (ConstructorStage (..), LowerEnv (..), RuntimeInfoKey (..))
import Aihc.Lir.Lower.Program (constructorSwitchThreshold, inParameterOrder, thunkEntryCall)
import Aihc.Lir.Lower.Monad (Context (..), FunctionCtx (..), Helper (..), LowerM, LowerState (..), Typed (..), ValueEnv, beginBlock, beginColdBlock, branchWith, coerce, coerceTo, contextOperands, contextTypes, currentContext, emit, emitValue, envSettings, failWith, fresh, freshLabel, materialize, pointerTagsM, pointerValue, referenceConstructorInfo, runningArguments, setContext, targetM, terminate, varBase)
import Aihc.Lir.Lower.Helper (helperShape, helperWord, requireHelper)
import Aihc.Lir.Lower.Object (beginSafepoint, callRuntime, capabilityOperand, currentCapability, eraWords, headerTable, heapInfoTable, loadConstructorIndex, loadConstructorInfo, loadField, loadHeapContext, loadHeapLimit, loadInfoByte, loadInfoCode, loadObjectHeaderDependent, loadPointerTag, loadSlot, loadSlotDependent, storeContext, storeEra, storePauseTop, storeSlot, syncCapability, tagPointer)
import Aihc.Lir.Lower.Transfer (compileCpsPrimitive, continueTagged, continueTransfer, resumeTransfer)
import Aihc.Lir.Lower.Info (isFrameNode, nodeInfoSymbol, nodePayloadShift, nodePointerTag, programFrameWord, useSrt)
import Aihc.Lir.Lower.Instrument (countFuzzEdge)
import Aihc.Lir.Lower.Allocate (allocateNode, endReplay, escapeCollectWhen, initializeFields, nodeRegion, pushedFrameWords, reserveHeap, reserveStack)
import Aihc.Lir.Lower.Foreign (protectedForeignCall)
import Aihc.Lir.Lower.Primitive (bindVars, compilePrimitive, inlineAllocationWords)
import Aihc.Lir.Lower.Check (alternativesObject, bindCaseAlternative, checkThunkFields, enterThunkChecks, evalWith, headerMatches, objectTagChecks, pointerTagChecks)
import Aihc.Lir.Lower.Force (compileCpsUpdate, compileForceDispatch, compileForceEntry, enterClosure, enumeratedEntry, functionTarget)
import Aihc.Lir.Syntax
import Control.Monad (forM, forM_, unless, when, zipWithM)
import Control.Monad.Trans.State.Strict (modify')
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set

isCompactResult :: GrinExpr -> Bool
isCompactResult expression = case expression of
  GrinPrimitiveCall _ name _ ->
    name `elem` ["compactGetFirstBlock#", "compactGetNextBlock#", "compactFixupPointers#"]
  _ -> False

compileExpr :: FunctionCtx -> ValueEnv -> GrinExpr -> LowerM ()
compileExpr ctx env expression =
  case expression of
    GrinBind vars value body -> do
      let liveEnv = case value of
            GrinForeignCallExpr {} -> Map.restrictKeys env (freeExprVars expression)
            _ -> env
          -- A reservation ends the replay itself, after its check.
          onlyReads = case value of
            GrinConstant {} -> True
            GrinEnsureHeap {} -> True
            -- A second run of such a primitive gives the same result.
            GrinPrimitiveCall _ name _ -> isCheapPrimitive name
            GrinFetch tag _ -> not (isFrameNode (ctxEnv ctx) (GrinNode tag []))
            _ -> False
      unless onlyReads $ do
        reserveStack ctx expression
        endReplay
      -- Only a replay reservation reads the words. The scan reads all the code
      -- after the reservation, so the other reservations do not do it.
      case value of
        GrinEnsureHeap {} -> modify' (\state -> state {stateStackWanted = if isJust (stateReplay state) then pushedFrameWords (ctxEnv ctx) body else 0})
        _ -> pure ()
      env' <- compileBinding ctx liveEnv vars value
      compileExpr ctx env' body
    GrinStoreRec {} -> unsupported "store-rec without a heap reservation"
    GrinStoreRecUnchecked bindings body -> do
      when (any (isFrameNode (ctxEnv ctx) . snd) bindings) $
        unsupported "continuation frame in a recursive store group"
      endReplay
      allocated <- forM bindings $ \(var, node) -> do
        (object, _) <- allocateNode ctx env node
        tagged <- nodePointerTag (ctxEnv ctx) node >>= (`tagPointer` object)
        pure (var, object, tagged)
      let env' = Map.fromList [(var, tagged) | (var, _, tagged) <- allocated] `Map.union` env
      forM_ allocated $ \(var, object, _) ->
        for_ (lookup var bindings) (initializeFields ctx env' object Nothing)
      compileExpr ctx env' body
    GrinCpsEval update _ value continuation -> do
      valueOperand <- pointerValue ctx env value
      continuationOperand <- pointerValue ctx env continuation
      case update of
        -- With an enumeration, only the default alternative of a function
        -- that enters thunks has this mode.
        EvalUpdate
          | isJust (envEnumeration (ctxEnv ctx)) -> evalWith HelperEvaluated valueOperand continuationOperand
          | otherwise -> evalWith HelperEval valueOperand continuationOperand
        EvalSingleEntry -> evalWith HelperEvalSingleEntry valueOperand continuationOperand
        EvalEnter entry -> do
          enter <- functionTarget (ctxEnv ctx) entry
          context <- currentContext
          objectLabel <- freshLabel "eval_object"
          continueTagged valueOperand continuationOperand objectLabel
          beginBlock objectLabel []
          terminate (TailCall enter (contextOperands context <> inParameterOrder (ctxEnv ctx) entry [valueOperand, continuationOperand]))
    GrinCall _ name arguments -> do
      target <- functionTarget (ctxEnv ctx) name
      parameters <- maybe (failWith (LowerMissingFunction name)) pure (Map.lookup name (envFunctionParameters (ctxEnv ctx)))
      when (length parameters /= length arguments) $ failWith (LowerUnsupportedExpression ("call arity mismatch for " <> unFunctionName name))
      values <- mapM (materialize ctx env) arguments
      operands <- zipWithM coerce parameters values
      running <- runningArguments
      terminate (TailCall target (running <> inParameterOrder (ctxEnv ctx) name operands))
    GrinCpsPrimitiveCall runtimeRep name arguments continuation -> compileCpsPrimitive ctx env runtimeRep name arguments continuation
    GrinCpsApply _ function groups continuation -> do
      when (null groups || length groups > grinApplyGroupLimit) $
        unsupported "an application with no argument group or with too many argument groups"
      functionOperand <- pointerValue ctx env function
      continuationOperand <- pointerValue ctx env continuation
      values <- mapM (mapM (materialize ctx env)) groups
      let argumentShape value typed = (typedType typed, isPointerRuntimeRep (grinValueRuntimeRep value))
      let shapes = zipWith (zipWith argumentShape) groups values
          direct = case shapes of
            [shape] -> enumeratedEntry (ctxEnv ctx) shape
            _ -> Nothing
      apply <- requireHelper (HelperApply shapes)
      context <- currentContext
      -- A closure that takes exactly these groups is entered here, with one
      -- indirect call, so the call site has its own branch history. Any
      -- other function goes to the apply helper of the shape.
      tags <- pointerTagsM
      let arguments = contextOperands context <> (functionOperand : continuationOperand : map typedOperand (concat values))
          exactTag = closurePointerTag (length groups)
          callHelper = terminate (TailCall apply arguments)
          enter fast enterHeader = do
            enterLabel <- freshLabel "apply_enter"
            helperLabel <- freshLabel "apply_helper"
            terminate (Branch (typedOperand fast) (Target enterLabel []) (Target helperLabel []))
            beginColdBlock helperLabel []
            callHelper
            beginBlock enterLabel []
            case direct of
              Just entry -> enterClosure (ctxEnv ctx) context entry functionOperand continuationOperand (map typedOperand (concat values))
              Nothing -> do
                header <- enterHeader
                entry <- loadInfoCode "entry" (typedOperand header) infoBackendEntryIndex
                terminate
                  ( TailCallIndirect
                      (typedOperand entry)
                      arguments
                      (Signature (contextTypes <> (Ptr : Ptr : map typedType (concat values))) [] AihcConvention)
                  )
      if isJust (envEnumeration (ctxEnv ctx)) && isNothing direct
        then callHelper
        else if tags
        then
          -- A tag below seven on a function is the remaining arity of a
          -- closure. Thus the tag is sufficient for the test, and the enter
          -- block reads the header only for the entry. Tag seven has more
          -- than one meaning, so an application that needs it goes to the
          -- helper. 'grinApplyGroupLimit' permits no such application now.
          if exactTag < headerPointerTag
            then do
              tag <- loadPointerTag functionOperand
              fast <- emitValue "fast" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt exactTag)))
              enter fast (loadConstructorInfo exactTag functionOperand)
            else callHelper
        else do
          headerWord <- loadSlot AnyRegion "header_word" I64 functionOperand 0
          header <- heapInfoTable (ctxEnv ctx) (typedOperand headerWord)
          kind <- loadInfoByte "kind" (typedOperand header) infoObjectKindByte
          arity <- loadInfoByte "arity" (typedOperand header) infoRemainingArityByte
          closure <- emitValue "closure" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectClosure))))
          saturated <- emitValue "saturated" I1 (Compare Eq I64 (typedOperand arity) (OperandLiteral (LitInt (toInteger (length groups)))))
          fast <- emitValue "fast" I1 (Binary And I1 (typedOperand closure) (typedOperand saturated))
          enter fast (pure header)
    GrinContinue continuation values -> do
      continuationOperand <- pointerValue ctx env continuation
      typedValues <- mapM (materialize ctx env) values
      continueTransfer continuationOperand typedValues
    GrinCpsRaise exception continuation -> do
      exceptionOperand <- pointerValue ctx env exception
      continuationOperand <- pointerValue ctx env continuation
      capability <- currentCapability
      syncCapability capability
      resume <- callRuntime "aihc_raise" [Ptr, Ptr, Ptr] [Ptr] [capability, exceptionOperand, continuationOperand]
      resumeTransfer capability resume
    -- The exit function and the statistics read the context of the capability.
    GrinHalt _ -> do
      capability <- currentCapability
      syncCapability capability
      entry <- callRuntime "aihc_halt" [Ptr] [Code] [capability]
      terminate (TailCallIndirect entry [] (Signature [] [] AihcConvention))
    -- A POSIX process exits at once. A WASI P3 component records the
    -- status and halts, so the driver reports it when the capability returns.
    GrinExit status -> do
      statusOperand <- materialize ctx env status >>= coerce I64
      target <- targetM
      capability <- currentCapability
      syncCapability capability
      case lowerHost target of
        PosixHost -> do
          _ <- callRuntime "aihc_exit_process" [I64] [] [statusOperand]
          terminate (Trap "unreachable")
        Wasip3Host -> do
          _ <- callRuntime "aihc_set_exit_status" [Ptr, I64] [] [capability, statusOperand]
          entry <- callRuntime "aihc_halt" [Ptr] [Code] [capability]
          terminate (TailCallIndirect entry [] (Signature [] [] AihcConvention))
    GrinIfWhnf (GrinVarValue var) ready (GrinBind [frame] (GrinStoreUnchecked node) (GrinCpsEval update _ (GrinVarValue evaluated) (GrinVarValue continuation)))
      | isFrameNode (ctxEnv ctx) node,
        evaluated == var,
        continuation == frame ->
          compileForce ctx env var update node ready
    GrinCpsUpdate entry place node -> compileCpsUpdate ctx env entry place node
    GrinIfWhnf value ready slow -> compileIfWhnf ctx env value ready slow
    GrinCase scrutinee binder alternatives -> compileCase ctx env scrutinee binder alternatives
    GrinConstant {} -> unsupported "direct-style constant return after CPS"
    GrinStore {} -> unsupported "direct-style store return after CPS"
    GrinEnsureHeap {} -> unsupported "unbound heap reservation"
    GrinAllocate {} -> unsupported "unbound dynamic allocation"
    GrinSafepoint {} -> unsupported "unbound store safepoint"
    GrinStoreUnchecked {} -> unsupported "unbound unchecked store"
    GrinUpdate {} -> unsupported "direct-style update after CPS"
    GrinUpdateBlackhole {} -> unsupported "unbound blackhole update"
    GrinEval {} -> unsupported "direct-style eval after CPS"
    GrinFetch {} -> unsupported "unbound fetch after CPS"
    GrinPrimitiveCall {} -> unsupported "unbound primitive call after CPS"
    GrinApply {} -> unsupported "direct-style apply after CPS"
    GrinForward -> unsupported "forward outside a forwarding continuation"
    GrinThrow {} -> unsupported "throw"
    GrinCatch {} -> unsupported "catch"
    GrinForeignCallExpr {} -> unsupported "unbound foreign call after CPS"
  where
    unsupported = failWith . LowerUnsupportedExpression

-- | The needs_eval byte of the info table is zero for a value. Thus the
-- ready branch needs one load and one branch after the header. The
-- info-table address removes the evaluation bits of the header, and a
-- thunk under evaluation keeps its thunk table. Thus that thunk goes to
-- the slow branch. An evaluated thunk keeps its thunk table with bit
-- zero, and field zero is its value. A claimed thunk has bit zero too,
-- and field zero names its owner: a thread record or a blackhole queue.
-- A collection makes an indirection of neither, and it follows both
-- kinds of object. The check follows the indirections and the evaluated
-- thunks of a variable to their target, so the ready branch gets the
-- value and no continuation is allocated. That test is only on the path
-- of an object that is not a value.
-- The blocks of that test are cold, so a native backend puts them after
-- the hot code and the ready branch follows the check directly.
compileIfWhnf :: FunctionCtx -> ValueEnv -> GrinValue -> GrinExpr -> GrinExpr -> LowerM ()
compileIfWhnf ctx env value ready slow = compileIfWhnfWith ctx env value ready (\env' _ -> compileExpr ctx env' slow)

-- | A WHNF test whose slow branch the given action compiles, with the
-- variable of the value bound to its target. The slow branch also gets an
-- action that gives the header word and the info table of the value.
compileIfWhnfWith :: FunctionCtx -> ValueEnv -> GrinValue -> GrinExpr -> (ValueEnv -> LowerM (Typed, Typed) -> LowerM ()) -> LowerM ()
compileIfWhnfWith ctx env value ready slow = do
  object <- pointerValue ctx env value
  case (value, object) of
    (GrinVarValue var, OperandLiteral (LitSymbol symbol))
      | isJust (envEnumeration (ctxEnv ctx)), Set.member symbol (envStaticThunks (ctxEnv ctx)) -> compileStaticIfWhnf ctx env var object ready slow
    _ -> compileObjectIfWhnf ctx env value object ready slow

-- | The WHNF test of a static thunk in a program with an enumeration. The
-- address has no pointer tag, so the test reads the header. An evaluated
-- thunk gives its value here, and the code pushes no frame. The states of a
-- thunk and the fence are as in 'compileObjectIfWhnf'.
compileStaticIfWhnf :: FunctionCtx -> ValueEnv -> GrinVar -> Operand -> GrinExpr -> (ValueEnv -> LowerM (Typed, Typed) -> LowerM ()) -> LowerM ()
compileStaticIfWhnf ctx env var object ready slow = do
  ownerLabel <- freshLabel "eval_owner"
  readyLabel <- freshLabel "eval_ready"
  slowLabel <- freshLabel "eval_slow"
  headerWord <- loadSlotDependent HeapRegion "header_word" I64 object 0
  state <- emitValue "state" I64 (Binary And I64 (typedOperand headerWord) (OperandLiteral (LitInt 3)))
  claimed <- emitValue "claimed" I1 (Compare Eq I64 (typedOperand state) (OperandLiteral (LitInt 1)))
  terminate (Branch (typedOperand claimed) (Target ownerLabel []) (Target slowLabel []))
  beginBlock ownerLabel []
  emit [] (Fence Acquire)
  word <- loadSlotDependent HeapRegion "word" Ptr object 8
  tag <- loadPointerTag (typedOperand word)
  tagged <- emitValue "tagged" I1 (Compare Ne I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
  terminate (Branch (typedOperand tagged) (Target readyLabel []) (Target slowLabel []))
  beginBlock readyLabel []
  branchWith (compileExpr ctx (Map.insert var word env) ready)
  beginColdBlock slowLabel []
  branchWith (slow env (loadObjectHeaderDependent HeapRegion object))

-- | The WHNF test of any other value. See 'compileIfWhnfWith'.
compileObjectIfWhnf :: FunctionCtx -> ValueEnv -> GrinValue -> Operand -> GrinExpr -> (ValueEnv -> LowerM (Typed, Typed) -> LowerM ()) -> LowerM ()
compileObjectIfWhnf ctx env value object ready slow = do
  checkLabel <- freshLabel "eval_check"
  readyLabel <- freshLabel "eval_ready"
  slowLabel <- freshLabel "eval_slow"
  tags <- pointerTagsM
  -- Only a variable can take the target. Another value keeps the slow
  -- branch for an indirection. Without the fast paths of evaluation, a
  -- variable keeps the slow branch too. See 'moduleInlineForce'. With an
  -- enumeration, the slow branch calls a function that enters thunks, and
  -- that function also gives the target of an indirection.
  let follows = case value of
        GrinVarValue var | moduleInlineForce (envSettings (ctxEnv ctx)), isNothing (envEnumeration (ctxEnv ctx)) -> Just var
        _ -> Nothing
      direct = tags && isNothing follows
  -- A check that follows no target has one entry, so it needs no block. The
  -- parameter of the block would cost a copy of the pointer.
  current <-
    if direct
      then pure object
      else do
        parameter <- fresh "current"
        terminate (Jump (Target checkLabel [object]))
        beginBlock checkLabel [(parameter, Ptr)]
        pure (OperandVar parameter)
  -- The check reads the needs_eval byte through the header word without a
  -- mask. Only a thunk header carries the two low bits, and then the load
  -- reads a later byte of the thunk table, which is not zero. See
  -- 'infoConstructorIndexField'. Thus a header that passes the check has
  -- no bits, and the slow branch removes the bits itself.
  --
  -- With pointer tags, a pointer to a constructor or a function always has a
  -- tag, so the check reads no memory. A pointer without a tag goes to the
  -- cold blocks. The slow branch is also correct for the few runtime objects
  -- that are values and have no tag.
  (notValue, checkedHeader) <-
    if tags
      then do
        tag <- loadPointerTag current
        notValue <- emitValue "not_value" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
        pure (notValue, Nothing)
      else do
        headerWord <- loadSlotDependent HeapRegion "header_word" I64 current 0
        -- The table of a thunk has the byte of a thunk, with and without a
        -- claim.
        rawHeader <-
          if isJust (envEnumeration (ctxEnv ctx))
            then heapInfoTable (ctxEnv ctx) (typedOperand headerWord)
            else emitValue "header" Ptr (PtrFromInt (typedOperand headerWord))
        needsEval <- loadInfoByte "needs_eval" (typedOperand rawHeader) infoNeedsEvalByte
        notValue <- emitValue "not_value" I1 (Compare Ne I64 (typedOperand needsEval) (OperandLiteral (LitInt 0)))
        pure (notValue, Just headerWord)
  let env' = maybe env (\var -> Map.insert var (Typed current Ptr) env) follows
  case follows of
    Nothing -> case checkedHeader of
      Just headerWord -> terminate (Branch (typedOperand notValue) (Target slowLabel [typedOperand headerWord]) (Target readyLabel []))
      Nothing -> terminate (Branch (typedOperand notValue) (Target slowLabel []) (Target readyLabel []))
    Just _ -> do
      notValueLabel <- freshLabel "eval_not_value"
      followLabel <- freshLabel "eval_follow"
      terminate (Branch (typedOperand notValue) (Target notValueLabel []) (Target readyLabel []))
      thunkLabel <- freshLabel "eval_thunk"
      ownerLabel <- freshLabel "eval_owner"
      beginColdBlock notValueLabel []
      -- The cold blocks load the header again. A value of the check that
      -- a cold block reads stays live through the hot code after the
      -- check, and on a wide function that pushes other values to the
      -- stack. Another capability can only claim or update the thunk
      -- between the two loads, so the second load is also a correct state.
      (coldHeaderWord, coldHeader) <- loadObjectHeaderDependent HeapRegion current
      coldNeedsEval <- loadInfoByte "needs_eval" (typedOperand coldHeader) infoNeedsEvalByte
      isIndirection <- emitValue "indirection" I1 (Compare Eq I64 (typedOperand coldNeedsEval) (OperandLiteral (LitInt needsEvalFollow)))
      terminate (Branch (typedOperand isIndirection) (Target followLabel []) (Target thunkLabel []))
      beginColdBlock thunkLabel []
      tag <- emitValue "tag" I64 (Binary And I64 (typedOperand coldHeaderWord) (OperandLiteral (LitInt 3)))
      claimed <- emitValue "claimed" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 1)))
      let slowTarget = Target slowLabel [typedOperand coldHeaderWord]
      terminate (Branch (typedOperand claimed) (Target ownerLabel []) slowTarget)
      beginColdBlock ownerLabel []
      -- Another capability updates a thunk with release stores of field
      -- zero and then the header. The address of field zero does not depend
      -- on the header word, so the dependent load of the header does not
      -- order the load of field zero after it, and AArch64 can then give an
      -- older field zero. The acquire fence gives the order. Only a claimed
      -- or an evaluated thunk takes this block.
      emit [] (Fence Acquire)
      word <- loadSlotDependent HeapRegion "word" Ptr current 8
      when tags $ do
        wordTag <- loadPointerTag (typedOperand word)
        wordTagged <- emitValue "word_tagged" I1 (Compare Ne I64 (typedOperand wordTag) (OperandLiteral (LitInt 0)))
        wordLabel <- freshLabel "eval_word"
        terminate (Branch (typedOperand wordTagged) (Target checkLabel [typedOperand word]) (Target wordLabel []))
        beginColdBlock wordLabel []
      (_, wordInfo) <- loadObjectHeaderDependent HeapRegion (typedOperand word)
      wordKind <- loadInfoByte "word_kind" (typedOperand wordInfo) infoObjectKindByte
      isThread <- emitValue "thread" I1 (Compare Eq I64 (typedOperand wordKind) (OperandLiteral (LitInt runtimeObjectThread)))
      isQueue <- emitValue "queue" I1 (Compare Eq I64 (typedOperand wordKind) (OperandLiteral (LitInt runtimeObjectBlackholeQueue)))
      owned <- emitValue "owned" I1 (Binary Or I1 (typedOperand isThread) (typedOperand isQueue))
      terminate (Branch (typedOperand owned) slowTarget (Target checkLabel [typedOperand word]))
      beginColdBlock followLabel []
      next <- loadSlotDependent HeapRegion "next" Ptr current 8
      terminate (Jump (Target checkLabel [typedOperand next]))
  beginBlock readyLabel []
  branchWith (compileExpr ctx env' ready)
  if direct
    then do
      beginBlock slowLabel []
      branchWith (slow env' (loadObjectHeaderDependent HeapRegion current))
    else do
      slowHeaderWord <- fresh "header_word"
      beginBlock slowLabel [(slowHeaderWord, I64)]
      slowHeader <- headerTable (Typed (OperandVar slowHeaderWord) I64)
      branchWith (slow env' (pure slowHeader))

-- | A WHNF test whose slow branch pushes the frame of a continuation and
-- evaluates the value. The test and the ready branch stay in the function,
-- as 'compileIfWhnf' compiles them. When the value is a thunk that no
-- thread claimed and the frames fit in the stack chunk, the slow branch
-- pushes the frame of the continuation and the update frame, and enters
-- the thunk with one indirect call. Thus each force site has its own branch
-- history for the entry of the thunk. Any other value, and a push that
-- needs a new chunk, goes to a shared helper of the shape of the fields,
-- which pushes the frame and evaluates the value. Without
-- 'moduleInlineForce', each object of the slow branch goes to that helper.
compileForce :: FunctionCtx -> ValueEnv -> GrinVar -> GrinEvalUpdate -> GrinNode -> GrinExpr -> LowerM ()
compileForce ctx env var update node ready =
  compileIfWhnfWith ctx env (GrinVarValue var) ready $ \env' loadHeader -> do
    object <- pointerValue ctx env' (GrinVarValue var)
    -- The fields have the types that 'initializeFields' stores them with.
    fields <- mapM (materialize ctx env') (grinNodeFields node)
    info <- programFrameWord (ctxEnv ctx) <$> nodeInfoSymbol (ctxEnv ctx) node
    target <- targetM
    let shape = helperShape target (map typedType fields)
    helper <- requireHelper $ case update of
      EvalEnter _ -> HelperPushEval shape
      _ -> HelperForce update shape
    context <- currentContext
    -- Without the fast paths of evaluation, the helper does all the work.
    -- See 'moduleInlineForce'.
    case update of
      EvalEnter entry -> compileForceDispatch ctx entry context object info helper fields
      _ | moduleInlineForce (envSettings (ctxEnv ctx)) -> loadHeader >>= compileForceEntry update context object info helper fields
        | otherwise -> do
            words' <- mapM (helperWord target) fields
            terminate (TailCall helper (contextOperands context <> (object : typedOperand info : words')))

compileBinding :: FunctionCtx -> ValueEnv -> [GrinVar] -> GrinExpr -> LowerM ValueEnv
compileBinding ctx env vars expression =
  case expression of
    GrinConstant values
      | length vars == length values -> do
          bound <- forM (zip vars values) $ \(var, value) -> do
            typed <- materialize ctx env value >>= coerceTo (repType (grinVarRuntimeRep var))
            pure (var, typed)
          pure (Map.fromList bound `Map.union` env)
    GrinStore {} -> failWith (LowerUnsupportedExpression "store without a heap reservation")
    GrinStoreUnchecked node -> do
      (object, parent) <- allocateNode ctx env node
      initializeFields ctx env object parent node
      tag <- nodePointerTag (ctxEnv ctx) node
      tagged <- tagPointer tag object
      bindResults [tagged]
    GrinEnsureHeap requiredWords roots
      | length vars == length roots -> do
          words' <- materialize ctx env requiredWords >>= coerce I64
          rootOperands <- mapM (pointerValue ctx env) roots
          array <- rootArray roots
          reserveHeap ctx env vars requiredWords words' roots rootOperands array
      | otherwise -> failWith (LowerUnsupportedExpression "heap reservation result arity")
    GrinAllocate requiredWords pinned roots -> case vars of
      memory : relocated | length relocated == length roots -> do
        words' <- materialize ctx env requiredWords >>= coerce I64
        pinned' <- materialize ctx env pinned >>= coerce I64
        rootOperands <- mapM (pointerValue ctx env) roots
        array <- rootArray roots
        context <- currentContext
        let runtimeAllocation = do
              forM_ (zip [0 :: Int ..] rootOperands) $ \(index, root) ->
                storeSlot AnyRegion Ptr root array (toInteger (8 * index))
              capability <- capabilityOperand context
              storeContext capability context
              srt <- useSrt ctx
              address <- callRuntime "aihc_heap_allocate" [Ptr, I64, I64, I64, Ptr, Ptr] [Ptr] [capability, words', pinned', OperandLiteral (LitInt (toInteger (length roots))), array, srt]
              moved <- forM (zip [0 :: Int ..] relocated) $ \(index, var) ->
                loadSlot AnyRegion (varBase var) Ptr array (toInteger (8 * index))
              collected <- loadHeapContext capability context
              pure (address, moved, collected)
        case pinned of
          -- A small movable object that fits in the nursery starts at the
          -- heap pointer, as the object of a fixed reservation does. Thus
          -- the usual allocation is a compare and an add, and it keeps
          -- each root and the context in its register. The runtime makes
          -- each other allocation: a large object gets regions of its own,
          -- and a full nursery needs a collection. See 'reserveHeap' for
          -- the compare of the room.
          GrinLitValue (GrinLitInt _ 0) -> do
            heapLimit <- loadHeapLimit context
            nextWord <- emitValue "heap_word" I64 (PtrToInt (contextHeap context))
            limitWord <- emitValue "heap_end_word" I64 (PtrToInt heapLimit)
            below <- emitValue "heap_below_limit" I1 (Compare LeU I64 (typedOperand nextWord) (typedOperand limitWord))
            room <- emitValue "heap_room" I64 (Binary Sub I64 (typedOperand limitWord) (typedOperand nextWord))
            roomWords <- emitValue "heap_room_words" I64 (Binary ShrU I64 (typedOperand room) (OperandLiteral (LitInt 3)))
            -- With 'moduleHeapEras', the object has one more word, its
            -- era word. The runtime path adds it itself.
            eras <- eraWords
            objectWords <- if eras /= 0 then typedOperand <$> emitValue "heap_object_words" I64 (Binary Add I64 words' (OperandLiteral (LitInt eras))) else pure words'
            enough <- emitValue "heap_enough" I1 (Compare GeU I64 (typedOperand roomWords) objectWords)
            small <- emitValue "heap_small" I1 (Compare LeU I64 words' (OperandLiteral (LitInt inlineAllocationWords)))
            nursery <- emitValue "heap_nursery" I1 (Binary And I1 (typedOperand below) (typedOperand enough))
            fits <- emitValue "heap_fits" I1 (Binary And I1 (typedOperand small) (typedOperand nursery))
            bytes <- emitValue "heap_bytes" I64 (Binary Shl I64 words' (OperandLiteral (LitInt 3)))
            objectBytes <- if eras /= 0 then typedOperand <$> emitValue "heap_object_bytes" I64 (Binary Shl I64 objectWords (OperandLiteral (LitInt 3))) else pure (typedOperand bytes)
            end <- emitValue "hp" Ptr (PtrAdd (contextHeap context) objectBytes)
            runtime <- freshLabel "allocate_runtime"
            allocated <- freshLabel "allocated"
            object <- fresh "memory"
            parameters <- forM relocated $ \var -> (var,) <$> fresh (varBase var)
            heap <- fresh "hp"
            let inline = Target allocated (contextHeap context : rootOperands <> [typedOperand end])
            if eras /= 0
              then do
                stamp <- freshLabel "allocate_era"
                terminate (Branch (typedOperand fits) (Target stamp []) (Target runtime []))
                beginBlock stamp []
                storeEra (contextHeap context) (typedOperand bytes)
                terminate (Jump inline)
              else terminate (Branch (typedOperand fits) inline (Target runtime []))
            beginColdBlock runtime []
            (address, moved, collected) <- runtimeAllocation
            terminate (Jump (Target allocated (address : map typedOperand moved <> [contextHeap collected])))
            beginBlock allocated ((object, Ptr) : [(parameter, Ptr) | (_, parameter) <- parameters] <> [(heap, Ptr)])
            setContext context {contextHeap = OperandVar heap}
            pure (Map.fromList ((memory, Typed (OperandVar object) Ptr) : [(var, Typed (OperandVar parameter) Ptr) | (var, parameter) <- parameters]) `Map.union` env)
          _ -> do
            (address, moved, collected) <- runtimeAllocation
            setContext collected
            pure (Map.fromList ((memory, Typed address Ptr) : zip relocated moved) `Map.union` env)
      _ -> failWith (LowerUnsupportedExpression "dynamic allocation result arity")
    GrinSafepoint top roots
      | length vars == length roots -> beginSafepoint ctx env vars top roots
      | otherwise -> failWith (LowerUnsupportedExpression "store safepoint result arity")
    GrinUpdate pointer value -> update "aihc_update" pointer value
    GrinUpdateBlackhole pointer value -> update "aihc_update_blackhole" pointer value
    GrinPrimitiveCall runtimeRep name arguments -> compilePrimitive ctx env vars runtimeRep name arguments
    GrinForeignCallExpr foreignCall arguments -> do
      (results, relocated) <- protectedForeignCall ctx env foreignCall arguments
      bindVars relocated vars results
    GrinFetch tag value -> do
      object <- pointerValue ctx env value
      -- The fields start where 'initializeFields' writes them.
      let payloadShift = nodePayloadShift (envThunkLayout (ctxEnv ctx)) tag (length vars)
      pointerTag <- nodePointerTag (ctxEnv ctx) (GrinNode tag [])
      fields <- forM (zip [0 :: Int ..] vars) $ \(index, var) -> do
        typed <- loadField (nodeRegion (ctxEnv ctx) (GrinNode tag [])) (varBase var) (grinVarRuntimeRep var) object (toInteger (8 * (index + 1 + payloadShift)) - pointerTag)
        pure (var, typed)
      pure (Map.fromList fields `Map.union` env)
    _ -> failWith (LowerUnsupportedExpression "non-direct expression remained in a CPS bind")
  where
    -- An update neither allocates nor reads the stack pointer, so the
    -- capability does not need the context for it. The update gives null
    -- when it is an escape whose promotion needs a collection.
    update symbol pointer value = do
      capability <- currentCapability
      pointerOperand <- pointerValue ctx env pointer
      valueTyped <- materialize ctx env value
      valueOperand <- coerce Ptr valueTyped
      let arguments = [capability, pointerOperand, valueOperand]
      storePauseTop capability
      stored <- callRuntime symbol (map (const Ptr) arguments) [Ptr] arguments
      failed <- emitValue "update_escape" I1 (Compare Eq Ptr stored (OperandLiteral LitNull))
      escapeCollectWhen ctx failed
      bindResults [valueTyped]
    rootArray roots = case (roots, ctxRoots ctx) of
      ([], _) -> pure (OperandLiteral LitNull)
      (_, Just array) -> pure array
      _ -> failWith (LowerUnsupportedExpression "internal: roots without a root array")
    bindResults = bindVars env vars

-- Case

compileCase :: FunctionCtx -> ValueEnv -> GrinValue -> GrinVar -> [GrinAlt] -> LowerM ()
-- A case without alternatives fails on each value.
compileCase _ _ _ _ [] = do
  _ <- callRuntime "aihc_no_match" [] [] []
  terminate (Trap "no matching case alternative")
-- A case of one alternative matches each value with no test.
compileCase ctx env scrutinee binder [alternative] = do
  typed <- materialize ctx env scrutinee
  binderValue <- coerceTo (repType (grinVarRuntimeRep binder)) typed
  address <- alternativesObject [alternative] typed
  env' <- bindCaseAlternative (envThunkLayout (ctxEnv ctx)) alternative address (Map.insert binder binderValue env)
  compileExpr ctx env' (grinAltRhs alternative)
compileCase ctx env scrutinee binder alternatives = do
  typed <- materialize ctx env scrutinee
  binderValue <- coerceTo (repType (grinVarRuntimeRep binder)) typed
  let env' = Map.insert binder binderValue env
      isPointer = isPointerRuntimeRep (grinValueRuntimeRep scrutinee)
  targets <- forM alternatives $ \alternative -> do
    label <- freshLabel "alt"
    pure (alternative, label)
  let explicit = [(alternative, label) | (alternative, label) <- targets, grinAltCon alternative /= GrinDefaultAlt]
      -- A case without a default matches each value that gets to it, so
      -- its last alternative needs no test.
      (fallback, tested) =
        case [label | (alternative, label) <- targets, grinAltCon alternative == GrinDefaultAlt] of
          label : _ -> (label, explicit)
          [] -> (snd (last explicit), init explicit)
      tagged = [(tag, label) | (alternative, label) <- tested, GrinTagAlt tag <- [grinAltCon alternative]]
  address <- alternativesObject alternatives typed
  -- Only a function that enters thunks has a case with thunk tags. Its default
  -- alternative ends the evaluation of each other object.
  let entersThunks = or [True | (GrinThunk _, _) <- tagged]
      ends = [(value, continuation) | alternative <- alternatives, GrinAlt GrinDefaultAlt [] (GrinCpsEval EvalUpdate _ value continuation) <- [alternative]]
  if not (null tagged)
    then case ends of
      (value, continuation) : _ | entersThunks, isJust (envEnumeration (ctxEnv ctx)) -> do
        object <- pointerValue ctx env value
        parent <- pointerValue ctx env continuation
        enterThunkChecks (ctxEnv ctx) (Just (ctxFunctionName ctx) == (enumerationThunks <$> envEnumeration (ctxEnv ctx))) object parent tagged fallback
      _ -> objectTagChecks (ctxEnv ctx) (typedOperand address) tagged fallback
    else if isPointer
    then do
      constructors <- forM tested $ \(alternative, label) ->
        case grinAltCon alternative of
          GrinDataAlt name index -> pure (name, index, label)
          _ -> failWith (LowerUnsupportedExpression "literal case on a lifted value")
      tags <- pointerTagsM
      let explicitIndices = [index | GrinDataAlt _ index <- map (grinAltCon . fst) explicit]
      when ((tags || length explicit >= constructorSwitchThreshold) && Set.size (Set.fromList explicitIndices) /= length explicitIndices) $
        failWith (LowerUnsupportedExpression "two alternatives of one case give the same constructor index")
      if null constructors
        then terminate (Jump (Target fallback []))
        else
          if tags
            then do
              -- Without a default, the constructor of the last alternative
              -- is the only other one that can get to the tests.
              let others =
                    if length explicit == length targets
                      then Just explicitIndices
                      else Nothing
              pointerTagChecks (ctxEnv ctx) (typedOperand typed) others constructors fallback
            else if length explicit >= constructorSwitchThreshold
            then do
              index <- loadConstructorIndex (ctxEnv ctx) 0 (typedOperand typed)
              terminate (Switch I64 (typedOperand index) [SwitchCase (toInteger constructorIndex) (Target label []) | (_, constructorIndex, label) <- constructors] (Just (Target fallback [])))
            else do
              -- The header of a saturated constructor names its saturated
              -- table, and a case only sees saturated constructors, so the
              -- table address itself is the identity.
              identity <- loadSlot HeapRegion "header_word" I64 (typedOperand typed) 0
              checks <- forM constructors $ \(name, _, label) -> do
                let own = Map.lookup (ConstructorRuntimeInfo name SaturatedConstructor) (envInfoSymbols (ctxEnv ctx))
                symbol <- maybe (referenceConstructorInfo name SaturatedConstructor) pure own
                pure (symbol, label)
              pointerChecks identity checks fallback
    else do
      wordValue <- coerce I64 typed
      cases <- forM tested $ \(alternative, label) ->
        case grinAltCon alternative of
          GrinLitAlt literal ->
            case normalizedLiteralInteger literal of
              Just integer -> pure (SwitchCase integer (Target label []))
              Nothing -> failWith (LowerUnsupportedValue "string case alternative")
          _ -> failWith (LowerUnsupportedExpression "constructor case on an unboxed value")
      if null cases
        then terminate (Jump (Target fallback []))
        else terminate (Switch I64 wordValue (firstCases cases) (Just (Target fallback [])))
  forM_ targets $ \(alternative, label) -> branchWith $ do
    beginBlock label []
    countFuzzEdge (ctxEnv ctx) (ctxFunctionName ctx)
    enterAlternative env' alternative $ do
      env'' <- bindCaseAlternative (envThunkLayout (ctxEnv ctx)) alternative (case grinAltCon alternative of GrinTagAlt _ -> address; _ -> typed) env'
      case grinAltCon alternative of
        GrinTagAlt (GrinThunk name)
          | any (`Set.member` freeExprVars (grinAltRhs alternative)) (grinAltBinders alternative) ->
              checkThunkFields (ctxEnv ctx) name (typedOperand address) (pure (fallback, pure ()))
        _ -> pure ()
      compileExpr ctx env'' (grinAltRhs alternative)
  where
    -- The entry of a thunk that loads its own fields takes only the thunk
    -- and the continuation.
    enterAlternative env' alternative other =
      case thunkEntryCall scrutinee alternative of
        Just (name, supplied)
          | Map.member name (envThunkEntries (ctxEnv ctx)) -> do
              target <- functionTarget (ctxEnv ctx) name
              context <- currentContext
              operands <- mapM (fmap typedOperand . materialize ctx env') supplied
              terminate (TailCall target (contextOperands context <> operands))
        _ -> other
    pointerChecks identity checks fallback =
      case checks of
        [] -> terminate (Jump (Target fallback []))
        (symbol, label) : rest -> do
          matches <- headerMatches (ctxEnv ctx) identity symbol
          next <- if null rest then pure fallback else freshLabel "check"
          terminate (Branch (typedOperand matches) (Target label []) (Target next []))
          unless (null rest) $ do
            beginBlock next []
            pointerChecks identity rest fallback
    firstCases = go Set.empty
      where
        go _ [] = []
        go seen (switchCase : rest)
          | switchCaseValue switchCase `Set.member` seen = go seen rest
          | otherwise = switchCase : go (Set.insert (switchCaseValue switchCase) seen) rest
