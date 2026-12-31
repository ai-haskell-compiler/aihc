{-# LANGUAGE OverloadedStrings #-}

-- | The allocation of heap objects and stack frames, and the collections
-- that it starts.
module Aihc.Lir.Lower.Allocate
  ( emitBarrier,
    emitInNursery,
    emitHeapRoom,
    escapeCollectWhen,
    endReplay,
    maximumRoots,
    needsCodeSlot,
    needsForeignFrame,
    reserveHeap,
    reserveStack,
    allocateNode,
    bumpAllocate,
    nodeRegion,
    pushedFrameWords,
    pushStackFrame,
    initializeFields,
    allocateContinuation,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Gc (nodeWords)
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerError (..), LowerOptions (..), ModuleSettings (..), UnitKind (..))
import Aihc.Lir.Lower.Layout (capabilityHeapNextOffset, capabilityHeapStartOffset, capabilityNurseryBytesOffset, enterStubSymbol, stackCheckWordLimit, stackChunkForwardBytes)
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Monad (Context (..), FunctionCtx (..), Helper (..), LowerM, LowerState (..), Replay (..), Safepoint (..), Typed (..), UnitState (..), ValueEnv, beginBlock, beginColdBlock, contextOperands, currentContext, emit, emitValue, envSettings, failWith, fresh, freshLabel, getsUnit, materialize, pointerTagsM, pointerValue, setContext, targetM, terminate, varBase)
import Aihc.Lir.Lower.Helper (helperShape, helperWord, requireHelper)
import Aihc.Lir.Lower.Object (callRuntime, capabilityOperand, currentCapability, eraWords, heapPlace, infoHeader, loadHeapContext, loadHeapLimit, loadSlot, loadStackLimit, pointerAddress, storeContext, storeEra, storePauseTop, storeSlot)
import Aihc.Lir.Lower.Transfer (resumeTransfer)
import Aihc.Lir.Lower.Info (frameWord, isFrameNode, isPartialConstructorNode, nodeInfoSymbol, nodePayloadShift, programFrameWord, replayInfo, useSrt)
import Aihc.Lir.Lower.Instrument (adjustTickyEntry, countAllocation)
import Aihc.Lir.Syntax
import Control.Monad (forM, forM_, when)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)

-- | The result is the value to store: the value, or its global copy when
-- the store is an escape. When the promotion of the value needs a
-- collection, the cold path collects at the safepoint of the store and
-- runs the store again.
emitBarrier :: FunctionCtx -> Operand -> Maybe Operand -> Operand -> LowerM Operand
emitBarrier ctx object index value = do
  capability <- currentCapability
  young <- emitInNursery "object_word" capability object
  old <- freshLabel "barrier_old"
  done <- freshLabel "barrier_done"
  terminate (Branch (typedOperand young) (Target done [value]) (Target old []))
  beginColdBlock old []
  storePauseTop capability
  stored <- case index of
    Nothing -> callRuntime "aihc_write_barrier_store" [Ptr, Ptr, I64] [I64] [capability, object, value]
    Just element -> callRuntime "aihc_write_barrier_store_at" [Ptr, Ptr, I64, I64] [I64] [capability, object, element, value]
  collect <- emitValue "barrier_escape" I1 (Compare Eq I64 stored (OperandLiteral (LitInt 1)))
  escapeCollectWhen ctx collect
  -- The cold path lowers the heap limit when the barrier work reaches its
  -- budget, so the next reservation collects. The reservation loads the
  -- limit from the capability. See "Remembered set and mark buffer" in
  -- docs/multi-threaded-rts-design.md.
  terminate (Jump (Target done [stored]))
  storedVar <- fresh "stored"
  beginBlock done [(storedVar, I64)]
  pure (OperandVar storedVar)

-- | Whether an object is in the nursery of a capability. The text is the
-- base name of the address word.
emitInNursery :: Text -> Operand -> Operand -> LowerM Typed
emitInNursery wordName capability object = do
  target <- targetM
  objectWord <- emitValue wordName I64 (PtrToInt object)
  start <- emitValue "nursery_start" Ptr (Load Ptr (byteAddress capability (capabilityHeapStartOffset target)) (wordAlignment 1))
  startWord <- emitValue "nursery_start_word" I64 (PtrToInt (typedOperand start))
  offset <- emitValue "nursery_offset" I64 (Binary Xor I64 (typedOperand objectWord) (typedOperand startWord))
  bytes <- emitValue "nursery_bytes" I64 (Load I64 (byteAddress capability (capabilityNurseryBytesOffset target)) (byteAlignment 8))
  emitValue "young" I1 (Compare LtU I64 (typedOperand offset) (typedOperand bytes))

-- | When the flag is set, collect at the safepoint of the store: spill its
-- roots, run the collection that moves every young survivor into gen2,
-- and run the store again from the safepoint with the relocated roots.
escapeCollectWhen :: FunctionCtx -> Typed -> LowerM ()
escapeCollectWhen ctx flag = do
  safepoint <- gets stateSafepoint >>= maybe (failWith (LowerUnsupportedExpression "internal: an escaping store without a safepoint")) pure
  context <- currentContext
  collect <- freshLabel "escape_collect"
  continue <- freshLabel "escape_done"
  terminate (Branch (typedOperand flag) (Target collect []) (Target continue []))
  beginColdBlock collect []
  let roots = safepointRoots safepoint
  array <-
    case (roots, ctxRoots ctx) of
      ([], _) -> pure (OperandLiteral LitNull)
      (_, Just array) -> pure array
      _ -> failWith (LowerUnsupportedExpression "internal: roots without a root array")
  forM_ (zip [0 :: Int ..] roots) $ \(index, root) ->
    storeSlot AnyRegion Ptr root array (toInteger (8 * index))
  capability <- capabilityOperand context
  storeContext capability context
  srt <- useSrt ctx
  _ <- callRuntime "aihc_escape_collect" [Ptr, I64, Ptr, Ptr] [] [capability, OperandLiteral (LitInt (toInteger (length roots))), array, srt]
  relocated <- forM (zip [0 :: Int ..] roots) $ \(index, _) ->
    loadSlot AnyRegion "root" Ptr array (toInteger (8 * index))
  collected <- loadHeapContext capability context
  terminate (Jump (Target (safepointLabel safepoint) (map typedOperand relocated <> [contextHeap collected])))
  beginBlock continue []
  modify' (\state -> state {stateSafepoint = Nothing})

-- | The code under construction can have an effect from here on, so the
-- function cannot run again from its entry. See 'Replay'.
endReplay :: LowerM ()
endReplay = modify' (\state -> state {stateReplay = Nothing})

-- | The largest root list of a reservation in the expression.
maximumRoots :: GrinExpr -> Int
maximumRoots expression =
  case expression of
    GrinBind _ (GrinEnsureHeap _ roots) body -> max (length roots) (maximumRoots body)
    GrinBind _ (GrinAllocate _ _ roots) body -> max (length roots) (maximumRoots body)
    GrinBind _ (GrinSafepoint _ roots) body -> max (length roots) (maximumRoots body)
    GrinBind _ (GrinForeignCallExpr call _) body
      | needsForeignFrame (grinForeignCallTarget call) -> max (Set.size (Set.filter (isPointerRuntimeRep . grinVarRuntimeRep) (freeExprVars expression))) (maximumRoots body)
    GrinBind _ value body -> max (maximumRoots value) (maximumRoots body)
    GrinStoreRec _ body -> maximumRoots body
    GrinStoreRecUnchecked _ body -> maximumRoots body
    GrinIfWhnf _ ready slow -> max (maximumRoots ready) (maximumRoots slow)
    GrinCase _ _ alternatives -> maximum (0 : map (maximumRoots . grinAltRhs) alternatives)
    GrinEnsureHeap _ roots -> length roots
    GrinAllocate _ _ roots -> length roots
    _ -> 0

-- | A function pointer passes through a stack slot between a data pointer
-- and a code pointer, which are distinct Lir types.
needsCodeSlot :: GrinForeignTarget -> Bool
needsCodeSlot target = case target of
  GrinForeignDynamic -> True
  GrinForeignUnsafeDynamic -> True
  GrinForeignFunctionAddress _ -> True
  _ -> False

needsForeignFrame :: GrinForeignTarget -> Bool
needsForeignFrame target = case target of
  GrinForeignAddress -> False
  GrinForeignFunctionAddress _ -> False
  GrinForeignWrapper _ -> False
  GrinForeignUnsafeFunction -> False
  _ -> True

-- | Call the collector, and then run the given action before the test of
-- an interrupt. The action reads the relocated roots from the root array
-- and the heap context. Its loads only read memory, and the path of an
-- interrupt does not use their results. Thus only the block of the call
-- reads the root array, which is a stack allocation, and the native backend
-- can give that block a frame of its own. A read of the array in the next
-- block made a frame for the full function, and each entry of the function
-- then built and removed that frame.
callHeapCollect :: Operand -> [Operand] -> LowerM a -> LowerM a
callHeapCollect capability arguments afterCall = do
  resume <- callRuntime "aihc_heap_collect" [Ptr, I64, I64, Ptr, Ptr] [Ptr] (capability : arguments)
  result <- afterCall
  interrupted <- emitValue "interrupted" I1 (Compare Ne Ptr resume (OperandLiteral LitNull))
  deliver <- freshLabel "interrupt"
  collected <- freshLabel "collected"
  terminate (Branch (typedOperand interrupted) (Target deliver []) (Target collected []))
  beginColdBlock deliver []
  resumeTransfer capability resume
  beginBlock collected []
  pure result

-- | The room of the heap in words, and whether it is valid. A large
-- allocation lowers the heap limit, and the stores of an earlier
-- reservation can then pass it, so the room is valid only when the limit is
-- not below the heap pointer.
--
-- A dynamic size brings the room down to words rather than the words up to
-- bytes: a reservation the address space cannot hold then fails the compare
-- instead of wrapping past it into the unchecked store behind.
emitHeapRoom :: Context -> Operand -> LowerM (Typed, Typed)
emitHeapRoom context heapLimit = do
  nextWord <- emitValue "heap_word" I64 (PtrToInt (contextHeap context))
  limitWord <- emitValue "heap_end_word" I64 (PtrToInt heapLimit)
  below <- emitValue "heap_below_limit" I1 (Compare LeU I64 (typedOperand nextWord) (typedOperand limitWord))
  room <- emitValue "heap_room" I64 (Binary Sub I64 (typedOperand limitWord) (typedOperand nextWord))
  roomWords <- emitValue "heap_room_words" I64 (Binary ShrU I64 (typedOperand room) (OperandLiteral (LitInt 3)))
  pure (below, roomWords)

-- | Take the words of a reservation from the current space. The fast path is
-- the compare of the heap pointer against the heap limit and the branch
-- alone: it keeps every root and the context in the registers they already
-- sit in, so a safepoint that does not collect costs the same whatever is
-- live across it. Only the slow path spills the roots to the root array,
-- gives the capability the context, calls the collector, and reloads the roots
-- it moved and the heap context. The two paths meet at a block whose
-- parameters carry the roots and the heap context, which are the names the
-- body uses.
reserveHeap ::
  FunctionCtx ->
  ValueEnv ->
  [GrinVar] ->
  GrinValue ->
  Operand ->
  [GrinValue] ->
  [Operand] ->
  Operand ->
  LowerM ValueEnv
reserveHeap ctx env vars requiredWords words' roots rootOperands array = do
  context <- currentContext
  heapLimit <- loadHeapLimit context
  fits <- case requiredWords of
    -- A reservation of zero words is only a safepoint. It fails when a
    -- stack growth put the heap limit below the heap pointer.
    GrinLitValue (GrinLitInt _ 0) ->
      emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
    -- A fixed size is small, so the end of the reservation cannot wrap, and
    -- the reservation fits when that end is not above the heap limit.
    GrinLitValue (GrinLitInt _ requested) -> do
      reserved <- reservedWords requested
      end <- emitValue "heap_end" Ptr (PtrAdd (contextHeap context) (OperandLiteral (LitInt (8 * reserved))))
      emitValue "heap_fits" I1 (Compare LeU Ptr (typedOperand end) heapLimit)
    _ -> do
      (below, roomWords) <- emitHeapRoom context heapLimit
      eras <- eraWords
      -- The words are below the address space, so the double does not wrap.
      needed <- if eras /= 0 then typedOperand <$> emitValue "heap_reserved_words" I64 (Binary Shl I64 words' (OperandLiteral (LitInt 1))) else pure words'
      enough <- emitValue "heap_enough" I1 (Compare GeU I64 (typedOperand roomWords) needed)
      emitValue "heap_fits" I1 (Binary And I1 (typedOperand below) (typedOperand enough))
  collect <- freshLabel "gc_collect"
  reserved <- freshLabel "gc_reserved"
  replay <- gets stateReplay
  case replay of
    -- The code before the reservation only read values, so the function
    -- can run again from its entry after the collection. See 'Replay'.
    -- The cold path does not come back to the reserved block, so the
    -- block keeps the names of the roots and the heap context. New names
    -- there would get other registers than the names before the
    -- reservation, because the cold path also reads those, and each entry
    -- of the function would then move every root to its new register.
    Just replayed -> do
      wanted <- gets stateStackWanted
      -- The frames that the code pushes after the reservation need room in
      -- the stack chunk. The two checks share one cold path.
      let (stackWords, packedWords) = case requiredWords of
            GrinLitValue (GrinLitInt _ requested)
              | Just packedStack <- packStackWords replayed wanted -> (wanted, OperandLiteral (LitInt (requested + packedStack)))
            _ -> (0, words')
      if stackWords == 0
        then terminate (Branch (typedOperand fits) (Target reserved []) (Target collect []))
        else do
          stackCheck <- freshLabel "stack_check"
          terminate (Branch (typedOperand fits) (Target stackCheck []) (Target collect []))
          beginBlock stackCheck []
          branchStackFits context stackWords reserved collect
      collectAndReplay ctx context replayed collect packedWords
      beginBlock reserved []
      modify' (\state -> state {stateStackRoom = 8 * toInteger stackWords})
      pure (Map.fromList [(var, Typed root Ptr) | (var, root) <- zip vars rootOperands] `Map.union` env)
    Nothing -> do
      parameters <- forM vars $ \var -> do
        parameter <- fresh (varBase var)
        pure (var, parameter)
      heap <- fresh "hp"
      let heapArguments current = [contextHeap current]
      terminate (Branch (typedOperand fits) (Target reserved (rootOperands <> heapArguments context)) (Target collect []))
      beginColdBlock collect []
      endReplay
      forM_ (zip [0 :: Int ..] rootOperands) $ \(index, root) ->
        storeSlot AnyRegion Ptr root array (toInteger (8 * index))
      -- The compare above is the reservation, so this is the collector rather
      -- than a second reservation that would repeat it. The function's table
      -- travels as an argument: this is the only place a collection runs on
      -- behalf of a running compiled function.
      capability <- capabilityOperand context
      storeContext capability context
      srt <- useSrt ctx
      (relocated, collected) <- callHeapCollect capability [words', OperandLiteral (LitInt (toInteger (length roots))), array, srt] $ do
        relocated <- forM (zip [0 :: Int ..] vars) $ \(index, var) ->
          loadSlot AnyRegion (varBase var) Ptr array (toInteger (8 * index))
        collected <- loadHeapContext capability context
        pure (relocated, collected)
      terminate (Jump (Target reserved (map typedOperand relocated <> heapArguments collected)))
      beginBlock reserved ([(parameter, Ptr) | (_, parameter) <- parameters] <> [(heap, Ptr)])
      setContext context {contextHeap = OperandVar heap}
      -- A store safepoint before the reservation must take the new names
      -- of its roots. A collection on the cold path above moves the roots,
      -- so the old names can point to objects that moved. The old names
      -- also stay live to each escape collection of the store, and with
      -- the new names they would double the values that are live there.
      let renamed = Map.fromList (zip rootOperands [OperandVar parameter | (_, parameter) <- parameters])
          rename safepoint = safepoint {safepointRoots = map (\root -> Map.findWithDefault root root renamed) (safepointRoots safepoint)}
      modify' (\state -> state {stateSafepoint = rename <$> stateSafepoint state})
      pure (Map.fromList [(var, Typed (OperandVar parameter) Ptr) | (var, parameter) <- parameters] `Map.union` env)

-- | The words of the frames that the code after a check pushes, in the form
-- that the collection gets. When the runtime continues the stack in the next
-- chunk, it copies the own frame of the function there. The room thus
-- contains that frame. There is no check when the code pushes no frame or too
-- many words.
packStackWords :: Replay -> Int -> Maybe Integer
packStackWords (Replay _ _ repush) wanted
  | wanted > 0 && ownWords + toInteger wanted <= stackCheckWordLimit = Just ((2 * toInteger wanted + ownBit) * 2 ^ (48 :: Int))
  | otherwise = Nothing
  where
    ownWords = maybe 0 ((`div` 8) . snd) repush
    ownBit = if ownWords > 0 then 1 else 0

-- | Go to the first label if the stack chunk has room for the given words.
-- Otherwise go to the second label.
branchStackFits :: Context -> Int -> Label -> Label -> LowerM ()
branchStackFits context stackWords fits full = do
  end <- emitValue "sp_end" Ptr (PtrAdd (contextStack context) (OperandLiteral (LitInt (8 * toInteger stackWords))))
  stackLimit <- loadStackLimit context
  stackFits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
  terminate (Branch (typedOperand stackFits) (Target fits []) (Target full []))

-- | The cold block of a check: collect, and run the function again from its
-- entry.
collectAndReplay :: FunctionCtx -> Context -> Replay -> Label -> Operand -> LowerM ()
collectAndReplay ctx context (Replay code arguments repush) collect packedWords = do
  beginColdBlock collect []
  endReplay
  -- The function runs again from its entry and counts its entry again.
  when (moduleTicky (envSettings (ctxEnv ctx)) && lowerUnitKind (envOptions (ctxEnv ctx)) == LibraryUnit) $
    adjustTickyEntry (ctxFunctionName ctx) (-1)
  target <- targetM
  helper <- requireHelper (HelperCollectReplay (helperShape target [ty | (_, ty, _) <- arguments]))
  info <- replayInfo [(ty, root) | (_, ty, root) <- arguments]
  replayContext <- case repush of
    Nothing -> pure context
    Just (frame, bytes) -> do
      stack <- emitValue "sp" Ptr (PtrAdd frame (OperandLiteral (LitInt bytes)))
      pure context {contextStack = typedOperand stack}
  srt <- useSrt ctx
  values <- mapM (\(operand, ty, _) -> helperWord target (Typed operand ty)) arguments
  terminate (TailCall helper (contextOperands replayContext <> values <> [OperandLiteral (LitSymbol code), srt, packedWords, info]))

-- | Check the stack chunk one time for all frames that an expression pushes,
-- while the function can still run again from its entry. Without this check,
-- each push has a check and a cold path of its own. The check also gives a
-- recursion that does not allocate a place to collect: a stack growth charges
-- the nursery, and the cold path collects when the charges used it.
--
-- The check comes at the end of the code that can run again. When this code
-- ends in a branch, the check is in the branch. When an effect comes before
-- the branches, the check comes before the effect, also when only one branch
-- pushes a frame.
reserveStack :: FunctionCtx -> GrinExpr -> LowerM ()
reserveStack ctx expression = do
  replay <- gets stateReplay
  case replay of
    Just replayed
      | pushesFrame expression,
        Just packedStack <- packStackWords replayed wanted -> do
          context <- currentContext
          full <- freshLabel "stack_full"
          reserved <- freshLabel "stack_reserved"
          branchStackFits context wanted reserved full
          collectAndReplay ctx context replayed full (OperandLiteral (LitInt packedStack))
          beginBlock reserved []
          modify' (\state -> state {stateStackRoom = 8 * toInteger wanted})
    _ -> pure ()
  where
    wanted = pushedFrameWords (ctxEnv ctx) expression
    -- Whether a path through the expression pushes a frame. A frame only
    -- for an evaluation, and the update frame of a thunk, are often the one
    -- push of a function. The plain growth of the stack is then the faster
    -- cold path, and the evaluation is a safepoint.
    pushesFrame current =
      case current of
        GrinBind [frame] (GrinStoreUnchecked _) (GrinCpsEval _ _ _ (GrinVarValue continuation)) | frame == continuation -> False
        GrinBind _ (GrinStoreUnchecked (GrinNode (GrinClosure name _) _)) body | name == grinUpdateFrameFunction -> pushesFrame body
        GrinBind _ (GrinStoreUnchecked node) _ | isFrameNode (ctxEnv ctx) node -> True
        GrinBind _ _ body -> pushesFrame body
        GrinStoreRecUnchecked _ body -> pushesFrame body
        GrinIfWhnf _ ready slow -> pushesFrame ready || pushesFrame slow
        GrinCase _ _ alternatives -> any (pushesFrame . grinAltRhs) alternatives
        _ -> False

-- | One object of a reservation the code before it has already made, or a
-- continuation frame, which goes on the stack of the thread and needs no
-- reservation.
-- For a frame, the result also gives the parent to store in field zero: the
-- first field of the node, or the forward frame of a new chunk when the
-- push started one. See 'pushStackFrame'.
allocateNode :: FunctionCtx -> ValueEnv -> GrinNode -> LowerM (Typed, Maybe Operand)
allocateNode ctx env node = do
  info <- nodeInfoSymbol (ctxEnv ctx) node
  let region = nodeRegion (ctxEnv ctx) node
  (object, parent) <-
    if isFrameNode (ctxEnv ctx) node
      then do
        -- Field zero of every continuation frame is its parent continuation.
        given <- case grinNodeFields node of
          field : _ -> pointerValue ctx env field
          [] -> pure (OperandLiteral LitNull)
        (frame, parent) <- pushFrame (nodeWords (envThunkLayout (ctxEnv ctx)) node) given
        pure (frame, Just parent)
      else do
        profiling <- getsUnit (moduleProfileAllocations . unitSettings)
        when profiling (countAllocation info (grinNodeTag node) (nodeWords (envThunkLayout (ctxEnv ctx)) node))
        object <- bumpAllocate (nodeWords (envThunkLayout (ctxEnv ctx)) node)
        pure (object, Nothing)
  let Typed header headerType
        | region == StackRegion = programFrameWord (ctxEnv ctx) info
        | otherwise = infoHeader (ctxEnv ctx) info
  storeSlot region headerType header (typedOperand object) 0
  -- The shared info table of an unsaturated constructor does not say how wide
  -- this stage is, so the object records the count itself.
  when (isPartialConstructorNode node) $
    storeSlot region I64 (OperandLiteral (LitInt (toInteger (length (grinNodeFields node))))) (typedOperand object) 8
  pure (object, parent)

-- | Take the given words from heap that a reservation has already made: the
-- object starts at the heap pointer, and the heap pointer advances past it.
-- The caller writes the header and every field, so nothing zeroes the slots.
--
-- With 'moduleHeapEras', the object takes one more word after the given
-- words, and the era goes into that word.
bumpAllocate :: Int -> LowerM Typed
bumpAllocate words' = do
  context <- currentContext
  eras <- eraWords
  tags <- pointerTagsM
  (base, distance) <- heapPlace (contextHeap context)
  let end = distance + 8 * (toInteger words' + eras)
  next <- emitValue "hp" Ptr (PtrAdd base (OperandLiteral (LitInt end)))
  case typedOperand next of
    -- A distance of more than one signed byte makes each store longer, so
    -- the next object then starts a new base.
    OperandVar var | tags, end <= 96 -> modify' (\state -> state {stateHeapPlaces = Map.insert var (base, end) (stateHeapPlaces state)})
    _ -> pure ()
  setContext context {contextHeap = typedOperand next}
  when (eras /= 0) $
    storeEra (contextHeap context) (OperandLiteral (LitInt (8 * toInteger words')))
  pure (Typed (contextHeap context) Ptr)

-- | The words that a reservation compares with the room of the nursery.
-- With 'moduleHeapEras', each object of the reservation has one more word.
-- Each object has one word or more, so twice the words are enough. The
-- runtime takes the words of the reservation and doubles them in the same
-- way. See aihc_reservation_bytes.
reservedWords :: Integer -> LowerM Integer
reservedWords words' = do
  eras <- eraWords
  pure (if eras /= 0 then 2 * words' else words')

-- | The region of the slots of a node: a continuation frame is on the
-- stack of the thread, and every other node is a heap object.
nodeRegion :: LowerEnv -> GrinNode -> Region
nodeRegion env node = if isFrameNode env node then StackRegion else HeapRegion

-- | Push the given words on the stack of the running thread and give back
-- the frame and the parent to store in its field zero. The frame fits in the
-- current chunk when the new stack pointer is not above the stack limit, and
-- the parent is the given one. Otherwise the runtime continues the stack in
-- the next chunk, which starts with a forward frame whose parent is the
-- given one; the parent is then that forward frame, and the stack limit
-- becomes the end of the new chunk. Neither path collects, so no root
-- moves. The runtime charges a new young chunk to the nursery, so the heap
-- limit can go down on the second path. That charge reads the capability
-- copy of the heap pointer, which the second path stores before the call.
-- The caller writes the header and every field.
pushFrame :: Int -> Operand -> LowerM (Typed, Operand)
pushFrame words' parent = do
  context <- currentContext
  room <- gets stateStackRoom
  let bytes = 8 * toInteger words'
  if bytes <= room
    then do
      end <- emitValue "sp" Ptr (PtrAdd (contextStack context) (OperandLiteral (LitInt bytes)))
      setContext context {contextStack = typedOperand end}
      modify' (\state -> state {stateStackRoom = room - bytes})
      pure (Typed (contextStack context) Ptr, parent)
    else do
      (frame, parent', pushed) <- pushStackFrame context words' parent
      setContext pushed
      pure (Typed frame Ptr, parent')

-- | The words of the frames that an expression pushes on its longest path.
-- A frame that a force helper pushes does not count.
pushedFrameWords :: LowerEnv -> GrinExpr -> Int
pushedFrameWords env = go
  where
    go expression = case expression of
      GrinBind _ (GrinStoreUnchecked node) body
        | isFrameNode env node -> nodeWords (envThunkLayout env) node + go body
      GrinBind _ _ body -> go body
      GrinStoreRecUnchecked _ body -> go body
      GrinIfWhnf (GrinVarValue var) ready (GrinBind [frame] (GrinStoreUnchecked node) (GrinCpsEval _ _ (GrinVarValue evaluated) (GrinVarValue continuation)))
        | isFrameNode env node, evaluated == var, continuation == frame -> go ready
      GrinIfWhnf _ ready slow -> max (go ready) (go slow)
      GrinCase _ _ alternatives -> maximum (0 : map (go . grinAltRhs) alternatives)
      _ -> 0

-- | Push a frame on a stack with the stack pointer of the given context.
-- Give back the frame, the parent to store in its field zero, and the
-- context after the push. See 'pushFrame'.
pushStackFrame :: Context -> Int -> Operand -> LowerM (Operand, Operand, Context)
pushStackFrame context words' parent = do
  target <- targetM
  let bytes = 8 * toInteger words'
      stack = contextStack context
  end <- emitValue "sp" Ptr (PtrAdd stack (OperandLiteral (LitInt bytes)))
  stackLimit <- loadStackLimit context
  fits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
  growLabel <- freshLabel "stack_grow"
  pushedLabel <- freshLabel "stack_pushed"
  terminate (Branch (typedOperand fits) (Target pushedLabel [stack, typedOperand end, parent]) (Target growLabel []))
  beginColdBlock growLabel []
  capability <- capabilityOperand context
  -- The charge of the new chunk compares the heap limit with the capability
  -- copy of the heap pointer, so that copy is stored first. Without the
  -- store the charge reads a pointer below the one this code holds, finds
  -- room that is not there, and leaves the limit above the charge. The
  -- thread then allocates past its nursery budget. The runtime gives the
  -- stack pointer back, so only the heap pointer goes out. The runtime also
  -- sets the stack limit to the end of the new chunk. See
  -- aihc_charge_fixed and the same store in aihc_lir_eval.
  emit [] (Store Ptr (contextHeap context) (byteAddress capability (capabilityHeapNextOffset target)) (wordAlignment 1))
  grown <- callRuntime "aihc_stack_grow" [Ptr, Ptr, I64, Ptr] [Ptr] [capability, stack, OperandLiteral (LitInt (toInteger words')), parent]
  grownEnd <- emitValue "sp" Ptr (PtrAdd grown (OperandLiteral (LitInt bytes)))
  -- The runtime puts a forward frame at the start of the chunk and gives
  -- the frame after it, so the rest of the chunk follows the frame, and the
  -- forward frame is the parent of the frame.
  grownParent <- emitValue "parent" Ptr (PtrAdd grown (OperandLiteral (LitInt (negate stackChunkForwardBytes))))
  terminate (Jump (Target pushedLabel [grown, typedOperand grownEnd, typedOperand grownParent]))
  pushed <- fresh "frame"
  pushedStack <- fresh "sp"
  pushedParent <- fresh "parent"
  beginBlock pushedLabel [(pushed, Ptr), (pushedStack, Ptr), (pushedParent, Ptr)]
  pure
    ( OperandVar pushed,
      OperandVar pushedParent,
      context {contextStack = OperandVar pushedStack}
    )

-- The parent of a frame replaces its first field: see 'allocateNode'.
initializeFields :: FunctionCtx -> ValueEnv -> Typed -> Maybe Operand -> GrinNode -> LowerM ()
initializeFields ctx env object parent node =
  forM_ (zip [0 :: Int ..] (grinNodeFields node)) $ \(index, field) -> do
    typed <- case parent of
      Just operand | index == 0 -> pure (Typed operand Ptr)
      -- A collection before a replay can follow a finished thunk to its
      -- value. The runtime needs the address of the object in an update
      -- frame.
      _ | index == 1, isUpdateFrame -> (`Typed` Ptr) <$> (pointerValue ctx env field >>= pointerAddress)
      _ -> materialize ctx env field
    storeSlot (nodeRegion (ctxEnv ctx) node) (typedType typed) (typedOperand typed) (typedOperand object) (toInteger (8 * (index + 1 + payloadShift)))
  where
    payloadShift = nodePayloadShift (envThunkLayout (ctxEnv ctx)) (grinNodeTag node) (length (grinNodeFields node))
    isUpdateFrame = case grinNodeTag node of
      GrinClosure name _ -> name == grinUpdateFrameFunction
      _ -> False

-- | One continuation of an entry, pushed on the stack of the running
-- thread: an info-table pointer and the captured slots the caller fills.
-- The push goes through the capability, so it comes before the code loads the
-- context. Exported for harnesses that build their own entry.
allocateContinuation :: Operand -> Symbol -> Int -> LowerM Operand
allocateContinuation capability info words' = do
  object <- callRuntime "aihc_stack_push" [Ptr, I64, Ptr] [Ptr] [capability, OperandLiteral (LitInt (toInteger words')), OperandLiteral LitNull]
  target <- targetM
  let word = frameWord target info (enterStubSymbol info)
  storeSlot StackRegion (typedType word) (typedOperand word) object 0
  pure object
