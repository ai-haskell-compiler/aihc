{-# LANGUAGE OverloadedStrings #-}

-- | The monad of the lowering, its state, and the construction of blocks.
module Aihc.Lir.Lower.Monad
  ( Typed (..),
    LowerUnit (..),
    Helper (..),
    LowerState (..),
    UnitState (..),
    Replay (..),
    Safepoint (..),
    Context (..),
    contextOperands,
    contextTypes,
    LowerM,
    failWith,
    envSettings,
    externItems,
    getsUnit,
    modifyUnit,
    fresh,
    freshLabel,
    requireExtern,
    requireExternData,
    referenceGlobal,
    staticPointer,
    referenceConstructorInfo,
    emitItem,
    beginBlock,
    beginColdBlock,
    emit,
    emitValue,
    terminate,
    finishFunction,
    contextFunction,
    finishFunctionWith,
    targetM,
    wordType,
    wordField,
    freshContext,
    currentContext,
    setContext,
    branchWith,
    runningArguments,
    coerce,
    coerceTo,
    addrLiteralSymbol,
    FunctionCtx (..),
    ValueEnv,
    varBase,
    pointerTagsM,
    materialize,
    pointerValue,
    addressAsCode,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerError (..), LowerOptions (..), LowerTarget (..), ModuleSettings (..))
import Aihc.Lir.Lower.Layout (ApplyShape, globalSymbol, normalizedLiteralInteger, numberedName)
import Aihc.Lir.Lower.Env (ConstructorStage (..), InfoSource (..), LowerEnv (..), RuntimeInfoKey (..))
import Aihc.Lir.Lower.Program (constructorStageSymbol)
import Aihc.Lir.Simplify (simplifyFunction)
import Aihc.Lir.Syntax
import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', put)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | An operand together with its Lir type.
data Typed = Typed
  { typedOperand :: !Operand,
    typedType :: !Type
  }
  deriving (Eq, Show)

-- | Function bodies are separate from the shared conversion metadata.
data LowerUnit = LowerUnit !LowerEnv !GrinProgram

-- | Shared functions that lowered code tail-calls.
data Helper
  = HelperEval
  | -- | The runtime takes an object that the code of an enumeration cannot
    -- finish: a claimed thunk, an interrupted evaluation, or any object when
    -- the thread must stop or its stack chunk is full.
    HelperEvalSlow
  | -- | The end of an evaluation of an object that is not a thunk of the
    -- program. See 'compileEvaluated'.
    HelperEvaluated
  | -- | Evaluation without an update frame, for a single-entry thunk.
    HelperEvalSingleEntry
  | -- | The update of a thunk with a value, for the continuation of its
    -- evaluation.
    HelperCpsUpdate
  | HelperResume
  | HelperExit
  | HelperCStringLength
  | HelperContinue ![Type]
  | -- | Apply one to 'grinApplyGroupLimit' argument groups to a function.
    -- Each argument says whether it is a root. See 'ApplyShape'.
    HelperApply ![ApplyShape]
  | -- | The code of the frame that an over-saturated application pushes: it
    -- applies the function that arrives to the argument groups the frame
    -- holds.
    HelperApplyFrame ![ApplyShape]
  | -- | Continue with one value that arrives as a raw slot: the runtime
    -- does not know whether it is a pointer, so the info table decides.
    HelperContinueSlot
  | HelperApplySlot
  | -- | Collect for a reservation of a function whose code before the
    -- reservation has no effect, then enter that function again with its
    -- relocated arguments. The arguments have the types of
    -- 'helperShape'. The replay info table that it takes says which
    -- arguments are roots. See 'Replay'.
    HelperCollectReplay ![Type]
  | -- | Enter a function with the arguments in the replay slots of the
    -- capability. The collection helper goes there after a collection. The
    -- runtime Lir unit goes there from the entry of a replay closure: the
    -- state of a function that a context switch or an asynchronous
    -- exception interrupted at its replay reservation. See 'Replay'.
    HelperReplayEntry ![Type]
  | -- | The entry of each replay closure. It puts the code and the
    -- arguments of the closure into the replay slots.
    HelperReplayClosure
  | -- | Push the frame of a continuation and evaluate a value. A program
    -- with an enumeration uses it when the frame does not fit in the stack
    -- chunk, or when the thread must stop.
    HelperPushEval ![Type]
  | -- | The slow branch of a WHNF test that pushes the frame of a
    -- continuation and evaluates the value. It takes the value, the info
    -- table of the frame, and the fields of the frame, which have these
    -- types of 'helperShape'. See 'compileForce'.
    HelperForce !GrinEvalUpdate ![Type]
  deriving (Eq, Ord, Show)

-- | An open block under construction.
data OpenBlock = OpenBlock
  { openLabel :: !Label,
    openParameters :: ![(Var, Type)],
    openInstructionsRev :: ![Instruction],
    openCold :: !Bool
  }

-- | The state of the lowering. The code of a function changes the fields of
-- this record for each value, each instruction, and each block. Each change
-- copies the record, so the fields that change rarely are in 'UnitState'.
data LowerState = LowerState
  { stateUnit :: !UnitState,
    stateNext :: !Int,
    -- | Items of the current conversion action. The consumer drains this list.
    stateItemsRev :: ![Item],
    stateBlocksRev :: ![Block],
    stateOpen :: !(Maybe OpenBlock),
    -- | The context of the code under construction, when it has one.
    stateContext :: !(Maybe Context),
    -- | The store safepoint whose store comes next. See 'beginSafepoint'.
    stateSafepoint :: !(Maybe Safepoint),
    -- | How to run the function again from its entry, while the code so far
    -- has no effect. See 'Replay'.
    stateReplay :: !(Maybe Replay),
    -- | The words of the frames that the code after the next reservation
    -- pushes. See 'pushedFrameWords'.
    stateStackWanted :: !Int,
    -- | The bytes above the stack pointer that a check found in the stack
    -- chunk. A push of a frame that fits needs no check of its own.
    stateStackRoom :: !Integer,
    -- | Each heap pointer after the first object of a reservation, as a
    -- distance from the heap pointer before that object. Only a target with
    -- pointer tags fills it. Code reads an object through its pointer with
    -- the tag, so the address without the tag needs no register: the stores
    -- into the new object use the distance. The end of a function clears it.
    -- See 'bumpAllocate'.
    stateHeapPlaces :: !(Map Var (Operand, Integer))
  }

-- | The settings of the unit and the tables that its items fill.
data UnitState = UnitState
  { unitTarget :: !LowerTarget,
    unitSettings :: !ModuleSettings,
    -- | The descriptor of each cost centre so far, by the name of the
    -- function that the cost centre names.
    unitCostCentres :: !(Map FunctionName Symbol),
    -- | Whether the program has an enumeration of its thunks and closures.
    unitEnumerated :: !Bool,
    -- | Each info table of the unit so far with its source, latest first.
    -- See 'lowerInfoSources'.
    unitInfoSources :: ![(Symbol, InfoSource)],
    -- | The allocation counter of each info table so far: its index and
    -- the name the profile shows.
    unitProfileSites :: !(Map Symbol (Int, Text)),
    -- | The info table of the frames of each function that is the entry of a
    -- frame.
    unitFrameTables :: !(Map Symbol Symbol),
    -- | The ticky counter of each function so far: its index in the row.
    -- See 'countTickyEntry'.
    unitTickyFunctions :: !(Map FunctionName Int),
    -- | The number of places in the function so far that count an edge.
    -- See 'countFuzzEdge'.
    unitFuzzPlaces :: !Int,
    -- | The coverage modules of the unit so far, by the name of the
    -- module: the number of their table, their hash, and their number of
    -- boxes. See 'countCoverageTick'.
    unitCoverageModules :: !(Map BS.ByteString (Int, Integer, Integer)),
    unitExterns :: !(Map Symbol Signature),
    unitExternData :: !(Set Symbol),
    -- | The symbol of each global that the unit named so far. Each symbol
    -- is also in 'unitExternData'. See 'referenceGlobal'.
    unitGlobalSymbols :: !(Map Text Symbol),
    -- | The symbol of each constructor info table of another unit that the
    -- unit named so far. Each symbol is also in 'unitExternData'. See
    -- 'referenceConstructorInfo'.
    unitConstructorSymbols :: !(Map RuntimeInfoKey Symbol),
    unitHelpers :: !(Set Helper),
    -- | The pointer-bitmap array emitted for each distinct bitmap so far.
    unitBitmaps :: !(Map BS.ByteString Symbol),
    unitDefined :: !(Set Symbol),
    unitSignatures :: !(Map Symbol Signature),
    -- | The signatures and the externs in one map, with the signatures
    -- first. The consumer of each item reads the conventions of the calls
    -- from it, so it is kept up to date instead of made for each item.
    unitCallSignatures :: !(Map Symbol Signature),
    -- | The static reference tables that a function of the unit passes to
    -- the runtime. See 'lowerStaticReferenceTables'.
    unitSrtUses :: !(Set Symbol)
  }

-- | The entry of the function under construction and its arguments. While
-- the code since the entry only reads values, running the function again
-- from its entry with the same arguments gives the same result. Thus a
-- reservation there does not need its own collection path: the cold path
-- gives the arguments to a shared helper, which collects with the arguments
-- as roots and enters the function again with the relocated arguments. The
-- function then makes the reservation again. The relocated arguments name
-- the same values, so the code before the reservation reads the same values
-- again. A read from a frame that the entry popped is not such a read,
-- because a collection does not relocate the slots of that frame.
-- The fields are the code of the function, each argument with its type and
-- whether it is a root, and for a body that takes its frame directly, the
-- frame and its size. Such a body runs after the entry popped its frame, so
-- the collection pushes the frame again: the stack pointer goes back above
-- the frame, and the frame is a root. The collection then relocates the
-- slots of the frame, and the body loads them again.
data Replay = Replay !Symbol ![(Operand, Type, Bool)] !(Maybe (Operand, Integer))

-- | The block at a store safepoint and the roots it binds. When the barrier
-- of the store asks for a collection, the cold path spills the roots,
-- collects, and jumps back to the block with the relocated roots, so the
-- store runs again.
data Safepoint = Safepoint
  { safepointLabel :: !Label,
    safepointRoots :: ![Operand],
    -- | The top frame of the thread, when GC lowering knows it.
    safepointTop :: !(Maybe Operand)
  }

-- | The heap and stack context of the running thread. Every function of the
-- aihc convention that runs Haskell code receives it first, and gives it to
-- each function it transfers control to. Thus the register
-- allocator keeps it in registers.
--
-- The context is the heap pointer, the stack pointer, and the capability.
-- The two limits are fields of the capability, as in GHC. A heap check and
-- a stack check load the limit from the capability. Thus another thread
-- can change a limit, and the next check of the running code sees it.
--
-- The capability holds a copy of the heap pointer and the stack pointer only
-- while a C function can read them: the code stores them before such a
-- call. Lir code never changes the two limits. After a C call that can
-- allocate or collect, the code loads the heap pointer again. The stack
-- pointer changes only at a push and at the entry of a frame, and a C call
-- made from compiled code does not change it.
--
-- A stack chunk is 'stackChunkBytes' long and has that alignment. The stack
-- limit is the end of the chunk that holds the last pushed byte, and the
-- runtime changes it when the stack pointer goes into another chunk. A push
-- fits when the new stack pointer is not above the limit.
data Context = Context
  { contextHeap :: !Operand,
    contextStack :: !Operand,
    contextBase :: !Operand
  }
  deriving (Eq, Show)

-- | The context values in the order of the parameters.
contextOperands :: Context -> [Operand]
contextOperands context = [contextHeap context, contextStack context, contextBase context]

-- | The types of the context parameters.
contextTypes :: [Type]
contextTypes = [Ptr, Ptr, Ptr]

type LowerM = StateT LowerState (Either LowerError)

failWith :: LowerError -> LowerM value
failWith = lift . Left

envSettings :: LowerEnv -> ModuleSettings
envSettings = lowerSettings . envOptions

externItems :: UnitState -> [Item]
externItems unit =
  [ItemExternFunction (ExternFunction symbol signature) | (symbol, signature) <- Map.toAscList (unitExterns unit), symbol `Set.notMember` unitDefined unit]
    <> [ItemExternData symbol | symbol <- Set.toAscList (unitExternData unit), symbol `Set.notMember` unitDefined unit]

-- State helpers

getsUnit :: (UnitState -> value) -> LowerM value
getsUnit field = gets (field . stateUnit)

modifyUnit :: (UnitState -> UnitState) -> LowerM ()
modifyUnit change = modify' (\state -> state {stateUnit = change (stateUnit state)})

fresh :: Text -> LowerM Var
fresh base = Var <$> freshName base

freshLabel :: Text -> LowerM Label
freshLabel base = Label <$> freshName base

-- | The name is evaluated here, because a thunk of the name would keep the
-- old state alive.
freshName :: Text -> LowerM Text
freshName base = do
  state <- get
  put state {stateNext = stateNext state + 1}
  pure $! numberedName base (stateNext state)

requireExtern :: Symbol -> [Type] -> [Type] -> LowerM ()
requireExtern symbol parameters results =
  modifyUnit $ \unit ->
    let signature = Signature parameters results CConvention
     in unit
          { unitExterns = Map.insertWith (\_ old -> old) symbol signature (unitExterns unit),
            unitCallSignatures = Map.insertWith (\_ old -> old) symbol signature (unitCallSignatures unit)
          }

requireExternData :: Symbol -> LowerM ()
requireExternData symbol = modifyUnit $ \unit -> unit {unitExternData = Set.insert symbol (unitExternData unit)}

-- | The symbol of a global that the unit names. The unit records the
-- symbol as external data. A unit names the same global many times, so the
-- unit renders the symbol one time and keeps it.
referenceGlobal :: Text -> LowerM Symbol
referenceGlobal name = do
  known <- getsUnit (Map.lookup name . unitGlobalSymbols)
  case known of
    Just symbol -> pure symbol
    Nothing -> do
      let symbol = globalSymbol name
      requireExternData symbol
      modifyUnit $ \unit -> unit {unitGlobalSymbols = Map.insert name symbol (unitGlobalSymbols unit)}
      pure symbol

-- | The pointer to the static object of a symbol. See 'lowerStaticPad'.
staticPointer :: Symbol -> LowerM Operand
staticPointer symbol = do
  pad <- lowerStaticPad <$> targetM
  if pad == 0
    then pure (OperandLiteral (LitSymbol symbol))
    else typedOperand <$> emitValue "static" Ptr (PtrAdd (OperandLiteral (LitSymbol symbol)) (OperandLiteral (LitInt pad)))

-- | The symbol of a constructor info table that the unit names and does not
-- define. The unit renders the symbol one time, as 'referenceGlobal' does.
referenceConstructorInfo :: Text -> ConstructorStage -> LowerM Symbol
referenceConstructorInfo name stage = do
  let key = ConstructorRuntimeInfo name stage
  known <- getsUnit (Map.lookup key . unitConstructorSymbols)
  case known of
    Just symbol -> pure symbol
    Nothing -> do
      let symbol = constructorStageSymbol name stage
      requireExternData symbol
      modifyUnit $ \unit -> unit {unitConstructorSymbols = Map.insert key symbol (unitConstructorSymbols unit)}
      pure symbol

emitItem :: Item -> LowerM ()
emitItem item = do
  state <- get
  let unit = stateUnit state
      next = case item of
        ItemFunction function ->
          unit
            { unitDefined = Set.insert (functionName function) (unitDefined unit),
              unitSignatures = Map.insert (functionName function) (functionSignature function) (unitSignatures unit),
              unitCallSignatures = Map.insert (functionName function) (functionSignature function) (unitCallSignatures unit)
            }
        ItemData value -> unit {unitDefined = Set.insert (dataName value) (unitDefined unit)}
        _ -> unit
  put state {stateUnit = next, stateItemsRev = item : stateItemsRev state}

beginBlock :: Label -> [(Var, Type)] -> LowerM ()
beginBlock = beginBlockWith False

-- | Open a slow-path block that runs rarely, such as a collection.
beginColdBlock :: Label -> [(Var, Type)] -> LowerM ()
beginColdBlock = beginBlockWith True

beginBlockWith :: Bool -> Label -> [(Var, Type)] -> LowerM ()
beginBlockWith cold label parameters = do
  state <- get
  case stateOpen state of
    Just _ -> failWith (LowerUnsupportedExpression "internal: block opened inside another block")
    Nothing -> put state {stateOpen = Just (OpenBlock label parameters [] cold)}

emit :: [Var] -> Operation -> LowerM ()
emit results operation = do
  state <- get
  case stateOpen state of
    Nothing -> failWith (LowerUnsupportedExpression "internal: instruction outside a block")
    Just open -> put state {stateOpen = Just open {openInstructionsRev = Instruction results operation : openInstructionsRev open}}

-- | Emit an operation with one fresh result.
emitValue :: Text -> Type -> Operation -> LowerM Typed
emitValue base ty operation = do
  var <- fresh base
  emit [var] operation
  pure (Typed (OperandVar var) ty)

terminate :: Terminator -> LowerM ()
terminate terminator = do
  state <- get
  case stateOpen state of
    Nothing -> failWith (LowerUnsupportedExpression "internal: terminator outside a block")
    Just open ->
      put
        state
          { stateOpen = Nothing,
            stateBlocksRev = Block (openLabel open) (openParameters open) (reverse (openInstructionsRev open)) terminator (openCold open) : stateBlocksRev state
          }

-- | Collect the blocks emitted since the last function into a function item.
finishFunction :: Symbol -> Linkage -> [(Var, Type)] -> [Type] -> CallingConvention -> LowerM ()
finishFunction symbol linkage parameters results convention = do
  simplify <- getsUnit (moduleSimplify . unitSettings)
  finishFunctionWith (if simplify then simplifyFunction else id) symbol linkage parameters results convention

-- | Define a function of the calling convention of compiled code. The body
-- starts in the entry block, and gives the parameters after the context.
contextFunction :: Symbol -> Linkage -> (Context -> LowerM [(Var, Type)]) -> LowerM ()
contextFunction symbol linkage body = do
  (context, contextParameters) <- freshContext
  beginBlock (Label "entry") []
  parameters <- body context
  finishFunction symbol linkage (contextParameters <> parameters) [] AihcConvention

-- | 'finishFunction' with the given passes.
finishFunctionWith :: (Function -> Function) -> Symbol -> Linkage -> [(Var, Type)] -> [Type] -> CallingConvention -> LowerM ()
finishFunctionWith passes symbol linkage parameters results convention = do
  state <- get
  when (isJust (stateOpen state)) $ failWith (LowerUnsupportedExpression "internal: function finished with an open block")
  put state {stateBlocksRev = [], stateHeapPlaces = Map.empty}
  frames <- getsUnit unitFrameTables
  emitItem
    ( ItemFunction $
        passes
          Function
            { functionName = symbol,
              functionLinkage = linkage,
              functionParameters = parameters,
              functionResults = results,
              functionConvention = convention,
              functionBlocks = reverse (stateBlocksRev state),
              functionInfo = Map.lookup symbol frames
            }
    )

-- Target layout

targetM :: LowerM LowerTarget
targetM = getsUnit unitTarget

-- | The integer type with the width of a capability word.
wordType :: LowerTarget -> Type
wordType target = if lowerWordSize target == 8 then I64 else I32

-- | A word-sized integer field of a data object.
wordField :: LowerTarget -> Integer -> DataField
wordField target = DataInt (wordType target)

-- | Fresh parameters for a context.
freshContext :: LowerM (Context, [(Var, Type)])
freshContext = do
  vars <- mapM fresh ["hp", "sp", "base"]
  case map OperandVar vars of
    [heap, stack, base] -> pure (Context heap stack base, zip vars contextTypes)
    _ -> failWith (LowerUnsupportedExpression "internal: context arity")

-- | The context of the code under construction.
currentContext :: LowerM Context
currentContext = gets stateContext >>= maybe (failWith (LowerUnsupportedExpression "internal: code without a context")) pure

-- | Set the context of the code under construction.
-- The room above the stack pointer is known only for the stack pointer that
-- the check read, so a new stack pointer has no known room.
setContext :: Context -> LowerM ()
setContext context = modify' $ \state ->
  state
    { stateContext = Just context,
      stateStackRoom = if fmap contextStack (stateContext state) == Just (contextStack context) then stateStackRoom state else 0
    }

-- | Compile one branch. The next branch starts with the context this branch
-- started with.
branchWith :: LowerM value -> LowerM value
branchWith action = do
  context <- gets stateContext
  replay <- gets stateReplay
  room <- gets stateStackRoom
  result <- action
  modify' (\state -> state {stateContext = context, stateReplay = replay, stateStackRoom = room})
  pure result

-- | The context, the first arguments of each transfer to Haskell code.
runningArguments :: LowerM [Operand]
runningArguments = contextOperands <$> currentContext

-- Coercion

-- | Convert a typed operand to a type. Pointers and words convert both ways.
-- Narrow C integers widen with sign extension and narrow with truncation.
coerce :: Type -> Typed -> LowerM Operand
coerce ty (Typed operand actual)
  | ty == actual = pure operand
  | otherwise =
      case (actual, ty) of
        (Ptr, I64) -> result (PtrToInt operand)
        (I64, Ptr) -> result (PtrFromInt operand)
        (I64, I8) -> result (Convert Trunc I64 operand I8)
        (I64, I16) -> result (Convert Trunc I64 operand I16)
        (I64, I32) -> result (Convert Trunc I64 operand I32)
        (I32, I64) -> result (Convert SExt I32 operand I64)
        (Ptr, I32) -> do
          word <- result (PtrToInt operand)
          result (Convert Trunc I64 word I32)
        (I32, Ptr) -> do
          word <- result (Convert SExt I32 operand I64)
          result (PtrFromInt word)
        -- A Float# value travels as its bit pattern in the low 32 bits of an
        -- integer slot, and a Double# value as its 64-bit pattern, so the C
        -- ABI reads them as floats rather than converting the number.
        (I64, F64) -> result (Convert Bitcast I64 operand F64)
        (I64, F32) -> do
          narrow <- typedOperand <$> emitValue "coerced" I32 (Convert Trunc I64 operand I32)
          result (Convert Bitcast I32 narrow F32)
        _ -> failWith (LowerUnsupportedValue ("cannot convert " <> T.pack (show actual) <> " to " <> T.pack (show ty)))
  where
    result operation = typedOperand <$> emitValue "coerced" ty operation

coerceTo :: Type -> Typed -> LowerM Typed
coerceTo ty typed = (`Typed` ty) <$> coerce ty typed

addrLiteralSymbol :: LowerEnv -> BS.ByteString -> LowerM Symbol
addrLiteralSymbol env bytes =
  maybe (failWith (LowerUnsupportedValue "unregistered Addr# literal")) pure (Map.lookup bytes (envAddrLiterals env))

-- Functions

data FunctionCtx = FunctionCtx
  { ctxEnv :: !LowerEnv,
    ctxFunctionName :: !FunctionName,
    -- | The function's static reference table, or null when its code reaches
    -- no traced static object. A running function has no heap object to
    -- carry its table, so its safepoints pass it to the collector.
    ctxSrt :: !Operand,
    ctxCodeSlot :: !(Maybe Operand),
    ctxCompactResult :: !(Maybe Operand),
    ctxForeignFrame :: !(Maybe Operand),
    ctxRoots :: !(Maybe Operand)
  }

type ValueEnv = Map GrinVar Typed

varBase :: GrinVar -> Text
varBase var
  -- Most names have no such character, and they need no copy.
  | T.any special name = T.filter (not . special) name
  | otherwise = name
  where
    name = grinVarName var
    special character = character == '"' || character == '\\'

pointerTagsM :: LowerM Bool
pointerTagsM = lowerPointerTags <$> targetM

-- | A GRIN value as a typed Lir operand.
materialize :: FunctionCtx -> ValueEnv -> GrinValue -> LowerM Typed
materialize ctx env value =
  case value of
    GrinVarValue var ->
      case Map.lookup var env of
        Just typed -> pure typed
        Nothing -> globalReference (grinVarName var)
    GrinGlobalValue name -> globalReference name
    GrinLitValue literal ->
      case literal of
        GrinLitAddr bytes -> do
          symbol <- addrLiteralSymbol (ctxEnv ctx) bytes
          pure (Typed (OperandLiteral (LitSymbol symbol)) Ptr)
        -- The filler of an unused pointer slot of an unboxed sum. It has
        -- the pointer type: on wasm32 a pointer is narrower than an
        -- integer, and the type of a call or a continuation must match the
        -- type that the receiver expects.
        GrinLitInt runtimeRep 0
          | isPointerRuntimeRep runtimeRep -> pure (Typed (OperandLiteral LitNull) Ptr)
        _ -> case normalizedLiteralInteger literal of
          Just integer -> pure (Typed (OperandLiteral (LitInt integer)) I64)
          Nothing -> failWith (LowerUnsupportedValue "string literal")
  where
    globalReference name = do
      symbol <- referenceGlobal name
      (`Typed` Ptr) <$> staticPointer symbol

pointerValue :: FunctionCtx -> ValueEnv -> GrinValue -> LowerM Operand
pointerValue ctx env value = materialize ctx env value >>= coerce Ptr

-- | Code and data pointers have the same ABI width, but distinct Lir types.
addressAsCode :: FunctionCtx -> Operand -> LowerM Operand
addressAsCode ctx pointer = do
  slot <- maybe (failWith (LowerUnsupportedExpression "dynamic call has no code slot")) pure (ctxCodeSlot ctx)
  emit [] (Store Ptr pointer (byteAddress slot 0) (wordAlignment 1))
  typedOperand <$> emitValue "function_code" Code (Load Code (byteAddress slot 0) (wordAlignment 1))
