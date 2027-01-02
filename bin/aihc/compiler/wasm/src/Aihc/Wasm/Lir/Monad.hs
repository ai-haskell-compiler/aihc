{-# LANGUAGE OverloadedStrings #-}

-- | The state of the compilation of a module and of a function, and the
-- operations that add a line.
module Aihc.Wasm.Lir.Monad
  ( WasmLirError (..),
    CodeModel (..),
    floatMulAddSymbol,
    Ctx (..),
    linkedName,
    symbolText,
    ModuleState (..),
    symbolAddress,
    trapMessageSymbol,
    trapSymbol,
    stackPointer,
    FunctionState (..),
    Line (..),
    LocalOp (..),
    Slot (..),
    M,
    Fn (..),
    Frame (..),
    unsupported,
    addLine,
    emit,
    emitLabel,
    emitLocal,
    trap,
    trapIf,
    known,
    getVar,
    setVar,
    define,
    withOperands,
  )
where

import Aihc.Lir.Lint (LintError)
import Aihc.Lir.Syntax
import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', put)
import Data.ByteString qualified as BS
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text

data WasmLirError
  = WasmLirLintErrors ![LintError]
  | WasmLirUnsupported !Text
  deriving (Eq, Show)

-- | How the code of a module finds the address of a symbol.
data CodeModel
  = -- | The address is a constant that the linker writes into the code.
    -- This is the model of an executable.
    Static
  | -- | The code reads the address from the Global Offset Table, because
    -- the address is not known before the host loads the module. An
    -- exported symbol is visible to the modules that the host loads later.
    -- This is the model of a shared module.
    PositionIndependent
  deriving (Eq, Show)

-- | The runtime function of a fused multiply-add. It calls the function of
-- the C library. The module does not call the C function directly, because a
-- foreign import can declare that function with a different signature. A
-- module declares each symbol with one signature only.
floatMulAddSymbol :: Type -> Text
floatMulAddSymbol ty = if ty == F32 then "aihc_lir_fmaf" else "aihc_lir_fma"

-- | The module-level facts the functions need.
data Ctx = Ctx
  { ctxSymbols :: !(Map Symbol Text),
    ctxSignatures :: !(Map Symbol Signature),
    ctxGlobals :: !(Map Symbol Type),
    ctxCodeModel :: !CodeModel
  }

-- | An internal symbol is local to its object. An inline function is
-- spliced and dropped before a backend runs, so none reaches here.
linkedName :: Linkage -> Symbol -> Text
linkedName linkage symbol =
  case linkage of
    Export -> unSymbol symbol
    Internal -> ".L" <> unSymbol symbol
    Inline -> error ("Lir inline function " <> T.unpack (unSymbol symbol) <> " reached the wasm backend")

symbolText :: Ctx -> Symbol -> Text
symbolText ctx symbol = fromMaybe (unSymbol symbol) (Map.lookup symbol (ctxSymbols ctx))

data ModuleState = ModuleState
  { moduleTraps :: !(Map Text Int),
    moduleUsesStack :: !Bool,
    moduleCodeModel :: !CodeModel
  }

-- | The instruction that pushes the address of a symbol. A static module
-- has the address as a constant. A position-independent module reads the
-- entry of the symbol in the Global Offset Table. The entry of a function
-- holds its index in the function table.
symbolAddress :: CodeModel -> Text -> Text
symbolAddress model name =
  case model of
    Static -> "i32.const\t" <> name
    PositionIndependent -> "global.get\t" <> name <> "@GOT"

trapMessageSymbol :: Int -> Text
trapMessageSymbol index = ".Llir_trap_" <> T.show index

trapSymbol :: Text
trapSymbol = "aihc_lir_trap"

stackPointer :: Text
stackPointer = "__stack_pointer"

-- Functions

data FunctionState = FunctionState
  { functionModule :: !ModuleState,
    functionLinesRev :: ![Line],
    -- | The values on the operand stack that no instruction read yet, top
    -- first.
    functionPending :: ![Var],
    -- | The operands of the current instruction that are already on the
    -- operand stack, in the order that the instruction pushes them.
    functionSkip :: ![Var],
    -- | The values that an instruction read from the operand stack.
    functionConsumed :: !(Set Var),
    -- | The next tag of a copy to a block parameter.
    functionCopies :: !Int,
    -- | Whether the operand stack holds exactly the pending values. Only
    -- then can an instruction read its operands from the stack.
    functionClean :: !Bool
  }

-- | A line of the function body. The indices of the locals are known only
-- when the whole body is complete.
data Line
  = LineText !Text
  | LineLocal !LocalOp !Slot
  | -- | The end of the code that computes a value. The value stays on the
    -- operand stack, or a @local.set@, @local.tee@, or @drop@ goes here.
    LineDef !Var
  | -- | A line of a copy from a local to a block parameter: the read of the
    -- argument or the write of the parameter.
    LineCopy !LocalOp !Var !Int

data LocalOp = LocalGet | LocalSet | LocalTee
  deriving (Eq)

-- | A local before it has an index.
data Slot
  = SlotVar !Var
  | -- | The current block index of the dispatch loop.
    SlotState
  | -- | The address of the shadow-stack frame.
    SlotFrame
  | -- | A scratch local of one value type.
    SlotScratch !Text
  deriving (Eq, Ord)

type M = StateT FunctionState (Either WasmLirError)

data Fn = Fn
  { fnCtx :: !Ctx,
    fnFunction :: !Function,
    -- | The type of each parameter and each value of the function.
    fnTypes :: !(Map Var Type),
    -- | The number of reads of each value.
    fnUses :: !(MonoidMap Var (Sum Int)),
    -- | The values that can stay on the operand stack: each one is the only
    -- result of its instruction, and only its own block reads it.
    fnCandidates :: !(Set Var),
    -- | The instructions that the code of their only reader computes, by
    -- result.
    fnDeferred :: !(Map Var Instruction),
    fnBlocks :: !(Map Label Block),
    fnBlockIndex :: !(Map Label Int),
    fnBlockParameters :: !(MonoidMap Label [(Var, Type)]),
    -- | The shadow-stack frame when the function allocates stack memory.
    fnFrame :: !(Maybe Frame),
    fnAllocs :: !(Map Var Int)
  }

data Frame = Frame
  { frameSize :: !Int,
    -- | The blocks that make and remove a frame of their own, or 'Nothing'
    -- when one frame lasts for the whole function.
    frameBlocks :: !(Maybe (Set Label))
  }

unsupported :: Text -> M value
unsupported = lift . Left . WasmLirUnsupported

-- | Add a line. When an operand of the current instruction is already on
-- the operand stack, the instruction must push its operands before any
-- other code, or the code is incorrect.
addLine :: Line -> M ()
addLine line = do
  state <- get
  case functionSkip state of
    var : _ -> unsupported ("code before the operand " <> unVar var <> " that is already on the stack")
    [] -> put state {functionLinesRev = line : functionLinesRev state, functionClean = False}

emit :: Text -> M ()
emit line = addLine (LineText ("\t" <> line))

emitLabel :: Text -> M ()
emitLabel line = addLine (LineText line)

emitLocal :: LocalOp -> Slot -> M ()
emitLocal op slot = addLine (LineLocal op slot)

trapIndex :: Text -> M Int
trapIndex message = do
  state <- get
  let traps = moduleTraps (functionModule state)
  case Map.lookup message traps of
    Just index -> pure index
    Nothing -> do
      let index = Map.size traps
      put state {functionModule = (functionModule state) {moduleTraps = Map.insert message index traps}}
      pure index

-- | Report a trap message and stop.
trap :: Text -> M ()
trap message = do
  index <- trapIndex message
  model <- gets (moduleCodeModel . functionModule)
  emit (symbolAddress model (trapMessageSymbol index))
  emit ("i64.const\t" <> T.show (BS.length (Text.encodeUtf8 message)))
  emit ("call\t" <> trapSymbol)
  emit "unreachable"

-- | Trap when the value on the stack is nonzero.
trapIf :: Text -> M ()
trapIf message = do
  emit "if"
  trap message
  emit "end_if"

known :: Fn -> Var -> M ()
known fn var = unless (Map.member var (fnTypes fn)) (unsupported ("unknown value " <> unVar var))

-- | Read a value from its local. A value that is still on the operand
-- stack goes into its local when its instruction completes.
getVar :: Fn -> Var -> M ()
getVar fn var = do
  known fn var
  modify' $ \state -> state {functionPending = filter (/= var) (functionPending state)}
  emitLocal LocalGet (SlotVar var)

setVar :: Fn -> Var -> M ()
setVar fn var = do
  known fn var
  emitLocal LocalSet (SlotVar var)

-- | Complete the code of a value that is on the operand stack. A value
-- that no code reads is dropped. A candidate stays on the stack until an
-- instruction reads it from there or from its local.
define :: Fn -> Var -> M ()
define fn var
  | MonoidMap.nullKey var (fnUses fn) = emit "drop"
  | Set.member var (fnCandidates fn) = do
      addLine (LineDef var)
      modify' $ \state -> state {functionPending = var : functionPending state}
  | otherwise = setVar fn var

-- | Run the code of an instruction that pushes these operands first. The
-- longest prefix of the operands that is on the top of the operand stack
-- stays there, and the code does not push it again. This is possible only
-- when no code of an enclosing instruction pushed a value yet.
withOperands :: [Operand] -> M a -> M a
withOperands operands action = do
  clean <- functionClean <$> get
  modify' $ \state ->
    let pending = functionPending state
        vars = [var | OperandVar var <- takeWhile isVarOperand operands]
        fits n = reverse (take n pending) == take n vars
        most = if clean then min (length vars) (length pending) else 0
        count = fromMaybe 0 (find fits [most, most - 1 .. 1])
        taken = take count vars
     in state
          { functionPending = drop count pending,
            functionSkip = taken,
            functionConsumed = foldr Set.insert (functionConsumed state) taken
          }
  result <- action
  skip <- functionSkip <$> get
  case skip of
    var : _ -> unsupported ("the operand " <> unVar var <> " stays on the stack")
    [] -> do
      -- The code of an instruction keeps the values below its operands.
      modify' $ \state -> state {functionClean = clean}
      pure result
  where
    isVarOperand operand = case operand of
      OperandVar _ -> True
      OperandLiteral _ -> False
