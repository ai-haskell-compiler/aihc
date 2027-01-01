{-# LANGUAGE OverloadedStrings #-}

-- | Architecture-neutral LIR walk for the native backends.
--
-- Each backend supplies encoding and register names. This module walks
-- traps, data, globals, frames, slot elision, blocks, terminators, and
-- instructions.
module Aihc.Native.Lir
  ( BranchTest (..),
    CArgumentLocation (..),
    Ctx (..),
    Fused (..),
    Fusion (..),
    Layout (..),
    Location (..),
    MoveSource (..),
    NativePlatform (..),
    NativeBackend (..),
    NativeM,
    ObjectState (..),
    SlotEffect (..),
    Source (..),
    cArgumentLayoutWith,
    cTailCallFrame,
    cTailNeedsCall,
    calleeSignature,
    canonicalInteger,
    compileNativeStatements,
    compileNativeTo,
    legalizeFunction,
    selectNativeItem,
    finishNativeTo,
    SelectionState,
    initialSelectionState,
    isStub,
    functionPlace,
    referenceTrap,
    releaseHeldJump,
    selectionTrapOrder,
    selectionTraps,
    displaceSource,
    elideSlotReloadsWith,
    frameBytes,
    freshLabel,
    home,
    literalBits,
    log2,
    minimumSigned,
    operandIn,
    operandSource,
    operandTo,
    overflowBytes,
    overflowSlot,
    parallelMove,
    trapLabel,
    trapStubLabel,
    typeBytes,
    unsupported,
  )
where

import Aihc.Lir.Division (lowerConstantDivision, lowerWideDivision)
import Aihc.Lir.Inline (prepareCheckedModule, prepareModule)
import Aihc.Lir.Lint (LintError)
import Aihc.Lir.RegAlloc (Allocation (..), Interval (..), RegisterTables, allocateRegistersFor, operationReads, readCounts, terminatorReads)
import Aihc.Lir.Resolve (resolvedSwitchCaseValue, unresolvedConstant)
import Aihc.Lir.Syntax
import Aihc.Native.Move (orderMoves)
import Aihc.Native.Object (Name (..), SectionRole (..))
import Control.Applicative ((<|>))
import Control.Monad (forM, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), get, gets, modify, put, runStateT)
import Data.Bits qualified as Bits
import Data.ByteString qualified as BS
import Data.Either (fromRight)
import Data.Int (Int64)
import Data.List (foldl')
import Data.List qualified as List
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32, double2Float)

-- Object state

-- | Trap messages of one object, and the next private label index.
data ObjectState = ObjectState
  { objectTraps :: !(Map Text Int),
    -- | The number of the next fresh label, which names it.
    objectNextLabel :: !Int,
    -- | The number of the next private label of any kind.
    objectNextId :: !Int,
    -- | Whether a trap branch goes to a trampoline of the function rather
    -- than to the stub of the object. A backend whose conditional branch
    -- has a short reach keeps the stub within reach this way.
    objectLocalTraps :: !Bool,
    -- | The index of the function being compiled, and the traps it has
    -- referenced so far, by message.
    objectFunctionIndex :: !Int,
    objectFunctionTraps :: !(Map Text (Int, Name)),
    -- | The trap messages that the function being compiled referenced, each
    -- one time, the last one first.
    objectTrapOrder :: ![Text],
    -- | The blocks of the function being compiled whose call is in a branch
    -- table. See 'directCalls'.
    objectSlotCalls :: !(Set Label)
  }

type NativeM error = StateT ObjectState (Either error)

-- | The rules of the operating system that instruction selection must obey.
-- One architecture can have a backend for each platform.
data NativePlatform
  = DarwinPlatform
  | LinuxPlatform
  deriving (Eq, Show)

-- | Encoding and register names of one native backend.
data NativeBackend statement register error = NativeBackend
  { nbLintErrors :: [LintError] -> error,
    nbUnsupported :: Text -> error,
    nbPlatform :: !NativePlatform,
    nbSymbol :: Symbol -> Text,
    -- | The integer argument registers of the C convention.
    nbArgumentRegisters :: ![register],
    -- | The argument registers of the aihc convention. They can differ from
    -- the C registers and there can be more of them.
    nbAihcArgumentRegisters :: ![register],
    -- | Whether an aihc parameter after the argument registers lives in its
    -- incoming slot. Then the slots of the stack block count down from
    -- the end of the block, and the end of the block stays at the same
    -- address through a tail call. Thus an argument that a tail call passes
    -- at the same position needs no move. Otherwise, the slots count up
    -- from the start of the block, and the prologue moves each parameter to
    -- a home of its own.
    nbOverflowHomes :: !Bool,
    -- | Whether an arithmetic instruction writes its result over its left
    -- operand. Then a left operand from a slot or a constant goes directly
    -- to the result register, which saves a move through the scratch
    -- register.
    nbTwoAddress :: !Bool,
    nbResultRegisters :: ![register],
    nbPreservedRegisters :: ![register],
    nbScratchLeft :: register,
    nbScratchRight :: register,
    nbCycleScratch :: register,
    nbSlotMoveScratch :: register,
    nbFrameOverhead :: Int,
    -- | The bytes below the stack pointer that a signal handler leaves
    -- alone. An aihc function that makes no call and spills no more than
    -- that keeps its slots there and sets up no frame.
    nbRedZone :: !Int,
    nbReturnAddressGap :: Int,
    nbMaxFrameBytes :: !(Maybe Int),
    nbCodeAlign :: Int,
    nbAfterObject :: ![statement],
    -- | Replace the operations that the target has no instruction for,
    -- before register allocation. See 'legalizeFunction'.
    nbLegalize :: !(Maybe (Function -> Function)),
    nbRegistersFor :: CallingConvention -> Function -> RegisterTables register,
    nbSection :: SectionRole -> statement,
    nbAlign :: Int -> statement,
    nbGlobal :: Text -> statement,
    nbLabel :: Name -> statement,
    -- | A label that is some bytes after this position.
    nbLabelAfter :: Int -> Name -> statement,
    -- | The label of a function that the code before it runs into.
    nbInnerLabel :: Text -> statement,
    nbBytes :: BS.ByteString -> statement,
    nbWord :: Int -> Word64 -> statement,
    nbQuad :: Word64 -> statement,
    nbQuadSymbol :: Text -> statement,
    nbQuadSymbolAddend :: Text -> Int64 -> statement,
    nbAsCode :: statement -> Maybe SlotEffect,
    -- | The name of a label statement.
    nbLabelName :: statement -> Maybe Name,
    -- | The labels a branch statement can go to, and whether the next
    -- statement can follow it. Without this function, the reload pass
    -- forgets all that it knows at each label.
    nbBranchTargets :: Maybe (statement -> Maybe ([Name], Bool)),
    -- | Join adjacent statements during emission, when the backend has a
    -- pair to join.
    nbCombine :: !(Maybe (statement -> statement -> Maybe statement)),
    nbRenderTraps :: [(Text, Int)] -> [statement],
    -- | The bytes before the code of a stack frame, from the symbol of the code
    -- and the symbol of its info table. The last four bytes are the offset of
    -- the table from the code. They are eight bytes, so the code stays
    -- aligned to eight bytes.
    nbInfoPrefix :: !(Text -> Text -> [statement]),
    -- | The first instruction of the code of a frame: a @nop@ that a return
    -- to a marked frame jumps past. See AIHC_FRAME_PROCESSED in
    -- core-libs/aihc-rts/native/aihc_runtime.h.
    nbInfoEntry :: ![statement],
    -- | A trampoline of one function: its local label and an unconditional
    -- branch to the trap stub with the given label. A backend whose
    -- conditional branch reaches the whole object gives 'Nothing'.
    nbTrapTrampoline :: !(Maybe (Name -> Text -> [statement])),
    nbPrologueFrame :: Bool -> Int -> [statement],
    -- | The moves of the C parameters to their homes, including the stack
    -- parameters. The C parameter layout is specific to each target.
    nbCParameterMoves :: Ctx register -> [statement],
    -- | Some C tail calls require a call and return with a saved return address.
    nbTailCallFrame :: Map Symbol Signature -> Function -> Bool,
    nbLeaveFrame :: Ctx register -> Int -> [statement],
    -- | The frame of one block that calls, in a function without a frame
    -- for its full body: the bytes above the stack pointer where the stack
    -- allocations start, and the statements that make and remove a frame
    -- of the given size. The size includes those bytes and is a multiple
    -- of 16. See 'blockFrameLabels'.
    nbBlockFrameBase :: Int,
    nbBlockFrameEnter :: Int -> [statement],
    nbBlockFrameLeave :: Int -> [statement],
    -- | How far the stack pointer goes down for a block frame of a size.
    nbBlockFrameDrop :: Int -> Int,
    nbSaveReg :: register -> Int -> statement,
    nbReturn :: Ctx register -> [statement],
    nbLoadSlot :: register -> Int -> statement,
    nbStoreSlot :: register -> Int -> statement,
    -- | Store registers at frame slots, and load them, in the order given.
    -- A backend can join two slots that are next to each other.
    nbStoreSlots :: [(register, Int)] -> [statement],
    nbLoadSlots :: [(register, Int)] -> [statement],
    nbMove :: register -> register -> [statement],
    nbLiteralInto :: Type -> register -> Literal -> [statement],
    nbStoreSlotImmediate :: Int -> Integer -> Maybe statement,
    nbCanonicalize :: Type -> register -> [statement],
    nbFloatFromVec :: Type -> Int -> register -> [statement],
    nbFloatToVec :: Type -> register -> Int -> [statement],
    nbJump :: Name -> statement,
    nbCanFuseBitTest :: !Bool,
    -- | Whether a branch can test a mask of more than one bit.
    nbCanFuseMaskTest :: Integer -> Bool,
    nbCanFuseFloatCompare :: CompareOp -> Bool,
    -- | Whether a compare of a branch can read one operand from memory. Then
    -- a load that only the compare reads, with no write to memory and no
    -- call after it in the block, becomes an operand of the compare.
    nbCanFuseLoadCompare :: !Bool,
    nbConditionTest :: Ctx register -> Maybe Fused -> Operand -> NativeM error ([statement], BranchTest statement error),
    -- | Compare a register with a constant once, then branch to the label
    -- of the first comparison that holds. The comparisons are 'Eq', 'LtU',
    -- and 'GtU'. When none holds, the code continues after the branches.
    nbCompareAndBranches :: Ctx register -> Type -> register -> Integer -> [(CompareOp, Name)] -> [statement],
    -- | The dispatch of a branch table: the type, the register, the value of the
    -- first slot, the number of slots, the no-match label, and the label of
    -- the table. The code goes to the no-match label when the value is
    -- outside the slots, and otherwise to the jump of its slot. The table
    -- that follows is one 'nbJump' for each slot, so a backend that has a
    -- table needs jumps of one fixed size. 'Nothing' when the backend has no
    -- table or cannot dispatch these slots.
    nbTableJump :: Name -> statement,
    nbBranchTable :: !(Maybe (Ctx register -> Type -> register -> Integer -> Int -> Name -> Name -> Maybe [statement])),
    nbCReturnFloat :: CallingConvention -> [Type] -> [statement],
    -- | Select a logical operation with a constant rotated right operand.
    nbRotatedBinary :: Maybe (BinaryOp -> Type -> register -> register -> register -> Int -> [statement]),
    -- | Select an addition of an operand that is shifted left by a constant.
    -- The first function tells if the backend has the form for a count. The
    -- second gives the instructions from the destination, the left operand,
    -- the operand to shift, and the count.
    nbShiftedAdd :: Maybe (Int -> Bool, register -> register -> register -> Int -> [statement]),
    -- | Select a load from a base plus an index that is shifted left by a
    -- count plus a constant displacement. The first function tells if the
    -- backend has the form for the type, the count, and the displacement.
    -- The second gives the instructions from the type, the destination, the
    -- base, the index, the count, and the displacement.
    nbIndexedLoad :: Maybe (Type -> Int -> Integer -> Bool, Type -> register -> register -> register -> Int -> Integer -> [statement]),
    -- | Keep the carry of an addition, or the borrow of a subtraction, in the
    -- flags until the next instruction adds it to a value. The first
    -- function gives the operation without its second result, from the
    -- type, the destination, and the two operands. The second function
    -- gives the addition from the destination and the value.
    nbCarryIncrement :: Maybe (WideOp -> Type -> register -> register -> register -> [statement], WideOp -> register -> register -> [statement]),
    nbBinary :: Ctx register -> BinaryOp -> Type -> register -> register -> Operand -> NativeM error [statement],
    nbUnary :: UnaryOp -> Type -> register -> register -> [statement],
    nbWide :: WideOp -> Type -> register -> register -> register -> register -> [statement],
    nbQuotRemWide :: Maybe (Ctx register -> register -> register -> Operand -> Operand -> Operand -> NativeM error [statement]),
    nbCompare :: Ctx register -> CompareOp -> Type -> register -> Operand -> Operand -> [statement],
    nbFloatBinary :: FloatBinaryOp -> Type -> register -> register -> register -> [statement],
    nbFloatUnary :: FloatUnaryOp -> Type -> register -> register -> [statement],
    -- | A fused multiply-add: the type, the destination, and the three
    -- operands of @a * b + c@.
    nbFloatMulAdd :: Ctx register -> Type -> register -> Operand -> Operand -> Operand -> [statement],
    nbConvert :: Ctx register -> ConvertOp -> Type -> Type -> register -> register -> NativeM error [statement],
    nbSelect :: Ctx register -> Type -> register -> Operand -> Operand -> Operand -> [statement],
    nbLoad :: Ctx register -> Type -> Operand -> Integer -> register -> [statement],
    nbStore :: Ctx register -> Type -> Operand -> Operand -> Integer -> [statement],
    -- | An atomic load and an atomic store with an order, a base, and an
    -- offset. A dependent load is a plain 'nbLoad', which keeps the address
    -- dependency on both native targets.
    nbLoadAtomic :: Ctx register -> MemoryOrder -> Type -> Operand -> Integer -> register -> [statement],
    nbStoreAtomic :: Ctx register -> MemoryOrder -> Type -> Operand -> Operand -> Integer -> [statement],
    -- | A compare and swap: the destination, the expected value, the
    -- replacement, the base, and the offset.
    nbCompareSwap :: Ctx register -> MemoryOrder -> Type -> register -> Operand -> Operand -> Operand -> Integer -> NativeM error [statement],
    nbAtomicRmw :: Ctx register -> AtomicOp -> MemoryOrder -> Type -> register -> Operand -> Operand -> Integer -> NativeM error [statement],
    nbFence :: MemoryOrder -> [statement],
    nbPtrAdd :: Ctx register -> register -> Operand -> register -> [statement],
    nbStackAddr :: register -> Int -> [statement],
    nbGlobalLoad :: register -> Text -> [statement],
    nbGlobalStore :: register -> Text -> [statement],
    nbCall :: Ctx register -> Either Symbol Signature -> [Operand] -> [Var] -> NativeM error [statement],
    nbCallIndirect :: Ctx register -> Operand -> [Operand] -> Signature -> [Var] -> NativeM error [statement],
    nbTailCall :: Ctx register -> Either Text Operand -> CallingConvention -> [Type] -> [Operand] -> NativeM error [statement]
  }

-- | How a branch tests a condition.
data BranchTest statement error = BranchTest
  { btWhen :: Name -> NativeM error [statement],
    btUnless :: Name -> NativeM error [statement]
  }

-- | The frame of one function. Offsets are bytes above the stack pointer
-- after the prologue.
data Layout register = Layout
  { layoutRegisters :: !(Map Var register),
    layoutSlots :: !(Map Var Int),
    layoutSaved :: ![(register, Int)],
    -- | What each cold call saves, by the number of the call in the
    -- function: a register and the place that keeps it during the call.
    layoutColdSaves :: !(IntMap.IntMap [(register, Location register)]),
    layoutAllocs :: !(Map Var (Int, Int)),
    layoutSize :: Int,
    layoutFramed :: Bool,
    -- | The blocks that have a frame of their own, when the function has
    -- no frame for its full body. See 'blockFrameLabels'.
    layoutBlockFrames :: !(Maybe (Set Label))
  }

-- | The bytes between the stack pointer after the prologue and the stack of
-- the caller.
frameBytes :: NativeBackend statement register error -> Layout register -> Int
frameBytes backend layout
  | layoutFramed layout = layoutSize layout + nbFrameOverhead backend
  | otherwise = 0

data Ctx register = Ctx
  { ctxPlatform :: !NativePlatform,
    ctxFunction :: !Function,
    ctxLayout :: !(Layout register),
    ctxLabels :: !(Map Label Name),
    -- | See 'directCalls'.
    ctxDirectCalls :: !(Map Label Name),
    ctxBlockParameters :: !(MonoidMap Label [(Var, Type)]),
    ctxSignatures :: !(Map Symbol Signature),
    ctxIncomingOverflow :: Int,
    ctxReads :: !(MonoidMap Var (Sum Int)),
    ctxRotations :: !(Map Var Int),
    ctxFusions :: !(Map Var Fusion),
    -- | The code values that the terminator of the current block knows are
    -- not null. See 'nonNullCode'.
    ctxNonNullCode :: !(Set Var),
    -- | The bytes to add to the offset of a spill slot. A block frame moves
    -- the stack pointer down below the slots in the red zone.
    ctxSlotBias :: !Int
  }

-- | How instruction selection joins the instruction that defines a value
-- with another instruction. See 'selectFusions'.
data Fusion
  = -- | An addition whose right operand is shifted left by the count.
    FusedShift !Int
  | -- | A load of the type from the base plus the index shifted left by the
    -- count. The value is a pointer addition of the base and the index.
    FusedLoad !Type !Int !Integer
  | -- | A carry or a borrow that stays in the flags.
    FusedFlags
  | -- | An addition of a carry or a borrow that the flags hold.
    FusedIncrement !WideOp
  deriving (Eq, Show)

-- | Where a value lives: a register, or a frame slot at a byte offset above
-- the stack pointer after the prologue.
data Location register
  = LocRegister !register
  | LocSlot !Int
  deriving (Eq, Ord, Show)

-- | The source of a move: a location, or a literal of a type.
data MoveSource register
  = SourceLocation !(Location register)
  | SourceLiteral !Type !Literal
  deriving (Eq, Show)

-- | A comparison that the branch of the block consumes directly.
data Fused
  = Fused !CompareOp !Type !Operand !Operand
  | FusedBit !CompareOp !Type !Operand !Int
  | -- | A test of the bits of a mask. See 'nbCanFuseMaskTest'.
    FusedMask !CompareOp !Type !Operand !Integer
  | -- | A compare of the value at a base plus a byte offset with another
    -- operand. The flag tells whether the loaded value is the left operand.
    -- See 'nbCanFuseLoadCompare'.
    FusedLoadCompare !CompareOp !Type !Operand !Integer !Operand !Bool

-- | Where the contents of a register last came from.
data Source
  = FromSlot !Int64
  | FromRegister !Int
  deriving (Eq)

-- | What one instruction does to the registers and frame slots the reload
-- pass tracks.
data SlotEffect
  = -- | Overwrites these general registers and nothing else the pass tracks.
    Writes ![Int]
  | -- | Reads a general register from a literal stack pointer offset.
    LoadsSlot !Int !Int64
  | -- | Writes a general register to a literal stack pointer offset.
    StoresSlot !Int !Int64
  | -- | Writes something else to a literal stack pointer offset.
    WritesSlot !Int64
  | -- | Copies one general register into another.
    MovesRegister !Int !Int
  | -- | Everything the pass knows becomes stale.
    Forgets

unsupported :: NativeBackend statement register error -> Text -> NativeM error value
unsupported backend = lift . Left . nbUnsupported backend

-- | The next number for a label private to the object.
nextLabelId :: NativeM error Int
nextLabelId = do
  state <- get
  let identifier = objectNextId state
  put state {objectNextId = identifier + 1}
  pure identifier

freshLabel :: Text -> NativeM error Name
freshLabel kind = do
  state <- get
  let index = objectNextLabel state
  put state {objectNextLabel = index + 1}
  identifier <- nextLabelId
  pure (LocalName identifier (".Llir_" <> kind <> "_" <> T.show index))

-- | The label of the stub that reports one trap message, or of the
-- trampoline of the function to it.
trapLabel :: Text -> NativeM error Name
trapLabel message = do
  state <- get
  let index = trapIndex message state
      order = objectTrapOrder state
  put state {objectTraps = Map.insert message index (objectTraps state), objectTrapOrder = if message `elem` order then order else message : order}
  if objectLocalTraps state
    then case Map.lookup message (objectFunctionTraps state) of
      Just (_, name) -> pure name
      Nothing -> do
        identifier <- nextLabelId
        let name = LocalName identifier (functionTrapLabel (objectFunctionIndex state) index)
        modify (\current -> current {objectFunctionTraps = Map.insert message (index, name) (objectFunctionTraps current)})
        pure name
    else pure (SymbolName (trapStubLabel index))

-- | The number of a trap message. A new message gets the next number.
trapIndex :: Text -> ObjectState -> Int
trapIndex message state = Map.findWithDefault (Map.size (objectTraps state)) message (objectTraps state)

trapStubLabel :: Int -> Text
trapStubLabel index = ".Llir_trap_" <> T.show index

-- | The trampoline of one function to one trap stub.
functionTrapLabel :: Int -> Int -> Text
functionTrapLabel functionIndex index = ".Llir_trap_" <> T.show functionIndex <> "_" <> T.show index

-- | The trampolines of the function being compiled, one for each trap it
-- referenced, and clear them for the next function.
functionTrapTrampolines :: NativeBackend statement register error -> NativeM error [statement]
functionTrapTrampolines backend = do
  state <- get
  put state {objectFunctionTraps = Map.empty}
  pure
    ( case nbTrapTrampoline backend of
        Just render ->
          concat
            [ render name (trapStubLabel index)
            | (_, (index, name)) <- Map.toAscList (objectFunctionTraps state)
            ]
        Nothing -> []
    )

-- | Lint the module, then walk its items.
compileNativeStatements :: (Ord register) => NativeBackend statement register error -> Module -> Either error [statement]
compileNativeStatements = compileNativeStatementsWith True

-- | Walk the items of the module, after linting it when asked to. The
-- compiler lowers Lir it generated itself and lints it only under
-- @--lint@; a hand-written unit is always linted.
compileNativeStatementsWith :: (Ord register) => Bool -> NativeBackend statement register error -> Module -> Either error [statement]
compileNativeStatementsWith lint backend lirModule = concat <$> sequence (compileNativeChunksWith lint backend lirModule)

-- | The statements of the module in chunks: one per function, in order,
-- and one for the traps, the data and the globals. A chunk is produced
-- only when the consumer asks for it, so an assembler that folds each
-- chunk in before taking the next keeps one function's statements alive
-- rather than the whole module's. A failed chunk is the last one.
compileNativeChunksWith :: (Ord register) => Bool -> NativeBackend statement register error -> Module -> [Either error [statement]]
compileNativeChunksWith lint backend lirModule =
  case prepared of
    Right _ -> functionChunks (initialSelectionState backend) [legalizeFunction backend function | ItemFunction function <- items]
    Left errors -> [Left (nbLintErrors backend errors)]
  where
    functionChunks state remaining =
      case remaining of
        function : rest ->
          case selectNativeFunction backend signatures function state of
            Left err -> [Left err]
            Right (statements, next) -> Right statements : functionChunks next rest
        [] ->
          case runStateT (renderTraps backend) (selectionObject state) of
            Left err -> [Left err]
            Right (trapStatements, _) -> [Right (heldJump backend state <> trapStatements <> dataStatements <> globalStatements <> infoSourceStatements <> nbAfterObject backend)]
    dataStatements = concatMap (compileData backend) [dataItem | ItemData dataItem <- items]
    globalStatements = concatMap (compileGlobal backend) [global | ItemGlobal global <- items]
    infoSourceStatements = concatMap (compileInfoSources backend) [symbol | ItemInfoSources symbol <- items]
    prepared = if lint then prepareCheckedModule wordBytes lirModule else Right (prepareModule wordBytes lirModule)
    Module items = fromRight (Module []) prepared
    signatures =
      Map.fromList
        ( [(functionName function, functionSignature function) | ItemFunction function <- items]
            <> [(externFunctionName external, externFunctionSignature external) | ItemExternFunction external <- items]
        )

initialObjectState :: NativeBackend statement register error -> ObjectState
initialObjectState backend =
  ObjectState
    { objectTraps = Map.empty,
      objectNextLabel = 0,
      objectNextId = 0,
      objectLocalTraps = isJust (nbTrapTrampoline backend),
      objectFunctionIndex = 0,
      objectFunctionTraps = Map.empty,
      objectTrapOrder = [],
      objectSlotCalls = Set.empty
    }

-- | The state of the selection of one object.
data SelectionState statement = SelectionState
  { selectionObject :: !ObjectState,
    -- | The statements of each shape of stub that the object has so far,
    -- without the header of the function and the jump to the target.
    selectionStubs :: !(Map StubShape [statement]),
    -- | The target of the last stub, while its jump is not written. A stub
    -- directly before its target runs into it and has no jump. See
    -- 'selectNativeFunction'.
    selectionHeldJump :: !(Maybe Text)
  }

initialSelectionState :: NativeBackend statement register error -> SelectionState statement
initialSelectionState backend = SelectionState {selectionObject = initialObjectState backend, selectionStubs = Map.empty, selectionHeldJump = Nothing}

-- | Consume each statement before selection proceeds to the next instruction.
compileNativeTo :: (Monad m, Ord register) => Bool -> NativeBackend statement register error -> (statement -> m ()) -> m () -> Module -> m (Either error ())
{-# INLINEABLE compileNativeTo #-}
compileNativeTo lint backend output endFunction lirModule =
  case prepared of
    Left errors -> pure (Left (nbLintErrors backend errors))
    Right _ -> go (initialSelectionState backend) functions
  where
    prepared = if lint then prepareCheckedModule wordBytes lirModule else Right (prepareModule wordBytes lirModule)
    Module items = fromRight (Module []) prepared
    functions = [ItemFunction (legalizeFunction backend function) | ItemFunction function <- items]
    signatures = Map.fromList ([(functionName function, functionSignature function) | ItemFunction function <- items] <> [(externFunctionName external, externFunctionSignature external) | ItemExternFunction external <- items])
    go state remaining = case remaining of
      [] -> do
        result <- finishNativeTo backend output state
        case result of
          Left err -> pure (Left err)
          Right () -> do
            mapM_ (mapM_ output . compileData backend) [value | ItemData value <- items]
            mapM_ (mapM_ output . compileGlobal backend) [value | ItemGlobal value <- items]
            mapM_ (mapM_ output . compileInfoSources backend) [symbol | ItemInfoSources symbol <- items]
            mapM_ output (nbAfterObject backend)
            pure (Right ())
      item : rest -> do
        result <- compileNativeItemTo backend output signatures item state
        either (pure . Left) (\next -> endFunction >> go next rest) result

-- | Compile one item with the declarations available at its boundary.
compileNativeItemTo :: (Monad m, Ord register) => NativeBackend statement register error -> (statement -> m ()) -> Map Symbol Signature -> Item -> SelectionState statement -> m (Either error (SelectionState statement))
{-# INLINEABLE compileNativeItemTo #-}
compileNativeItemTo backend output signatures item state = case selectNativeItem backend signatures item state of
  Left err -> pure (Left err)
  Right (statements, next) -> mapM_ output statements >> pure (Right next)

-- | A function with only the operations that instruction selection takes.
legalizeFunction :: NativeBackend statement register error -> Function -> Function
legalizeFunction backend = fromMaybe id (nbLegalize backend)

-- | The statements of one item and the next state. The selection of
-- a function ends when the result is in weak head normal form. See
-- 'selectFunction'.
selectNativeItem :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Item -> SelectionState statement -> Either error ([statement], SelectionState statement)
{-# INLINEABLE selectNativeItem #-}
selectNativeItem backend signatures item state = case item of
  ItemFunction function -> selectNativeFunction backend signatures function state
  ItemData value -> Right (compileData backend value `after` state)
  ItemGlobal value -> Right (compileGlobal backend value `after` state)
  ItemInfoSources symbol -> Right (compileInfoSources backend symbol `after` state)
  _ -> Right ([], state)
  where
    after statements state' = (heldJump backend state' <> statements, state' {selectionHeldJump = Nothing})

-- | The jump that the last stub still needs, when its target does not
-- follow it.
heldJump :: NativeBackend statement register error -> SelectionState statement -> [statement]
heldJump backend state =
  concat [[nbSection backend TextSection, nbJump backend (SymbolName target)] | Just target <- [selectionHeldJump state]]

-- | Select one function. Each shape of stub is selected one time. A later
-- stub of the shape differs only in its name, its linkage, and its target.
--
-- The jump at the end of a stub waits for the next item. When that item is
-- the target of the stub, the stub runs into it: the target has no
-- alignment, and its symbol starts no atom, so the linker keeps the two
-- together. Before each other item, the jump is written.
selectNativeFunction :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Function -> SelectionState statement -> Either error ([statement], SelectionState statement)
{-# INLINEABLE selectNativeFunction #-}
selectNativeFunction backend signatures function state@(SelectionState object stubs _) =
  case stubShape signatures function of
    Nothing -> do
      (statements, next) <- selected
      Right (placed <> drop (length header) statements, SelectionState next stubs Nothing)
    Just (target, shape) -> case Map.lookup shape stubs of
      Just body -> known target stubs body
      Nothing
        | Just body <- stubBody backend signatures function shape -> known target (Map.insert shape body stubs) body
        | otherwise -> do
            (statements, next) <- selected
            let body = List.init (drop (length header) statements)
            Right (placed <> body, SelectionState next (Map.insert shape body stubs) (Just (nbSymbol backend target)))
  where
    known target shapes body =
      -- The entry block takes one label number, and no statement names it.
      let next = object {objectNextId = objectNextId object + 1, objectFunctionIndex = objectFunctionIndex object + 1, objectFunctionTraps = Map.empty}
       in Right (placed <> body, SelectionState next shapes (Just (nbSymbol backend target)))
    header = functionHeader backend function
    placed = functionPlace backend function state <> functionEntry backend function
    selected = do
      (statements, next) <- selectFunction backend signatures (objectFunctionIndex object) function object
      Right (statements, next {objectFunctionIndex = objectFunctionIndex object + 1})

-- | The statements before the prologue of a function, with the jump of a
-- held stub when the stub does not run into the function.
functionPlace :: NativeBackend statement register error -> Function -> SelectionState statement -> [statement]
functionPlace backend function state
  | selectionHeldJump state == Just symbol && isNothing (functionInfo function) = [nbGlobal backend symbol | functionLinkage function == Export] <> [nbInnerLabel backend symbol]
  | otherwise = heldJump backend state <> functionLabels backend function
  where
    symbol = nbSymbol backend (functionName function)

-- | The state after the statements of 'functionPlace'.
releaseHeldJump :: SelectionState statement -> SelectionState statement
releaseHeldJump state = state {selectionHeldJump = Nothing}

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

-- | The trap messages of the object so far, with the label of the stub of
-- each message.
selectionTraps :: SelectionState statement -> [(Text, Text)]
selectionTraps state = [(trapStubLabel index, message) | (message, index) <- Map.toList (objectTraps (selectionObject state))]

-- | The trap messages that the last selected function referenced, in the
-- order of the references. A new message gets its number in this order.
selectionTrapOrder :: SelectionState statement -> [Text]
selectionTrapOrder = reverse . objectTrapOrder . selectionObject

-- | The label of the stub of a trap message, which the object writes at its
-- end.
referenceTrap :: Text -> SelectionState statement -> (Text, SelectionState statement)
referenceTrap message state = (trapStubLabel index, state {selectionObject = object {objectTraps = Map.insert message index (objectTraps object)}})
  where
    object = selectionObject state
    index = trapIndex message object

-- | What the selection reads of a stub. A number stands for each value, in
-- the order of the definitions.
data StubShape = StubShape
  { -- | The types of the parameters.
    _stubParameters :: ![Type],
    -- | The loads. The number of the base is beside each address, and the
    -- base in the address is null.
    _stubLoads :: ![StubLoad],
    -- | The arguments of the tail call.
    _stubArguments :: ![Int],
    -- | The values in the order of their names. The register allocator uses
    -- this order when it has no other reason to prefer a value.
    _stubNameOrder :: ![Int]
  }
  deriving (Eq, Ord)

data StubLoad = StubLoad !Int !Type !Address !Alignment
  deriving (Eq, Ord)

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

-- | One value that a stub puts into an argument register.
data StubMove register
  = StubMove !register !register
  | -- | The destination, the type, the base, and the byte offset.
    StubLoadInto !register !Type !register !Integer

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

finishNativeTo :: (Monad m) => NativeBackend statement register error -> (statement -> m ()) -> SelectionState statement -> m (Either error ())
finishNativeTo backend output state = case runStateT (renderTraps backend) (selectionObject state) of
  Left err -> pure (Left err)
  Right (statements, _) -> mapM_ output (heldJump backend state <> statements) >> pure (Right ())

renderTraps :: NativeBackend statement register error -> NativeM error [statement]
renderTraps backend = do
  traps <- Map.toAscList . objectTraps <$> get
  pure (if null traps then [] else nbRenderTraps backend traps)

-- Data

compileData :: NativeBackend statement register error -> DataItem -> [statement]
compileData backend dataItem =
  [ nbSection backend role,
    nbAlign backend (log2 (dataAlignment dataItem))
  ]
    <> [nbGlobal backend symbol | dataLinkage dataItem == Export]
    <> [if dataTag dataItem == 0 then nbLabel backend (SymbolName symbol) else nbLabelAfter backend (fromInteger (dataTag dataItem)) (SymbolName symbol)]
    <> concatMap field (dataFields dataItem)
  where
    symbol = nbSymbol backend (dataName dataItem)
    -- Constant data with an absolute address goes in the relocated
    -- read-only section. Other constant data stays read-only.
    role
      | dataMutable dataItem = DataSection
      | any holdsAddress (dataFields dataItem) = RelocatedReadOnlySection
      | otherwise = ReadOnlySection
    holdsAddress dataField =
      case dataField of
        DataSymbol {} -> True
        DataCode (Just _) -> True
        _ -> False
    field dataField =
      case dataField of
        DataIntConstant _ constant -> unresolvedConstant constant
        DataInt ty value -> [nbWord backend (typeBytes ty) (fromInteger value)]
        DataFloat F32 value -> [nbWord backend 4 (fromIntegral (castFloatToWord32 (double2Float value)))]
        DataFloat _ value -> [nbWord backend 8 (castDoubleToWord64 value)]
        DataSymbol target 0 -> [nbQuadSymbol backend (nbSymbol backend target)]
        DataSymbol target addend -> [nbQuadSymbolAddend backend (nbSymbol backend target) (fromInteger addend)]
        DataNull -> [nbQuad backend 0]
        DataWordConstant constant -> unresolvedConstant constant
        DataWord value -> [nbWord backend 8 (fromInteger value)]
        DataCode Nothing -> [nbQuad backend 0]
        DataCode (Just target) -> [nbQuadSymbol backend (nbSymbol backend target)]
        DataBytes bytes -> [nbBytes backend bytes]
        DataZero count -> zeroBytes count
    zeroBytes count
      | count <= 0 = []
      | otherwise = nbBytes backend (BS.replicate (fromInteger (min 65536 count)) 0) : zeroBytes (count - 65536)

-- | The address of the table of info table sources of a unit, as one word
-- of the registry section. The word has no label: only the runtime reads
-- it, through the start and the end of the section.
compileInfoSources :: NativeBackend statement register error -> Symbol -> [statement]
compileInfoSources backend symbol =
  [ nbSection backend InfoSourcesSection,
    nbAlign backend 3,
    nbQuadSymbol backend (nbSymbol backend symbol)
  ]

-- | A global is one word in the data section of its module.
compileGlobal :: NativeBackend statement register error -> Global -> [statement]
compileGlobal backend global =
  [ nbSection backend DataSection,
    nbAlign backend 3,
    nbLabel backend (SymbolName (nbSymbol backend (globalName global))),
    nbQuad backend 0
  ]

log2 :: Integer -> Int
log2 value = length (takeWhile (< value) (iterate (* 2) 1))

-- | The native targets are 64-bit, so a word-scaled address offset counts
-- eight bytes.
wordBytes :: Integer
wordBytes = 8

typeBytes :: Type -> Int
typeBytes ty = max 1 (typeBits ty `div` 8)

-- | The bytes of the stack block that carries the aihc arguments after the
-- argument registers.
overflowBytes :: NativeBackend statement register error -> Int -> Int
overflowBytes backend count =
  ((max 0 (count - length (nbAihcArgumentRegisters backend)) * 8 + 15) `div` 16) * 16

-- | The byte offset in a stack block of the given size of the argument at
-- the given position after the argument registers. See 'nbOverflowHomes'.
overflowSlot :: NativeBackend statement register error -> Int -> Int -> Int
overflowSlot backend bytes position
  | nbOverflowHomes backend = bytes - 8 * (position + 1)
  | otherwise = 8 * position

-- Functions

-- | The statements of one function and the next object state. The list is
-- lazy: the reload filter of 'releaseStatements' runs as the caller reads
-- the list.
selectFunction :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> Int -> Function -> ObjectState -> Either error ([statement], ObjectState)
{-# INLINEABLE selectFunction #-}
selectFunction backend signatures index input state =
  case runStateT selection state of
    Left err -> Left err
    Right (chunks, next) -> Right (releaseStatements backend (concat chunks), next)
  where
    forwarded = forwardCopies (lowerWideDivision (isJust (nbQuotRemWide backend)) (lowerConstantDivision input))
    (lowered, allocations) = sinkStackAllocations forwarded
    -- The reads are counted once. A pass that removes a value of one read
    -- names it, and the count of every other value stays the same.
    forwardedReads = readCounts lowered
    (rotated, rotations, rotatedReads) =
      if isJust (nbRotatedBinary backend)
        then let (rotatedFunction, counts, removed) = selectRotatedOperands forwardedReads lowered in (rotatedFunction, counts, foldr MonoidMap.nullify forwardedReads removed)
        else (lowered, Map.empty, forwardedReads)
    (function, fusions, removedByFusion) = selectFusions backend rotatedReads rotated
    functionReads = foldr MonoidMap.nullify rotatedReads removedByFusion
    -- The statements of the function, in order, in one list for each step.
    selection = do
      (prepared, prefix) <- prepareFunction backend signatures index functionReads allocations function
      let ctx = prepared {ctxRotations = rotations, ctxFusions = fusions}
          blocks = functionBlocks function
          -- The number of the first instruction of each block. The
          -- allocation numbers the instructions in the source order.
          firsts = scanl (+) 0 (map (length . blockInstructions) blocks)
          placed = layoutBlocks (zip blocks firsts)
          nonNull = nonNullCode function
      direct <- directCalls backend ctx blocks
      modify (\current -> current {objectSlotCalls = Set.empty})
      blockChunks <- forM (zip3 (True : repeat False) placed (map (Just . fst) (drop 1 placed) <> [Nothing])) $ \(entry, (block, first), next) -> do
        let (instructions, fused) = fuseCompare backend ctx (blockInstructions block) (blockTerminator block)
            framed = hasBlockFrame ctx (blockLabel block)
            lastNumber = first + length instructions - 1
            -- The instructions of a block frame see the slots in the red
            -- zone above the frame.
            bias = if framed then nbBlockFrameDrop backend (layoutSize (ctxLayout ctx)) else 0
            blockCtx = ctx {ctxSlotBias = bias}
            tailCtx = jumpArgumentInPlace blockCtx (blockInstructions block) instructions (blockTerminator block)
            terminatorCtx = tailCtx {ctxDirectCalls = direct, ctxNonNullCode = Map.findWithDefault Set.empty (blockLabel block) nonNull, ctxSlotBias = 0}
        selected <- forM (zip [first ..] instructions) $ \(number, instruction) ->
          let instructionCtx = if number == lastNumber then tailCtx else blockCtx
           in coldCallSaves backend instructionCtx number <$> compileInstruction backend instructionCtx instruction
        terminator <- compileTerminator backend terminatorCtx (blockLabel <$> next) fused (blockTerminator block)
        pure . (,) (blockLabel block) $
          [nbLabel backend (ctxLabels ctx Map.! blockLabel block) | not entry]
            : (if framed then nbBlockFrameEnter backend (layoutSize (ctxLayout ctx)) else [])
            : selected
            <> [ if framed then nbBlockFrameLeave backend (layoutSize (ctxLayout ctx)) else [],
                 terminator
               ]
      trampolines <- functionTrapTrampolines backend
      -- A block with only a call that is also in the slots of the one branch
      -- table that names the block has no reader.
      slotCalls <- gets objectSlotCalls
      let uses = Map.fromListWith (+) [(targetLabel target, 1 :: Int) | not (Set.null slotCalls), block <- blocks, target <- terminatorTargets (blockTerminator block)]
          unread label = Set.member label slotCalls && Map.lookup label uses == Just 1
      pure (prefix : concat [chunks | (label, chunks) <- blockChunks, not (unread label)] <> [trampolines])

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

-- | One stack allocation: its size, its alignment, and the values that hold
-- its address.
data StackArea = StackArea !Integer !Integer ![Var]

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

-- | The statements before the prologue of a function.
functionHeader :: NativeBackend statement register error -> Function -> [statement]
functionHeader backend function = functionLabels backend function <> functionEntry backend function

-- | The first statements after the label of the code of a frame.
functionEntry :: NativeBackend statement register error -> Function -> [statement]
functionEntry backend function = maybe [] (const (nbInfoEntry backend)) (functionInfo function)

-- | The alignment and the label of a function, and the statements between
-- them.
functionLabels :: NativeBackend statement register error -> Function -> [statement]
functionLabels backend function =
  [nbSection backend TextSection, nbAlign backend (maybe id (const (max 3)) (functionInfo function) (nbCodeAlign backend))]
    <> [nbGlobal backend symbol | functionLinkage function == Export]
    -- The prefix has its own symbol, and the symbol of the function starts no
    -- atom. Thus the linker keeps the two together.
    <> case functionInfo function of
      Just info -> [nbLabel backend (SymbolName (symbol <> "_i"))] <> nbInfoPrefix backend symbol (nbSymbol backend info) <> [nbInnerLabel backend symbol]
      Nothing -> [nbLabel backend (SymbolName symbol)]
  where
    symbol = nbSymbol backend (functionName function)

-- | Drop a read that the destination register already holds, and a store
-- of what the slot already holds.
elideSlotReloadsWith :: (statement -> Maybe SlotEffect) -> [statement] -> [statement]
elideSlotReloadsWith asCode = go IntMap.empty
  where
    go _ [] = []
    go held (statement : rest) =
      let SlotStep keep next = slotStep held (asCode statement)
       in if keep then statement : go next rest else go next rest

-- | Where the contents of each register last came from.
type Held = IntMap.IntMap Source

-- | Whether the output keeps a statement, and the state after it.
data SlotStep = SlotStep !Bool !Held

slotStep :: Held -> Maybe SlotEffect -> SlotStep
slotStep held effect = case effect of
  Nothing -> SlotStep True IntMap.empty
  Just Forgets -> SlotStep True IntMap.empty
  Just (LoadsSlot register offset) -> reads' register (FromSlot offset)
  Just (MovesRegister destination source)
    | IntMap.lookup source held == Just (FromRegister destination) -> SlotStep False held
    | otherwise -> reads' destination (FromRegister source)
  Just (StoresSlot register offset)
    | IntMap.lookup register held == Just (FromSlot offset) -> SlotStep False held
    | otherwise -> SlotStep True (IntMap.insert register (FromSlot offset) (forgetSource (FromSlot offset) held))
  Just (WritesSlot offset) -> SlotStep True (forgetSource (FromSlot offset) held)
  Just (Writes registers) -> SlotStep True (foldr invalidate held registers)
  where
    reads' register source
      | IntMap.lookup register held == Just source = SlotStep False held
      | otherwise = SlotStep True (IntMap.insert register source (invalidate register held))
    invalidate register = forgetSource (FromRegister register) . IntMap.delete register

-- | Remove the registers whose contents came from a source. Most of the time
-- there is no such register, and the state stays as it is.
forgetSource :: Source -> Held -> Held
forgetSource source held
  | IntMap.foldr (\other found -> other == source || found) False held = IntMap.filter (/= source) held
  | otherwise = held

functionLayout :: (Ord register) => NativeBackend statement register error -> Map Symbol Signature -> [StackArea] -> Function -> NativeM error (Layout register)
functionLayout backend signatures allocations function = do
  let blocks = functionBlocks function
      convention = functionConvention function
      allocation = allocateRegistersFor (nbRegistersFor backend convention function) signatures function
      calls = [operation | block <- blocks, Instruction _ operation <- blockInstructions block, isCall operation]
      callsAihc = any ((== AihcConvention) . callConvention signatures) calls
      savedRegisters =
        case convention of
          AihcConvention -> []
          CConvention
            | callsAihc -> nbPreservedRegisters backend
            | otherwise -> [register | register <- allocationUsed allocation, register `elem` nbPreservedRegisters backend]
      registerCount = length (nbAihcArgumentRegisters backend)
      -- A spilled aihc parameter after the argument registers keeps its
      -- incoming slot. See 'nbOverflowHomes'.
      overflowParameters
        | nbOverflowHomes backend && convention == AihcConvention =
            Map.fromList [(var, index - registerCount) | (index, (var, _)) <- zip [0 ..] (functionParameters function), index >= registerCount]
        | otherwise = Map.empty
      incomingHomes = [(var, position) | var <- allocationSpills allocation, Just position <- [Map.lookup var overflowParameters]]
      slots = Map.map (* 8) (shareSlots function [interval | interval <- allocationSpillIntervals allocation, Map.notMember (intervalVar interval) overflowParameters])
      slotCount = Set.size (Set.fromList (Map.elems slots))
      -- The cold calls share one area of the frame. Each call puts what it
      -- saves there in order, so that the slots are next to each other. A
      -- block frame starts the area where its stack allocations would start.
      coldArea = maximum (0 : [length [() | (_, Nothing) <- saves] | saves <- IntMap.elems (allocationColdSaves allocation)])
      coldBase
        | isJust blockFrames = nbBlockFrameBase backend
        | otherwise = 8 * slotCount
      coldSaves = IntMap.map (placeColdSaves coldBase) (allocationColdSaves allocation)
      slotsEnd = 8 * (slotCount + coldArea)
      saved = zip savedRegisters [slotsEnd, slotsEnd + 8 ..]
      tailCallFrame = nbTailCallFrame backend signatures function
      -- The spill slots of a function with block frames are in the red
      -- zone. Each block frame goes below them. A function with stack
      -- allocations keeps one frame.
      slotsInRedZone = not (Map.null slots) && 8 * slotCount <= nbRedZone backend && null allocations
      blockFrames
        | convention == AihcConvention,
          Map.null slots || slotsInRedZone,
          null incomingHomes,
          not (null calls),
          not tailCallFrame =
            blockFrameLabels (Set.fromList [var | StackArea _ _ addresses <- allocations, var <- addresses]) blocks
        | otherwise = Nothing
      allocsStart
        | isJust blockFrames = coldBase + 8 * coldArea
        | otherwise = slotsEnd + 8 * length saved
  allocs <- placeAllocations backend allocsStart allocations
  let end = case Map.elems allocs of
        [] -> allocsStart
        placed -> maximum [offset + allocated | (offset, allocated) <- placed]
      redZoneSlotBytes = if isJust blockFrames then 8 * slotCount else 0
      -- A block frame also goes below the slots in the red zone.
      grow candidate
        | redZoneSlotBytes == 0 || nbBlockFrameDrop backend candidate >= end + redZoneSlotBytes = candidate
        | otherwise = grow (candidate + 16)
      size = grow (((end + 15) `div` 16) * 16)
  case nbMaxFrameBytes backend of
    Just limit | size > limit -> unsupported backend ("function " <> unSymbol (functionName function) <> " needs a frame larger than 32000 bytes")
    _ -> pure ()
  let layout =
        Layout
          { layoutRegisters = allocationRegisters allocation,
            layoutSlots = if isJust blockFrames then Map.map (subtract redZoneSlotBytes) slots else slots,
            layoutSaved = saved,
            layoutColdSaves = coldSaves,
            layoutAllocs = allocs,
            layoutSize = size,
            layoutFramed = isNothing blockFrames && (size > 0 || not (null calls) || tailCallFrame),
            layoutBlockFrames = blockFrames
          }
      incoming = overflowBytes backend (length (functionParameters function))
      -- The slots go below the stack pointer, so the function needs no frame.
      redZone =
        convention == AihcConvention
          && null calls
          && null allocations
          && coldArea == 0
          && not (Map.null slots)
          && 8 * slotCount <= nbRedZone backend
      placed
        | redZone =
            layout
              { layoutSlots = Map.map (subtract (8 * slotCount)) slots,
                layoutSize = 0,
                layoutFramed = False,
                layoutBlockFrames = Nothing
              }
        | otherwise = layout
  pure placed {layoutSlots = Map.union (layoutSlots placed) (Map.fromList [(var, incomingSlot backend placed incoming position) | (var, position) <- incomingHomes])}

-- | Give each spilled value the number of a frame slot.
--
-- Two values share a slot when their live intervals do not overlap. A jump
-- argument and the block parameter that it reaches prefer the same slot.
-- Then the jump moves nothing. Without this, a jump from a block with many
-- spilled values copied each one from its slot to the slot of the
-- parameter, with a load and a store.
--
-- A jump writes its parameters before the block that receives them
-- starts, so the write is outside the interval of the parameter. The write
-- is safe all the same: a value that is live after the jump is live at the
-- start of the block, and its interval then overlaps the interval of the
-- parameter. The register allocator gives its registers by the same rule.
--
-- The intervals come from the register allocator, in the order in which the
-- function defines the values.
shareSlots :: Function -> [Interval] -> Map Var Int
shareSlots function intervals
  | length spilled < 2 = Map.fromList (zip spilled [0 ..])
  | otherwise = scan (List.sortOn (\(_, (start, _)) -> start) ordered) Map.empty [] 0 Map.empty
  where
    spilled = map intervalVar intervals
    spilledSet = Set.fromList spilled
    -- The definition order breaks ties between equal starts.
    ordered = [(intervalVar interval, (intervalStart interval, intervalEnd interval)) | interval <- intervals]
    partners =
      Map.fromListWith
        (<>)
        ( concat
            [ [(argument, [parameter]), (parameter, [argument])]
            | block <- functionBlocks function,
              target <- terminatorTargets (blockTerminator block),
              Just receiver <- [Map.lookup (targetLabel target) parametersOf],
              (OperandVar argument, parameter) <- zip (targetArguments target) receiver,
              Set.member argument spilledSet,
              Set.member parameter spilledSet
            ]
        )
    parametersOf = Map.fromList [(blockLabel block, map fst (blockParameters block)) | block <- functionBlocks function]
    -- The active slots by the end of the interval that holds each one, with
    -- the number of the values before it, the free slots, and the next new
    -- slot. The slot that a later value took is the first free slot.
    scan pending active free next assigned =
      case pending of
        [] -> assigned
        (var, (start, end)) : rest ->
          let (expired, still) = Map.spanAntitone ((< start) . fst) active
              free' = map snd (List.sortOn (negate . fst) [(number, slot') | ((_, number), slot') <- Map.toList expired]) <> free
              preferred = [partnerSlot | partner <- Map.findWithDefault [] var partners, Just partnerSlot <- [Map.lookup partner assigned], partnerSlot `elem` free']
              (slot, free'', next') = case preferred <> free' of
                chosen : _ -> (chosen, List.delete chosen free', next)
                [] -> (next, free', next + 1)
           in scan rest (Map.insert (end, Map.size assigned) slot still) free'' next' (Map.insert var slot assigned)

-- | The blocks that make a call, when each of them can have a frame of its
-- own instead of a frame for the full function.
--
-- An aihc function preserves no register and ends in a tail call, so it
-- needs a frame only for its spill slots, for the return address across a
-- call, and for the stack allocations. When it has no spill slots, only a
-- block that makes a call needs the frame. That block makes the frame at
-- its start and removes it before its terminator, so the path that does not
-- call has no frame setup at all. Each block frame has the same layout, so
-- a stack allocation is at the same address in each of them.
--
-- An instruction that uses a stack allocation must be in a block that
-- calls, because only there is the memory above the stack pointer. A
-- terminator must not use one. Otherwise, the function keeps a frame for
-- its full body. The memory keeps its contents from one block frame to the
-- next, because the code between two block frames writes nothing below the
-- stack pointer. A signal handler on the same stack can write there, but
-- each producer of stack.alloc writes and reads the memory in one block.
blockFrameLabels :: Set Var -> [Block] -> Maybe (Set Label)
blockFrameLabels allocations blocks
  | all allowed blocks = Just callers
  | otherwise = Nothing
  where
    callers = Set.fromList [blockLabel block | block <- blocks, any (isCall . instructionOperation) (blockInstructions block)]
    allowed block =
      not (any allocation (terminatorReads (blockTerminator block)))
        && ( blockLabel block `Set.member` callers
               || not (any (any allocation . operationReads . instructionOperation) (blockInstructions block))
           )
    allocation = (`Set.member` allocations)

-- | Whether the block has a frame of its own.
hasBlockFrame :: Ctx register -> Label -> Bool
hasBlockFrame ctx label = maybe False (Set.member label) (layoutBlockFrames (ctxLayout ctx))

isCall :: Operation -> Bool
isCall operation =
  case operation of
    Call _ _ -> True
    CallIndirect {} -> True
    _ -> False

callConvention :: Map Symbol Signature -> Operation -> CallingConvention
callConvention signatures operation =
  case operation of
    Call symbol _ -> maybe AihcConvention signatureConvention (Map.lookup symbol signatures)
    CallIndirect _ _ signature -> signatureConvention signature
    _ -> AihcConvention

placeAllocations :: NativeBackend statement register error -> Int -> [StackArea] -> NativeM error (Map Var (Int, Int))
placeAllocations backend = go Map.empty
  where
    go placed _ [] = pure placed
    go placed next (StackArea size alignment addresses : rest) = do
      when (alignment > 16) $ unsupported backend "stack.alloc alignment above 16"
      let start = roundUp (fromInteger alignment) next
      go (foldr (`Map.insert` (start, fromInteger size)) placed addresses) (start + fromInteger size) rest
    roundUp alignment value = ((value + alignment - 1) `div` alignment) * alignment

functionPrologue :: (Eq register) => NativeBackend statement register error -> Ctx register -> NativeM error [statement]
functionPrologue backend ctx = do
  let parameters = functionParameters function
      moves =
        case functionConvention function of
          AihcConvention ->
            parallelMove
              backend
              [ (home ctx var, SourceLocation (parameterLocation index))
              | (index, (var, _)) <- zip [0 ..] parameters
              ]
          CConvention -> nbCParameterMoves backend ctx
  pure
    ( nbPrologueFrame backend (layoutFramed layout) (layoutSize layout)
        <> saveRegisters backend ctx
        <> moves
    )
  where
    function = ctxFunction ctx
    layout = ctxLayout ctx
    parameterLocation index
      | index < length (nbAihcArgumentRegisters backend) = LocRegister (nbAihcArgumentRegisters backend !! index)
      | otherwise = LocSlot (incomingSlot backend layout (ctxIncomingOverflow ctx) (index - length (nbAihcArgumentRegisters backend)))

-- | The offset above the stack pointer of an incoming aihc argument after
-- the argument registers.
incomingSlot :: NativeBackend statement register error -> Layout register -> Int -> Int -> Int
incomingSlot backend layout incoming position =
  frameBytes backend layout + nbReturnAddressGap backend + overflowSlot backend incoming position

saveRegisters :: NativeBackend statement register error -> Ctx register -> [statement]
saveRegisters backend ctx =
  [nbSaveReg backend register offset | (register, offset) <- layoutSaved (ctxLayout ctx)]

home :: Ctx register -> Var -> Location register
home ctx var =
  case Map.lookup var (layoutRegisters (ctxLayout ctx)) of
    Just register -> LocRegister register
    Nothing ->
      case Map.lookup var (layoutSlots (ctxLayout ctx)) of
        Just offset -> LocSlot (offset + ctxSlotBias ctx)
        Nothing -> error ("Aihc.Native.Lir: unknown value " <> T.unpack (unVar var))

operandSource :: Ctx register -> Type -> Operand -> MoveSource register
operandSource ctx ty operand =
  case operand of
    OperandVar var -> SourceLocation (home ctx var)
    OperandLiteral literal -> SourceLiteral ty literal

operandIn :: NativeBackend statement register error -> Ctx register -> Int -> Type -> register -> Operand -> ([statement], register)
operandIn backend ctx displacement ty scratch operand =
  case operand of
    OperandVar var ->
      case home ctx var of
        LocRegister register -> ([], register)
        LocSlot offset -> ([nbLoadSlot backend scratch (offset + displacement)], scratch)
    OperandLiteral literal -> (nbLiteralInto backend ty scratch literal, scratch)

operandTo :: (Eq register) => NativeBackend statement register error -> Ctx register -> Type -> register -> Operand -> [statement]
operandTo backend ctx ty destination operand =
  case operand of
    OperandVar var ->
      case home ctx var of
        LocRegister register -> nbMove backend destination register
        LocSlot offset -> [nbLoadSlot backend destination offset]
    OperandLiteral literal -> nbLiteralInto backend ty destination literal

-- | The left operand of an instruction with the given result register and
-- other operands. See 'nbTwoAddress'. The operand goes to the result
-- register only when no other operand is in that register.
leftOperand :: (Eq register) => NativeBackend statement register error -> Ctx register -> Type -> register -> Operand -> [Operand] -> ([statement], register)
leftOperand backend ctx ty dst operand others
  | nbTwoAddress backend,
    notInRegister operand,
    not (any inDestination others) =
      (operandTo backend ctx ty dst operand, dst)
  | otherwise = operandIn backend ctx 0 ty (nbScratchLeft backend) operand
  where
    notInRegister value = case value of
      OperandVar var -> case home ctx var of
        LocRegister _ -> False
        LocSlot _ -> True
      OperandLiteral _ -> True
    inDestination value = case value of
      OperandVar var -> home ctx var == LocRegister dst
      OperandLiteral _ -> False

resultIn :: NativeBackend statement register error -> Ctx register -> register -> Var -> (register, [statement])
resultIn backend ctx scratch var =
  case home ctx var of
    LocRegister register -> (register, [])
    LocSlot offset -> (scratch, [nbStoreSlot backend scratch offset])

literalBits :: Type -> Literal -> Maybe Integer
literalBits ty literal =
  case (ty, literal) of
    (F32, LitFloat value) -> Just (toInteger (castFloatToWord32 (double2Float value)))
    (F32, LitInt value) -> Just (toInteger (castFloatToWord32 (fromInteger value)))
    (F64, LitInt value) -> Just (toInteger (castDoubleToWord64 (fromInteger value)))
    (_, LitFloat value) -> Just (toInteger (castDoubleToWord64 value))
    (_, LitInt value) -> Just (canonicalInteger ty value)
    (_, LitNull) -> Just 0
    (_, LitSymbol _) -> Nothing

canonicalInteger :: Type -> Integer -> Integer
canonicalInteger ty value
  | typeBits ty >= 64 = value `mod` Bits.bit 64
  | otherwise = value `mod` Bits.bit (typeBits ty)

-- Parallel moves

parallelMove :: (Eq register) => NativeBackend statement register error -> [(Location register, MoveSource register)] -> [statement]
parallelMove backend = concatMap emit . orderMoves locationOf SourceLocation (LocRegister (nbCycleScratch backend))
  where
    locationOf source =
      case source of
        SourceLocation location -> Just location
        SourceLiteral _ _ -> Nothing
    emit (destination, source) =
      case (destination, source) of
        (LocRegister target, SourceLocation (LocRegister register)) -> nbMove backend target register
        (LocRegister target, SourceLocation (LocSlot offset)) -> [nbLoadSlot backend target offset]
        (LocRegister target, SourceLiteral ty literal) -> nbLiteralInto backend ty target literal
        (LocSlot offset, SourceLocation (LocRegister register)) -> [nbStoreSlot backend register offset]
        (LocSlot offset, SourceLocation (LocSlot from)) ->
          [nbLoadSlot backend (nbSlotMoveScratch backend) from, nbStoreSlot backend (nbSlotMoveScratch backend) offset]
        (LocSlot offset, SourceLiteral ty literal) ->
          case literalBits ty literal >>= nbStoreSlotImmediate backend offset of
            Just statement -> [statement]
            Nothing -> nbLiteralInto backend ty (nbSlotMoveScratch backend) literal <> [nbStoreSlot backend (nbSlotMoveScratch backend) offset]

-- | The place of a C argument: a general register, the number of a float
-- register, or the offset in the stack area of the arguments.
data CArgumentLocation register
  = CGeneral register
  | CFloat Int
  | CStack Int

-- | The index, the type and the place of each scalar argument of a C call, and
-- the bytes of the stack area. The first argument gives the bytes that a stack
-- argument of a type uses, which are also its alignment. The second argument
-- gives the general registers for arguments. Integer and float arguments use
-- independent counters, and the first eight float arguments use registers.
cArgumentLayoutWith :: (Type -> Int) -> [register] -> [Type] -> ([(Int, Type, CArgumentLocation register)], Int)
cArgumentLayoutWith stackBytes = go 0 0 0
  where
    go _ _ offset _ [] = ([], roundUp 16 offset)
    go index floating offset registers (ty : rest)
      | isFloatType ty, floating < 8 = next (CFloat floating) (floating + 1) offset registers
      | not (isFloatType ty), register : registers' <- registers = next (CGeneral register) floating offset registers'
      | otherwise =
          let size = stackBytes ty
              start = roundUp size offset
           in next (CStack start) floating (start + size) registers
      where
        next location floating' offset' registers' =
          let (locations, bytes) = go (index + 1) floating' offset' registers' rest
           in ((index, ty, location) : locations, bytes)
    roundUp alignment bytes = ((bytes + alignment - 1) `div` alignment) * alignment

displaceSource :: Int -> MoveSource register -> MoveSource register
displaceSource displacement source =
  case source of
    SourceLocation (LocSlot offset) -> SourceLocation (LocSlot (offset + displacement))
    _ -> source

-- Blocks

fuseCompare :: NativeBackend statement register error -> Ctx register -> [Instruction] -> Terminator -> ([Instruction], Maybe Fused)
fuseCompare backend ctx instructions terminator =
  case (reverse instructions, terminator) of
    (Instruction [var] (Compare op ty (OperandVar masked) (OperandLiteral (LitInt 0))) : Instruction [maskVar] (Binary And maskTy value (OperandLiteral (LitInt mask))) : before, Branch (OperandVar condition) _ _)
      | nbCanFuseBitTest backend,
        op `elem` [Eq, Ne],
        condition == var,
        masked == maskVar,
        ty == maskTy,
        ty `elem` [I32, I64],
        MonoidMap.get var (ctxReads ctx) == 1,
        MonoidMap.get masked (ctxReads ctx) == 1,
        Just test <- maskTest op ty mask ->
          let (kept, tested) = beforeConversion before value
           in (reverse kept, Just (test tested))
    (Instruction [var] (Compare op ty left right) : before, Branch (OperandVar condition) _ _)
      | condition == var,
        MonoidMap.get var (ctxReads ctx) == 1,
        not (isFloatType ty) || nbCanFuseFloatCompare backend op ->
          case loadedOperand before left right of
            Just (kept, base, offset, other, onLeft) -> (reverse kept, Just (FusedLoadCompare op ty base offset other onLeft))
            Nothing -> (reverse before, Just (Fused op ty left right))
    _ -> (instructions, Nothing)
  where
    maskTest op ty mask
      | Just bit <- lookup mask [(2 ^ n, n) | n <- [0 .. if ty == I32 then 31 else 63]] = Just (\value -> FusedBit op ty value bit)
      | nbCanFuseMaskTest backend mask = Just (\value -> FusedMask op ty value mask)
      | otherwise = Nothing
    -- A pointer and its word have the same bits, so the test reads the
    -- pointer. The conversion comes directly before the mask, so the pointer
    -- stays live up to the test.
    beforeConversion before value = case (value, before) of
      (OperandVar word, Instruction [converted] (PtrToInt pointer@(OperandVar _)) : rest)
        | word == converted, MonoidMap.get word (ctxReads ctx) == 1 -> (rest, pointer)
      _ -> (before, value)
    -- The instructions are in reverse order. The load must come directly
    -- before the compare: 'selectFusions' moves it there before the
    -- allocation, so the base of the address stays live up to the compare.
    loadedOperand before left right
      | not (nbCanFuseLoadCompare backend) = Nothing
      | otherwise = case (fromLoad before left, fromLoad before right) of
          (Just (kept, base, offset), _) -> Just (kept, base, offset, right, True)
          (_, Just (kept, base, offset)) -> Just (kept, base, offset, left, False)
          _ -> Nothing
    fromLoad before operand = case (operand, before) of
      (OperandVar loaded, instruction : rest)
        | MonoidMap.get loaded (ctxReads ctx) == 1,
          Map.notMember loaded (ctxFusions ctx),
          [loaded] == instructionResults instruction,
          Just address <- fusibleLoad (instructionOperation instruction) ->
            Just (rest, addressBase address, addressByteOffset wordBytes address)
      _ -> Nothing
    fusibleLoad operation = case operation of
      Load ty address _ | ty == compareType -> Just address
      LoadInvariant ty address _ | ty == compareType -> Just address
      _ -> Nothing
    compareType = case reverse instructions of
      Instruction _ (Compare _ ty _ _) : _ -> ty
      _ -> F64

-- | Whether an operation can write memory or run other code. A load cannot
-- move past one.
writesMemory :: Operation -> Bool
writesMemory operation = case operation of
  Store {} -> True
  StoreAtomic {} -> True
  CompareSwap {} -> True
  AtomicRmw {} -> True
  Fence {} -> True
  GlobalSet {} -> True
  Call {} -> True
  CallIndirect {} -> True
  _ -> False

-- | The integer types that a compare can read from memory.
loadCompareType :: Type -> Bool
loadCompareType ty = ty `elem` [I8, I16, I32, I64, Ptr, Code]

-- | Move a load that only the compare of the branch reads to the place
-- directly before the compare. See 'nbCanFuseLoadCompare'. The move is
-- safe only when no instruction between the two writes memory or calls.
placeCompareLoad :: (Var -> Bool) -> Block -> Block
placeCompareLoad useOnce block =
  case (reverse (blockInstructions block), blockTerminator block) of
    (compare'@(Instruction [condition] (Compare _ ty left right)) : before, Branch (OperandVar branched) _ _)
      | condition == branched,
        useOnce condition,
        loadCompareType ty,
        Just reordered <- place ty left before <|> place ty right before ->
          block {blockInstructions = reverse (compare' : reordered)}
    _ -> block
  where
    place ty operand before = case operand of
      OperandVar loaded | useOnce loaded -> go ty loaded [] before
      _ -> Nothing
    go ty loaded later remaining = case remaining of
      instruction : rest
        | [loaded] == instructionResults instruction ->
            case instructionOperation instruction of
              Load loadTy _ _ | loadTy == ty -> Just (instruction : reverse later <> rest)
              LoadInvariant loadTy _ _ | loadTy == ty -> Just (instruction : reverse later <> rest)
              _ -> Nothing
        | writesMemory (instructionOperation instruction) -> Nothing
        | otherwise -> go ty loaded (instruction : later) rest
      [] -> Nothing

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

blockArgumentMoves :: (Eq register) => NativeBackend statement register error -> Ctx register -> Target -> NativeM error [statement]
blockArgumentMoves backend ctx (Target label arguments) = do
  let parameters = MonoidMap.get label (ctxBlockParameters ctx)
  pure
    ( parallelMove
        backend
        [ (home ctx var, operandSource ctx ty argument)
        | ((var, ty), argument) <- zip parameters arguments
        ]
    )

calleeSignature :: Ctx register -> Either Symbol Signature -> (CallingConvention, [Type], [Type])
calleeSignature ctx callee =
  case callee of
    Left symbol ->
      case Map.lookup symbol (ctxSignatures ctx) of
        Just signature -> (signatureConvention signature, signatureResults signature, signatureParameters signature)
        Nothing -> (AihcConvention, [], [])
    Right signature -> (signatureConvention signature, signatureResults signature, signatureParameters signature)

-- | Give the saves of one cold call that go to the frame the slots of the
-- area from an offset on, in order.
placeColdSaves :: Int -> [(register, Maybe register)] -> [(register, Location register)]
placeColdSaves = go
  where
    go _ [] = []
    go next ((register, Just keeper) : rest) = (register, LocRegister keeper) : go next rest
    go next ((register, Nothing) : rest) = (register, LocSlot next) : go (next + 8) rest

-- | Put the saves of a cold call around its statements. The saves come
-- first, before the argument moves overwrite anything. The values come back
-- last, after the results have left the result registers, which a value
-- may have occupied. A value goes to its own register or slot, so the
-- moves are independent of one another.
coldCallSaves :: (Eq register) => NativeBackend statement register error -> Ctx register -> Int -> [statement] -> [statement]
coldCallSaves backend ctx number statements =
  case IntMap.lookup number (layoutColdSaves (ctxLayout ctx)) of
    Nothing -> statements
    Just saves ->
      concat [nbMove backend keeper register | (register, LocRegister keeper) <- saves]
        <> nbStoreSlots backend [(register, offset) | (register, LocSlot offset) <- saves]
        <> statements
        <> concat [nbMove backend register keeper | (register, LocRegister keeper) <- saves]
        <> nbLoadSlots backend [(register, offset) | (register, LocSlot offset) <- saves]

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

-- | Join instructions of one block that one machine instruction can do.
--
-- A left shift by a constant that only an addition reads becomes an operand
-- of the addition. A pointer addition that only a load reads becomes the
-- address of the load: the load is then a pointer addition at the position
-- of the load, and the side table gives the type. A carry or a borrow that
-- only an addition reads, through a zero extension, stays in the flags: the
-- addition moves to the position after the operation that makes the carry,
-- and reads the carry directly. The value it adds to must be a value that is
-- ready there, not a literal: a backend can load a literal with an
-- instruction that changes the flags.
-- Each rewrite keeps the reads that the allocation must see. The result
-- names the values whose one read a rewrite took with their definition:
-- the reads of every other value stay as the counts give them.
selectFusions :: NativeBackend statement register error -> MonoidMap Var (Sum Int) -> Function -> (Function, Map Var Fusion, [Var])
selectFusions backend uses function = (function {functionBlocks = [block | (block, _, _) <- selected]}, Map.unions [table | (_, table, _) <- selected], concat [removed | (_, _, removed) <- selected])
  where
    useOnce v = MonoidMap.get v uses == 1
    selected = map selectBlock (functionBlocks function)
    selectBlock block =
      let (shifted, shifts, removedShifts) = maybe (blockInstructions block, Map.empty, []) (\(accepts, _) -> selectShifts accepts (blockInstructions block)) (nbShiftedAdd backend)
          (loaded, table, removedLoads) = maybe (shifted, shifts, []) (\(accepts, _) -> selectLoads accepts shifts shifted) (nbIndexedLoad backend)
          (carried, carries, removedCarries) = if isJust (nbCarryIncrement backend) then selectCarries loaded else (loaded, Map.empty, [])
          placed = if nbCanFuseLoadCompare backend then placeCompareLoad useOnce block {blockInstructions = carried} else block {blockInstructions = carried}
       in (placed, Map.union table carries, removedShifts <> removedLoads <> removedCarries)
    selectShifts accepts instructions
      | Map.null definitions = (instructions, Map.empty, [])
      | otherwise = (concatMap rewrite instructions, Map.map (\(_, _, count) -> FusedShift count) matches, Set.toList removed)
      where
        definitions = Map.fromList [(v, operation) | Instruction [v] operation@(Binary Shl I64 (OperandVar _) (OperandLiteral (LitInt _))) <- instructions]
        shift (OperandVar s)
          | useOnce s,
            Just (Binary Shl I64 index@(OperandVar _) (OperandLiteral (LitInt count))) <- Map.lookup s definitions,
            count >= 1,
            count <= 63,
            accepts (fromInteger count) =
              Just (s, index, fromInteger count)
        shift _ = Nothing
        match operation =
          case operation of
            PtrAdd base offset -> do
              (s, index, count) <- shift offset
              Just (PtrAdd base index, s, count)
            Binary Add I64 left right ->
              ( do
                  (s, index, count) <- shift right
                  Just (Binary Add I64 left index, s, count)
              )
                <|> ( do
                        (s, index, count) <- shift left
                        Just (Binary Add I64 right index, s, count)
                    )
            _ -> Nothing
        matches = Map.fromList [(v, found) | Instruction [v] operation <- instructions, Just found <- [match operation]]
        removed = Set.fromList [s | (_, s, _) <- Map.elems matches]
        rewrite (Instruction [v] _)
          | Just (operation, _, _) <- Map.lookup v matches = [Instruction [v] operation]
          | Set.member v removed = []
        rewrite instruction = [instruction]
    selectLoads accepts shifts instructions
      | Map.null definitions = (instructions, shifts, [])
      | otherwise = (concatMap rewrite instructions, foldr Map.delete (Map.union (Map.mapMaybe snd matches) shifts) (Set.toList removed), Set.toList removed)
      where
        definitions = Map.fromList [(v, operation) | Instruction [v] operation@PtrAdd {} <- instructions]
        match (Load ty location@Address {addressBase = OperandVar address} alignment)
          | useOnce address,
            Just (PtrAdd base (OperandLiteral (LitInt offset))) <- Map.lookup address definitions =
              Just (address, Load ty location {addressBase = base, addressOffset = addressOffset location + offset} alignment, Nothing, Nothing)
        match (Load ty (Address (OperandVar address) loadOffset 0 [] _) _)
          | useOnce address,
            not (isFloatType ty),
            ty /= I1,
            Just operation <- Map.lookup address definitions,
            count <- case Map.lookup address shifts of
              Just (FusedShift shift) -> shift
              _ -> 0 =
              -- A base that is itself a constant offset from another base
              -- folds into the displacement of the address.
              case operation of
                PtrAdd (OperandVar inner) index
                  | Just (PtrAdd outer (OperandLiteral (LitInt constant))) <- Map.lookup inner definitions,
                    accepts ty count (constant + loadOffset) ->
                      Just (address, PtrAdd outer index, Just (FusedLoad ty count (constant + loadOffset)), if useOnce inner then Just inner else Nothing)
                _
                  | accepts ty count loadOffset ->
                      Just (address, operation, Just (FusedLoad ty count loadOffset), Nothing)
                _ -> Nothing
        match _ = Nothing
        matches = Map.fromList [(v, (operation, fusion)) | Instruction [v] load <- instructions, Just (_, operation, fusion, _) <- [match load]]
        removed = Set.fromList (concat [address : maybeToList inner | Instruction [_] load <- instructions, Just (address, _, _, inner) <- [match load]])
        rewrite (Instruction [v] _)
          | Just (operation, _) <- Map.lookup v matches = [Instruction [v] operation]
          | Set.member v removed = []
        rewrite instruction = [instruction]
    -- The widened value loses its definition and its read. The addition
    -- keeps its result and moves.
    selectCarries instructions
      | Map.null widened = (instructions, Map.empty, [])
      | otherwise = (reverse kept, table, [w | w <- Set.toList dropped, Map.member w widened])
      where
        defined = Set.fromList (concatMap instructionResults instructions)
        widened = Map.fromList [(c, w) | Instruction [w] (Convert ZExt I1 (OperandVar c) I64) <- instructions, useOnce c, useOnce w]
        additions = Map.fromListWith (<>) [(w, [(r, other)]) | Instruction [r] (Binary Add I64 left right) <- instructions, (OperandVar w, other) <- [(left, right), (right, left)]]
        (kept, table, _, dropped) = foldl' step ([], Map.empty, Set.empty, Set.empty) instructions
        step (done, fusions, ready, skipped) instruction@(Instruction results operation) =
          case (results, operation) of
            (_, _) | any (`Set.member` skipped) results -> (done, fusions, ready, skipped)
            ([_, c], Wide op I64 _ _)
              | op `elem` [AddCarry, SubBorrow],
                Just w <- Map.lookup c widened,
                (r, value) : _ <- [candidate | candidate@(r, value@(OperandVar _)) <- Map.findWithDefault [] w additions, not (Set.member r skipped), available (Set.union ready (Set.fromList results)) value] ->
                  ( Instruction [r] (Binary Add I64 value (OperandVar c)) : instruction : done,
                    Map.insert c FusedFlags (Map.insert r (FusedIncrement op) fusions),
                    Set.insert r (foldr Set.insert ready results),
                    Set.insert w (Set.insert r skipped)
                  )
            _ -> (instruction : done, fusions, foldr Set.insert ready results, skipped)
        available ready value =
          case value of
            OperandVar v -> Set.member v ready || not (Set.member v defined)
            OperandLiteral _ -> True

-- | Select a single-use rotate as a logical operand within one block.
-- The allocation input reads the rotate source at its new use position.
-- The side table retains the count for instruction emission.
-- The result names the rotates that the rewrites removed: each had the one
-- read that its operand now has.
selectRotatedOperands :: MonoidMap Var (Sum Int) -> Function -> (Function, Map Var Int, [Var])
selectRotatedOperands uses function = (function {functionBlocks = [block | (block, _, _) <- selected]}, Map.unions [counts | (_, counts, _) <- selected], concat [removed | (_, _, removed) <- selected])
  where
    selected = map selectBlock (functionBlocks function)
    selectBlock block
      | Map.null definitions = (block, Map.empty, [])
      | otherwise = (block {blockInstructions = concatMap rewrite (blockInstructions block)}, counts, Set.toList removed)
      where
        definitions = Map.fromList [(v, operation) | Instruction [v] operation@(Binary rotation _ _ (OperandLiteral (LitInt _))) <- blockInstructions block, rotation == RotL || rotation == RotR]
        matches = Map.fromList [(v, (operation, ty, left, source, rotated, count)) | Instruction [v] (Binary operation ty a b) <- blockInstructions block, operation `elem` [And, Or, Xor], ty `elem` [I32, I64], Just (left, source, rotated, count) <- [match ty a b <|> match ty b a]]
        counts = Map.map (\(_, _, _, _, _, count) -> count) matches
        removed = Set.fromList [rotated | (_, _, _, _, rotated, _) <- Map.elems matches]
        rewrite instruction@(Instruction [v] _) = case Map.lookup v matches of
          Just (operation, ty, left, source, _, _) -> [Instruction [v] (Binary operation ty left source)]
          Nothing | Set.member v removed -> []
          Nothing -> [instruction]
        rewrite instruction = [instruction]
        match ty left (OperandVar rotated) = do
          Binary operation operandTy source (OperandLiteral (LitInt amount)) <- Map.lookup rotated definitions
          if operandTy == ty && operation `elem` [RotL, RotR] && MonoidMap.get rotated uses == 1
            then Just (left, source, rotated, fromInteger ((if operation == RotL then negate amount else amount) `mod` toInteger (typeBits ty)))
            else Nothing
        match _ _ _ = Nothing

-- | The least value of a signed integer type.
minimumSigned :: Type -> Integer
minimumSigned ty = negate (2 ^ (typeBits ty - 1))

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
