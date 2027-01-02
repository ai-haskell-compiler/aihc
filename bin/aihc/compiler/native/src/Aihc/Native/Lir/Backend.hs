{-# LANGUAGE OverloadedStrings #-}

-- | The record of the operations that each target supplies, and the state
-- of the selection.
module Aihc.Native.Lir.Backend
  ( ObjectState (..),
    NativeM,
    NativePlatform (..),
    NativeBackend (..),
    BranchTest (..),
    Layout (..),
    frameBytes,
    Ctx (..),
    Fusion (..),
    Location (..),
    MoveSource (..),
    Fused (..),
    Source (..),
    SlotEffect (..),
    unsupported,
    nextLabelId,
    freshLabel,
    SelectionState (..),
    StubShape (..),
    StubLoad (..),
    StubMove (..),
    Held,
    SlotStep (..),
    CArgumentLocation (..),
  )
where

import Aihc.Lir.Lint (LintError)
import Aihc.Lir.RegAlloc (RegisterTables)
import Aihc.Lir.Syntax
import Aihc.Native.Object (Name (..), SectionRole (..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), get, put)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)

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

-- | One value that a stub puts into an argument register.
data StubMove register
  = StubMove !register !register
  | -- | The destination, the type, the base, and the byte offset.
    StubLoadInto !register !Type !register !Integer

-- | Where the contents of each register last came from.
type Held = IntMap.IntMap Source

-- | Whether the output keeps a statement, and the state after it.
data SlotStep = SlotStep !Bool !Held

-- | The place of a C argument: a general register, the number of a float
-- register, or the offset in the stack area of the arguments.
data CArgumentLocation register
  = CGeneral register
  | CFloat Int
  | CStack Int
