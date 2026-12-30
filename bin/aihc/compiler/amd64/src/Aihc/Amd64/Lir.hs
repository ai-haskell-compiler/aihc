{-# LANGUAGE OverloadedStrings #-}

-- | Compile Lir modules to AMD64 ELF objects for Linux.
--
-- Every value lives where the register allocator put it: in a register, or
-- in a frame slot when the registers ran out or the value lives across a
-- call that clobbers them all. Instruction selection reads a register
-- operand in place, loads a slot or a literal into a scratch register, and
-- writes the result straight into its home. A convention boundary is a
-- parallel move: the arguments of a call, the values of a return, and the
-- arguments of a jump are moved to their destinations at once, so a value
-- the allocator already placed where the convention wants it costs nothing.
--
-- The @aihc@ calling convention passes the first eleven arguments in
-- @rbx@, @r12@, @r13@, @r14@, @r15@, @rdi@, @rsi@, @rdx@, @rcx@, @r8@, and
-- @r9@ and the rest in a 16-byte aligned block above the return address.
-- The first four arguments of a lowered function are the heap and stack
-- pointers with their limits, and the fifth is its first GRIN argument. A C
-- call preserves their registers, so these values stay in them across a C
-- call. The callee pops
-- that block with @ret imm16@, so a tail call moves the return address and
-- the outgoing block to the place of the incoming block and the stack does
-- not grow.
-- Results come back in @rax@, @rdx@, @rcx@, @rsi@, @rdi@, @r8@, @r9@, and
-- @r10@. An aihc function preserves no register: every call clobbers them
-- all, so an aihc function that makes no call and spills nothing needs no
-- frame at all, and one that spills nothing has a frame only in the blocks
-- that call. The @c@ convention is the System V convention with at most
-- six integer and eight float arguments and one result. A C function
-- preserves @rbx@ and @r12@ to @r15@ and saves the ones it touches, and it
-- saves all of them when it calls into aihc code.
--
-- Narrow integers are canonical: an @iN@ value is zero-extended to 64 bits
-- wherever it lives. A float is its IEEE bit pattern.
module Aihc.Amd64.Lir
  ( Amd64LirError (..),
    compileLirObject,
    compileLirObjectWith,
    writeLirObjectWith,
    writeGrinObjectWith,
    writeGrinObjectPartsWith,
    compileLirStatements,
    lirSymbol,
  )
where

import Aihc.Amd64.Assemble
import Aihc.Amd64.Portable (portableFunction, portableHelpers)
import Aihc.Grin.Gc (GcGrinProgram)
import Aihc.Lir.Convert (integerConversionBounds)
import Aihc.Lir.Lint (LintError)
import Aihc.Lir.Lower (ModuleSettings, amd64PortableTarget, amd64Target)
import Aihc.Lir.RegAlloc (RegisterTables, Registers (..), registerTables)
import Aihc.Lir.Syntax
import Aihc.Native (Amd64Level (..))
import Aihc.Native.Elf (writeAmd64ElfWith)
import Aihc.Native.Emit qualified as Emit
import Aihc.Native.Lir
import Aihc.Native.Lir qualified as Native
import Aihc.Native.Move (orderMoves)
import Aihc.Native.Template (TemplateCache)
import Control.Monad (when)
import Data.Array (Array, listArray, (!))
import Data.Bits (shiftR)
import Data.Bits qualified as Bits
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)

data Amd64LirError
  = Amd64LirLintErrors ![LintError]
  | Amd64LirUnsupported !Text
  | Amd64LirObjectError !Text
  deriving (Eq, Show)

-- | The object symbol of a Lir symbol. Linux uses the C symbol names as they
-- are.
lirSymbol :: Symbol -> Text
lirSymbol = unSymbol

-- | Lint the module, then assemble it.
compileLirObject :: Amd64Level -> Module -> Either Amd64LirError BL.ByteString
compileLirObject level = compileLirObjectWith level True

-- | Assemble the module, linting it first when asked to.
compileLirObjectWith :: Amd64Level -> Bool -> Module -> Either Amd64LirError BL.ByteString
compileLirObjectWith = Emit.compileLirObjectWith . objectBackend

-- | Write an object with bounded section buffers.
writeLirObjectWith :: Amd64Level -> Bool -> Module -> FilePath -> IO ()
writeLirObjectWith = Emit.writeLirObjectWith . objectBackend

-- | Consume each LIR item as GC-GRIN conversion completes it.
writeGrinObjectWith :: Amd64Level -> Maybe TemplateCache -> Maybe Emit.NativeSteps -> Bool -> ModuleSettings -> Maybe FilePath -> GcGrinProgram -> FilePath -> IO ()
writeGrinObjectWith = Emit.writeGrinObjectWith . objectBackend

-- | 'writeGrinObjectWith' for a large module in parts. See
-- 'Emit.writeGrinObjectPartsWith'.
writeGrinObjectPartsWith :: Amd64Level -> Maybe Emit.NativeSteps -> Bool -> ModuleSettings -> Emit.ModuleParts -> Maybe FilePath -> GcGrinProgram -> FilePath -> Maybe (IO ())
writeGrinObjectPartsWith = Emit.writeGrinObjectPartsWith . objectBackend

objectBackend :: Amd64Level -> Emit.ObjectBackend Amd64Statement Amd64Register Amd64LirError
objectBackend level =
  Emit.ObjectBackend
    { Emit.obNative = levelBackend level,
      Emit.obLowerTarget = if level == Amd64Modern then amd64Target else amd64PortableTarget,
      -- The machine code of the two levels is different, so they do not share
      -- templates. Number two is ARM64.
      Emit.obTarget = if level == Amd64Modern then 1 else 3,
      Emit.obStatement = applyStatement,
      Emit.obImage = writeAmd64ElfWith,
      Emit.obError = Amd64LirObjectError . T.pack . show
    }

compileLirStatements :: Amd64Level -> Module -> Either Amd64LirError [Amd64Statement]
compileLirStatements = compileNativeStatements . levelBackend

type M = NativeM Amd64LirError

amd64BranchTargets :: Amd64Statement -> Maybe ([Name], Bool)
amd64BranchTargets statement =
  case statement of
    Amd64Code (AmdJmp (Amd64JumpLabel name)) -> Just ([name], False)
    Amd64Code (AmdJmp (Amd64JumpRegister _)) -> Just ([], False)
    -- The dispatch can go to each slot of a table, so the walk of the
    -- branches goes on to the next slot.
    Amd64Code (AmdJmpSlot name) -> Just ([name], True)
    Amd64Code (AmdJe name) -> Just ([name], True)
    Amd64Code (AmdJne name) -> Just ([name], True)
    Amd64Code (AmdJcc _ name) -> Just ([name], True)
    Amd64Code AmdRet -> Just ([], False)
    Amd64Code (AmdRetImm _) -> Just ([], False)
    Amd64Code AmdUd2 -> Just ([], False)
    _ -> Nothing

amd64AsCode :: Amd64Statement -> Maybe SlotEffect
amd64AsCode statement =
  case statement of
    Amd64Code instruction -> Just (instructionEffect instruction)
    _ -> Nothing

unsupportedText :: Text -> M value
unsupportedText = Native.unsupported amd64Backend

operandIn' :: Ctx Amd64Register -> Int -> Type -> Amd64Register -> Operand -> ([Amd64Statement], Amd64Register)
operandIn' = Native.operandIn amd64Backend

operandTo' :: Ctx Amd64Register -> Type -> Amd64Register -> Operand -> [Amd64Statement]
operandTo' = Native.operandTo amd64Backend

parallelMove' :: [(Location Amd64Register, MoveSource Amd64Register)] -> [Amd64Statement]
parallelMove' = Native.parallelMove amd64Backend

overflowBytes' :: Int -> Int
overflowBytes' = Native.overflowBytes amd64Backend

frameBytes' :: Layout Amd64Register -> Int
frameBytes' = Native.frameBytes amd64Backend

-- | The backend of a level. The levels differ only in the instructions that
-- some operations select. The calling conventions, the registers, and the
-- frames are the same, so the helpers above can use the modern backend.
levelBackend :: Amd64Level -> NativeBackend Amd64Statement Amd64Register Amd64LirError
levelBackend level =
  case level of
    Amd64Modern -> amd64Backend
    Amd64Portable -> portableBackend

-- | The backend for each x86-64 processor. 'portableFunction' replaces the
-- operations that need calls or more registers.
portableBackend :: NativeBackend Amd64Statement Amd64Register Amd64LirError
portableBackend =
  amd64Backend
    { nbLegalize = Just portableFunction,
      nbLegalizeHelpers = portableHelpers,
      nbBinary = amd64Binary Amd64Portable,
      nbUnary = portableBitCount,
      nbWide = wide Amd64Portable
    }

-- Encoding and register names. The shared walk calls these fields.

amd64Backend :: NativeBackend Amd64Statement Amd64Register Amd64LirError
amd64Backend =
  NativeBackend
    { nbLintErrors = Amd64LirLintErrors,
      nbUnsupported = Amd64LirUnsupported,
      nbSymbol = lirSymbol,
      nbArgumentRegisters = argumentRegisters,
      nbAihcArgumentRegisters = aihcArgumentRegisters,
      nbOverflowHomes = True,
      nbTwoAddress = True,
      nbResultRegisters = resultRegisters,
      nbPreservedRegisters = preservedRegisters,
      nbScratchLeft = scratchLeft,
      nbScratchRight = scratchRight,
      nbCycleScratch = scratchLeft,
      nbSlotMoveScratch = scratchRight,
      nbFrameOverhead = 8,
      nbRedZone = 128,
      nbReturnAddressGap = 8,
      nbMaxFrameBytes = Nothing,
      nbCodeAlign = 4,
      nbAfterObject = [amd64Section NoExecuteStackSection],
      nbLegalize = Nothing,
      nbLegalizeHelpers = Map.empty,
      nbRegistersFor = \convention function ->
        let scratch = functionScratch function
         in registerVariants ! (convention == CConvention, scratchDivides scratch, scratchShifts scratch),
      nbSection = amd64Section,
      nbAlign = amd64Align,
      nbGlobal = amd64Global,
      nbLabel = Amd64Label,
      nbLabelAfter = Amd64LabelAfter,
      nbInnerLabel = Amd64InnerLabel,
      nbBytes = amd64Bytes,
      nbWord = \width value -> amd64Bytes (littleEndian width value),
      nbQuad = amd64Quad,
      nbQuadSymbol = amd64QuadSymbol,
      nbQuadSymbolAddend = amd64QuadSymbolAddend,
      nbAsCode = amd64AsCode,
      nbLabelName = \statement -> case statement of Amd64Label name -> Just name; _ -> Nothing,
      nbBranchTargets = Just amd64BranchTargets,
      nbCombine = Nothing,
      nbRenderTraps = renderTraps,
      -- A conditional jump to a trap stub keeps its 32-bit displacement,
      -- which reaches the stub from anywhere in the object. Only a jump to
      -- a private label of the function can become short.
      nbTrapTrampoline = Nothing,
      -- The displacement of the @lea@ is the last four bytes before the
      -- code, so it is the offset of the table from the code.
      nbInfoPrefix = \_ info -> [amd64Bytes (BS.pack [0xcc]), amd64Instruction (AmdLea RAX (Amd64RipAddress info))],
      nbInfoEntry = [amd64Bytes (BS.pack [0x66, 0x90])],
      nbPrologueFrame = prologueFrame,
      nbCParameterMoves = cParameterMoves,
      nbTailCallFrame = cTailCallFrame,
      nbLeaveFrame = leaveFrame,
      -- The return address is already on the stack, so a block frame only
      -- reserves the stack allocations and aligns the stack for the call.
      nbBlockFrameBase = 0,
      nbBlockFrameEnter = adjustStack AmdSub . (+ 8),
      nbBlockFrameLeave = adjustStack AmdAdd . (+ 8),
      nbBlockFrameDrop = (+ 8),
      nbSaveReg = storeSlot,
      nbReturn = returnInstruction,
      nbLoadSlot = loadSlot,
      nbStoreSlot = storeSlot,
      nbStoreSlots = map (uncurry storeSlot),
      nbLoadSlots = map (uncurry loadSlot),
      nbMove = move,
      nbLiteralInto = literalInto,
      nbStoreSlotImmediate = storeSlotImmediate,
      nbCanonicalize = canonicalizeRegister,
      nbFloatFromVec = \_ty xmm dest -> [amd64Instruction (AmdMovqFromXmm dest xmm)],
      nbFloatToVec = \ty register xmm -> [toFloat ty xmm register],
      nbJump = amd64Instruction . AmdJmp . Amd64JumpLabel,
      nbCanFuseBitTest = True,
      nbCanFuseMaskTest = \mask -> mask > 0 && mask < 2 ^ (31 :: Int),
      nbCanFuseFloatCompare = \op -> op `elem` [Eq, Ne, FLt, FLe, FGt, FGe],
      nbCanFuseLoadCompare = True,
      nbConditionTest = \ctx fused condition ->
        let (setup, test) = conditionTest ctx fused condition
         in pure (setup, BranchTest (branchWhen test) (branchUnless test)),
      nbCompareAndBranches = \ctx ty register value branches ->
        compareWith ctx ty False register (OperandLiteral (LitInt value))
          <> [amd64Instruction (switchJump op label) | (op, label) <- branches],
      nbTableJump = amd64Instruction . AmdJmpSlot,
      nbBranchTable = Just branchTable,
      nbCReturnFloat = \convention resultTypes ->
        case (convention, resultTypes) of
          (CConvention, [F64]) -> [amd64Instruction (AmdMovqToXmm 0 RAX)]
          (CConvention, [F32]) -> [amd64Instruction (AmdMovdToXmm 0 EAX)]
          _ -> [],
      nbBinary = amd64Binary Amd64Modern,
      nbRotatedBinary = Nothing,
      nbShiftedAdd = Just ((<= 3), \dst a b count -> [amd64Instruction (AmdLea dst (Amd64MemoryAddress (Amd64IndexedMemory a b count 0)))]),
      nbIndexedLoad = Just (\_ count displacement -> count <= 3 && abs displacement < 2 ^ (31 :: Int), \ty dst base index count displacement -> [loadMemory ty dst (Amd64IndexedMemory base index count (fromInteger displacement))]),
      nbCarryIncrement = Just (carryFlags, carryIncrement),
      nbUnary = bitCount,
      nbWide = wide Amd64Modern,
      nbQuotRemWide = Just quotRemWide,
      nbCompare = compareResult,
      nbFloatBinary = \op ty dst a b -> [toFloat ty 0 a, toFloat ty 1 b, amd64Instruction (AmdSse (floatOp op) (ty == F64) 0 1), fromFloat ty dst 0],
      nbFloatUnary = floatUnary,
      nbConvert = convert,
      nbFloatMulAdd = floatMulAdd,
      nbSelect = select,
      nbLoad = amd64Load,
      nbStore = amd64Store,
      -- Every AMD64 load has acquire order, and a plain store has release
      -- order. A load keeps its address dependency.
      nbLoadAtomic = \ctx _ -> amd64Load ctx,
      nbStoreAtomic = amd64StoreAtomic,
      nbCompareSwap = amd64CompareSwap,
      nbAtomicRmw = amd64AtomicRmw,
      nbFence = \order -> [amd64Instruction AmdMfence | order == SeqCst],
      nbPtrAdd = amd64PtrAdd,
      nbStackAddr = \dst offset -> [amd64Instruction (AmdLea dst (Amd64MemoryAddress (slotMemory offset)))],
      nbGlobalLoad = \dst symbol -> [address scratchRight symbol, amd64Instruction (AmdMov dst (Amd64MoveMemory (Amd64Memory scratchRight 0)))],
      nbGlobalStore = \value symbol -> [address scratchRight symbol, amd64Instruction (AmdStore (Amd64Memory scratchRight 0) (Amd64StoreRegister value))],
      nbCall = amd64Call,
      nbCallIndirect = amd64CallIndirect,
      nbTailCall = amd64TailCall
    }

littleEndian :: Int -> Word64 -> BS.ByteString
littleEndian count value = BS.pack [fromIntegral (value `shiftR` (8 * index)) | index <- [0 .. count - 1]]

-- | One stub per message loads the message and enters the shared reporter.
-- The reporter writes the message to the standard error stream and exits
-- with status one.
renderTraps :: [(Text, Int)] -> [Amd64Statement]
renderTraps traps =
  let messageLabel index = ".Llir_trap_message_" <> tshow index
      stubs =
        concat
          [ [ amd64Align 4,
              amd64Label (trapStubLabel index),
              amd64Instruction (AmdLea RSI (Amd64RipAddress (messageLabel index))),
              amd64Instruction (AmdMov EDX (Amd64MoveImmediate (toInteger (BS.length bytes)))),
              amd64Instruction (AmdJmp (Amd64JumpLabel (SymbolName ".Llir_trap")))
            ]
          | (message, index) <- traps,
            let bytes = Text.encodeUtf8 (message <> "\n")
          ]
      reporter =
        [ amd64Align 4,
          amd64Label ".Llir_trap",
          amd64Instruction (AmdMov EDI (Amd64MoveImmediate 2)),
          amd64Instruction (AmdAnd (Amd64RmRegister RSP) (Amd64BinaryImmediate (-16))),
          amd64Instruction (AmdCall "write"),
          amd64Instruction (AmdMov EDI (Amd64MoveImmediate 1)),
          amd64Instruction (AmdCall "_exit"),
          amd64Instruction AmdUd2
        ]
      messages =
        concat
          [ [amd64Label (messageLabel index), amd64Bytes (Text.encodeUtf8 (message <> "\n"))]
          | (message, index) <- traps
          ]
   in [amd64Section TextSection] <> stubs <> reporter <> (amd64Section ReadOnlySection : messages)

trapStubLabel :: Int -> Text
trapStubLabel index = ".Llir_trap_" <> tshow index

argumentRegisters :: [Amd64Register]
argumentRegisters = [RDI, RSI, RDX, RCX, R8, R9]

-- | The argument registers of the aihc convention. The first three carry
-- the heap and stack context of a lowered function, and the fourth carries
-- its first GRIN argument. They are preserved registers, so a C call does
-- not move them.
aihcArgumentRegisters :: [Amd64Register]
aihcArgumentRegisters = preservedRegisters <> argumentRegisters <> [RAX]

resultRegisters :: [Amd64Register]
resultRegisters = [RAX, RDX, RCX, RSI, RDI, R8, R9, R10]

preservedRegisters :: [Amd64Register]
preservedRegisters = [RBX, R12, R13, R14, R15, RBP]

scratchLeft, scratchRight :: Amd64Register
scratchLeft = R11
scratchRight = R10

data Scratch = Scratch
  { -- | Whether the function uses @rax@ and @rdx@ for a division, a wide
    -- multiplication, or an atomic operation.
    scratchDivides :: !Bool,
    scratchShifts :: !Bool
  }

functionScratch :: Function -> Scratch
functionScratch function =
  Scratch
    { scratchDivides = any divides operations,
      scratchShifts = any shifts operations
    }
  where
    operations = [operation | block <- functionBlocks function, Instruction _ operation <- blockInstructions block]
    divides operation =
      case operation of
        Binary op _ _ _ -> op `elem` [DivS, DivU, RemS, RemU]
        Wide op ty _ _ -> op `elem` [MulWideU, MulWideS] && typeBits ty == 64
        QuotRemWide {} -> True
        CompareSwap {} -> True
        AtomicRmw AtomicOr _ _ _ _ -> True
        _ -> False
    shifts operation =
      case operation of
        Binary op _ _ right -> op `elem` [Shl, ShrS, ShrU, RotL, RotR] && not (isLiteral right)
        _ -> False
    isLiteral operand = case operand of
      OperandLiteral _ -> True
      OperandVar _ -> False

volatileRegisters :: Scratch -> [Amd64Register]
volatileRegisters scratch =
  [R9, R8]
    <> [RCX | not (scratchShifts scratch)]
    <> [RDX | not (scratchDivides scratch)]
    <> [RAX | not (scratchDivides scratch)]
    <> [RSI, RDI]

-- | The register tables of each kind of function: whether it has the C
-- convention, and the two fields of its 'Scratch'. All functions share
-- them.
registerVariants :: Array (Bool, Bool, Bool) (RegisterTables Amd64Register)
registerVariants =
  listArray
    (minBound, maxBound)
    [ registerTables (registersFor convention (Scratch {scratchDivides = divides, scratchShifts = shifts}))
    | convention <- [AihcConvention, CConvention],
      divides <- [False, True],
      shifts <- [False, True]
    ]

registersFor :: CallingConvention -> Scratch -> Registers Amd64Register
registersFor convention scratch =
  Registers
    { registersVolatile = volatileRegisters scratch,
      registersPreserved = preservedRegisters,
      registersPreservedCost = convention == CConvention,
      registersArgument = carrier . conventionArguments,
      registersResult = carrier resultRegisters,
      registersPairedSaves = False
    }
  where
    conventionArguments callee = case callee of
      AihcConvention -> aihcArgumentRegisters
      CConvention -> argumentRegisters
    carrier registers index
      | index < length registers = Just (registers !! index)
      | otherwise = Nothing

instructionEffect :: Amd64Instruction -> SlotEffect
instructionEffect instruction =
  case instruction of
    AmdRet -> Forgets
    AmdRetImm _ -> Forgets
    AmdUd2 -> Forgets
    AmdPush _ -> Forgets
    AmdPop _ -> Forgets
    AmdPushMemory _ -> Forgets
    AmdPopMemory _ -> Forgets
    AmdCall _ -> Forgets
    AmdCallRegister _ -> Forgets
    AmdJmp _ -> Forgets
    AmdJmpSlot _ -> Forgets
    AmdLeaLabel destination _ -> writes [destination]
    AmdJe _ -> Writes []
    AmdJne _ -> Writes []
    AmdJcc _ _ -> Writes []
    AmdMov destination source ->
      case source of
        Amd64MoveRegister register
          | quadWord destination && quadWord register -> MovesRegister (registerKey destination) (registerKey register)
        Amd64MoveMemory (Amd64Memory RSP offset)
          | quadWord destination -> LoadsSlot (registerKey destination) offset
        _ -> writes [destination]
    AmdStore (Amd64Memory base offset) source ->
      case source of
        Amd64StoreRegister register
          | base == RSP && quadWord register -> StoresSlot (registerKey register) offset
        _
          | base == RSP -> WritesSlot offset
          | otherwise -> Writes []
    AmdStore memory _ -> narrowAccess (memoryBase memory)
    AmdStoreByte memory _ -> narrowAccess (memoryBase memory)
    AmdStoreWord memory _ -> narrowAccess (memoryBase memory)
    AmdMovsxd destination _ -> writes [destination]
    AmdMovsxByte destination _ -> writes [destination]
    AmdMovsxWord destination _ -> writes [destination]
    AmdMovzx destination _ -> writes [destination]
    AmdMovzxWord destination _ -> writes [destination]
    AmdLea destination _ -> writes [destination]
    AmdMovGot destination _ -> writes [destination]
    AmdAdd destination _ -> modifies destination
    AmdAdc destination _ -> modifies destination
    AmdSub destination _ -> modifies destination
    AmdAnd destination _ -> modifies destination
    AmdOr destination _ -> modifies destination
    AmdXor destination _ -> modifies destination
    AmdImul destination _ -> writes [destination]
    AmdCmp _ _ -> Writes []
    AmdCmpMemory {} -> Writes []
    AmdCmpGot _ _ -> Writes []
    AmdTest _ _ -> Writes []
    AmdTestImmediate _ _ -> Writes []
    AmdShl destination -> modifies destination
    AmdShr destination -> modifies destination
    AmdShlImmediate destination _ -> modifies destination
    AmdShrImmediate destination _ -> modifies destination
    AmdRotate _ _ destination _ -> writes [destination]
    AmdRorx destination _ _ -> writes [destination]
    AmdSarImmediate destination _ -> modifies destination
    AmdNot destination -> modifies destination
    AmdMul _ -> writes [RAX, RDX]
    AmdDiv _ -> writes [RAX, RDX]
    AmdSet _ destination -> modifies destination
    AmdCmov _ destination _ -> writes [destination]
    AmdNeg destination -> modifies destination
    AmdSar destination -> modifies destination
    AmdIdiv _ -> writes [RAX, RDX]
    AmdImulWide _ -> writes [RAX, RDX]
    AmdCqo -> writes [RDX]
    AmdMovqToXmm _ _ -> Writes []
    AmdMovdToXmm _ _ -> Writes []
    AmdSse {} -> Writes []
    AmdFma {} -> Writes []
    AmdUcomis {} -> Writes []
    AmdCvtsi2s {} -> Writes []
    AmdMovqFromXmm destination _ -> writes [destination]
    AmdMovdFromXmm destination _ -> writes [destination]
    AmdCvtts2si _ destination _ -> writes [destination]
    AmdBitCount _ destination _ -> writes [destination]
    AmdBitScan _ destination _ -> writes [destination]
    AmdBmi2 _ destination _ _ -> writes [destination]
    AmdMulx high low _ -> writes [high, low]
    -- Each atomic operation writes its register, and @cmpxchg@ writes rax.
    AmdAtomic _ _ memory source
      | memoryBase memory == RSP -> Forgets
      | otherwise -> writes [source, RAX]
    AmdMfence -> Writes []
  where
    writes registers
      | RSP `elem` registers = Forgets
      | otherwise = Writes (map registerKey registers)
    modifies destination =
      case destination of
        Amd64RmRegister register -> writes [register]
        Amd64RmMemory (Amd64Memory RSP offset) -> WritesSlot offset
        Amd64RmMemory _ -> Writes []
    narrowAccess base
      | base == RSP = Forgets
      | otherwise = Writes []

-- | The enumeration lists the 16 quad-word registers first, then their
-- double-word names, then their byte names, each in the same order.
quadWord :: Amd64Register -> Bool
quadWord register = fromEnum register < registerCount && register /= RSP

registerKey :: Amd64Register -> Int
registerKey register = fromEnum register `rem` registerCount

-- | The number of registers in each width class of the enumeration.
registerCount :: Int
registerCount = 16

prologueFrame :: Bool -> Int -> [Amd64Statement]

-- | A frame has no frame pointer: @rbp@ is a register of the allocator.
-- The frame is 8 bytes larger than its contents, so that the stack pointer
-- is 16-byte aligned in the frame.
prologueFrame framed size
  | framed = adjustStack AmdSub (size + 8)
  | otherwise = []

canonicalizeRegister :: Type -> Amd64Register -> [Amd64Statement]
canonicalizeRegister ty register =
  case ty of
    I1 -> [amd64Instruction (AmdMovzx register (Amd64RmRegister (byteRegister register)))]
    I8 -> [amd64Instruction (AmdMovzx register (Amd64RmRegister (byteRegister register)))]
    I16 -> [amd64Instruction (AmdMovzxWord register (Amd64RmRegister register))]
    I32 -> [amd64Instruction (AmdMov (dwordRegister register) (Amd64MoveRegister (dwordRegister register)))]
    F32 -> [amd64Instruction (AmdMov (dwordRegister register) (Amd64MoveRegister (dwordRegister register)))]
    _ -> []

adjustStack :: (Amd64Rm -> Amd64BinarySource -> Amd64Instruction) -> Int -> [Amd64Statement]
adjustStack operation bytes
  | bytes == 0 = []
  | otherwise = [amd64Instruction (operation (Amd64RmRegister RSP) (Amd64BinaryImmediate (toInteger bytes)))]

leaveFrame :: Ctx Amd64Register -> Int -> [Amd64Statement]
leaveFrame ctx displacement =
  restoreRegisters ctx displacement
    <> ( if layoutFramed (ctxLayout ctx)
           then adjustStack AmdAdd (layoutSize (ctxLayout ctx) + 8 + displacement)
           else adjustStack AmdAdd displacement
       )

returnInstruction :: Ctx Amd64Register -> [Amd64Statement]
returnInstruction ctx =
  [amd64Instruction (if ctxIncomingOverflow ctx == 0 then AmdRet else AmdRetImm (ctxIncomingOverflow ctx))]

restoreRegisters :: Ctx Amd64Register -> Int -> [Amd64Statement]
restoreRegisters ctx displacement =
  [ amd64Instruction (AmdMov register (Amd64MoveMemory (Amd64Memory RSP (fromIntegral (offset + displacement)))))
  | (register, offset) <- layoutSaved (ctxLayout ctx)
  ]

loadSlot :: Amd64Register -> Int -> Amd64Statement
loadSlot register offset = amd64Instruction (AmdMov register (Amd64MoveMemory (slotMemory offset)))

storeSlot :: Amd64Register -> Int -> Amd64Statement
storeSlot register offset = amd64Instruction (AmdStore (slotMemory offset) (Amd64StoreRegister register))

slotMemory :: Int -> Amd64Memory
slotMemory offset = Amd64Memory RSP (fromIntegral offset)

storeSlotImmediate :: Int -> Integer -> Maybe Amd64Statement
storeSlotImmediate offset bits =
  case signedImmediate bits of
    Just value -> Just (amd64Instruction (AmdStore (slotMemory offset) (Amd64StoreImmediate value)))
    Nothing -> Nothing

literalInto :: Type -> Amd64Register -> Literal -> [Amd64Statement]
literalInto ty register literal =
  case Native.literalBits ty literal of
    Just bits -> [immediate register bits]
    Nothing ->
      case literal of
        LitSymbol symbol -> [address register (lirSymbol symbol)]
        _ -> []

smallImmediate :: Type -> Operand -> Maybe Integer
smallImmediate ty operand =
  case operand of
    OperandLiteral (LitInt value)
      | not (isFloatType ty) -> signedImmediate (canonicalInteger ty value)
    OperandLiteral LitNull -> Just 0
    _ -> Nothing

-- | A narrow constant as a signed value of its width. It fits a
-- sign-extended 32-bit immediate.
wrappedImmediate :: Type -> Operand -> Maybe Integer
wrappedImmediate ty operand =
  case operand of
    OperandLiteral (LitInt value)
      | not (isFloatType ty),
        typeBits ty <= 32 ->
          Just (signedValue (typeBits ty) (canonicalInteger ty value))
    _ -> smallImmediate ty operand

signedValue :: Int -> Integer -> Integer
signedValue bits value
  | value >= Bits.bit (bits - 1) = value - Bits.bit bits
  | otherwise = value

signedImmediate :: Integer -> Maybe Integer
signedImmediate bits
  | bits < Bits.bit 31 = Just bits
  | bits >= Bits.bit 64 - Bits.bit 31 = Just (bits - Bits.bit 64)
  | otherwise = Nothing

canonicalInteger :: Type -> Integer -> Integer
canonicalInteger ty value
  | typeBits ty >= 64 = value `mod` Bits.bit 64
  | otherwise = value `mod` Bits.bit (typeBits ty)

-- | The address of a symbol, through its Global Offset Table entry. A
-- RIP-relative @lea@ of a symbol from a shared library cannot link into a
-- position-independent executable. The linker relaxes the GOT load to a
-- @lea@ when the symbol lives in the executable, so a local symbol costs
-- nothing.
address :: Amd64Register -> Text -> Amd64Statement
address register label = amd64Instruction (AmdMovGot register label)

-- | Put a constant in a register. Zero comes from @xor r32, r32@, which is
-- two or three bytes where @mov r32, 0@ is five or six. The xor writes the
-- condition flags. Instruction selection puts each flag reader directly
-- after the instruction that sets its flags, and it loads each constant
-- before that instruction, so no constant comes between the two.
immediate :: (Integral value) => Amd64Register -> value -> Amd64Statement
immediate register value
  | integer == 0 = amd64Instruction (AmdXor (Amd64RmRegister dword) (Amd64BinaryRegister dword))
  | integer >= 0 && integer <= 0xffffffff = amd64Instruction (AmdMov (dwordRegister register) (Amd64MoveImmediate integer))
  | otherwise = amd64Instruction (AmdMov register (Amd64MoveImmediate (integer `mod` Bits.bit 64)))
  where
    integer = toInteger value
    dword = dwordRegister register

move :: Amd64Register -> Amd64Register -> [Amd64Statement]
move destination source
  | destination == source = []
  | otherwise = [amd64Instruction (AmdMov destination (Amd64MoveRegister source))]

tshow :: (Show value) => value -> Text
tshow = T.pack . show

data Test
  = TestNonZero !Amd64Register
  | TestZero !Amd64Register
  | TestFlags !Amd64Condition
  | TestFloatEqual
  | TestFloatNotEqual

-- | A test of the bits of a mask of 31 bits or less, for a branch on zero or
-- not zero. A mask in the low byte uses the shorter byte form.
testMask :: Amd64Register -> Integer -> Amd64Statement
testMask register mask =
  amd64Instruction (AmdTestImmediate (Amd64RmRegister ((if mask < 256 then byteRegister else dwordRegister) register)) mask)

conditionTest :: Ctx Amd64Register -> Maybe Fused -> Operand -> ([Amd64Statement], Test)
conditionTest ctx fused condition =
  case fused of
    Just (FusedBit op ty value bit)
      -- The 32-bit form tests a bit of the low half with one instruction.
      | bit < 32 ->
          let (loads, register) = operandIn' ctx 0 ty scratchLeft value
           in (loads <> [testMask register (2 ^ bit)], TestFlags (integerCondition op))
      | otherwise ->
          let (loads, register) = operandIn' ctx 0 ty scratchLeft value
           in (loads <> [immediate scratchRight (2 ^ bit :: Integer), amd64Instruction (AmdTest (Amd64RmRegister register) scratchRight)], TestFlags (integerCondition op))
    Just (FusedMask op ty value mask) ->
      let (loads, register) = operandIn' ctx 0 ty scratchLeft value
       in (loads <> [testMask register mask], TestFlags (integerCondition op))
    Just (Fused op ty left right)
      | op `elem` [Eq, Ne],
        not (isFloatType ty),
        right `elem` [OperandLiteral (LitInt 0), OperandLiteral LitNull] ->
          let (loads, register) = operandIn' ctx 0 ty scratchLeft left
           in (loads, if op == Eq then TestZero register else TestNonZero register)
      | isFloatType ty ->
          let (loads, flags) = floatFlags ctx op ty left right
           in ( loads,
                case op of
                  Eq -> TestFloatEqual
                  Ne -> TestFloatNotEqual
                  _ -> TestFlags flags
              )
      | otherwise ->
          let (loads, register) = operandIn' ctx 0 ty scratchLeft left
              signed = op `elem` [LtS, LeS, GtS, GeS]
              (extendLeft, leftRegister) = if signed then signExtendInto ty scratchLeft register else ([], register)
           in (loads <> extendLeft <> compareWith ctx ty signed leftRegister right, TestFlags (integerCondition op))
    Just (FusedLoadCompare op ty base offset other onLeft) ->
      let (baseLoads, baseRegister) = operandIn' ctx 0 Ptr scratchLeft base
          place = Amd64Memory baseRegister (fromInteger offset)
          width = typeBytes ty
          -- The compare computes the loaded value minus the other operand,
          -- so a loaded right operand reverses the condition.
          condition' = integerCondition (if onLeft then op else swapCompare op)
          immediateCompare value = (baseLoads <> [amd64Instruction (AmdCmpMemory width place value)], TestFlags condition')
       in case other of
            OperandLiteral literal
              | width < 8,
                Just bits <- Native.literalBits ty literal ->
                  immediateCompare bits
            _
              | width == 8,
                Just value <- smallImmediate ty other ->
                  immediateCompare value
              | width == 8 ->
                  let (otherLoads, register) = operandIn' ctx 0 ty scratchRight other
                      compare'
                        | onLeft = AmdCmp (Amd64RmMemory place) (Amd64BinaryRegister register)
                        | otherwise = AmdCmp (Amd64RmRegister register) (Amd64BinaryMemory place)
                   in (baseLoads <> otherLoads <> [amd64Instruction compare'], TestFlags (integerCondition op))
              | otherwise ->
                  -- A narrow value against a register: load it, then
                  -- compare as before.
                  let loaded = [loadMemory ty scratchLeft place]
                      (left, right) = if onLeft then (OperandLiteral (LitInt 0), other) else (other, OperandLiteral (LitInt 0))
                      signed = op `elem` [LtS, LeS, GtS, GeS]
                   in if onLeft
                        then
                          let (extendLeft, leftRegister) = if signed then signExtendInto ty scratchLeft scratchLeft else ([], scratchLeft)
                           in (baseLoads <> loaded <> extendLeft <> compareWith ctx ty signed leftRegister right, TestFlags (integerCondition op))
                        else
                          let (otherLoads, register) = operandIn' ctx 0 ty scratchRight left
                              (extendLeft, leftRegister) = if signed then signExtendInto ty scratchRight register else ([], register)
                              (extendRight, rightRegister) = if signed then signExtendInto ty scratchLeft scratchLeft else ([], scratchLeft)
                           in ( baseLoads <> loaded <> otherLoads <> extendLeft <> extendRight <> [amd64Instruction (AmdCmp (Amd64RmRegister leftRegister) (Amd64BinaryRegister rightRegister))],
                                TestFlags (integerCondition op)
                              )
    Nothing ->
      let (loads, register) = operandIn' ctx 0 I1 scratchLeft condition
       in (loads, TestNonZero register)

-- | The compare with the operands in the other order.
swapCompare :: CompareOp -> CompareOp
swapCompare op =
  case op of
    LtS -> GtS
    LeS -> GeS
    GtS -> LtS
    GeS -> LeS
    LtU -> GtU
    LeU -> GeU
    GtU -> LtU
    GeU -> LeU
    _ -> op

floatFlags :: Ctx Amd64Register -> CompareOp -> Type -> Operand -> Operand -> ([Amd64Statement], Amd64Condition)
floatFlags ctx op ty left right =
  let (loads, a) = operandIn' ctx 0 ty scratchLeft left
      (loads', b) = operandIn' ctx 0 ty scratchRight right
      ucomis first second = [toFloat ty 0 first, toFloat ty 1 second, amd64Instruction (AmdUcomis (ty == F64) 0 1)]
      (order, flags) =
        case op of
          FLt -> (ucomis b a, AmdAbove)
          FLe -> (ucomis b a, AmdAboveOrEqual)
          FGt -> (ucomis a b, AmdAbove)
          FGe -> (ucomis a b, AmdAboveOrEqual)
          Ne -> (ucomis a b, AmdNotEqual)
          _ -> (ucomis a b, AmdEqual)
   in (loads <> loads' <> order, flags)

-- | The dispatch of a branch table of five-byte jumps. The unsigned compare
-- also sends a value below the first slot to the no-match label. A small
-- table is not faster than a binary search with predicted branches.
branchTable :: Ctx Amd64Register -> Type -> Amd64Register -> Integer -> Int -> Name -> Name -> Maybe [Amd64Statement]
branchTable ctx ty register low slots noMatch table
  | low < 0 || low >= 2 ^ (30 :: Int) || slots < branchTableSlots || typeBits ty < 64 = Nothing
  | otherwise =
      Just
        ( [amd64Instruction (AmdLea scratchLeft (Amd64MemoryAddress (Amd64Memory register (fromInteger (negate low)))))]
            <> compareWith ctx ty False scratchLeft (OperandLiteral (LitInt (toInteger slots - 1)))
            <> [ amd64Instruction (AmdJcc AmdAbove noMatch),
                 amd64Instruction (AmdLea scratchLeft (Amd64MemoryAddress (Amd64IndexedMemory scratchLeft scratchLeft 2 0))),
                 amd64Instruction (AmdLeaLabel scratchRight table),
                 amd64Instruction (AmdAdd (Amd64RmRegister scratchLeft) (Amd64BinaryRegister scratchRight)),
                 amd64Instruction (AmdJmp (Amd64JumpRegister scratchLeft))
               ]
        )

-- | A branch table has this many slots or more.
branchTableSlots :: Int
branchTableSlots = 32

-- | The jump of one branch of a switch test. See 'nbCompareAndBranches'.
switchJump :: CompareOp -> Name -> Amd64Instruction
switchJump op label =
  case op of
    LtU -> AmdJcc AmdBelow label
    GtU -> AmdJcc AmdAbove label
    _ -> AmdJe label

compareWith :: Ctx Amd64Register -> Type -> Bool -> Amd64Register -> Operand -> [Amd64Statement]
compareWith ctx ty signed left right =
  case (smallImmediate ty right, wrappedImmediate ty right) of
    (Just value, _)
      | not signed || typeBits ty >= 64 || value < 2 ^ (typeBits ty - 1) ->
          [amd64Instruction (AmdCmp (Amd64RmRegister left) (Amd64BinaryImmediate value))]
    -- A signed narrow compare reads the left operand sign-extended.
    (_, Just value)
      | signed ->
          [amd64Instruction (AmdCmp (Amd64RmRegister left) (Amd64BinaryImmediate value))]
      -- The upper half of a 32-bit value is zero, so the 32-bit form
      -- compares the same bits.
      | typeBits ty == 32 ->
          [amd64Instruction (AmdCmp (Amd64RmRegister (dwordRegister left)) (Amd64BinaryImmediate value))]
    -- A symbol address needs no register: the compare reads it from the
    -- Global Offset Table entry.
    _
      | OperandLiteral (LitSymbol symbol) <- right,
        typeBits ty == 64 ->
          [amd64Instruction (AmdCmpGot left (lirSymbol symbol))]
    -- A canonical value in a slot compares as a 64-bit word. A signed
    -- narrow compare needs the value sign-extended in a register.
    _
      | OperandVar var <- right,
        LocSlot offset <- home ctx var,
        not signed || typeBits ty >= 64 ->
          [amd64Instruction (AmdCmp (Amd64RmRegister left) (Amd64BinaryMemory (slotMemory offset)))]
    _ ->
      let (loads, register) = operandIn' ctx 0 ty scratchRight right
          (extend, rightRegister) = if signed then signExtendInto ty scratchRight register else ([], register)
       in loads <> extend <> [amd64Instruction (AmdCmp (Amd64RmRegister left) (Amd64BinaryRegister rightRegister))]

branchUnless :: Test -> Name -> M [Amd64Statement]
branchUnless test label =
  case test of
    TestNonZero register -> pure [testZero register, amd64Instruction (AmdJe label)]
    TestZero register -> pure [testZero register, amd64Instruction (AmdJne label)]
    TestFlags condition -> pure [amd64Instruction (AmdJcc (inverseCondition condition) label)]
    TestFloatEqual -> pure [amd64Instruction (AmdJne label), amd64Instruction (AmdJcc AmdParity label)]
    TestFloatNotEqual -> do
      over <- freshLabel "unordered"
      pure [amd64Instruction (AmdJcc AmdParity over), amd64Instruction (AmdJe label), Amd64Label over]

branchWhen :: Test -> Name -> M [Amd64Statement]
branchWhen test label =
  case test of
    TestNonZero register -> pure [testZero register, amd64Instruction (AmdJne label)]
    TestZero register -> pure [testZero register, amd64Instruction (AmdJe label)]
    TestFlags condition -> pure [amd64Instruction (AmdJcc condition label)]
    TestFloatEqual -> do
      over <- freshLabel "unordered"
      pure [amd64Instruction (AmdJcc AmdParity over), amd64Instruction (AmdJe label), Amd64Label over]
    TestFloatNotEqual -> pure [amd64Instruction (AmdJne label), amd64Instruction (AmdJcc AmdParity label)]

data RightOperand
  = RightRegister !Amd64Register
  | RightImmediate !Integer
  | -- | A spilled value, read from its slot.
    RightMemory !Amd64Memory

binarySource :: RightOperand -> Amd64BinarySource
binarySource operand =
  case operand of
    RightRegister register -> Amd64BinaryRegister register
    RightImmediate value -> Amd64BinaryImmediate value
    RightMemory place -> Amd64BinaryMemory place

amd64Binary :: Amd64Level -> Ctx Amd64Register -> BinaryOp -> Type -> Amd64Register -> Amd64Register -> Operand -> M [Amd64Statement]
amd64Binary level ctx op ty dst a right =
  case op of
    Add | ty == I32 -> pure (arithmetic32 True AmdAdd)
    Add ->
      let (loads, b) = wrappedValue ty right
       in pure
            ( loads
                <> narrow
                  ty
                  dst
                  ( case b of
                      RightImmediate value -> addImmediate dst a value
                      _ -> arith True AmdAdd dst a b
                  )
            )
    Sub | ty == I32 -> pure (arithmetic32 False AmdSub)
    Sub ->
      let (loads, b) = wrappedValue ty right
       in pure
            ( loads
                <> narrow
                  ty
                  dst
                  ( case b of
                      RightImmediate value | value > negate (2 ^ (31 :: Int)) -> addImmediate dst a (negate value)
                      _ -> arith False AmdSub dst a b
                  )
            )
    Mul
      | ty == I32 ->
          let (loads, b) = rightRegister ty right
           in pure (loads <> multiply (dwordRegister dst) (dwordRegister a) (dwordRegister b))
    Mul ->
      let (loads, b) = rightRegister ty right
       in pure (loads <> narrow ty dst (multiply dst a b))
    DivS -> do
      checks <- signedDivisionChecks op ty a right
      pure (checks <> [amd64Instruction AmdCqo, amd64Instruction (AmdIdiv (Amd64RmRegister scratchRight))] <> narrow ty dst (move dst RAX))
    DivU -> do
      zero <- trapLabel "integer division by zero"
      let (loads, b) = rightRegister ty right
      pure (loads <> move RAX a <> [testZero b, amd64Instruction (AmdJe zero), clearRdx, amd64Instruction (AmdDiv (Amd64RmRegister b))] <> move dst RAX)
    RemS -> do
      checks <- signedDivisionChecks op ty a right
      pure (checks <> [amd64Instruction AmdCqo, amd64Instruction (AmdIdiv (Amd64RmRegister scratchRight))] <> narrow ty dst (move dst RDX))
    RemU -> do
      zero <- trapLabel "integer division by zero"
      let (loads, b) = rightRegister ty right
      pure (loads <> move RAX a <> [testZero b, amd64Instruction (AmdJe zero), clearRdx, amd64Instruction (AmdDiv (Amd64RmRegister b))] <> move dst RDX)
    -- The upper bits of a narrow value are zero, so an and with a
    -- sign-extended constant keeps them zero.
    And ->
      let (loads, b) = wrappedValue ty right
       in pure (loads <> arith True AmdAnd dst a b)
    Or -> pure (logical AmdOr)
    Xor -> pure (logical AmdXor)
    RotL -> pure (rotateBits True)
    RotR -> pure (rotateBits False)
    Shl -> pure (shift ty dst (move dst a) AmdShl AmdShlImmediate right)
    ShrS -> pure (shift ty dst (signExtendTo dst ty a) AmdSar AmdSarImmediate right)
    ShrU -> pure (shift ty dst (move dst a) AmdShr AmdShrImmediate right)
    -- A narrow mask has no set bit above its width, so the result of the
    -- 32-bit form is canonical.
    Pdep -> pure (bmi2 AmdPdep)
    Pext -> pure (bmi2 AmdPext)
  where
    arithmetic32 commutative instruction =
      let (loads, b) = wrappedValue ty right
          source = case b of
            RightImmediate value -> RightImmediate value
            RightRegister register -> RightRegister (dwordRegister register)
            RightMemory place -> RightMemory place
       in loads <> arith commutative instruction (dwordRegister dst) (dwordRegister a) source
    rotateBits leftward
      | ty == I1 = move dst a
      | Just 0 <- count = move dst a
      | Just n <- count,
        bits >= 32,
        dst /= a,
        level == Amd64Modern =
          [amd64Instruction (AmdRorx (width dst) (width a) (if leftward then (bits - n) `mod` bits else n))]
      | Just n <- count = move dst a <> [amd64Instruction (AmdRotate leftward bits (width dst) (Just n))]
      | otherwise =
          let (loads, b) = rightRegister ty right
           in loads <> move RCX b <> move dst a <> [amd64Instruction (AmdRotate leftward bits (width dst) Nothing)]
      where
        bits = typeBits ty
        width = case ty of
          I8 -> byteRegister
          I32 -> dwordRegister
          _ -> id
        count = case right of
          OperandLiteral (LitInt n) -> Just (fromInteger (n `mod` toInteger bits))
          _ -> Nothing
    bmi2 operation =
      let (loads, b) = rightRegister ty right
          width register = if typeBits ty == 64 then register else dwordRegister register
       in loads <> [amd64Instruction (AmdBmi2 operation (width dst) (width a) (width b))]
    rightValue operandTy operand =
      case smallImmediate operandTy operand of
        Just value -> ([], RightImmediate value)
        Nothing
          | OperandVar var <- operand,
            LocSlot offset <- home ctx var ->
              ([], RightMemory (slotMemory offset))
        Nothing ->
          let (loads, b) = operandIn' ctx 0 operandTy scratchRight operand
           in (loads, RightRegister b)
    -- The result of the operation is narrowed, or its upper bits stay
    -- zero, so a narrow constant counts only modulo the width of its type.
    wrappedValue operandTy operand =
      case wrappedImmediate operandTy operand of
        Just value -> ([], RightImmediate value)
        Nothing -> rightValue operandTy operand
    rightRegister operandTy = operandIn' ctx 0 operandTy scratchRight
    -- An or and a xor with a 32-bit constant that has the sign bit set use
    -- the 32-bit form, which zero-extends its result.
    logical instruction =
      case (smallImmediate ty right, wrappedImmediate ty right) of
        (Nothing, Just value)
          | typeBits ty == 32 ->
              arith True instruction (dwordRegister dst) (dwordRegister a) (RightImmediate value)
        _ ->
          let (loads, b) = rightValue ty right
           in loads <> arith True instruction dst a b
    arith commutative instruction dest left b
      | dest == left = [amd64Instruction (instruction (Amd64RmRegister dest) (binarySource b))]
      | RightRegister register <- b,
        register == dest =
          if commutative
            then [amd64Instruction (instruction (Amd64RmRegister dest) (Amd64BinaryRegister left))]
            else
              let scratch = if ty == I32 && op `elem` [Add, Sub] then dwordRegister scratchLeft else scratchLeft
               in move scratch left <> [amd64Instruction (instruction (Amd64RmRegister scratch) (binarySource b))] <> move dest scratch
      | otherwise = move dest left <> [amd64Instruction (instruction (Amd64RmRegister dest) (binarySource b))]
    addImmediate dest left value
      | dest /= left = [amd64Instruction (AmdLea dest (Amd64MemoryAddress (Amd64Memory left (fromInteger value))))]
      | otherwise = arith True AmdAdd dest left (RightImmediate value)
    multiply dest left b
      | dest == left = [amd64Instruction (AmdImul dest (Amd64RmRegister b))]
      | dest == b = [amd64Instruction (AmdImul dest (Amd64RmRegister left))]
      | otherwise = move dest left <> [amd64Instruction (AmdImul dest (Amd64RmRegister b))]
    shift operandTy dest prepare byCount byImmediate operand =
      case operand of
        OperandLiteral (LitInt count) ->
          prepare <> narrowShift operandTy dest [amd64Instruction (byImmediate (Amd64RmRegister dest) (fromInteger (count `mod` toInteger (typeBits operandTy))))]
        _ ->
          let (loads, b) = rightRegister operandTy operand
           in loads
                <> move RCX b
                <> [amd64Instruction (AmdAnd (Amd64RmRegister RCX) (Amd64BinaryImmediate (toInteger (typeBits operandTy - 1)))) | typeBits operandTy /= 64]
                <> prepare
                <> narrowShift operandTy dest [amd64Instruction (byCount (Amd64RmRegister dest))]
    narrowShift operandTy dest body = body <> narrowRegister operandTy dest
    signedDivisionChecks divisionOp operandTy left operand = do
      zero <- trapLabel "integer division by zero"
      skip <- freshLabel "div"
      minusOne <-
        if divisionOp == DivS
          then do
            overflow <- trapLabel "integer overflow"
            pure
              [ immediate scratchLeft (minimumSigned operandTy),
                amd64Instruction (AmdCmp (Amd64RmRegister RAX) (Amd64BinaryRegister scratchLeft)),
                amd64Instruction (AmdJe overflow)
              ]
          else pure [immediate scratchRight (1 :: Integer)]
      let (loads, b) = rightRegister operandTy operand
      pure
        ( loads
            <> signExtendTo RAX operandTy left
            <> signExtendTo scratchRight operandTy b
            <> [ testZero scratchRight,
                 amd64Instruction (AmdJe zero),
                 amd64Instruction (AmdCmp (Amd64RmRegister scratchRight) (Amd64BinaryImmediate (-1))),
                 amd64Instruction (AmdJne skip)
               ]
            <> minusOne
            <> [Amd64Label skip]
        )
    narrow operandTy dest body = body <> narrowRegister operandTy dest

bitCount :: UnaryOp -> Type -> Amd64Register -> Amd64Register -> [Amd64Statement]
bitCount op ty dst a =
  let bits = typeBits ty
   in case op of
        Popcount -> [amd64Instruction (AmdBitCount AmdPopcnt dst (Amd64RmRegister a))]
        Clz ->
          [amd64Instruction (AmdBitCount AmdLzcnt dst (Amd64RmRegister a))]
            <> [amd64Instruction (AmdSub (Amd64RmRegister dst) (Amd64BinaryImmediate (toInteger (64 - bits)))) | bits < 64]
        Ctz
          | bits < 64 ->
              move scratchLeft a
                <> ( case signedImmediate (2 ^ bits) of
                       Just value -> [amd64Instruction (AmdOr (Amd64RmRegister scratchLeft) (Amd64BinaryImmediate value))]
                       Nothing -> [immediate scratchRight (2 ^ bits :: Integer), amd64Instruction (AmdOr (Amd64RmRegister scratchLeft) (Amd64BinaryRegister scratchRight))]
                   )
                <> [amd64Instruction (AmdBitCount AmdTzcnt dst (Amd64RmRegister scratchLeft))]
          | otherwise -> [amd64Instruction (AmdBitCount AmdTzcnt dst (Amd64RmRegister a))]

-- | The leading and the trailing zero count with the baseline instructions.
-- @bsr@ and @bsf@ set the zero flag for a zero operand and then give no
-- result, so a conditional move gives the count. A move does not change the
-- flags. The first instruction reads the operand, which can be a scratch
-- register, before another one writes a scratch register.
portableBitCount :: UnaryOp -> Type -> Amd64Register -> Amd64Register -> [Amd64Statement]
portableBitCount op ty dst a =
  case op of
    -- The index of the highest set bit is 63 minus the count. The
    -- exclusive or gives that difference, and 127 becomes 64.
    Clz ->
      scan AmdBsr 127
        <> [amd64Instruction (AmdXor (Amd64RmRegister scratchRight) (Amd64BinaryImmediate 63))]
        <> [amd64Instruction (AmdSub (Amd64RmRegister scratchRight) (Amd64BinaryImmediate (toInteger (64 - bits)))) | bits < 64]
        <> move dst scratchRight
    Ctz -> scan AmdBsf (toInteger bits) <> move dst scratchRight
    -- 'portableFunction' replaces this operation.
    Popcount -> bitCount op ty dst a
  where
    bits = typeBits ty
    scan operation zero =
      [ amd64Instruction (AmdBitScan operation scratchRight (Amd64RmRegister a)),
        immediate scratchLeft zero,
        amd64Instruction (AmdCmov AmdEqual scratchRight (Amd64RmRegister scratchLeft))
      ]

-- | RAX and RDX are reserved by functionScratch for this instruction.
quotRemWide :: Ctx Amd64Register -> Amd64Register -> Amd64Register -> Operand -> Operand -> Operand -> M [Amd64Statement]
quotRemWide ctx quotient remainder high low divisor =
  pure
    ( operandTo' ctx I64 RDX high
        <> operandTo' ctx I64 RAX low
        <> operandTo' ctx I64 scratchRight divisor
        <> [amd64Instruction (AmdDiv (Amd64RmRegister scratchRight))]
        <> move quotient RAX
        <> move remainder RDX
    )

wide :: Amd64Level -> WideOp -> Type -> Amd64Register -> Amd64Register -> Amd64Register -> Amd64Register -> [Amd64Statement]
wide level op ty low high a b =
  case op of
    MulWideU
      | typeBits ty == 64, level == Amd64Modern -> move RDX a <> [amd64Instruction (AmdMulx high low b)]
      | typeBits ty == 64 -> move RAX a <> [amd64Instruction (AmdMul (Amd64RmRegister b))] <> move low RAX <> move high RDX
      | otherwise ->
          move scratchLeft a
            <> [amd64Instruction (AmdImul scratchLeft (Amd64RmRegister b))]
            <> move high scratchLeft
            <> [amd64Instruction (AmdShrImmediate (Amd64RmRegister high) (typeBits ty))]
            <> narrowRegister ty high
            <> narrowRegister ty scratchLeft
            <> move low scratchLeft
    MulWideS
      | typeBits ty == 64 -> move RAX a <> [amd64Instruction (AmdImulWide (Amd64RmRegister b))] <> move low RAX <> move high RDX
      | otherwise ->
          signExtendTo scratchLeft ty a
            <> signExtendTo scratchRight ty b
            <> [amd64Instruction (AmdImul scratchLeft (Amd64RmRegister scratchRight))]
            <> move high scratchLeft
            <> [amd64Instruction (AmdSarImmediate (Amd64RmRegister high) (typeBits ty))]
            <> narrowRegister ty high
            <> narrowRegister ty scratchLeft
            <> move low scratchLeft
    AddCarry
      | typeBits ty == 64 -> carryFlags op ty low a b <> setFlag AmdCarry high
      | otherwise ->
          move scratchLeft a
            <> [amd64Instruction (AmdAdd (Amd64RmRegister scratchLeft) (Amd64BinaryRegister b))]
            <> move high scratchLeft
            <> [amd64Instruction (AmdShrImmediate (Amd64RmRegister high) (typeBits ty))]
            <> narrowRegister ty scratchLeft
            <> move low scratchLeft
    SubBorrow ->
      move scratchLeft a
        <> [amd64Instruction (AmdSub (Amd64RmRegister scratchLeft) (Amd64BinaryRegister b))]
        <> setFlag AmdCarry high
        <> narrowRegister ty scratchLeft
        <> move low scratchLeft

-- | An addition with a carry, or a subtraction with a borrow, of 64 bits
-- that leaves the carry or the borrow in the carry flag only. The result can
-- share a register with an operand. A move does not change the flags.
carryFlags :: WideOp -> Type -> Amd64Register -> Amd64Register -> Amd64Register -> [Amd64Statement]
carryFlags op _ low a b =
  case op of
    SubBorrow
      | low == b && low /= a -> move scratchLeft a <> [instruction AmdSub scratchLeft b] <> move low scratchLeft
      | otherwise -> move low a <> [instruction AmdSub low b]
    _
      | low == b -> [instruction AmdAdd low a]
      | otherwise -> move low a <> [instruction AmdAdd low b]
  where
    instruction operation destination source = amd64Instruction (operation (Amd64RmRegister destination) (Amd64BinaryRegister source))

-- | Add the carry flag to a value. Both a carry and a borrow set it.
carryIncrement :: WideOp -> Amd64Register -> Amd64Register -> [Amd64Statement]
carryIncrement _ dst value =
  move dst value <> [amd64Instruction (AmdAdc (Amd64RmRegister dst) (Amd64BinaryImmediate 0))]

compareResult :: Ctx Amd64Register -> CompareOp -> Type -> Amd64Register -> Operand -> Operand -> [Amd64Statement]
compareResult ctx op ty dst left right
  | isFloatType ty = floatCompare ctx op ty dst left right
  | otherwise =
      let signed = op `elem` [LtS, LeS, GtS, GeS]
          (loads, a) = operandIn' ctx 0 ty scratchLeft left
          (extendLeft, a') = if signed then signExtendInto ty scratchLeft a else ([], a)
       in loads <> extendLeft <> compareWith ctx ty signed a' right <> setFlag (integerCondition op) dst

floatCompare :: Ctx Amd64Register -> CompareOp -> Type -> Amd64Register -> Operand -> Operand -> [Amd64Statement]
floatCompare ctx op ty dst left right =
  let (loads, flags) = floatFlags ctx op ty left right
   in loads
        <> case op of
          Eq -> setFlag AmdEqual dst <> setFlag AmdNotParity scratchRight <> [amd64Instruction (AmdAnd (Amd64RmRegister dst) (Amd64BinaryRegister scratchRight))]
          Ne -> setFlag AmdNotEqual dst <> setFlag AmdParity scratchRight <> [amd64Instruction (AmdOr (Amd64RmRegister dst) (Amd64BinaryRegister scratchRight))]
          _ | op `elem` [FLt, FLe, FGt, FGe] -> setFlag flags dst
          _ -> [immediate dst (0 :: Integer)]

floatUnary :: FloatUnaryOp -> Type -> Amd64Register -> Amd64Register -> [Amd64Statement]
floatUnary op ty dst a =
  case op of
    FNeg -> [immediate scratchRight (signBit ty)] <> move dst a <> [amd64Instruction (AmdXor (Amd64RmRegister dst) (Amd64BinaryRegister scratchRight))]
    FAbs -> [immediate scratchRight (signBit ty - 1)] <> move dst a <> [amd64Instruction (AmdAnd (Amd64RmRegister dst) (Amd64BinaryRegister scratchRight))]
    FSqrt -> [toFloat ty 0 a, amd64Instruction (AmdSse SseSqrt (ty == F64) 0 0), fromFloat ty dst 0]

-- | A fused multiply-add. Each operand goes to its float register before
-- the next one uses the scratch register, and the destination is written
-- last, thus it can be the same register as an operand.
floatMulAdd :: Ctx Amd64Register -> Type -> Amd64Register -> Operand -> Operand -> Operand -> [Amd64Statement]
floatMulAdd ctx ty dst left right addend =
  concat [loads <> [toFloat ty xmm' a] | (xmm', operand) <- [(0, left), (1, right), (2, addend)], let (loads, a) = operandIn' ctx 0 ty scratchLeft operand]
    <> [amd64Instruction (AmdFma (ty == F64) 0 1 2), fromFloat ty dst 0]

select :: Ctx Amd64Register -> Type -> Amd64Register -> Operand -> Operand -> Operand -> [Amd64Statement]
select ctx ty dst condition left right =
  case condition of
    OperandLiteral literal -> operandTo' ctx ty dst (if literal == LitInt 0 || literal == LitNull then right else left)
    OperandVar var ->
      let (conditionLoads, test) =
            case home ctx var of
              LocRegister register
                | register == dst -> (move scratchRight register, testZero scratchRight)
                | otherwise -> ([], testZero register)
              LocSlot offset -> ([], amd64Instruction (AmdCmp (Amd64RmMemory (slotMemory offset)) (Amd64BinaryImmediate 0)))
          other = if dst == scratchLeft then scratchRight else scratchLeft
       in case right of
            OperandVar rightVar
              | home ctx rightVar == LocRegister dst ->
                  let (loads, a) = operandIn' ctx 0 ty other left
                   in conditionLoads <> loads <> [test, amd64Instruction (AmdCmov AmdNotEqual dst (Amd64RmRegister a))]
            _ ->
              let (loads, b) = operandIn' ctx 0 ty other right
               in conditionLoads <> loads <> operandTo' ctx ty dst left <> [test, amd64Instruction (AmdCmov AmdEqual dst (Amd64RmRegister b))]

convert :: Ctx Amd64Register -> ConvertOp -> Type -> Type -> Amd64Register -> Amd64Register -> M [Amd64Statement]
convert _ctx op from to dst a =
  case op of
    SExt -> pure (signExtendTo dst from a <> narrowRegister to dst)
    ZExt -> pure (move dst a)
    Trunc -> pure (truncateTo dst to a)
    IToFS ->
      let (extend, a') = signExtendInto from scratchLeft a
       in pure (extend <> [amd64Instruction (AmdCvtsi2s (to == F64) 0 a'), fromFloat to dst 0])
    IToFU
      | typeBits from == 64 -> unsignedToFloat to dst a
      | otherwise -> pure [amd64Instruction (AmdCvtsi2s (to == F64) 0 a), fromFloat to dst 0]
    FToIS -> floatToInteger True from to dst a
    FToIU -> floatToInteger False from to dst a
    FpExt -> pure [amd64Instruction (AmdMovdToXmm 0 (dwordRegister a)), amd64Instruction (AmdSse SseConvertWidth False 0 0), amd64Instruction (AmdMovqFromXmm dst 0)]
    FpTrunc -> pure [amd64Instruction (AmdMovqToXmm 0 a), amd64Instruction (AmdSse SseConvertWidth True 0 0), amd64Instruction (AmdMovdFromXmm (dwordRegister dst) 0)]
    Bitcast -> pure (move dst a)

unsignedToFloat :: Type -> Amd64Register -> Amd64Register -> M [Amd64Statement]
unsignedToFloat to dst a = do
  large <- freshLabel "utof_large"
  done <- freshLabel "utof_done"
  pure
    ( [ testZero a,
        amd64Instruction (AmdJcc AmdSign large),
        amd64Instruction (AmdCvtsi2s (to == F64) 0 a),
        amd64Instruction (AmdJmp (Amd64JumpLabel done)),
        Amd64Label large
      ]
        <> move scratchRight a
        <> [amd64Instruction (AmdShrImmediate (Amd64RmRegister scratchRight) 1)]
        <> move scratchLeft a
        <> [ amd64Instruction (AmdAnd (Amd64RmRegister scratchLeft) (Amd64BinaryImmediate 1)),
             amd64Instruction (AmdOr (Amd64RmRegister scratchRight) (Amd64BinaryRegister scratchLeft)),
             amd64Instruction (AmdCvtsi2s (to == F64) 0 scratchRight),
             amd64Instruction (AmdSse SseAdd (to == F64) 0 0),
             Amd64Label done,
             fromFloat to dst 0
           ]
    )

floatToInteger :: Bool -> Type -> Type -> Amd64Register -> Amd64Register -> M [Amd64Statement]
floatToInteger signed from to dst a = do
  invalid <- trapLabel "invalid float to integer conversion"
  let widen = if from == F64 then [amd64Instruction (AmdMovqToXmm 0 a)] else [amd64Instruction (AmdMovdToXmm 0 (dwordRegister a)), amd64Instruction (AmdSse SseConvertWidth False 0 0)]
      bits = typeBits to
      (lower, excludeLower, upper) = integerConversionBounds signed from to
      bound value = [immediate scratchRight (toInteger (castDoubleToWord64 value)), amd64Instruction (AmdMovqToXmm 1 scratchRight), amd64Instruction (AmdUcomis True 0 1)]
      lowerCheck = bound lower <> [amd64Instruction (AmdJcc (if excludeLower then AmdBelowOrEqual else AmdBelow) invalid)]
      upperCheck = bound upper <> [amd64Instruction (AmdJcc AmdAboveOrEqual invalid)]
  body <-
    if signed || bits < 64
      then pure [amd64Instruction (AmdCvtts2si True dst 0)]
      else do
        large <- freshLabel "ftou_large"
        done <- freshLabel "ftou_done"
        pure
          [ immediate scratchRight (toInteger (castDoubleToWord64 (2 ^^ (63 :: Int)))),
            amd64Instruction (AmdMovqToXmm 1 scratchRight),
            amd64Instruction (AmdUcomis True 0 1),
            amd64Instruction (AmdJcc AmdAboveOrEqual large),
            amd64Instruction (AmdCvtts2si True dst 0),
            amd64Instruction (AmdJmp (Amd64JumpLabel done)),
            Amd64Label large,
            amd64Instruction (AmdSse SseSub True 0 1),
            amd64Instruction (AmdCvtts2si True dst 0),
            immediate scratchRight (signBit F64),
            amd64Instruction (AmdXor (Amd64RmRegister dst) (Amd64BinaryRegister scratchRight)),
            Amd64Label done
          ]
  pure
    ( widen
        <> [amd64Instruction (AmdUcomis True 0 0), amd64Instruction (AmdJcc AmdParity invalid)]
        <> lowerCheck
        <> upperCheck
        <> body
        <> narrowRegister to dst
    )

amd64Load :: Ctx Amd64Register -> Type -> Operand -> Integer -> Amd64Register -> [Amd64Statement]
amd64Load ctx ty base offset dst =
  let (loads, baseRegister) = operandIn' ctx 0 Ptr scratchRight base
   in loads <> [loadMemory ty dst (Amd64Memory baseRegister (fromInteger offset))] <> [mask | ty == I1, mask <- narrowRegister I1 dst]

amd64Store :: Ctx Amd64Register -> Type -> Operand -> Operand -> Integer -> [Amd64Statement]
amd64Store ctx ty value base offset =
  let (loads', baseRegister) = operandIn' ctx 0 Ptr scratchRight base
      place = Amd64Memory baseRegister (fromInteger offset)
   in case value of
        -- A small 64-bit constant goes straight to memory. A symbol
        -- address does not: its 32-bit form (@R_X86_64_32S@) cannot link
        -- into a position-independent executable, so the address goes
        -- through a register.
        _
          | typeBits ty == 64,
            Just bits <- smallImmediate ty value ->
              loads' <> [amd64Instruction (AmdStore place (Amd64StoreImmediate bits))]
        _ ->
          let (loads, a) = operandIn' ctx 0 ty scratchLeft value
           in loads <> loads' <> [storeMemory ty place a]

-- | The memory operand of an atomic operation. The base is in its own
-- register or in the right scratch register.
atomicMemory :: Ctx Amd64Register -> Operand -> Integer -> ([Amd64Statement], Amd64Memory)
atomicMemory ctx base offset =
  let (loads, baseRegister) = operandIn' ctx 0 Ptr scratchRight base
   in (loads, Amd64Memory baseRegister (fromInteger offset))

-- | A sequentially consistent store is an exchange, which has an implicit
-- lock. A plain store gives the other orders.
amd64StoreAtomic :: Ctx Amd64Register -> MemoryOrder -> Type -> Operand -> Operand -> Integer -> [Amd64Statement]
amd64StoreAtomic ctx order ty value base offset
  | order == SeqCst =
      let (loads, a) = operandIn' ctx 0 ty scratchLeft value
          (loads', memory) = atomicMemory ctx base offset
       in loads <> move scratchLeft a <> loads' <> [amd64Instruction (AmdAtomic AmdXchg (typeBytes ty) memory scratchLeft)]
  | otherwise = amd64Store ctx ty value base offset

-- | @lock cmpxchg@ compares the location with @rax@ and gives the old value
-- in @rax@. A function with this operation keeps no value in @rax@.
amd64CompareSwap :: Ctx Amd64Register -> MemoryOrder -> Type -> Amd64Register -> Operand -> Operand -> Operand -> Integer -> NativeM Amd64LirError [Amd64Statement]
amd64CompareSwap ctx _ ty dst expected replacement base offset =
  let (loads, memory) = atomicMemory ctx base offset
      (loads', new) = operandIn' ctx 0 ty scratchLeft replacement
   in pure
        ( loads
            <> operandTo' ctx ty RAX expected
            <> loads'
            <> [amd64Instruction (AmdAtomic AmdCmpxchg (typeBytes ty) memory new)]
            <> move dst RAX
            <> narrowRegister ty dst
        )

-- | An exchange and an addition give the old value in their register. AMD64
-- has no or that gives the old value, so the or is a loop of compare and
-- swap operations. A function with an or keeps no value in @rax@ and @rdx@.
amd64AtomicRmw :: Ctx Amd64Register -> AtomicOp -> MemoryOrder -> Type -> Amd64Register -> Operand -> Operand -> Integer -> NativeM Amd64LirError [Amd64Statement]
amd64AtomicRmw ctx op _ ty dst value base offset =
  let width = typeBytes ty
      (loads, memory) = atomicMemory ctx base offset
      (loads', a) = operandIn' ctx 0 ty scratchLeft value
      swap atomicOp =
        loads
          <> loads'
          <> move scratchLeft a
          <> [amd64Instruction (AmdAtomic atomicOp width memory scratchLeft)]
          <> move dst scratchLeft
          <> narrowRegister ty dst
   in case op of
        AtomicXchg -> pure (swap AmdXchg)
        AtomicAdd -> pure (swap AmdXadd)
        AtomicOr -> do
          retry <- freshLabel "atomic_or"
          pure
            ( loads
                <> operandTo' ctx ty RDX value
                <> [ loadMemory ty RAX memory,
                     Amd64Label retry,
                     amd64Instruction (AmdMov scratchLeft (Amd64MoveRegister RAX)),
                     amd64Instruction (AmdOr (Amd64RmRegister scratchLeft) (Amd64BinaryRegister RDX)),
                     amd64Instruction (AmdAtomic AmdCmpxchg width memory scratchLeft),
                     amd64Instruction (AmdJne retry)
                   ]
                <> move dst RAX
                <> narrowRegister ty dst
            )

amd64PtrAdd :: Ctx Amd64Register -> Amd64Register -> Operand -> Amd64Register -> [Amd64Statement]
amd64PtrAdd ctx a offset dst =
  case smallImmediate I64 offset of
    Just value -> [amd64Instruction (AmdLea dst (Amd64MemoryAddress (Amd64Memory a (fromInteger value))))]
    Nothing ->
      let (loads', b) = operandIn' ctx 0 I64 scratchRight offset
       in loads' <> arithAdd dst a b
  where
    arithAdd dest left right
      | dest == left = [amd64Instruction (AmdAdd (Amd64RmRegister dest) (Amd64BinaryRegister right))]
      | right == dest = [amd64Instruction (AmdAdd (Amd64RmRegister dest) (Amd64BinaryRegister left))]
      | otherwise = move dest left <> [amd64Instruction (AmdAdd (Amd64RmRegister dest) (Amd64BinaryRegister right))]

data CArgumentLocation
  = CGeneral Amd64Register
  | CFloat Int
  | CStack Int

-- | The System V layout of the C arguments. Integer and float arguments use
-- independent register counters. Each stack argument takes eight bytes, in
-- the order of the arguments, and the area is a multiple of 16 bytes.
cArgumentLayout :: [Type] -> ([(Int, Type, CArgumentLocation)], Int)
cArgumentLayout = go 0 0 0 0
  where
    go _ _ _ offset [] = ([], ((offset + 15) `div` 16) * 16)
    go index general floating offset (ty : rest)
      | isFloatType ty && floating < 8 =
          next (CFloat floating) general (floating + 1) offset
      | not (isFloatType ty) && general < length argumentRegisters =
          next (CGeneral (argumentRegisters !! general)) (general + 1) floating offset
      | otherwise =
          next (CStack offset) general floating (offset + 8)
      where
        next location general' floating' offset' =
          let (locations, bytes) = go (index + 1) general' floating' offset' rest
           in ((index, ty, location) : locations, bytes)

-- | Move the C arguments to their places. A slot operand is at the given
-- displacement above its usual offset, and the stack arguments start at
-- @stackBase@ above the stack pointer. The moves do not change @r10@, which
-- holds the target of an indirect call. @al@ gets the number of float
-- registers, which a variadic callee uses.
cArgumentMoves :: Ctx Amd64Register -> Int -> Int -> [Type] -> [Operand] -> [Amd64Statement]
cArgumentMoves ctx displacement stackBase parameterTypes arguments =
  concat
    [ loads <> [storeSlot register (stackBase + offset)]
    | (index, ty, CStack offset) <- locations,
      let (loads, register) = operandIn' ctx displacement ty scratchLeft (arguments !! index)
    ]
    <> concat
      [ loads <> [toFloat ty slot register]
      | (index, ty, CFloat slot) <- locations,
        let (loads, register) = operandIn' ctx displacement ty scratchLeft (arguments !! index)
      ]
    <> parallelMove'
      [ (LocRegister register, Native.displaceSource displacement (source ty (arguments !! index)))
      | (index, ty, CGeneral register) <- locations
      ]
    <> [immediate RAX (length [() | (_, _, CFloat _) <- locations])]
  where
    (locations, _) = cArgumentLayout (take (length arguments) (parameterTypes <> repeat I64))
    source ty operand = case operand of
      OperandVar var -> SourceLocation (home ctx var)
      OperandLiteral literal -> SourceLiteral ty literal

-- | Move the C parameters to their homes. The stack parameters start eight
-- bytes above the return address.
cParameterMoves :: Ctx Amd64Register -> [Amd64Statement]
cParameterMoves ctx =
  concat [canonicalizeRegister ty register | (_, ty, CGeneral register) <- locations]
    <> parallelMove'
      [ (home ctx (names !! index), SourceLocation (LocRegister register))
      | (index, _, CGeneral register) <- locations
      ]
    <> concat
      [ [amd64Instruction (AmdMovqFromXmm scratchLeft slot)]
          <> canonicalizeRegister ty scratchLeft
          <> save index
      | (index, ty, CFloat slot) <- locations
      ]
    <> concat
      [ [loadSlot scratchLeft (frameBytes' (ctxLayout ctx) + 8 + offset)]
          <> canonicalizeRegister ty scratchLeft
          <> save index
      | (index, ty, CStack offset) <- locations
      ]
  where
    parameters = functionParameters (ctxFunction ctx)
    names = map fst parameters
    (locations, _) = cArgumentLayout (map snd parameters)
    save index = parallelMove' [(home ctx (names !! index), SourceLocation (LocRegister scratchLeft))]

-- | A C tail call reuses the stack argument area of the caller only when
-- that area is large enough. Otherwise, the function calls and returns.
cTailNeedsCall :: Function -> [Type] -> Bool
cTailNeedsCall function parameterTypes =
  snd (cArgumentLayout parameterTypes) > available
  where
    available = case functionConvention function of
      CConvention -> snd (cArgumentLayout (map snd (functionParameters function)))
      AihcConvention -> 0

cTailCallFrame :: Map Symbol Signature -> Function -> Bool
cTailCallFrame signatures function = any needsFrame (functionBlocks function)
  where
    needsFrame block = case blockTerminator block of
      TailCall symbol _ -> maybe False cFrame (Map.lookup symbol signatures)
      TailCallIndirect _ _ signature -> cFrame signature
      _ -> False
    cFrame signature = signatureConvention signature == CConvention && cTailNeedsCall function (signatureParameters signature)

amd64Call :: Ctx Amd64Register -> Either Symbol Signature -> [Operand] -> [Var] -> M [Amd64Statement]
amd64Call ctx callee arguments results =
  let (convention, resultTypes, parameterTypes) = Native.calleeSignature ctx callee
      branch = case callee of
        Left symbol -> [amd64Instruction (AmdCall (lirSymbol symbol))]
        Right _ -> [amd64Instruction (AmdCallRegister scratchRight)]
   in pure (amd64CallWith ctx convention resultTypes parameterTypes branch arguments results)

-- | A call with the given branch. An indirect call has its target in @r10@.
amd64CallWith :: Ctx Amd64Register -> CallingConvention -> [Type] -> [Type] -> [Amd64Statement] -> [Operand] -> [Var] -> [Amd64Statement]
amd64CallWith ctx convention resultTypes parameterTypes branch arguments results =
  let outgoing = case convention of
        CConvention -> snd (cArgumentLayout (take (length arguments) types))
        AihcConvention -> overflowBytes' (length arguments)
      types = parameterTypes <> repeat I64
      argumentMoves = case convention of
        AihcConvention ->
          concat
            [ loads <> [storeSlot register (Native.overflowSlot amd64Backend outgoing position)]
            | (position, (ty, argument)) <- zip [0 :: Int ..] (drop (length aihcArgumentRegisters) (zip types arguments)),
              let (loads, register) = operandIn' ctx outgoing ty scratchLeft argument
            ]
            <> parallelMove'
              [ (LocRegister register, Native.displaceSource outgoing (operandSource ctx ty argument))
              | (register, (ty, argument)) <- zip aihcArgumentRegisters (zip types arguments)
              ]
        CConvention -> cArgumentMoves ctx outgoing 0 parameterTypes arguments
      -- The callee of the aihc convention removes its stack block.
      cleanup = case convention of
        CConvention -> adjustStack AmdAdd outgoing
        AihcConvention -> []
      resultMoves =
        case convention of
          AihcConvention -> parallelMove' [(home ctx var, SourceLocation (LocRegister register)) | (var, register) <- zip results resultRegisters]
          CConvention ->
            concat
              [ floatResult ty <> canonicalizeRegister ty RAX <> parallelMove' [(home ctx var, SourceLocation (LocRegister RAX))]
              | (var, ty) <- zip results resultTypes
              ]
   in adjustStack AmdSub outgoing <> argumentMoves <> branch <> cleanup <> resultMoves
  where
    floatResult ty =
      case ty of
        F64 -> [amd64Instruction (AmdMovqFromXmm RAX 0)]
        F32 -> [amd64Instruction (AmdMovdFromXmm EAX 0)]
        _ -> []

amd64CallIndirect :: Ctx Amd64Register -> Operand -> [Operand] -> Signature -> [Var] -> M [Amd64Statement]
amd64CallIndirect ctx target arguments signature results = do
  stub <- trapLabel "indirect call to a non-function"
  body <- amd64Call ctx (Right signature) arguments results
  pure (operandTo' ctx Code scratchRight target <> [testZero scratchRight, amd64Instruction (AmdJe stub)] <> body)

amd64TailCall :: Ctx Amd64Register -> Either Text Operand -> CallingConvention -> [Type] -> [Operand] -> M [Amd64Statement]
amd64TailCall ctx callee convention parameterTypes arguments =
  case convention of
    AihcConvention
      | functionConvention (ctxFunction ctx) == AihcConvention -> blockTailCall
      | otherwise -> aihcTailCall
    CConvention -> do
      when (ctxIncomingOverflow ctx /= 0) $
        unsupportedText "C tail call from a function with an overflow parameter block"
      targetLoad <- case callee of
        Left _ -> pure []
        Right operand -> do
          stub <- trapLabel "indirect call to a non-function"
          pure (operandTo' ctx Code scratchRight operand <> [testZero scratchRight, amd64Instruction (AmdJe stub)])
      let branch = case callee of
            Left label -> jump label
            Right _ -> amd64Instruction (AmdJmp (Amd64JumpRegister scratchRight))
          call = case callee of
            Left label -> amd64Instruction (AmdCall label)
            Right _ -> amd64Instruction (AmdCallRegister scratchRight)
          function = ctxFunction ctx
      -- After a call, the result of the callee stays in rax or xmm0, where
      -- the caller of this function reads it.
      pure $
        if cTailNeedsCall function parameterTypes
          then
            targetLoad
              <> amd64CallWith ctx CConvention (functionResults function) parameterTypes [call] arguments []
              <> leaveFrame ctx 0
              <> returnInstruction ctx
          else
            targetLoad
              <> cArgumentMoves ctx 0 (frameBytes' layout + 8) parameterTypes arguments
              <> leaveFrame ctx 0
              <> [branch]
  where
    layout = ctxLayout ctx
    jump label = amd64Instruction (AmdJmp (Amd64JumpLabel (SymbolName label)))
    -- A tail call from an aihc function. The end of the stack block of the
    -- function stays where it is, and each argument slot is at the same
    -- distance below it in each function (see 'nbOverflowHomes'). The
    -- return address moves when the callee needs a stack block of another
    -- size. One parallel move puts the arguments, the indirect target, and
    -- the return address in place. An argument that
    -- is already in its slot needs no move. When the new return address is
    -- below the stack pointer, the stack pointer first goes down, so that a
    -- signal cannot write over a slot.
    blockTailCall = do
      let frame = frameBytes' layout
          incoming = ctxIncomingOverflow ctx
          outgoing = overflowBytes' (length arguments)
          top = frame + 8 + incoming
          newReturn = top - outgoing - 8
          types = parameterTypes <> repeat I64
          typed = zip types arguments
          -- The slots of a function without a frame are below the stack
          -- pointer (see 'nbRedZone'). A move through @push@ and @pop@ would
          -- write over them, so the stack pointer first goes below them when
          -- the move can need that fallback: an indirect target in @r10@
          -- and @rax@ in use by an argument.
          redZoneBytes = negate (minimum (0 : Map.elems (layoutSlots layout)))
          registerArguments = zip aihcArgumentRegisters typed
          raxInUse =
            RAX `elem` map fst registerArguments
              || or [True | (_, argument) <- registerArguments, SourceLocation (LocRegister RAX) <- [Native.operandSource ctx I64 (snd argument)]]
              || or [True | (_, argument) <- drop (length aihcArgumentRegisters) typed, SourceLocation (LocRegister RAX) <- [Native.operandSource ctx I64 argument]]
          mayPush = redZoneBytes > 0 && target == Just scratchRight && raxInUse
          extra =
            max
              (if newReturn < 0 then 16 * ((negate newReturn + 15) `div` 16) else 0)
              (if mayPush then 16 * ((redZoneBytes + 15) `div` 16) else 0)
          source ty operand = Native.displaceSource extra (Native.operandSource ctx ty operand)
          argumentMoves =
            [(LocRegister register, source ty argument) | (register, (ty, argument)) <- zip aihcArgumentRegisters typed]
              <> [ (LocSlot (extra + top - 8 * (position + 1)), source ty argument)
                 | (position, (ty, argument)) <- zip [0 :: Int ..] (drop (length aihcArgumentRegisters) typed)
                 ]
              <> [(LocSlot (extra + newReturn), SourceLocation (LocSlot (extra + frame))) | newReturn /= frame]
          written = map fst registerArguments
          -- An indirect target stays in its own register when no move
          -- writes that register. Otherwise it moves to @r10@.
          target = case callee of
            Right (OperandVar var)
              | LocRegister register <- Native.home ctx var,
                register `notElem` written,
                register /= scratchLeft ->
                  Just register
            Right _ -> Just scratchRight
            Left _ -> Nothing
          moves =
            [(LocRegister scratchRight, source Code operand) | target == Just scratchRight, Right operand <- [callee]]
              <> argumentMoves
          branch = case (callee, target) of
            (Right _, Just register) -> amd64Instruction (AmdJmp (Amd64JumpRegister register))
            _ -> either jump (const (amd64Instruction (AmdJmp (Amd64JumpRegister scratchRight)))) callee
      check <-
        case callee of
          Right (OperandVar var) | Set.member var (ctxNonNullCode ctx) -> pure []
          Left _ -> pure []
          Right _ -> do
            stub <- trapLabel "indirect call to a non-function"
            pure [testZero (fromMaybe scratchRight target), amd64Instruction (AmdJe stub)]
      pure (adjustStack AmdSub extra <> tailMoves [scratchRight | target /= Just scratchRight] (maybeToList target) moves <> check <> adjustStack AmdAdd (extra + newReturn) <> [branch])
    -- An aihc callee preserves no register, and a C function must keep
    -- the preserved registers of its caller. So a C function cannot pass
    -- control to an aihc function with a tail call.
    aihcTailCall = unsupportedText "aihc tail call from a C function"

-- | A parallel move of a tail call. @r11@ parks a value of a cycle. A move
-- from a slot to a slot goes through a free register: one of the given free
-- registers, or @rax@ when no move reads or writes it and it does not hold
-- a kept value. Without one, the move
-- uses @push@ and @pop@, which need no register but are slower. A constant
-- that needs a register to reach a slot goes there after the other moves,
-- through @r11@.
tailMoves :: [Amd64Register] -> [Amd64Register] -> [(Location Amd64Register, MoveSource Amd64Register)] -> [Amd64Statement]
tailMoves free kept moves =
  concatMap emit (orderMoves locationOf SourceLocation (LocRegister scratchLeft) direct)
    <> concat [literalInto ty scratchLeft literal <> [storeSlot scratchLeft offset] | (offset, ty, literal) <- late]
  where
    (direct, late) = foldr split ([], []) moves
    split entry (now, later) =
      case entry of
        (LocSlot offset, SourceLiteral ty literal)
          | Nothing <- Native.literalBits ty literal >>= storeSlotImmediate offset -> (now, (offset, ty, literal) : later)
        _ -> (entry : now, later)
    locationOf source =
      case source of
        SourceLocation location -> Just location
        SourceLiteral _ _ -> Nothing
    emit (destination, source) =
      case (destination, source) of
        (LocRegister target, SourceLocation (LocRegister register)) -> move target register
        (LocRegister target, SourceLocation (LocSlot offset)) -> [loadSlot target offset]
        (LocRegister target, SourceLiteral ty literal) -> literalInto ty target literal
        (LocSlot offset, SourceLocation (LocRegister register)) -> [storeSlot register offset]
        (LocSlot offset, SourceLocation (LocSlot from)) ->
          case slotScratch of
            Just register -> [loadSlot register from, storeSlot register offset]
            Nothing -> [amd64Instruction (AmdPushMemory (slotMemory from)), amd64Instruction (AmdPopMemory (slotMemory offset))]
        (LocSlot offset, SourceLiteral ty literal) ->
          maybe [] pure (Native.literalBits ty literal >>= storeSlotImmediate offset)
    used = kept <> [register | (LocRegister register, _) <- moves] <> [register | (_, SourceLocation (LocRegister register)) <- moves]
    slotScratch = case free <> [RAX | RAX `notElem` used] of
      register : _ -> Just register
      [] -> Nothing

testZero :: Amd64Register -> Amd64Statement
testZero register = amd64Instruction (AmdTest (Amd64RmRegister register) register)

clearRdx :: Amd64Statement
clearRdx = amd64Instruction (AmdXor (Amd64RmRegister EDX) (Amd64BinaryRegister EDX))

setFlag :: Amd64Condition -> Amd64Register -> [Amd64Statement]
setFlag condition register =
  [ amd64Instruction (AmdSet condition (Amd64RmRegister (byteRegister register))),
    amd64Instruction (AmdMovzx register (Amd64RmRegister (byteRegister register)))
  ]

minimumSigned :: Type -> Integer
minimumSigned ty = negate (2 ^ (typeBits ty - 1))

signBit :: Type -> Integer
signBit ty = 2 ^ (typeBits ty - 1)

narrowRegister :: Type -> Amd64Register -> [Amd64Statement]
narrowRegister ty register =
  case ty of
    I1 -> [amd64Instruction (AmdAnd (Amd64RmRegister register) (Amd64BinaryImmediate 1))]
    I8 -> [amd64Instruction (AmdMovzx register (Amd64RmRegister (byteRegister register)))]
    I16 -> [amd64Instruction (AmdMovzxWord register (Amd64RmRegister register))]
    I32 -> [amd64Instruction (AmdMov (dwordRegister register) (Amd64MoveRegister (dwordRegister register)))]
    F32 -> [amd64Instruction (AmdMov (dwordRegister register) (Amd64MoveRegister (dwordRegister register)))]
    _ -> []

truncateTo :: Amd64Register -> Type -> Amd64Register -> [Amd64Statement]
truncateTo destination ty source =
  case ty of
    I1 -> move destination source <> [amd64Instruction (AmdAnd (Amd64RmRegister destination) (Amd64BinaryImmediate 1))]
    I8 -> [amd64Instruction (AmdMovzx destination (Amd64RmRegister (byteRegister source)))]
    I16 -> [amd64Instruction (AmdMovzxWord destination (Amd64RmRegister source))]
    I32 -> [amd64Instruction (AmdMov (dwordRegister destination) (Amd64MoveRegister (dwordRegister source)))]
    _ -> move destination source

signExtendTo :: Amd64Register -> Type -> Amd64Register -> [Amd64Statement]
signExtendTo destination ty source =
  case ty of
    I1 -> move destination source <> [amd64Instruction (AmdNeg (Amd64RmRegister destination))]
    I8 -> [amd64Instruction (AmdMovsxByte destination (Amd64RmRegister (byteRegister source)))]
    I16 -> [amd64Instruction (AmdMovsxWord destination (Amd64RmRegister source))]
    I32 -> [amd64Instruction (AmdMovsxd destination (Amd64RmRegister (dwordRegister source)))]
    _ -> move destination source

signExtendInto :: Type -> Amd64Register -> Amd64Register -> ([Amd64Statement], Amd64Register)
signExtendInto ty scratch source
  | typeBits ty >= 64 = ([], source)
  | otherwise = (signExtendTo scratch ty source, scratch)

toFloat :: Type -> Int -> Amd64Register -> Amd64Statement
toFloat ty xmm general
  | ty == F64 = amd64Instruction (AmdMovqToXmm xmm general)
  | otherwise = amd64Instruction (AmdMovdToXmm xmm (dwordRegister general))

fromFloat :: Type -> Amd64Register -> Int -> Amd64Statement
fromFloat ty general xmm
  | ty == F64 = amd64Instruction (AmdMovqFromXmm general xmm)
  | otherwise = amd64Instruction (AmdMovdFromXmm (dwordRegister general) xmm)

byteRegister :: Amd64Register -> Amd64Register
byteRegister register =
  case register of
    RAX -> AL
    RCX -> CL
    RDX -> DL
    RBX -> BL
    RSP -> SPL
    RBP -> BPL
    RSI -> SIL
    RDI -> DIL
    R8 -> R8B
    R9 -> R9B
    R10 -> R10B
    R11 -> R11B
    R12 -> R12B
    R13 -> R13B
    R14 -> R14B
    R15 -> R15B
    other -> other

dwordRegister :: Amd64Register -> Amd64Register
dwordRegister register =
  case register of
    RAX -> EAX
    RCX -> ECX
    RDX -> EDX
    RBX -> EBX
    RSP -> ESP
    RBP -> EBP
    RSI -> ESI
    RDI -> EDI
    R8 -> R8D
    R9 -> R9D
    R10 -> R10D
    R11 -> R11D
    R12 -> R12D
    R13 -> R13D
    R14 -> R14D
    R15 -> R15D
    other -> other

floatOp :: FloatBinaryOp -> Amd64SseOp
floatOp op =
  case op of
    FAdd -> SseAdd
    FSub -> SseSub
    FMul -> SseMul
    FDiv -> SseDiv

integerCondition :: CompareOp -> Amd64Condition
integerCondition op =
  case op of
    Eq -> AmdEqual
    Ne -> AmdNotEqual
    LtS -> AmdLess
    LtU -> AmdBelow
    LeS -> AmdLessOrEqual
    LeU -> AmdBelowOrEqual
    GtS -> AmdGreater
    GtU -> AmdAbove
    GeS -> AmdGreaterOrEqual
    GeU -> AmdAboveOrEqual
    FLt -> AmdBelow
    FLe -> AmdBelowOrEqual
    FGt -> AmdAbove
    FGe -> AmdAboveOrEqual

inverseCondition :: Amd64Condition -> Amd64Condition
inverseCondition condition =
  case condition of
    AmdOverflow -> AmdNotOverflow
    AmdNotOverflow -> AmdOverflow
    AmdCarry -> AmdAboveOrEqual
    AmdBelow -> AmdAboveOrEqual
    AmdAboveOrEqual -> AmdBelow
    AmdEqual -> AmdNotEqual
    AmdNotEqual -> AmdEqual
    AmdBelowOrEqual -> AmdAbove
    AmdAbove -> AmdBelowOrEqual
    AmdLess -> AmdGreaterOrEqual
    AmdGreaterOrEqual -> AmdLess
    AmdLessOrEqual -> AmdGreater
    AmdGreater -> AmdLessOrEqual
    AmdSign -> AmdNotSign
    AmdNotSign -> AmdSign
    AmdParity -> AmdNotParity
    AmdNotParity -> AmdParity

-- | The base register of a memory operand.
memoryBase :: Amd64Memory -> Amd64Register
memoryBase memory =
  case memory of
    Amd64Memory base _ -> base
    Amd64IndexedMemory base _ _ _ -> base

loadMemory :: Type -> Amd64Register -> Amd64Memory -> Amd64Statement
loadMemory ty value memory =
  case typeBytes ty of
    1 -> amd64Instruction (AmdMovzx value (Amd64RmMemory memory))
    2 -> amd64Instruction (AmdMovzxWord value (Amd64RmMemory memory))
    4 -> amd64Instruction (AmdMov (dwordRegister value) (Amd64MoveMemory memory))
    _ -> amd64Instruction (AmdMov value (Amd64MoveMemory memory))

storeMemory :: Type -> Amd64Memory -> Amd64Register -> Amd64Statement
storeMemory ty memory value =
  case typeBytes ty of
    1 -> amd64Instruction (AmdStoreByte memory (byteRegister value))
    2 -> amd64Instruction (AmdStoreWord memory value)
    4 -> amd64Instruction (AmdStore memory (Amd64StoreRegister (dwordRegister value)))
    _ -> amd64Instruction (AmdStore memory (Amd64StoreRegister value))
