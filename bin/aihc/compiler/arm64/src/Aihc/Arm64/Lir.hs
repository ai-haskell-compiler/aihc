{-# LANGUAGE OverloadedStrings #-}

-- | Compile Lir modules to AArch64 objects: Mach-O for Darwin, and ELF for
-- Linux.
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
-- The @aihc@ calling convention passes the first 24 arguments in registers:
-- the first five in @x19@ to @x23@, the next ones in @x0@ to @x13@, and then
-- @x24@ to @x28@. The rest go in a 16-byte aligned block on the stack. The
-- first four arguments of a lowered function are the heap and stack pointers
-- with their limits, and the fifth is its first GRIN argument. A C call
-- preserves @x19@ to @x23@, so these values stay in their registers across
-- a C call. The callee pops
-- that block, so a tail call restores the stack of the caller before it
-- pushes its own block and the stack does not grow. Results come back in
-- @x0@ to @x7@. An aihc function preserves no register: every call clobbers
-- them all, so an aihc function that makes no call and spills nothing needs
-- no frame at all, and one that spills nothing has a frame only in the
-- blocks that call. A C function preserves @x19@ to @x28@ and saves the ones
-- it touches, and it saves all of them when it calls into aihc code.
-- C calls use eight integer registers and eight float registers. Extra
-- scalar arguments go on the stack. The caller removes the 16-byte aligned
-- argument area after the call.
--
-- Four rules differ between the platforms. Darwin puts an underscore before
-- each C symbol. Darwin packs the stack arguments of a C call at their natural
-- size, but Linux gives each one a slot of eight bytes. An Apple processor
-- always has the LSE atomic instructions, but a Linux computer can have an
-- ARMv8.0 processor without them. Thus Linux uses loops with exclusive
-- accesses. The last rule is the object format.
--
-- Narrow integers are canonical: an @iN@ value is zero-extended to 64 bits
-- wherever it lives. A float is its IEEE bit pattern.
module Aihc.Arm64.Lir
  ( Arm64LirError (..),
    compileLirObject,
    compileLirObjectWith,
    writeLirObjectWith,
    writeGrinObjectWith,
    writeGrinObjectPartsWith,
    compileLirStatements,
    elideSlotReloads,
    NativePlatform (..),
  )
where

import Aihc.Arm64.Assemble
import Aihc.Grin.Gc (GcGrinProgram)
import Aihc.Lir.Convert (integerConversionBounds)
import Aihc.Lir.Lint (LintError)
import Aihc.Lir.Lower (ModuleSettings, appleArm64Target, linuxArm64Target)
import Aihc.Lir.RegAlloc (RegisterTables, Registers (..), registerTables)
import Aihc.Lir.Syntax
import Aihc.Native.Elf (writeArm64ElfWith)
import Aihc.Native.Emit qualified as Emit
import Aihc.Native.Lir
import Aihc.Native.Lir qualified as Native
import Aihc.Native.MachO (writeArm64MachO)
import Aihc.Native.Template (TemplateCache)
import Control.Applicative ((<|>))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import GHC.Float (castDoubleToWord64, castFloatToWord32, double2Float)

data Arm64LirError
  = Arm64LirLintErrors ![LintError]
  | Arm64LirUnsupported !Text
  | Arm64LirObjectError !Text
  deriving (Eq, Show)

-- | The object symbol of a Lir symbol. Darwin prefixes C symbols with an
-- underscore, and the module boundary uses the C symbol names.
lirSymbol :: NativePlatform -> Symbol -> Text
lirSymbol platform (Symbol name) =
  case platform of
    DarwinPlatform -> "_" <> name
    LinuxPlatform -> name

compileLirObject :: NativePlatform -> Module -> Either Arm64LirError BL.ByteString
compileLirObject platform = compileLirObjectWith platform True

-- | Assemble the module, linting it first when asked to.
compileLirObjectWith :: NativePlatform -> Bool -> Module -> Either Arm64LirError BL.ByteString
compileLirObjectWith = Emit.compileLirObjectWith . objectBackend

-- | Write an object with bounded section buffers.
writeLirObjectWith :: NativePlatform -> Bool -> Module -> FilePath -> IO ()
writeLirObjectWith = Emit.writeLirObjectWith . objectBackend

-- | Consume each LIR item as GC-GRIN conversion completes it.
writeGrinObjectWith :: NativePlatform -> Maybe TemplateCache -> Maybe Emit.NativeSteps -> Bool -> ModuleSettings -> Maybe FilePath -> GcGrinProgram -> FilePath -> IO ()
writeGrinObjectWith = Emit.writeGrinObjectWith . objectBackend

-- | 'writeGrinObjectWith' for a large module in parts. See
-- 'Emit.writeGrinObjectPartsWith'.
writeGrinObjectPartsWith :: NativePlatform -> Maybe Emit.NativeSteps -> Bool -> ModuleSettings -> Emit.ModuleParts -> Maybe FilePath -> GcGrinProgram -> FilePath -> Maybe (IO ())
writeGrinObjectPartsWith = Emit.writeGrinObjectPartsWith . objectBackend

objectBackend :: NativePlatform -> Emit.ObjectBackend Arm64Statement Arm64Register Arm64LirError
objectBackend platform =
  case platform of
    DarwinPlatform ->
      Emit.ObjectBackend
        { Emit.obNative = darwinBackend,
          Emit.obLowerTarget = appleArm64Target,
          Emit.obTarget = 2,
          Emit.obStatement = applyStatement,
          Emit.obImage = const writeArm64MachO,
          Emit.obError = Arm64LirObjectError . T.pack . show
        }
    LinuxPlatform ->
      Emit.ObjectBackend
        { Emit.obNative = linuxBackend,
          Emit.obLowerTarget = linuxArm64Target,
          Emit.obTarget = 3,
          Emit.obStatement = applyElfStatement,
          Emit.obImage = writeArm64ElfWith,
          Emit.obError = Arm64LirObjectError . T.pack . show
        }

compileLirStatements :: NativePlatform -> Module -> Either Arm64LirError [Arm64Statement]
compileLirStatements = compileNativeStatements . arm64Backend

elideSlotReloads :: [Arm64Statement] -> [Arm64Statement]
elideSlotReloads = elideSlotReloadsWith arm64AsCode

type M = NativeM Arm64LirError

-- | Keep atomic accesses outside adjacent memory instruction fusion.
atomicStatement :: Arm64Statement -> Arm64Statement
atomicStatement (Arm64Code instruction) = Arm64AtomicCode instruction
atomicStatement statement = statement

-- | Select a zero test when the switch needs only equality.
compareAndBranches :: Ctx Arm64Register -> Type -> Arm64Register -> Integer -> [(CompareOp, Name)] -> [Arm64Statement]
compareAndBranches _ _ register 0 [(Eq, label)] = [arm64Instruction (ArmCbz register label)]
compareAndBranches ctx ty register value branches =
  compareWith ctx ty False register (OperandLiteral (LitInt value))
    <> [arm64Instruction (ArmBCond (switchCondition op) label) | (op, label) <- branches]

-- | Join adjacent instructions with one pending statement in the emitter.
-- Labels and atomic accesses stop memory fusion.
combineStatements :: Arm64Statement -> Arm64Statement -> Maybe Arm64Statement
combineStatements (Arm64Code (ArmB target@LocalName {})) label@(Arm64Label next)
  | target == next = Just label
combineStatements (Arm64Code left) (Arm64Code right) = Arm64Code <$> combineInstructions left right
combineStatements _ _ = Nothing

combineInstructions :: Arm64Instruction -> Arm64Instruction -> Maybe Arm64Instruction
combineInstructions left right =
  case (left, right) of
    (ArmStr a (Arm64Offset base offset), ArmStr b (Arm64Offset next offset'))
      | pairFits a b base next offset offset' -> Just (ArmStp a b (Arm64Offset base offset))
    (ArmLdr a (Arm64Offset base offset), ArmLdr b (Arm64Offset next offset'))
      | pairFits a b base next offset offset',
        generalRegister a /= generalRegister base,
        generalRegister a /= generalRegister b ->
          Just (ArmLdp a b (Arm64Offset base offset))
    (ArmMul productRegister a b, ArmAdd result x (Arm64RegisterValue y))
      | result == productRegister, x == productRegister, y /= productRegister -> Just (ArmMadd result a b y)
      | result == productRegister, y == productRegister, x /= productRegister -> Just (ArmMadd result a b x)
    (ArmMul productRegister a b, ArmSub result x (Arm64RegisterValue y))
      | result == productRegister, y == productRegister, x /= productRegister -> Just (ArmMsub result a b x)
    _ -> do
      (result, base, offset) <- addressUpdate left
      case right of
        ArmLdr target (Arm64Offset pointer displacement)
          | pointer == result,
            generalRegister target == generalRegister result,
            scaledAccess target (offset + displacement) ->
              Just (ArmLdr target (Arm64Offset base (offset + displacement)))
          | pointer == result,
            base == result,
            displacement == 0,
            generalRegister target /= generalRegister base,
            offset >= -256,
            offset <= 255 ->
              Just (ArmLdr target (Arm64PreIndex base offset))
        ArmStr value (Arm64Offset pointer 0)
          | pointer == result,
            base == result,
            generalRegister value /= generalRegister base,
            offset >= -256,
            offset <= 255 ->
              Just (ArmStr value (Arm64PreIndex base offset))
        _ -> Nothing
  where
    addressUpdate instruction = case instruction of
      ArmAdd result base (Arm64ImmediateValue offset) -> Just (result, base, fromInteger offset)
      ArmSub result base (Arm64ImmediateValue offset) -> Just (result, base, negate (fromInteger offset))
      _ -> Nothing
    width register = if doubleWord register then 8 else 4
    pairFits a b base next offset offset' =
      base == next
        && doubleWord a == doubleWord b
        && offset' == offset + width a
        && offset `mod` width a == 0
        && offset `div` width a >= -64
        && offset `div` width a <= 63
    scaledAccess register offset = offset >= 0 && offset `mod` width register == 0 && offset `div` width register < 4096

arm64AsCode :: Arm64Statement -> Maybe SlotEffect
arm64AsCode statement =
  case statement of
    Arm64Code instruction -> Just (instructionEffect instruction)
    Arm64AtomicCode _ -> Just Forgets
    _ -> Nothing

operandIn' :: Ctx Arm64Register -> Int -> Type -> Arm64Register -> Operand -> ([Arm64Statement], Arm64Register)
operandIn' ctx = Native.operandIn (arm64Backend (ctxPlatform ctx)) ctx

operandTo' :: Ctx Arm64Register -> Type -> Arm64Register -> Operand -> [Arm64Statement]
operandTo' ctx = Native.operandTo (arm64Backend (ctxPlatform ctx)) ctx

parallelMove' :: Ctx Arm64Register -> [(Location Arm64Register, MoveSource Arm64Register)] -> [Arm64Statement]
parallelMove' ctx = Native.parallelMove (arm64Backend (ctxPlatform ctx))

-- | The bytes of the stack arguments of the aihc convention. The platforms
-- have the same rule for these bytes, and for 'frameBytes''.
overflowBytes' :: Int -> Int
overflowBytes' = Native.overflowBytes darwinBackend

frameBytes' :: Layout Arm64Register -> Int
frameBytes' = Native.frameBytes darwinBackend

arm64Backend :: NativePlatform -> NativeBackend Arm64Statement Arm64Register Arm64LirError
arm64Backend platform =
  case platform of
    DarwinPlatform -> darwinBackend
    LinuxPlatform -> linuxBackend

-- | The backend of each platform. All functions share it.
darwinBackend, linuxBackend :: NativeBackend Arm64Statement Arm64Register Arm64LirError
darwinBackend = platformBackend DarwinPlatform
linuxBackend = platformBackend LinuxPlatform

platformBackend :: NativePlatform -> NativeBackend Arm64Statement Arm64Register Arm64LirError
platformBackend platform =
  NativeBackend
    { nbLintErrors = Arm64LirLintErrors,
      nbUnsupported = Arm64LirUnsupported,
      nbPlatform = platform,
      nbSymbol = lirSymbol platform,
      nbArgumentRegisters = argumentRegisters,
      nbAihcArgumentRegisters = aihcArgumentRegisters,
      nbOverflowHomes = False,
      nbCanFuseLoadCompare = False,
      nbTwoAddress = False,
      nbResultRegisters = argumentRegisters,
      nbPreservedRegisters = preservedRegisters,
      nbScratchLeft = scratchLeft,
      nbScratchRight = scratchRight,
      nbCycleScratch = scratchExtra,
      nbSlotMoveScratch = scratchLeft,
      nbFrameOverhead = 16,
      nbRedZone = 0,
      nbReturnAddressGap = 0,
      nbMaxFrameBytes = Just 32000,
      nbCodeAlign = 2,
      nbAfterObject = case platform of
        DarwinPlatform -> []
        LinuxPlatform -> [Arm64Section NoExecuteStackSection],
      nbRegistersFor = \convention _ -> case convention of
        AihcConvention -> aihcRegisterTables
        CConvention -> cRegisterTables,
      nbSection = case platform of
        DarwinPlatform -> arm64Section
        LinuxPlatform -> Arm64Section,
      nbAlign = arm64Align,
      nbGlobal = arm64Global,
      nbLabel = Arm64Label,
      nbLabelAfter = Arm64LabelAfter,
      nbInnerLabel = Arm64InnerLabel,
      nbBytes = arm64Bytes,
      nbWord = arm64Word,
      nbQuad = arm64Quad,
      nbQuadSymbol = arm64QuadSymbol,
      nbQuadSymbolAddend = arm64QuadSymbolAddend,
      nbAsCode = arm64AsCode,
      nbLabelName = \statement -> case statement of Arm64Label name -> Just name; _ -> Nothing,
      nbBranchTargets = Nothing,
      nbCombine = Just combineStatements,
      nbRenderTraps = renderTraps platform,
      -- A conditional branch reaches 1 MB. A whole-program object is
      -- larger, so each function branches to its own trampoline and the
      -- trampoline takes the 128 MB reach of an unconditional branch.
      nbTrapTrampoline = Just (\local stub -> [Arm64Label local, arm64Instruction (ArmB (SymbolName stub))]),
      nbInfoPrefix = \code info -> [Arm64Word 4 0, Arm64Distance info code],
      nbInfoEntry = [Arm64Word 4 0xd503201f],
      nbPrologueFrame = prologueFrame,
      nbCParameterMoves = cParameterMoves,
      nbTailCallFrame = cTailCallFrame platform,
      nbLeaveFrame = leaveFrame,
      nbBlockFrameBase = 16,
      nbBlockFrameEnter = blockFrameEnter,
      nbBlockFrameLeave = blockFrameLeave,
      nbBlockFrameDrop = id,
      nbSaveReg = storeSlot,
      nbReturn = \ctx -> adjustStack ArmAdd (ctxIncomingOverflow ctx) <> [arm64Instruction ArmRet],
      nbLoadSlot = loadSlot,
      nbStoreSlot = storeSlot,
      nbStoreSlots = slotPairs ArmStp storeSlot,
      nbLoadSlots = slotPairs ArmLdp loadSlot,
      nbMove = move,
      nbLiteralInto = literalInto platform,
      nbStoreSlotImmediate = \_ _ -> Nothing,
      nbCanonicalize = canonicalizeRegister,
      nbFloatFromVec = \ty slot dest -> [arm64Instruction (ArmFmovFromFloat (ty == F64) dest slot)],
      nbFloatToVec = \ty register slot -> [arm64Instruction (ArmFmovToFloat (ty == F64) slot register)],
      nbJump = arm64Instruction . ArmB,
      nbCanFuseBitTest = True,
      nbCanFuseMaskTest = isJust . logicalImmediate 64,
      nbCanFuseFloatCompare = const True,
      nbConditionTest = \ctx fused condition ->
        let (setup, test) = conditionTest ctx fused condition
         in pure (setup, BranchTest (\label -> pure [branchWhen test label]) (\label -> pure [branchUnless test label])),
      nbCompareAndBranches = compareAndBranches,
      nbTableJump = arm64Instruction . ArmB,
      nbBranchTable = Just branchTable,
      nbCReturnFloat = \convention resultTypes ->
        case (convention, resultTypes) of
          (CConvention, [ty]) | isFloatType ty -> [arm64Instruction (ArmFmovToFloat (ty == F64) 0 X0)]
          _ -> [],
      nbBinary = arm64Binary,
      nbRotatedBinary = Just rotatedBinary,
      nbShiftedAdd = Just (const True, \dst a b count -> [arm64Instruction (ArmAddShifted dst a b count)]),
      nbIndexedLoad = Just (indexedLoadAccepts, indexedLoad),
      nbCarryIncrement = Just (carryFlags, carryIncrement),
      nbUnary = bitCount,
      nbWide = wide,
      nbQuotRemWide = Nothing,
      nbCompare = compareResult,
      nbFloatBinary = \op ty dst a b -> [toFloat ty 16 a, toFloat ty 17 b, arm64Instruction (ArmFloat (floatOp op) (ty == F64) 16 16 17), fromFloat ty dst 16],
      nbFloatUnary = \op ty dst a -> [toFloat ty 16 a, arm64Instruction (ArmFloat (floatUnaryOp op) (ty == F64) 16 16 16), fromFloat ty dst 16],
      nbConvert = convert,
      nbFloatMulAdd = arm64FloatMulAdd,
      nbSelect = arm64Select,
      nbLoad = arm64Load,
      nbStore = arm64Store,
      nbLoadAtomic = arm64LoadAtomic,
      nbStoreAtomic = arm64StoreAtomic,
      nbCompareSwap = arm64CompareSwap,
      nbAtomicRmw = arm64AtomicRmw,
      nbFence = \order -> [arm64Instruction (ArmDmb (order == Acquire))],
      nbPtrAdd = arm64PtrAdd,
      nbStackAddr = arm64StackAddr,
      nbGlobalLoad = \dst symbol -> address scratchRight symbol <> [arm64Instruction (ArmLdr dst (Arm64Offset scratchRight 0))],
      nbGlobalStore = \value symbol -> address scratchRight symbol <> [arm64Instruction (ArmStr value (Arm64Offset scratchRight 0))],
      nbCall = arm64Call,
      nbCallIndirect = arm64CallIndirect,
      nbTailCall = arm64TailCall
    }

argumentRegisters :: [Arm64Register]
argumentRegisters = [X0, X1, X2, X3, X4, X5, X6, X7]

-- | The argument registers of the aihc convention. The first four carry the
-- heap and stack context of a lowered function, and the fifth carries its
-- first GRIN argument. They are preserved registers, so a C call does not
-- move them.
aihcArgumentRegisters :: [Arm64Register]
aihcArgumentRegisters =
  [X19, X20, X21, X22, X23]
    <> argumentRegisters
    <> [X8, X9, X10, X11, X12, X13]
    <> [X24, X25, X26, X27, X28]

volatileRegisters :: [Arm64Register]
volatileRegisters = [X8, X9, X10, X11, X12, X13] <> argumentRegisters

preservedRegisters :: [Arm64Register]
preservedRegisters = [X19, X20, X21, X22, X23, X24, X25, X26, X27, X28]

scratchLeft, scratchRight, scratchExtra, scratchTarget :: Arm64Register
scratchLeft = X16
scratchRight = X17
scratchExtra = X15
scratchTarget = X14

-- | The scratch register for the status of an exclusive store. Darwin reserves
-- this register, so only code for Linux can use it.
scratchStatus :: Arm64Register
scratchStatus = X18

-- | The register tables of each convention. All functions share them.
aihcRegisterTables, cRegisterTables :: RegisterTables Arm64Register
aihcRegisterTables = registerTables (registersFor AihcConvention)
cRegisterTables = registerTables (registersFor CConvention)

registersFor :: CallingConvention -> Registers Arm64Register
registersFor convention =
  Registers
    { registersVolatile = volatileRegisters,
      registersPreserved = preservedRegisters,
      registersPreservedCost = convention == CConvention,
      registersArgument = argument . conventionArguments,
      registersResult = argument argumentRegisters,
      registersPairedSaves = True
    }
  where
    conventionArguments callee = case callee of
      AihcConvention -> aihcArgumentRegisters
      CConvention -> argumentRegisters
    argument registers index
      | index < length registers = Just (registers !! index)
      | otherwise = Nothing

renderTraps :: NativePlatform -> [(Text, Int)] -> [Arm64Statement]
renderTraps platform traps =
  let messageLabel index = ".Llir_trap_message_" <> tshow index
      stubs =
        concat
          [ [arm64Align 2, arm64Label (trapStubLabel index)]
              <> address X0 (messageLabel index)
              <> [immediate X1 (BS.length bytes), arm64Instruction (ArmB (SymbolName ".Llir_trap"))]
          | (message, index) <- traps,
            let bytes = Text.encodeUtf8 (message <> "\n")
          ]
      reporter =
        [ arm64Align 2,
          arm64Label ".Llir_trap",
          arm64Instruction (ArmMov X2 (Arm64RegisterValue X1)),
          arm64Instruction (ArmMov X1 (Arm64RegisterValue X0)),
          arm64Instruction (ArmMov X0 (Arm64ImmediateValue 2)),
          arm64Instruction (ArmBl (lirSymbol platform (Symbol "write"))),
          arm64Instruction (ArmMov X0 (Arm64ImmediateValue 1)),
          arm64Instruction (ArmBl (lirSymbol platform (Symbol "_exit"))),
          arm64Instruction (ArmBrk 0)
        ]
      messages =
        concat
          [ [arm64Label (messageLabel index), arm64Bytes (Text.encodeUtf8 (message <> "\n"))]
          | (message, index) <- traps
          ]
   in [arm64Section TextSection] <> stubs <> reporter <> [arm64Section ReadOnlySection] <> messages

trapStubLabel :: Int -> Text
trapStubLabel index = ".Llir_trap_" <> tshow index

instructionEffect :: Arm64Instruction -> SlotEffect
instructionEffect instruction =
  case instruction of
    ArmRet -> Forgets
    ArmBrk _ -> Forgets
    ArmBr _ -> Forgets
    ArmB _ -> Forgets
    ArmBl _ -> Forgets
    ArmBlr _ -> Forgets
    ArmBCond _ _ -> Writes []
    ArmTbz {} -> Writes []
    ArmCbz _ _ -> Writes []
    ArmCbnz _ _ -> Writes []
    ArmCmp _ _ -> Writes []
    ArmCmn _ _ -> Writes []
    ArmTst _ _ -> Writes []
    ArmFcmp {} -> Writes []
    ArmAdr destination _ -> writes [destination]
    ArmAdrp destination _ -> writes [destination]
    ArmAdrpGot destination _ -> writes [destination]
    ArmMov destination value ->
      case value of
        Arm64RegisterValue source
          | doubleWord destination && doubleWord source -> MovesRegister (generalRegister destination) (generalRegister source)
        _ -> writes [destination]
    ArmLdrImmediate destination _ -> writes [destination]
    ArmAddPageOffset destination _ _ -> writes [destination]
    ArmLdrGotPageOffset destination _ _ -> writes [destination]
    ArmAdd destination _ _ -> writes [destination]
    ArmAdds destination _ _ -> writes [destination]
    ArmSub destination _ _ -> writes [destination]
    ArmSubs destination _ _ -> writes [destination]
    ArmAnd destination _ _ -> writes [destination]
    ArmOrr destination _ _ -> writes [destination]
    ArmEor destination _ _ -> writes [destination]
    ArmMvn destination _ -> writes [destination]
    ArmMul destination _ _ -> writes [destination]
    ArmUmulh destination _ _ -> writes [destination]
    ArmSmulh destination _ _ -> writes [destination]
    ArmUdiv destination _ _ -> writes [destination]
    ArmSdiv destination _ _ -> writes [destination]
    ArmMadd destination _ _ _ -> writes [destination]
    ArmMsub destination _ _ _ -> writes [destination]
    ArmLsl destination _ _ -> writes [destination]
    ArmLsr destination _ _ -> writes [destination]
    ArmRor destination _ _ -> writes [destination]
    ArmAndRotate destination _ _ _ -> writes [destination]
    ArmOrrRotate destination _ _ _ -> writes [destination]
    ArmEorRotate destination _ _ _ -> writes [destination]
    ArmAsr destination _ _ -> writes [destination]
    ArmCset destination _ -> writes [destination]
    ArmAddShifted destination _ _ _ -> writes [destination]
    ArmLdrIndexed _ destination base _ _ -> narrowAccess base (writes [destination])
    ArmCinc destination _ _ -> writes [destination]
    ArmCsinv destination _ _ _ -> writes [destination]
    ArmCsel destination _ _ _ -> writes [destination]
    ArmSxtw destination _ -> writes [destination]
    ArmSxtb destination _ -> writes [destination]
    ArmSxth destination _ -> writes [destination]
    ArmClz destination _ -> writes [destination]
    ArmRbit destination _ -> writes [destination]
    ArmCnt {} -> Writes []
    ArmAddv {} -> Writes []
    ArmAndMask destination _ _ -> writes [destination]
    ArmFmovFromFloat _ destination _ -> writes [destination]
    ArmFcvtzs _ destination _ -> writes [destination]
    ArmFcvtzu _ destination _ -> writes [destination]
    ArmFmovToFloat {} -> Writes []
    ArmFloat {} -> Writes []
    ArmFmadd {} -> Writes []
    ArmFcvt {} -> Writes []
    ArmScvtf {} -> Writes []
    ArmUcvtf {} -> Writes []
    ArmLdr destination target ->
      case target of
        Arm64Offset SP offset -> LoadsSlot (generalRegister destination) offset
        Arm64Offset _ _ -> writes [destination]
        _ -> Forgets
    ArmStr source target ->
      case target of
        Arm64Offset SP offset -> StoresSlot (generalRegister source) offset
        Arm64Offset _ _ -> Writes []
        _ -> Forgets
    ArmLdrb destination base _ -> narrowAccess base (writes [destination])
    ArmLdrh destination base _ -> narrowAccess base (writes [destination])
    ArmStrb _ base _ -> narrowAccess base (Writes [])
    ArmStrh _ base _ -> narrowAccess base (Writes [])
    ArmLdp {} -> Forgets
    ArmStp {} -> Forgets
    ArmAtomic _ _ _ _ _ result base -> narrowAccess base (writes [result])
    ArmCas _ _ _ expected _ base -> narrowAccess base (writes [expected])
    ArmExclusiveAtomic _ _ _ _ _ result base new status -> narrowAccess base (writes [result, new, status])
    ArmExclusiveCas _ _ _ _ _ result base status -> narrowAccess base (writes [result, status])
    ArmLdar _ destination base -> narrowAccess base (writes [destination])
    ArmStlr _ _ base -> narrowAccess base (Writes [])
    ArmDmb _ -> Writes []
  where
    writes registers
      | SP `elem` registers = Forgets
      | otherwise = Writes (map generalRegister registers)
    narrowAccess base effect
      | base == SP = Forgets
      | otherwise = effect

doubleWord :: Arm64Register -> Bool
doubleWord register = (register >= X0 && register <= X30) || register == XZR

generalRegister :: Arm64Register -> Int
generalRegister register
  | register >= W0 && register <= W30 = fromEnum register - fromEnum W0
  | register == WZR = fromEnum XZR
  | otherwise = fromEnum register

prologueFrame :: Bool -> Int -> [Arm64Statement]
prologueFrame framed size
  | framed =
      [ arm64Instruction (ArmStp X29 X30 (Arm64PreIndex SP (-16))),
        arm64Instruction (ArmMov X29 (Arm64RegisterValue SP))
      ]
        <> adjustStack ArmSub size
  | otherwise = []

-- | A block frame saves the return address below the stack allocations,
-- with one pair store that also moves the stack pointer. It does not make
-- @x29@ point to it: @x29@ still points to a valid frame record of an
-- older function, so the C callee can make its own.
blockFrameEnter :: Int -> [Arm64Statement]
blockFrameEnter size
  | size <= maximumPairIndex = [arm64Instruction (ArmStp X29 X30 (Arm64PreIndex SP (fromIntegral (negate size))))]
  | otherwise = adjustStack ArmSub size <> [arm64Instruction (ArmStp X29 X30 (Arm64Offset SP 0))]

blockFrameLeave :: Int -> [Arm64Statement]
blockFrameLeave size
  | size <= maximumPairIndex = [arm64Instruction (ArmLdp X29 X30 (Arm64PostIndex SP (fromIntegral size)))]
  | otherwise = arm64Instruction (ArmLdp X29 X30 (Arm64Offset SP 0)) : adjustStack ArmAdd size

-- | The largest index of a pair store or load that one instruction encodes.
maximumPairIndex :: Int
maximumPairIndex = 504

canonicalizeRegister :: Type -> Arm64Register -> [Arm64Statement]
canonicalizeRegister ty register =
  case ty of
    I1 -> [arm64Instruction (ArmAndMask register register 1)]
    I8 -> [arm64Instruction (ArmAndMask register register 8)]
    I16 -> [arm64Instruction (ArmAndMask register register 16)]
    I32 -> [arm64Instruction (ArmAndMask register register 32)]
    F32 -> [arm64Instruction (ArmAndMask register register 32)]
    _ -> []

adjustStack :: (Arm64Register -> Arm64Register -> Arm64Value -> Arm64Instruction) -> Int -> [Arm64Statement]
adjustStack operation bytes
  | bytes == 0 = []
  | addSubImmediate (toInteger bytes) = [arm64Instruction (operation SP SP (Arm64ImmediateValue (fromIntegral bytes)))]
  | otherwise = [immediate scratchExtra bytes, arm64Instruction (operation SP SP (Arm64RegisterValue scratchExtra))]

leaveFrame :: Ctx Arm64Register -> Int -> [Arm64Statement]
leaveFrame ctx displacement =
  restoreRegisters ctx displacement
    <> ( if layoutFramed (ctxLayout ctx)
           then
             [ arm64Instruction (ArmMov SP (Arm64RegisterValue X29)),
               arm64Instruction (ArmLdp X29 X30 (Arm64PostIndex SP 16))
             ]
           else adjustStack ArmAdd displacement
       )

restoreRegisters :: Ctx Arm64Register -> Int -> [Arm64Statement]
restoreRegisters ctx displacement =
  [ arm64Instruction (ArmLdr register (Arm64Offset SP (fromIntegral (offset + displacement))))
  | (register, offset) <- layoutSaved (ctxLayout ctx)
  ]

loadSlot :: Arm64Register -> Int -> Arm64Statement
loadSlot register offset = arm64Instruction (ArmLdr register (Arm64Offset SP (fromIntegral offset)))

-- | Store or load registers at frame slots, two at a time where two slots
-- are next to each other.
slotPairs :: (Arm64Register -> Arm64Register -> Arm64Address -> Arm64Instruction) -> (Arm64Register -> Int -> Arm64Statement) -> [(Arm64Register, Int)] -> [Arm64Statement]
slotPairs pair single slots =
  case slots of
    (first, offset) : (second, offset') : rest
      | offset' == offset + 8,
        offset `mod` 8 == 0,
        offset + 8 <= 504 ->
          arm64Instruction (pair first second (Arm64Offset SP (fromIntegral offset))) : slotPairs pair single rest
    (register, offset) : rest -> single register offset : slotPairs pair single rest
    [] -> []

storeSlot :: Arm64Register -> Int -> Arm64Statement
storeSlot register offset = arm64Instruction (ArmStr register (Arm64Offset SP (fromIntegral offset)))

literalInto :: NativePlatform -> Type -> Arm64Register -> Literal -> [Arm64Statement]
literalInto platform ty register literal =
  case (ty, literal) of
    (F32, LitFloat value) -> [immediate register (toInteger (castFloatToWord32 (double2Float value)))]
    (F32, LitInt value) -> [immediate register (toInteger (castFloatToWord32 (fromInteger value)))]
    (F64, LitInt value) -> [immediate register (toInteger (castDoubleToWord64 (fromInteger value)))]
    (_, LitFloat value) -> [immediate register (toInteger (castDoubleToWord64 value))]
    (_, LitInt value)
      | typeBits ty < 64 -> [immediate register (canonicalInteger ty value)]
      | otherwise -> [immediate register value]
    (_, LitNull) -> [arm64Instruction (ArmMov register (Arm64RegisterValue XZR))]
    (_, LitSymbol symbol) -> address register (lirSymbol platform symbol)

-- | The bits of an integer constant operand, zero-extended from its type.
constantBits :: Type -> Operand -> Maybe Integer
constantBits ty operand =
  case operand of
    OperandLiteral (LitInt value) | not (isFloatType ty) -> Just (canonicalInteger ty value)
    _ -> Nothing

-- | An add or a sub of the constant bits in the given width, as one
-- instruction. The flag tells to use the opposite operation with the
-- negated constant: @add x, #-7@ is @sub x, #7@.
addSubConstant :: Int -> Integer -> Maybe (Bool, Integer)
addSubConstant width bits
  | addSubImmediate bits = Just (False, bits)
  | addSubImmediate negated = Just (True, negated)
  | otherwise = Nothing
  where
    negated = 2 ^ width - bits

canonicalInteger :: Type -> Integer -> Integer
canonicalInteger ty value
  | typeBits ty >= 64 = value `mod` (2 ^ (64 :: Int))
  | otherwise = value `mod` (2 ^ typeBits ty)

-- | The address of a symbol, through its Global Offset Table entry. A
-- direct page address (@adrp@ and @add@) has no target when the symbol
-- lives in a shared library, and the linker then stops with a fixup
-- error. The linker relaxes the GOT load to a direct page address when
-- the symbol lives in the executable, so a local symbol costs nothing.
address :: Arm64Register -> Text -> [Arm64Statement]
address register label =
  [ arm64Instruction (ArmAdrpGot register label),
    arm64Instruction (ArmLdrGotPageOffset register register label)
  ]

immediate :: (Integral value) => Arm64Register -> value -> Arm64Statement
immediate register value
  | integer >= -65536 && integer <= 65535 = arm64Instruction (ArmMov register (Arm64ImmediateValue integer))
  | otherwise = arm64Instruction (ArmLdrImmediate register integer)
  where
    integer = toInteger value

move :: Arm64Register -> Arm64Register -> [Arm64Statement]
move destination source
  | destination == source = []
  | otherwise = [arm64Instruction (ArmMov destination (Arm64RegisterValue source))]

tshow :: (Show value) => value -> Text
tshow = T.pack . show

data Test
  = TestBit !Bool !Arm64Register !Int
  | TestNonZero !Arm64Register
  | TestZero !Arm64Register
  | TestFlags !Arm64Condition

conditionTest :: Ctx Arm64Register -> Maybe Fused -> Operand -> ([Arm64Statement], Test)
conditionTest ctx fused condition =
  case fused of
    Just (FusedBit op ty value bit) ->
      let (loads, register) = operandIn' ctx 0 ty scratchLeft value
       in (loads, TestBit (op == Ne) register bit)
    Just (Fused op ty left right)
      | op `elem` [Eq, Ne],
        not (isFloatType ty),
        isZero right ->
          let (loads, register) = operandIn' ctx 0 ty scratchLeft left
           in (loads, if op == Eq then TestZero register else TestNonZero register)
      | isFloatType ty ->
          let (leftLoads, leftRegister) = operandIn' ctx 0 ty scratchLeft left
              (rightLoads, rightRegister) = operandIn' ctx 0 ty scratchRight right
           in ( leftLoads
                  <> rightLoads
                  <> [toFloat ty 16 leftRegister, toFloat ty 17 rightRegister, arm64Instruction (ArmFcmp (ty == F64) 16 17)],
                TestFlags (floatCondition op)
              )
      | otherwise ->
          let (loads, register) = operandIn' ctx 0 ty scratchLeft left
              signed = op `elem` [LtS, LeS, GtS, GeS]
              (extendLeft, leftRegister) = if signed then signExtendInto ty scratchLeft register else ([], register)
           in (loads <> extendLeft <> compareWith ctx ty signed leftRegister right, TestFlags (integerCondition op))
    Just (FusedMask op ty value mask) ->
      let (loads, register) = operandIn' ctx 0 ty scratchLeft value
       in (loads <> [arm64Instruction (ArmTst register (Arm64ImmediateValue mask))], TestFlags (integerCondition op))
    -- 'nbCanFuseLoadCompare' is off, so the shared walk makes no such test.
    Just FusedLoadCompare {} -> error "Aihc.Arm64.Lir: a load compare reached the AArch64 backend"
    Nothing ->
      let (loads, register) = operandIn' ctx 0 I1 scratchLeft condition
       in (loads, TestNonZero register)
  where
    isZero operand = operand == OperandLiteral (LitInt 0) || operand == OperandLiteral LitNull

-- | The dispatch of a branch table of @b@ instructions, four bytes each:
-- subtract the value of the first slot, go to the no-match label above the
-- last slot, and branch to the address of the slot. The unsigned compare
-- also sends a value below the first slot to the no-match label.
branchTable :: Ctx Arm64Register -> Type -> Arm64Register -> Integer -> Int -> Name -> Name -> Maybe [Arm64Statement]
branchTable ctx ty register low slots noMatch table
  | low < 0 || low >= 4096 = Nothing
  | otherwise =
      Just
        ( [arm64Instruction (ArmSub scratchLeft register (Arm64ImmediateValue low)) | low /= 0]
            <> compareWith ctx ty False index (OperandLiteral (LitInt (toInteger slots - 1)))
            <> [ arm64Instruction (ArmBCond ArmHi noMatch),
                 arm64Instruction (ArmAdr scratchRight table),
                 arm64Instruction (ArmAddShifted scratchRight scratchRight index 2),
                 arm64Instruction (ArmBr scratchRight)
               ]
        )
  where
    index = if low == 0 then register else scratchLeft

-- | The condition of one branch of a switch test. See 'nbCompareAndBranches'.
switchCondition :: CompareOp -> Arm64Condition
switchCondition op =
  case op of
    LtU -> ArmCc
    GtU -> ArmHi
    _ -> ArmEq

compareWith :: Ctx Arm64Register -> Type -> Bool -> Arm64Register -> Operand -> [Arm64Statement]
compareWith ctx ty signed left right =
  case constantBits ty right >>= compareConstant of
    Just (register, negated, value) ->
      [arm64Instruction ((if negated then ArmCmn else ArmCmp) register (Arm64ImmediateValue value))]
    Nothing ->
      let (loads, register) = operandIn' ctx 0 ty scratchRight right
          (extend, rightRegister) = if signed then signExtendInto ty scratchRight register else ([], register)
       in loads <> extend <> [arm64Instruction (ArmCmp left (Arm64RegisterValue rightRegister))]
  where
    bits = typeBits ty
    -- A signed narrow compare reads the left operand sign-extended, so the
    -- constant is sign-extended too. Otherwise the left operand is
    -- zero-extended, and a 32-bit compare can also use the 32-bit form.
    compareConstant constant
      | signed && bits < 64 && constant >= 2 ^ (bits - 1) = inWidth left 64 (constant - 2 ^ bits + 2 ^ (64 :: Int))
      | otherwise = inWidth left 64 constant <|> (if bits == 32 && not signed then inWidth (wordRegister left) 32 constant else Nothing)
    inWidth register width constant = (\(negated, value) -> (register, negated, value)) <$> addSubConstant width constant

branchUnless, branchWhen :: Test -> Name -> Arm64Statement
branchUnless test label =
  case test of
    TestBit nonzero register bit -> arm64Instruction (ArmTbz (not nonzero) register bit label)
    TestNonZero register -> arm64Instruction (ArmCbz register label)
    TestZero register -> arm64Instruction (ArmCbnz register label)
    TestFlags condition -> arm64Instruction (ArmBCond (inverseCondition condition) label)
branchWhen test label =
  case test of
    TestBit nonzero register bit -> arm64Instruction (ArmTbz nonzero register bit label)
    TestNonZero register -> arm64Instruction (ArmCbnz register label)
    TestZero register -> arm64Instruction (ArmCbz register label)
    TestFlags condition -> arm64Instruction (ArmBCond condition label)

arm64Binary :: Ctx Arm64Register -> BinaryOp -> Type -> Arm64Register -> Arm64Register -> Operand -> M [Arm64Statement]
arm64Binary ctx op ty dst a right =
  case op of
    Add -> pure (addSub ArmAdd ArmSub)
    Sub -> pure (addSub ArmSub ArmAdd)
    Mul ->
      let (loads, b) = rightRegister ty right
       in pure (loads <> arithmeticResult [arm64Instruction (ArmMul (arithmeticRegister dst) (arithmeticRegister a) (arithmeticRegister b))])
    DivS -> do
      zero <- trapLabel "integer division by zero"
      overflow <- trapLabel "integer overflow"
      skip <- freshLabel "div"
      let (loads, b) = rightRegister ty right
          (extendLeft, a') = signExtendInto ty scratchLeft a
          (extendRight, b') = signExtendInto ty scratchRight b
      pure
        ( loads
            <> extendLeft
            <> extendRight
            <> [ arm64Instruction (ArmCbz b' zero),
                 arm64Instruction (ArmCmn b' (Arm64ImmediateValue 1)),
                 arm64Instruction (ArmBCond ArmNe skip),
                 immediate scratchExtra (minimumSigned ty),
                 arm64Instruction (ArmCmp a' (Arm64RegisterValue scratchExtra)),
                 arm64Instruction (ArmBCond ArmEq overflow),
                 Arm64Label skip
               ]
            <> narrow ty dst [arm64Instruction (ArmSdiv dst a' b')]
        )
    DivU -> do
      zero <- trapLabel "integer division by zero"
      let (loads, b) = rightRegister ty right
      pure (loads <> [arm64Instruction (ArmCbz b zero), arm64Instruction (ArmUdiv dst a b)])
    RemS -> do
      zero <- trapLabel "integer division by zero"
      let (loads, b) = rightRegister ty right
          (extendLeft, a') = signExtendInto ty scratchLeft a
          (extendRight, b') = signExtendInto ty scratchRight b
      pure
        ( loads
            <> extendLeft
            <> extendRight
            <> [arm64Instruction (ArmCbz b' zero), arm64Instruction (ArmSdiv scratchExtra a' b')]
            <> narrow ty dst [arm64Instruction (ArmMsub dst scratchExtra b' a')]
        )
    RemU -> do
      zero <- trapLabel "integer division by zero"
      let (loads, b) = rightRegister ty right
      pure (loads <> [arm64Instruction (ArmCbz b zero), arm64Instruction (ArmUdiv scratchExtra a b), arm64Instruction (ArmMsub dst scratchExtra b a)])
    -- AArch64 has no scalar bit deposit or extract, so both are loops over
    -- the set bits of the mask. The operands move to the scratch registers
    -- first, since the destination can be one of them. A deposit walks the
    -- mask from its lowest set bit and takes the source bits from the low
    -- end. An extract walks the mask from its highest set bit, which a
    -- leading-zero count finds, and shifts each source bit into the result
    -- from the low end. A narrow mask keeps the result canonical.
    Pdep -> do
      loop <- freshLabel "pdep"
      done <- freshLabel "pdep_done"
      let (loads, b) = rightRegister ty right
      pure
        ( loads
            <> move scratchLeft a
            <> move scratchRight b
            <> [ immediate dst (0 :: Int),
                 Arm64Label loop,
                 arm64Instruction (ArmCbz scratchRight done),
                 arm64Instruction (ArmSub scratchExtra XZR (Arm64RegisterValue scratchRight)),
                 arm64Instruction (ArmAnd scratchExtra scratchRight (Arm64RegisterValue scratchExtra)),
                 arm64Instruction (ArmEor scratchRight scratchRight (Arm64RegisterValue scratchExtra)),
                 arm64Instruction (ArmTst scratchLeft (Arm64ImmediateValue 1)),
                 arm64Instruction (ArmCsel scratchExtra scratchExtra XZR ArmNe),
                 arm64Instruction (ArmOrr dst dst (Arm64RegisterValue scratchExtra)),
                 arm64Instruction (ArmLsr scratchLeft scratchLeft (Arm64ImmediateShift 1)),
                 arm64Instruction (ArmB loop),
                 Arm64Label done
               ]
        )
    Pext -> do
      loop <- freshLabel "pext"
      done <- freshLabel "pext_done"
      let (loads, b) = rightRegister ty right
      pure
        ( loads
            <> move scratchLeft a
            <> move scratchRight b
            <> [ immediate dst (0 :: Int),
                 Arm64Label loop,
                 arm64Instruction (ArmCbz scratchRight done),
                 arm64Instruction (ArmClz scratchExtra scratchRight),
                 arm64Instruction (ArmLsl scratchRight scratchRight (Arm64RegisterShift scratchExtra)),
                 arm64Instruction (ArmLsl scratchLeft scratchLeft (Arm64RegisterShift scratchExtra)),
                 arm64Instruction (ArmLsl dst dst (Arm64ImmediateShift 1)),
                 arm64Instruction (ArmLsr scratchExtra scratchLeft (Arm64ImmediateShift 63)),
                 arm64Instruction (ArmOrr dst dst (Arm64RegisterValue scratchExtra)),
                 arm64Instruction (ArmLsl scratchRight scratchRight (Arm64ImmediateShift 1)),
                 arm64Instruction (ArmLsl scratchLeft scratchLeft (Arm64ImmediateShift 1)),
                 arm64Instruction (ArmB loop),
                 Arm64Label done
               ]
        )
    And -> pure (logical ArmAnd)
    Or -> pure (logical ArmOrr)
    Xor -> pure (logical ArmEor)
    RotL -> pure (rotateBits True)
    RotR -> pure (rotateBits False)
    Shl ->
      let (loads, count) = shiftOperand
       in pure (loads <> narrow ty dst [arm64Instruction (ArmLsl dst a count)])
    ShrS ->
      let (loads, count) = shiftOperand
          (extendLeft, a') = signExtendInto ty scratchLeft a
       in pure (loads <> extendLeft <> narrow ty dst [arm64Instruction (ArmAsr dst a' count)])
    ShrU ->
      let (loads, count) = shiftOperand
       in pure (loads <> [arm64Instruction (ArmLsr dst a count)])
  where
    rotateBits leftward
      | ty == I1 = move dst a
      | Just 0 <- count = move dst a
      | otherwise = loads <> repeated <> negateCount <> [arm64Instruction (ArmRor (width dst) (width source) rotation)] <> [mask | typeBits ty < 32, mask <- narrowRegister ty dst]
      where
        width = if typeBits ty <= 32 then wordRegister else id
        count = (\value -> (if leftward then negate value else value) `mod` toInteger (typeBits ty)) <$> constantBits ty right
        (loads, rotation, negateCount) = case count of
          Just value -> ([], Arm64ImmediateShift (fromInteger value), [])
          Nothing ->
            let (code, register) = rightRegister ty right
             in if leftward
                  then (code, Arm64RegisterShift (width scratchRight), [arm64Instruction (ArmSub scratchRight XZR (Arm64RegisterValue register))])
                  else (code, Arm64RegisterShift (width register), [])
        -- Repeat narrow bits to fill a 32-bit word before the rotate.
        source = if typeBits ty < 32 then scratchLeft else a
        repeated
          | typeBits ty >= 32 = []
          | otherwise = move scratchLeft a <> concat [[arm64Instruction (ArmLsl scratchExtra scratchLeft (Arm64ImmediateShift bits)), arm64Instruction (ArmOrr scratchLeft scratchLeft (Arm64RegisterValue scratchExtra))] | bits <- if ty == I8 then [8, 16] else [16]]
    rightRegister operandTy = operandIn' ctx 0 operandTy scratchRight
    -- A shift count is taken modulo the width of the type.
    shiftOperand =
      case constantBits ty right of
        Just bits -> ([], Arm64ImmediateShift (fromInteger (bits `mod` toInteger (typeBits ty))))
        Nothing ->
          let (loads, b) = rightRegister ty right
              (mask, b') = shiftCount ty b
           in (loads <> mask, Arm64RegisterShift b')
    -- The result is narrowed, so the constant only counts modulo the width
    -- of the type.
    addSub operation opposite =
      case constantBits ty right >>= addSubConstant (typeBits ty) of
        Just (negated, value) ->
          arithmeticResult [arm64Instruction ((if negated then opposite else operation) (arithmeticRegister dst) (arithmeticRegister a) (Arm64ImmediateValue value))]
        Nothing ->
          let (loads, b) = rightRegister ty right
           in loads <> arithmeticResult [arm64Instruction (operation (arithmeticRegister dst) (arithmeticRegister a) (Arm64RegisterValue (arithmeticRegister b)))]
    arithmeticRegister = if ty == I32 then wordRegister else id
    arithmeticResult body = if ty == I32 then body else narrow ty dst body
    -- A narrow value is zero-extended, and the 32-bit form keeps it so.
    logical operation =
      case constantBits ty right of
        Just bits
          | typeBits ty <= 32,
            Just _ <- logicalImmediate 32 bits ->
              [arm64Instruction (operation (wordRegister dst) (wordRegister a) (Arm64ImmediateValue bits))]
          | Just _ <- logicalImmediate 64 bits ->
              [arm64Instruction (operation dst a (Arm64ImmediateValue bits))]
        _ ->
          let (loads, b) = rightRegister ty right
           in loads <> [arm64Instruction (operation dst a (Arm64RegisterValue b))]
    shiftCount operandTy b
      | typeBits operandTy == 64 = ([], b)
      | otherwise = ([arm64Instruction (ArmAndMask scratchRight b (log2 (toInteger (typeBits operandTy))))], scratchRight)
    narrow operandTy dest body = body <> narrowRegister operandTy dest

bitCount :: UnaryOp -> Type -> Arm64Register -> Arm64Register -> [Arm64Statement]
bitCount op ty dst a =
  let bits = typeBits ty
   in case op of
        Popcount ->
          [ toFloat F64 16 a,
            arm64Instruction (ArmCnt 16 16),
            arm64Instruction (ArmAddv 16 16),
            fromFloat F64 dst 16
          ]
        Clz ->
          arm64Instruction (ArmClz dst a)
            : [arm64Instruction (ArmSub dst dst (Arm64ImmediateValue (toInteger (64 - bits)))) | bits < 64]
        Ctz
          | bits < 64 ->
              [ arm64Instruction (ArmOrr dst a (Arm64ImmediateValue (2 ^ bits))),
                arm64Instruction (ArmRbit dst dst),
                arm64Instruction (ArmClz dst dst)
              ]
          | otherwise -> [arm64Instruction (ArmRbit dst a), arm64Instruction (ArmClz dst dst)]

wide :: WideOp -> Type -> Arm64Register -> Arm64Register -> Arm64Register -> Arm64Register -> [Arm64Statement]
wide op ty low high a b =
  case op of
    MulWideU
      | typeBits ty == 64 -> wordProduct ArmUmulh
      | otherwise ->
          [arm64Instruction (ArmMul scratchExtra a b), arm64Instruction (ArmLsr high scratchExtra (Arm64ImmediateShift (fromIntegral (typeBits ty))))]
            <> narrowRegister ty high
            <> move low scratchExtra
            <> narrowRegister ty low
    MulWideS
      | typeBits ty == 64 -> wordProduct ArmSmulh
      | otherwise ->
          let (extendLeft, a') = signExtendInto ty scratchLeft a
              (extendRight, b') = signExtendInto ty scratchRight b
           in extendLeft
                <> extendRight
                <> [arm64Instruction (ArmMul scratchExtra a' b'), arm64Instruction (ArmAsr high scratchExtra (Arm64ImmediateShift (fromIntegral (typeBits ty))))]
                <> narrowRegister ty high
                <> move low scratchExtra
                <> narrowRegister ty low
    AddCarry
      | typeBits ty == 64 -> [arm64Instruction (ArmAdds low a (Arm64RegisterValue b)), arm64Instruction (ArmCset high ArmCs)]
      | otherwise ->
          [arm64Instruction (ArmAdd low a (Arm64RegisterValue b)), arm64Instruction (ArmLsr high low (Arm64ImmediateShift (fromIntegral (typeBits ty))))]
            <> narrowRegister ty low
    SubBorrow
      | typeBits ty == 64 -> [arm64Instruction (ArmSubs low a (Arm64RegisterValue b)), arm64Instruction (ArmCset high ArmCc)]
      | otherwise ->
          [ arm64Instruction (ArmCmp a (Arm64RegisterValue b)),
            arm64Instruction (ArmCset scratchExtra ArmCc),
            arm64Instruction (ArmSub low a (Arm64RegisterValue b))
          ]
            <> narrowRegister ty low
            <> move high scratchExtra
  where
    -- The high and the low words of a product. Each result can share a
    -- register with an operand. Thus the result that shares no register
    -- with an operand comes first, and the extra scratch register holds
    -- the high word when both results share one.
    wordProduct highProduct
      | high /= a && high /= b = [arm64Instruction (highProduct high a b), arm64Instruction (ArmMul low a b)]
      | low /= a && low /= b = [arm64Instruction (ArmMul low a b), arm64Instruction (highProduct high a b)]
      | otherwise = [arm64Instruction (highProduct scratchExtra a b), arm64Instruction (ArmMul low a b)] <> move high scratchExtra

-- | An addition with a carry, or a subtraction with a borrow, that leaves
-- the carry or the borrow in the flags only.
carryFlags :: WideOp -> Type -> Arm64Register -> Arm64Register -> Arm64Register -> [Arm64Statement]
carryFlags op _ low a b =
  case op of
    SubBorrow -> [arm64Instruction (ArmSubs low a (Arm64RegisterValue b))]
    _ -> [arm64Instruction (ArmAdds low a (Arm64RegisterValue b))]

-- | Add the carry or the borrow that the flags hold. A subtraction clears
-- the carry flag when it borrows.
carryIncrement :: WideOp -> Arm64Register -> Arm64Register -> [Arm64Statement]
carryIncrement op dst value =
  [arm64Instruction (ArmCinc dst value (if op == SubBorrow then ArmCc else ArmCs))]

-- | A load of a register from a base plus an index. The index is not
-- shifted, or it is shifted by the logarithm of the access size.
indexedLoadAccepts :: Type -> Int -> Integer -> Bool
indexedLoadAccepts ty count displacement =
  displacement == 0 && typeBytes ty `elem` [1, 2, 4, 8] && (count == 0 || 2 ^ count == typeBytes ty)

indexedLoad :: Type -> Arm64Register -> Arm64Register -> Arm64Register -> Int -> Integer -> [Arm64Statement]
indexedLoad ty dst base index count _ =
  [arm64Instruction (ArmLdrIndexed (typeBytes ty) dst base index (count /= 0))]

compareResult :: Ctx Arm64Register -> CompareOp -> Type -> Arm64Register -> Operand -> Operand -> [Arm64Statement]
compareResult ctx op ty dst left right
  | isFloatType ty =
      let (loads, a) = operandIn' ctx 0 ty scratchLeft left
          (loads', b) = operandIn' ctx 0 ty scratchRight right
       in loads <> loads' <> [toFloat ty 16 a, toFloat ty 17 b, arm64Instruction (ArmFcmp (ty == F64) 16 17), arm64Instruction (ArmCset dst (floatCondition op))]
  | otherwise =
      let signed = op `elem` [LtS, LeS, GtS, GeS]
          (loads, a) = operandIn' ctx 0 ty scratchLeft left
          (extendLeft, a') = if signed then signExtendInto ty scratchLeft a else ([], a)
       in loads <> extendLeft <> compareWith ctx ty signed a' right <> [arm64Instruction (ArmCset dst (integerCondition op))]

convert :: Ctx Arm64Register -> ConvertOp -> Type -> Type -> Arm64Register -> Arm64Register -> M [Arm64Statement]
convert _ctx op from to dst a =
  case op of
    SExt -> pure (signExtendTo dst from a <> narrowRegister to dst)
    ZExt -> pure (move dst a)
    Trunc -> pure (truncateTo dst to a)
    IToFS ->
      let (extend, a') = signExtendInto from scratchLeft a
       in pure (extend <> [arm64Instruction (ArmScvtf (to == F64) 16 a'), fromFloat to dst 16])
    IToFU -> pure [arm64Instruction (ArmUcvtf (to == F64) 16 a), fromFloat to dst 16]
    FToIS -> floatToInteger True from to dst a
    FToIU -> floatToInteger False from to dst a
    FpExt -> pure [arm64Instruction (ArmFmovToFloat False 16 (wordRegister a)), arm64Instruction (ArmFcvt True 16 16), arm64Instruction (ArmFmovFromFloat True dst 16)]
    FpTrunc -> pure [arm64Instruction (ArmFmovToFloat True 16 a), arm64Instruction (ArmFcvt False 16 16), arm64Instruction (ArmFmovFromFloat False (wordRegister dst) 16)]
    Bitcast -> pure (move dst a)

floatToInteger :: Bool -> Type -> Type -> Arm64Register -> Arm64Register -> M [Arm64Statement]
floatToInteger signed from to dst a = do
  invalid <- trapLabel "invalid float to integer conversion"
  let widen = if from == F64 then [arm64Instruction (ArmFmovToFloat True 16 a)] else [arm64Instruction (ArmFmovToFloat False 16 (wordRegister a)), arm64Instruction (ArmFcvt True 16 16)]
      (lower, excludeLower, upper) = integerConversionBounds signed from to
      lowerCondition = if excludeLower then ArmLe else ArmMi
      convertOp = if signed then ArmFcvtzs True dst 16 else ArmFcvtzu True dst 16
  pure
    ( widen
        <> [ arm64Instruction (ArmFcmp True 16 16),
             arm64Instruction (ArmBCond ArmVs invalid),
             immediate scratchExtra (toInteger (castDoubleToWord64 lower)),
             arm64Instruction (ArmFmovToFloat True 17 scratchExtra),
             arm64Instruction (ArmFcmp True 16 17),
             arm64Instruction (ArmBCond lowerCondition invalid),
             immediate scratchExtra (toInteger (castDoubleToWord64 upper)),
             arm64Instruction (ArmFmovToFloat True 17 scratchExtra),
             arm64Instruction (ArmFcmp True 16 17),
             arm64Instruction (ArmBCond ArmGe invalid),
             arm64Instruction convertOp
           ]
        <> narrowRegister to dst
    )

-- | A fused multiply-add. The three operands go to the float registers
-- 16, 17, and 18 before the destination is written, thus the destination
-- can be the same register as an operand.
arm64FloatMulAdd :: Ctx Arm64Register -> Type -> Arm64Register -> Operand -> Operand -> Operand -> [Arm64Statement]
arm64FloatMulAdd ctx ty dst left right addend =
  let (loads, a) = operandIn' ctx 0 ty scratchLeft left
      (loads', b) = operandIn' ctx 0 ty scratchRight right
      (loads'', c) = operandIn' ctx 0 ty scratchExtra addend
   in loads
        <> loads'
        <> loads''
        <> [ toFloat ty 16 a,
             toFloat ty 17 b,
             toFloat ty 18 c,
             arm64Instruction (ArmFmadd (ty == F64) 16 16 17 18),
             fromFloat ty dst 16
           ]

arm64Select :: Ctx Arm64Register -> Type -> Arm64Register -> Operand -> Operand -> Operand -> [Arm64Statement]
arm64Select ctx ty dst condition left right =
  let (conditionLoads, c) = operandIn' ctx 0 I1 scratchExtra condition
      (loads, a) = operandIn' ctx 0 ty scratchLeft left
      (loads', b) = operandIn' ctx 0 ty scratchRight right
   in conditionLoads <> loads <> loads' <> [arm64Instruction (ArmCmp c (Arm64ImmediateValue 0)), arm64Instruction (ArmCsel dst a b ArmNe)]

arm64Load :: Ctx Arm64Register -> Type -> Operand -> Integer -> Arm64Register -> [Arm64Statement]
arm64Load ctx ty base offset dst =
  let (addressLines, baseRegister) = effectiveAddress ctx base offset ty
   in addressLines <> [loadMemory ty dst baseRegister (memoryOffset offset ty)] <> [mask | ty == I1, mask <- narrowRegister I1 dst]

arm64Store :: Ctx Arm64Register -> Type -> Operand -> Operand -> Integer -> [Arm64Statement]
arm64Store ctx ty value base offset =
  let (loads, a) =
        if value == OperandLiteral LitNull || constantBits ty value == Just 0
          then ([], XZR)
          else operandIn' ctx 0 ty scratchLeft value
      (addressLines, baseRegister) = effectiveAddress ctx base offset ty
   in loads <> addressLines <> [storeMemory ty a baseRegister (memoryOffset offset ty)]

-- | The base register of an atomic access. The atomic instructions take a
-- base register without an offset, so a nonzero offset goes into the right
-- scratch register with the base.
atomicBase :: Ctx Arm64Register -> Operand -> Integer -> ([Arm64Statement], Arm64Register)
atomicBase ctx base offset
  | offset == 0 = (loads, register)
  | otherwise =
      case addSubConstant 64 (offset `mod` 2 ^ (64 :: Int)) of
        Just (negated, value) -> (loads <> [arm64Instruction ((if negated then ArmSub else ArmAdd) scratchRight register (Arm64ImmediateValue value))], scratchRight)
        Nothing -> (loads <> [immediate scratchExtra offset, arm64Instruction (ArmAdd scratchRight register (Arm64RegisterValue scratchExtra))], scratchRight)
  where
    (loads, register) = operandIn' ctx 0 Ptr scratchRight base

-- | The acquire and release flags of an atomic instruction.
acquires, releases :: MemoryOrder -> Bool
acquires order = order `elem` [Acquire, AcqRel, SeqCst]
releases order = order `elem` [Release, AcqRel, SeqCst]

-- | The register name of an access of the given type: the 32-bit name for
-- an access below eight bytes.
accessRegister :: Type -> Arm64Register -> Arm64Register
accessRegister ty register = if typeBytes ty == 8 then register else wordRegister register

-- | @ldar@ gives the acquire and the sequentially consistent loads. A
-- relaxed load is a plain load.
arm64LoadAtomic :: Ctx Arm64Register -> MemoryOrder -> Type -> Operand -> Integer -> Arm64Register -> [Arm64Statement]
arm64LoadAtomic ctx order ty base offset dst
  | order == Relaxed = map atomicStatement (arm64Load ctx ty base offset dst)
  | otherwise =
      let (lines', register) = atomicBase ctx base offset
       in lines' <> [arm64Instruction (ArmLdar (typeBytes ty) (accessRegister ty dst) register)]

-- | @stlr@ gives the release and the sequentially consistent stores. A
-- relaxed store is a plain store.
arm64StoreAtomic :: Ctx Arm64Register -> MemoryOrder -> Type -> Operand -> Operand -> Integer -> [Arm64Statement]
arm64StoreAtomic ctx order ty value base offset
  | order == Relaxed = map atomicStatement (arm64Store ctx ty value base offset)
  | otherwise =
      let (loads, a) = operandIn' ctx 0 ty scratchLeft value
          (lines', register) = atomicBase ctx base offset
       in loads <> lines' <> [arm64Instruction (ArmStlr (typeBytes ty) (accessRegister ty a) register)]

-- | @cas@ reads the expected value from its first register and writes the
-- old value there, so the expected value goes into the left scratch
-- register first. The loop with exclusive accesses writes the old value into
-- a register of its own, because the expected value must stay for the next
-- turn.
arm64CompareSwap :: Ctx Arm64Register -> MemoryOrder -> Type -> Arm64Register -> Operand -> Operand -> Operand -> Integer -> NativeM Arm64LirError [Arm64Statement]
arm64CompareSwap ctx order ty dst expected replacement base offset =
  let (lines', register) = atomicBase ctx base offset
      (loads, new) = operandIn' ctx 0 ty scratchExtra replacement
      swap = case ctxPlatform ctx of
        DarwinPlatform ->
          [arm64Instruction (ArmCas (typeBytes ty) (acquires order) (releases order) (accessRegister ty scratchLeft) (accessRegister ty new) register)]
            <> move dst scratchLeft
        LinuxPlatform ->
          [arm64Instruction (ArmExclusiveCas (typeBytes ty) (acquires order) (releases order) (accessRegister ty scratchLeft) (accessRegister ty new) (accessRegister ty scratchTarget) register (accessRegister ty scratchStatus))]
            <> move dst scratchTarget
   in pure (lines' <> operandTo' ctx ty scratchLeft expected <> loads <> swap)

-- | The old value goes into the extra scratch register, so it never shares
-- a register with the operand.
arm64AtomicRmw :: Ctx Arm64Register -> AtomicOp -> MemoryOrder -> Type -> Arm64Register -> Operand -> Operand -> Integer -> NativeM Arm64LirError [Arm64Statement]
arm64AtomicRmw ctx op order ty dst value base offset =
  let (lines', register) = atomicBase ctx base offset
      (loads, a) = operandIn' ctx 0 ty scratchLeft value
      atomicOp = case op of
        AtomicXchg -> ArmSwp
        AtomicAdd -> ArmLdadd
        AtomicOr -> ArmLdset
      update = case ctxPlatform ctx of
        DarwinPlatform -> ArmAtomic atomicOp (typeBytes ty) (acquires order) (releases order) (accessRegister ty a) (accessRegister ty scratchExtra) register
        LinuxPlatform -> ArmExclusiveAtomic atomicOp (typeBytes ty) (acquires order) (releases order) (accessRegister ty a) (accessRegister ty scratchExtra) register (accessRegister ty scratchTarget) (accessRegister ty scratchStatus)
   in pure
        ( lines'
            <> loads
            <> [arm64Instruction update]
            <> move dst scratchExtra
        )

memoryOffset :: Integer -> Type -> Int64
memoryOffset offset ty
  | fitsOffset offset ty = fromInteger offset
  | otherwise = 0

-- | One memory instruction holds the offset, in the scaled or the unscaled
-- form.
fitsOffset :: Integer -> Type -> Bool
fitsOffset offset ty =
  abs offset < 2 ^ (32 :: Int) && (scaledOffset size (fromInteger offset) || unscaledOffset size (fromInteger offset))
  where
    size = fromIntegral (typeBytes ty)

effectiveAddress :: Ctx Arm64Register -> Operand -> Integer -> Type -> ([Arm64Statement], Arm64Register)
effectiveAddress ctx base offset ty =
  let (loads, register) = operandIn' ctx 0 Ptr scratchRight base
   in if fitsOffset offset ty
        then (loads, register)
        else case addSubConstant 64 (offset `mod` 2 ^ (64 :: Int)) of
          Just (negated, value) -> (loads <> [arm64Instruction ((if negated then ArmSub else ArmAdd) scratchRight register (Arm64ImmediateValue value))], scratchRight)
          Nothing -> (loads <> [immediate scratchExtra offset, arm64Instruction (ArmAdd scratchRight register (Arm64RegisterValue scratchExtra))], scratchRight)

arm64PtrAdd :: Ctx Arm64Register -> Arm64Register -> Operand -> Arm64Register -> [Arm64Statement]
arm64PtrAdd ctx a offset dst =
  case constantBits I64 offset >>= addSubConstant 64 of
    Just (negated, value) -> [arm64Instruction ((if negated then ArmSub else ArmAdd) dst a (Arm64ImmediateValue value))]
    Nothing ->
      let (loads', b) = operandIn' ctx 0 I64 scratchRight offset
       in loads' <> [arm64Instruction (ArmAdd dst a (Arm64RegisterValue b))]

arm64StackAddr :: Arm64Register -> Int -> [Arm64Statement]
arm64StackAddr dst offset
  | addSubImmediate (toInteger offset) = [arm64Instruction (ArmAdd dst SP (Arm64ImmediateValue (fromIntegral offset)))]
  | otherwise = [immediate scratchExtra offset, arm64Instruction (ArmAdd dst SP (Arm64RegisterValue scratchExtra))]

data CArgumentLocation
  = CGeneral Arm64Register
  | CFloat Int
  | CStack Int

-- | The place of each scalar argument of a C call, and the bytes of the stack
-- arguments. Darwin packs the stack arguments at their natural size and
-- alignment. Linux gives each one a slot of eight bytes, and the bytes of the
-- slot after the value have no meaning.
-- Integer and float arguments use independent register counters.
cArgumentLayout :: NativePlatform -> [Type] -> ([(Int, Type, CArgumentLocation)], Int)
cArgumentLayout platform = go 0 0 0 0
  where
    go _ _ _ offset [] = ([], roundUp 16 offset)
    go index general floating offset (ty : rest)
      | isFloatType ty && floating < 8 =
          next (CFloat floating) general (floating + 1) offset
      | not (isFloatType ty) && general < length argumentRegisters =
          next (CGeneral (argumentRegisters !! general)) (general + 1) floating offset
      | otherwise =
          let size = case platform of
                DarwinPlatform -> typeBytes ty
                LinuxPlatform -> 8
              start = roundUp size offset
           in next (CStack start) general floating (start + size)
      where
        next location general' floating' offset' =
          let (locations, bytes) = go (index + 1) general' floating' offset' rest
           in ((index, ty, location) : locations, bytes)
    roundUp alignment bytes = ((bytes + alignment - 1) `div` alignment) * alignment

-- | Access one scalar stack argument, including offsets outside the instruction range.
cStackMemory :: (Type -> Arm64Register -> Arm64Register -> Int64 -> Arm64Statement) -> Type -> Arm64Register -> Int -> [Arm64Statement]
cStackMemory operation ty register offset
  | fitsOffset (toInteger offset) ty = [operation ty register SP (fromIntegral offset)]
  | otherwise = arm64StackAddr scratchRight offset <> [operation ty register scratchRight 0]

cArgumentMoves :: Ctx Arm64Register -> Int -> Int -> [Type] -> [Operand] -> [Arm64Statement]
cArgumentMoves ctx displacement stackBase parameterTypes arguments =
  concat
    [ loads <> cStackMemory storeMemory ty register (stackBase + offset)
    | (index, ty, CStack offset) <- locations,
      let (loads, register) = operandIn' ctx displacement ty scratchLeft (arguments !! index)
    ]
    <> concat
      [ loads <> [arm64Instruction (ArmFmovToFloat (ty == F64) slot register)]
      | (index, ty, CFloat slot) <- locations,
        let (loads, register) = operandIn' ctx displacement ty scratchLeft (arguments !! index)
      ]
    <> parallelMove' ctx
      [ (LocRegister register, Native.displaceSource displacement (source ty (arguments !! index)))
      | (index, ty, CGeneral register) <- locations
      ]
  where
    (locations, _) = cArgumentLayout (ctxPlatform ctx) (take (length arguments) (parameterTypes <> repeat I64))
    source ty operand = case operand of
      OperandVar var -> SourceLocation (home ctx var)
      OperandLiteral literal -> SourceLiteral ty literal

cParameterMoves :: Ctx Arm64Register -> [Arm64Statement]
cParameterMoves ctx =
  concat [canonicalizeRegister ty register | (_, ty, CGeneral register) <- locations]
    <> parallelMove' ctx
      [ (home ctx (names !! index), SourceLocation (LocRegister register))
      | (index, _, CGeneral register) <- locations
      ]
    <> concat
      [ [arm64Instruction (ArmFmovFromFloat (ty == F64) scratchLeft slot)]
          <> canonicalizeRegister ty scratchLeft
          <> save index
      | (index, ty, CFloat slot) <- locations
      ]
    <> concat
      [ cStackMemory loadMemory ty scratchLeft (frameBytes' (ctxLayout ctx) + offset)
          <> canonicalizeRegister ty scratchLeft
          <> save index
      | (index, ty, CStack offset) <- locations
      ]
  where
    parameters = functionParameters (ctxFunction ctx)
    names = map fst parameters
    (locations, _) = cArgumentLayout (ctxPlatform ctx) (map snd parameters)
    save index = parallelMove' ctx [(home ctx (names !! index), SourceLocation (LocRegister scratchLeft))]

-- | Reuse the caller argument area only when it is large enough.
cTailNeedsCall :: NativePlatform -> Function -> [Type] -> Bool
cTailNeedsCall platform function parameterTypes =
  snd (cArgumentLayout platform parameterTypes) > available
  where
    available = case functionConvention function of
      CConvention -> snd (cArgumentLayout platform (map snd (functionParameters function)))
      AihcConvention -> 0

cTailCallFrame :: NativePlatform -> Map Symbol Signature -> Function -> Bool
cTailCallFrame platform signatures function = any needsFrame (functionBlocks function)
  where
    needsFrame block = case blockTerminator block of
      TailCall symbol _ -> maybe False cFrame (Map.lookup symbol signatures)
      TailCallIndirect _ _ signature -> cFrame signature
      _ -> False
    cFrame signature = signatureConvention signature == CConvention && cTailNeedsCall platform function (signatureParameters signature)

arm64Call :: Ctx Arm64Register -> Either Symbol Signature -> [Operand] -> [Var] -> M [Arm64Statement]
arm64Call ctx callee arguments results =
  let (convention, resultTypes, parameterTypes) = Native.calleeSignature ctx callee
      branch = case callee of
        Left symbol -> [arm64Instruction (ArmBl (lirSymbol (ctxPlatform ctx) symbol))]
        Right _ -> [arm64Instruction (ArmBlr scratchTarget)]
   in pure (arm64CallWith ctx convention resultTypes parameterTypes branch arguments results)

arm64CallWith :: Ctx Arm64Register -> CallingConvention -> [Type] -> [Type] -> [Arm64Statement] -> [Operand] -> [Var] -> [Arm64Statement]
arm64CallWith ctx convention resultTypes parameterTypes branch arguments results =
  let outgoing = case convention of
        CConvention -> snd (cArgumentLayout (ctxPlatform ctx) (take (length arguments) (parameterTypes <> repeat I64)))
        AihcConvention -> overflowBytes' (length arguments)
      types = parameterTypes <> repeat I64
      resultMoves =
        concat [floatResult ty register <> canonicalResult ty register | (ty, register) <- zip resultTypes argumentRegisters]
          <> parallelMove' ctx [(home ctx var, SourceLocation (LocRegister register)) | (var, register) <- zip results argumentRegisters]
      argumentMoves = case convention of
        AihcConvention ->
          concat
            [ loads <> [storeSlot register (8 * position)]
            | (position, (ty, argument)) <- zip [0 :: Int ..] (drop (length aihcArgumentRegisters) (zip types arguments)),
              let (loads, register) = operandIn' ctx outgoing ty scratchLeft argument
            ]
            <> parallelMove' ctx
              [ (LocRegister register, Native.displaceSource outgoing (operandSource ctx ty argument))
              | (register, (ty, argument)) <- zip aihcArgumentRegisters (zip types arguments)
              ]
        CConvention -> cArgumentMoves ctx outgoing 0 parameterTypes arguments
      cleanup = case convention of
        CConvention -> adjustStack ArmAdd outgoing
        AihcConvention -> []
   in adjustStack ArmSub outgoing <> argumentMoves <> branch <> cleanup <> resultMoves
  where
    floatResult ty register =
      case convention of
        CConvention | isFloatType ty -> [arm64Instruction (ArmFmovFromFloat (ty == F64) register 0)]
        _ -> []
    canonicalResult ty register =
      case convention of
        CConvention -> canonicalizeRegister ty register
        AihcConvention -> []

arm64CallIndirect :: Ctx Arm64Register -> Operand -> [Operand] -> Signature -> [Var] -> M [Arm64Statement]
arm64CallIndirect ctx target arguments signature results = do
  stub <- trapLabel "indirect call to a non-function"
  body <- arm64Call ctx (Right signature) arguments results
  let (loads, register) = operandIn' ctx 0 Code scratchTarget target
  pure (loads <> move scratchTarget register <> [arm64Instruction (ArmCbz scratchTarget stub)] <> body)

arm64TailCall :: Ctx Arm64Register -> Either Text Operand -> CallingConvention -> [Type] -> [Operand] -> M [Arm64Statement]
arm64TailCall ctx callee convention parameterTypes arguments =
  case convention of
    AihcConvention -> aihcTailCall
    CConvention -> do
      targetLoad <- case callee of
        Left _ -> pure []
        Right operand -> do
          stub <- trapLabel "indirect call to a non-function"
          let (loads, register) = operandIn' ctx 0 Code scratchTarget operand
          pure (loads <> move scratchTarget register <> [arm64Instruction (ArmCbz scratchTarget stub)])
      let branch = case callee of
            Left label -> arm64Instruction (ArmB (SymbolName label))
            Right _ -> arm64Instruction (ArmBr scratchTarget)
          call = case callee of
            Left label -> arm64Instruction (ArmBl label)
            Right _ -> arm64Instruction (ArmBlr scratchTarget)
          function = ctxFunction ctx
          resultTypes = functionResults function
      pure $
        if cTailNeedsCall (ctxPlatform ctx) function parameterTypes
          then
            targetLoad
              <> arm64CallWith ctx CConvention resultTypes parameterTypes [call] arguments []
              <> nbCReturnFloat (arm64Backend (ctxPlatform ctx)) (functionConvention function) resultTypes
              <> leaveFrame ctx 0
              <> adjustStack ArmAdd (ctxIncomingOverflow ctx)
              <> [arm64Instruction ArmRet]
          else
            targetLoad
              <> cArgumentMoves ctx 0 (frameBytes' layout) parameterTypes arguments
              <> leaveFrame ctx 0
              <> [branch]
  where
    layout = ctxLayout ctx
    aihcTailCall = do
      let outgoing = overflowBytes' (length arguments)
          incoming = ctxIncomingOverflow ctx
          types = parameterTypes <> repeat I64
          overflow = drop (length aihcArgumentRegisters) (zip types arguments)
          registerMoves displacement =
            parallelMove' ctx
              [ (LocRegister register, Native.displaceSource displacement (operandSource ctx ty argument))
              | (register, (ty, argument)) <- zip aihcArgumentRegisters (zip types arguments)
              ]
          overflowStores displacement base =
            concat
              [ loads <> [storeSlot register (base + 8 * position)]
              | (position, (ty, argument)) <- zip [0 :: Int ..] overflow,
                let (loads, register) = operandIn' ctx displacement ty scratchLeft argument
              ]
          -- The register that holds the target already, when the tail call
          -- can branch through it. The argument moves and the frame exit
          -- must not write that register. Then the copy to the scratch
          -- target register is not necessary.
          directTarget = case callee of
            Right operand
              | ([], register) <- operandIn' ctx 0 Code scratchTarget operand,
                register `notElem` take (length arguments) aihcArgumentRegisters,
                register `notElem` map fst (layoutSaved layout),
                register `notElem` [X29, X30] ->
                  Just register
            _ -> Nothing
          targetRegister = fromMaybe scratchTarget directTarget
          branch = case callee of
            Left label -> arm64Instruction (ArmB (SymbolName label))
            Right _ -> arm64Instruction (ArmBr targetRegister)
      stub <-
        case callee of
          Right (OperandVar var) | Set.member var (ctxNonNullCode ctx) -> pure Nothing
          Left _ -> pure Nothing
          Right _ -> Just <$> trapLabel "indirect call to a non-function"
      let targetLoad displacement =
            case callee of
              Right _
                | Just register <- directTarget ->
                    [arm64Instruction (ArmCbz register label) | Just label <- [stub]]
              Right operand ->
                let (loads, register) = operandIn' ctx displacement Code scratchTarget operand
                 in loads <> move scratchTarget register <> [arm64Instruction (ArmCbz scratchTarget label) | Just label <- [stub]]
              Left _ -> []
      pure $
        if outgoing <= incoming
          then
            overflowStores 0 (frameBytes' layout + incoming - outgoing)
              <> targetLoad 0
              <> registerMoves 0
              <> leaveFrame ctx 0
              <> adjustStack ArmAdd (incoming - outgoing)
              <> [branch]
          else
            if not (layoutFramed layout)
              then
                adjustStack ArmSub (outgoing - incoming)
                  <> overflowStores 0 0
                  <> targetLoad 0
                  <> registerMoves 0
                  <> [branch]
              else
                adjustStack ArmSub outgoing
                  <> overflowStores outgoing 0
                  <> targetLoad outgoing
                  <> registerMoves outgoing
                  <> restoreRegisters ctx outgoing
                  <> [ arm64Instruction (ArmMov scratchExtra (Arm64RegisterValue X29)),
                       arm64Instruction (ArmLdp X29 X30 (Arm64Offset scratchExtra 0))
                     ]
                  <> destination (16 + incoming - outgoing)
                  <> concat
                    [ [ loadSlot scratchRight (8 * position),
                        arm64Instruction (ArmStr scratchRight (Arm64Offset scratchLeft (fromIntegral (8 * position))))
                      ]
                    | position <- reverse [0 .. length overflow - 1]
                    ]
                  <> [arm64Instruction (ArmMov SP (Arm64RegisterValue scratchLeft)), branch]
    destination delta
      | delta >= 0 = [arm64Instruction (ArmAdd scratchLeft scratchExtra (Arm64ImmediateValue (fromIntegral delta)))]
      | otherwise = [arm64Instruction (ArmSub scratchLeft scratchExtra (Arm64ImmediateValue (fromIntegral (negate delta))))]

minimumSigned :: Type -> Integer
minimumSigned ty = negate (2 ^ (typeBits ty - 1))

narrowRegister :: Type -> Arm64Register -> [Arm64Statement]
narrowRegister ty register
  | typeBits ty >= 64 = []
  | otherwise = [arm64Instruction (ArmAndMask register register (typeBits ty))]

signExtendTo :: Arm64Register -> Type -> Arm64Register -> [Arm64Statement]
signExtendTo destination ty source =
  case ty of
    I1 -> [arm64Instruction (ArmSub destination XZR (Arm64RegisterValue source))]
    I8 -> [arm64Instruction (ArmSxtb destination source)]
    I16 -> [arm64Instruction (ArmSxth destination source)]
    I32 -> [arm64Instruction (ArmSxtw destination source)]
    _ -> move destination source

signExtendInto :: Type -> Arm64Register -> Arm64Register -> ([Arm64Statement], Arm64Register)
signExtendInto ty scratch source
  | typeBits ty >= 64 = ([], source)
  | otherwise = (signExtendTo scratch ty source, scratch)

truncateTo :: Arm64Register -> Type -> Arm64Register -> [Arm64Statement]
truncateTo destination ty source
  | typeBits ty >= 64 = move destination source
  | otherwise = [arm64Instruction (ArmAndMask destination source (typeBits ty))]

toFloat :: Type -> Int -> Arm64Register -> Arm64Statement
toFloat ty float general = arm64Instruction (ArmFmovToFloat (ty == F64) float (if ty == F64 then general else wordRegister general))

fromFloat :: Type -> Arm64Register -> Int -> Arm64Statement
fromFloat ty general float = arm64Instruction (ArmFmovFromFloat (ty == F64) (if ty == F64 then general else wordRegister general) float)

wordRegister :: Arm64Register -> Arm64Register
wordRegister XZR = WZR
wordRegister register = toEnum (fromEnum register - fromEnum X0 + fromEnum W0)

floatOp :: FloatBinaryOp -> Arm64FloatOp
floatOp op =
  case op of
    FAdd -> ArmFAdd
    FSub -> ArmFSub
    FMul -> ArmFMul
    FDiv -> ArmFDiv

floatUnaryOp :: FloatUnaryOp -> Arm64FloatOp
floatUnaryOp op =
  case op of
    FNeg -> ArmFNeg
    FAbs -> ArmFAbs
    FSqrt -> ArmFSqrt

integerCondition :: CompareOp -> Arm64Condition
integerCondition op =
  case op of
    Eq -> ArmEq
    Ne -> ArmNe
    LtS -> ArmLt
    LtU -> ArmCc
    LeS -> ArmLe
    LeU -> ArmLs
    GtS -> ArmGt
    GtU -> ArmHi
    GeS -> ArmGe
    GeU -> ArmCs
    FLt -> ArmMi
    FLe -> ArmLs
    FGt -> ArmGt
    FGe -> ArmGe

inverseCondition :: Arm64Condition -> Arm64Condition
inverseCondition condition =
  case condition of
    ArmEq -> ArmNe
    ArmNe -> ArmEq
    ArmCs -> ArmCc
    ArmCc -> ArmCs
    ArmMi -> ArmPl
    ArmPl -> ArmMi
    ArmVs -> ArmVc
    ArmVc -> ArmVs
    ArmHi -> ArmLs
    ArmLs -> ArmHi
    ArmGe -> ArmLt
    ArmLt -> ArmGe
    ArmGt -> ArmLe
    ArmLe -> ArmGt

floatCondition :: CompareOp -> Arm64Condition
floatCondition op =
  case op of
    Eq -> ArmEq
    Ne -> ArmNe
    FLt -> ArmMi
    FLe -> ArmLs
    FGt -> ArmGt
    FGe -> ArmGe
    _ -> ArmEq

loadMemory :: Type -> Arm64Register -> Arm64Register -> Int64 -> Arm64Statement
loadMemory ty value base offset =
  case typeBytes ty of
    1 -> arm64Instruction (ArmLdrb (wordRegister value) base offset)
    2 -> arm64Instruction (ArmLdrh (wordRegister value) base offset)
    4 -> arm64Instruction (ArmLdr (wordRegister value) (Arm64Offset base offset))
    _ -> arm64Instruction (ArmLdr value (Arm64Offset base offset))

storeMemory :: Type -> Arm64Register -> Arm64Register -> Int64 -> Arm64Statement
storeMemory ty value base offset =
  case typeBytes ty of
    1 -> arm64Instruction (ArmStrb (wordRegister value) base offset)
    2 -> arm64Instruction (ArmStrh (wordRegister value) base offset)
    4 -> arm64Instruction (ArmStr (wordRegister value) (Arm64Offset base offset))
    _ -> arm64Instruction (ArmStr value (Arm64Offset base offset))

rotatedBinary :: BinaryOp -> Type -> Arm64Register -> Arm64Register -> Arm64Register -> Int -> [Arm64Statement]
rotatedBinary operation ty destination left right count =
  [arm64Instruction (instruction (width destination) (width left) (width right) count)]
  where
    width = if ty == I32 then wordRegister else id
    instruction = case operation of
      And -> ArmAndRotate
      Or -> ArmOrrRotate
      Xor -> ArmEorRotate
      _ -> error "A non-logical operation reached rotated operand selection."
