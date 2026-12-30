-- | Assemble the compiler ARM64 vocabulary without an external assembler.
module Aihc.Arm64.Assemble
  ( Arm64Statement (..),
    Arm64Instruction (..),
    Arm64Register (..),
    Arm64Address (..),
    Arm64Value (..),
    Arm64Shift (..),
    Arm64Condition (..),
    Arm64FloatOp (..),
    Arm64AtomicOp (..),
    assembleMachO,
    assembleElf,
    applyElfStatement,
    addSubImmediate,
    logicalImmediate,
    scaledOffset,
    unscaledOffset,
    applyStatement,
    alignmentFill,
    arm64Align,
    arm64Bytes,
    arm64Global,
    arm64Instruction,
    arm64Label,
    arm64Quad,
    arm64QuadSymbol,
    arm64Word,
    arm64QuadSymbolAddend,
    arm64Distance,
    arm64Section,
    -- | Re-exported so that a caller can name the section of a statement
    -- and a label.
    SectionRole (..),
    Name (..),
    nameText,
  )
where

import Aihc.Native.Elf (writeArm64Elf)
import Aihc.Native.MachO (writeArm64MachO)
import Aihc.Native.Object
import Control.Monad.ST (ST)
import Data.Bits (complement, countTrailingZeros, popCount, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int64)
import Data.Text (Text)
import Data.Word (Word32, Word64)

data Arm64Statement
  = Arm64Section !SectionRole
  | Arm64Align !Int
  | Arm64Global !Text
  | Arm64Label !Name
  | -- | A label that is the given number of bytes after this position.
    Arm64LabelAfter !Int !Name
  | -- | A symbol that the code before it runs into. See 'InnerLabel'.
    Arm64InnerLabel !Text
  | Arm64Quad !Word64
  | -- | A little-endian value of the given byte width.
    Arm64Word !Int !Word64
  | Arm64QuadSymbol !Text
  | -- | The address of a symbol plus a constant addend.
    Arm64QuadSymbolAddend !Text !Int64
  | -- | The 32-bit distance from the second symbol to the first one. The
    -- second symbol must be the label just after the word, because an ELF
    -- object can only give the distance from the word.
    Arm64Distance !Text !Text
  | Arm64Bytes !ByteString
  | -- | An atomic access cannot join another memory access.
    Arm64AtomicCode !Arm64Instruction
  | Arm64Code !Arm64Instruction
  deriving (Eq, Show)

data Arm64Register
  = X0
  | X1
  | X2
  | X3
  | X4
  | X5
  | X6
  | X7
  | X8
  | X9
  | X10
  | X11
  | X12
  | X13
  | X14
  | X15
  | X16
  | X17
  | X18
  | X19
  | X20
  | X21
  | X22
  | X23
  | X24
  | X25
  | X26
  | X27
  | X28
  | X29
  | X30
  | W0
  | W1
  | W2
  | W3
  | W4
  | W5
  | W6
  | W7
  | W8
  | W9
  | W10
  | W11
  | W12
  | W13
  | W14
  | W15
  | W16
  | W17
  | W18
  | W19
  | W20
  | W21
  | W22
  | W23
  | W24
  | W25
  | W26
  | W27
  | W28
  | W29
  | W30
  | SP
  | XZR
  | WZR
  deriving (Bounded, Enum, Eq, Ord, Show)

data Arm64Address
  = Arm64Offset !Arm64Register !Int64
  | Arm64PreIndex !Arm64Register !Int64
  | Arm64PostIndex !Arm64Register !Int64
  deriving (Eq, Show)

data Arm64Value
  = Arm64RegisterValue !Arm64Register
  | Arm64ImmediateValue !Integer
  deriving (Eq, Show)

data Arm64Shift
  = Arm64RegisterShift !Arm64Register
  | Arm64ImmediateShift !Word32
  deriving (Eq, Show)

data Arm64Condition
  = ArmEq
  | ArmNe
  | ArmCs
  | ArmCc
  | ArmMi
  | ArmPl
  | ArmVs
  | ArmVc
  | ArmHi
  | ArmLs
  | ArmGe
  | ArmLt
  | ArmGt
  | ArmLe
  deriving (Eq, Ord, Show)

-- | Scalar floating-point operations. The 'Bool' of each float instruction
-- selects double precision; single precision otherwise. Float registers are
-- numbered @d0@ to @d31@.
data Arm64FloatOp
  = ArmFAdd
  | ArmFSub
  | ArmFMul
  | ArmFDiv
  | ArmFNeg
  | ArmFAbs
  | ArmFSqrt
  deriving (Eq, Show)

data Arm64Instruction
  = ArmRet
  | ArmBrk !Word32
  | ArmBr !Arm64Register
  | ArmB !Name
  | ArmBl !Text
  | ArmBCond !Arm64Condition !Name
  | ArmTbz !Bool !Arm64Register !Int !Name
  | ArmCbz !Arm64Register !Name
  | ArmCbnz !Arm64Register !Name
  | ArmAdr !Arm64Register !Name
  | ArmAdrp !Arm64Register !Text
  | -- | @adrp xd, sym\@GOTPAGE@: the page of the Global Offset Table entry
    -- of a symbol.
    ArmAdrpGot !Arm64Register !Text
  | ArmMov !Arm64Register !Arm64Value
  | ArmLdr !Arm64Register !Arm64Address
  | ArmLdrImmediate !Arm64Register !Integer
  | ArmStr !Arm64Register !Arm64Address
  | ArmLdp !Arm64Register !Arm64Register !Arm64Address
  | ArmStp !Arm64Register !Arm64Register !Arm64Address
  | ArmAdd !Arm64Register !Arm64Register !Arm64Value
  | ArmAddPageOffset !Arm64Register !Arm64Register !Text
  | -- | @ldr xd, [xn, sym\@GOTPAGEOFF]@: the address of a symbol from its
    -- Global Offset Table entry.
    ArmLdrGotPageOffset !Arm64Register !Arm64Register !Text
  | ArmAdds !Arm64Register !Arm64Register !Arm64Value
  | ArmSub !Arm64Register !Arm64Register !Arm64Value
  | ArmSubs !Arm64Register !Arm64Register !Arm64Value
  | ArmCmp !Arm64Register !Arm64Value
  | -- | @cmn xn, #imm@: compare with the negation of the operand.
    ArmCmn !Arm64Register !Arm64Value
  | -- | The logical instructions. An immediate operand must be a logical
    -- immediate of the register width (see 'logicalImmediate').
    ArmAnd !Arm64Register !Arm64Register !Arm64Value
  | ArmOrr !Arm64Register !Arm64Register !Arm64Value
  | ArmEor !Arm64Register !Arm64Register !Arm64Value
  | -- | @tst xn, op@: set the flags from the bitwise and of the operands.
    ArmTst !Arm64Register !Arm64Value
  | ArmMvn !Arm64Register !Arm64Register
  | ArmMul !Arm64Register !Arm64Register !Arm64Register
  | ArmUmulh !Arm64Register !Arm64Register !Arm64Register
  | ArmUdiv !Arm64Register !Arm64Register !Arm64Register
  | ArmMadd !Arm64Register !Arm64Register !Arm64Register !Arm64Register
  | ArmMsub !Arm64Register !Arm64Register !Arm64Register !Arm64Register
  | ArmLsl !Arm64Register !Arm64Register !Arm64Shift
  | ArmLsr !Arm64Register !Arm64Register !Arm64Shift
  | ArmRor !Arm64Register !Arm64Register !Arm64Shift
  | -- | @add xd, xn, xm, lsl #k@ for @k@ from 0 to 63.
    ArmAddShifted !Arm64Register !Arm64Register !Arm64Register !Int
  | -- | @ldr rt, [xn, xm]@ or @ldr rt, [xn, xm, lsl #s]@ for an access of
    -- the given number of bytes. The flag selects the shift, which is the
    -- base two logarithm of the access size. An access below eight bytes
    -- zero-extends the value.
    ArmLdrIndexed !Int !Arm64Register !Arm64Register !Arm64Register !Bool
  | -- | @cinc xd, xn, cond@: the operand plus one when the condition holds.
    ArmCinc !Arm64Register !Arm64Register !Arm64Condition
  | ArmAndRotate !Arm64Register !Arm64Register !Arm64Register !Int
  | ArmOrrRotate !Arm64Register !Arm64Register !Arm64Register !Int
  | ArmEorRotate !Arm64Register !Arm64Register !Arm64Register !Int
  | ArmCset !Arm64Register !Arm64Condition
  | ArmCsinv !Arm64Register !Arm64Register !Arm64Register !Arm64Condition
  | ArmSxtw !Arm64Register !Arm64Register
  | ArmBlr !Arm64Register
  | ArmSdiv !Arm64Register !Arm64Register !Arm64Register
  | ArmSmulh !Arm64Register !Arm64Register !Arm64Register
  | ArmAsr !Arm64Register !Arm64Register !Arm64Shift
  | -- | @and xd, xn, #(2^k - 1)@ for @k@ from 1 to 63.
    ArmAndMask !Arm64Register !Arm64Register !Int
  | ArmCsel !Arm64Register !Arm64Register !Arm64Register !Arm64Condition
  | -- | Byte and halfword loads and stores with an offset.
    ArmLdrb !Arm64Register !Arm64Register !Int64
  | ArmLdrh !Arm64Register !Arm64Register !Int64
  | ArmStrb !Arm64Register !Arm64Register !Int64
  | ArmStrh !Arm64Register !Arm64Register !Int64
  | ArmSxtb !Arm64Register !Arm64Register
  | ArmSxth !Arm64Register !Arm64Register
  | -- | @clz xd, xn@ and @rbit xd, xn@: the leading-zero count and the bit
    -- reversal, both of the base architecture.
    ArmClz !Arm64Register !Arm64Register
  | ArmRbit !Arm64Register !Arm64Register
  | -- | @cnt vd.8b, vn.8b@: the population count of every byte of a vector.
    -- AArch64 has no population count of a general register, so a word count
    -- goes through the vector unit, which the base architecture requires.
    ArmCnt !Int !Int
  | -- | @addv bd, vn.8b@: the sum of the bytes of a vector.
    ArmAddv !Int !Int
  | -- | @fmov dN, xn@ or @fmov sN, wn@.
    ArmFmovToFloat !Bool !Int !Arm64Register
  | -- | @fmov xd, dN@ or @fmov wd, sN@.
    ArmFmovFromFloat !Bool !Arm64Register !Int
  | -- | A binary float operation @op dd, dn, dm@. Unary operations ignore
    -- the last register.
    ArmFloat !Arm64FloatOp !Bool !Int !Int !Int
  | -- | @fmadd dd, dn, dm, da@: @dn * dm + da@ with one rounding.
    ArmFmadd !Bool !Int !Int !Int !Int
  | ArmFcmp !Bool !Int !Int
  | -- | @fcvt dd, sn@ when the flag is set, otherwise @fcvt sd, dn@.
    ArmFcvt !Bool !Int !Int
  | -- | Signed and unsigned integer to float, from a 64-bit register.
    ArmScvtf !Bool !Int !Arm64Register
  | ArmUcvtf !Bool !Int !Arm64Register
  | -- | Float to signed and unsigned 64-bit integer, rounding toward zero.
    ArmFcvtzs !Bool !Arm64Register !Int
  | ArmFcvtzu !Bool !Arm64Register !Int
  | -- | An LSE atomic operation: the access size in bytes, the acquire and
    -- release flags, the operand register, the result register, and the
    -- base register. The result receives the old value.
    ArmAtomic !Arm64AtomicOp !Int !Bool !Bool !Arm64Register !Arm64Register !Arm64Register
  | -- | @cas@: the access size in bytes, the acquire and release flags, the
    -- register with the expected value, which receives the old value, the
    -- register with the replacement, and the base register.
    ArmCas !Int !Bool !Bool !Arm64Register !Arm64Register !Arm64Register
  | -- | An atomic operation as a loop with an exclusive load and an
    -- exclusive store: the access size in bytes, the acquire and release
    -- flags, the operand register, the result register, and the base register.
    -- The last two registers are scratch: one for the new value, and one for
    -- the status of the store. All registers must be different. The loop is one
    -- statement, so no memory access can go between its instructions.
    ArmExclusiveAtomic !Arm64AtomicOp !Int !Bool !Bool !Arm64Register !Arm64Register !Arm64Register !Arm64Register !Arm64Register
  | -- | A compare and swap as such a loop: the access size in bytes, the
    -- acquire and release flags, the expected value, the replacement, the
    -- register that receives the old value, the base register, and a scratch
    -- register. The loop does not change the flags.
    ArmExclusiveCas !Int !Bool !Bool !Arm64Register !Arm64Register !Arm64Register !Arm64Register !Arm64Register
  | -- | @ldar@ and @stlr@: the access size in bytes, the value register, and
    -- the base register.
    ArmLdar !Int !Arm64Register !Arm64Register
  | ArmStlr !Int !Arm64Register !Arm64Register
  | -- | @dmb ishld@ when the flag is set, otherwise @dmb ish@.
    ArmDmb !Bool
  deriving (Eq, Show)

-- | The atomic operations that give the old value. An 'ArmAtomic' uses the
-- LSE instructions @swp@, @ldadd@, and @ldset@. They need ARMv8.1, which every
-- Apple ARM64 processor has. An 'ArmExclusiveAtomic' does the same with the
-- ARMv8.0 instructions.
data Arm64AtomicOp = ArmSwp | ArmLdadd | ArmLdset
  deriving (Eq, Show)

assembleMachO :: [Arm64Statement] -> Either ObjectError BL.ByteString
assembleMachO statements = assembleObject id writeArm64MachO (`applyStatements` statements)

assembleElf :: [Arm64Statement] -> Either ObjectError BL.ByteString
assembleElf statements = assembleObject id writeArm64Elf (\object -> applyAll (applyElfStatement object) statements)

-- | Apply a list of statements to an object.
applyStatements :: Object s -> [Arm64Statement] -> ST s (Either ObjectError ())
applyStatements object = applyAll (applyStatement object)

-- | A Mach-O executable writes the addresses in @__DATA,__const@ with
-- chained fixups, so the target has no separate relocated read-only section.
arm64Section :: SectionRole -> Arm64Statement
arm64Section role =
  case role of
    RelocatedReadOnlySection -> Arm64Section ReadOnlySection
    _ -> Arm64Section role

arm64Align :: Int -> Arm64Statement
arm64Align = Arm64Align

arm64Global :: Text -> Arm64Statement
arm64Global = Arm64Global

-- | A label that names a symbol.
arm64Label :: Text -> Arm64Statement
arm64Label = Arm64Label . SymbolName

arm64Quad :: Word64 -> Arm64Statement
arm64Quad = Arm64Quad

arm64Word :: Int -> Word64 -> Arm64Statement
arm64Word = Arm64Word

arm64QuadSymbol :: Text -> Arm64Statement
arm64QuadSymbol = Arm64QuadSymbol

arm64QuadSymbolAddend :: Text -> Int64 -> Arm64Statement
arm64QuadSymbolAddend = Arm64QuadSymbolAddend

arm64Distance :: Text -> Text -> Arm64Statement
arm64Distance = Arm64Distance

arm64Bytes :: ByteString -> Arm64Statement
arm64Bytes = Arm64Bytes

arm64Instruction :: Arm64Instruction -> Arm64Statement
arm64Instruction = Arm64Code

-- | Encode one statement for a Mach-O object.
applyStatement :: Object s -> Arm64Statement -> ST s (Either ObjectError ())
applyStatement object statement =
  case statement of
    Arm64Section role -> selectSection role object >> pure (Right ())
    Arm64Align alignment -> currentSectionRole object >>= emitAlign object alignment . alignmentFill
    Arm64Global symbol -> addGlobal symbol object >> pure (Right ())
    Arm64Label symbol -> emitItem object (Label symbol)
    Arm64LabelAfter offset symbol -> emitItem object (LabelAfter offset symbol)
    Arm64InnerLabel symbol -> emitItem object (InnerLabel symbol)
    Arm64Quad value -> emitItem object (Word 8 value)
    Arm64Word width value -> emitItem object (Word width value)
    Arm64QuadSymbol symbol -> emitItem object (Apply (Fixup Absolute64 (SymbolName symbol) 0 8 0))
    -- Mach-O keeps the addend of an absolute relocation in the section bytes.
    Arm64QuadSymbolAddend symbol addend -> emitItem object (Apply (Fixup Absolute64 (SymbolName symbol) 0 8 (fromIntegral addend)))
    Arm64Distance symbol base ->
      emitItems
        object
        [ Apply (Fixup Arm64Distance32 (SymbolName symbol) 0 0 0),
          Apply (Fixup Arm64DistanceBase32 (SymbolName base) 0 4 0)
        ]
    Arm64Bytes value
      | BS.null value -> pure (Right ())
      | otherwise -> emitItem object (Bytes value)
    Arm64AtomicCode instruction -> emitItems object (encodeInstruction instruction)
    Arm64Code instruction -> emitItems object (encodeInstruction instruction)

-- | Encode one statement for an ELF object. An ELF relocation holds its addend,
-- so the section bytes stay zero. ELF has no relocation for the distance
-- between two symbols. The base of an 'Arm64Distance' is the label just after
-- the word, so the distance starts four bytes after the word.
applyElfStatement :: Object s -> Arm64Statement -> ST s (Either ObjectError ())
applyElfStatement object statement =
  case statement of
    Arm64QuadSymbolAddend symbol addend -> emitItem object (Apply (Fixup Absolute64 (SymbolName symbol) addend 8 0))
    Arm64Distance symbol _ -> emitItem object (Apply (Fixup Arm64Pc32 (SymbolName symbol) (-4) 4 0))
    _ -> applyStatement object statement

-- | The bytes that pad a section: @nop@ in text, and zero elsewhere.
alignmentFill :: Maybe SectionRole -> ByteString
alignmentFill role
  | role == Just TextSection = nopBytes
  | otherwise = zeroByte

-- | The @nop@ that pads the text section, and the zero that pads the rest.
nopBytes :: ByteString
nopBytes = BS.pack [0x1f, 0x20, 0x03, 0xd5]

zeroByte :: ByteString
zeroByte = BS.singleton 0

data Register = Register
  { registerNumber :: !Word32,
    registerWidth :: !Int,
    registerSp :: !Bool
  }

registerInfo :: Arm64Register -> Register
registerInfo register
  | register <= X30 = Register (fromIntegral (fromEnum register)) 64 False
  | register <= W30 = Register (fromIntegral (fromEnum register - fromEnum W0)) 32 False
  | register == SP = Register 31 64 True
  | register == XZR = Register 31 64 False
  | otherwise = Register 31 32 False

encodeInstruction :: Arm64Instruction -> [Item]
encodeInstruction instruction =
  case instruction of
    ArmRet -> words32 [0xd65f03c0]
    ArmBrk value -> words32 [0xd4200000 .|. (value .&. 0xffff) `shiftL` 5]
    ArmBr source -> words32 [0xd61f0000 .|. registerNumber (registerInfo source) `shiftL` 5]
    ArmB target -> branchItem 0x14000000 Arm64Branch26 target
    ArmBl target -> branchItem 0x94000000 Arm64Branch26 (SymbolName target)
    -- A conditional branch starts long: the inverse condition skips an
    -- unconditional branch. The object makes the pair one @b.cond@ when
    -- the label is within its 1 MiB range.
    ArmBCond condition target ->
      words32 [0x54000000 .|. (conditionCode condition `xorWord32` 1) .|. (2 `shiftL` 5)]
        <> branchItem 0x14000000 Arm64CondBranch26 target
    ArmTbz nonzero source bit target ->
      words32 [(if nonzero then 0x36000000 else 0x37000000) .|. (fromIntegral (bit `div` 32) `shiftL` 31) .|. (fromIntegral (bit `mod` 32) `shiftL` 19) .|. registerNumber (registerInfo source) .|. (2 `shiftL` 5)]
        <> branchItem 0x14000000 Arm64BitBranch26 target
    ArmCbz source target -> compareBranch 0x34000000 source target
    ArmCbnz source target -> compareBranch 0x35000000 source target
    ArmAdr destination target -> fixupItem (0x10000000 .|. registerNumber (registerInfo destination)) Arm64Adr21 target
    ArmAdrp destination symbol -> fixupItem (0x90000000 .|. registerNumber (registerInfo destination)) Arm64Page21 (SymbolName symbol)
    ArmAdrpGot destination symbol -> fixupItem (0x90000000 .|. registerNumber (registerInfo destination)) Arm64GotPage21 (SymbolName symbol)
    ArmMov destination source -> encodeMove (registerInfo destination) source
    ArmLdr destination address -> encodeLoadStore True destination address
    ArmLdrImmediate destination value -> words32 (loadImmediate (registerInfo destination) value)
    ArmStr source address -> encodeLoadStore False source address
    ArmLdp first second address -> encodePair True first second address
    ArmStp first second address -> encodePair False first second address
    ArmAddPageOffset destination source symbol ->
      let rd = registerInfo destination
          rn = registerInfo source
       in fixupItem (0x91000000 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd) Arm64PageOffset12 (SymbolName symbol)
    ArmLdrGotPageOffset destination source symbol ->
      let rd = registerInfo destination
          rn = registerInfo source
       in fixupItem (0xf9400000 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd) Arm64GotPageOffset12 (SymbolName symbol)
    ArmAdd destination source value -> encodeAddSub False False destination source value
    ArmAdds destination source value -> encodeAddSub False True destination source value
    ArmSub destination source value -> encodeAddSub True False destination source value
    ArmSubs destination source value -> encodeAddSub True True destination source value
    ArmCmp left right -> encodeCompare False left right
    ArmCmn left right -> encodeCompare True left right
    ArmAnd destination left right -> encodeLogical 0x0a000000 0x12000000 destination left right
    ArmOrr destination left right -> encodeLogical 0x2a000000 0x32000000 destination left right
    ArmEor destination left right -> encodeLogical 0x4a000000 0x52000000 destination left right
    ArmTst left right -> encodeLogical 0x6a000000 0x72000000 (if registerWidth (registerInfo left) == 64 then XZR else WZR) left right
    ArmMvn destination source ->
      let rd = registerInfo destination
          rn = registerInfo source
       in words32 [0xaa2003e0 .|. registerNumber rn `shiftL` 16 .|. registerNumber rd]
    ArmMul destination left right -> encodeThreeRegister (if registerWidth (registerInfo destination) == 32 then 0x1b007c00 else 0x9b007c00) destination left right
    ArmUmulh destination left right -> encodeThreeRegister 0x9bc07c00 destination left right
    ArmUdiv destination left right -> encodeThreeRegister 0x9ac00800 destination left right
    ArmMadd destination left right accumulator -> encodeMultiplyAccumulate False destination left right accumulator
    ArmMsub destination left right accumulator -> encodeMultiplyAccumulate True destination left right accumulator
    ArmLsl destination left right -> encodeShift 0x9ac02000 True destination left right
    ArmLsr destination left right -> encodeShift 0x9ac02400 False destination left right
    ArmRor destination source count -> encodeRotate destination source count
    ArmAndRotate destination left right count -> encodeLogicalRotate 0x0ac00000 destination left right count
    ArmOrrRotate destination left right count -> encodeLogicalRotate 0x2ac00000 destination left right count
    ArmEorRotate destination left right count -> encodeLogicalRotate 0x4ac00000 destination left right count
    ArmCset destination condition -> encodeCset destination condition
    ArmAddShifted destination left right count ->
      let rd = registerInfo destination
          rn = registerInfo left
          rm = registerInfo right
       in words32 [0x8b000000 .|. registerNumber rm `shiftL` 16 .|. fromIntegral count `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    ArmLdrIndexed size value base index shifted ->
      let size' = case size of
            1 -> 0
            2 -> 1
            4 -> 2
            _ -> 3 :: Word32
       in words32
            [ 0x38606800
                .|. size' `shiftL` 30
                .|. registerNumber (registerInfo index) `shiftL` 16
                .|. (if shifted then 0x1000 else 0)
                .|. registerNumber (registerInfo base) `shiftL` 5
                .|. registerNumber (registerInfo value)
            ]
    ArmCinc destination source condition ->
      let rd = registerInfo destination
          rn = registerInfo source
          inverted = conditionCode condition `xorWord32` 1
       in words32 [0x9a800400 .|. registerNumber rn `shiftL` 16 .|. inverted `shiftL` 12 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    ArmCsinv destination trueValue falseValue condition -> encodeCsinv destination trueValue falseValue condition
    ArmSxtw destination source -> encodeTwoRegister 0x93407c00 destination source
    ArmBlr target -> words32 [0xd63f0000 .|. registerNumber (registerInfo target) `shiftL` 5]
    ArmSdiv destination left right -> encodeThreeRegister 0x9ac00c00 destination left right
    ArmSmulh destination left right -> encodeThreeRegister 0x9b407c00 destination left right
    ArmAsr destination left right -> encodeArithmeticShift destination left right
    ArmAndMask destination source ones ->
      let rd = registerInfo destination
          rn = registerInfo source
       in words32 [0x92400000 .|. fromIntegral (ones - 1) `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    ArmCsel destination trueValue falseValue condition ->
      let rd = registerInfo destination
          rn = registerInfo trueValue
          rm = registerInfo falseValue
       in words32 [0x9a800000 .|. registerNumber rm `shiftL` 16 .|. conditionCode condition `shiftL` 12 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    ArmAtomic op size acquire release source result base ->
      let opcode = case op of
            ArmSwp -> 0x8000
            ArmLdadd -> 0x0000
            ArmLdset -> 0x3000
       in words32
            [ 0x38200000
                .|. accessSizeField size
                .|. flag acquire 23
                .|. flag release 22
                .|. registerNumber (registerInfo source) `shiftL` 16
                .|. opcode
                .|. registerNumber (registerInfo base) `shiftL` 5
                .|. registerNumber (registerInfo result)
            ]
    ArmCas size acquire release expected replacement base ->
      words32
        [ 0x08a07c00
            .|. accessSizeField size
            .|. flag acquire 22
            .|. flag release 15
            .|. registerNumber (registerInfo expected) `shiftL` 16
            .|. registerNumber (registerInfo base) `shiftL` 5
            .|. registerNumber (registerInfo replacement)
        ]
    ArmExclusiveAtomic op size acquire release source result base new status ->
      loadExclusive size acquire result base
        <> ( case op of
               ArmSwp -> []
               ArmLdadd -> encodeInstruction (ArmAdd new result (Arm64RegisterValue source))
               ArmLdset -> encodeInstruction (ArmOrr new result (Arm64RegisterValue source))
           )
        <> storeExclusive size release status (case op of ArmSwp -> source; _ -> new) base
        <> words32 [branchBackNonzero (case op of ArmSwp -> 2; _ -> 3) status]
    ArmExclusiveCas size acquire release expected replacement result base status ->
      loadExclusive size acquire result base
        <> encodeInstruction (ArmEor status result (Arm64RegisterValue expected))
        -- A different value leaves the loop: @cbnz status, end@.
        <> words32 [compareNonzero status .|. (3 `shiftL` 5)]
        <> storeExclusive size release status replacement base
        <> words32 [branchBackNonzero 4 status]
    ArmLdar size value base -> words32 [0x08dffc00 .|. accessSizeField size .|. registerNumber (registerInfo base) `shiftL` 5 .|. registerNumber (registerInfo value)]
    ArmStlr size value base -> words32 [0x089ffc00 .|. accessSizeField size .|. registerNumber (registerInfo base) `shiftL` 5 .|. registerNumber (registerInfo value)]
    ArmDmb loadsOnly -> words32 [if loadsOnly then 0xd50339bf else 0xd5033bbf]
    ArmLdrb value base offset -> encodeNarrowLoadStore 0x39400000 1 value base offset
    ArmLdrh value base offset -> encodeNarrowLoadStore 0x79400000 2 value base offset
    ArmStrb value base offset -> encodeNarrowLoadStore 0x39000000 1 value base offset
    ArmStrh value base offset -> encodeNarrowLoadStore 0x79000000 2 value base offset
    ArmSxtb destination source -> encodeTwoRegister 0x93401c00 destination source
    ArmSxth destination source -> encodeTwoRegister 0x93403c00 destination source
    ArmClz destination source -> encodeTwoRegister 0xdac01000 destination source
    ArmRbit destination source -> encodeTwoRegister 0xdac00000 destination source
    ArmCnt destination source -> words32 [0x0e205800 .|. fromIntegral source `shiftL` 5 .|. fromIntegral destination]
    ArmAddv destination source -> words32 [0x0e31b800 .|. fromIntegral source `shiftL` 5 .|. fromIntegral destination]
    ArmFmovToFloat double float general ->
      words32 [(if double then 0x9e670000 else 0x1e270000) .|. registerNumber (registerInfo general) `shiftL` 5 .|. fromIntegral float]
    ArmFmovFromFloat double general float ->
      words32 [(if double then 0x9e660000 else 0x1e260000) .|. fromIntegral float `shiftL` 5 .|. registerNumber (registerInfo general)]
    ArmFloat op double destination left right -> encodeFloatOp op double destination left right
    ArmFmadd double destination left right addend ->
      words32 [floatType double 0x1f000000 .|. fromIntegral right `shiftL` 16 .|. fromIntegral addend `shiftL` 10 .|. fromIntegral left `shiftL` 5 .|. fromIntegral destination]
    ArmFcmp double left right ->
      words32 [floatType double 0x1e202000 .|. fromIntegral right `shiftL` 16 .|. fromIntegral left `shiftL` 5]
    ArmFcvt toDouble destination source ->
      words32 [(if toDouble then 0x1e22c000 else 0x1e624000) .|. fromIntegral source `shiftL` 5 .|. fromIntegral destination]
    ArmScvtf double destination source ->
      words32 [floatType double 0x9e220000 .|. registerNumber (registerInfo source) `shiftL` 5 .|. fromIntegral destination]
    ArmUcvtf double destination source ->
      words32 [floatType double 0x9e230000 .|. registerNumber (registerInfo source) `shiftL` 5 .|. fromIntegral destination]
    ArmFcvtzs double destination source ->
      words32 [floatType double 0x9e380000 .|. fromIntegral source `shiftL` 5 .|. registerNumber (registerInfo destination)]
    ArmFcvtzu double destination source ->
      words32 [floatType double 0x9e390000 .|. fromIntegral source `shiftL` 5 .|. registerNumber (registerInfo destination)]

-- | Set the precision bit of a scalar float encoding.
floatType :: Bool -> Word32 -> Word32
floatType double base = if double then base .|. 0x00400000 else base

-- | The encoding of a one-operand instruction gives the operation in the
-- field of the second source register, thus only a two-operand instruction
-- puts a register there.
encodeFloatOp :: Arm64FloatOp -> Bool -> Int -> Int -> Int -> [Item]
encodeFloatOp op double destination left right =
  words32 [floatType double base .|. secondSource .|. fromIntegral left `shiftL` 5 .|. fromIntegral destination]
  where
    secondSource = if unary then 0 else fromIntegral right `shiftL` 16
    unary = op `elem` [ArmFNeg, ArmFAbs, ArmFSqrt]
    base =
      case op of
        ArmFAdd -> 0x1e202800
        ArmFSub -> 0x1e203800
        ArmFMul -> 0x1e200800
        ArmFDiv -> 0x1e201800
        ArmFNeg -> 0x1e214000
        ArmFAbs -> 0x1e20c000
        ArmFSqrt -> 0x1e21c000

encodeTwoRegister :: Word32 -> Arm64Register -> Arm64Register -> [Item]
encodeTwoRegister base destination source =
  let rd = registerInfo destination
      rn = registerInfo source
   in words32 [base .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]

-- | The size field of a load or store exclusive or atomic instruction.
accessSizeField :: Int -> Word32
accessSizeField size =
  case size of
    1 -> 0
    2 -> 1 `shiftL` 30
    4 -> 2 `shiftL` 30
    _ -> 3 `shiftL` 30

flag :: Bool -> Int -> Word32
flag set bit = if set then 1 `shiftL` bit else 0

-- | The offset field of @ldr@ and @str@ holds a multiple of the access size
-- in bytes, from 0 to 4095 times the size.
scaledOffset :: Int64 -> Int64 -> Bool
scaledOffset size offset = offset >= 0 && offset `mod` size == 0 && offset `div` size < 4096

-- | The offset field of @ldur@ and @stur@ holds a number of bytes. An access
-- takes this form only when the scaled form cannot hold the offset.
unscaledOffset :: Int64 -> Int64 -> Bool
unscaledOffset size offset = not (scaledOffset size offset) && offset >= -256 && offset <= 255

-- | The form and the offset field of an access. The argument is the opcode of
-- the scaled form, which has bit 24. The unscaled form does not have it.
offsetForm :: Word32 -> Int64 -> Int64 -> Word32
offsetForm base size offset
  | unscaledOffset size offset = (base .&. complement 0x01000000) .|. fromIntegral (offset .&. 0x1ff) `shiftL` 12
  | otherwise = base .|. fromIntegral ((offset `div` size) .&. 0xfff) `shiftL` 10

encodeNarrowLoadStore :: Word32 -> Int64 -> Arm64Register -> Arm64Register -> Int64 -> [Item]
encodeNarrowLoadStore base scale value baseRegister offset =
  let rt = registerInfo value
      rn = registerInfo baseRegister
   in words32 [offsetForm base scale offset .|. registerNumber rn `shiftL` 5 .|. registerNumber rt]

encodeArithmeticShift :: Arm64Register -> Arm64Register -> Arm64Shift -> [Item]
encodeArithmeticShift destination left right =
  case right of
    Arm64ImmediateShift amount ->
      let shift = amount .&. 63
       in words32 [0x93400000 .|. shift `shiftL` 16 .|. 63 `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    Arm64RegisterShift register ->
      let rm = registerInfo register
       in words32 [0x9ac02800 .|. registerNumber rm `shiftL` 16 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
  where
    rd = registerInfo destination
    rn = registerInfo left

xorWord32 :: Word32 -> Word32 -> Word32
xorWord32 left right = (left .|. right) .&. complement (left .&. right)

encodeMove :: Register -> Arm64Value -> [Item]
encodeMove destinationRegister source =
  case source of
    Arm64ImmediateValue value -> words32 (loadImmediate destinationRegister value)
    Arm64RegisterValue sourceValue ->
      let sourceRegister = registerInfo sourceValue
       in if registerSp destinationRegister || registerSp sourceRegister
            then
              words32
                [ 0x91000000
                    .|. registerNumber sourceRegister `shiftL` 5
                    .|. registerNumber destinationRegister
                ]
            else
              let base = if registerWidth destinationRegister == 64 then 0xaa0003e0 else 0x2a0003e0
               in words32 [base .|. registerNumber sourceRegister `shiftL` 16 .|. registerNumber destinationRegister]

-- | The shortest sequence that puts a constant into a register. The
-- candidates are a @movz@ and a @movk@ for each other halfword that is not
-- zero, a @movn@ and a @movk@ for each other halfword that is not all ones,
-- and one @orr@ from the zero register when the constant is a logical
-- immediate.
loadImmediate :: Register -> Integer -> [Word32]
loadImmediate register value =
  -- The first of the shortest candidates, so a tie keeps the plain move.
  foldr1 (\candidate best -> if length candidate <= length best then candidate else best) candidates
  where
    candidates =
      [direct, inverted]
        <> [ [widthBase 0xb2000000 0x32000000 .|. field .|. 31 `shiftL` 5 .|. registerNumber register]
           | Just field <- [logicalImmediate width value]
           ]
    width = registerWidth register
    bits = fromIntegral value .&. ones64 width :: Word64
    shifts :: [Int]
    shifts = [0, 16 .. width - 16]
    halfword :: Int -> Word32
    halfword shift = fromIntegral ((bits `shiftR` shift) .&. 0xffff)
    direct = sequenceWith movz 0 id
    inverted = sequenceWith movn 0xffff (xorWord32 0xffff)
    -- The first instruction sets every halfword to the filler, and each
    -- @movk@ replaces one halfword that differs from it.
    sequenceWith first filler firstField =
      case [shift | shift <- shifts, halfword shift /= filler] of
        [] -> [first (firstField filler) 0]
        start : rest -> first (firstField (halfword start)) start : [movk (halfword shift) shift | shift <- rest]
    widthBase :: Word32 -> Word32 -> Word32
    widthBase base64 base32 = if width == 64 then base64 else base32
    wide :: Word32 -> Word32 -> Int -> Word32
    wide base immediate shift = base .|. fromIntegral (shift `div` 16) `shiftL` 21 .|. immediate `shiftL` 5 .|. registerNumber register
    movz = wide (widthBase 0xd2800000 0x52800000)
    movn = wide (widthBase 0x92800000 0x12800000)
    movk = wide (widthBase 0xf2800000 0x72800000)

encodeAddSub :: Bool -> Bool -> Arm64Register -> Arm64Register -> Arm64Value -> [Item]
encodeAddSub subtractValue setFlags destination source value =
  case value of
    Arm64ImmediateValue immediate ->
      let base
            | registerWidth rd == 32 && subtractValue && setFlags = 0x71000000
            | registerWidth rd == 32 && setFlags = 0x31000000
            | registerWidth rd == 32 && subtractValue = 0x51000000
            | registerWidth rd == 32 = 0x11000000
            | subtractValue && setFlags = 0xf1000000
            | subtractValue = 0xd1000000
            | otherwise = 0x91000000
       in words32 [base .|. addSubImmediateField immediate .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    Arm64RegisterValue register ->
      let rm = registerInfo register
          useExtended = registerSp rd || registerSp rn
          base
            | registerWidth rd == 32 && useExtended && subtractValue = 0x4b204000
            | registerWidth rd == 32 && useExtended = 0x0b204000
            | registerWidth rd == 32 && subtractValue && setFlags = 0x6b000000
            | registerWidth rd == 32 && setFlags = 0x2b000000
            | registerWidth rd == 32 && subtractValue = 0x4b000000
            | registerWidth rd == 32 = 0x0b000000
            | useExtended && subtractValue = 0xcb206000
            | useExtended = 0x8b206000
            | subtractValue && setFlags = 0xeb000000
            | setFlags = 0xab000000
            | subtractValue = 0xcb000000
            | otherwise = 0x8b000000
       in words32 [base .|. registerNumber rm `shiftL` 16 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
  where
    rd = registerInfo destination
    rn = registerInfo source

-- | @cmp@ is @subs@ and @cmn@ is @adds@, both to the zero register.
encodeCompare :: Bool -> Arm64Register -> Arm64Value -> [Item]
encodeCompare negative left right =
  case right of
    Arm64ImmediateValue immediate ->
      let base = widthBit .|. (if negative then 0x3100001f else 0x7100001f)
       in words32 [base .|. addSubImmediateField immediate .|. registerNumber rn `shiftL` 5]
    Arm64RegisterValue register ->
      let rm = registerInfo register
          base = widthBit .|. (if negative then 0x2b00001f else 0x6b00001f)
       in words32 [base .|. registerNumber rm `shiftL` 16 .|. registerNumber rn `shiftL` 5]
  where
    rn = registerInfo left
    widthBit = if registerWidth rn == 64 then 0x80000000 else 0

-- | Whether an add, a sub, or a compare can encode the constant: 12 bits,
-- optionally shifted left by 12.
addSubImmediate :: Integer -> Bool
addSubImmediate value =
  value >= 0 && (value < 4096 || (value `mod` 4096 == 0 && value < 4096 * 4096))

-- | The @sh:imm12@ field of an add or a sub immediate.
addSubImmediateField :: Integer -> Word32
addSubImmediateField value
  | value < 4096 = fromIntegral value `shiftL` 10
  | otherwise = 0x00400000 .|. fromIntegral (value `div` 4096 .&. 0xfff) `shiftL` 10

-- | The @N:immr:imms@ field of a logical immediate for a register of the
-- given width, in its place in the instruction. A logical immediate is an
-- element of 2, 4, 8, 16, 32, or 64 bits that repeats to fill the register.
-- The element is a run of ones that is rotated right. All zeros and all
-- ones are not logical immediates.
logicalImmediate :: Int -> Integer -> Maybe Word32
logicalImmediate width value
  | bits == 0 || bits == widthMask = Nothing
  | otherwise =
      if rotateRight run rotation == element
        then
          Just
            ( (if size == 64 then 0x00400000 else 0)
                .|. fromIntegral rotation `shiftL` 16
                .|. (sizeField .|. fromIntegral (ones - 1)) `shiftL` 10
            )
        else Nothing
  where
    -- The run of ones starts at a one whose lower neighbour, in the
    -- rotation of the element, is a zero. A rotation right by @r@ moves
    -- the start of @run@ from bit 0 to bit @size - r@. The test above
    -- rejects an element that is not one rotated run.
    rotation = (size - countTrailingZeros starts) `mod` size
    starts = element .&. complement (rotateLeftOne element)
    rotateLeftOne word = ((word `shiftL` 1) .|. (word `shiftR` (size - 1))) .&. elementMask
    widthMask = ones64 width
    bits = fromIntegral value .&. widthMask :: Word64
    size = elementSize width
    elementSize current
      | current > 2 && low bits == low (bits `shiftR` half) = elementSize half
      | otherwise = current
      where
        half = current `div` 2
        low word = word .&. ones64 half
    elementMask = ones64 size
    element = bits .&. elementMask
    ones = popCount element
    run = ones64 ones
    rotateRight word amount
      | amount == 0 = word
      | otherwise = ((word `shiftR` amount) .|. (word `shiftL` (size - amount))) .&. elementMask
    -- The high bits of @imms@ give the element size: @0xxxxx@ for 32 bits
    -- and 64 bits, @10xxxx@ for 16 bits, down to @11110x@ for 2 bits.
    sizeField = (complement (fromIntegral size - 1) `shiftL` 1) .&. 0x3f :: Word32

-- | A value with the low @count@ bits set.
ones64 :: Int -> Word64
ones64 count
  | count >= 64 = maxBound
  | otherwise = (1 `shiftL` count) - 1

-- | A logical instruction with a shifted-register base and an immediate
-- base, both for 32-bit registers.
encodeLogical :: Word32 -> Word32 -> Arm64Register -> Arm64Register -> Arm64Value -> [Item]
encodeLogical registerBase immediateBase destination left right =
  case right of
    Arm64ImmediateValue value ->
      case logicalImmediate (registerWidth rd) value of
        Just field -> words32 [widthBit .|. immediateBase .|. field .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
        Nothing -> error ("Aihc.Arm64.Assemble: not a logical immediate: " <> show value)
    Arm64RegisterValue register ->
      words32 [widthBit .|. registerBase .|. registerNumber (registerInfo register) `shiftL` 16 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
  where
    rd = registerInfo destination
    rn = registerInfo left
    widthBit = if registerWidth rd == 64 then 0x80000000 else 0

encodeThreeRegister :: Word32 -> Arm64Register -> Arm64Register -> Arm64Register -> [Item]
encodeThreeRegister base destination left right =
  let rd = registerInfo destination
      rn = registerInfo left
      rm = registerInfo right
   in words32 [base .|. registerNumber rm `shiftL` 16 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]

encodeMultiplyAccumulate :: Bool -> Arm64Register -> Arm64Register -> Arm64Register -> Arm64Register -> [Item]
encodeMultiplyAccumulate subtractProduct destination left right accumulator =
  let rd = registerInfo destination
      rn = registerInfo left
      rm = registerInfo right
      ra = registerInfo accumulator
      base = (if registerWidth rd == 32 then 0x1b000000 else 0x9b000000) .|. (if subtractProduct then 0x8000 else 0)
   in words32 [base .|. registerNumber rm `shiftL` 16 .|. registerNumber ra `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]

encodeShift :: Word32 -> Bool -> Arm64Register -> Arm64Register -> Arm64Shift -> [Item]
encodeShift variableBase isLeft destination left right =
  case right of
    Arm64ImmediateShift amount ->
      let shift = amount .&. 63
          immr = if isLeft then (64 - shift) `mod` 64 else shift
          imms = if isLeft then 63 - shift else 63
       in words32 [0xd3400000 .|. immr `shiftL` 16 .|. imms `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
    Arm64RegisterShift register ->
      let rm = registerInfo register
       in words32 [variableBase .|. registerNumber rm `shiftL` 16 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
  where
    rd = registerInfo destination
    rn = registerInfo left

encodeLoadStore :: Bool -> Arm64Register -> Arm64Address -> [Item]
encodeLoadStore load value address =
  case address of
    Arm64PostIndex baseRegister offset ->
      let rn = registerInfo baseRegister
          base = (if registerWidth rt == 32 then 0xb8000400 else 0xf8000400) .|. (if load then 0x400000 else 0)
       in words32 [base .|. fromIntegral (offset .&. 0x1ff) `shiftL` 12 .|. registerNumber rn `shiftL` 5 .|. registerNumber rt]
    Arm64PreIndex baseRegister offset ->
      let rn = registerInfo baseRegister
          base = (if registerWidth rt == 32 then 0xb8000c00 else 0xf8000c00) .|. (if load then 0x400000 else 0)
       in words32 [base .|. fromIntegral (offset .&. 0x1ff) `shiftL` 12 .|. registerNumber rn `shiftL` 5 .|. registerNumber rt]
    Arm64Offset baseRegister offset ->
      let rn = registerInfo baseRegister
          scale = if registerWidth rt == 64 then 8 else 4
          base
            | registerWidth rt == 32 && load = 0xb9400000
            | registerWidth rt == 32 = 0xb9000000
            | load = 0xf9400000
            | otherwise = 0xf9000000
       in words32 [offsetForm base scale offset .|. registerNumber rn `shiftL` 5 .|. registerNumber rt]
  where
    rt = registerInfo value

encodePair :: Bool -> Arm64Register -> Arm64Register -> Arm64Address -> [Item]
encodePair load first second address =
  let rt = registerInfo first
      rt2 = registerInfo second
      (rn, offset, mode) =
        case address of
          Arm64Offset register value -> (registerInfo register, value, 0 :: Int)
          Arm64PreIndex register value -> (registerInfo register, value, 1)
          Arm64PostIndex register value -> (registerInfo register, value, 2)
      base
        | load && mode == 2 = 0xa8c00000
        | not load && mode == 2 = 0xa8800000
        | load && mode == 1 = 0xa9c00000
        | not load && mode == 1 = 0xa9800000
        | load = 0xa9400000
        | otherwise = 0xa9000000
      width = if registerWidth rt == 32 then 4 else 8
      opcode = if registerWidth rt == 32 then base .&. 0x7fffffff else base
   in words32 [opcode .|. fromIntegral ((offset `div` width) .&. 0x7f) `shiftL` 15 .|. registerNumber rt2 `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rt]

-- | A @cbz@ or a @cbnz@ starts long, as a conditional branch does: the
-- inverse test skips an unconditional branch.
compareBranch :: Word32 -> Arm64Register -> Name -> [Item]
compareBranch base source target =
  let register = registerInfo source
      width = if registerWidth register == 64 then 0x80000000 else 0
   in words32 [(base `xorWord32` 0x01000000) .|. width .|. registerNumber register .|. (2 `shiftL` 5)]
        <> branchItem 0x14000000 Arm64CondBranch26 target

-- | @ldxr@ or @ldaxr@.
loadExclusive :: Int -> Bool -> Arm64Register -> Arm64Register -> [Item]
loadExclusive size acquire result base =
  words32 [0x085f7c00 .|. accessSizeField size .|. (if acquire then 0x8000 else 0) .|. registerNumber (registerInfo base) `shiftL` 5 .|. registerNumber (registerInfo result)]

-- | @stxr@ or @stlxr@. The status register receives zero when the store is
-- done.
storeExclusive :: Int -> Bool -> Arm64Register -> Arm64Register -> Arm64Register -> [Item]
storeExclusive size release status value base =
  words32 [0x08007c00 .|. accessSizeField size .|. (if release then 0x8000 else 0) .|. registerNumber (registerInfo status) `shiftL` 16 .|. registerNumber (registerInfo base) `shiftL` 5 .|. registerNumber (registerInfo value)]

-- | @cbnz@ with an offset of zero.
compareNonzero :: Arm64Register -> Word32
compareNonzero register = 0x35000000 .|. (if registerWidth info == 64 then 0x80000000 else 0) .|. registerNumber info
  where
    info = registerInfo register

-- | @cbnz@ of the low 32 bits to an instruction that is the given number of
-- instructions back.
branchBackNonzero :: Word32 -> Arm64Register -> Word32
branchBackNonzero count register = 0x35000000 .|. registerNumber (registerInfo register) .|. (((0x80000 - count) .&. 0x7ffff) `shiftL` 5)

branchItem :: Word32 -> FixupKind -> Name -> [Item]
branchItem = fixupItem

fixupItem :: Word32 -> FixupKind -> Name -> [Item]
fixupItem instruction kind target = [Apply (Fixup kind target 0 4 (fromIntegral instruction))]

conditionCode :: Arm64Condition -> Word32
conditionCode condition =
  case condition of
    ArmEq -> 0
    ArmNe -> 1
    ArmCs -> 2
    ArmCc -> 3
    ArmMi -> 4
    ArmPl -> 5
    ArmVs -> 6
    ArmVc -> 7
    ArmHi -> 8
    ArmLs -> 9
    ArmGe -> 10
    ArmLt -> 11
    ArmGt -> 12
    ArmLe -> 13

encodeCset :: Arm64Register -> Arm64Condition -> [Item]
encodeCset destination condition =
  let register = registerInfo destination
      inverted = conditionCode condition `xorWord32` 1
      base = if registerWidth register == 64 then 0x9a800400 else 0x1a800400
   in words32 [base .|. 31 `shiftL` 16 .|. inverted `shiftL` 12 .|. 31 `shiftL` 5 .|. registerNumber register]

encodeCsinv :: Arm64Register -> Arm64Register -> Arm64Register -> Arm64Condition -> [Item]
encodeCsinv destination trueValue falseValue condition =
  let rd = registerInfo destination
      rn = registerInfo trueValue
      rm = registerInfo falseValue
      base = if registerWidth rd == 64 then 0xda800000 else 0x5a800000
   in words32 [base .|. registerNumber rm `shiftL` 16 .|. conditionCode condition `shiftL` 12 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]

words32 :: [Word32] -> [Item]
words32 = map (Word 4 . fromIntegral)

-- | Encode ROR as EXTR for a constant count or RORV for a register count.
encodeRotate :: Arm64Register -> Arm64Register -> Arm64Shift -> [Item]
encodeRotate destination source count =
  let rd = registerInfo destination
      rn = registerInfo source
      wide = registerWidth rd == 64
      fields = registerNumber rn `shiftL` 5 .|. registerNumber rd
   in case count of
        Arm64ImmediateShift amount -> words32 [(if wide then 0x93c00000 else 0x13800000) .|. registerNumber rn `shiftL` 16 .|. amount `shiftL` 10 .|. fields]
        Arm64RegisterShift register -> words32 [(if wide then 0x9ac02c00 else 0x1ac02c00) .|. registerNumber (registerInfo register) `shiftL` 16 .|. fields]

encodeLogicalRotate :: Word32 -> Arm64Register -> Arm64Register -> Arm64Register -> Int -> [Item]
encodeLogicalRotate base destination left right count =
  let rd = registerInfo destination
      rn = registerInfo left
      rm = registerInfo right
      width = if registerWidth rd == 64 then 0x80000000 else 0
   in words32 [width .|. base .|. registerNumber rm `shiftL` 16 .|. fromIntegral count `shiftL` 10 .|. registerNumber rn `shiftL` 5 .|. registerNumber rd]
