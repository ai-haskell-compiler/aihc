-- | Assemble the compiler AMD64 vocabulary without an external assembler.
module Aihc.Amd64.Assemble
  ( Amd64Statement (..),
    Amd64Instruction (..),
    Amd64BitCountOp (..),
    Amd64BitScanOp (..),
    Amd64Bmi2Op (..),
    Amd64AtomicOp (..),
    Amd64Register (..),
    Amd64Memory (..),
    Amd64Address (..),
    Amd64Rm (..),
    Amd64MoveSource (..),
    Amd64StoreSource (..),
    Amd64BinarySource (..),
    Amd64JumpTarget (..),
    Amd64Condition (..),
    Amd64SseOp (..),
    assembleElf,
    applyStatement,
    alignmentFill,
    amd64Align,
    amd64Bytes,
    amd64Global,
    amd64Instruction,
    amd64Label,
    Name (..),
    nameText,
    amd64Quad,
    amd64QuadSymbol,
    amd64QuadSymbolAddend,
    amd64Section,
    -- | Re-exported so that a caller can name the section of a statement.
    SectionRole (..),
  )
where

import Aihc.Native.Elf (writeAmd64Elf)
import Aihc.Native.Object
import Control.Monad.ST (ST)
import Data.Bits (bit, complement, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int16, Int32, Int64)
import Data.Text (Text)
import Data.Word (Word32, Word64, Word8)

data Amd64Statement
  = Amd64Section !SectionRole
  | Amd64Align !Int
  | Amd64Global !Text
  | Amd64Label !Name
  | -- | A label that is the given number of bytes after this position.
    Amd64LabelAfter !Int !Name
  | -- | A symbol that the code before it runs into. See 'InnerLabel'.
    Amd64InnerLabel !Text
  | Amd64Quad !Word64
  | Amd64QuadSymbol !Text
  | Amd64QuadSymbolAddend !Text !Int64
  | Amd64Bytes !ByteString
  | Amd64Code !Amd64Instruction

data Amd64Register
  = RAX
  | RCX
  | RDX
  | RBX
  | RSP
  | RBP
  | RSI
  | RDI
  | R8
  | R9
  | R10
  | R11
  | R12
  | R13
  | R14
  | R15
  | EAX
  | ECX
  | EDX
  | EBX
  | ESP
  | EBP
  | ESI
  | EDI
  | R8D
  | R9D
  | R10D
  | R11D
  | R12D
  | R13D
  | R14D
  | R15D
  | AL
  | CL
  | DL
  | BL
  | SPL
  | BPL
  | SIL
  | DIL
  | R8B
  | R9B
  | R10B
  | R11B
  | R12B
  | R13B
  | R14B
  | R15B
  deriving (Show, Enum)

-- The derived comparisons look at each constructor in turn. The position of
-- the constructor gives the same order with one comparison, and the
-- assembler compares registers often.
instance Eq Amd64Register where
  left == right = fromEnum left == fromEnum right

instance Ord Amd64Register where
  compare left right = compare (fromEnum left) (fromEnum right)

-- | A memory operand: a base register and a displacement, or a base
-- register, an index register shifted left by 0 to 3, and a displacement.
data Amd64Memory
  = Amd64Memory !Amd64Register !Int64
  | Amd64IndexedMemory !Amd64Register !Amd64Register !Int !Int64
  deriving (Eq, Show)

data Amd64Address
  = Amd64MemoryAddress !Amd64Memory
  | Amd64RipAddress !Text
  deriving (Eq, Show)

data Amd64Rm
  = Amd64RmRegister !Amd64Register
  | Amd64RmMemory !Amd64Memory
  deriving (Eq, Show)

data Amd64MoveSource
  = Amd64MoveRegister !Amd64Register
  | Amd64MoveMemory !Amd64Memory
  | Amd64MoveImmediate !Integer
  deriving (Eq, Show)

data Amd64StoreSource
  = Amd64StoreRegister !Amd64Register
  | Amd64StoreImmediate !Integer
  deriving (Eq, Show)

data Amd64BinarySource
  = Amd64BinaryRegister !Amd64Register
  | Amd64BinaryImmediate !Integer
  | -- | A memory source. The destination is then a register, and the
    -- register gives the width of the operation.
    Amd64BinaryMemory !Amd64Memory
  deriving (Eq, Show)

data Amd64JumpTarget
  = Amd64JumpLabel !Name
  | Amd64JumpRegister !Amd64Register
  deriving (Eq, Show)

data Amd64Condition
  = AmdOverflow
  | AmdNotOverflow
  | AmdCarry
  | AmdBelow
  | AmdAboveOrEqual
  | AmdEqual
  | AmdNotEqual
  | AmdBelowOrEqual
  | AmdAbove
  | AmdLess
  | AmdGreaterOrEqual
  | AmdLessOrEqual
  | AmdGreater
  | AmdSign
  | AmdNotSign
  | AmdParity
  | AmdNotParity
  deriving (Eq, Ord, Show)

-- | A scalar SSE operation. The double flag of the instruction selects the
-- @sd@ or the @ss@ form.
data Amd64SseOp
  = SseAdd
  | SseSub
  | SseMul
  | SseDiv
  | SseSqrt
  | -- | @cvtss2sd@ or @cvtsd2ss@: convert from the other width.
    SseConvertWidth
  deriving (Eq, Ord, Show)

data Amd64BitCountOp = AmdPopcnt | AmdLzcnt | AmdTzcnt
  deriving (Eq, Show)

-- | The bit scans of the x86-64 baseline: from the lowest and from the
-- highest bit.
data Amd64BitScanOp = AmdBsf | AmdBsr
  deriving (Eq, Show)

-- | The BMI2 parallel bit operations.
data Amd64Bmi2Op = AmdPdep | AmdPext
  deriving (Eq, Show)

-- | The atomic operations on a memory operand and a register. The encoder
-- adds the @lock@ prefix to @cmpxchg@ and @xadd@. @xchg@ with memory has an
-- implicit lock.
data Amd64AtomicOp = AmdCmpxchg | AmdXchg | AmdXadd
  deriving (Eq, Show)

data Amd64Instruction
  = AmdRet
  | AmdUd2
  | AmdPush !Amd64Register
  | AmdPop !Amd64Register
  | -- | @push m64@ and @pop m64@: a move from memory to memory without a
    -- register. An address relative to @rsp@ in @pop@ reads @rsp@ after the
    -- pop, so the pair @push [rsp + a]; pop [rsp + b]@ moves a word from
    -- offset @a@ to offset @b@.
    AmdPushMemory !Amd64Memory
  | AmdPopMemory !Amd64Memory
  | AmdCall !Text
  | AmdJmp !Amd64JumpTarget
  | AmdJe !Name
  | AmdJne !Name
  | AmdMov !Amd64Register !Amd64MoveSource
  | AmdStore !Amd64Memory !Amd64StoreSource
  | AmdMovsxd !Amd64Register !Amd64Rm
  | -- | Sign-extend a byte register into a 64-bit register.
    AmdMovsxByte !Amd64Register !Amd64Rm
  | -- | Sign-extend the low 16 bits of a register into a 64-bit register.
    AmdMovsxWord !Amd64Register !Amd64Rm
  | AmdMovzx !Amd64Register !Amd64Rm
  | -- | Zero-extend the low 16 bits of a register into a 64-bit register.
    AmdMovzxWord !Amd64Register !Amd64Rm
  | AmdLea !Amd64Register !Amd64Address
  | -- | The address of a label of the function.
    AmdLeaLabel !Amd64Register !Name
  | -- | A @jmp@ that always has five bytes. A branch table has one for each
    -- slot.
    AmdJmpSlot !Name
  | -- | @mov reg, [rip + sym\@GOTPCREL]@: the address of a symbol from its
    -- Global Offset Table entry.
    AmdMovGot !Amd64Register !Text
  | AmdAdd !Amd64Rm !Amd64BinarySource
  | -- | @adc@: add the operand and the carry flag.
    AmdAdc !Amd64Rm !Amd64BinarySource
  | AmdSub !Amd64Rm !Amd64BinarySource
  | AmdAnd !Amd64Rm !Amd64BinarySource
  | AmdOr !Amd64Rm !Amd64BinarySource
  | AmdXor !Amd64Rm !Amd64BinarySource
  | AmdImul !Amd64Register !Amd64Rm
  | AmdCmp !Amd64Rm !Amd64BinarySource
  | -- | @cmp reg, [rip + sym\@GOTPCREL]@: compare a register with the
    -- address of a symbol. The linker of an executable that is not
    -- position-independent relaxes it to @cmp reg, imm32@.
    AmdCmpGot !Amd64Register !Text
  | -- | @cmp m, imm@ with the width of the memory operand in bytes: 1, 2,
    -- 4, or 8. The constant has the bits of the value at that width; the
    -- 8-byte form sign-extends a 32-bit constant.
    AmdCmpMemory !Int !Amd64Memory !Integer
  | AmdTest !Amd64Rm !Amd64Register
  | -- | @test r/m32, imm32@: the flags of the low 32 bits and a mask. With a
    -- byte register, it is the shorter @test r8, imm8@.
    AmdTestImmediate !Amd64Rm !Integer
  | AmdShl !Amd64Rm
  | AmdShr !Amd64Rm
  | -- | Shifts by an immediate count.
    AmdShlImmediate !Amd64Rm !Int
  | AmdShrImmediate !Amd64Rm !Int
  | -- | Direction, width, destination, and optional immediate count. Nothing selects CL.
    AmdRotate !Bool !Int !Amd64Register !(Maybe Int)
  | AmdRorx !Amd64Register !Amd64Register !Int
  | AmdSarImmediate !Amd64Rm !Int
  | AmdNot !Amd64Rm
  | AmdMul !Amd64Rm
  | AmdDiv !Amd64Rm
  | AmdSet !Amd64Condition !Amd64Rm
  | -- | @ret imm16@: pop the return address and the given number of bytes.
    AmdRetImm !Int
  | AmdCallRegister !Amd64Register
  | AmdJcc !Amd64Condition !Name
  | -- | @cmovcc r64, r/m64@.
    AmdCmov !Amd64Condition !Amd64Register !Amd64Rm
  | AmdNeg !Amd64Rm
  | -- | Arithmetic shift right by @cl@.
    AmdSar !Amd64Rm
  | AmdIdiv !Amd64Rm
  | -- | One-operand signed multiplication into @rdx:rax@.
    AmdImulWide !Amd64Rm
  | AmdCqo
  | -- | Store the low byte of a register. The register is @al@ or an
    -- extended register; the legacy high-byte encodings are not used.
    AmdStoreByte !Amd64Memory !Amd64Register
  | -- | Store the low 16 bits of a register.
    AmdStoreWord !Amd64Memory !Amd64Register
  | -- | @movq xmm, r64@.
    AmdMovqToXmm !Int !Amd64Register
  | -- | @movq r64, xmm@.
    AmdMovqFromXmm !Amd64Register !Int
  | -- | @movd xmm, r32@.
    AmdMovdToXmm !Int !Amd64Register
  | -- | @movd r32, xmm@. The high 32 bits of the register are cleared.
    AmdMovdFromXmm !Amd64Register !Int
  | -- | @op xmm, xmm@ with the double flag, the destination, and the source.
    AmdSse !Amd64SseOp !Bool !Int !Int
  | -- | @vfmadd213sd@ or @vfmadd213ss@ with the double flag and the three
    -- registers: @xmm1 = xmm2 * xmm1 + xmm3@ with one rounding. It needs
    -- FMA3, which only the modern level uses.
    AmdFma !Bool !Int !Int !Int
  | -- | @ucomisd@ or @ucomiss@.
    AmdUcomis !Bool !Int !Int
  | -- | @cvtsi2sd xmm, r64@ or @cvtsi2ss xmm, r64@.
    AmdCvtsi2s !Bool !Int !Amd64Register
  | -- | @cvttsd2si r64, xmm@ or @cvttss2si r64, xmm@.
    AmdCvtts2si !Bool !Amd64Register !Int
  | -- | @popcnt@, @lzcnt@, or @tzcnt@ on 64-bit registers. They need SSE4.2,
    -- LZCNT, and BMI1, which only the modern level of the AMD64 target
    -- uses.
    AmdBitCount !Amd64BitCountOp !Amd64Register !Amd64Rm
  | -- | @bsf@ or @bsr@ on 64-bit registers: the index of a set bit. A zero
    -- operand sets the zero flag and gives no defined result.
    AmdBitScan !Amd64BitScanOp !Amd64Register !Amd64Rm
  | -- | @pdep@ or @pext@: the destination, the source, and the mask, all
    -- 64-bit registers or all 32-bit registers. The 32-bit form zero-extends
    -- its result. They need BMI2, which only the modern level uses.
    AmdBmi2 !Amd64Bmi2Op !Amd64Register !Amd64Register !Amd64Register
  | -- | @mulx high, low, source@: the unsigned product of @rdx@ and the
    -- source, without a change of the flags. It needs BMI2.
    AmdMulx !Amd64Register !Amd64Register !Amd64Register
  | -- | An atomic operation of the given width in bytes. The register is a
    -- 64-bit name, and the width selects the part of it that the operation
    -- uses. @cmpxchg@ compares with @rax@ as well.
    AmdAtomic !Amd64AtomicOp !Int !Amd64Memory !Amd64Register
  | AmdMfence

assembleElf :: [Amd64Statement] -> Either ObjectError BL.ByteString
assembleElf statements = assembleObject id writeAmd64Elf (`applyStatements` statements)

-- | Encode one statement before the producer selects the next instruction.
applyStatement :: Object s -> Amd64Statement -> ST s (Either ObjectError ())
applyStatement object statement =
  case statement of
    Amd64Section role -> selectSection role object >> pure (Right ())
    Amd64Global symbol -> addGlobal symbol object >> pure (Right ())
    Amd64Align alignment -> currentSectionRole object >>= emitAlign object alignment . alignmentFill
    _ -> emitItems object (statementItems statement)

-- | Apply a list of statements to an object.
applyStatements :: Object s -> [Amd64Statement] -> ST s (Either ObjectError ())
applyStatements object = applyAll (applyStatement object)

-- | The items of a statement that adds to the current section.
statementItems :: Amd64Statement -> [Item]
statementItems statement =
  case statement of
    Amd64Label name -> [Label name]
    Amd64LabelAfter offset name -> [LabelAfter offset name]
    Amd64InnerLabel name -> [InnerLabel name]
    Amd64Quad value -> [Word 8 value]
    Amd64QuadSymbol symbol -> [Apply (Fixup Absolute64 (SymbolName symbol) 0 8 0)]
    Amd64QuadSymbolAddend symbol addend -> [Apply (Fixup Absolute64 (SymbolName symbol) addend 8 0)]
    Amd64Bytes value
      | BS.null value -> []
      | otherwise -> [Bytes value]
    Amd64Code instruction -> encodeInstruction instruction
    Amd64Section _ -> []
    Amd64Global _ -> []
    Amd64Align _ -> []

amd64Section :: SectionRole -> Amd64Statement
amd64Section = Amd64Section

amd64Align :: Int -> Amd64Statement
amd64Align = Amd64Align

amd64Global :: Text -> Amd64Statement
amd64Global = Amd64Global

-- | A label that names a symbol.
amd64Label :: Text -> Amd64Statement
amd64Label = Amd64Label . SymbolName

amd64Quad :: Word64 -> Amd64Statement
amd64Quad = Amd64Quad

amd64QuadSymbol :: Text -> Amd64Statement
amd64QuadSymbol = Amd64QuadSymbol

amd64QuadSymbolAddend :: Text -> Int64 -> Amd64Statement
amd64QuadSymbolAddend = Amd64QuadSymbolAddend

amd64Bytes :: ByteString -> Amd64Statement
amd64Bytes = Amd64Bytes

amd64Instruction :: Amd64Instruction -> Amd64Statement
amd64Instruction = Amd64Code

-- | The bytes that pad a section: @nop@ in text, and zero elsewhere.
alignmentFill :: Maybe SectionRole -> ByteString
alignmentFill role
  | role == Just TextSection = BS.singleton 0x90
  | otherwise = BS.singleton 0

data Register = Register
  { registerNumber :: !Word8,
    registerWidth :: !Int
  }
  deriving (Eq, Show)

data Operand
  = RegisterOperand !Register
  | MemoryOperand !Register !Int64
  | -- | A base, an index, the shift of the index, and a displacement.
    IndexedOperand !Register !Register !Int !Int64
  deriving (Eq, Show)

-- | Whether a register is the low byte of a register.
isByteRegister :: Amd64Register -> Bool
isByteRegister register = registerWidth (registerInfo register) == 8

registerInfo :: Amd64Register -> Register
registerInfo register =
  case register of
    RAX -> q 0
    RCX -> q 1
    RDX -> q 2
    RBX -> q 3
    RSP -> q 4
    RBP -> q 5
    RSI -> q 6
    RDI -> q 7
    R8 -> q 8
    R9 -> q 9
    R10 -> q 10
    R11 -> q 11
    R12 -> q 12
    R13 -> q 13
    R14 -> q 14
    R15 -> q 15
    EAX -> d 0
    ECX -> d 1
    EDX -> d 2
    EBX -> d 3
    ESP -> d 4
    EBP -> d 5
    ESI -> d 6
    EDI -> d 7
    R8D -> d 8
    R9D -> d 9
    R10D -> d 10
    R11D -> d 11
    R12D -> d 12
    R13D -> d 13
    R14D -> d 14
    R15D -> d 15
    AL -> b 0
    CL -> b 1
    DL -> b 2
    BL -> b 3
    SPL -> b 4
    BPL -> b 5
    SIL -> b 6
    DIL -> b 7
    R8B -> b 8
    R9B -> b 9
    R10B -> b 10
    R11B -> b 11
    R12B -> b 12
    R13B -> b 13
    R14B -> b 14
    R15B -> b 15
  where
    q number = Register number 64
    d number = Register number 32
    b number = Register number 8

rmOperand :: Amd64Rm -> Operand
rmOperand value =
  case value of
    Amd64RmRegister register -> RegisterOperand (registerInfo register)
    Amd64RmMemory memory -> memoryOperand memory

memoryOperand :: Amd64Memory -> Operand
memoryOperand (Amd64Memory base offset) = MemoryOperand (registerInfo base) offset
memoryOperand (Amd64IndexedMemory base index count offset) = IndexedOperand (registerInfo base) (registerInfo index) count offset

encodeInstruction :: Amd64Instruction -> [Item]
encodeInstruction instruction =
  case instruction of
    AmdRet -> bytes (Code 1 0xc3)
    AmdUd2 -> bytes (Code 2 0x0b0f)
    AmdPush register -> encodePushPop False register
    AmdPop register -> encodePushPop True register
    AmdPushMemory source -> encodeGroup False (Code 1 0xff) 6 (memoryOperand source) noCode
    AmdPopMemory destination -> encodeGroup False (Code 1 0x8f) 0 (memoryOperand destination) noCode
    AmdCall target -> relativeBranch (Code 1 0xe8) X86Plt32 (SymbolName target)
    AmdJmp (Amd64JumpLabel target) -> jump (Code 1 0xe9) target
    AmdJmp (Amd64JumpRegister register) -> encodeGroup True (Code 1 0xff) 4 (RegisterOperand (registerInfo register)) noCode
    AmdJe target -> jump (Code 2 0x840f) target
    AmdJne target -> jump (Code 2 0x850f) target
    AmdMov destination source -> encodeMove destination source
    AmdStore destination source -> encodeStore destination source
    AmdMovsxd destination source -> encodeRegisterSource True (Code 1 0x63) destination source
    AmdMovsxByte destination source -> encodeRegisterSource True (Code 2 0xbe0f) destination source
    AmdMovsxWord destination source -> encodeRegisterSource True (Code 2 0xbf0f) destination source
    AmdMovzx destination source -> encodeRegisterSource True (Code 2 0xb60f) destination source
    AmdMovzxWord destination source -> encodeRegisterSource True (Code 2 0xb70f) destination source
    AmdLea destination source -> encodeLea destination source
    AmdLeaLabel destination target -> encodeLeaName destination target
    AmdJmpSlot target -> relativeBranch (Code 1 0xe9) X86Pc32 target
    AmdMovGot destination symbol -> encodeMovGot destination symbol
    AmdAdd destination source -> encodeBinary 0x01 0 destination source
    AmdAdc destination source -> encodeBinary 0x11 2 destination source
    AmdSub destination source -> encodeBinary 0x29 5 destination source
    AmdAnd destination source -> encodeBinary 0x21 4 destination source
    AmdOr destination source -> encodeBinary 0x09 1 destination source
    AmdXor destination source -> encodeBinary 0x31 6 destination source
    AmdImul destination source -> encodeRegisterSource (registerWidth (registerInfo destination) == 64) (Code 2 0xaf0f) destination source
    AmdCmp left right -> encodeCompare left right
    AmdCmpGot left symbol -> encodeGot 0x3b left symbol
    AmdCmpMemory width memory immediate -> encodeCompareMemory width (memoryOperand memory) immediate
    AmdTest left right -> encodeRm (registerWidth register == 64) (Code 1 0x85) (registerNumber register) (rmOperand left) False noCode
      where
        register = registerInfo right
    AmdTestImmediate left mask
      | Amd64RmRegister register <- left, isByteRegister register -> encodeGroupWithWidth False (Code 1 0xf6) 0 (rmOperand left) (code1 (fromIntegral mask)) True
      | otherwise -> encodeGroup False (Code 1 0xf7) 0 (rmOperand left) (code32 (fromIntegral mask))
    AmdShl destination -> encodeGroup True (Code 1 0xd3) 4 (rmOperand destination) noCode
    AmdShr destination -> encodeGroup True (Code 1 0xd3) 5 (rmOperand destination) noCode
    AmdShlImmediate destination count -> encodeGroup True (Code 1 0xc1) 4 (rmOperand destination) (code1 (fromIntegral count))
    AmdShrImmediate destination count -> encodeGroup True (Code 1 0xc1) 5 (rmOperand destination) (code1 (fromIntegral count))
    AmdRotate leftward width destination count ->
      let opcode = case count of
            Nothing -> if width == 8 then 0xd2 else 0xd3
            Just 1 -> if width == 8 then 0xd0 else 0xd1
            Just _ -> if width == 8 then 0xc0 else 0xc1
          suffix = case count of
            Just n | n /= 1 -> code1 (fromIntegral n)
            _ -> noCode
       in bytes (codeWhen (width == 16) 0x66) <> encodeGroupWithWidth (width == 64) (code1 opcode) (if leftward then 0 else 1) (RegisterOperand (registerInfo destination)) suffix (width == 8)
    AmdRorx destination source count ->
      let rd = registerInfo destination
          rn = registerInfo source
          byte1 = (if registerNumber rd < 8 then 0x80 else 0) .|. 0x40 .|. (if registerNumber rn < 8 then 0x20 else 0) .|. 3
          byte2 = (if registerWidth rd == 64 then 0x80 else 0) .|. 0x7b
          modrm = 0xc0 .|. (registerNumber rd .&. 7) `shiftL` 3 .|. (registerNumber rn .&. 7)
       in bytes (codeOf [0xc4, byte1, byte2, 0xf0, modrm, fromIntegral count])
    AmdSarImmediate destination count -> encodeGroup True (Code 1 0xc1) 7 (rmOperand destination) (code1 (fromIntegral count))
    AmdNot destination -> encodeGroup True (Code 1 0xf7) 2 (rmOperand destination) noCode
    AmdMul source -> encodeGroup True (Code 1 0xf7) 4 (rmOperand source) noCode
    AmdDiv source -> encodeGroup True (Code 1 0xf7) 6 (rmOperand source) noCode
    AmdSet condition destination -> encodeGroupWithWidth False (escaped (0x90 + conditionCode condition)) 0 (rmOperand destination) noCode True
    AmdRetImm count -> bytes (codeOf [0xc2, fromIntegral count, fromIntegral (count `shiftR` 8)])
    AmdCallRegister register -> encodeGroup False (Code 1 0xff) 2 (RegisterOperand (registerInfo register)) noCode
    AmdJcc condition target -> jump (escaped (0x80 + conditionCode condition)) target
    AmdCmov condition destination source -> encodeRegisterSource True (escaped (0x40 + conditionCode condition)) destination source
    AmdNeg destination -> encodeGroup True (Code 1 0xf7) 3 (rmOperand destination) noCode
    AmdSar destination -> encodeGroup True (Code 1 0xd3) 7 (rmOperand destination) noCode
    AmdIdiv source -> encodeGroup True (Code 1 0xf7) 7 (rmOperand source) noCode
    AmdImulWide source -> encodeGroup True (Code 1 0xf7) 5 (rmOperand source) noCode
    AmdCqo -> bytes (Code 2 0x9948)
    AmdStoreByte destination source -> encodeRm False (Code 1 0x88) (registerNumber (registerInfo source)) (memoryOperand destination) True noCode
    AmdStoreWord destination source -> bytes (Code 1 0x66) <> encodeRm False (Code 1 0x89) (registerNumber (registerInfo source)) (memoryOperand destination) False noCode
    AmdMovqToXmm xmm source -> bytes (Code 1 0x66) <> encodeRm True (Code 2 0x6e0f) (fromIntegral xmm) (RegisterOperand (registerInfo source)) False noCode
    AmdMovqFromXmm destination xmm -> bytes (Code 1 0x66) <> encodeRm True (Code 2 0x7e0f) (fromIntegral xmm) (RegisterOperand (registerInfo destination)) False noCode
    AmdMovdToXmm xmm source -> bytes (Code 1 0x66) <> encodeRm False (Code 2 0x6e0f) (fromIntegral xmm) (RegisterOperand (registerInfo source)) False noCode
    AmdMovdFromXmm destination xmm -> bytes (Code 1 0x66) <> encodeRm False (Code 2 0x7e0f) (fromIntegral xmm) (RegisterOperand (registerInfo destination)) False noCode
    AmdFma double destination source addend -> encodeFma double destination source addend
    AmdSse op double destination source -> bytes (code1 (if double then 0xf2 else 0xf3)) <> encodeRm False (escaped (sseOpcode op)) (fromIntegral destination) (RegisterOperand (xmmRegister source)) False noCode
    AmdUcomis double left right -> bytes (codeWhen double 0x66) <> encodeRm False (Code 2 0x2e0f) (fromIntegral left) (RegisterOperand (xmmRegister right)) False noCode
    AmdCvtsi2s double xmm source -> bytes (code1 (if double then 0xf2 else 0xf3)) <> encodeRm True (Code 2 0x2a0f) (fromIntegral xmm) (RegisterOperand (registerInfo source)) False noCode
    AmdCvtts2si double destination xmm -> bytes (code1 (if double then 0xf2 else 0xf3)) <> encodeRm True (Code 2 0x2c0f) (registerNumber (registerInfo destination)) (RegisterOperand (xmmRegister xmm)) False noCode
    AmdBitCount op destination source -> bytes (Code 1 0xf3) <> encodeRegisterSource True (escaped (bitCountOpcode op)) destination source
    AmdBitScan op destination source -> encodeRegisterSource True (escaped (if op == AmdBsf then 0xbc else 0xbd)) destination source
    AmdBmi2 op destination source mask -> encodeVex3 (bmi2Prefix op) 0xf5 destination source mask
    AmdMulx high low source -> encodeVex3 0x3 0xf6 high low source
    AmdAtomic op width destination source ->
      let byteForm = width == 1
          opcode = case op of
            AmdCmpxchg -> escaped (if byteForm then 0xb0 else 0xb1)
            AmdXchg -> code1 (if byteForm then 0x86 else 0x87)
            AmdXadd -> escaped (if byteForm then 0xc0 else 0xc1)
          prefixes = codeWhen (op /= AmdXchg) 0xf0 `followedBy` codeWhen (width == 2) 0x66
       in bytes prefixes <> encodeRm (width == 8) opcode (registerNumber (registerInfo source)) (memoryOperand destination) byteForm noCode
    AmdMfence -> bytes (Code 3 0xf0ae0f)

-- | The @VEX.LIG.66.0F38.W 0xA9@ encoding of @vfmadd213sd@ (@W1@) or
-- @vfmadd213ss@ (@W0@).
encodeFma :: Bool -> Int -> Int -> Int -> [Item]
encodeFma double destination source addend =
  let inverted flag = if flag then 0 else 1
      byte1 = inverted (destination >= 8) `shiftL` 7 .|. 1 `shiftL` 6 .|. inverted (addend >= 8) `shiftL` 5 .|. 0x02
      byte2 = (if double then 0x80 else 0) .|. (complement source .&. 0xf) `shiftL` 3 .|. 0x01
      modrm = 0xc0 .|. (destination .&. 7) `shiftL` 3 .|. addend .&. 7
   in bytes (codeOf (map fromIntegral [0xc4, byte1, byte2, 0xa9, modrm]))

-- | The @VEX.LZ.pp.0F38.W@ encoding of a three-operand BMI2 instruction:
-- the two-byte escape @C4@, the inverted @R@, @X@, and @B@ bits with the
-- @0F38@ map, the width bit with the inverted second source and the prefix
-- code, the opcode, and a register-direct ModRM.
encodeVex3 :: Word8 -> Word8 -> Amd64Register -> Amd64Register -> Amd64Register -> [Item]
encodeVex3 prefixCode opcode destination source mask =
  let width64 = registerWidth (registerInfo destination) == 64
      destinationNumber = registerNumber (registerInfo destination)
      sourceNumber = registerNumber (registerInfo source)
      maskNumber = registerNumber (registerInfo mask)
      inverted flag = if flag then 0 else 1
      byte1 = inverted (destinationNumber >= 8) `shiftL` 7 .|. 1 `shiftL` 6 .|. inverted (maskNumber >= 8) `shiftL` 5 .|. 0x02
      byte2 = (if width64 then 0x80 else 0) .|. (complement sourceNumber .&. 0xf) `shiftL` 3 .|. prefixCode
      modrm = 0xc0 .|. (destinationNumber .&. 7) `shiftL` 3 .|. maskNumber .&. 7
   in bytes (codeOf [0xc4, byte1, byte2, opcode, modrm])

-- | The implied prefix of a BMI2 operation: @F2@ for @pdep@, @F3@ for @pext@.
bmi2Prefix :: Amd64Bmi2Op -> Word8
bmi2Prefix op =
  case op of
    AmdPdep -> 0x3
    AmdPext -> 0x2

xmmRegister :: Int -> Register
xmmRegister number = Register (fromIntegral number) 128

bitCountOpcode :: Amd64BitCountOp -> Word8
bitCountOpcode op =
  case op of
    AmdPopcnt -> 0xb8
    AmdLzcnt -> 0xbd
    AmdTzcnt -> 0xbc

sseOpcode :: Amd64SseOp -> Word8
sseOpcode op =
  case op of
    SseAdd -> 0x58
    SseSub -> 0x5c
    SseMul -> 0x59
    SseDiv -> 0x5e
    SseSqrt -> 0x51
    SseConvertWidth -> 0x5a

encodePushPop :: Bool -> Amd64Register -> [Item]
encodePushPop popValue source =
  let register = registerInfo source
      prefix = codeWhen (registerNumber register >= 8) 0x41
      opcode = (if popValue then 0x58 else 0x50) + registerNumber register .&. 7
   in bytes (prefix `followedBy` code1 opcode)

encodeMove :: Amd64Register -> Amd64MoveSource -> [Item]
encodeMove destination source =
  case source of
    Amd64MoveImmediate immediate
      -- @mov r64, imm32@ sign-extends a 32-bit constant in 7 bytes. The
      -- 64-bit constant form needs 10 bytes.
      | registerWidth destinationRegister == 64,
        signed <- toInteger (fromIntegral immediate :: Int64),
        signed >= -(bit 31) && signed < bit 31 ->
          encodeGroup True (Code 1 0xc7) 0 (RegisterOperand destinationRegister) (code32 (fromIntegral immediate))
      | otherwise ->
          let number = registerNumber destinationRegister
              prefix
                | registerWidth destinationRegister == 64 = code1 (rex True False False (number >= 8))
                | number >= 8 = code1 (rex False False False True)
                | otherwise = noCode
              immediateBytes = if registerWidth destinationRegister == 64 then code64 (fromIntegral immediate) else code32 (fromIntegral immediate)
           in joined (prefix `followedBy` code1 (0xb8 + number .&. 7)) immediateBytes
    Amd64MoveRegister sourceValue ->
      let sourceRegister = registerInfo sourceValue
       in encodeRm (registerWidth destinationRegister == 64) (Code 1 0x89) (registerNumber sourceRegister) (RegisterOperand destinationRegister) False noCode
    Amd64MoveMemory memory ->
      encodeRm (registerWidth destinationRegister == 64) (Code 1 0x8b) (registerNumber destinationRegister) (memoryOperand memory) False noCode
  where
    destinationRegister = registerInfo destination

encodeStore :: Amd64Memory -> Amd64StoreSource -> [Item]
encodeStore destination source =
  case source of
    Amd64StoreRegister sourceValue ->
      let sourceRegister = registerInfo sourceValue
       in encodeRm (registerWidth sourceRegister == 64) (Code 1 0x89) (registerNumber sourceRegister) (memoryOperand destination) False noCode
    Amd64StoreImmediate immediate -> encodeGroup True (Code 1 0xc7) 0 (memoryOperand destination) (code32 (fromIntegral immediate))

encodeRegisterSource :: Bool -> Code -> Amd64Register -> Amd64Rm -> [Item]
encodeRegisterSource width64 destinationOpcode destinationSource source =
  let destination = registerInfo destinationSource
   in encodeRm width64 destinationOpcode (registerNumber destination) (rmOperand source) False noCode

encodeMovGot :: Amd64Register -> Text -> [Item]
encodeMovGot = encodeGot 0x8b

-- | A 64-bit instruction with a register operand and the Global Offset
-- Table entry of a symbol as its memory operand.
encodeGot :: Word8 -> Amd64Register -> Text -> [Item]
encodeGot opcode registerSource target =
  let register = registerInfo registerSource
      prefix = rex True (registerNumber register >= 8) False False
      modrm = ((registerNumber register .&. 7) `shiftL` 3) .|. 5
   in bytes (codeOf [prefix, opcode, modrm]) <> [Apply (Fixup X86GotPcRelX (SymbolName target) (-4) 4 0)]

encodeLea :: Amd64Register -> Amd64Address -> [Item]
encodeLea destinationSource source =
  case source of
    Amd64RipAddress target -> encodeLeaName destinationSource (SymbolName target)
    Amd64MemoryAddress memory -> encodeRm True (Code 1 0x8d) (registerNumber destination) (memoryOperand memory) False noCode
  where
    destination = registerInfo destinationSource

encodeLeaName :: Amd64Register -> Name -> [Item]
encodeLeaName register target =
  let number = registerNumber (registerInfo register)
      prefix = rex True (number >= 8) False False
      modrm = ((number .&. 7) `shiftL` 3) .|. 5
   in bytes (codeOf [prefix, 0x8d, modrm]) <> [Apply (Fixup X86Pc32 target (-4) 4 0)]

encodeBinary :: Word8 -> Word8 -> Amd64Rm -> Amd64BinarySource -> [Item]
encodeBinary opcode immediateGroup destination source =
  case source of
    Amd64BinaryRegister registerSource ->
      let sourceRegister = registerInfo registerSource
       in encodeRm (registerWidth sourceRegister == 64) (code1 opcode) (registerNumber sourceRegister) (rmOperand destination) False noCode
    Amd64BinaryImmediate immediate -> encodeGroupImmediate immediateGroup (rmOperand destination) immediate
    Amd64BinaryMemory memory -> registerFromMemory (code1 (opcode + 2)) destination memory

encodeCompare :: Amd64Rm -> Amd64BinarySource -> [Item]
encodeCompare left right =
  case right of
    Amd64BinaryRegister source ->
      let register = registerInfo source
       in encodeRm (registerWidth register == 64) (Code 1 0x39) (registerNumber register) (rmOperand left) False noCode
    Amd64BinaryImmediate immediate -> encodeGroupImmediate 7 (rmOperand left) immediate
    Amd64BinaryMemory memory -> registerFromMemory (Code 1 0x3b) left memory

-- | @cmp m, imm@ at the width in bytes. A byte compare has an 8-bit
-- constant. A wider compare uses the sign-extended 8-bit form when the
-- constant fits it, as 'encodeGroupImmediate' does.
encodeCompareMemory :: Int -> Operand -> Integer -> [Item]
encodeCompareMemory width operand immediate =
  case width of
    1 -> encodeGroup False (Code 1 0x80) 7 operand (code1 (fromIntegral immediate))
    2 -> bytes (Code 1 0x66) <> sized (\value -> codeOf [fromIntegral value, fromIntegral (value `shiftR` 8)]) (fromIntegral immediate :: Int16)
    4 -> sized (code32 . fromIntegral) (fromIntegral immediate :: Int32)
    _ -> sized (code32 . fromIntegral) (fromIntegral immediate :: Int64)
  where
    wide = width == 8
    sized :: (Integral value) => (value -> Code) -> value -> [Item]
    sized encodeWide value
      | toInteger value >= -128 && toInteger value <= 127 = encodeGroup wide (Code 1 0x83) 7 operand (code1 (fromIntegral value))
      | otherwise = encodeGroup wide (Code 1 0x81) 7 operand (encodeWide value)

-- | The form @op reg, r/m@ of a binary instruction with a memory source.
registerFromMemory :: Code -> Amd64Rm -> Amd64Memory -> [Item]
registerFromMemory opcode destination memory =
  case destination of
    Amd64RmRegister target ->
      let register = registerInfo target
       in encodeRm (registerWidth register == 64) opcode (registerNumber register) (memoryOperand memory) False noCode
    Amd64RmMemory _ -> error "Aihc.Amd64.Assemble: binary instruction with two memory operands"

-- | An arithmetic or logical instruction of opcode group 1 with an
-- immediate. The operand width gives the operation width. A constant from
-- -128 to 127 uses the sign-extended 8-bit form @0x83@, other constants
-- the 32-bit form @0x81@.
encodeGroupImmediate :: Word8 -> Operand -> Integer -> [Item]
encodeGroupImmediate group operand immediate
  | signed >= -128 && signed <= 127 = encodeGroup width64 (Code 1 0x83) group operand (code1 (fromIntegral immediate))
  | otherwise = encodeGroup width64 (Code 1 0x81) group operand (code32 (fromIntegral immediate))
  where
    width64 = operandUses64Bits operand
    -- The operation reads the constant as a signed value of its width.
    signed
      | width64 = toInteger (fromIntegral immediate :: Int64)
      | otherwise = toInteger (fromIntegral immediate :: Int32)

operandUses64Bits :: Operand -> Bool
operandUses64Bits operand =
  case operand of
    RegisterOperand register -> registerWidth register == 64
    MemoryOperand {} -> True
    IndexedOperand {} -> True

encodeGroup :: Bool -> Code -> Word8 -> Operand -> Code -> [Item]
encodeGroup width64 opcode group operand suffix = encodeGroupWithWidth width64 opcode group operand suffix False

encodeGroupWithWidth :: Bool -> Code -> Word8 -> Operand -> Code -> Bool -> [Item]
encodeGroupWithWidth width64 opcode group operand suffix forceByteRex = encodeRm width64 opcode group operand forceByteRex suffix

-- | The bytes up to the end of the ModRM byte and the SIB byte are one
-- part, and the displacement and the suffix are the other part. Neither part
-- has more than eight bytes.
encodeRm :: Bool -> Code -> Word8 -> Operand -> Bool -> Code -> [Item]
encodeRm width64 opcode regField operand forceByteRex suffix =
  case operand of
    RegisterOperand register ->
      let number = registerNumber register
          needRex = width64 || regField >= 8 || number >= 8 || (forceByteRex && number >= 4)
          modrm = 0xc0 .|. (regField .&. 7) `shiftL` 3 .|. number .&. 7
       in joined (start needRex (rex width64 (regField >= 8) False (number >= 8)) `followedBy` code1 modrm) suffix
    MemoryOperand base displacement ->
      let baseNumber = registerNumber base
          baseLow = baseNumber .&. 7
          needRex = width64 || regField >= 8 || baseNumber >= 8 || (forceByteRex && regField >= 4)
          Displacement mode displacementBytes = encodeDisplacement baseLow displacement
          modrm = mode `shiftL` 6 .|. (regField .&. 7) `shiftL` 3 .|. baseLow
          sib = codeWhen (baseLow == 4) 0x24
       in joined (start needRex (rex width64 (regField >= 8) False (baseNumber >= 8)) `followedBy` code1 modrm `followedBy` sib) (displacementBytes `followedBy` suffix)
    -- The index is never rsp, whose number in the index field means no
    -- index.
    IndexedOperand base index count displacement ->
      let baseNumber = registerNumber base
          indexNumber = registerNumber index
          baseLow = baseNumber .&. 7
          needRex = width64 || regField >= 8 || indexNumber >= 8 || baseNumber >= 8 || (forceByteRex && regField >= 4)
          Displacement mode displacementBytes = encodeDisplacement baseLow displacement
          modrm = mode `shiftL` 6 .|. (regField .&. 7) `shiftL` 3 .|. 4
          sib = fromIntegral count `shiftL` 6 .|. (indexNumber .&. 7) `shiftL` 3 .|. baseLow
       in joined (start needRex (rex width64 (regField >= 8) (indexNumber >= 8) (baseNumber >= 8)) `followedBy` code1 modrm `followedBy` code1 sib) (displacementBytes `followedBy` suffix)
  where
    start needRex rexByte = codeWhen needRex rexByte `followedBy` opcode

-- | The mode field of a ModRM byte and the displacement bytes.
data Displacement = Displacement !Word8 !Code

-- | The shortest displacement for the low three bits of a base register. A
-- base of rbp or r13 needs a displacement byte.
encodeDisplacement :: Word8 -> Int64 -> Displacement
encodeDisplacement baseLow displacement
  | displacement == 0 && baseLow /= 5 = Displacement 0 noCode
  | displacement >= -128 && displacement <= 127 = Displacement 1 (code1 (fromIntegral displacement))
  | otherwise = Displacement 2 (code32 (fromIntegral displacement))

relativeBranch :: Code -> FixupKind -> Name -> [Item]
relativeBranch opcode kind target = bytes opcode <> [Apply (Fixup kind target (-4) 4 0)]

-- | A @jmp@ or a @jcc@ with a 32-bit displacement. The object can make a
-- jump to a private label short when it seals the function. A jump to a
-- symbol, such as a trap stub, keeps the 32-bit displacement, so it
-- reaches the whole object.
jump :: Code -> Name -> [Item]
jump opcode target =
  case target of
    LocalName _ _ -> relativeBranch opcode X86Branch32 target
    SymbolName _ -> relativeBranch opcode X86Pc32 target

conditionCode :: Amd64Condition -> Word8
conditionCode condition =
  case condition of
    AmdOverflow -> 0
    AmdNotOverflow -> 1
    AmdCarry -> 2
    AmdBelow -> 2
    AmdAboveOrEqual -> 3
    AmdEqual -> 4
    AmdNotEqual -> 5
    AmdBelowOrEqual -> 6
    AmdAbove -> 7
    AmdLess -> 12
    AmdGreaterOrEqual -> 13
    AmdLessOrEqual -> 14
    AmdGreater -> 15
    AmdSign -> 8
    AmdNotSign -> 9
    AmdParity -> 10
    AmdNotParity -> 11

rex :: Bool -> Bool -> Bool -> Bool -> Word8
rex width register index base =
  0x40
    .|. (if width then 8 else 0)
    .|. (if register then 4 else 0)
    .|. (if index then 2 else 0)
    .|. (if base then 1 else 0)

-- | At most eight bytes of an instruction, as their count and as a
-- little-endian word. The bits above the count are zero. The object writes
-- the word with one store, so an instruction needs no list of its bytes.
data Code = Code !Int !Word64

noCode :: Code
noCode = Code 0 0

code1 :: Word8 -> Code
code1 value = Code 1 (fromIntegral value)

-- | One byte when the condition holds, and nothing otherwise.
codeWhen :: Bool -> Word8 -> Code
codeWhen condition value = if condition then code1 value else noCode

-- | An opcode after the escape byte @0f@.
escaped :: Word8 -> Code
escaped value = Code 2 (0x0f .|. fromIntegral value `shiftL` 8)

code32 :: Word32 -> Code
code32 value = Code 4 (fromIntegral value)

code64 :: Word64 -> Code
code64 = Code 8

-- | The bytes of a list with at most eight bytes.
codeOf :: [Word8] -> Code
codeOf = foldr (followedBy . code1) noCode

-- | The bytes of both parts. The two parts have at most eight bytes.
followedBy :: Code -> Code -> Code
followedBy (Code count value) (Code count' value') = Code (count + count') (value .|. value' `shiftL` (8 * count))

-- | The items of the bytes of an instruction, or of a part of it.
bytes :: Code -> [Item]
bytes (Code count value)
  | count == 0 = []
  | otherwise = [Word count value]

-- | The items of two parts that together can have more than eight bytes.
joined :: Code -> Code -> [Item]
joined left@(Code count _) right@(Code count' _)
  | count + count' <= 8 = bytes (left `followedBy` right)
  | otherwise = bytes left <> bytes right
