{-# LANGUAGE OverloadedStrings #-}

-- | Render the AMD64 statements of a compiled module as assembly text.
--
-- The object writer needs no text, so nothing in the compiler depends on this
-- module. It exists so that a test can read the code a backend produces, and
-- so that a change of instruction selection or of register allocation shows
-- up as a diff of the fixtures in @Test\/Fixtures\/lir\/asm@ instead of as a
-- change of some bytes.
--
-- The syntax is Intel: the destination comes first, and a memory operand is
-- a bracketed base and displacement.
module Aihc.Amd64.Text
  ( renderAmd64Statements,
  )
where

import Aihc.Amd64.Assemble
import Data.ByteString qualified as BS
import Data.Char (isDigit, toLower)
import Data.Int (Int64)
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)

renderAmd64Statements :: [Amd64Statement] -> Text
renderAmd64Statements statements = T.unlines (map (T.pack . statement) statements)

statement :: Amd64Statement -> String
statement value =
  case value of
    Amd64Section role -> section role
    Amd64Align alignment -> indent (".p2align " <> show alignment)
    Amd64Global symbol -> indent (".globl " <> T.unpack symbol)
    Amd64Label symbol -> T.unpack (nameText symbol) <> ":"
    Amd64LabelAfter offset symbol -> indent (".set " <> T.unpack (nameText symbol) <> ", . + " <> show offset)
    Amd64InnerLabel symbol -> T.unpack symbol <> ":"
    Amd64Quad word -> indent (".quad " <> hex (toInteger word))
    Amd64QuadSymbol symbol -> indent (".quad " <> T.unpack symbol)
    Amd64QuadSymbolAddend symbol addend -> indent (".quad " <> T.unpack symbol <> signed (toInteger addend))
    Amd64Bytes bytes -> indent (".byte " <> intercalate ", " (map (hex . toInteger) (BS.unpack bytes)))
    Amd64Code code -> indent (instruction code)

section :: SectionRole -> String
section role =
  case role of
    TextSection -> indent ".text"
    TextConstantsSection -> indent ".section .rodata.cst8"
    ReadOnlySection -> indent ".section .rodata"
    RelocatedReadOnlySection -> indent ".section .data.rel.ro,\"aw\""
    DataSection -> indent ".data"
    InfoSourcesSection -> indent ".section aihc_info_sources,\"awR\""
    NoExecuteStackSection -> indent ".section .note.GNU-stack"

indent :: String -> String
indent text = "\t" <> text

instruction :: Amd64Instruction -> String
instruction code =
  case code of
    AmdRet -> "ret"
    AmdUd2 -> "ud2"
    AmdPush register -> "push " <> reg register
    AmdPushMemory source -> "push qword ptr " <> memory source
    AmdPopMemory destination -> "pop qword ptr " <> memory destination
    AmdPop register -> "pop " <> reg register
    AmdCall target -> "call " <> T.unpack target
    AmdCallRegister register -> "call " <> reg register
    AmdJmp target -> "jmp " <> jump target
    AmdJe target -> "je " <> T.unpack (nameText target)
    AmdJne target -> "jne " <> T.unpack (nameText target)
    AmdJcc condition target -> "j" <> cond condition <> " " <> T.unpack (nameText target)
    AmdMov destination source -> "mov " <> reg destination <> ", " <> moveSource source
    AmdStore destination source -> "mov " <> memory destination <> ", " <> storeSource source
    AmdMovsxd destination source -> two "movsxd" destination source
    AmdMovsxByte destination source -> two "movsx" destination source
    AmdMovsxWord destination source -> two "movsx" destination source
    AmdMovzx destination source -> two "movzx" destination source
    AmdMovzxWord destination source -> two "movzx" destination source
    AmdLeaLabel destination target -> "lea " <> reg destination <> ", [rip + " <> T.unpack (nameText target) <> "]"
    AmdJmpSlot target -> "jmp " <> T.unpack (nameText target)
    AmdLea destination source -> "lea " <> reg destination <> ", " <> addressText source
    AmdMovGot destination symbol -> "mov " <> reg destination <> ", [rip + " <> T.unpack symbol <> "@GOTPCREL]"
    AmdAdd destination source -> binary "add" destination source
    AmdAdc destination source -> binary "adc" destination source
    AmdSub destination source -> binary "sub" destination source
    AmdAnd destination source -> binary "and" destination source
    AmdOr destination source -> binary "or" destination source
    AmdXor destination source -> binary "xor" destination source
    AmdCmp destination source -> binary "cmp" destination source
    AmdCmpMemory width place literal -> "cmp " <> widthName width <> " ptr " <> memory place <> ", " <> hex literal
    AmdCmpGot left symbol -> "cmp " <> reg left <> ", [rip + " <> T.unpack symbol <> "@GOTPCREL]"
    AmdImul destination source -> two "imul" destination source
    AmdTest destination source -> "test " <> rm destination <> ", " <> reg source
    AmdTestImmediate destination mask
      | Amd64RmRegister register <- destination -> "test " <> reg register <> ", " <> hex mask
      | otherwise -> "test dword ptr " <> rm destination <> ", " <> hex mask
    AmdShl destination -> "shl " <> rm destination <> ", cl"
    AmdShlImmediate destination count -> "shl " <> rm destination <> ", " <> show count
    AmdShrImmediate destination count -> "shr " <> rm destination <> ", " <> show count
    AmdRotate leftward width destination count -> (if leftward then "rol " else "ror ") <> rotateRegister width destination <> ", " <> maybe "cl" show count
    AmdRorx destination source count -> "rorx " <> reg destination <> ", " <> reg source <> ", " <> show count
    AmdSarImmediate destination count -> "sar " <> rm destination <> ", " <> show count
    AmdShr destination -> "shr " <> rm destination <> ", cl"
    AmdSar destination -> "sar " <> rm destination <> ", cl"
    AmdNot destination -> "not " <> rm destination
    AmdNeg destination -> "neg " <> rm destination
    AmdMul source -> "mul " <> rm source
    AmdDiv source -> "div " <> rm source
    AmdIdiv source -> "idiv " <> rm source
    AmdImulWide source -> "imul " <> rm source
    AmdCqo -> "cqo"
    AmdSet condition destination -> "set" <> cond condition <> " " <> rm destination
    AmdRetImm bytes -> "ret " <> show bytes
    AmdCmov condition destination source -> "cmov" <> cond condition <> " " <> reg destination <> ", " <> rm source
    AmdStoreByte destination source -> "mov " <> memory destination <> ", " <> reg source
    AmdStoreWord destination source -> "mov " <> memory destination <> ", " <> reg source
    AmdMovqToXmm destination source -> "movq " <> xmm destination <> ", " <> reg source
    AmdMovqFromXmm destination source -> "movq " <> reg destination <> ", " <> xmm source
    AmdMovdToXmm destination source -> "movd " <> xmm destination <> ", " <> reg source
    AmdMovdFromXmm destination source -> "movd " <> reg destination <> ", " <> xmm source
    AmdFma wide destination source addend ->
      (if wide then "vfmadd213sd " else "vfmadd213ss ") <> xmm destination <> ", " <> xmm source <> ", " <> xmm addend
    AmdSse operation wide destination source ->
      sseName operation wide <> " " <> xmm destination <> ", " <> xmm source
    AmdAtomic op width destination source ->
      atomicName op <> " " <> widthName width <> " ptr " <> memory destination <> ", " <> sizedRegister width source
    AmdMfence -> "mfence"
    AmdUcomis wide left right ->
      (if wide then "ucomisd " else "ucomiss ") <> xmm left <> ", " <> xmm right
    AmdCvtsi2s wide destination source ->
      (if wide then "cvtsi2sd " else "cvtsi2ss ") <> xmm destination <> ", " <> reg source
    AmdCvtts2si wide destination source ->
      (if wide then "cvttsd2si " else "cvttss2si ") <> reg destination <> ", " <> xmm source
    AmdBitCount operation destination source -> two (bitCountName operation) destination source
    AmdBitScan operation destination source -> two (if operation == AmdBsf then "bsf" else "bsr") destination source
    AmdMulx high low source -> "mulx " <> reg high <> ", " <> reg low <> ", " <> reg source
    AmdBmi2 operation destination source mask ->
      bmi2Name operation <> " " <> reg destination <> ", " <> reg source <> ", " <> reg mask
  where
    two name destination source = name <> " " <> reg destination <> ", " <> rm source
    binary name destination source = name <> " " <> rm destination <> ", " <> binarySource source

sseName :: Amd64SseOp -> Bool -> String
sseName operation wide =
  case operation of
    SseAdd -> "add" <> suffix
    SseSub -> "sub" <> suffix
    SseMul -> "mul" <> suffix
    SseDiv -> "div" <> suffix
    SseSqrt -> "sqrt" <> suffix
    -- The flag gives the source width for this conversion.
    SseConvertWidth -> if wide then "cvtsd2ss" else "cvtss2sd"
  where
    suffix = if wide then "sd" else "ss"

bmi2Name :: Amd64Bmi2Op -> String
bmi2Name operation =
  case operation of
    AmdPdep -> "pdep"
    AmdPext -> "pext"

bitCountName :: Amd64BitCountOp -> String
bitCountName operation =
  case operation of
    AmdPopcnt -> "popcnt"
    AmdLzcnt -> "lzcnt"
    AmdTzcnt -> "tzcnt"

reg :: Amd64Register -> String
reg = map toLower . show

atomicName :: Amd64AtomicOp -> String
atomicName op =
  case op of
    AmdCmpxchg -> "lock cmpxchg"
    AmdXchg -> "xchg"
    AmdXadd -> "lock xadd"

widthName :: Int -> String
widthName width =
  case width of
    1 -> "byte"
    2 -> "word"
    4 -> "dword"
    _ -> "qword"

-- | The name of the part of a 64-bit register that an operation of the
-- given width in bytes uses.
sizedRegister :: Int -> Amd64Register -> String
sizedRegister width register =
  case (reg register, width) of
    (name@('r' : digit : _), _) | isDigit digit -> name <> numberedSuffix
    (name, 8) -> name
    ('r' : rest, 4) -> 'e' : rest
    ('r' : rest, 2) -> rest
    ("rax", _) -> "al"
    ("rcx", _) -> "cl"
    ("rdx", _) -> "dl"
    ("rbx", _) -> "bl"
    ('r' : rest, _) -> rest <> "l"
    (name, _) -> name
  where
    numberedSuffix =
      case width of
        1 -> "b"
        2 -> "w"
        4 -> "d"
        _ -> ""

xmm :: Int -> String
xmm index = "xmm" <> show index

rm :: Amd64Rm -> String
rm operand =
  case operand of
    Amd64RmRegister register -> reg register
    Amd64RmMemory place -> memory place

memory :: Amd64Memory -> String
memory (Amd64Memory base displacement) = "[" <> reg base <> offsetText displacement <> "]"
memory (Amd64IndexedMemory base index count displacement) =
  "[" <> reg base <> " + " <> reg index <> (if count == 0 then "" else "*" <> show ((2 :: Int) ^ count)) <> offsetText displacement <> "]"

addressText :: Amd64Address -> String
addressText target =
  case target of
    Amd64MemoryAddress place -> memory place
    Amd64RipAddress symbol -> "[rip + " <> T.unpack symbol <> "]"

moveSource :: Amd64MoveSource -> String
moveSource source =
  case source of
    Amd64MoveRegister register -> reg register
    Amd64MoveMemory place -> memory place
    Amd64MoveImmediate literal -> hex literal

storeSource :: Amd64StoreSource -> String
storeSource source =
  case source of
    Amd64StoreRegister register -> reg register
    Amd64StoreImmediate literal -> hex literal

binarySource :: Amd64BinarySource -> String
binarySource source =
  case source of
    Amd64BinaryRegister register -> reg register
    Amd64BinaryImmediate literal -> hex literal
    Amd64BinaryMemory place -> memory place

jump :: Amd64JumpTarget -> String
jump target =
  case target of
    Amd64JumpLabel label -> T.unpack (nameText label)
    Amd64JumpRegister register -> reg register

offsetText :: Int64 -> String
offsetText displacement
  | displacement == 0 = ""
  | displacement < 0 = " - " <> show (negate displacement)
  | otherwise = " + " <> show displacement

signed :: Integer -> String
signed addend
  | addend < 0 = " - " <> show (negate addend)
  | otherwise = " + " <> show addend

hex :: Integer -> String
hex literal
  | literal < 0 = "-0x" <> showHex (negate literal) ""
  | otherwise = "0x" <> showHex literal ""

cond :: Amd64Condition -> String
cond condition =
  case condition of
    AmdOverflow -> "o"
    AmdNotOverflow -> "no"
    AmdCarry -> "c"
    AmdBelow -> "b"
    AmdAboveOrEqual -> "ae"
    AmdEqual -> "e"
    AmdNotEqual -> "ne"
    AmdBelowOrEqual -> "be"
    AmdAbove -> "a"
    AmdLess -> "l"
    AmdGreaterOrEqual -> "ge"
    AmdLessOrEqual -> "le"
    AmdGreater -> "g"
    AmdSign -> "s"
    AmdNotSign -> "ns"
    AmdParity -> "p"
    AmdNotParity -> "np"

rotateRegister :: Int -> Amd64Register -> String
rotateRegister width register
  | width /= 16 = reg register
  | otherwise = case register of
      RAX -> "ax"
      RCX -> "cx"
      RDX -> "dx"
      RBX -> "bx"
      RSP -> "sp"
      RBP -> "bp"
      RSI -> "si"
      RDI -> "di"
      _ -> reg register <> "w"
