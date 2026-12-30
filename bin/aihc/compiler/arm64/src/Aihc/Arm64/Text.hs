{-# LANGUAGE OverloadedStrings #-}

-- | Render the ARM64 statements of a compiled module as assembly text.
--
-- The object writer needs no text, so nothing in the compiler depends on this
-- module. It exists so that a test can read the code a backend produces, and
-- so that a change of instruction selection or of register allocation shows
-- up as a diff of the fixtures in @Test\/Fixtures\/lir\/asm@ instead of as a
-- change of some bytes.
module Aihc.Arm64.Text
  ( renderArm64Statements,
  )
where

import Aihc.Arm64.Assemble
import Data.ByteString qualified as BS
import Data.Char (toLower)
import Data.Int (Int64)
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as T
import Numeric (showHex)

renderArm64Statements :: [Arm64Statement] -> Text
renderArm64Statements statements = T.unlines (map (T.pack . statement) statements)

statement :: Arm64Statement -> String
statement value =
  case value of
    Arm64Section role -> section role
    Arm64Align alignment -> indent (".p2align " <> show alignment)
    Arm64Global symbol -> indent (".globl " <> T.unpack symbol)
    Arm64Label symbol -> T.unpack (nameText symbol) <> ":"
    Arm64LabelAfter offset symbol -> indent (".set " <> T.unpack (nameText symbol) <> ", . + " <> show offset)
    Arm64InnerLabel symbol -> T.unpack symbol <> ":"
    Arm64Quad word -> indent (".quad " <> hex (toInteger word))
    Arm64Word width word -> indent ("." <> widthDirective width <> " " <> hex (toInteger word))
    Arm64QuadSymbol symbol -> indent (".quad " <> T.unpack symbol)
    Arm64QuadSymbolAddend symbol addend -> indent (".quad " <> T.unpack symbol <> signed (toInteger addend))
    Arm64Distance symbol base -> indent (".long " <> T.unpack symbol <> " - " <> T.unpack base)
    Arm64Bytes bytes -> indent (".byte " <> intercalate ", " (map (hex . toInteger) (BS.unpack bytes)))
    Arm64AtomicCode code -> indent (instruction code)
    Arm64Code code -> indent (instruction code)

section :: SectionRole -> String
section role =
  case role of
    TextSection -> indent ".text"
    TextConstantsSection -> indent ".section __TEXT,__const"
    ReadOnlySection -> indent ".section __TEXT,__const"
    RelocatedReadOnlySection -> indent ".section __TEXT,__const"
    DataSection -> indent ".data"
    InfoSourcesSection -> indent ".section __DATA,__aihc_info_src,regular,no_dead_strip"
    NoExecuteStackSection -> indent ".section __DATA,__nx_stack"

widthDirective :: Int -> String
widthDirective width =
  case width of
    1 -> "byte"
    2 -> "hword"
    4 -> "word"
    _ -> "quad"

indent :: String -> String
indent text = "\t" <> text

instruction :: Arm64Instruction -> String
instruction code =
  case code of
    ArmRet -> "ret"
    ArmBrk value -> "brk #" <> show value
    ArmBr register -> "br " <> reg register
    ArmBlr register -> "blr " <> reg register
    ArmB target -> "b " <> T.unpack (nameText target)
    ArmBl target -> "bl " <> T.unpack target
    ArmBCond condition target -> "b." <> cond condition <> " " <> T.unpack (nameText target)
    ArmTbz nonzero register bit target -> (if nonzero then "tbnz " else "tbz ") <> reg register <> ", #" <> show bit <> ", " <> T.unpack (nameText target)
    ArmCbz register target -> "cbz " <> reg register <> ", " <> T.unpack (nameText target)
    ArmCbnz register target -> "cbnz " <> reg register <> ", " <> T.unpack (nameText target)
    ArmAdr register target -> "adr " <> reg register <> ", " <> T.unpack (nameText target)
    ArmAdrp register target -> "adrp " <> reg register <> ", " <> T.unpack target <> "@PAGE"
    ArmAdrpGot register target -> "adrp " <> reg register <> ", " <> T.unpack target <> "@GOTPAGE"
    ArmAddPageOffset destination source target ->
      "add " <> reg destination <> ", " <> reg source <> ", " <> T.unpack target <> "@PAGEOFF"
    ArmLdrGotPageOffset destination source target ->
      "ldr " <> reg destination <> ", [" <> reg source <> ", " <> T.unpack target <> "@GOTPAGEOFF]"
    ArmMov destination source -> "mov " <> reg destination <> ", " <> valueText source
    ArmLdr register target -> access "ldr" "ldur" register target <> " " <> reg register <> ", " <> address target
    ArmLdrImmediate register literal -> "ldr " <> reg register <> ", =" <> hex literal
    ArmStr register target -> access "str" "stur" register target <> " " <> reg register <> ", " <> address target
    ArmLdp first second target -> "ldp " <> reg first <> ", " <> reg second <> ", " <> address target
    ArmStp first second target -> "stp " <> reg first <> ", " <> reg second <> ", " <> address target
    ArmAdd destination source operand -> arithmetic "add" destination source operand
    ArmAdds destination source operand -> arithmetic "adds" destination source operand
    ArmSub destination source operand -> arithmetic "sub" destination source operand
    ArmSubs destination source operand -> arithmetic "subs" destination source operand
    ArmCmp register operand -> "cmp " <> reg register <> ", " <> valueText operand
    ArmCmn register operand -> "cmn " <> reg register <> ", " <> valueText operand
    ArmAnd destination source operand -> logical "and" destination source operand
    ArmOrr destination source operand -> logical "orr" destination source operand
    ArmEor destination source operand -> logical "eor" destination source operand
    ArmTst register operand -> "tst " <> reg register <> ", " <> logicalValue register operand
    ArmMvn destination source -> "mvn " <> reg destination <> ", " <> reg source
    ArmMul destination left right -> three "mul" destination left right
    ArmUmulh destination left right -> three "umulh" destination left right
    ArmSmulh destination left right -> three "smulh" destination left right
    ArmUdiv destination left right -> three "udiv" destination left right
    ArmSdiv destination left right -> three "sdiv" destination left right
    ArmMadd destination left right addend ->
      "madd " <> reg destination <> ", " <> reg left <> ", " <> reg right <> ", " <> reg addend
    ArmMsub destination left right addend ->
      "msub " <> reg destination <> ", " <> reg left <> ", " <> reg right <> ", " <> reg addend
    ArmLsl destination source count -> shifted "lsl" destination source count
    ArmLsr destination source count -> shifted "lsr" destination source count
    ArmRor destination source count -> shifted "ror" destination source count
    ArmAndRotate destination left right count -> three "and" destination left right <> ", ror #" <> show count
    ArmOrrRotate destination left right count -> three "orr" destination left right <> ", ror #" <> show count
    ArmEorRotate destination left right count -> three "eor" destination left right <> ", ror #" <> show count
    ArmAsr destination source count -> shifted "asr" destination source count
    ArmCset destination condition -> "cset " <> reg destination <> ", " <> cond condition
    ArmAddShifted destination left right count -> three "add" destination left right <> ", lsl #" <> show count
    ArmLdrIndexed size value base index scaled ->
      let name = case size of
            1 -> "ldrb"
            2 -> "ldrh"
            _ -> "ldr"
          value' = if size == 8 then value else wordName value
          scale = if scaled then ", lsl #" <> show (length (takeWhile (< size) (iterate (* 2) 1))) else ""
       in name <> " " <> reg value' <> ", [" <> reg base <> ", " <> reg index <> scale <> "]"
    ArmCinc destination source condition -> "cinc " <> reg destination <> ", " <> reg source <> ", " <> cond condition
    ArmCsinv destination left right condition -> conditional "csinv" destination left right condition
    ArmCsel destination left right condition -> conditional "csel" destination left right condition
    ArmSxtw destination source -> "sxtw " <> reg destination <> ", " <> reg (wordName source)
    ArmSxtb destination source -> "sxtb " <> reg destination <> ", " <> reg (wordName source)
    ArmSxth destination source -> "sxth " <> reg destination <> ", " <> reg (wordName source)
    ArmClz destination source -> "clz " <> reg destination <> ", " <> reg source
    ArmRbit destination source -> "rbit " <> reg destination <> ", " <> reg source
    ArmAndMask destination source bits ->
      "and " <> reg destination <> ", " <> reg source <> ", #" <> hex (2 ^ bits - 1)
    ArmCnt destination source -> "cnt v" <> show destination <> ".8b, v" <> show source <> ".8b"
    ArmAddv destination source -> "addv b" <> show destination <> ", v" <> show source <> ".8b"
    ArmFmovToFloat wide float general ->
      "fmov " <> float' wide float <> ", " <> reg general
    ArmFmovFromFloat wide general float ->
      "fmov " <> reg general <> ", " <> float' wide float
    ArmFloat operation wide destination left right ->
      case operation of
        ArmFNeg -> unaryFloat "fneg" wide destination left
        ArmFAbs -> unaryFloat "fabs" wide destination left
        ArmFSqrt -> unaryFloat "fsqrt" wide destination left
        ArmFAdd -> binaryFloat "fadd" wide destination left right
        ArmFSub -> binaryFloat "fsub" wide destination left right
        ArmFMul -> binaryFloat "fmul" wide destination left right
        ArmFDiv -> binaryFloat "fdiv" wide destination left right
    ArmFmadd wide destination left right addend ->
      "fmadd " <> float' wide destination <> ", " <> float' wide left <> ", " <> float' wide right <> ", " <> float' wide addend
    ArmFcmp wide left right -> "fcmp " <> float' wide left <> ", " <> float' wide right
    ArmFcvt wide destination source ->
      "fcvt " <> float' wide destination <> ", " <> float' (not wide) source
    ArmScvtf wide destination source -> "scvtf " <> float' wide destination <> ", " <> reg source
    ArmUcvtf wide destination source -> "ucvtf " <> float' wide destination <> ", " <> reg source
    ArmFcvtzs wide destination source -> "fcvtzs " <> reg destination <> ", " <> float' wide source
    ArmFcvtzu wide destination source -> "fcvtzu " <> reg destination <> ", " <> float' wide source
    ArmLdrb destination base offset -> narrow 1 "ldrb" "ldurb" destination base offset
    ArmLdrh destination base offset -> narrow 2 "ldrh" "ldurh" destination base offset
    ArmStrb source base offset -> narrow 1 "strb" "sturb" source base offset
    ArmStrh source base offset -> narrow 2 "strh" "sturh" source base offset
    ArmAtomic op size acquire release source result base ->
      let name = case op of
            ArmSwp -> "swp"
            ArmLdadd -> "ldadd"
            ArmLdset -> "ldset"
       in name <> ordered acquire release size <> " " <> sized size source <> ", " <> sized size result <> ", [" <> reg base <> "]"
    ArmCas size acquire release expected replacement base ->
      "cas" <> ordered acquire release size <> " " <> sized size expected <> ", " <> sized size replacement <> ", [" <> reg base <> "]"
    ArmExclusiveAtomic op size acquire release source result base new status ->
      let compute name = [name <> " " <> sized size new <> ", " <> sized size result <> ", " <> sized size source]
          (update, stored) = case op of
            ArmSwp -> ([], source)
            ArmLdadd -> (compute "add", new)
            ArmLdset -> (compute "orr", new)
       in intercalate "\n\t" ([exclusiveLoad size acquire result base] <> update <> [exclusiveStore size release status stored base, "cbnz " <> reg (wordName status) <> ", . - " <> show (4 * (length update + 2))])
    ArmExclusiveCas size acquire release expected replacement result base status ->
      intercalate
        "\n\t"
        [ exclusiveLoad size acquire result base,
          "eor " <> sized size status <> ", " <> sized size result <> ", " <> sized size expected,
          "cbnz " <> sized size status <> ", . + 12",
          exclusiveStore size release status replacement base,
          "cbnz " <> reg (wordName status) <> ", . - 16"
        ]
    ArmLdar size value base -> "ldar" <> sizeSuffix size <> " " <> sized size value <> ", [" <> reg base <> "]"
    ArmStlr size value base -> "stlr" <> sizeSuffix size <> " " <> sized size value <> ", [" <> reg base <> "]"
    ArmDmb loadsOnly -> if loadsOnly then "dmb ishld" else "dmb ish"
  where
    ordered acquire release size = ['a' | acquire] <> ['l' | release] <> sizeSuffix size
    exclusiveLoad size acquire result base =
      "ld" <> ['a' | acquire] <> "xr" <> sizeSuffix size <> " " <> sized size result <> ", [" <> reg base <> "]"
    exclusiveStore size release status value' base =
      "st" <> ['l' | release] <> "xr" <> sizeSuffix size <> " " <> reg (wordName status) <> ", " <> sized size value' <> ", [" <> reg base <> "]"
    sizeSuffix size =
      case size of
        1 -> "b"
        2 -> "h"
        _ -> ""
    sized size register = reg (if size == 8 then register else wordName register)
    arithmetic name destination source operand =
      name <> " " <> reg destination <> ", " <> reg source <> ", " <> valueText operand
    logical name destination source operand =
      name <> " " <> reg destination <> ", " <> reg source <> ", " <> logicalValue destination operand
    three name destination left right =
      name <> " " <> reg destination <> ", " <> reg left <> ", " <> reg right
    shifted name destination source count =
      name <> " " <> reg destination <> ", " <> reg source <> ", " <> shift count
    conditional name destination left right condition =
      name <> " " <> reg destination <> ", " <> reg left <> ", " <> reg right <> ", " <> cond condition
    unaryFloat name wide destination source =
      name <> " " <> float' wide destination <> ", " <> float' wide source
    binaryFloat name wide destination left right =
      name <> " " <> float' wide destination <> ", " <> float' wide left <> ", " <> float' wide right
    access scaled unscaled register target = case target of
      Arm64Offset _ offset | unscaledOffset (if register == XZR || wordName register /= register then 8 else 4) offset -> unscaled
      _ -> scaled
    narrow size scaled unscaled register base offset =
      (if unscaledOffset size offset then unscaled else scaled) <> " " <> reg register <> ", [" <> reg base <> offsetText offset <> "]"

-- | The 32-bit name of a register, which the sign-extending instructions read.
wordName :: Arm64Register -> Arm64Register
wordName register
  | register >= X0 && register <= X30 = toEnum (fromEnum register - fromEnum X0 + fromEnum W0)
  | otherwise = register

reg :: Arm64Register -> String
reg = map toLower . show

float' :: Bool -> Int -> String
float' wide index = (if wide then "d" else "s") <> show index

valueText :: Arm64Value -> String
valueText operand =
  case operand of
    Arm64RegisterValue register -> reg register
    Arm64ImmediateValue literal -> "#" <> show literal

-- | A logical immediate reads best as the bits of the register width.
logicalValue :: Arm64Register -> Arm64Value -> String
logicalValue register operand =
  case operand of
    Arm64ImmediateValue literal -> "#" <> hex (literal `mod` (2 ^ width))
    _ -> valueText operand
  where
    width :: Int
    width = if register >= W0 && register <= W30 || register == WZR then 32 else 64

shift :: Arm64Shift -> String
shift count =
  case count of
    Arm64RegisterShift register -> reg register
    Arm64ImmediateShift amount -> "#" <> show (toInteger amount :: Integer)

address :: Arm64Address -> String
address target =
  case target of
    Arm64Offset base offset -> "[" <> reg base <> offsetText offset <> "]"
    Arm64PreIndex base offset -> "[" <> reg base <> offsetText offset <> "]!"
    Arm64PostIndex base offset -> "[" <> reg base <> "], #" <> show offset

offsetText :: Int64 -> String
offsetText offset
  | offset == 0 = ""
  | otherwise = ", #" <> show offset

signed :: Integer -> String
signed addend
  | addend < 0 = " - " <> show (negate addend)
  | otherwise = " + " <> show addend

hex :: Integer -> String
hex literal
  | literal < 0 = "-0x" <> showHex (negate literal) ""
  | otherwise = "0x" <> showHex literal ""

cond :: Arm64Condition -> String
cond condition = map toLower (drop (length ("Arm" :: String)) (show condition))
