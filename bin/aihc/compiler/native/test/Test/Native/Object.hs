{-# LANGUAGE OverloadedStrings #-}

-- | The names an object file publishes.
module Test.Native.Object (tests) where

import Aihc.Amd64.Assemble qualified as Amd64
import Aihc.Arm64.Assemble qualified as Arm64
import Aihc.Native (Amd64Level (..), NativeTarget (..), PositionIndependence (..), backendCompiler, executableLinkArguments, hostNativeTarget)
import Aihc.Native.Load (loadUndefinedNames, readLoadObject)
import Control.Monad (when)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Data.Word (Word32)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | A name this object defines and does not export. Only the relocation
-- beside it names it, so the object writer is free to number it instead.
privateName :: Text
privateName = "aihc_f_aihc_entry___sfIntegralCSUSeconds__uthunk"

-- | A name another object matches against, which must survive intact.
exportedName :: Text
exportedName = "aihc_base_4_21_2_0_hash_Foreign_C_Types_CSUSeconds"

-- | A name this object leaves to the linker, which must survive intact.
undefinedName :: Text
undefinedName = "aihc_base_4_21_2_0_hash_GHC_Real_toInteger"

-- | An object that defines both names and points an absolute relocation at
-- each. 'Absolute64' is the kind the assembler cannot patch in place, so
-- every target here reaches the symbol table.
assembled :: (Show error) => Either error BL.ByteString -> IO ByteString
assembled result =
  case result of
    Left failure -> assertFailure ("the object failed to assemble: " <> show failure)
    Right bytes -> pure (BL.toStrict bytes)

machO :: IO ByteString
machO =
  assembled . Arm64.assembleMachO $
    [ Arm64.arm64Section Arm64.DataSection,
      Arm64.arm64Label privateName,
      Arm64.arm64Quad 0,
      Arm64.arm64Global exportedName,
      Arm64.arm64Label exportedName,
      Arm64.arm64QuadSymbol privateName,
      Arm64.arm64QuadSymbol undefinedName
    ]

elf :: IO ByteString
elf =
  assembled . Amd64.assembleElf $
    [ Amd64.amd64Section Amd64.DataSection,
      Amd64.amd64Label privateName,
      Amd64.amd64Quad 0,
      Amd64.amd64Global exportedName,
      Amd64.amd64Label exportedName,
      Amd64.amd64QuadSymbol privateName,
      Amd64.amd64QuadSymbol undefinedName
    ]

contains :: Text -> ByteString -> Bool
contains name object = Text.encodeUtf8 name `BS.isInfixOf` object

format :: String -> IO ByteString -> TestTree
format name object =
  testGroup
    name
    [ testCase "a private name is not written" $ do
        bytes <- object
        assertBool "the private name is still in the object" (not (contains privateName bytes)),
      testCase "an exported name is written" $ do
        bytes <- object
        assertBool "the exported name is missing" (contains exportedName bytes),
      testCase "an undefined name is written" $ do
        bytes <- object
        assertBool "the undefined name is missing" (contains undefinedName bytes)
    ]

-- | Filler code that a jump goes over.
filler :: Int -> Amd64.Amd64Statement
filler count = Amd64.amd64Bytes (BS.replicate count 0xcc)

local :: Int -> Amd64.Name
local identifier = Amd64.LocalName identifier "jump"

jumpTo :: Int -> Amd64.Amd64Statement
jumpTo = Amd64.amd64Instruction . Amd64.AmdJmp . Amd64.Amd64JumpLabel . local

-- | Jumps at the limits of a signed byte displacement. The outer jump of
-- the last pair reaches its label only when the inner jump is short too.
jumps :: IO ByteString
jumps =
  assembled . Amd64.assembleElf $
    [ Amd64.amd64Section Amd64.TextSection,
      jumpTo 0,
      filler 127,
      Amd64.Amd64Label (local 0),
      Amd64.amd64Instruction (Amd64.AmdJcc Amd64.AmdEqual (local 1)),
      filler 128,
      Amd64.Amd64Label (local 1),
      Amd64.Amd64Label (local 2),
      filler 126,
      jumpTo 2,
      jumpTo 3,
      jumpTo 4,
      filler 125,
      Amd64.Amd64Label (local 4),
      Amd64.Amd64Label (local 3),
      Amd64.amd64Instruction Amd64.AmdRet
    ]

-- | The jumps a seal makes short, and those it keeps long.
shortJumps :: TestTree
shortJumps =
  testGroup
    "short jumps"
    [ check "a forward jump of 127 bytes is short" (BS.pack [0xeb, 0x7f] <> BS.replicate 127 0xcc <> BS.pack [0x0f, 0x84]),
      check "a backward jump of 128 bytes is short" (BS.replicate 126 0xcc <> BS.pack [0xeb, 0x80]),
      check "a jump over a short jump is short" (BS.pack [0xeb, 0x80, 0xeb, 0x7f, 0xeb, 0x7d] <> BS.replicate 125 0xcc <> BS.pack [0xc3])
    ]
  where
    check name expected = testCase name $ do
      bytes <- jumps
      assertBool "the object does not hold the expected code" (expected `BS.isInfixOf` bytes)

-- | The defect is a bit branch outside its signed 14-bit word range.
-- These object bytes also check the polarity and the high bit number.
bitBranches :: TestTree
bitBranches =
  testGroup
    "ARM64 bit branches"
    [ check "the largest forward displacement uses one instruction" False False Arm64.X0 0 32760 [0x3603ffe0],
      check "the first larger forward displacement uses two instructions" False False Arm64.X0 0 32764 [0x37000040, 0x14002000],
      check "the smallest backward displacement uses one instruction" True False Arm64.X0 0 32768 [0x36040000],
      check "a smaller backward displacement uses two instructions" True False Arm64.X0 0 32772 [0x37000040, 0x17ffdffe],
      check "bit 63 and nonzero polarity survive relaxation" False True Arm64.X3 63 0 [0xb7f80023],
      testCase "a relocation follows new alignment padding" $ do
        let target = Arm64.LocalName 0 "aligned"
        bytes <-
          assembled . Arm64.assembleMachO $
            [ Arm64.arm64Section Arm64.TextSection,
              Arm64.arm64Instruction (Arm64.ArmTbz False Arm64.X0 0 target),
              Arm64.arm64Align 3,
              Arm64.Arm64Label target,
              Arm64.arm64QuadSymbol undefinedName
            ]
        -- The short branch needs four padding bytes before the pointer.
        -- Its only relocation must name byte eight of the text section.
        assertBool "the relocation did not move past the padding" (wordsBytes [8, 0x0e000000] `BS.isInfixOf` bytes)
    ]
  where
    check name backward nonzero register bit count expected = testCase name $ do
      let target = Arm64.LocalName 0 "target"
          branch = Arm64.arm64Instruction (Arm64.ArmTbz nonzero register bit target)
          label = Arm64.Arm64Label target
          gap = Arm64.arm64Bytes (BS.replicate count 0xcc)
          body = if backward then [label, gap, branch] else [branch, gap, label]
      bytes <- assembled (Arm64.assembleMachO (Arm64.arm64Section Arm64.TextSection : body))
      assertBool "the object has incorrect bit branch bytes" (wordsBytes expected `BS.isInfixOf` bytes)

wordsBytes :: [Word32] -> ByteString
wordsBytes = BS.pack . concatMap (\word -> [fromIntegral (word `shiftR` shift) | shift <- [0, 8, 16, 24]])

-- | The defect is a conditional branch outside its signed 19-bit word
-- range, such as a branch in a function of more than 1 MiB of code. The
-- inverse test then skips an unconditional branch.
conditionalBranches :: TestTree
conditionalBranches =
  testGroup
    "ARM64 conditional branches"
    [ check "a forward b.eq of 1 MiB uses an inverse b.ne and a b" False (Arm64.ArmBCond Arm64.ArmEq) 1048572 [0x54000041, 0x14040000],
      check "a backward cbnz of more than 1 MiB uses an inverse cbz and a b" True (Arm64.ArmCbnz Arm64.W3) 1048580 [0x34000043, 0x17fbfffe]
    ]
  where
    check name backward instruction count expected = testCase name $ do
      let target = Arm64.LocalName 0 "target"
          branch = Arm64.arm64Instruction (instruction target)
          label = Arm64.Arm64Label target
          gap = Arm64.arm64Bytes (BS.replicate count 0xcc)
          body = if backward then [label, gap, branch] else [branch, gap, label]
      bytes <- assembled (Arm64.assembleMachO (Arm64.arm64Section Arm64.TextSection : body))
      assertBool "the object has incorrect conditional branch bytes" (wordsBytes expected `BS.isInfixOf` bytes)

-- | The defect is an incorrect word for an offset that the scaled form of
-- a memory instruction cannot hold. The expected words are from the LLVM
-- assembler.
unscaledOffsets :: TestTree
unscaledOffsets =
  testCase "ARM64 memory instructions encode unscaled offsets" $ do
    bytes <- assembled (Arm64.assembleMachO (Arm64.arm64Section Arm64.TextSection : map (Arm64.arm64Instruction . fst) accesses))
    assertBool "the object has incorrect memory instruction bytes" (wordsBytes (map snd accesses) `BS.isInfixOf` bytes)
  where
    accesses =
      [ (Arm64.ArmLdr Arm64.X8 (Arm64.Arm64Offset Arm64.X19 7), 0xf8407268),
        (Arm64.ArmLdr Arm64.W9 (Arm64.Arm64Offset Arm64.X19 (-3)), 0xb85fd269),
        (Arm64.ArmLdrh Arm64.W10 Arm64.X19 1, 0x7840126a),
        (Arm64.ArmLdrb Arm64.W19 Arm64.X19 (-256), 0x38500273),
        (Arm64.ArmStr Arm64.X8 (Arm64.Arm64Offset Arm64.X20 (-1)), 0xf81ff288),
        (Arm64.ArmStr Arm64.W9 (Arm64.Arm64Offset Arm64.X20 255), 0xb80ff289),
        (Arm64.ArmStrh Arm64.W10 Arm64.X20 (-7), 0x781f928a),
        (Arm64.ArmStrb Arm64.W19 Arm64.X20 (-2), 0x381fe293)
      ]

-- | The defect is a static object with a pointer tag whose atom starts at
-- the tagged symbol. The linker then moves the header away from the object.
-- The expected bytes are the ends of the two symbol table entries.
taggedAtom :: TestTree
taggedAtom =
  testCase "a Mach-O symbol with a pointer tag is inside the atom of its object" $ do
    bytes <-
      assembled . Arm64.assembleMachO $
        [ Arm64.arm64Section Arm64.DataSection,
          Arm64.arm64Quad 0,
          Arm64.arm64Global exportedName,
          Arm64.Arm64LabelAfter 3 (Arm64.SymbolName exportedName),
          Arm64.arm64Quad 0
        ]
    assertBool "no private symbol starts the atom" (BS.pack [0x0e, 1, 0, 0, 8, 0, 0, 0, 0, 0, 0, 0] `BS.isInfixOf` bytes)
    assertBool "the tagged symbol starts an atom" (BS.pack [0x0f, 1, 0, 2, 11, 0, 0, 0, 0, 0, 0, 0] `BS.isInfixOf` bytes)

-- | The defect is a static object whose tagged symbol is in the relocated
-- header word. The linker @ld64@ then damages the header.
taggedRelocation :: TestTree
taggedRelocation =
  testCase "the Mach-O writer refuses a pointer tag in a relocated word" $
    case Arm64.assembleMachO
      [ Arm64.arm64Section Arm64.DataSection,
        Arm64.Arm64LabelAfter 3 (Arm64.SymbolName exportedName),
        Arm64.arm64QuadSymbol undefinedName
      ] of
      Left _ -> pure ()
      Right _ -> assertFailure "the writer made the object"

-- | The defect is a limit on the sections of one ELF object. Past it,
-- neighbouring atoms shared one section, so the linker kept an atom that
-- nothing reaches together with its neighbour. The object has 33,000 atoms
-- of data, each with a relocation, thus more than 65,279 sections. The
-- program reaches only the atom in the middle.
manyAtoms :: TestTree
manyAtoms =
  testCase "the linker removes each dead atom of an ELF object with many atoms" $ do
    bytes <- assembled (Amd64.assembleElf (code <> concatMap atom [1 .. 33000]))
    object <- either (assertFailure . T.unpack) pure (readLoadObject bytes)
    assertEqual "the undefined names that the loader reads" [undefinedName] (loadUndefinedNames object)
    when (hostNativeTarget == Just (LinuxAmd64 Amd64Modern)) $
      withSystemTempDirectory "aihc-many-atoms" $ \directory -> do
        let input = directory </> "atoms.o"
            output = directory </> "atoms"
        BS.writeFile input bytes
        (compiler, arguments) <- backendCompiler (LinuxAmd64 Amd64Modern)
        callProcess compiler (arguments <> executableLinkArguments PositionIndependent (LinuxAmd64 Amd64Modern) <> [input, "-Wl,--defsym=" <> T.unpack undefinedName <> "=0", "-o", output])
        executable <- BS.readFile output
        assertBool "the atom that the program reaches is missing" ("live atom" `BS.isInfixOf` executable)
        assertBool "an atom that nothing reaches is in the executable" (not ("dead atom" `BS.isInfixOf` executable))
  where
    code =
      [ Amd64.amd64Section Amd64.NoExecuteStackSection,
        Amd64.amd64Section Amd64.TextSection,
        Amd64.amd64Global "main",
        Amd64.amd64Label "main",
        Amd64.amd64Instruction (Amd64.AmdMovGot Amd64.RAX (atomName middle)),
        Amd64.amd64Instruction Amd64.AmdRet,
        Amd64.amd64Section Amd64.DataSection
      ]
    middle = 16500 :: Int
    atomName index = "atom" <> T.pack (show index)
    atom index =
      [ Amd64.amd64Label (atomName index),
        Amd64.amd64Bytes (if index == middle then "live atom" else "dead atom"),
        Amd64.amd64QuadSymbol undefinedName
      ]

-- | The defect is a file that ends too early. The symbol table starts at a
-- multiple of 8 bytes, but the padding before it was missing when the
-- object had no relocations. The code here is one byte long.
noRelocations :: TestTree
noRelocations =
  testCase "an ELF object without relocations is complete" $ do
    bytes <- assembled (Amd64.assembleElf [Amd64.amd64Section Amd64.TextSection, Amd64.amd64Instruction Amd64.AmdRet])
    object <- either (assertFailure . T.unpack) pure (readLoadObject bytes)
    assertEqual "the undefined names that the loader reads" [] (loadUndefinedNames object)

tests :: TestTree
tests = testGroup "object symbols" [format "mach-o" machO, format "elf" elf, shortJumps, bitBranches, conditionalBranches, unscaledOffsets, taggedAtom, taggedRelocation, manyAtoms, noRelocations]
