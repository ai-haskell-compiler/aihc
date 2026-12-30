{-# LANGUAGE OverloadedStrings #-}

-- | The loader of the native engine of the repl puts an object at an
-- address and applies its relocations. These tests load objects of the
-- object writers far from the symbols that they name. The test reads
-- the instructions of the result and follows them to their targets.
module Test.Native.Load (tests) where

import Aihc.Amd64.Assemble qualified as Amd64
import Aihc.Arm64.Assemble qualified as Arm64
import Aihc.Native.Load
import Data.Bits (complement, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Int (Int32, Int64)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sort)
import Data.Text (Text)
import Data.Word (Word32, Word64)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
  testGroup
    "load"
    [ testCase "an ARM64 object reaches far symbols through stubs and slots" (arm64Far Arm64.assembleMachO "_"),
      testCase "an ARM64 ELF object reaches far symbols through stubs and slots" (arm64Far Arm64.assembleElf ""),
      testCase "an AMD64 object reaches far symbols through stubs and slots" amd64Far
    ]

-- | The address of the block. It is far from 'farFunction' and from
-- 'farData', so a direct branch or a direct offset cannot reach them.
blockAddress :: Word64
blockAddress = 0x100000000

farFunction :: Word64
farFunction = 0x7f0000001000

farData :: Word64
farData = 0x7f0000002000

-- | The addresses of the undefined symbols.
lookupFar :: Text -> Maybe Word64
lookupFar name =
  case name of
    "far_function" -> Just farFunction
    "far_data" -> Just farData
    _ -> Nothing

-- | A call of a far function, the address of a local data symbol, a load
-- of the slot of a far data symbol, and a data word with the address of
-- the far data symbol. The word before the code is the distance from the code
-- to the local data, as the code of a stack frame has it. The prefix is the
-- text that the object format puts before each C name.
arm64Far :: (Show error) => ([Arm64.Arm64Statement] -> Either error BL.ByteString) -> Text -> Assertion
arm64Far assemble prefix = do
  bytes <-
    assembled . assemble $
      [ Arm64.arm64Section Arm64.TextSection,
        Arm64.arm64Global (symbol "entry"),
        Arm64.arm64Distance (symbol "local_data") (symbol "entry"),
        Arm64.arm64Label (symbol "entry"),
        Arm64.arm64Instruction (Arm64.ArmBl (symbol "far_function")),
        Arm64.arm64Instruction (Arm64.ArmAdrp Arm64.X0 (symbol "local_data")),
        Arm64.arm64Instruction (Arm64.ArmAddPageOffset Arm64.X0 Arm64.X0 (symbol "local_data")),
        Arm64.arm64Instruction (Arm64.ArmAdrpGot Arm64.X1 (symbol "far_data")),
        Arm64.arm64Instruction (Arm64.ArmLdrGotPageOffset Arm64.X1 Arm64.X1 (symbol "far_data")),
        Arm64.arm64Section Arm64.DataSection,
        Arm64.arm64Global (symbol "local_data"),
        Arm64.arm64Label (symbol "local_data"),
        Arm64.arm64QuadSymbol (symbol "far_data")
      ]
  (linked, entry, localData) <- load bytes
  let instruction offset = word32 linked (entry - blockAddress + offset)
      call = entry + fromIntegral (signed 28 ((instruction 0 .&. 0x03ffffff) `shiftL` 2))
  assertEqual "the stub of the call jumps to the far function" farFunction (stubTarget linked LoadArm64 call)
  assertEqual "the word before the code gives the local data" localData (entry + fromIntegral (signed 32 (word32 linked (entry - blockAddress - 4))))
  assertEqual "adrp and add give the local data" localData (adrp entry 4 (instruction 4) + fromIntegral ((instruction 8 `shiftR` 10) .&. 0xfff))
  let slot = adrp entry 12 (instruction 12) + 8 * fromIntegral ((instruction 16 `shiftR` 10) .&. 0xfff)
  assertEqual "the slot holds the far data" farData (word64 linked (slot - blockAddress))
  assertEqual "the data word holds the far data" farData (word64 linked (localData - blockAddress))
  where
    symbol name = prefix <> name

-- | The page that an @adrp@ at an offset from a symbol gives.
adrp :: Word64 -> Word64 -> Word32 -> Word64
adrp symbol offset instruction =
  let immediate = ((instruction `shiftR` 29) .&. 3) .|. (((instruction `shiftR` 5) .&. 0x7ffff) `shiftL` 2)
      place = symbol + offset
   in (place .&. complement 0xfff) + fromIntegral (signed 21 immediate * 4096)

-- | A call of a far function, a load of the slot of a far data symbol,
-- and a data word with the address of the far data symbol.
amd64Far :: Assertion
amd64Far = do
  bytes <-
    assembled . Amd64.assembleElf $
      [ Amd64.amd64Section Amd64.TextSection,
        Amd64.amd64Global "entry",
        Amd64.amd64Label "entry",
        Amd64.amd64Instruction (Amd64.AmdCall "far_function"),
        Amd64.amd64Instruction (Amd64.AmdMovGot Amd64.RAX "far_data"),
        Amd64.amd64Section Amd64.DataSection,
        Amd64.amd64Global "local_data",
        Amd64.amd64Label "local_data",
        Amd64.amd64QuadSymbol "far_data"
      ]
  (linked, entry, localData) <- load bytes
  let at offset = entry - blockAddress + offset
      relative32 offset = fromIntegral (fromIntegral (word32 linked (at offset)) :: Int32) :: Int64
      call = entry + 5 + fromIntegral (relative32 1)
      slot = entry + 12 + fromIntegral (relative32 8)
  assertEqual "the stub of the call jumps to the far function" farFunction (stubTarget linked LoadAmd64 call)
  assertEqual "the slot holds the far data" farData (word64 linked (slot - blockAddress))
  assertEqual "the data word holds the far data" farData (word64 linked (localData - blockAddress))

-- | Read an object, put it at 'blockAddress', and give the bytes of the
-- block with the addresses of @entry@ and @local_data@.
load :: ByteString -> IO (ByteString, Word64, Word64)
load bytes = do
  object <- either (assertFailure . show) pure (readLoadObject bytes)
  let layout = layoutLoadObject object
  assertEqual "the undefined names" ["far_data", "far_function"] (sort (loadUndefinedNames object))
  assertEqual "a stub and a slot" (1, 1) (IntMap.size (layoutStubs layout), IntMap.size (layoutSlots layout))
  linked <- either (assertFailure . show) pure (linkLoadObject object layout blockAddress lookupFar)
  let global name = maybe (assertFailure ("no global " <> show name)) pure (lookup name (linkedGlobals linked))
  entry <- global "entry"
  localData <- global "local_data"
  pure (linkedBytes linked, entry, localData)

-- | The address that the stub at an address jumps to.
stubTarget :: ByteString -> LoadArchitecture -> Word64 -> Word64
stubTarget block architecture address =
  case architecture of
    LoadArm64
      | word32 block offset == 0x58000050 && word32 block (offset + 4) == 0xd61f0200 -> word64 block (offset + 8)
    LoadAmd64
      | BS.take 6 (BS.drop (fromIntegral offset) block) == BS.pack [0xff, 0x25, 0, 0, 0, 0] -> word64 block (offset + 6)
    _ -> 0
  where
    offset = address - blockAddress

assembled :: (Show error) => Either error BL.ByteString -> IO ByteString
assembled = either (\failure -> assertFailure ("the object failed to assemble: " <> show failure)) (pure . BL.toStrict)

word32 :: ByteString -> Word64 -> Word32
word32 bytes offset = sum [fromIntegral (BS.index bytes (fromIntegral offset + index)) `shiftL` (8 * index) | index <- [0 .. 3]]

word64 :: ByteString -> Word64 -> Word64
word64 bytes offset = sum [fromIntegral (BS.index bytes (fromIntegral offset + index)) `shiftL` (8 * index) | index <- [0 .. 7]]

-- | The value of the low bits of a word as a signed number.
signed :: Int -> Word32 -> Int64
signed bits value
  | testBit value (bits - 1) && bits < 32 = fromIntegral value - (1 `shiftL` bits)
  | otherwise = fromIntegral value
