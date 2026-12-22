import Aihc.Fuzz.Coverage
import Aihc.Fuzz.Dictionary (parseDictionary)
import Aihc.Fuzz.Mutate (MutateSettings (..), mutate)
import Aihc.Fuzz.Random (runDraw)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IntSet qualified as IntSet
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytesAligned)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (pokeByteOff)
import Hedgehog (Gen, diff, evalIO, evalNF, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric (showHex)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main = defaultMain (testGroup "aihc:fuzz" [coverageTests, mutateTests, dictionaryTests])

coverageTests :: TestTree
coverageTests =
  testGroup
    "coverage"
    [ -- A cull that removes an edge or a bucket of the corpus loses work.
      testProperty "cull keeps each edge and each bucket" $ property $ do
        traces <- forAll (Gen.list (Range.linear 0 20) genTrace)
        let kept = cull traces
        features (map (traces !!) kept) === features traces,
      -- The coverage of an input that is not stable is the part that its
      -- runs have in common.
      testProperty "commonTrace is the intersection of the features" $ property $ do
        left <- forAll genTrace
        right <- forAll genTrace
        features [commonTrace left right] === IntSet.intersection (features [left]) (features [right]),
      -- A shorter input replaces the input that it comes from when this
      -- test accepts it. An incorrect result loses coverage of the corpus.
      testProperty "countersHaveTrace compares the traces" $ property $ do
        left <- forAll genCounters
        right <- forAll genCounters
        let trace = traceFromCounters left
        same <- evalIO (withCounters left (countersHaveTrace trace))
        same === True
        other <- evalIO (withCounters right (countersHaveTrace trace))
        other === (trace == traceFromCounters right)
    ]
  where
    features = IntSet.fromList . concatMap traceFeatures

genTrace :: Gen Trace
genTrace = traceFromCounters <$> genCounters

-- | A run with arbitrary counters. The edges are from a small range, because
-- two traces with edges from the full map have almost no edge in common.
genCounters :: Gen [(Int, Word8)]
genCounters = Gen.list (Range.linear 0 30) ((,) <$> Gen.int (Range.constant 0 40) <*> Gen.word8 Range.constantBounded)

-- | Give the action the map of the counters, as a run writes it.
withCounters :: [(Int, Word8)] -> (Ptr Word8 -> IO a) -> IO a
withCounters counters action =
  allocaBytesAligned mapBytes 8 $ \pointer -> do
    fillBytes pointer 0 mapBytes
    mapM_ (uncurry (pokeByteOff pointer)) counters
    action pointer

mutateTests :: TestTree
mutateTests =
  testGroup
    "mutate"
    [ -- A mutation must not fail for a short or empty input, and must obey
      -- the limit of the length.
      testProperty "a mutated input obeys the largest length" $ property $ do
        input <- forAll genBytes
        partner <- forAll (Gen.maybe genBytes)
        -- A dictionary has no empty token: parseDictionary rejects it.
        tokens <- forAll (Gen.list (Range.linear 0 5) (Gen.bytes (Range.linear 1 20)))
        limit <- forAll (Gen.int (Range.linear 1 100))
        seed <- forAll (Gen.word64 Range.constantBounded)
        output <- evalNF (runDraw seed (mutate MutateSettings {mutateDictionary = tokens, mutateMaxLength = limit} partner input))
        diff (BS.length output) (<=) limit
    ]

genBytes :: Gen ByteString
genBytes = Gen.bytes (Range.linear 0 200)

dictionaryTests :: TestTree
dictionaryTests =
  testGroup
    "dictionary"
    [ testProperty "reads each token in hexadecimal escapes" $ property $ do
        tokens <- forAll (Gen.list (Range.linear 0 10) (Gen.bytes (Range.linear 1 20)))
        parseDictionary (BS8.unlines [BS8.pack ("\"" <> concatMap escape (BS.unpack token) <> "\"") | token <- tokens]) === Right tokens,
      testCase "reads comments, names, levels, and escapes" $
        assertEqual
          "tokens"
          (Right ["=", "a\"b\\c", "#"])
          (parseDictionary (BS8.unlines ["# comment", "", "equals=\"=\"", "  quote@2 = \"a\\\"b\\\\c\"\r", "\"#\""])),
      testCase "reports the line of a token without a closing quote" $
        assertEqual "error" (Left 2) (either (Left . fst) Right (parseDictionary "\"good\"\n\"bad\n"))
    ]
  where
    escape byte = "\\x" <> (if byte < 16 then "0" else "") <> showHex byte ""
