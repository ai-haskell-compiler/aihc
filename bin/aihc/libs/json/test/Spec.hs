import Aihc.Json
import Aihc.Json.Decode qualified as D
import Aihc.Yaml (decodeYaml, parseYaml)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Text (Text)
import Hedgehog (Gen, forAll, property, tripping)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main =
  defaultMain $
    testGroup
      "aihc:json"
      [ testGroup "properties" properties,
        testGroup "json" jsonTests,
        testGroup "decode" decodeTests,
        testGroup "yaml" yamlTests
      ]

-- Properties

properties :: [TestTree]
properties =
  [ -- The parser reads each value that the encoders write, with no change.
    -- The generator makes arbitrary values: all Unicode scalar values in
    -- strings and keys, and numbers with arbitrary coefficients and
    -- exponents. It does not make two equal keys in one object, because a
    -- JSON value cannot have them.
    testProperty "parseJson reads the output of encode" $ property $ do
      value <- forAll genValue
      tripping value (BL.toStrict . encode) parseJson,
    testProperty "parseJson reads the output of encodePretty" $ property $ do
      value <- forAll genValue
      tripping value (BL.toStrict . encodePretty) parseJson
  ]

genValue :: Gen Value
genValue =
  Gen.recursive
    Gen.choice
    [ pure Null,
      Bool <$> Gen.bool,
      Number <$> genNumber,
      String <$> genText
    ]
    [ Array <$> Gen.list (Range.linear 0 6) genValue,
      Object . uniqueKeys <$> Gen.list (Range.linear 0 6) ((,) <$> genText <*> genValue)
    ]
  where
    uniqueKeys = go []
      where
        go _ [] = []
        go seen ((key, item) : rest)
          | key `elem` seen = go seen rest
          | otherwise = (key, item) : go (key : seen) rest

genNumber :: Gen Number
genNumber =
  makeNumber
    <$> Gen.integral (Range.linearFrom 0 (-(10 ^ (40 :: Int))) (10 ^ (40 :: Int)))
    <*> Gen.int (Range.linearFrom 0 (-400) 400)

genText :: Gen Text
genText = Gen.text (Range.linear 0 12) Gen.unicode

-- JSON

jsonTests :: [TestTree]
jsonTests =
  [ testCase "keeps the order of object members" $
      assertEqual
        "value"
        (Right (Object [("b", Number (numberFromInteger 1)), ("a", Null)]))
        (parseJson "{\"b\": 1, \"a\": null}"),
    testCase "reads exact decimal numbers" $
      assertEqual
        "value"
        (Right (Array [Number (makeNumber 15 (-1)), Number (makeNumber 1 20), Number (makeNumber (-25) (-3))]))
        (parseJson "[1.5, 100000000000000000000, -2.50e-2]"),
    testCase "decodes escapes and surrogate pairs" $
      assertEqual
        "value"
        (Right (String "a\"\\/\b\f\n\r\t\233\x1F600"))
        (parseJson "\"a\\\"\\\\\\/\\b\\f\\n\\r\\t\\u00e9\\ud83d\\ude00\""),
    rejects "a duplicate key" "{\"a\": 1, \"a\": 2}",
    rejects "invalid UTF-8 in a string" "\"\xC3\x28\"",
    rejects "a lone high surrogate" "\"\\ud83d\"",
    rejects "a lone low surrogate" "\"\\ude00\"",
    rejects "a leading zero" "012",
    rejects "a trailing comma in an array" "[1, 2,]",
    rejects "a trailing comma in an object" "{\"a\": 1,}",
    rejects "data after the value" "{} {}",
    rejects "a raw control character in a string" "\"a\tb\"",
    rejects "an exponent that overflows" "1e99999999999999999999",
    rejects "nesting deeper than the limit" (BL.toStrict (BL.replicate 1000 0x5B <> BL.replicate 1000 0x5D)),
    testCase "gives the line and column of an error" $
      assertEqual
        "error"
        (Left (2, 8))
        (either (\err -> Left (parseErrorLine err, parseErrorColumn err)) Right (parseJson "{\"a\": 1,\n  \"b\": tru}")),
    testCase "reads JSON Lines" $
      assertEqual
        "values"
        (Right [Number (numberFromInteger 1), Object []])
        (parseJsonLines "1\n\n{}\n"),
    testCase "writes the pretty format with sorted keys" $
      assertEqual
        "output"
        "{\n  \"a\": [\n    1,\n    \"x\"\n  ],\n  \"b\": {},\n  \"c\": []\n}"
        (encodePretty (sortMembers (Object [("c", Array []), ("a", Array [Number (numberFromInteger 1), String "x"]), ("b", Object [])])))
  ]
  where
    rejects :: String -> ByteString -> TestTree
    rejects name input =
      testCase ("rejects " <> name) $
        assertBool ("expected an error for " <> show input) (isLeft (parseJson input))

-- Decoders

data Fixture = Fixture
  { fixtureStatus :: Text,
    fixtureExtensions :: [Text]
  }
  deriving (Eq, Show)

fixture :: Value -> D.Decoder Fixture
fixture =
  D.object $
    Fixture
      <$> D.field "status" (D.textChoice [("pass", "pass"), ("fail", "fail")])
      <*> D.fieldOr "extensions" [] (D.list D.text)

decodeJson :: (Value -> D.Decoder a) -> ByteString -> Either Text a
decodeJson decoder input = case parseJson input of
  Left err -> Left (renderParseError err)
  Right value -> either (Left . D.renderDecodeError) Right (D.decodeValue decoder value)

decodeTests :: [TestTree]
decodeTests =
  [ testCase "decodes an object" $
      assertEqual
        "fixture"
        (Right (Fixture "fail" ["GADTs"]))
        (decodeJson fixture "{\"status\": \"fail\", \"extensions\": [\"GADTs\"]}"),
    testCase "rejects an unknown key and names it" $
      assertEqual
        "error"
        (Left "$: unknown key \"expcted\", the known keys are: extensions, status")
        (decodeJson fixture "{\"status\": \"pass\", \"expcted\": 1}"),
    testCase "accepts an unknown key with objectWithExtraKeys" $
      assertEqual
        "status"
        (Right "pass")
        (decodeJson (D.objectWithExtraKeys (D.field "status" D.text)) "{\"status\": \"pass\", \"other\": 1}"),
    testCase "gives the path of a nested error" $
      assertEqual
        "error"
        (Left "$.extensions[1]: expected a string, found a number")
        (decodeJson fixture "{\"status\": \"pass\", \"extensions\": [\"GADTs\", 3]}"),
    testCase "rejects an integer out of the range of Int" $
      assertBool "expected an error" (isLeft (decodeJson D.int "99999999999999999999"))
  ]

-- YAML

yamlTests :: [TestTree]
yamlTests =
  [ testCase "reads the fixture format" $
      assertEqual
        "value"
        ( Right
            ( Object
                [ ("extensions", Array [String "GADTs", String "RankNTypes"]),
                  ("modules", Array [String "module A where\nx = 1\n", String "module B where"]),
                  ("expected", String "line 1\n\nline 3"),
                  ("status", String "pass"),
                  ("remarks", Bool True),
                  ("passes", Array [Object [("simplify", Number (numberFromInteger 0))], Object [("inline", Object [("policy", String "grow"), ("phase", Number (numberFromInteger 2))])]])
                ]
            )
        )
        ( parseYaml
            "---\n\
            \# A comment.\n\
            \extensions: [GADTs, RankNTypes]\n\
            \modules:\n\
            \  - |\n\
            \    module A where\n\
            \    x = 1\n\
            \  - |-\n\
            \    module B where\n\
            \expected: |-\n\
            \  line 1\n\
            \\n\
            \  line 3\n\
            \status: pass # A trailing comment.\n\
            \remarks: true\n\
            \passes:\n\
            \- simplify: 0\n\
            \- inline: {policy: grow, phase: 2}\n"
        ),
    testCase "folds quoted, plain, and folded scalars" $
      assertEqual
        "value"
        ( Right
            ( Object
                [ ("a", String "one two\nthree"),
                  ("b", String "it's \"x\""),
                  ("c", String "tab\there é"),
                  ("d", String "first second\n")
                ]
            )
        )
        ( parseYaml
            "a: one\n\
            \  two\n\
            \\n\
            \  three\n\
            \b: 'it''s \"x\"'\n\
            \c: \"tab\\there \\u00e9\"\n\
            \d: >\n\
            \  first\n\
            \  second\n"
        ),
    testCase "uses the core schema for plain scalars" $
      assertEqual
        "value"
        (Right (Array [String "no", String "off", Null, Number (makeNumber (-15) (-1)), Number (numberFromInteger 255), String "1.2.3"]))
        (parseYaml "- no\n- off\n- ~\n- -1.5\n- 0xff\n- 1.2.3\n"),
    yamlRejects "a duplicate key" "a: 1\na: 2\n",
    yamlRejects "an anchor" "a: &x 1\n",
    yamlRejects "an alias" "a: *x\n",
    yamlRejects "a tag" "a: !!str 1\n",
    yamlRejects "a tab in indentation" "a:\n\t- 1\n",
    yamlRejects "two documents" "a: 1\n---\nb: 2\n",
    yamlRejects "a colon and a space in a plain scalar" "a: b: c\n",
    yamlRejects "bad indentation" "a:\n    b: 1\n  c: 2\n",
    testCase "gives the line of an error" $
      assertEqual
        "error"
        (Left "line 3, column 1: duplicate key \"a\"")
        (decodeYaml D.value "a: 1\nb: 2\na: 3\n")
  ]
  where
    yamlRejects :: String -> ByteString -> TestTree
    yamlRejects name input =
      testCase ("rejects " <> name) $
        assertBool ("expected an error for " <> show input) (isLeft (parseYaml input))
