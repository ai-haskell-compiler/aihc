{-# LANGUAGE OverloadedStrings #-}

-- | The Lir evaluation fixtures for the backends that compile them. A test
-- function calls the @main@ of the fixture and stores the results. The
-- driver of the backend prints them, and this module compares them with
-- the expectation of the fixture.
module Test.Lir.EvalFixture
  ( EvalFixture (..),
    loadEvalFixture,
    checkEvalRun,
    headerValues,
    uncheckedTraps,
  )
where

import Aihc.Lir
import Aihc.Lir.Interpret (Value (..), renderValues)
import Aihc.Testing.RuntimeArchive (withFixtureRuntimeUnits)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure)

data EvalFixture = EvalFixture
  { evalFixtureSource :: !Text,
    -- | The result types of @main@.
    evalFixtureResults :: ![Type],
    -- | The module of the fixture with the test function.
    evalFixtureModule :: !Module
  }

-- | Read a fixture from the directory.
loadEvalFixture :: FilePath -> FilePath -> IO EvalFixture
loadEvalFixture directory name = do
  source <- TIO.readFile (directory </> name)
  parsed <- either (assertFailure . renderParseError) pure (parseModule source)
  expanded <- either (assertFailure . renderLoadError) pure =<< expandIncludes TIO.readFile (directory </> name) parsed
  lirModule <- withFixtureRuntimeUnits source expanded
  let resultTypes = concat [functionResults function | ItemFunction function <- moduleItems lirModule, functionName function == Symbol "main"]
  pure (EvalFixture source resultTypes (Module (moduleItems lirModule <> [ItemFunction (testWrapper resultTypes)])))

-- | Compare the exit status and the output of the driver with the
-- expectation of the fixture.
checkEvalRun :: EvalFixture -> (ExitCode, String, String) -> IO ()
checkEvalRun (EvalFixture source resultTypes _) (exit, out, err) =
  case (headerValues "expect" source, headerValues "expect-trap" source) of
    ([expected], []) -> do
      assertEqual ("exit status, stderr: " <> err) ExitSuccess exit
      words' <- mapM parseWord (lines out)
      let values = zipWith decode resultTypes words'
          actual = T.splitOn ", " (renderValues resultTypes values)
          -- Addresses differ between the interpreter and the compiled run.
          comparable = [(want, got) | (ty, want, got) <- zip3 resultTypes (T.splitOn ", " expected) actual, ty `notElem` [Ptr, Code]]
      assertEqual "result count" (length resultTypes) (length words')
      assertEqual "results" (map fst comparable) (map snd comparable)
    ([], [expectedTrap]) -> do
      assertBool "trap exit status" (exit /= ExitSuccess)
      assertEqual "trap message" (expectedTrap <> "\n") (T.pack err)
    _ -> assertFailure "fixture has no single expectation"
  where
    parseWord line =
      case reads line of
        [(value, "")] -> pure (value :: Word64)
        _ -> assertFailure ("unexpected driver output: " <> line)

-- | No backend checks memory alignment or read-only data: neither a native
-- target nor WebAssembly faults on an unaligned access or on a store to a
-- read-only section. These interpreter traps therefore have no counterpart
-- in generated code, and every backend suite skips them.
uncheckedTraps :: [FilePath]
uncheckedTraps = ["trap-misaligned.lir", "trap-read-only.lir"]

-- | Decode one raw result word with the type of the result.
decode :: Type -> Word64 -> Value
decode ty word =
  case ty of
    F32 -> VF32 (castWord32ToFloat (fromIntegral word))
    F64 -> VF64 (castWord64ToDouble word)
    Ptr -> VPtr word
    Code -> VCode word
    _ -> VInt word

-- | A C function that calls @main@ and stores every result in one word of
-- the output buffer. The driver prints the words.
testWrapper :: [Type] -> Function
testWrapper resultTypes =
  Function
    { functionName = Symbol "aihc_lir_test_main",
      functionLinkage = Export,
      functionParameters = [(Var "out", Ptr)],
      functionResults = [I64],
      functionConvention = CConvention, functionInfo = Nothing,
      functionBlocks =
        [ Block
            { blockLabel = Label "entry",
              blockParameters = [],
              blockInstructions =
                Instruction results (Call (Symbol "main") [])
                  : [ Instruction [] (Store ty (OperandVar var) (byteAddress (OperandVar (Var "out")) (8 * index)) (byteAlignment 1))
                    | (index, var, ty) <- zip3 [0 ..] results resultTypes
                    ],
              blockTerminator = Return [OperandLiteral (LitInt (toInteger (length resultTypes)))],
              blockCold = False
            }
        ]
    }
  where
    results = [Var ("result" <> T.pack (show index)) | index <- [0 .. length resultTypes - 1]]

headerValues :: Text -> Text -> [Text]
headerValues key source = mapMaybe (T.stripPrefix ("; " <> key <> ": ")) (T.lines source)
