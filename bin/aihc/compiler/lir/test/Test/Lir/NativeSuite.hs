{-# LANGUAGE OverloadedStrings #-}

-- | The Lir pipeline on a native backend: the Lir evaluation fixtures, the
-- GRIN heap snapshot fixtures lowered through Lir, and the scheduler
-- programs linked with the C runtime. The backend produces an object or a
-- source file that Clang compiles.
module Test.Lir.NativeSuite
  ( NativeBackend (..),
    SnapshotFixture (..),
    snapshotFixture,
    tests,
    uncheckedTraps,
  )
where

import Aihc.Cli.Backend (BackendOutput (..), ModuleParts (..), compileGrinTo, compileGrinToFor, compileLirTo, lowerTargetFor)
import Aihc.Grin hiding (renderParseError)
import Aihc.Grin qualified as Grin
import Aihc.Lir
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value qualified as J
import Aihc.Lir.Interpret (Value (..), renderValues)
import Aihc.Lir.Lower (LowerTarget, ModuleSettings (..), defaultModuleSettings, heapErasCArguments, lowerEntry, lowerModule, runtimeLirUnit)
import Aihc.Llvm.Lir (CodeGoal (..))
import Aihc.Native (NativeTarget (..), backendCompiler, executableEntryName, renderNativeTarget)
import Aihc.Native.Template (newTemplateCache)
import Aihc.Parser.Syntax (Extension (ExtendedLiterals, MagicHash, UnboxedSums, UnboxedTuples))
import Aihc.Resolve (PackageId (..))
import Aihc.Testing.ExceptionProgram (synchronousExceptionProgram)
import Aihc.Wasm.Lir qualified as Wasm
import Aihc.Testing.RuntimeArchive (RuntimeBuild (..), RuntimeSources (..), cachedRuntimeArchive, runtimeSources, withFixtureRuntimeUnits)
import Aihc.Testing.SchedulerProgram (blackholeSchedulerProgram, schedulerProgram, stdioSchedulerProgram)
import Aihc.Yaml (decodeYamlFile)
import Control.Concurrent (threadDelay)
import Control.Exception (bracket, evaluate)
import Control.Monad (forM, forM_, when, (<=<))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import GrinGolden qualified
import System.Directory (createDirectory, doesFileExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (replaceExtension, takeDirectory, takeExtension, (</>))
import System.IO (hClose, hFlush, hPutStr, openTempFile)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, readCreateProcessWithExitCode, readProcessWithExitCode, waitForProcess)
import Test.Lir.Observed (lowerObservedProgram)
import Test.Native.Observed (snapshotSourcePath)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | One native backend under test.
data NativeBackend = NativeBackend
  { backendName :: !String,
    backendTarget :: !NativeTarget,
    backendLowerTarget :: !LowerTarget,
    -- | The Clang arguments that select the target.
    backendClangArguments :: ![String],
    -- | Whether this host can run the linked programs.
    backendRuns :: !Bool,
    -- | The command that runs a linked program, for example an emulator with
    -- its arguments. It is empty when the host runs the programs itself.
    backendRunner :: ![String],
    -- | The allocated-byte key of the snapshot fixtures.
    backendAllocationKey :: !Text,
    -- | The extension of a source output.
    backendSourceExtension :: !String,
    backendCompile :: !(Module -> Either String BackendOutput)
  }

tests :: NativeBackend -> IO TestTree
tests backend = do
  root <- fromMaybe "." <$> lookupEnv "AIHC_TEST_ROOT"
  let directory = root </> "bin" </> "aihc" </> "compiler" </> "lir" </> "test" </> "Test" </> "Fixtures" </> "lir" </> "eval"
      snapshotDirectory = root </> "bin" </> "aihc" </> "compiler" </> "grin" </> "test" </> "Test" </> "Fixtures" </> "grin-snapshot"
  names <- sort . filter ((== ".lir") . takeExtension) <$> listDirectory directory
  let cAbiDirectory = root </> "bin/aihc/compiler/native/test/Test/Fixtures/c-abi"
  cAbiNames <-
    if backendTarget backend `elem` objectTargets
      then sort . filter ((== ".lir") . takeExtension) <$> listDirectory cAbiDirectory
      else pure []
  sourceSnapshots <- sort . filter ((== ".yaml") . takeExtension) <$> listDirectory (root </> "bin/aihc/compiler/native/test/Test/Fixtures/source-snapshot")
  snapshots <- sort . filter ((== ".yaml") . takeExtension) <$> listDirectory snapshotDirectory
  pure
    ( testGroup
        (backendName backend)
        [ testGroup "Lir evaluation fixtures" (map (fixtureTest backend directory) names),
          testGroup "C ABI fixtures" (map (fixtureTest backend cAbiDirectory) cAbiNames),
          -- The exports are read from the aihc-rts sources when a snapshot
          -- test first runs, not while the tree is built: the tree is built
          -- where those sources may be absent, such as a check that only
          -- compiles the tests.
          withResource (runtimeExports (backendTarget backend)) (const (pure ())) $ \getExports ->
            testGroup
              "heap snapshots through Lir"
              [ testGroup "GRIN" (map (snapshotTest backend getExports snapshotDirectory) snapshots),
                testGroup "source" (map (snapshotTest backend getExports (root </> "bin/aihc/compiler/native/test/Test/Fixtures/source-snapshot")) sourceSnapshots)
              ],
          testGroup
            "programs through Lir"
            [ testCase "runs fork# and yield# with FIFO scheduling" (programTest backend "PCAB" schedulerProgram),
              testCase "catches a synchronous exception" (programTest backend "E" synchronousExceptionProgram),
              testCase "runs a program whose object is written in parts" (partsProgramTest backend "PCAB" schedulerProgram),
              testCase "copies functions that refer to the trap messages in different orders" (either (assertFailure . Grin.renderParseError) (partsProgramTest backend "K") (parseProgram trapOrderProgram)),
              testCase "blocks and wakes threads that enter a shared blackhole" (programTest backend "TA" blackholeSchedulerProgram),
              testCase "waits for stdin and resumes an async stdio continuation" (stdioTest backend),
              testCase "writes the cost-centre profile of a program built with cost centres" (costCentreProfileTest backend),
              testCase "keeps the costs of a sample when the cost-centre tree is full" (costCentreFullTreeTest backend),
              testCase "writes the info table map of a program to the eventlog" (infoTableMapEventlogTest backend),
              testCase "grows the stack in a function that takes a large frame" (either (assertFailure . Grin.renderParseError) (programTest backend "K") (parseProgram largeFrameProgram)),
              testCase "keeps the era word of each object that compiled code makes or shrinks" (heapEraPartialTest backend)
            ]
        ]
    )

-- | The targets whose backend writes the object itself.
objectTargets :: [NativeTarget]
objectTargets = [AppleArm64, LinuxAmd64, LinuxArm64]

-- | The process that runs a linked program with the arguments.
programProcess :: NativeBackend -> FilePath -> [String] -> CreateProcess
programProcess backend executable arguments =
  case backendRunner backend of
    runner : runnerArguments -> proc runner (runnerArguments <> (executable : arguments))
    [] -> proc executable arguments

-- | Run a program. When a signal stops the program, QEMU writes a line of its
-- own to the standard error. That line is not an output of the program.
readProgram :: CreateProcess -> String -> IO (ExitCode, String, String)
readProgram process input = do
  (code, out, err) <- readCreateProcessWithExitCode process input
  let programLines = filter (not . T.isPrefixOf "qemu: uncaught target signal") (T.splitOn "\n" (T.pack err))
  pure (code, out, T.unpack (T.intercalate "\n" programLines))

-- | Link with the Clang driver of the target.
runClang :: NativeBackend -> [String] -> IO (ExitCode, String, String)
runClang backend arguments = do
  (compiler, _) <- backendCompiler (backendTarget backend)
  readProcessWithExitCode compiler (backendClangArguments backend <> arguments) ""

-- | No backend checks memory alignment or read-only data: neither a native
-- target nor WebAssembly faults on an unaligned access or on a store to a
-- read-only section. These interpreter traps therefore have no counterpart
-- in generated code, and every backend suite skips them.
uncheckedTraps :: [FilePath]
uncheckedTraps = ["trap-misaligned.lir", "trap-read-only.lir"]

-- | Write the backend output into the directory and return the path that
-- Clang links.
writeUnit :: NativeBackend -> FilePath -> String -> BackendOutput -> IO FilePath
writeUnit backend directory base output =
  case output of
    BackendObject object -> do
      let path = directory </> base <> ".o"
      BL.writeFile path object
      pure path
    BackendSource source -> do
      let path = directory </> base <> backendSourceExtension backend
      TIO.writeFile path source
      pure path

compileUnit :: NativeBackend -> Module -> IO BackendOutput
compileUnit backend lirModule = do
  output <- either (assertFailure . ("backend failed: " <>)) pure (backendCompile backend lirModule)
  when (backendTarget backend `elem` objectTargets) $
    withTempDirectory "aihc-lir-object" $ \directory -> do
      let path = directory </> "stream.o"
      source <- compileLirTo True (backendTarget backend) lirModule path
      assertEqual "native object output" Nothing source
      bytes <- BL.readFile path
      case output of
        BackendObject expected -> assertEqual "incremental object bytes" expected bytes
        BackendSource _ -> assertFailure "Native output is not an object."
  pure output

fixtureTest :: NativeBackend -> FilePath -> FilePath -> TestTree
fixtureTest backend directory name = testCase name $ do
  source <- TIO.readFile (directory </> name)
  parsed <- either (assertFailure . renderParseError) pure (parseModule source)
  expanded <- either (assertFailure . renderLoadError) pure =<< expandIncludes TIO.readFile (directory </> name) parsed
  lirModule <- withFixtureRuntimeUnits source expanded
  let resultTypes = concat [functionResults function | ItemFunction function <- moduleItems lirModule, functionName function == Symbol "main"]
      wrapped = Module (moduleItems lirModule <> [ItemFunction (testWrapper resultTypes)])
  output <- compileUnit backend wrapped
  when (backendTarget backend == AppleArm64) $
    forM_ (headerValues "max-arm64-object-bytes" source) $ \limit -> do
      maximumBytes <- case reads (T.unpack limit) of
        [(value, "")] -> pure value
        _ -> assertFailure "invalid ARM64 object size limit"
      case output of
        BackendObject bytes ->
          assertBool
            ("ARM64 object size " <> show (BL.length bytes) <> " exceeds " <> show maximumBytes)
            (BL.length bytes <= maximumBytes)
        BackendSource _ -> assertFailure "ARM64 output is not an object"
  when (backendRuns backend && name `notElem` uncheckedTraps) $ do
    let companion = directory </> replaceExtension name "c"
    hasCompanion <- doesFileExist companion
    (exit, out, err) <- runFixture backend output [companion | hasCompanion]
    case (headerValues "expect" source, headerValues "expect-trap" source) of
      ([expected], []) -> do
        assertEqual ("exit status, stderr: " <> err) ExitSuccess exit
        words' <- mapM parseWord (lines out)
        let values = zipWith decode resultTypes words'
            actual = T.splitOn ", " (renderValues resultTypes values)
            -- Addresses differ between the interpreter and the native run.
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

driverSource :: String
driverSource =
  unlines
    [ "#include <stdint.h>",
      "#include <stdio.h>",
      "#include <string.h>",
      "extern int64_t aihc_lir_test_main(uint64_t *out);",
      "int main(void) {",
      "  uint64_t out[16];",
      "  memset(out, 0, sizeof out);",
      "  int64_t count = aihc_lir_test_main(out);",
      "  for (int64_t index = 0; index < count; ++index) {",
      "    printf(\"%llu\\n\", (unsigned long long)out[index]);",
      "  }",
      "  return 0;",
      "}"
    ]

runFixture :: NativeBackend -> BackendOutput -> [FilePath] -> IO (ExitCode, String, String)
runFixture backend output companions =
  withTempDirectory "aihc-lir-fixture" $ \directory -> do
    unit <- writeUnit backend directory "fixture" output
    let driverPath = directory </> "driver.c"
        executable = directory </> "fixture"
    writeFile driverPath driverSource
    (clangExit, _, clangErr) <-
      -- glibc keeps libm apart from libc, so a fixture that calls one of its
      -- functions needs -lm. The other two links here already carry it.
      runClang backend (["-std=c11", driverPath, unit] <> companions <> ["-lm", "-lpthread", "-o", executable])
    assertEqual ("clang failed to link the fixture:\n" <> clangErr) ExitSuccess clangExit
    readProgram (programProcess backend executable []) ""

-- GRIN heap snapshots

data SnapshotFixture = SnapshotFixture
  { snapshotFixtureEntry :: !Text,
    snapshotFixtureProgram :: !(Maybe Text),
    snapshotFixtureSource :: !(Maybe Text),
    snapshotFixtureCSource :: !(Maybe Text),
    snapshotFixtureCodegenErrors :: !(Map.Map Text String),
    snapshotFixtureReturn :: !(Maybe Text),
    snapshotFixtureHeap :: !(Maybe Text),
    snapshotFixtureError :: !(Maybe Text),
    snapshotFixtureAllocatedBytes :: !(Maybe (Map.Map Text Word64)),
    snapshotFixtureGcStress :: !Bool,
    snapshotFixtureRtsArguments :: ![String],
    snapshotFixtureRequireGc :: !Bool,
    snapshotFixtureMinimumCollections :: !(Maybe Word64),
    snapshotFixtureStatus :: !Text
  }

snapshotFixture :: J.Value -> D.Decoder SnapshotFixture
snapshotFixture =
  D.objectWithExtraKeys $
    SnapshotFixture
      <$> D.field "entry" D.text
      <*> D.optionalField "program" D.text
      <*> D.optionalField "source" D.text
      <*> D.optionalField "c-source" D.text
      <*> D.fieldOr "codegen-errors" Map.empty (fmap Map.fromList . D.members (fmap T.unpack . D.text))
      <*> D.optionalField "return" D.text
      <*> D.optionalField "heap" D.text
      <*> D.optionalField "error" D.text
      <*> D.optionalField "allocated-bytes" (fmap Map.fromList . D.members D.boundedIntegral)
      <*> D.fieldOr "gc-stress" False D.bool
      <*> D.fieldOr "rts-arguments" [] (D.list (fmap T.unpack . D.text))
      <*> D.fieldOr "gc" False D.bool
      <*> D.optionalField "minimum-collections" D.boundedIntegral
      <*> D.field "status" D.text

-- | Lower the fixture program through Lir, check the Lir with the linter,
-- and compare the native heap snapshot with the fixture.
-- | The functions the Lir units of the runtime export, by name. A build
-- adds functions to the source of a unit: see 'runtimeLirUnit'.
runtimeExports :: NativeTarget -> IO (Map.Map Symbol Signature)
runtimeExports target = do
  sources <- runtimeSources target
  sourceModules <- mapM (either (assertFailure . renderLoadError) pure <=< loadModule) (runtimeLirSources sources)
  runtimeModules <- mapM (either (assertFailure . show) pure . runtimeLirUnit (lowerTargetFor target) False) sourceModules
  pure (Map.fromList [(functionName function, functionSignature function) | runtimeModule <- runtimeModules, ItemFunction function <- moduleItems runtimeModule, functionLinkage function == Export])

-- | The runtime of every snapshot program starts a gen2 cycle at the first
-- gen1 collection and marks a few hundred bytes in each slice, so the
-- incremental marking runs across many collections of these programs.
gcStressDefines :: [String]
gcStressDefines = ["-DAIHC_GEN2_MINIMUM_BYTES=4096", "-DAIHC_MARK_SLICE_FLOOR=256", "-DAIHC_MARK_SLICE_CAP=512"]

snapshotTest :: NativeBackend -> IO (Map.Map Symbol Signature) -> FilePath -> FilePath -> TestTree
snapshotTest backend getExports directory name = testCase name $ do
  exports <- getExports
  fixture <- either (assertFailure . T.unpack) pure =<< decodeYamlFile snapshotFixture (directory </> name)
  assertEqual "fixture status" "pass" (snapshotFixtureStatus fixture)
  program <- either assertFailure pure (snapshotProgram fixture)
  gc <- either (assertFailure . show) (pure . lowerGc) (toCpsGrin program)
  (lirModule, metadata) <- either (assertFailure . show) pure (lowerObservedProgram (backendLowerTarget backend) (snapshotFixtureGcStress fixture) (FunctionName (snapshotFixtureEntry fixture)) gc)
  assertEqual "Lir lint" [] (map renderLintError (lintModule lirModule))
  -- Every fixture must use the runtime exports without local copies.
  let localRuntimeFunctions = [functionName function | ItemFunction function <- moduleItems lirModule, Map.member (functionName function) exports]
  assertEqual "local copies of runtime functions" [] localRuntimeFunctions
  forM_ [external | ItemExternFunction external <- moduleItems lirModule, "aihc_lir_" `T.isPrefixOf` unSymbol (externFunctionName external)] $ \external ->
    assertEqual
      ("runtime helper signature: " <> T.unpack (unSymbol (externFunctionName external)))
      (Just (externFunctionSignature external))
      (Map.lookup (externFunctionName external) exports)
  reparsed <- either (assertFailure . renderParseError) pure (parseModule (renderModule lirModule))
  assertEqual "Lir pretty-printer round-trip" lirModule reparsed
  -- Compiler limits belong to the backend, not to its host allocation layout.
  case Map.lookup (T.pack (renderNativeTarget (backendTarget backend))) (snapshotFixtureCodegenErrors fixture) of
    Just expected -> case backendCompile backend lirModule of
      Left actual -> assertEqual "backend error" expected actual
      Right _ -> assertFailure "backend accepted a fixture with an expected error"
    Nothing -> do
      output <- compileUnit backend lirModule
      when (backendRuns backend) $ do
        native <- runObservedUnit backend fixture output metadata
        case (snapshotFixtureReturn fixture, snapshotFixtureHeap fixture, snapshotFixtureError fixture, native) of
          (Just returnValue, Just heapValue, Nothing, Right snapshot) -> do
            let allocatedBytes = snapshotFixtureAllocatedBytes fixture >>= Map.lookup (backendAllocationKey backend)
            let heap = T.stripEnd heapValue
                expected
                  | heap == "[]" = "return: " <> returnValue <> "\nheap: []"
                  | otherwise = "return: " <> returnValue <> "\nheap:\n" <> T.unlines (map ("  " <>) (T.lines heap))
            case allocatedBytes of
              Just count -> assertEqual "native snapshot" (T.stripEnd expected <> "\nallocated bytes: " <> T.pack (show count)) (T.stripEnd snapshot)
              Nothing -> assertEqual "native snapshot" (T.stripEnd expected) (T.stripEnd (fst (T.breakOn "\nallocated bytes:" snapshot)))
          (Nothing, Nothing, Just err, Left message) -> assertEqual "native error" (T.strip err) message
          (_, _, _, Left message) -> assertFailure ("native snapshot failed: " <> T.unpack message)
          (_, _, _, Right snapshot) -> assertFailure ("native snapshot unexpectedly succeeded:\n" <> T.unpack snapshot)

-- | Source fixtures declare one boxed value named @value@ in module @Test@.
snapshotProgram :: SnapshotFixture -> Either String GrinProgram
snapshotProgram fixture =
  case (snapshotFixtureProgram fixture, snapshotFixtureSource fixture) of
    (Just program, Nothing) -> either (Left . Grin.renderParseError) Right (parseProgram program)
    (Nothing, Just source) -> do
      programs <- GrinGolden.buildFcPrograms [MagicHash, UnboxedSums, UnboxedTuples, ExtendedLiterals] [source]
      case programs of
        [fc] -> do
          program <- Grin.lowerProgram (PackageId "aihc-prim") fc
          let name = grinScopedName "" "Test" "value"
              entry = GrinFunction (FunctionName (snapshotFixtureEntry fixture)) [] liftedResultRep (GrinEval EvalUpdate liftedGrinRep (GrinGlobalValue name))
              result = program {grinFunctions = entry : grinFunctions program}
          if any ((== name) . grinGlobalName) (grinGlobals program) && null (lintProgram result)
            then Right result
            else Left "source snapshot requires a valid boxed value named Test.value"
        _ -> Left "source snapshot requires one module"
    _ -> Left "snapshot requires either a GRIN program or a source module"

runObservedUnit :: NativeBackend -> SnapshotFixture -> BackendOutput -> Text -> IO (Either Text Text)
runObservedUnit backend fixture output metadata =
  withTempDirectory "aihc-lir-snapshot" $ \directory -> do
    runtimeBuild <-
      cachedRuntimeArchive
        (backendTarget backend)
        -- A snapshot must give the same output on each run, so the ticker
        -- does not run.
        (["-std=c11", "-Wall", "-Wextra", "-Werror", "-DAIHC_NO_TICKER"] <> gcStressDefines <> (if snapshotFixtureGcStress fixture then ["-DAIHC_NURSERY_BYTES=128", "-DAIHC_GC_VERIFY"] else []))
    snapshotRuntime <- snapshotSourcePath
    unit <- writeUnit backend directory "snapshot" output
    let metadataPath = directory </> "snapshot_metadata.c"
        executablePath = directory </> "snapshot"
        cPath = directory </> "fixture.c"
    TIO.writeFile
      metadataPath
      ( (if snapshotFixtureRequireGc fixture || snapshotFixtureGcStress fixture then "#define AIHC_SNAPSHOT_REQUIRE_GC\n" else "")
          <> maybe "" (\count -> "#define AIHC_SNAPSHOT_MINIMUM_COLLECTIONS " <> T.pack (show count) <> "\n") (snapshotFixtureMinimumCollections fixture)
          <> metadata
      )
    forM_ (snapshotFixtureCSource fixture) (TIO.writeFile cPath)
    (clangExit, _, clangErr) <-
      runClang
        backend
        ( [cPath | Just _ <- [snapshotFixtureCSource fixture]]
            <> ["-std=c11", "-Wall", "-Wextra", "-Werror", "-I", takeDirectory snapshotRuntime]
            <> runtimeIncludeArguments runtimeBuild
            <> [snapshotRuntime, metadataPath, unit, runtimeBuildArchive runtimeBuild, "-lm", "-lpthread", "-o", executablePath]
        )
    assertEqual ("clang failed to link the observed program:\n" <> clangErr) ExitSuccess clangExit
    (programExit, programOut, programErr) <- readProgram (programProcess backend executablePath (snapshotFixtureRtsArguments fixture)) ""
    case programExit of
      ExitSuccess -> do
        assertEqual "native stderr" "" programErr
        pure (Right (T.pack programOut))
      ExitFailure _ -> do
        assertEqual "native stdout" "" programOut
        let message = T.strip (T.pack programErr)
        pure (Left (fromMaybe message (T.stripPrefix "aihc runtime: " message)))

-- Programs

-- | Lower a program as a library module and link it with the Lir entry unit
-- and the C runtime.
compileProgramUnits :: NativeBackend -> GrinProgram -> IO [BackendOutput]
compileProgramUnits backend = compileProgramUnitsWith backend defaultModuleSettings False

-- | Lower a program with the given module settings. The flag gives the
-- entry unit the start of the cost-centre profiler.
compileProgramUnitsWith :: NativeBackend -> ModuleSettings -> Bool -> GrinProgram -> IO [BackendOutput]
compileProgramUnitsWith backend settings profile program = do
  let linkedProgram =
        program
          { grinGlobals =
              [ global {grinGlobalName = if grinGlobalName global == "main" then executableEntryName else grinGlobalName global}
              | global <- grinGlobals program
              ]
          }
  assertEqual "direct GRIN lint" [] (lintProgram linkedProgram)
  gc <- either (assertFailure . show) (pure . lowerGc) (toCpsGrin linkedProgram)
  moduleLir <- either (assertFailure . show) pure (lowerModule (backendLowerTarget backend) settings gc)
  entryLir <- either (assertFailure . show) pure (lowerEntry (backendLowerTarget backend) profile [])
  assertEqual "module Lir lint" [] (map renderLintError (lintModule moduleLir))
  assertEqual "entry Lir lint" [] (map renderLintError (lintModule entryLir))
  moduleUnit <-
    if backendTarget backend `elem` objectTargets
      then withTempDirectory "aihc-grin-object" $ \directory -> do
        let path = directory </> "stream.o"
            dump = directory </> "stream.lir"
        wroteSource <- compileGrinTo True settings FastCode (backendTarget backend) (Just dump) gc (directory </> "stream.s") path
        assertEqual "native object output" False wroteSource
        dumped <- loadModule dump >>= either (assertFailure . renderLoadError) pure
        assertEqual "incremental Lir dump lint" [] (map renderLintError (lintModule dumped))
        bytes <- BL.readFile path
        _ <- evaluate (BL.length bytes)
        when (backendTarget backend `elem` [LinuxAmd64, LinuxArm64]) $
          assertBool "ELF stack section is absent." (".note.GNU-stack\0" `BS.isInfixOf` BL.toStrict bytes)
        pure (BackendObject bytes)
      else compileUnit backend moduleLir
  entryUnit <- compileUnit backend entryLir
  pure [moduleUnit, entryUnit]

programTest :: NativeBackend -> String -> GrinProgram -> IO ()
programTest backend expected program = do
  units <- compileProgramUnits backend program
  when (backendRuns backend) $
    withProgramExecutable backend units $ \executablePath -> do
      (programExit, programOut, programErr) <- readProgram (programProcess backend executablePath []) ""
      assertEqual ("native stderr: " <> programErr) ExitSuccess programExit
      assertEqual "program stdout" expected programOut

-- | The object writer of a native target writes the module in parts, and
-- joins them into one object. A part names the functions, the info tables,
-- the static objects, and the helpers of the other parts. The least size of
-- zero gives parts to this small program. The object must be the same with
-- one thread and with four threads, and the program must link and give the
-- correct output.
--
-- With a template cache, an object must not depend on the modules that the
-- build compiled before it. Thus the object must be the same with an empty
-- cache and with a cache that has the machine code of the functions already.
-- The program with its functions in the reverse order fills that cache, so
-- the names of the values are different.
partsProgramTest :: NativeBackend -> String -> GrinProgram -> IO ()
partsProgramTest backend expected program =
  when (backendTarget backend `elem` objectTargets) $ do
    let linkedProgram =
          program
            { grinGlobals =
                [ global {grinGlobalName = if grinGlobalName global == "main" then executableEntryName else grinGlobalName global}
                | global <- grinGlobals program
                ]
            }
        reversedProgram = linkedProgram {grinFunctions = reverse (grinFunctions linkedProgram)}
        object threads templates source = withTempDirectory "aihc-grin-parts" $ \directory -> do
          gc <- either (assertFailure . show) (pure . lowerGc) (toCpsGrin source)
          let path = directory </> "parts.o"
          _ <- compileGrinToFor Wasm.Static (Just (ModuleParts 0 threads id templates)) Nothing False defaultModuleSettings FastCode (backendTarget backend) Nothing gc (directory </> "parts.s") path
          bytes <- BL.readFile path
          _ <- evaluate (BL.length bytes)
          pure bytes
    entryLir <- either (assertFailure . show) pure (lowerEntry (backendLowerTarget backend) False [])
    oneThread <- object 1 Nothing linkedProgram
    fourThreads <- object 4 Nothing linkedProgram
    emptyCache <- newTemplateCache
    compiled <- object 1 (Just emptyCache) linkedProgram
    filledCache <- newTemplateCache
    _ <- object 1 (Just filledCache) reversedProgram
    copied <- object 1 (Just filledCache) linkedProgram
    assertBool "the object does not depend on the number of threads" (oneThread == fourThreads)
    assertBool "the object does not depend on the content of the template cache" (compiled == copied)
    entryUnit <- compileUnit backend entryLir
    when (backendRuns backend) . forM_ [fourThreads, copied] $ \bytes ->
      withProgramExecutable backend [BackendObject bytes, entryUnit] $ \executablePath -> do
        (programExit, programOut, programErr) <- readProgram (programProcess backend executablePath []) ""
        assertEqual ("native stderr: " <> programErr) ExitSuccess programExit
        assertEqual "program stdout" expected programOut

-- | The number of a trap message in an object comes from the first function
-- that refers to it. @convert@ refers to the conversion message and then to
-- the division message. @divide@ refers to the division message only, and it
-- is before @convert@ in the reversed program that fills the cache.
trapOrderProgram :: Text
trapOrderProgram =
  T.unlines
    [ "primitive quotWord# :: WordRep/2",
      "primitive double2Int# :: IntRep/1",
      "primitive int2Double# :: DoubleRep/1",
      "primitive int2Word# :: WordRep/1",
      "constructor Nil/0 []",
      "foreign $ffi$putchar = unsafe \"putchar\" :: (int32) -> int32 ! pure",
      "pub global main = (P$main/[[]])",
      "",
      "$convert (n :: IntRep) (d :: WordRep) -> WordRep =",
      "  (x :: DoubleRep) <- primitive-call @DoubleRep int2Double# (n :: IntRep)",
      "  (i :: IntRep) <- primitive-call @IntRep double2Int# (x :: DoubleRep)",
      "  (w :: WordRep) <- primitive-call @WordRep int2Word# (i :: IntRep)",
      "  (q :: WordRep) <- primitive-call @WordRep quotWord# (w :: WordRep) (d :: WordRep)",
      "  constant (q :: WordRep)",
      "",
      "$divide (n :: WordRep) (d :: WordRep) -> WordRep =",
      "  (q :: WordRep) <- primitive-call @WordRep quotWord# (n :: WordRep) (d :: WordRep)",
      "  constant (q :: WordRep)",
      "",
      "$main -> BoxedRep Lifted =",
      "  (a :: WordRep) <- call @WordRep $convert (42 :: IntRep) (2 :: WordRep)",
      "  (b :: WordRep) <- call @WordRep $divide (a :: WordRep) (3 :: WordRep)",
      "  case (b :: WordRep) as tested :: WordRep of",
      "    7 ->",
      "      (out :: Int32Rep) <- foreign-call $ffi$putchar = unsafe \"putchar\" :: (int32) -> int32 ! pure with (75 :: Int32Rep)",
      "      store (CNil)",
      "    _ ->",
      "      store (CNil)"
    ]

-- | A program built with cost centres writes the report and the folded
-- stacks at exit. The allocation samples are the same on each run, so the
-- test examines them: @build@ allocates all the list cells, under the
-- stack of @main@, and the recursion of @build@ does not make the stack
-- deeper. A time sample depends on the timer, so the test does not examine
-- the ticks.
costCentreProfileTest :: NativeBackend -> IO ()
costCentreProfileTest backend = do
  program <- either (assertFailure . Grin.renderParseError) pure (parseProgram costCentreProgram)
  units <- compileProgramUnitsWith backend defaultModuleSettings {moduleProfileCostCentres = True} True program
  when (backendRuns backend) $
    withProgramExecutable backend units $ \executablePath ->
      withTempDirectory "aihc-cost-profile" $ \directory -> do
        let reportPath = directory </> "program.prof"
            foldedPath = directory </> "program.folded"
        (programExit, _, programErr) <-
          readProgram
            (programProcess backend executablePath []) {env = Just [("AIHC_PROFILE", reportPath), ("AIHC_PROFILE_ALLOCATION_BYTES", "4096")]}
            ""
        assertEqual ("native stderr: " <> programErr) ExitSuccess programExit
        report <- TIO.readFile reportPath
        folded <- doesFileExist foldedPath
        assertBool "the folded stacks exist" folded
        when (backendTarget backend == AppleArm64) $ do
          -- The default profile must account for the final instruction interval.
          if "instruction counter unavailable" `T.isInfixOf` report
            then do
              instructionFile <- doesFileExist (directory </> "program.instructions.folded")
              assertBool "the profiler omits unavailable instruction counts" (not instructionFile)
            else do
              let values = [read (T.unpack n) :: Integer | line <- T.lines report, ["instructions", "=", n] <- [T.words line]]
              assertBool "the report includes the worker instruction count" (length values == 1 && all (> 0) values)
              weights <- T.lines <$> TIO.readFile (directory </> "program.instructions.folded")
              let assigned = sum [read (T.unpack n) :: Integer | line <- weights, n : _ <- [reverse (T.words line)]]
                  unassigned = [read (T.unpack n) :: Integer | line <- T.lines report, ["unassigned", "instructions", "=", n] <- [T.words line]]
              assertEqual "the folded stacks and the unassigned instructions give the total" values (map (+ assigned) unassigned)
        -- The tree lines: the name, the module, the package, the number,
        -- the ticks, the bytes, and four percentages.
        let treeLines = [(T.length line - T.length (T.stripStart line), fields) | line <- dropWhile (not . T.isPrefixOf "COST CENTRE") (drop 1 (dropWhile (not . T.isPrefixOf "COST CENTRE") (T.lines report))), fields@(_ : _ : _ : _ : _ : _ : _) <- [T.words line]]
            stacks = [(indent, name, bytes) | (indent, name : _ : _ : _ : _ : bytes : _) <- treeLines]
        case [stack | stack@(_, name, _) <- stacks, name `elem` ["MAIN", "main", "build"]] of
          [(0, "MAIN", _), (1, "main", _), (2, "build", bytes)] ->
            -- 20000 cells of three words is 480000 bytes. The samples come
            -- at the refills of the nursery, so the bytes after the last
            -- refill are not in a sample.
            assertBool ("the bytes of build: " <> T.unpack bytes) (read (T.unpack bytes) >= (400000 :: Integer))
          other -> assertFailure ("the stacks of MAIN, main, and build: " <> show other <> "\n" <> T.unpack report)

-- | A unit built with an info table map puts the address of its table in
-- the registry section, and the eventlog gives one IPE event for each
-- entry. An event holds the info table address and six texts with a final
-- zero: the table name, the closure type, the type, the label, the
-- module, and the source location. The constructor @Cons@ has a node
-- table, closure type 1. The call of @build@ that is not a tail call
-- returns to a continuation of @build@, closure type 30. Without the map,
-- the eventlog has no IPE event.
infoTableMapEventlogTest :: NativeBackend -> IO ()
infoTableMapEventlogTest backend = do
  parsed <- either (assertFailure . Grin.renderParseError) pure (parseProgram costCentreProgram)
  let program = parsed {grinSourceLocations = Map.fromList [("$build", GrinSourceLocation "Build.hs" 3 1 9 47)]}
  units <- compileProgramUnitsWith backend defaultModuleSettings {moduleInfoTableMap = True} False program
  when (backendRuns backend) $
    withProgramExecutable backend units $ \executablePath ->
      withTempDirectory "aihc-info-table-map" $ \directory -> do
        let eventlogPath = directory </> "program.eventlog"
        (programExit, _, programErr) <- readProgram (programProcess backend executablePath ["+RTS", "-l", "-ol" <> eventlogPath, "-RTS"]) ""
        assertEqual ("native stderr: " <> programErr) ExitSuccess programExit
        eventlog <- BS.readFile eventlogPath
        let texts = BS.concat . map (<> "\0")
        assertBool "the IPE event of the table of Cons" (texts ["Cons", "1", "", "Cons", "", ":"] `BS.isInfixOf` eventlog)
        assertBool "the IPE event of a continuation of build" (texts ["30", "", "build", "", "Build.hs:3:1-9:47"] `BS.isInfixOf` eventlog)

-- | A tree of one stack holds only MAIN, so each sample has a stack that
-- is not in the tree. The sample must give its costs to MAIN, and the
-- report must give them as incomplete. Before, the profiler dropped such a
-- sample and its costs. The table of cost centres must still give the
-- allocation to @build@, the running function of each allocation sample.
costCentreFullTreeTest :: NativeBackend -> IO ()
costCentreFullTreeTest backend = do
  program <- either (assertFailure . Grin.renderParseError) pure (parseProgram costCentreProgram)
  units <- compileProgramUnitsWith backend defaultModuleSettings {moduleProfileCostCentres = True} True program
  when (backendRuns backend) $
    withProgramExecutable backend units $ \executablePath ->
      withTempDirectory "aihc-cost-profile" $ \directory -> do
        let reportPath = directory </> "program.prof"
        (programExit, _, programErr) <-
          readProgram
            (programProcess backend executablePath [])
              { env =
                  Just
                    [ ("AIHC_PROFILE", reportPath),
                      ("AIHC_PROFILE_ALLOCATION_BYTES", "4096"),
                      ("AIHC_PROFILE_STACKS", "1")
                    ]
              }
            ""
        assertEqual ("native stderr: " <> programErr) ExitSuccess programExit
        report <- TIO.readFile reportPath
        -- The header lines, without the parentheses.
        let header = map (map (T.filter (/= '(')) . T.words) (T.lines report)
            number = read . T.unpack :: Text -> Integer
            totalTicks = [number n | "total" : "time" : "=" : _ : "secs" : n : "ticks" : _ <- header]
            totalBytes = [number n | "total" : "alloc" : "=" : n : _ <- header]
            incomplete = [(number t, number b) | "incomplete" : "=" : _ : "samples" : t : "ticks," : b : _ <- header]
            -- The table of cost centres: the name, the module, the
            -- package, %time, and %alloc. On Apple silicon, the table
            -- has a sixth column, %instructions.
            centres = takeWhile (not . T.isPrefixOf "COST CENTRE") (drop 1 (dropWhile (not . T.isPrefixOf "COST CENTRE") (T.lines report)))
            buildAlloc = [read (T.unpack alloc) :: Double | "build" : _ : _ : _ : alloc : _ <- map T.words centres]
        case (totalTicks, totalBytes, incomplete) of
          ([ticks], [bytes], [(lostTicks, lostBytes)]) -> do
            -- See costCentreProfileTest for the bytes of build.
            assertBool ("the total bytes: " <> show bytes) (bytes >= 400000)
            assertEqual "the incomplete ticks" ticks lostTicks
            assertEqual "the incomplete bytes" bytes lostBytes
            assertBool ("the %alloc of build: " <> show buildAlloc <> "\n" <> T.unpack report) (case buildAlloc of [alloc] -> alloc >= 90; _ -> False)
          _ -> assertFailure ("the totals and the incomplete costs:\n" <> T.unpack report)

-- | @main@ builds a list of 20000 cells with a recursion that is not a
-- tail call, so each level pushes a continuation frame of @build@.
costCentreProgram :: Text
costCentreProgram =
  T.unlines
    [ "primitive -# :: IntRep/2",
      "constructor Nil/0 []",
      "constructor Cons/2 [IntRep, BoxedRep Lifted]",
      "pub global main = (P$main/[[]])",
      "",
      "$build (n :: IntRep) -> BoxedRep Lifted =",
      "  case (n :: IntRep) as tested :: IntRep of",
      "    0 ->",
      "      store (CNil)",
      "    _ ->",
      "      (m :: IntRep) <- primitive-call @IntRep -# (n :: IntRep) (1 :: IntRep)",
      "      (rest :: BoxedRep Lifted) <- call @(BoxedRep Lifted) $build (m :: IntRep)",
      "      store (CCons (n :: IntRep) (rest :: BoxedRep Lifted))",
      "",
      "$main -> BoxedRep Lifted =",
      "  (list :: BoxedRep Lifted) <- call @(BoxedRep Lifted) $build (20000 :: IntRep)",
      "  store (CNil)"
    ]

-- | A profile build gives each heap object an era word, also the closure
-- that the shared apply helper makes for a partial application. An inline
-- shrink of a byte array moves the era word to the new end. The program
-- makes many such objects and keeps them across collections. With
-- -he and -i0, each collection takes a census. A closure without its era
-- word makes the census read the next word as the era, and that word is
-- not era 1. Thus, each census must have only the band of era 1.
heapEraPartialTest :: NativeBackend -> IO ()
heapEraPartialTest backend = do
  program <- either (assertFailure . Grin.renderParseError) pure (parseProgram heapEraPartialProgram)
  units <- compileProgramUnitsWith backend defaultModuleSettings {moduleHeapEras = True} False program
  when (backendRuns backend) $
    withProgramExecutableUsing backend heapErasCArguments units $ \executablePath ->
      withTempDirectory "aihc-heap-eras" $ \directory -> do
        (programExit, _, programErr) <-
          readProgram (programProcess backend executablePath ["+RTS", "-he", "-i0", "-po" <> (directory </> "heap"), "-RTS"]) ""
        assertEqual ("native stderr: " <> programErr) ExitSuccess programExit
        profile <- readFile (directory </> "heap.hp")
        -- The bands are the lines between BEGIN_SAMPLE and END_SAMPLE.
        let sampleLines = go False (lines profile)
              where
                go _ [] = []
                go inside (line : rest) = case words line of
                  "BEGIN_SAMPLE" : _ -> go True rest
                  "END_SAMPLE" : _ -> go False rest
                  _ -> [line | inside] <> go inside rest
            bands = [band | line <- sampleLines, [band, _] <- [words line]]
        assertBool ("the program has a census with bytes:\n" <> profile) (not (null bands))
        assertEqual ("the bands of the census:\n" <> profile) ["1"] (Set.toList (Set.fromList bands))

-- | The second call to $step keeps 330 values in a frame. The code after
-- that call takes the frame, makes an object with 150 of the values, and
-- pushes a frame with the other 180. After a collection at that object, the
-- code runs again above the frame that it takes. One stack chunk has no room
-- for the two frames, so the pushed frame must go to the next chunk. The
-- loop allocates 24 MB, so some of the collections occur at that object.
largeFrameProgram :: Text
largeFrameProgram =
  T.unlines $
    [ "primitive +# :: IntRep/2",
      "constructor Nil/0 []",
      "constructor Large/150 [" <> T.intercalate ", " (replicate 150 "IntRep") <> "]",
      "foreign " <> putchar,
      "pub global main = (P$main/[[]])",
      "",
      "$step (n :: IntRep) -> IntRep =",
      "  constant (n :: IntRep)",
      "",
      "$main -> BoxedRep Lifted =",
      "  call @(BoxedRep Lifted) $loop (20000 :: IntRep)",
      "",
      "$loop (k :: IntRep) -> BoxedRep Lifted =",
      "  case (k :: IntRep) as tested :: IntRep of",
      "    0 ->",
      "      (out :: Int32Rep) <- foreign-call " <> putchar <> " with (75 :: Int32Rep)",
      "      store (CNil)",
      "    _ ->",
      "      (n :: IntRep) <- call @IntRep $step (1 :: IntRep)"
    ]
      <> ["      " <> add ("x" <> number index) "n" (number index <> " :: IntRep") | index <- [1 .. 330]]
      <> [ "      (a :: IntRep) <- call @IntRep $step (n :: IntRep)",
           "      (large :: BoxedRep Lifted) <- store (CLarge " <> fields "x" [1 .. 150] <> ")",
           "      (s0 :: IntRep) <- call @IntRep $step (0 :: IntRep)",
           "      case (large :: BoxedRep Lifted) as object :: BoxedRep Lifted of",
           "        data Large " <> fields "y" [1 .. 150] <> " ->"
         ]
      <> map ("          " <>) (sums "y" [1 .. 150] <> sums "x" [151 .. 330])
      <> [ "          case (s330 :: IntRep) as total :: IntRep of",
           -- The sum of the values from 2 to 331.
           "            54945 ->",
           "              " <> add "m" "k" "-1 :: IntRep",
           "              call @(BoxedRep Lifted) $loop (m :: IntRep)",
           "            _ ->",
           "              store (CNil)"
         ]
  where
    number :: Int -> Text
    number = T.pack . show
    putchar = "$ffi$putchar = unsafe \"putchar\" :: (int32) -> int32 ! pure"
    fields name indexes = T.unwords ["(" <> name <> number index <> " :: IntRep)" | index <- indexes]
    add result left right = "(" <> result <> " :: IntRep) <- primitive-call @IntRep +# (" <> left <> " :: IntRep) (" <> right <> ")"
    sums name indexes = [add ("s" <> number index) ("s" <> number (index - 1)) (name <> number index <> " :: IntRep") | index <- indexes]

-- | Build a list of cells. Each cell has a closure of $pair with one of its
-- two arguments and a byte array of 64 bytes that shrinks to 16 bytes. The
-- apply is generic, so the shared apply helper makes each closure.
heapEraPartialProgram :: Text
heapEraPartialProgram =
  T.unlines
    [ "primitive -# :: IntRep/2",
      "primitive newByteArray# :: BoxedRep Unlifted/1",
      "primitive shrinkMutableByteArray# :: TupleRep []/2",
      "constructor Nil/0 []",
      "constructor Cell/3 [BoxedRep Lifted, BoxedRep Unlifted, BoxedRep Lifted]",
      "pub global main = (P$main/[[]])",
      "",
      "$pair (x :: BoxedRep Lifted) (y :: BoxedRep Lifted) -> BoxedRep Lifted =",
      "  eval @(BoxedRep Lifted) (x :: BoxedRep Lifted)",
      "",
      "$build (n :: IntRep) (x :: BoxedRep Lifted) -> BoxedRep Lifted =",
      "  case (n :: IntRep) as tested :: IntRep of",
      "    0 ->",
      "      store (CNil)",
      "    _ ->",
      "      (m :: IntRep) <- primitive-call @IntRep -# (n :: IntRep) (1 :: IntRep)",
      "      (f :: BoxedRep Lifted) <- store (P$pair/2)",
      "      (g :: BoxedRep Lifted) <- apply @(BoxedRep Lifted) (f :: BoxedRep Lifted) (x :: BoxedRep Lifted)",
      "      (bytes :: BoxedRep Unlifted) <- primitive-call @(BoxedRep Unlifted) newByteArray# (64 :: IntRep)",
      "      () <- primitive-call @(TupleRep []) shrinkMutableByteArray# (bytes :: BoxedRep Unlifted) (16 :: IntRep)",
      "      (rest :: BoxedRep Lifted) <- call @(BoxedRep Lifted) $build (m :: IntRep) (x :: BoxedRep Lifted)",
      "      store (CCell (g :: BoxedRep Lifted) (bytes :: BoxedRep Unlifted) (rest :: BoxedRep Lifted))",
      "",
      "$main -> BoxedRep Lifted =",
      "  (nil :: BoxedRep Lifted) <- store (CNil)",
      "  (list :: BoxedRep Lifted) <- call @(BoxedRep Lifted) $build (200000 :: IntRep) (nil :: BoxedRep Lifted)",
      "  store (CNil)"
    ]

stdioTest :: NativeBackend -> IO ()
stdioTest backend = do
  units <- compileProgramUnits backend stdioSchedulerProgram
  when (backendRuns backend) $
    withProgramExecutable backend units $ \executablePath -> do
      (Just childInput, Just childOutput, Just childError, processHandle) <-
        createProcess (programProcess backend executablePath []) {std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe}
      threadDelay 50000
      hPutStr childInput "Buffered async IO\n"
      hFlush childInput
      hClose childInput
      programOut <- TIO.hGetContents childOutput
      programErr <- TIO.hGetContents childError
      programExit <- waitForProcess processHandle
      assertEqual ("native stderr: " <> T.unpack programErr) ExitSuccess programExit
      assertEqual "async stdout" "Buffered async IO\n" programOut

withProgramExecutable :: NativeBackend -> [BackendOutput] -> (FilePath -> IO ()) -> IO ()
withProgramExecutable backend = withProgramExecutableUsing backend []

-- | Like 'withProgramExecutable', with a runtime archive that has these
-- extra C arguments.
withProgramExecutableUsing :: NativeBackend -> [String] -> [BackendOutput] -> (FilePath -> IO ()) -> IO ()
withProgramExecutableUsing backend extraCArguments units action =
  withTempDirectory "aihc-lir-program" $ \directory -> do
    runtimeBuild <- nativeRuntimeBuild backend extraCArguments
    unitPaths <- forM (zip [0 :: Int ..] units) $ \(index, unit) -> writeUnit backend directory ("program-" <> show index) unit
    let executablePath = directory </> "program"
    (clangExit, _, clangErr) <-
      -- This step links the units against the runtime archive and compiles no
      -- C, so it carries no C compile flags: a toolchain that injects its own
      -- preprocessor flags would report every one of them as unused.
      runClang backend (unitPaths <> [runtimeBuildArchive runtimeBuild, "-lm", "-lpthread", "-o", executablePath])
    assertEqual ("clang failed to link the program:\n" <> clangErr) ExitSuccess clangExit
    action executablePath

-- | The runtime archive of one link. Every link with the same target
-- shares one archive, and takes the include directories first and the
-- archive last, so the test stays independent of how the runtime is put
-- together.
nativeRuntimeBuild :: NativeBackend -> [String] -> IO RuntimeBuild
nativeRuntimeBuild backend extraCArguments =
  cachedRuntimeArchive (backendTarget backend) (["-std=c11", "-Wall", "-Wextra", "-Werror", "-DAIHC_NO_TICKER"] <> extraCArguments)

runtimeIncludeArguments :: RuntimeBuild -> [String]
runtimeIncludeArguments build =
  ["-I" <> include | include <- runtimeBuildIncludeDirectories build]

withTempDirectory :: String -> (FilePath -> IO value) -> IO value
withTempDirectory template = bracket acquire removeDirectoryRecursive
  where
    acquire = do
      temporary <- getTemporaryDirectory
      (path, handle) <- openTempFile temporary template
      hClose handle
      removeFile path
      createDirectory path
      pure path
