{-# LANGUAGE OverloadedStrings #-}

-- | The Lir pipeline on WebAssembly. Every fixture and program is lowered
-- for the wasm32 target and compiled to assembly. When the WebAssembly
-- toolchain is installed, the Lir evaluation fixtures run as core modules
-- under wasmtime and the scheduler programs run as WASI P3 components.
module Test.Wasm.Spec (tests) where

import Aihc.Cli.Backend (compileEntryObject)
import Aihc.Grin hiding (renderParseError)
import Aihc.Grin qualified as Grin
import Aihc.Lir
import Aihc.Lir.Interpret (Value (..), renderValues)
import Aihc.Lir.Lower (defaultModuleSettings, lowerEntry, lowerModule, wasip3Target)
import Aihc.Native (NativeTarget (Wasm32Wasip3), WasmSysroot (..), backendCompiler, executableEntryName, renderLinkedGlobalSymbol, wasmClangCommand, wasmSysroot)
import Aihc.Parser.Syntax (Extension (MagicHash, UnboxedTuples))
import Aihc.Resolve (PackageId (..))
import Aihc.Testing.ExceptionProgram (synchronousExceptionProgram)
import Aihc.Testing.RuntimeArchive (RuntimeBuild (..), buildRuntimeArchive, runtimeSourceRoot, withFixtureRuntimeUnits)
import Aihc.Testing.SchedulerProgram (blackholeSchedulerProgram, schedulerProgram)
import Aihc.Wasm (wasip3WorldPath)
import Aihc.Wasm.Engine (EngineValue (..), callFunction, engineNodeCommand, linkImage, linkSharedModule, loadSharedModule, runIndexedClosure, withEngine, withNativeEngine)
import Aihc.Wasm.Lir (CodeModel (..), compileLirModule, compileLirModuleFor)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, unless)
import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.List (sort)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import Data.Yaml qualified as Y
import GHC.Float (castWord32ToFloat, castWord64ToDouble)
import GrinGolden qualified
import System.Directory (createDirectory, findExecutable, getPermissions, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile, setOwnerExecutable, setPermissions)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeExtension, (</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcess, readProcessWithExitCode)
import Test.Lir.AsmSuite (AsmBackend (..))
import Test.Lir.AsmSuite qualified as AsmSuite
import Test.Lir.NativeSuite (uncheckedTraps)
import Test.Lir.NativeSuite qualified as Source
import Test.Lir.Observed (forceCollection, lowerObservedProgram)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | The tools that run WebAssembly here, when they are installed.
data WasmTools = WasmTools
  { toolsClang :: !FilePath,
    toolsClangArguments :: ![String],
    toolsComponents :: !Bool
  }

tests :: IO TestTree
tests = do
  root <- fromMaybe "." <$> lookupEnv "AIHC_TEST_ROOT"
  tools <- findWasmTools
  let directory = root </> "bin" </> "aihc" </> "compiler" </> "lir" </> "test" </> "Test" </> "Fixtures" </> "lir" </> "eval"
      snapshotDirectory = root </> "bin" </> "aihc" </> "compiler" </> "grin" </> "test" </> "Test" </> "Fixtures" </> "grin-snapshot"
      lowerDirectory = root </> "bin" </> "aihc" </> "compiler" </> "lir" </> "test" </> "Test" </> "Fixtures" </> "lir" </> "lower"
  names <- sort . filter ((== ".lir") . takeExtension) <$> listDirectory directory
  snapshots <- sort . filter ((== ".yaml") . takeExtension) <$> listDirectory snapshotDirectory
  let callbackDirectory = root </> "bin/aihc/compiler/native/test/Test/Fixtures/source-snapshot"
  callbacks <- sort . filter (\name -> "foreign-wrapper" `T.isPrefixOf` T.pack name && takeExtension name == ".yaml") <$> listDirectory callbackDirectory
  lowerFixtures <- sort . filter ((== ".yaml") . takeExtension) <$> listDirectory lowerDirectory
  assembly <-
    AsmSuite.tests
      AsmBackend
        { asmBackendName = "aihc-wasm",
          asmBackendExtension = ".wasm.s",
          asmBackendRender = either (Left . show) Right . compileLirModule
        }
  pure
    ( testGroup
        "aihc-wasm"
        [ testGroup "callback source fixtures" (map (callbackSourceTest tools callbackDirectory) callbacks),
          testGroup "Lir evaluation fixtures" (map (fixtureTest tools directory) names),
          assembly,
          testGroup "GRIN heap snapshots lowered for wasm32" (map (snapshotTest snapshotDirectory) snapshots),
          testGroup "static data fixtures lowered for wasm32" (map (snapshotTest lowerDirectory) lowerFixtures),
          testCase "a word-scaled address offset counts four bytes" wordOffsetTest,
          testCase "a position-independent module reads a symbol address from the Global Offset Table" positionIndependentTest,
          testCase "an engine loads shared modules into a live image" (sharedModuleTest tools),
          testCase "an image links an object that uses a thread function of the libc" (imageThreadTest tools),
          testCase "an image that reads the environment gets only an empty PATH" (imageEnvironmentTest tools),
          testCase "an engine reads a line that starts at the end of a full read buffer" bufferEndTest,
          testGroup
            "programs through Lir"
            [ testCase "runs fork# and yield# with FIFO scheduling" (programTest tools "PCAB" schedulerProgram),
              testCase "catches a synchronous exception" (programTest tools "E" synchronousExceptionProgram),
              testCase "blocks and wakes threads that enter a shared blackhole" (programTest tools "TA" blackholeSchedulerProgram)
            ]
        ]
    )

-- | The WebAssembly Clang, the linker, and wasmtime run the fixtures. The
-- component tools also run the programs.
findWasmTools :: IO (Maybe WasmTools)
findWasmTools = do
  override <- lookupEnv "AIHC_WASM_CLANG"
  let (clang, targetArguments) = wasmClangCommand override
  supported <- clangSupportsWasm clang
  linker <- findExecutable "wasm-ld"
  wasmtime <- findExecutable "wasmtime"
  wasmTools <- findExecutable "wasm-tools"
  componentLinker <- findExecutable "wasm-component-ld"
  pure $
    if supported && isJust linker && isJust wasmtime
      then Just WasmTools {toolsClang = clang, toolsClangArguments = targetArguments, toolsComponents = isJust wasmTools && isJust componentLinker}
      else Nothing

clangSupportsWasm :: FilePath -> IO Bool
clangSupportsWasm clang = do
  result <- try (readProcess clang ["-print-targets"] "") :: IO (Either IOException String)
  pure $ case result of
    Left _ -> False
    Right targets -> any isWasmTarget (lines targets)
  where
    isWasmTarget line =
      case words line of
        target : _ -> target == "wasm32"
        [] -> False

-- | A word-scaled address offset is four bytes here and eight bytes on a
-- 64-bit target, which is what lets one fixture walk a table of @ptr@ and
-- @code@ fields on both.
wordOffsetTest :: IO ()
wordOffsetTest = do
  assembly <- compileText (wordScaledModule (Address (OperandLiteral (LitSymbol (Symbol "table"))) 0 2 [] AnyRegion) (byteAlignment 1))
  assertBool ("two words is offset 8, not 16: " <> T.unpack assembly) ("i32.load\t8" `T.isInfixOf` assembly)

-- | A shared module does not know its load address. Thus, its code must not
-- contain the address of a symbol as a constant, and a later module must be
-- able to refer to its exported symbols.
positionIndependentTest :: IO ()
positionIndependentTest = do
  let lirModule = wordScaledModule (Address (OperandLiteral (LitSymbol (Symbol "table"))) 0 0 [] AnyRegion) (byteAlignment 1)
  assembly <- either (assertFailure . ("WebAssembly backend failed: " <>) . show) pure (compileLirModuleFor PositionIndependent lirModule)
  assertBool ("the address comes from the table: " <> T.unpack assembly) ("global.get\t.Ltable@GOT" `T.isInfixOf` assembly)
  assertBool ("the address is not a constant: " <> T.unpack assembly) (not ("i32.const\t.Ltable" `T.isInfixOf` assembly))
  assertBool ("the exported function is visible: " <> T.unpack assembly) (not ("\t.hidden\tmain" `T.isInfixOf` assembly))

-- | An engine loads two shared modules into an instance of an image. The
-- first module reads and writes data of the image, calls a function of the
-- image, and uses its own data and its own function table entry. The second
-- module calls a function of the first module. The test runs only when the
-- WebAssembly toolchain and Node.js are installed.
sharedModuleTest :: Maybe WasmTools -> IO ()
sharedModuleTest tools = do
  node <- engineNodeCommand >>= findExecutable
  case tools of
    Just available | isJust node ->
      withTempDirectory "aihc-wasm-shared" $ \directory -> do
        let image = directory </> "image.wasm"
            first = directory </> "first.wasm"
            second = directory </> "second.wasm"
        imageObject <- assemble available directory "image" Static imageSource
        firstObject <- assemble available directory "first" PositionIndependent firstSharedSource
        secondObject <- assemble available directory "second" PositionIndependent secondSharedSource
        linkImage image [imageObject] [] []
        linkSharedModule first [firstObject] []
        linkSharedModule second [secondObject] []
        results <- withEngine Nothing image $ \engine -> do
          loadSharedModule engine first
          loadSharedModule engine second
          sequence
            [ callFunction engine "first_entry" [],
              callFunction engine "first_entry" [],
              callFunction engine "second_entry" [EngineI64 21]
            ]
        -- The counter starts at 40. A call gives counter + 2 * counter + 2
        -- and stores that value in the counter.
        assertEqual "results" [Just 122, Just 368, Just 42] results
    _ -> pure ()
  where
    assemble available directory name model source = do
      parsed <- either (assertFailure . renderParseError) pure (parseModule source)
      assembly <- either (assertFailure . ("WebAssembly backend failed: " <>) . show) pure (compileLirModuleFor model parsed)
      let assemblyPath = directory </> name <> ".s"
          objectPath = directory </> name <> ".o"
      TIO.writeFile assemblyPath assembly
      (_, backendArguments) <- backendCompiler Wasm32Wasip3
      runTool (toolsClang available) (backendArguments <> ["-c", assemblyPath, "-o", objectPath])
      pure objectPath
    imageSource =
      T.unlines
        [ "export data mut @image_counter align 8 = { i64 40 }",
          "export func @image_add(%a: i64, %b: i64) -> i64 cc c {",
          "entry:",
          "  %sum = add i64 %a, %b",
          "  return %sum",
          "}"
        ]
    firstSharedSource =
      T.unlines
        [ "extern data @image_counter",
          "extern func @image_add(i64, i64) -> i64 cc c",
          "data @local align 8 = { i64 2 }",
          "data @table align 8 = { ptr @image_counter, code @double, ptr @local }",
          "export func @double(%value: i64) -> i64 {",
          "entry:",
          "  %result = add i64 %value, %value",
          "  return %result",
          "}",
          "export func @first_entry() -> i64 cc c {",
          "entry:",
          "  %counter = load i64 [@image_counter] align 8",
          "  %pointer = load ptr [@table] align 1 word",
          "  %again = load i64 [%pointer] align 8",
          "  %function = load code [@table + 1 word] align 1 word",
          "  %same = eq code %function, @double",
          "  br %same, known, unknown",
          "known:",
          "  %doubled = call.indirect %function(%again) : (i64) -> i64",
          "  %localPointer = load ptr [@table + 2 words] align 1 word",
          "  %local = load i64 [%localPointer] align 8",
          "  %sum = call @image_add(%counter, %doubled)",
          "  %total = add i64 %sum, %local",
          "  store i64 %total, [@image_counter] align 8",
          "  return %total",
          "unknown:",
          "  return 0",
          "}"
        ]
    secondSharedSource =
      T.unlines
        [ "extern func @double(i64) -> i64",
          "export func @second_entry(%value: i64) -> i64 cc c {",
          "entry:",
          "  %result = call @double(%value)",
          "  return %result",
          "}"
        ]

-- | An object of a package can use a thread function of the libc, such as
-- @pthread_self@. The linker then takes the task hook of the libc into the
-- image, and the image link must make the globals that the hook reads.
imageThreadTest :: Maybe WasmTools -> IO ()
imageThreadTest tools = do
  node <- engineNodeCommand >>= findExecutable
  case tools of
    Just available | isJust node ->
      withTempDirectory "aihc-wasm-thread" $ \directory -> do
        sysroot <- wasmSysroot
        runtimeRoot <- runtimeSourceRoot
        let image = directory </> "image.wasm"
            source = directory </> "thread.c"
            object = directory </> "thread.o"
            shimObject = directory </> "libc-shims.o"
        writeFile source "#include <pthread.h>\nint image_thread(void) { return pthread_self() != 0; }\n"
        (_, backendArguments) <- backendCompiler Wasm32Wasip3
        runTool (toolsClang available) (backendArguments <> ["-O1", "-std=c11", "-isystem", wasmSysrootInclude sysroot, "-c", source, "-o", object])
        runTool (toolsClang available) (backendArguments <> ["-O1", "-std=c11", "-c", runtimeRoot </> "wasm" </> "aihc_wasip3_libc.c", "-o", shimObject])
        linkImage image [object, shimObject] [] []
        result <- withEngine Nothing image $ \engine -> callFunction engine "image_thread" []
        assertEqual "the thread of the engine" (Just 1) result
    _ -> pure ()

-- | The libc of an image asks the host for the environment when code
-- reads it. The engine gives only the variable PATH with an empty value,
-- and not the environment of the build machine.
imageEnvironmentTest :: Maybe WasmTools -> IO ()
imageEnvironmentTest tools = do
  node <- engineNodeCommand >>= findExecutable
  case tools of
    Just available | isJust node ->
      withTempDirectory "aihc-wasm-environment" $ \directory -> do
        sysroot <- wasmSysroot
        runtimeRoot <- runtimeSourceRoot
        let image = directory </> "image.wasm"
            source = directory </> "environment.c"
            object = directory </> "environment.o"
            shimObject = directory </> "libc-shims.o"
        writeFile source "#include <stdlib.h>\n#include <string.h>\nextern char **environ;\nint image_environment(void) { return getenv(\"HOME\") == 0 && environ != 0 && environ[0] != 0 && strcmp(environ[0], \"PATH=\") == 0 && environ[1] == 0; }\n"
        (_, backendArguments) <- backendCompiler Wasm32Wasip3
        runTool (toolsClang available) (backendArguments <> ["-O1", "-std=c11", "-isystem", wasmSysrootInclude sysroot, "-c", source, "-o", object])
        runTool (toolsClang available) (backendArguments <> ["-O1", "-std=c11", "-c", runtimeRoot </> "wasm" </> "aihc_wasip3_libc.c", "-o", shimObject])
        linkImage image [object, shimObject] [] []
        -- The constructors of the libc read the environment, as at the
        -- start of the guest.
        result <- withEngine Nothing image $ \engine -> do
          _ <- callFunction engine "__wasm_call_ctors" []
          callFunction engine "image_environment" []
        assertEqual "an environment with only an empty PATH" (Just 1) result
    _ -> pure ()

-- | The lines of a native engine fill the 8192 bytes of the read buffer of
-- the compiler exactly: the 3 bytes of the first "ok" and the 8189 bytes of
-- a request. The reply of the closure then starts at the end of a full
-- buffer. The hIsEOF of an older aihc-base reads zero bytes there, and the
-- compiler then stops the engine before its reply.
bufferEndTest :: IO ()
bufferEndTest = do
  temporary <- getTemporaryDirectory
  bracket (openTempFile temporary "aihc-engine.sh") (removeFile . fst) $ \(program, handle) -> do
    hClose handle
    writeFile program ("#!/bin/sh\necho ok\nread command\necho 'request " <> replicate 8180 '0' <> "'\nread reply\necho ok\n")
    permissions <- getPermissions program
    setPermissions program (setOwnerExecutable True permissions)
    messages <- withNativeEngine Nothing program $ \engine -> runIndexedClosure engine (\_ -> pure mempty) 0
    assertEqual "the messages of the closure" [] messages

wordScaledModule :: Address -> Alignment -> Module
wordScaledModule address alignment =
  Module
    [ ItemData (DataItem (Symbol "table") Internal False 8 (replicate 4 (DataCode (Just (Symbol "main"))))),
      ItemFunction
        Function
          { functionName = Symbol "main",
            functionParameters = [],
            functionResults = [Ptr],
            functionConvention = AihcConvention,
            functionLinkage = Export,
            functionBlocks =
              [ Block
                  { blockLabel = Label "entry",
                    blockParameters = [],
                    blockInstructions = [Instruction [Var "slot"] (Load Ptr address alignment)],
                    blockTerminator = Return [OperandVar (Var "slot")],
                    blockCold = False
                  }
              ]
          }
    ]

compileText :: Module -> IO Text
compileText lirModule = either (assertFailure . ("WebAssembly backend failed: " <>) . show) pure (compileLirModule lirModule)

fixtureTest :: Maybe WasmTools -> FilePath -> FilePath -> TestTree
fixtureTest tools directory name = testCase name $ do
  source <- TIO.readFile (directory </> name)
  parsed <- either (assertFailure . renderParseError) pure (parseModule source)
  expanded <- either (assertFailure . renderLoadError) pure =<< expandIncludes TIO.readFile (directory </> name) parsed
  lirModule <- withFixtureRuntimeUnits source expanded
  let resultTypes = concat [functionResults function | ItemFunction function <- moduleItems lirModule, functionName function == Symbol "main"]
      wrapped = Module (moduleItems lirModule <> [ItemFunction (testWrapper resultTypes)])
  assembly <- compileText wrapped
  assertBool "declares the test entry" (".functype\taihc_lir_test_main (i32) -> (i64)" `T.isInfixOf` assembly)
  case tools of
    Just available | name `notElem` uncheckedTraps -> do
      (exit, out, err) <- runFixture available assembly
      case (headerValues "expect" source, headerValues "expect-trap" source) of
        ([expected], []) -> do
          assertEqual ("exit status, stderr: " <> err) ExitSuccess exit
          words' <- mapM parseWord (lines out)
          let values = zipWith decode resultTypes words'
              actual = T.splitOn ", " (renderValues resultTypes values)
              -- Addresses differ between the interpreter and the WebAssembly run.
              comparable = [(want, got) | (ty, want, got) <- zip3 resultTypes (T.splitOn ", " expected) actual, ty `notElem` [Ptr, Code]]
          assertEqual "result count" (length resultTypes) (length words')
          assertEqual "results" (map fst comparable) (map snd comparable)
        ([], [expectedTrap]) -> do
          assertBool "trap exit status" (exit /= ExitSuccess)
          assertEqual "trap message" (expectedTrap <> "\n") (T.pack err)
        _ -> assertFailure "fixture has no single expectation"
    _ -> pure ()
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

-- | A C function that calls @main@ and stores every result in one 8-byte
-- slot of the output buffer. The driver prints the slots.
testWrapper :: [Type] -> Function
testWrapper resultTypes =
  Function
    { functionName = Symbol "aihc_lir_test_main",
      functionLinkage = Export,
      functionParameters = [(Var "out", Ptr)],
      functionResults = [I64],
      functionConvention = CConvention,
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

-- | A freestanding driver that prints the result slots with WASI preview 1
-- and reports a trap message on the standard error stream.
driverSource :: String
driverSource =
  unlines
    [ "#include <stdint.h>",
      "typedef struct { const void *buffer; uint32_t length; } aihc_iovec;",
      "__attribute__((import_module(\"wasi_snapshot_preview1\"), import_name(\"fd_write\")))",
      "int32_t aihc_fd_write(int32_t fd, const aihc_iovec *iovs, int32_t count, int32_t *written);",
      "__attribute__((import_module(\"wasi_snapshot_preview1\"), import_name(\"proc_exit\")))",
      "_Noreturn void aihc_proc_exit(int32_t status);",
      "extern int64_t aihc_lir_test_main(uint64_t *out);",
      -- The shared LIR fixtures declare these C functions with 64-bit types.
      -- WASI libc uses 32-bit long and size_t, so the driver supplies them.
      "int64_t labs(int64_t value) { return value < 0 ? -value : value; }",
      "int64_t write(int32_t fd, const void *bytes, uint64_t length) {",
      "  if (length > UINT32_MAX) return -1;",
      "  aihc_iovec iov = {bytes, (uint32_t)length};",
      "  int32_t written = 0;",
      "  return aihc_fd_write(fd, &iov, 1, &written) == 0 ? written : -1;",
      "}",
      "static void aihc_put(int32_t fd, const void *bytes, uint32_t length) {",
      "  aihc_iovec iov = {bytes, length};",
      "  int32_t written = 0;",
      "  aihc_fd_write(fd, &iov, 1, &written);",
      "}",
      "_Noreturn void aihc_lir_trap(const uint8_t *message, uint64_t length) {",
      "  aihc_put(2, message, (uint32_t)length);",
      "  aihc_put(2, \"\\n\", 1);",
      "  aihc_proc_exit(1);",
      "}",
      "void _start(void) {",
      "  uint64_t out[16] = {0};",
      "  int64_t count = aihc_lir_test_main(out);",
      "  for (int64_t index = 0; index < count; ++index) {",
      "    char digits[24];",
      "    char line[24];",
      "    int used = 0;",
      "    int length = 0;",
      "    uint64_t value = out[index];",
      "    do {",
      "      digits[used++] = (char)('0' + value % 10);",
      "      value /= 10;",
      "    } while (value != 0);",
      "    while (used > 0) {",
      "      line[length++] = digits[--used];",
      "    }",
      "    line[length++] = '\\n';",
      "    aihc_put(1, line, (uint32_t)length);",
      "  }",
      "}"
    ]

runFixture :: WasmTools -> Text -> IO (ExitCode, String, String)
runFixture tools assembly =
  withTempDirectory "aihc-wasm-fixture" $ \directory -> do
    let assemblyPath = directory </> "fixture.s"
        fixtureObject = directory </> "fixture.o"
        driverPath = directory </> "driver.c"
        driverObject = directory </> "driver.o"
        moduleFile = directory </> "fixture.wasm"
    TIO.writeFile assemblyPath assembly
    writeFile driverPath driverSource
    (_, backendArguments) <- backendCompiler Wasm32Wasip3
    runTool (toolsClang tools) (backendArguments <> ["-c", assemblyPath, "-o", fixtureObject])
    runTool (toolsClang tools) (toolsClangArguments tools <> ["-O1", "-std=c11", "-nostdlib", "-ffreestanding", "-Wall", "-Wextra", "-Werror", "-c", driverPath, "-o", driverObject])
    -- The libc archive follows the objects so a fixture that calls a C
    -- function, such as one of libm, resolves it. The libc finds its stack
    -- pointer and its thread-local storage through functions that the
    -- runtime supplies, and keeps the latter in a segment, which the linker
    -- wants the atomics feature for.
    sysroot <- wasmSysroot
    runtimeRoot <- runtimeSourceRoot
    let shimObject = directory </> "libc-shims.o"
    runTool (toolsClang tools) (backendArguments <> ["-O1", "-std=c11", "-c", runtimeRoot </> "wasm" </> "aihc_wasip3_libc.c", "-o", shimObject])
    runTool "wasm-ld" ["--no-entry", "--export=_start", "--extra-features=atomics", driverObject, fixtureObject, shimObject, wasmSysrootLibc sysroot, "-o", moduleFile]
    readProcessWithExitCode "wasmtime" ["run", "-C", "cache=n", moduleFile] ""

runTool :: FilePath -> [String] -> IO ()
runTool tool arguments = do
  (exitCode, out, err) <- readProcessWithExitCode tool arguments ""
  unless (exitCode == ExitSuccess) $
    assertFailure (tool <> " failed: " <> unwords arguments <> "\n" <> out <> err)

-- GRIN heap snapshots

data SnapshotFixture = SnapshotFixture
  { snapshotFixtureEntry :: !Text,
    snapshotFixtureProgram :: !Text,
    snapshotFixtureStatus :: !Text,
    snapshotFixtureGcStress :: !Bool,
    snapshotFixtureWasmIntegerFields :: ![(Text, [Text])]
  }

instance FromJSON SnapshotFixture where
  parseJSON =
    withObject "GRIN snapshot fixture" $ \object ->
      SnapshotFixture
        <$> object .: "entry"
        <*> object .: "program"
        <*> object .: "status"
        <*> object .:? "gc-stress" .!= False
        <*> object .:? "wasm-integer-fields" .!= []

-- | Lower the fixture program for wasm32, check the Lir, and compile it.
-- The snapshot runtime needs a C library, so the snapshot itself is not
-- taken on WebAssembly.
snapshotTest :: FilePath -> FilePath -> TestTree
snapshotTest directory name = testCase name $ do
  fixture <- either (assertFailure . Y.prettyPrintParseException) pure =<< Y.decodeFileEither (directory </> name)
  assertEqual "fixture status" "pass" (snapshotFixtureStatus fixture)
  program <- either (assertFailure . Grin.renderParseError) pure (parseProgram (snapshotFixtureProgram fixture))
  gc <- either (assertFailure . show) (pure . lowerGc) (toCpsGrin program)
  (lirModule, _) <- either (assertFailure . show) pure (lowerObservedProgram wasip3Target (snapshotFixtureGcStress fixture) (FunctionName (snapshotFixtureEntry fixture)) gc)
  assertEqual "Lir lint" [] (map renderLintError (lintModule lirModule))
  reparsed <- either (assertFailure . renderParseError) pure (parseModule (renderModule lirModule))
  assertEqual "Lir pretty-printer round-trip" lirModule reparsed
  assembly <- compileText lirModule
  assertBool "info tables have 4-byte words" ("\t.p2align\t2, 0x0" `T.isInfixOf` assembly)
  forM_ (snapshotFixtureWasmIntegerFields fixture) $ \(globalName, expected) -> do
    let fields =
          [ [T.pack (show ty) | DataInt ty _ <- dataFields item]
          | ItemData item <- moduleItems lirModule,
            dataName item == Symbol (renderLinkedGlobalSymbol globalName)
          ]
    assertEqual ("static integer field types: " <> T.unpack globalName) [expected] fields

-- Programs

-- | Compile each callback source fixture through the complete WASM pipeline.
callbackSourceTest :: Maybe WasmTools -> FilePath -> FilePath -> TestTree
callbackSourceTest tools directory name = testCase name $ do
  fixture <- either (assertFailure . Y.prettyPrintParseException) pure =<< Y.decodeFileEither (directory </> name)
  source <- maybe (assertFailure "a callback fixture requires source") pure (Source.snapshotFixtureSource fixture)
  let driver =
        T.unlines
          [ "data CallbackOutput = CallbackOutput Int32#",
            "foreign import ccall unsafe \"putchar\" putCharacter :: Int32# -> IO CallbackOutput",
            "foreign import ccall unsafe \"aihc_test_output_complete\" checkOutput :: IO Unit",
            "main = IO (\\s -> case value of I# n -> case putCharacter (intToInt32# n) of IO output -> case output s of (# next, _ #) -> case checkOutput of IO check -> check next)"
          ]
  programs <- either assertFailure pure (GrinGolden.buildFcPrograms [MagicHash, UnboxedTuples] [source <> "\n" <> driver])
  fc <- case programs of
    [one] -> pure one
    _ -> assertFailure "a callback fixture requires one module"
  program <- either assertFailure pure (Grin.lowerProgram (PackageId "aihc-prim") fc)
  let mainName = grinScopedName "" "Test" "main"
      linked = program {grinGlobals = [global {grinGlobalName = if grinGlobalName global == mainName then "main" else grinGlobalName global} | global <- grinGlobals program]}
  programTestWith tools "*" (isJust (Source.snapshotFixtureError fixture)) True (fromMaybe "" (Source.snapshotFixtureCSource fixture)) linked

-- | The test programs print through the C @putchar@, which the WASI P3
-- world does not provide: its standard output is an asynchronous stream.
-- This stub checks the characters against the expected output and traps on
-- the first difference, so a successful exit means the output was a prefix
-- of the expected text.
putcharStub :: String -> String
putcharStub expected =
  unlines
    [ "static const char expected[] = \"" <> expected <> "\";",
      "static unsigned position;",
      "int putchar(int character) {",
      "  if (position >= sizeof expected - 1 || character != expected[position]) {",
      "    __builtin_trap();",
      "  }",
      "  ++position;",
      "  return character;",
      "}",
      "void aihc_test_output_complete(void) { if (position != sizeof expected - 1) __builtin_trap(); }"
    ]

-- | Lower a program as a library module, compile it with the entry unit
-- and the runtime into a WASI P3 component, and run it under wasmtime. The
-- runtime is built here from the sources of @aihc-rts@, as the install
-- would build it, and the component type of the world is embedded the way
-- the link of an executable embeds it.
programTest :: Maybe WasmTools -> String -> GrinProgram -> IO ()
programTest tools expected = programTestWith tools expected False False ""

programTestWith :: Maybe WasmTools -> String -> Bool -> Bool -> Text -> GrinProgram -> IO ()
programTestWith tools expected shouldFail stress cSource program = do
  let linkedProgram =
        program
          { grinGlobals =
              [ global {grinGlobalName = if grinGlobalName global == "main" then executableEntryName else grinGlobalName global}
              | global <- grinGlobals program
              ]
          }
  assertEqual "direct GRIN lint" [] (lintProgram linkedProgram)
  gc <- either (assertFailure . show) (pure . lowerGc) (toCpsGrin linkedProgram)
  moduleLir <- either (assertFailure . show) pure (lowerModule wasip3Target defaultModuleSettings gc)
  entryLir <- either (assertFailure . show) pure (lowerEntry wasip3Target False [])
  assertEqual "module Lir lint" [] (map renderLintError (lintModule moduleLir))
  assertEqual "entry Lir lint" [] (map renderLintError (lintModule entryLir))
  moduleAssembly <- compileText (if stress then forceCollection moduleLir else moduleLir)
  entryAssembly <- compileText entryLir
  assertBool "the entry exports the P3 start" ("aihc_lir_program_start" `T.isInfixOf` entryAssembly)
  case tools of
    Just available | toolsComponents available ->
      withTempDirectory "aihc-wasm-program" $ \directory -> do
        let runtimeDirectory = directory </> "runtime"
            assemblyPath = directory </> "program.s"
            programObject = directory </> "program.o"
            entry = directory </> "entry.o"
            stubPath = directory </> "putchar.c"
            stubObject = directory </> "putchar.o"
            component = directory </> "program.wasm"
        createDirectory runtimeDirectory
        runtime <- runtimeBuildArchive <$> buildRuntimeArchive Wasm32Wasip3 [] runtimeDirectory
        compileEntryObject False False [] Wasm32Wasip3 directory entry
        world <- wasip3WorldPath
        TIO.writeFile assemblyPath moduleAssembly
        writeFile stubPath (putcharStub expected <> T.unpack cSource)
        (_, backendArguments) <- backendCompiler Wasm32Wasip3
        runTool (toolsClang available) (backendArguments <> ["-c", assemblyPath, "-o", programObject])
        runTool (toolsClang available) (toolsClangArguments available <> ["-O1", "-std=c11", "-nostdlib", "-ffreestanding", "-Wall", "-Wextra", "-Werror", "-c", stubPath, "-o", stubObject])
        sysroot <- wasmSysroot
        runTool
          "wasm-component-ld"
          ( ["-m", "wasm32", "--no-entry", "--export-memory", "--component-type", world, "--append-lld-flag=--extra-features=atomics", programObject, stubObject, entry, "--whole-archive", runtime, "--no-whole-archive", wasmSysrootLibc sysroot]
              <> maybe [] pure (wasmSysrootBuiltins sysroot)
              <> ["-o", component]
          )
        (exit, out, err) <- readProcessWithExitCode "wasmtime" ["run", "-C", "cache=n", "-S", "cli", "-S", "http", component] ""
        if shouldFail
          then assertBool ("expected a callback failure: " <> err) (exit /= ExitSuccess)
          else assertEqual ("program stderr: " <> err) ExitSuccess exit
        assertEqual "program stdout" "" out
    _ -> pure ()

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
