{-# LANGUAGE OverloadedStrings #-}

module Test.Native.Runtime
  ( tests,
  )
where

import Aihc.Json qualified as J
import Aihc.Lir.Lower (heapErasCArguments)
import Aihc.Native (backendCompiler)
import Aihc.Testing.RuntimeArchive (RuntimeBuild (..), cachedPlainRuntimeArchive)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (env), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
  testGroup
    "native runtime"
    [ runtimeProgramTest "Lir runtime units implement mutable references" [] mutVarSource,
      runtimeProgramTest "Lir runtime units implement byte arrays" [] byteArraySource,
      runtimeProgramTest "the word operations of a byte array are atomic" [] atomicByteArraySource,
      runtimeProgramTest "a compact member keeps all region blocks alive" [] compactRegionSource,
      runtimeProgramTest "compact import fixes pointers after collection and rejects invalid images" [] compactImportSource,
      runtimeProgramTest
        "Lir runtime units parse the RTS options"
        ["+RTS", "-M2k", "-RTS", "kept", "--RTS", "+RTS", "-M1X"]
        runtimeOptionsSource,
      runtimeProgramTest
        "the RTS option parser accepts and ignores the GHC tuning options"
        ["+RTS", "-H1G", "-H", "-K64m", "-s", "-Sstats", "-t", "-I0", "-I0.3", "-c", "-qg", "-qb0", "-qn2", "-qa", "-qm", "-RTS", "kept"]
        ignoredOptionsSource,
      runtimeProgramTest
        "the runtime defines the GHC RTS functions that unix imports"
        ["+RTS", "-M2k", "-RTS", "kept"]
        unixImportsSource,
      runtimeProgramTestWith
        "Lir runtime units keep the process environment"
        []
        (const [("AIHC_RUNTIME_TEST", "one")])
        runtimeEnvironmentSource
        (const (pure ())),
      runtimeProgramTest "semispace grows when live data exceeds the initial space" [] growthSource,
      runtimeProgramTest "semispace stops at the heap limit" ["+RTS", "-M256", "-RTS"] heapLimitSource,
      runtimeProgramTest "-Ms starts a gen2 cycle before gen2 reaches its growth factor" ["+RTS", "-Ms1", "-RTS"] softLimitSource,
      runtimeProgramTest "-Ms0 keeps the growth factor of gen2" ["+RTS", "-Ms0", "-RTS"] softLimitSource,
      runtimeProgramTest
        "static reference roots collect a static object no table names"
        []
        staticReferenceSource,
      runtimeProgramTest "stack growth brings the next collection closer" ["+RTS", "-n64k", "-RTS"] stackChargeSource,
      runtimeProgramTest
        "nursery blocks keep the collection budget and live roots"
        ["+RTS", "-A128k", "-n1k", "-RTS"]
        nurseryBlockSource,
      runtimeProgramTest
        "nursery size rounds up to a power of two"
        ["+RTS", "-A96k", "-n1k", "-RTS"]
        nurseryBlockSource,
      runtimeProgramTest "dynamic allocation owns memory before it returns" [] dynamicAllocationSource,
      runtimeProgramTest "large batches reserve nursery space" [] nurseryBatchSource,
      runtimeProgramTest
        "a pinned reservation and its allocation agree on the large-object size"
        []
        pinnedBoundarySource,
      runtimeProgramTest "gen1 copies its survivors into gen2 at each collection by default" [] (gen1CountSource 1),
      runtimeProgramTest "-B0 copies nursery survivors into gen2 directly" ["+RTS", "-B0", "-RTS"] (gen1CountSource 0),
      runtimeProgramTest "-B3 keeps survivors in gen1 for three collections" ["+RTS", "-B3", "-RTS"] (gen1CountSource 3),
      runtimeProgramTest "a thread record stays in gen2 at one address" [] globalThreadSource,
      runtimeProgramTest "a large environment leaves no stale words in the global table" [] largeEnvironmentSource,
      runtimeProgramTest "a store of a local value into a global object counts an escape" [] escapeCountSource,
      runtimeProgramTest "a frozen byte array escapes by a copy and without a collection" [] frozenByteArrayEscapeSource,
      runtimeProgramTest "a thunk that another evaluation finished before the collection gets no second update" [] finishedThunkSource,
      runtimeProgramTest "a new weak object moves only the graph of its fields into gen2" [] weakPromotionSource,
      runtimeProgramTest "a local collection finds the dead key of a local weak object" [] localWeakSource,
      runtimeProgramTest "a second promotion of a young original takes its first copy" [] repeatedPromotionSource,
      runtimeProgramTest "a minor collection keeps the young value of an old mutable variable out of gen2" [] mutableAgingSource,
      runtimeProgramTest "a replay heap check with a waiting tick and no frame among its roots continues" [] replayTickSource,
      runtimeProgramTest "barrier work that reaches the -R budget makes the next reservation collect" ["+RTS", "-R64", "-RTS"] barrierBudgetSource,
      runtimeProgramTest "-T enables the statistics that GHC.Stats reads" ["+RTS", "-T", "-RTS"] (statisticAccessSource True),
      runtimeProgramTest "the statistics of GHC.Stats are off without -T" [] (statisticAccessSource False),
      runtimeStatisticsTest "AIHC_RTS_STATS receives the statistics when the process exits" True EndsWithProcessExit,
      runtimeStatisticsTest "AIHC_RTS_STATS receives the statistics when the capability halts" True EndsWithReturn,
      runtimeStatisticsTest "no statistics file is written without AIHC_RTS_STATS" False EndsWithProcessExit,
      allocationProfileTest,
      tickyReportTest,
      coverageReportTest,
      heapProfileTest "-hT gives each object kind a band of live bytes" "-hT",
      heapProfileTest "-hi gives each info table a band of live bytes" "-hi",
      memoryLogTest,
      runtimeProgramTest "an explicit full collection gives the memory of dead gen2 data back to the host" [] memoryReturnSource,
      heapEraTest,
      heapEraRefusedTest
    ]

-- | Compile one C program against the selected runtime with a 64-byte initial
-- semispace. Then, run it with the given arguments and expect exit status 0.
runtimeProgramTest :: String -> [String] -> String -> TestTree
runtimeProgramTest name programArguments source =
  runtimeProgramTestWith name programArguments (const []) source (const (pure ()))

-- | Like 'runtimeProgramTest', with environment variables for the program
-- and a check that runs in the temporary directory after the program exits.
-- Both receive the temporary directory, so a variable can name a file there.
runtimeProgramTestWith :: String -> [String] -> (FilePath -> [(String, String)]) -> String -> (FilePath -> IO ()) -> TestTree
runtimeProgramTestWith name programArguments extraEnvironment source check =
  testCase name $
    withSystemTempDirectory "aihc-runtime" $ \directory -> do
      (programExit, programErr) <- runRuntimeProgram [] directory programArguments extraEnvironment source
      assertEqual ("runtime diagnostics:\n" <> programErr) ExitSuccess programExit
      check directory

-- | Compile one C program in the directory against the runtime archive
-- of the tests, with the extra C arguments added to the archive and to the
-- program. Then, run it and give its exit status and its stderr.
runRuntimeProgram :: [String] -> FilePath -> [String] -> (FilePath -> [(String, String)]) -> String -> IO (ExitCode, String)
runRuntimeProgram extraCArguments directory programArguments extraEnvironment source = do
  -- The tiny semispace forces a collection in every one of these
  -- programs, so the runtime archive is built for this test rather than
  -- taken from the store. Every test with the same extra C arguments
  -- shares that one archive.
  (target, build) <- cachedPlainRuntimeArchive (["-std=c11", "-Wall", "-Wextra", "-Werror", "-DAIHC_NURSERY_BYTES=64", "-DAIHC_GEN2_MINIMUM_BYTES=4096", "-DAIHC_MARK_SLICE_FLOOR=256", "-DAIHC_MARK_SLICE_CAP=512"] <> extraCArguments)
  let executable = directory </> "program"
      arguments =
        ["-std=c11", "-Wall", "-Wextra", "-Werror"]
          <> extraCArguments
          <> concatMap (\include -> ["-I", include]) (runtimeBuildIncludeDirectories build)
          -- "-x c" reads the program from stdin; "-x none" ends it so the
          -- archive is a linker input rather than another C source.
          <> ["-x", "c", "-", "-x", "none", runtimeBuildArchive build, "-lm", "-lpthread", "-o", executable]
  -- Link with the driver that built the archive, so a host whose "cc" is
  -- not Clang cannot mix two toolchains in one program.
  (compiler, _targetArguments) <- backendCompiler target
  (compilerExit, _compilerOut, compilerErr) <- readProcessWithExitCode compiler arguments source
  assertEqual ("C compiler diagnostics:\n" <> compilerErr) ExitSuccess compilerExit
  inherited <- getEnvironment
  let extra = extraEnvironment directory
      environment = extra <> [entry | entry@(variable, _) <- inherited, variable `notElem` map fst extra]
      process = (proc executable programArguments) {env = Just environment}
  (programExit, _programOut, programErr) <- readCreateProcessWithExitCode process ""
  pure (programExit, programErr)

-- | Mutable references are boxed arrays of one element, and both live in
-- aihc_mutvar.lir and aihc_array.lir. Compiled code reads and writes the
-- element itself, so this checks the allocation through the array accessors
-- of the C runtime. See the "Runtime units" section of docs/lir.md.
mutVarSource :: String
mutVarSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 8, 0, NULL, NULL);",
      "  AihcValue *mutvar = aihc_mutvar_new(capability, 7);",
      "  if (aihc_array_length(mutvar) != 1) return 1;",
      "  if (aihc_array_elements(mutvar)[0] != 7) return 2;",
      "  AihcValue *array = aihc_array_new(capability, 3, 9);",
      "  if (aihc_array_length(array) != 3) return 3;",
      "  if (aihc_array_elements(array)[2] != 9) return 4;",
      "  aihc_array_copy(capability, mutvar, 0, array, 1, 1);",
      "  if (aihc_array_elements(array)[1] != 7) return 5;",
      "  if (aihc_array_elements(array)[0] != 9) return 6;",
      "  return 0;",
      "}"
    ]

-- | The defect: a process near the memory limit of its host lets gen2 grow
-- to two times the bytes that the last cycle kept, and the host stops the
-- process (issue #3975). With a soft limit of one byte, the process is
-- always at its soft limit. The program keeps a chain of 64 arrays of
-- 16 KiB, and a full collection makes that chain the kept bytes of gen2.
-- Then 32 more arrays go into gen2. Each one stays live for two
-- collections, so it gets to gen2, and then it is dead. Gen2 is then
-- 1.5 times the kept bytes. At the soft limit, a cycle starts at
-- 1.125 times. With @-Ms0@ there is no soft limit, and no cycle starts
-- below 2 times. The soft limit reads the resident memory, which Linux,
-- macOS, and FreeBSD give. The cost is two runs of a small C program,
-- below one second.
softLimitSource :: String
softLimitSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  AihcMachine *machine = capability->machine;",
      "  int soft = machine->soft_limit_bytes != 0;",
      "  if (soft && machine->soft_limit_bytes != 1) return 1;",
      "  AihcSlot roots[3] = {0, 0, 0};",
      "  for (int index = 0; index < 64; ++index) {",
      "    aihc_ensure_heap(capability, aihc_array_words(2000), 3, roots, NULL);",
      "    roots[0] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 2000, roots[0]);",
      "  }",
      "  aihc_gc_collect_generation(capability, 2, 3, roots, NULL);",
      "  if (machine->gen2_cycle_active) return 2;",
      "  uint64_t cycles = machine->gc_full_count;",
      "  uint64_t early = machine->gc_soft_limit_count;",
      "  for (int index = 0; index < 32; ++index) {",
      "    aihc_ensure_heap(capability, aihc_array_words(2000), 3, roots, NULL);",
      "    roots[2] = roots[1];",
      "    roots[1] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 2000, 0);",
      "  }",
      "  int started = machine->gen2_cycle_active || machine->gc_full_count != cycles;",
      "  if (started != soft) return 3;",
      "  if ((machine->gc_soft_limit_count != early) != soft) return 4;",
      "  return 0;",
      "}"
    ]

-- | The RTS option parser and the argument store live in
-- aihc_runtime_options.lir. The arguments of this program hold every marker:
-- the options between +RTS and -RTS are parsed and dropped, and after --RTS
-- an option is a plain argument that the parser never sees.
runtimeOptionsSource :: String
runtimeOptionsSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <string.h>",
      "/* The implicit terminator of each literal ends its last argument. */",
      "static const char kept[] = \"kept\\0+RTS\\0-M1X\";",
      "static const char replaced[] = \"other\";",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  if (!capability->machine->heap_limit_enabled || capability->machine->heap_max_bytes != 2048) return 1;",
      "  size_t name_length = strlen(argv[0]) + 1;",
      "  int64_t size = aihc_program_arguments_size();",
      "  if (size != (int64_t)(name_length + sizeof(kept))) return 2;",
      "  char buffer[512];",
      "  if (aihc_program_arguments_copy(buffer, 1) != size) return 3;",
      "  if (aihc_program_arguments_copy(NULL, 1) != -1) return 4;",
      "  if (aihc_program_arguments_copy(buffer, sizeof(buffer)) != size) return 5;",
      "  if (memcmp(buffer, argv[0], name_length) != 0) return 6;",
      "  if (memcmp(buffer + name_length, kept, sizeof(kept)) != 0) return 7;",
      "  aihc_ensure_heap(capability, aihc_byte_array_words(sizeof(replaced), 0, 1), 0, NULL, NULL);",
      "  void *replacement = aihc_byte_array_new(capability, sizeof(replaced));",
      "  memcpy(aihc_byte_array_contents(replacement), replaced, sizeof(replaced));",
      "  if (aihc_program_arguments_replace(replacement, sizeof(replaced) - 1) != -1) return 8;",
      "  if (aihc_program_arguments_size() != size) return 9;",
      "  if (aihc_program_arguments_replace(replacement, sizeof(replaced)) != 0) return 10;",
      "  if (aihc_program_arguments_size() != (int64_t)sizeof(replaced)) return 11;",
      "  if (aihc_program_arguments_copy(buffer, sizeof(buffer)) != (int64_t)sizeof(replaced)) return 12;",
      "  if (memcmp(buffer, replaced, sizeof(replaced)) != 0) return 13;",
      "  if (aihc_program_arguments_replace(NULL, 0) != 0) return 14;",
      "  if (aihc_program_arguments_size() != 0) return 15;",
      "  if (aihc_runtime_arguments_initialize(replaced, sizeof(replaced) - 1) != -1) return 16;",
      "  if (aihc_runtime_arguments_initialize(replaced, sizeof(replaced)) != -1) return 17;",
      "  if (aihc_program_arguments_size() != 0) return 18;",
      "  return 0;",
      "}"
    ]

-- | GHC programs give RTS options that tune parts of the GHC runtime that
-- this runtime does not have. The parser accepts them, removes them from the
-- arguments, and changes no option.
ignoredOptionsSource :: String
ignoredOptionsSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <string.h>",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  if (capability->machine->heap_limit_enabled) return 1;",
      "  if (aihc_rts_stats_path() != NULL) return 2;",
      "  size_t name_length = strlen(argv[0]) + 1;",
      "  char buffer[512];",
      "  if (aihc_program_arguments_copy(buffer, sizeof(buffer)) != (int64_t)(name_length + sizeof(\"kept\"))) return 3;",
      "  if (strcmp(buffer + name_length, \"kept\") != 0) return 4;",
      "  return 0;",
      "}"
    ]

-- | The unix package imports getProgArgv, forkProcess, and rtsTimerSignal
-- from the GHC RTS. getProgArgv gives the arguments without the RTS options,
-- keeps its vector while the arguments stay the same, and makes a new vector
-- when they change.
unixImportsSource :: String
unixImportsSource =
  unlines
    [ "/* -std=c11 hides SIGVTALRM on glibc without this macro. */",
      "#define _DEFAULT_SOURCE",
      "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <errno.h>",
      "#include <signal.h>",
      "#include <string.h>",
      "static const char replaced[] = \"other\\0next\";",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  int count = -1;",
      "  char **vector = NULL;",
      "  getProgArgv(&count, &vector);",
      "  if (count != 2 || vector == NULL) return 1;",
      "  if (strcmp(vector[0], argv[0]) != 0) return 2;",
      "  if (strcmp(vector[1], \"kept\") != 0 || vector[2] != NULL) return 3;",
      "  char **again = NULL;",
      "  getProgArgv(&count, &again);",
      "  if (again != vector) return 4;",
      "  aihc_ensure_heap(capability, aihc_byte_array_words(sizeof(replaced), 0, 1), 0, NULL, NULL);",
      "  void *replacement = aihc_byte_array_new(capability, sizeof(replaced));",
      "  memcpy(aihc_byte_array_contents(replacement), replaced, sizeof(replaced));",
      "  if (aihc_program_arguments_replace(replacement, sizeof(replaced)) != 0) return 5;",
      "  getProgArgv(&count, &vector);",
      "  if (count != 2 || strcmp(vector[0], \"other\") != 0) return 6;",
      "  if (strcmp(vector[1], \"next\") != 0 || vector[2] != NULL) return 7;",
      "  errno = 0;",
      "  if (forkProcess(NULL) != -1 || errno != ENOSYS) return 8;",
      "  if (rtsTimerSignal() != SIGVTALRM) return 9;",
      "  return 0;",
      "}"
    ]

-- | The environment store lives beside the RTS option parser in
-- aihc_runtime_options.lir. The host hands over the flattened process
-- environment, which lookupEnv and getEnvironment read back through these
-- two accessors.
runtimeEnvironmentSource :: String
runtimeEnvironmentSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <string.h>",
      "/* The implicit terminator of the literal ends its last entry. */",
      "static const char entries[] = \"AIHC_RUNTIME_TEST=two\\0AIHC_RTS_STATS=\";",
      "static const char unterminated[] = \"BROKEN=1\";",
      "/* One entry of the buffer at a time, as the Haskell side reads it. */",
      "static int names(const char *buffer, int64_t length, const char *entry) {",
      "  for (int64_t offset = 0; offset < length;) {",
      "    if (strcmp(buffer + offset, entry) == 0) return 1;",
      "    offset += (int64_t)strlen(buffer + offset) + 1;",
      "  }",
      "  return 0;",
      "}",
      "int main(void) {",
      "  aihc_program_environment_initialize();",
      "  int64_t inherited = aihc_program_environment_size();",
      "  char buffer[65536];",
      "  if (inherited <= 0 || (size_t)inherited > sizeof(buffer)) return 1;",
      "  if (aihc_program_environment_copy(NULL, 1) != -1) return 2;",
      "  if (aihc_program_environment_copy(buffer, -1) != -1) return 3;",
      "  if (aihc_program_environment_copy(buffer, 1) != inherited) return 4;",
      "  if (aihc_program_environment_copy(buffer, sizeof(buffer)) != inherited) return 5;",
      "  if (!names(buffer, inherited, \"AIHC_RUNTIME_TEST=one\")) return 6;",
      "  if (aihc_runtime_environment_initialize(unterminated, sizeof(unterminated) - 1) != -1) return 7;",
      "  if (aihc_program_environment_size() != inherited) return 8;",
      "  if (aihc_runtime_environment_initialize(entries, sizeof(entries)) != 0) return 9;",
      "  if (aihc_program_environment_size() != (int64_t)sizeof(entries)) return 10;",
      "  if (aihc_program_environment_copy(buffer, sizeof(buffer)) != (int64_t)sizeof(entries)) return 11;",
      "  if (memcmp(buffer, entries, sizeof(entries)) != 0) return 12;",
      "  if (!names(buffer, (int64_t)sizeof(entries), \"AIHC_RUNTIME_TEST=two\")) return 13;",
      "  if (aihc_runtime_environment_initialize(NULL, 0) != 0) return 14;",
      "  if (aihc_program_environment_size() != 0) return 15;",
      "  return 0;",
      "}"
    ]

-- | Byte arrays live entirely in aihc_byte_array.lir: the C runtime keeps no
-- description of their layout, so this exercises the whole unit through the
-- header it exports. Compiled code reads and writes the elements itself, so
-- the program reaches them through the contents address.
byteArraySource :: String
byteArraySource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include <string.h>",
      "static uint64_t word_at(void *array, int64_t offset) {",
      "  uint64_t value;",
      "  memcpy(&value, (char *)aihc_byte_array_contents(array) + offset, 8);",
      "  return value;",
      "}",
      "static void put_word(void *array, int64_t offset, uint64_t value) {",
      "  memcpy((char *)aihc_byte_array_contents(array) + offset, &value, 8);",
      "}",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 1024, 0, NULL, NULL);",
      "  void *bytes = aihc_byte_array_new(capability, 16);",
      "  if (aihc_byte_array_get_size(bytes) != 16) return 1;",
      "  if (aihc_byte_array_is_pinned(bytes)) return 2;",
      "  if (!aihc_byte_array_is_pinned(aihc_byte_array_new_pinned(capability, 8))) return 3;",
      "  void *aligned = aihc_byte_array_new_aligned_pinned(capability, 8, 64);",
      "  if ((uintptr_t)aihc_byte_array_contents(aligned) % 64 != 0) return 4;",
      "  put_word(bytes, 0, 0x0102030405060708ULL);",
      "  put_word(bytes, 8, UINT64_MAX);",
      "  if (word_at(bytes, 0) != 0x0102030405060708ULL) return 5;",
      "  if (word_at(bytes, 8) != UINT64_MAX) return 6;",
      "  const char *source = \"hello world!!!!!\";",
      "  char out[17] = {0};",
      "  aihc_byte_array_copy_from_addr((void *)source, bytes, 0, 16);",
      "  aihc_byte_array_copy_to_addr(bytes, 0, out, 16);",
      "  if (memcmp(out, source, 16) != 0) return 11;",
      "  void *other = aihc_byte_array_new(capability, 16);",
      "  aihc_byte_array_copy(bytes, 0, other, 0, 16);",
      "  if (aihc_byte_array_compare(bytes, 0, other, 0, 16) != 0) return 12;",
      "  put_word(other, 0, 0);",
      "  if ((int64_t)aihc_byte_array_compare(bytes, 0, other, 0, 16) != 1) return 13;",
      "  if ((int64_t)aihc_byte_array_compare(other, 0, bytes, 0, 16) != -1) return 14;",
      "  /* Ranges of one array may overlap, so a copy has to move. */",
      "  aihc_byte_array_copy(bytes, 0, bytes, 4, 12);",
      "  aihc_byte_array_copy_to_addr(bytes, 0, out, 16);",
      "  if (memcmp(out, \"hellhello world!\", 16) != 0) return 15;",
      "  void *grown = aihc_byte_array_resize(capability, bytes, 32);",
      "  if (aihc_byte_array_get_size(grown) != 32) return 16;",
      "  if (aihc_byte_array_compare(grown, 0, bytes, 0, 16) != 0) return 17;",
      "  aihc_byte_array_shrink(grown, 4);",
      "  if (aihc_byte_array_get_size(grown) != 4) return 18;",
      "  void *empty = aihc_byte_array_new(capability, 0);",
      "  if (aihc_byte_array_get_size(empty) != 0) return 19;",
      "  aihc_byte_array_copy_from_addr(NULL, empty, 0, 0);",
      "  /* The atomic operations index by word and give the old value. */",
      "  void *sized = aihc_byte_array_new(capability, 32);",
      "  aihc_byte_array_set(sized, 0, 32, 0);",
      "  aihc_byte_array_set(sized, 24, 8, 0xff);",
      "  if (aihc_byte_array_fetch_add_word(sized, 1, 5) != 0) return 20;",
      "  if (aihc_byte_array_fetch_add_word(sized, 1, 5) != 5) return 21;",
      "  if (word_at(sized, 8) != 10) return 22;",
      "  if (aihc_byte_array_fetch_or_word(sized, 1, 1) != 10) return 23;",
      "  if (aihc_byte_array_compare_and_swap_word(sized, 1, 11, 12) != 11) return 24;",
      "  if (aihc_byte_array_compare_and_swap_word(sized, 1, 11, 13) != 12) return 25;",
      "  if (word_at(sized, 8) != 12) return 26;",
      "  if (word_at(sized, 0) != 0) return 27;",
      "  if (word_at(sized, 24) != UINT64_MAX) return 28;",
      "  return 0;",
      "}"
    ]

-- | Four OS threads use the same word of a byte array at the same time, one
-- operation at a time. A write that is lost changes the final value, or an old
-- value that a thread sees. The bits of the threads are different, so each
-- thread knows the state of its own bit. The exit status names the operation.
--
-- The operation @nand@ with all bits changes each bit of the word. Thus the
-- old values alternate, and exactly one half of them is zero.
atomicByteArraySource :: String
atomicByteArraySource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include <pthread.h>",
      "enum { THREADS = 4, TURNS = 100000 };",
      "enum { ADD, SUB, XOR, OR_AND, NAND, CAS, OPERATIONS };",
      "static void *array;",
      "static int operation;",
      "static int ready;",
      "static int failed;",
      "static int zeros;",
      "static void turn(uint64_t bit) {",
      "  uint64_t old;",
      "  switch (operation) {",
      "  case ADD: aihc_byte_array_fetch_add_word(array, 1, bit); return;",
      "  case SUB: aihc_byte_array_fetch_sub_word(array, 1, bit); return;",
      "  case XOR:",
      "    if (aihc_byte_array_fetch_xor_word(array, 1, bit) & bit) __atomic_store_n(&failed, 1, __ATOMIC_SEQ_CST);",
      "    if (!(aihc_byte_array_fetch_xor_word(array, 1, bit) & bit)) __atomic_store_n(&failed, 1, __ATOMIC_SEQ_CST);",
      "    return;",
      "  case OR_AND:",
      "    if (aihc_byte_array_fetch_or_word(array, 1, bit) & bit) __atomic_store_n(&failed, 1, __ATOMIC_SEQ_CST);",
      "    if (!(aihc_byte_array_fetch_and_word(array, 1, ~bit) & bit)) __atomic_store_n(&failed, 1, __ATOMIC_SEQ_CST);",
      "    return;",
      "  case NAND:",
      "    old = aihc_byte_array_fetch_nand_word(array, 1, UINT64_MAX);",
      "    if (old == 0) __atomic_add_fetch(&zeros, 1, __ATOMIC_SEQ_CST);",
      "    else if (old != UINT64_MAX) __atomic_store_n(&failed, 1, __ATOMIC_SEQ_CST);",
      "    return;",
      "  case CAS:",
      "    old = aihc_byte_array_fetch_add_word(array, 1, 0);",
      "    for (;;) {",
      "      uint64_t seen = aihc_byte_array_compare_and_swap_word(array, 1, old, old + bit);",
      "      if (seen == old) return;",
      "      old = seen;",
      "    }",
      "  }",
      "}",
      "static void *worker(void *argument) {",
      "  uint64_t bit = UINT64_C(1) << (16 * (uintptr_t)argument);",
      "  __atomic_add_fetch(&ready, 1, __ATOMIC_SEQ_CST);",
      "  while (__atomic_load_n(&ready, __ATOMIC_SEQ_CST) != THREADS) {}",
      "  for (int index = 0; index < TURNS; ++index) turn(bit);",
      "  return NULL;",
      "}",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 1024, 0, NULL, NULL);",
      "  array = aihc_byte_array_new_pinned(capability, 24);",
      "  /* The operand of the nand below has all bits, so check other operands. */",
      "  aihc_byte_array_set(array, 0, 24, 0);",
      "  aihc_byte_array_fetch_add_word(array, 1, 12);",
      "  if (aihc_byte_array_fetch_nand_word(array, 1, 10) != 12) return 90;",
      "  if (aihc_byte_array_fetch_nand_word(array, 1, 24) != ~UINT64_C(8)) return 91;",
      "  if (aihc_byte_array_fetch_add_word(array, 1, 0) != ~UINT64_C(16)) return 92;",
      "  uint64_t sum = 0;",
      "  for (int index = 0; index < THREADS; ++index) sum += (uint64_t)TURNS << (16 * index);",
      "  const uint64_t expected[OPERATIONS] = {[ADD] = sum, [SUB] = -sum, [CAS] = sum};",
      "  for (operation = 0; operation < OPERATIONS; ++operation) {",
      "    pthread_t threads[THREADS];",
      "    aihc_byte_array_set(array, 0, 24, 0);",
      "    ready = 0;",
      "    for (uintptr_t index = 0; index < THREADS; ++index)",
      "      if (pthread_create(&threads[index], NULL, worker, (void *)index) != 0) return 100;",
      "    for (int index = 0; index < THREADS; ++index) pthread_join(threads[index], NULL);",
      "    if (failed || aihc_byte_array_fetch_add_word(array, 1, 0) != expected[operation]) return 1 + operation;",
      "    if (operation == NAND && zeros != THREADS * TURNS / 2) return 1 + operation;",
      "    /* The other words keep their values. */",
      "    if (aihc_byte_array_fetch_add_word(array, 0, 0) != 0) return 50 + operation;",
      "    if (aihc_byte_array_fetch_add_word(array, 2, 0) != 0) return 50 + operation;",
      "  }",
      "  return 0;",
      "}"
    ]

-- | Build a list of 1000 cells while every cell stays live. The list needs
-- 16000 bytes, so the 64-byte nursery collects several times.
growthSource :: String
growthSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "/* The allocation protocol of compiled code: reserve the words of the",
      "   object, then bump the heap pointer and write the header. The runtime has",
      "   no allocator to call, so a program here does what a backend does. */",
      "static inline AihcValue *place_node(AihcCapability *capability,",
      "                                    const AihcInfo *info, uint64_t words) {",
      "  AihcValue *value = (AihcValue *)capability->heap_next;",
      "  capability->heap_next += 8 * words;",
      "  value->header = (AihcSlot)(uintptr_t)info;",
      "  return value;",
      "}",
      "static inline AihcValue *make_node(AihcCapability *capability,",
      "                                   const AihcInfo *info, uint64_t words) {",
      "  aihc_ensure_heap(capability, words, 0, 0, 0);",
      "  return place_node(capability, info, words);",
      "}",
      "static const uint8_t cell_is_pointer[] = {1};",
      "static const AihcInfo cell_info = {.identity = 1, .field_is_pointer = cell_is_pointer, .field_count = 1, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
      "static const AihcInfo leaf_info = {.identity = 2, .field_count = 0, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(1);",
      "  capability->machine->globals[0] = (AihcSlot)make_node(capability, &leaf_info, 1);",
      "  for (int index = 0; index < 1000; ++index) {",
      "    AihcValue *cell = make_node(capability, &cell_info, 2);",
      "    aihc_set_field(capability, cell, 0, capability->machine->globals[0]);",
      "    capability->machine->globals[0] = (AihcSlot)cell;",
      "  }",
      "  int length = 0;",
      "  AihcValue *cursor = (AihcValue *)capability->machine->globals[0];",
      "  while (aihc_value_info(cursor) == 1) {",
      "    cursor = (AihcValue *)aihc_value_fields(cursor)[0];",
      "    ++length;",
      "  }",
      "  if (aihc_value_info(cursor) != 2) return 1;",
      "  if (length != 1000) return 2;",
      "  if (capability->machine->gc_count == 0) return 3;",
      "  return 0;",
      "}"
    ]

-- | A batch of small objects must not use the separate large-object budget.
nurseryBatchSource :: String
nurseryBatchSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  const uint64_t words = AIHC_LARGE_OBJECT_BYTES / sizeof(AihcSlot);",
      "  aihc_heap_collect(capability, words, 0, NULL, NULL);",
      "  if (capability->heap_limit < capability->heap_next ||",
      "      (uint64_t)(capability->heap_limit - capability->heap_next) < words * sizeof(AihcSlot)) return 1;",
      "  AihcSlot root = 0;",
      "  for (uint64_t index = 0; index < words / 2; ++index) {",
      "    AihcValue *value = aihc_gc_allocate(capability, 2);",
      "    value->header = (AihcSlot)(uintptr_t)&info;",
      "    value->fields[0] = index;",
      "    root = (AihcSlot)(uintptr_t)value;",
      "  }",
      "  aihc_gc_collect(capability, words, 1, &root, NULL);",
      "  if (((AihcValue *)(uintptr_t)root)->fields[0] != words / 2 - 1) return 2;",
      "  if ((uint64_t)(capability->heap_limit - capability->heap_next) < words * sizeof(AihcSlot)) return 3;",
      "  return 0;",
      "}"
    ]

-- | The words of a pinned reservation count the whole block: the header that
-- puts the block on the pinned list, and the payload. Thus the reservation
-- and the allocation must test that count against the large-object size in
-- the same way. A reservation that tests it as a movable object adds the
-- header twice, calls a block below the size large, and leaves out the
-- nursery room that the allocation then asks for.
pinnedBoundarySource :: String
pinnedBoundarySource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  const uint64_t words = AIHC_LARGE_OBJECT_BYTES / sizeof(AihcSlot);",
      "  /* One word below the large-object size the block comes from the C",
      "     allocator and takes nursery room. The nursery of this program holds",
      "     64 bytes, so a reservation that leaves out that room stops the",
      "     program in aihc_gc_allocate_pinned. */",
      "  AihcValue *fixed = aihc_heap_allocate(capability, words - 1, 1, 0, NULL, NULL);",
      "  if (fixed == NULL) return 1;",
      "  fixed->header = (AihcSlot)(uintptr_t)&info;",
      "  fixed->fields[0] = 0;",
      "  if (aihc_region_kind(fixed) != AIHC_REGION_OUTSIDE) return 2;",
      "  /* At the size itself the block gets regions of its own and takes no",
      "     nursery room. */",
      "  AihcValue *large = aihc_heap_allocate(capability, words, 1, 0, NULL, NULL);",
      "  if (large == NULL) return 3;",
      "  large->header = (AihcSlot)(uintptr_t)&info;",
      "  large->fields[0] = 0;",
      "  if (aihc_region_kind(large) != AIHC_REGION_PINNED) return 4;",
      "  return 0;",
      "}"
    ]

-- | The -n option must retain the -A collection budget across block refills.
-- The current root must survive the collection at the end of that budget.
nurseryBlockSource :: String
nurseryBlockSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_gc_collect_generation(capability, 0, 0, NULL, NULL);",
      "  aihc_reset_heap_allocated_bytes(capability);",
      "  uint64_t collections = capability->machine->gc_count;",
      "  AihcSlot root = 0;",
      "  /* Use the same heap check and slow path as compiled code. */",
      "  for (uint64_t index = 0; index <= 8192; ++index) {",
      "    if (capability->heap_next + 2 * sizeof(AihcSlot) > capability->heap_limit) {",
      "      aihc_heap_collect(capability, 2, 1, &root, NULL);",
      "    }",
      "    if (capability->machine->gc_count != collections + (index == 8192)) return 1;",
      "    if (index != 0 && ((AihcValue *)(uintptr_t)root)->fields[0] != index - 1) return 2;",
      "    AihcValue *value = aihc_gc_allocate(capability, 2);",
      "    value->header = (AihcSlot)(uintptr_t)&info;",
      "    value->fields[0] = index;",
      "    root = (AihcSlot)(uintptr_t)value;",
      "  }",
      "  if (aihc_heap_allocated_bytes(capability) != 8193 * 2 * sizeof(AihcSlot)) return 3;",
      "  /* A reservation can exceed one block without a collection. */",
      "  aihc_ensure_heap(capability, 1024, 1, &root, NULL);",
      "  AihcValue *array = aihc_array_new(capability, 1000, 17);",
      "  if (aihc_array_elements(array)[999] != 17) return 4;",
      "  if (capability->machine->gc_count != collections + 1) return 5;",
      "  if (((AihcValue *)(uintptr_t)root)->fields[0] != 8192) return 6;",
      "  return 0;",
      "}"
    ]

compactRegionSource :: String
compactRegionSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {1, 0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 2, .object_kind = AIHC_OBJECT_NODE};",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 3, 0, NULL, NULL);",
      "  AihcValue *original = aihc_gc_allocate(capability, 3);",
      "  original->header = (AihcSlot)(uintptr_t)&info;",
      "  original->fields[0] = 0;",
      "  original->fields[1] = 27;",
      "  AihcValue *region = aihc_compact_new(capability, 0);",
      "  AihcValue *first = aihc_compact_clone(capability, region, original);",
      "  uint64_t before = aihc_compact_size(region);",
      "  aihc_compact_resize(capability, region, 0);",
      "  AihcValue *second = aihc_compact_clone(capability, region, original);",
      "  aihc_compact_set_pointer(first, 0, second);",
      "  aihc_compact_set_pointer(second, 0, first);",
      "  if (aihc_compact_size(region) <= before) return 1;",
      "  if (aihc_compact_contains_any(original) || !aihc_compact_contains(region, second)) return 2;",
      "  AihcSlot root = (AihcSlot)(uintptr_t)second;",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  if (root != (AihcSlot)(uintptr_t)second) return 3;",
      "  if (!aihc_compact_contains(region, first) || aihc_compact_get_pointer(second, 0) != first) return 4;",
      "  if (first->fields[1] != 27) return 5;",
      "  aihc_gc_collect_generation(capability, 2, 0, NULL, NULL);",
      "  if (aihc_region_kind(first) == AIHC_REGION_COMPACT) return 6;",
      "  if (aihc_region_kind(second) == AIHC_REGION_COMPACT) return 7;",
      "  return 0;",
      "}"
    ]

compactImportSource :: String
compactImportSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "#include <string.h>",
      "static const uint8_t fields[] = {1, 0};",
      "static const AihcInfo info = {.identity = (uintptr_t)&info, .field_is_pointer = fields, .field_count = 2, .object_kind = AIHC_OBJECT_NODE};",
      "static void *copy_block(const void *source, uint64_t size, void *previous) {",
      "  void *copy = aihc_compact_allocate_block(size, previous);",
      "  memcpy(copy, source, (size_t)size);",
      "  return copy;",
      "}",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 3, 0, NULL, NULL);",
      "  AihcValue *original = aihc_gc_allocate(capability, 3);",
      "  original->header = (AihcSlot)(uintptr_t)&info;",
      "  original->fields[0] = 0;",
      "  original->fields[1] = 27;",
      "  AihcValue *region = aihc_compact_new(capability, 0);",
      "  AihcValue *first = aihc_compact_clone(capability, region, original);",
      "  aihc_compact_resize(capability, region, 0);",
      "  AihcValue *second = aihc_compact_clone(capability, region, original);",
      "  aihc_compact_clone(capability, region, original);",
      "  first->fields[0] = aihc_tag_pointer(second, 2);",
      "  second->fields[0] = aihc_tag_pointer(first, 3);",
      "  uint64_t size_first, size_second, size_end;",
      "  void *source_first = aihc_compact_get_first_block(region, &size_first);",
      "  void *source_second = aihc_compact_get_next_block(region, source_first, &size_second);",
      "  if (aihc_compact_get_next_block(region, source_second, &size_end) || size_end) return 1;",
      "  void *input_first = copy_block(source_first, size_first, NULL);",
      "  copy_block(source_second, size_second, input_first);",
      "  void *invalid = copy_block(source_first, size_first, NULL);",
      "  copy_block(source_second, size_second, invalid);",
      "  uintptr_t offset = (uintptr_t)first - (uintptr_t)source_first;",
      "  AihcValue *bad = (AihcValue *)((uint8_t *)invalid + offset);",
      "  bad->fields[0] = (AihcSlot)(uintptr_t)first + sizeof(AihcSlot);",
      "  const void *old_root = (const void *)(uintptr_t)aihc_tag_pointer(first, 3);",
      "  aihc_gc_collect_generation(capability, 2, 0, NULL, NULL);",
      "  AihcSlot root;",
      "  if (aihc_compact_fixup_pointers(capability, invalid, old_root, &root) || root) return 2;",
      "  AihcValue *copy = aihc_compact_fixup_pointers(capability, input_first, old_root, &root);",
      "  if (!copy || !root || root == (uintptr_t)old_root || aihc_tag_of(root) != 3) return 3;",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  AihcValue *value = aihc_untag(root);",
      "  AihcValue *child = aihc_untag(value->fields[0]);",
      "  if (!aihc_compact_contains(copy, value) || !aihc_compact_contains(copy, child)) return 4;",
      "  if (child->fields[0] != root || aihc_tag_of(value->fields[0]) != 2) return 5;",
      "  if (value->fields[1] != 27 || child->fields[1] != 27) return 6;",
      "  return 0;",
      "}"
    ]

-- | The -B count gives the number of collections that a survivor stays in
-- gen1. The collection that ends this time copies all of gen1 into gen2. A
-- count of zero copies the survivors of the nursery into gen2 directly. The
-- program keeps one new object alive across each collection. It checks the
-- kind of each collection and the generation that holds the object after it.
gen1CountSource :: Int -> String
gen1CountSource count =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "#define COUNT " <> show count,
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  /* After a full collection, gen1 holds the survivors of one collection. */",
      "  aihc_gc_collect_generation(capability, 2, 0, NULL, NULL);",
      "  AihcSlot root = 0;",
      "  for (uint64_t index = 1; index <= 3 * COUNT + 3; ++index) {",
      "    uint64_t minor = capability->machine->gc_minor_count;",
      "    uint64_t gen1 = capability->machine->gc_gen1_count;",
      "    aihc_gc_collect(capability, 2, 1, &root, NULL);",
      "    int copies_gen1 = COUNT == 0 || index % COUNT == 0;",
      "    if (capability->machine->gc_gen1_count != gen1 + copies_gen1) return 1;",
      "    if (capability->machine->gc_minor_count != minor + !copies_gen1) return 2;",
      "    if (root != 0) {",
      "      AihcValue *value = (AihcValue *)(uintptr_t)root;",
      "      if (value->fields[0] != index - 1) return 3;",
      "      if (aihc_region_kind(value) != (COUNT == 0 ? AIHC_REGION_GEN2 : AIHC_REGION_GEN1)) return 4;",
      "    }",
      "    AihcValue *value = aihc_gc_allocate(capability, 2);",
      "    value->header = (AihcSlot)(uintptr_t)&info;",
      "    value->fields[0] = index;",
      "    root = (AihcSlot)(uintptr_t)value;",
      "  }",
      "  return 0;",
      "}"
    ]

-- | An escape is a store that gives an object outside the local heap of the
-- capability a value of the local heap. The local heap is the nursery and
-- gen1. Two full collections move a reference into gen2.
escapeCountSource :: String
escapeCountSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 8, 0, NULL, NULL);",
      "  AihcSlot root = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  if (aihc_region_kind((void *)(uintptr_t)root) != AIHC_REGION_GEN2) return 1;",
      "  aihc_ensure_heap(capability, 8, 1, &root, NULL);",
      "  AihcValue *old = (AihcValue *)(uintptr_t)root;",
      "  AihcValue *young = aihc_mutvar_new(capability, 7);",
      "  uint64_t before = capability->escape_count;",
      "  aihc_write_barrier_store(capability, old, (AihcSlot)(uintptr_t)young);",
      "  if (capability->escape_count != before + 1) return 2;",
      "  aihc_write_barrier_store(capability, old, (AihcSlot)(uintptr_t)old);",
      "  aihc_write_barrier_store(capability, young, (AihcSlot)(uintptr_t)young);",
      "  aihc_write_barrier_store_at(capability, young, 0, (AihcSlot)(uintptr_t)old);",
      "  if (capability->escape_count != before + 1) return 3;",
      "  aihc_write_barrier_store_at(capability, old, 0, (AihcSlot)(uintptr_t)young);",
      "  if (capability->escape_count != before + 2) return 4;",
      "  return 0;",
      "}"
    ]

-- | With two capabilities, a store of a young byte array into a global
-- object promotes the array. A frozen byte array is immutable, so the
-- promotion copies it into gen2 and does not collect. A mutable byte array
-- can get writes through a stale pointer, so its promotion still asks for a
-- collection. The defect was a collection for each frozen array, which a
-- compiled program makes for each Text value that it stores in shared state.
frozenByteArrayEscapeSource :: String
frozenByteArrayEscapeSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "#include <string.h>",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_machine_set_capabilities(capability, 2);",
      "  aihc_ensure_heap(capability, 8, 0, NULL, NULL);",
      "  AihcSlot root = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  if (aihc_region_kind((void *)(uintptr_t)root) != AIHC_REGION_GEN2) return 1;",
      "  aihc_ensure_heap(capability, 2 * aihc_byte_array_words(16, 0, 1), 1, &root, NULL);",
      "  AihcValue *global = (AihcValue *)(uintptr_t)root;",
      "  AihcByteArray *frozen = aihc_byte_array_new(capability, 16);",
      "  AihcByteArray *mutable = aihc_byte_array_new(capability, 16);",
      "  memset(aihc_byte_array_payload(frozen), 7, 16);",
      "  /* The store that unsafeFreezeByteArray# does. */",
      "  frozen->header = (AihcSlot)(uintptr_t)&aihc_frozen_byte_array_info;",
      "  uint64_t collections = capability->machine->gc_count;",
      "  AihcSlot stored = aihc_write_barrier_store(capability, global, (AihcSlot)(uintptr_t)frozen);",
      "  if (stored == AIHC_ESCAPE_COLLECT) return 2;",
      "  if (capability->machine->gc_count != collections) return 3;",
      "  AihcByteArray *copy = (AihcByteArray *)(uintptr_t)stored;",
      "  if (aihc_region_kind(copy) != AIHC_REGION_GEN2) return 4;",
      "  if (copy->size != 16) return 5;",
      "  for (int index = 0; index < 16; ++index) {",
      "    if (aihc_byte_array_payload(copy)[index] != 7) return 6;",
      "  }",
      "  if (aihc_write_barrier_store(capability, global, (AihcSlot)(uintptr_t)mutable) != AIHC_ESCAPE_COLLECT) return 7;",
      "  return 0;",
      "}"
    ]

-- | An update can need a collection, and another evaluation can finish the
-- thunk before that collection. The collection then replaces the thunk by its
-- value, and the update must not run again. The defect was a second update
-- that wrote into the value and stopped the program with a segmentation
-- fault.
finishedThunkSource :: String
finishedThunkSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t is_pointer[] = {1};",
      "static const AihcInfo thunk_info = {.identity = 1, .field_is_pointer = is_pointer, .field_count = 1, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_THUNK, .needs_eval = AIHC_NEEDS_EVAL_ENTER, .constructor_index = AIHC_INFO_NOT_VALUE_INDEX};",
      "static AihcSlot place_thunk(AihcCapability *capability, AihcSlot field) {",
      "  AihcValue *thunk = (AihcValue *)capability->heap_next;",
      "  capability->heap_next += 16;",
      "  thunk->header = (AihcSlot)(uintptr_t)&thunk_info;",
      "  thunk->fields[0] = field;",
      "  return (AihcSlot)(uintptr_t)thunk;",
      "}",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 32, 0, NULL, NULL);",
      "  AihcSlot value = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  AihcSlot roots[3] = {0, place_thunk(capability, value), value};",
      "  if (aihc_update_blackhole(capability, aihc_untag(roots[1]), aihc_untag(roots[2])) == NULL) return 1;",
      "  if (aihc_update_collect(capability, roots) != 0) return 2;",
      "  if (roots[1] != roots[2]) return 3;",
      "  aihc_ensure_heap(capability, 2, 3, roots, NULL);",
      "  roots[1] = place_thunk(capability, roots[2]);",
      "  if (aihc_update_collect(capability, roots) == 0) return 4;",
      "  return 0;",
      "}"
    ]

-- | With two capabilities, the weak object of a thread is global. Thus the
-- collection before its construction moves its value and its finalizer into
-- gen2, and one collection is sufficient for all of them. The other young
-- data of the thread stays local. The defect was a promotion of the complete
-- local heap: each later store into that data was then an escape.
weakPromotionSource :: String
weakPromotionSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_machine_set_capabilities(capability, 2);",
      "  aihc_ensure_heap(capability, 32, 0, NULL, NULL);",
      "  AihcSlot roots[4];",
      "  for (int index = 0; index < 4; ++index) {",
      "    roots[index] = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  }",
      "  void *state = (void *)(uintptr_t)roots[3];",
      "  if (aihc_region_kind(state) == AIHC_REGION_GEN2) return 1;",
      "  if (aihc_weak_new(capability, capability->current_thread, (void *)(uintptr_t)roots[1], (void *)(uintptr_t)roots[2], NULL, 1) != NULL) return 2;",
      "  aihc_escape_collect(capability, 4, roots, NULL);",
      "  if (aihc_weak_new(capability, capability->current_thread, (void *)(uintptr_t)roots[1], (void *)(uintptr_t)roots[2], NULL, 1) == NULL) return 3;",
      "  state = (void *)(uintptr_t)roots[3];",
      "  if (aihc_region_kind(state) == AIHC_REGION_GEN2) return 4;",
      "  return 0;",
      "}"
    ]

-- | With several capabilities, the weak object of a young mutable key is
-- local, and a local collection finds the key dead. The defect was a global
-- weak object: each one made a collection, and only a gen2 cycle found the
-- key dead.
localWeakSource :: String
localWeakSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_machine_set_capabilities(capability, 2);",
      "  aihc_ensure_heap(capability, 32, 0, NULL, NULL);",
      "  void *key = aihc_mutvar_new(capability, 0);",
      "  void *finalizer = aihc_mutvar_new(capability, 0);",
      "  if (aihc_weak_new(capability, key, NULL, finalizer, NULL, 1) == NULL) return 1;",
      "  if (aihc_weak_pending(capability) != 0) return 2;",
      "  aihc_ensure_heap(capability, capability->nursery_bytes / sizeof(AihcSlot), 0, NULL, NULL);",
      "  if (aihc_weak_pending(capability) != 1) return 3;",
      "  if (capability->machine->gc_reason_counts[AIHC_GC_REASON_ESCAPE] != 0) return 4;",
      "  return 0;",
      "}"
    ]

-- | A tick waits, and the roots of a replay heap check name no frame. Then
-- the thread cannot stop, and the runtime gives zero. The replay helper
-- then calls the function again, and the function makes its reservation
-- again. That reservation must succeed, and the tick must stay for a later
-- heap check. Before, the heap limit stayed zero, and the thread looped.
replayTickSource :: String
replayTickSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const AihcInfo replay = {.srt = &aihc_replay_srt, .field_count = AIHC_REPLAY_FIRST_ARGUMENT, .object_kind = AIHC_OBJECT_CLOSURE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 8, 0, NULL, NULL);",
      "  const uint64_t words = 4;",
      "  __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);",
      "  __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL, __ATOMIC_SEQ_CST);",
      "  for (int tries = 0; tries < 1000; ++tries) {",
      "    uint8_t *limit = __atomic_load_n(&capability->heap_limit, __ATOMIC_SEQ_CST);",
      "    if (limit != NULL && capability->heap_next + 8 * words <= limit) {",
      "      return __atomic_load_n(&capability->context_switch, __ATOMIC_SEQ_CST) == 1 ? 0 : 3;",
      "    }",
      "    if (aihc_heap_collect_replay(capability, words, NULL, &replay) != NULL) return 1;",
      "  }",
      "  return 2;",
      "}"
    ]

-- | A minor collection copies the young value of an old mutable variable
-- into gen1, as it copies other survivors. The variable stays in the
-- remembered set. The defect was promotion by reference: the value went to
-- gen2, and only a gen2 cycle freed it after the next store. A network of
-- reactive-banana in old variables thus grew until a gen2 cycle.
mutableAgingSource :: String
mutableAgingSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_ensure_heap(capability, 8, 0, NULL, NULL);",
      "  AihcSlot root = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  if (aihc_region_kind((void *)(uintptr_t)root) != AIHC_REGION_GEN2) return 1;",
      "  aihc_ensure_heap(capability, 2, 1, &root, NULL);",
      "  AihcValue *variable = (AihcValue *)(uintptr_t)root;",
      "  AihcValue *node = aihc_gc_allocate(capability, 2);",
      "  node->header = (AihcSlot)(uintptr_t)&info;",
      "  node->fields[0] = 7;",
      "  aihc_array_elements(variable)[0] = aihc_write_barrier_store(capability, variable, (AihcSlot)(uintptr_t)node);",
      "  aihc_gc_collect_generation(capability, 0, 1, &root, NULL);",
      "  variable = (AihcValue *)(uintptr_t)root;",
      "  AihcValue *value = (AihcValue *)(uintptr_t)aihc_array_elements(variable)[0];",
      "  if (aihc_region_kind(value) != AIHC_REGION_GEN1) return 2;",
      "  if (value->fields[0] != 7) return 3;",
      "  return 0;",
      "}"
    ]

-- | A promotion by a copy leaves an immutable young constructor in place. A
-- second store of the same original takes the first copy and copies
-- nothing. The next collection sends each reference to the original to
-- that copy. The defect was a new copy for each store: a program that
-- kept many thunks over one large young value in shared state kept one
-- copy of the value for each thunk.
repeatedPromotionSource :: String
repeatedPromotionSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  aihc_machine_set_capabilities(capability, 2);",
      "  aihc_ensure_heap(capability, 8, 0, NULL, NULL);",
      "  AihcSlot root = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  aihc_gc_collect_generation(capability, 2, 1, &root, NULL);",
      "  if (aihc_region_kind((void *)(uintptr_t)root) != AIHC_REGION_GEN2) return 1;",
      "  aihc_ensure_heap(capability, 2, 1, &root, NULL);",
      "  AihcValue *global = (AihcValue *)(uintptr_t)root;",
      "  AihcValue *node = aihc_gc_allocate(capability, 2);",
      "  node->header = (AihcSlot)(uintptr_t)&info;",
      "  node->fields[0] = 7;",
      "  uint64_t copied = capability->gc_copied_bytes[2];",
      "  AihcSlot first = aihc_write_barrier_store(capability, global, (AihcSlot)(uintptr_t)node);",
      "  if (first == AIHC_ESCAPE_COLLECT) return 2;",
      "  uint64_t once = capability->gc_copied_bytes[2] - copied;",
      "  if (once == 0) return 3;",
      "  AihcSlot second = aihc_write_barrier_store(capability, global, (AihcSlot)(uintptr_t)node);",
      "  if (second != first) return 4;",
      "  if (capability->gc_copied_bytes[2] - copied != once) return 5;",
      "  AihcSlot roots[2] = {root, (AihcSlot)(uintptr_t)node};",
      "  aihc_gc_collect_generation(capability, 0, 2, roots, NULL);",
      "  if (roots[1] != first) return 6;",
      "  if (((AihcValue *)(uintptr_t)roots[1])->fields[0] != 7) return 7;",
      "  return 0;",
      "}"
    ]

-- | The write barrier counts the scan work that it adds: the size of each
-- object that it puts in the remembered set. When the work reaches the -R
-- budget, the heap limit goes below the nursery, and the next reservation
-- collects instead of a block refill. A reference of one element has three
-- words, so the third entry reaches a budget of 64 bytes. An object that is
-- already in the set does not count again.
barrierBudgetSource :: String
barrierBudgetSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  if (capability->machine->barrier_budget != 64) return 1;",
      "  aihc_ensure_heap(capability, 24, 0, NULL, NULL);",
      "  AihcSlot roots[3];",
      "  roots[0] = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  roots[1] = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  roots[2] = (AihcSlot)(uintptr_t)aihc_mutvar_new(capability, 0);",
      "  aihc_gc_collect_generation(capability, 2, 3, roots, NULL);",
      "  aihc_gc_collect_generation(capability, 2, 3, roots, NULL);",
      "  AihcValue *first = (AihcValue *)(uintptr_t)roots[0];",
      "  AihcValue *second = (AihcValue *)(uintptr_t)roots[1];",
      "  AihcValue *third = (AihcValue *)(uintptr_t)roots[2];",
      "  if (aihc_region_kind(first) != AIHC_REGION_GEN2) return 2;",
      "  if (capability->barrier_work != 0) return 3;",
      "  uint64_t collections = capability->machine->gc_count;",
      "  aihc_write_barrier_store(capability, first, 0);",
      "  aihc_write_barrier_store(capability, second, 0);",
      "  aihc_write_barrier_store(capability, first, 0);",
      "  if (capability->barrier_work != 48) return 4;",
      "  if (capability->heap_limit < capability->heap_next) return 5;",
      "  aihc_write_barrier_store(capability, third, 0);",
      "  if (capability->heap_limit >= capability->heap_start) return 6;",
      "  aihc_heap_collect(capability, 2, 3, roots, NULL);",
      "  if (capability->machine->gc_count != collections + 1) return 7;",
      "  if (capability->barrier_work != 0) return 8;",
      "  return 0;",
      "}"
    ]

-- | A thread record is in the global heap from its fork, and no collection
-- moves it. Its resumption is a root of the capability, not a field that a
-- write barrier records, so each collection moves the action that the
-- resumption names out of the nursery and updates the record.
globalThreadSource :: String
globalThreadSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "static const AihcInfo done_info = {.field_is_pointer = fields, .frame_kind = AIHC_FRAME_STOP, .object_kind = AIHC_OBJECT_CLOSURE, .remaining_arity = 1};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  capability->machine->thread_done_info = &done_info;",
      "  aihc_ensure_heap(capability, 2 + sizeof(AihcThread) / sizeof(AihcSlot) + 1, 0, NULL, NULL);",
      "  AihcValue *action = aihc_gc_allocate(capability, 2);",
      "  action->header = (AihcSlot)(uintptr_t)&info;",
      "  action->fields[0] = 42;",
      "  AihcThread *thread = (AihcThread *)(uintptr_t)aihc_fork(capability, action);",
      "  if (aihc_region_kind(thread) != AIHC_REGION_GEN2) return 1;",
      "  for (unsigned generation = 0; generation <= 2; ++generation) {",
      "    aihc_gc_collect_generation(capability, generation, 0, NULL, NULL);",
      "    if (capability->run_queue_tail != thread) return 2;",
      "    if (aihc_region_kind(thread) != AIHC_REGION_GEN2) return 3;",
      "    AihcValue *resumed = thread->resume_function;",
      "    AihcRegionKind kind = aihc_region_kind(resumed);",
      "    if (kind != AIHC_REGION_GEN1 && kind != AIHC_REGION_GEN2) return 4;",
      "    if (resumed->fields[0] != 42) return 5;",
      "  }",
      "  return 0;",
      "}"
    ]

-- | Each import of the environment puts its strings in a small pinned byte
-- array, and a collection gives the dead arrays back to the pool of small
-- pinned blocks. The global table of 'aihc_machine_new' can take one of
-- them, and the collection for the first thread visits each global. Thus,
-- the table must start with null globals and not with the old text. The
-- large environment makes the collections that free the small arrays.
largeEnvironmentSource :: String
largeEnvironmentSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <string.h>",
      "static char small[64];",
      "static char large[40000];",
      "int main(void) {",
      "  char *environment[] = {small, NULL};",
      "  for (size_t length = 4; length < sizeof(small); ++length) {",
      "    memset(small, 'x', length);",
      "    memcpy(small, \"A=\", 2);",
      "    small[length] = 0;",
      "    aihc_environment_initialize(environment);",
      "  }",
      "  memset(large, 'x', sizeof(large) - 1);",
      "  memcpy(large, \"A=\", 2);",
      "  environment[0] = large;",
      "  aihc_environment_initialize(environment);",
      "  aihc_machine_new(1);",
      "  return 0;",
      "}"
    ]

-- | A minor collection scans each young stack chunk, so a stack growth
-- charges its chunk to the nursery. The program grows the stack by whole
-- chunks without an allocation, and the heap limit goes down by one chunk
-- each time. A push and a pop across one boundary charge the chunk once.
-- When the charges fill the nursery, the next reservation collects.
stackChargeSource :: String
stackChargeSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "/* Two frames of this size fill the frame space of a chunk after its forward frame. */",
      "#define FRAME_WORDS ((AIHC_STACK_CHUNK_BYTES - AIHC_STACK_CHUNK_HEADER_BYTES - AIHC_STACK_CHUNK_FORWARD_BYTES) / sizeof(AihcSlot) / 2)",
      "#define CHUNK AIHC_STACK_CHUNK_BYTES",
      "#define CHUNKS 16",
      "static const uint8_t frame_is_pointer[FRAME_WORDS - 1] = {0};",
      "static const AihcInfo frame_info = {.identity = 1, .field_is_pointer = frame_is_pointer, .field_count = FRAME_WORDS - 1, .frame_kind = AIHC_FRAME_NORMAL, .object_kind = AIHC_OBJECT_CLOSURE, .remaining_arity = 1};",
      "/* No root names these frames, so a collection does not scan them. */",
      "static AihcValue *push(AihcCapability *capability) {",
      "  AihcValue *frame = aihc_stack_push(capability, FRAME_WORDS, NULL);",
      "  frame->header = (AihcSlot)(uintptr_t)&frame_info;",
      "  return frame;",
      "}",
      "/* Grow a full stack by one chunk and fill that chunk. Give the top frame. */",
      "static AihcValue *push_chunk(AihcCapability *capability) {",
      "  push(capability);",
      "  return push(capability);",
      "}",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  /* Move the start-up objects out of the nursery. Then give the capability",
      "     a nursery of CHUNKS chunks. */",
      "  aihc_gc_collect_generation(capability, 0, 0, NULL, NULL);",
      "  aihc_nursery_replace(capability, CHUNKS * CHUNK);",
      "  uint8_t *start = capability->heap_start;",
      "  uint64_t collections = capability->machine->gc_count;",
      "  /* The stack can hold frames of the start-up already. Push until a",
      "     frame starts a chunk, and fill that chunk. The checks start there. */",
      "  AihcValue *base;",
      "  do {",
      "    base = push(capability);",
      "  } while (((uintptr_t)base & (CHUNK - 1)) != AIHC_STACK_CHUNK_HEADER_BYTES + AIHC_STACK_CHUNK_FORWARD_BYTES);",
      "  base = push(capability);",
      "  uint8_t *limit = capability->heap_limit;",
      "  uint64_t charged = capability->fixed_since_gc;",
      "  if (limit < start + (CHUNKS - 1) * CHUNK) return 1;",
      "  AihcValue *frames[CHUNKS] = {0};",
      "  for (int index = 0; index < CHUNKS / 2; ++index) {",
      "    frames[index] = push_chunk(capability);",
      "  }",
      "  if (capability->heap_limit != limit - CHUNKS / 2 * CHUNK) return 2;",
      "  if (capability->fixed_since_gc != charged + CHUNKS / 2 * CHUNK) return 3;",
      "  /* Pop the top chunk and push it again many times. The chunk has its",
      "     charge already. */",
      "  for (int index = 0; index < 1000; ++index) {",
      "    aihc_stack_resume_after(capability, frames[CHUNKS / 2 - 2]);",
      "    frames[CHUNKS / 2 - 1] = push_chunk(capability);",
      "  }",
      "  if (capability->heap_limit != limit - CHUNKS / 2 * CHUNK) return 4;",
      "  for (int index = CHUNKS / 2; index < CHUNKS; ++index) {",
      "    frames[index] = push_chunk(capability);",
      "  }",
      "  /* The charges used the nursery, so the limit is below the nursery. */",
      "  if (capability->heap_limit >= start) return 5;",
      "  if (capability->machine->gc_count != collections) return 6;",
      "  /* A reservation of zero words collects. */",
      "  aihc_ensure_heap(capability, 0, 0, NULL, NULL);",
      "  if (capability->machine->gc_count != collections + 1) return 7;",
      "  if (capability->heap_limit != start + CHUNKS * CHUNK) return 8;",
      "  /* The collection starts a new charge for each chunk, so a pop and a",
      "     push across the top boundary charge the chunk again. */",
      "  aihc_stack_resume_after(capability, frames[CHUNKS - 2]);",
      "  push_chunk(capability);",
      "  if (capability->heap_limit != start + (CHUNKS - 1) * CHUNK) return 9;",
      "  aihc_stack_resume_after(capability, base);",
      "  return 0;",
      "}"
    ]

-- | The table retains one CAF. The other CAF must become unreachable.
staticReferenceSource :: String
staticReferenceSource =
  unlines
    ( [ "#include \"aihc_runtime.h\"",
        "/* The allocation protocol of compiled code: reserve the words of the",
        "   object, then bump the heap pointer and write the header. The runtime has",
        "   no allocator to call, so a program here does what a backend does. */",
        "static inline AihcValue *place_node(AihcCapability *capability,",
        "                                    const AihcInfo *info, uint64_t words) {",
        "  AihcValue *value = (AihcValue *)capability->heap_next;",
        "  capability->heap_next += 8 * words;",
        "  value->header = (AihcSlot)(uintptr_t)info;",
        "  return value;",
        "}",
        "static const uint8_t cell_is_pointer[] = {1};",
        "static const AihcInfo cell_info = {.identity = 1, .field_is_pointer = cell_is_pointer, .field_count = 1, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
        "static const AihcInfo leaf_info = {.identity = 2, .field_count = 0, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
        "static const AihcInfo thunk_info = {.identity = 3, .field_count = 0, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_THUNK, .needs_eval = AIHC_NEEDS_EVAL_ENTER, .constructor_index = AIHC_INFO_NOT_VALUE_INDEX};",
        "typedef struct { AihcSlot header; AihcSlot target; } StaticThunk;",
        "static StaticThunk named_caf = {(AihcSlot)(uintptr_t)&thunk_info, 0};",
        "static StaticThunk unnamed_caf = {(AihcSlot)(uintptr_t)&thunk_info, 0};",
        "/* The emitted table layout: walk link, the two 32-bit counts, then",
        "   the static objects followed by the tables of called functions. */",
        "typedef struct {",
        "  AihcSrt *walked;",
        "  uint32_t object_count;",
        "  uint32_t child_count;",
        "  uintptr_t objects[1];",
        "} NamedSrt;",
        "static NamedSrt named_srt = {0, 1, 0, {(uintptr_t)&named_caf}};",
        "/* The code building a list is the running function, and it reaches the",
        "   named CAF, so every collection it requests passes the table. */",
        "static AihcValue *build_list(AihcCapability *capability, const AihcSrt *srt,",
        "                             int length) {",
        "  aihc_ensure_heap(capability, 1, 0, 0, srt);",
        "  AihcSlot head = (AihcSlot)place_node(capability, &leaf_info, 1);",
        "  AihcCapability *held = capability;",
        "  for (int index = 0; index < length; ++index) {",
        "    aihc_ensure_heap(held, 2, 1, &head, srt);",
        "    AihcValue *cell = place_node(held, &cell_info, 2);",
        "    aihc_set_field(capability, cell, 0, head);",
        "    head = (AihcSlot)cell;",
        "  }",
        "  return (AihcValue *)head;",
        "}",
        "static int list_length(AihcValue *cursor) {",
        "  int length = 0;",
        "  while (aihc_value_info(cursor) == 1) {",
        "    cursor = (AihcValue *)aihc_value_fields(cursor)[0];",
        "    ++length;",
        "  }",
        "  return aihc_value_info(cursor) == 2 ? length : -1;",
        "}",
        "int main(int argc, char *const argv[]) {",
        "  aihc_program_arguments_initialize(argc, argv);",
        "  AihcCapability *capability = aihc_machine_new(1);",
        "  capability->machine->globals[0] = 0;",
        "  const AihcSrt *srt = (const AihcSrt *)&named_srt;",
        "  aihc_update(capability, (AihcValue *)&named_caf, build_list(capability, srt, 200));",
        "  aihc_update(capability, (AihcValue *)&unnamed_caf, build_list(capability, srt, 200));",
        "  aihc_ensure_heap(capability, 4096, 0, 0, srt);",
        "  uint64_t live = (uint64_t)(capability->heap_next - capability->heap_start);",
        "  if (list_length((AihcValue *)aihc_value_fields((AihcValue *)&named_caf)[0]) != 200) return 1;"
      ]
        <> ["  if (live > 4800) return 2;"]
        <> [ "  return 0;",
             "}"
           ]
    )

-- | Keep more live data than the 256-byte heap limit allows. The runtime must
-- stop with the heap limit diagnostic, which the program reports as success.
heapLimitSource :: String
heapLimitSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include <stdio.h>",
      "#include <stdlib.h>",
      "#include <string.h>",
      "#include <unistd.h>",
      "#include <sys/wait.h>",
      "/* The allocation protocol of compiled code: reserve the words of the",
      "   object, then bump the heap pointer and write the header. The runtime has",
      "   no allocator to call, so a program here does what a backend does. */",
      "static inline AihcValue *place_node(AihcCapability *capability,",
      "                                    const AihcInfo *info, uint64_t words) {",
      "  AihcValue *value = (AihcValue *)capability->heap_next;",
      "  capability->heap_next += 8 * words;",
      "  value->header = (AihcSlot)(uintptr_t)info;",
      "  return value;",
      "}",
      "static inline AihcValue *make_node(AihcCapability *capability,",
      "                                   const AihcInfo *info, uint64_t words) {",
      "  aihc_ensure_heap(capability, words, 0, 0, 0);",
      "  return place_node(capability, info, words);",
      "}",
      "static const uint8_t cell_is_pointer[] = {1};",
      "static const AihcInfo cell_info = {.identity = 1, .field_is_pointer = cell_is_pointer, .field_count = 1, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
      "int main(int argc, char *const argv[]) {",
      "  int pipe_ends[2];",
      "  if (pipe(pipe_ends) != 0) return 1;",
      "  pid_t child = fork();",
      "  if (child < 0) return 2;",
      "  if (child == 0) {",
      "    dup2(pipe_ends[1], 2);",
      "    aihc_program_arguments_initialize(argc, argv);",
      "    AihcCapability *capability = aihc_machine_new(1);",
      "    for (int index = 0; index < 100; ++index) {",
      "      AihcValue *cell = make_node(capability, &cell_info, 2);",
      "      aihc_set_field(capability, cell, 0, capability->machine->globals[0]);",
      "      capability->machine->globals[0] = (AihcSlot)cell;",
      "    }",
      "    _exit(0);",
      "  }",
      "  close(pipe_ends[1]);",
      "  char diagnostic[256] = {0};",
      "  ssize_t count = read(pipe_ends[0], diagnostic, sizeof(diagnostic) - 1);",
      "  int status = 0;",
      "  waitpid(child, &status, 0);",
      "  if (count < 0) return 3;",
      "  if (WIFEXITED(status) && WEXITSTATUS(status) == 0) return 4;",
      "  if (strcmp(diagnostic, \"aihc runtime: heap limit exceeded\\n\") != 0) {",
      "    fputs(diagnostic, stderr);",
      "    return 5;",
      "  }",
      "  return 0;",
      "}"
    ]

-- | How one run of 'statisticsSource' ends: through 'aihc_exit_process',
-- as @exitWith@ does, or by a return from @main@ after the capability halts.
data StatisticsEnding
  = EndsWithProcessExit
  | EndsWithReturn

-- | Run 'statisticsSource' with or without @AIHC_RTS_STATS@ in its
-- environment. With the variable, the program must leave one JSON object in
-- the named file. Without it, no file appears.
runtimeStatisticsTest :: String -> Bool -> StatisticsEnding -> TestTree
runtimeStatisticsTest name requested ending =
  runtimeProgramTestWith name [] environment (statisticsSource ending) check
  where
    statisticsFile directory = directory </> "stats.json"
    environment directory = [("AIHC_RTS_STATS", statisticsFile directory) | requested]
    check directory = do
      present <- doesFileExist (statisticsFile directory)
      if requested
        then do
          assertBool "the statistics file exists" present
          members <- readJsonObject "statistics" (statisticsFile directory)
          -- The collector profile is one object. Each other member is a number.
          statistics <- Map.fromList <$> traverse (integerMember "statistics") (filter ((/= "collector") . fst) members) :: IO (Map String Integer)
          collector <- case lookup "collector" members of
            Just (J.Object collectorMembers) -> pure collectorMembers
            _ -> assertFailure "statistics JSON: the member collector is not an object"
          let histogramCount key = case lookup key collector of
                Just (J.Object histogram) | Just (J.Array counts) <- lookup "log2" histogram -> sum <$> traverse (fmap snd . integerMember "statistics" . (,) key) counts
                _ -> assertFailure ("statistics JSON: " <> T.unpack key <> " is not a histogram")
          collectionCounts <- traverse histogramCount ["minor_ns", "gen1_ns", "full_ns"]
          assertEqual "each collection is in one histogram of the collector profile" (Map.lookup "gc_count" statistics) (Just (sum collectionCounts))
          pauseCount <- histogramCount "mutator_pause_ns"
          assertBool "each pause of the mutator holds one collection or more" (pauseCount >= 1 && pauseCount <= sum collectionCounts)
          assertEqual "field names" ["allocated_bytes", "compact_max_bytes", "escape_count", "free_max_bytes", "gc_barrier_count", "gc_copied_gen1_bytes", "gc_copied_gen2_bytes", "gc_count", "gc_escape_count", "gc_full_count", "gc_full_time_ns", "gc_gen1_count", "gc_gen1_time_ns", "gc_gen2_limit_count", "gc_heap_limit_count", "gc_large_count", "gc_mark_time_ns", "gc_marked_bytes", "gc_max_pause_ns", "gc_minor_count", "gc_minor_time_ns", "gc_nursery_count", "gc_push_count", "gc_request_count", "gc_soft_limit_count", "gc_sweep_time_ns", "gc_swept_free_bytes", "gc_time_ns", "gen1_max_bytes", "gen2_max_bytes", "gen2_peak_segment_bytes", "gen2_peak_slot_bytes", "large_max_bytes", "live_bytes", "mapped_bytes", "mapped_max_bytes", "max_live_bytes", "nursery_max_bytes", "peak_heap_bytes", "pinned_c_bytes", "pinned_c_max_bytes", "pinned_max_bytes", "push_count", "resident_max_bytes", "schema", "spark_collected_count", "spark_converted_count", "spark_created_count", "spark_dud_count", "spark_fizzled_count", "spark_overflowed_count", "spark_shared_count", "stack_max_bytes", "stm_commit_count", "stm_wait_count", "stm_wake_count"] (Map.keys statistics)
          assertEqual "schema" (Just 8) (Map.lookup "schema" statistics)
          -- After the counter reset, one leaf and 1000 cells use 8 + 1000 * 16 bytes.
          assertEqual "allocated_bytes" (Just 16008) (Map.lookup "allocated_bytes" statistics)
          assertBool "peak_heap_bytes holds the live list" (Map.lookup "peak_heap_bytes" statistics >= Just 16008)
          assertBool "gc_count counts the collections" (Map.lookup "gc_count" statistics >= Just 1)
          -- The last collection kept the leaf and the cells built so far.
          assertBool "live_bytes holds part of the list" (Map.lookup "live_bytes" statistics > Just 0)
          assertBool "live_bytes stays below the peak" (Map.lookup "live_bytes" statistics <= Map.lookup "peak_heap_bytes" statistics)
          assertBool "gc_max_pause_ns is one of the collections" (Map.lookup "gc_max_pause_ns" statistics <= Map.lookup "gc_time_ns" statistics)
          let field key = Map.findWithDefault 0 key statistics
          assertEqual "the time of each collection kind adds up to gc_time_ns" (field "gc_time_ns") (field "gc_minor_time_ns" + field "gc_gen1_time_ns" + field "gc_full_time_ns")
          -- The list stays live, so each collection copies its young cells.
          assertBool "the collector copied the live list" (field "gc_copied_gen1_bytes" + field "gc_copied_gen2_bytes" > 0)
          -- The machine holds a nursery and a stack, and the host mappings
          -- hold every region group.
          assertBool "nursery_max_bytes counts the nursery" (field "nursery_max_bytes" > 0)
          mapM_
            (\key -> assertBool (key <> " is in mapped_max_bytes") (field key <= field "mapped_max_bytes"))
            ["free_max_bytes", "nursery_max_bytes", "gen1_max_bytes", "gen2_max_bytes", "large_max_bytes", "pinned_max_bytes", "stack_max_bytes", "compact_max_bytes"]
        else assertBool "no statistics file exists" (not present)

-- | The allocation profile in the statistics file.
--
-- Exception to the fixture rule, approved by the user on Oct 3 2026. The
-- tested property is that the runtime writes the counters that the entry
-- registers: the entries with no objects are left out, the others come
-- with the most bytes first, and a name is a valid JSON string. No fixture
-- can test this today: the fixture harnesses that run a program link it
-- with their own main, not with the generated entry that registers the
-- counters, and the Lir fixture @profile-allocations.yaml@ only shows the
-- lowering. This program registers a table by hand, as the entry does.
allocationProfileTest :: TestTree
allocationProfileTest =
  runtimeProgramTestWith "AIHC_RTS_STATS lists the registered allocation counters" [] environment allocationProfileSource check
  where
    statisticsFile directory = directory </> "stats.json"
    environment directory = [("AIHC_RTS_STATS", statisticsFile directory)]
    check directory = do
      statistics <- readJsonObject "statistics" (statisticsFile directory)
      assertEqual
        "allocations"
        ( Just
            ( J.sortMembers
                ( J.Array
                    [ J.Object [("name", J.String "C big"), ("objects", jsonInt 5), ("bytes", jsonInt 80)],
                      J.Object [("name", J.String "F \"quoted\\name\""), ("objects", jsonInt 1), ("bytes", jsonInt 32)]
                    ]
                )
            )
        )
        (J.sortMembers <$> lookup "allocations" statistics)

-- | Register the tables of two units, one of them two times. A counter
-- without objects is not in the report, and the counts of one name in two
-- units add up.
allocationProfileSource :: String
allocationProfileSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "static const char *const names[] = {\"F \\\"quoted\\\\name\\\"\", \"P empty/1\", \"C big\"};",
      "static uint64_t counts[] = {1, 4, 0, 0, 3, 6};",
      "static AihcAllocationTable table = {.size = 3, .names = names, .counts = counts};",
      "static const char *const other_names[] = {\"C big\"};",
      "static uint64_t other_counts[] = {2, 4};",
      "static AihcAllocationTable other = {.size = 1, .names = other_names, .counts = other_counts};",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  aihc_program_environment_initialize();",
      "  aihc_allocation_profile_register(&table);",
      "  aihc_allocation_profile_register(&other);",
      "  aihc_allocation_profile_register(&table);",
      "  (void)aihc_machine_new(1);",
      "  aihc_runtime_statistics_report();",
      "  return 0;",
      "}"
    ]

-- | The ticky report in the AIHC_TICKY file.
--
-- The same exception to the fixture rule as 'allocationProfileTest': no
-- fixture harness links a program with the generated entry, and the Lir
-- fixture @ticky.yaml@ only shows the lowering. The tested property is that
-- the registration gives each capability its own row, and that the report
-- adds up the rows of each counter: the counters without entries are left
-- out, the others come with the most entries first, and a name is a valid
-- JSON string.
tickyReportTest :: TestTree
tickyReportTest =
  runtimeProgramTestWith "AIHC_TICKY adds up the counter rows of the capabilities" [] environment tickyReportSource check
  where
    tickyFile directory = directory </> "ticky.json"
    environment directory = [("AIHC_TICKY", tickyFile directory)]
    check directory = do
      report <- readJsonObject "ticky" (tickyFile directory)
      assertEqual "rows" (Just (jsonInt 2)) (lookup "rows" report)
      assertEqual
        "functions"
        ( Just
            ( J.sortMembers
                ( J.Array
                    [ J.Object [("name", J.String "pkg:M:\"quoted\\name\""), ("entries", jsonInt 12)],
                      J.Object [("name", J.String "other:N:g"), ("entries", jsonInt 5)],
                      J.Object [("name", J.String "pkg:M:f"), ("entries", jsonInt 5)]
                    ]
                )
            )
        )
        (J.sortMembers <$> lookup "functions" report)

-- | Register the tables of two units on a machine of two capabilities, the
-- first table two times, and write the rows as the generated code does.
tickyReportSource :: String
tickyReportSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "static const char *const names[] = {\"pkg:M:f\", \"pkg:M:\\\"quoted\\\\name\\\"\", \"pkg:M:unused\"};",
      "static AihcTickyTable table = {.size = 3, .row_bytes = 128, .names = names};",
      "static const char *const other_names[] = {\"other:N:g\"};",
      "static AihcTickyTable other = {.size = 1, .row_bytes = 128, .names = other_names};",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  aihc_program_environment_initialize();",
      "  AihcCapability *capability = aihc_machine_new(1);",
      "  aihc_machine_set_capabilities(capability, 2);",
      "  uint64_t *rows = aihc_ticky_register(capability, &table);",
      "  if (aihc_ticky_register(capability, &table) != rows) return 1;",
      "  if (((uintptr_t)rows & 127) != 0) return 2;",
      "  rows[0] = 2; rows[1] = 7;",
      "  rows[16] = 3; rows[17] = 5;",
      "  uint64_t *other_rows = aihc_ticky_register(capability, &other);",
      "  other_rows[16] = 5;",
      "  aihc_runtime_statistics_report();",
      "  return 0;",
      "}"
    ]

-- | The coverage counters in the HPCTIXFILE file.
--
-- The same exception to the fixture rule as 'tickyReportTest'. The tested
-- property is that the counters of an earlier run go on, as in GHC: a
-- module with the same name, hash, and size adds the old counts, a module
-- with a different hash starts at zero, and an old module that this run
-- did not register stays in the file. The program writes the old file
-- with GHC's spacing, so the read accepts the file that GHC writes.
coverageReportTest :: TestTree
coverageReportTest =
  runtimeProgramTestWith "HPCTIXFILE adds the counters of this run to the counters of the old file" [] environment coverageReportSource check
  where
    tixFile directory = directory </> "program.tix"
    environment directory = [("HPCTIXFILE", tixFile directory)]
    check directory = do
      report <- readFile (tixFile directory)
      assertEqual
        "tix file"
        "Tix [ TixModule \"A\" 7 2 [11,1], TixModule \"B\\\"q\" 2 1 [3], TixModule \"Old\" 3 1 [5]]\n"
        report

-- | Write an old file, then register two modules, the first module two
-- times, and count as the generated code does.
coverageReportSource :: String
coverageReportSource =
  unlines
    [ "#include <stdio.h>",
      "#include <stdlib.h>",
      "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "static uint64_t a_ticks[2];",
      "static uint64_t b_ticks[1];",
      "static AihcHpcModule a = {.modName = \"A\", .tickCount = 2, .hashNo = 7, .tixArr = a_ticks};",
      "static AihcHpcModule b = {.modName = \"B\\\"q\", .tickCount = 1, .hashNo = 2, .tixArr = b_ticks};",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  aihc_program_environment_initialize();",
      "  FILE *old = fopen(getenv(\"HPCTIXFILE\"), \"w\");",
      "  if (old == NULL) return 1;",
      "  fputs(\"Tix [ TixModule \\\"A\\\" 7 2 [10,0], TixModule \\\"B\\\\\\\"q\\\" 1 1 [4],\\n  TixModule \\\"Old\\\" 3 1 [5]]\\n\", old);",
      "  fclose(old);",
      "  aihc_hpc_register(&a);",
      "  aihc_hpc_register(&a);",
      "  aihc_hpc_register(&b);",
      "  if (hs_hpc_rootModule() != &b || b.next != &a || a.next != NULL) return 2;",
      "  if (a.from_file != 1 || b.from_file != 0) return 3;",
      "  a_ticks[0] += 1; a_ticks[1] += 1; b_ticks[0] += 3;",
      "  aihc_runtime_statistics_report();",
      "  return 0;",
      "}"
    ]

-- | Check aihc_rts_statistic, which GHC.Stats.getRTSStats reads, against the
-- counters of the machine. A live list of 1000 cells makes the 64-byte
-- initial space collect many times, so each counter is above zero. The
-- argument tells whether the command line gives -T.
statisticAccessSource :: Bool -> String
statisticAccessSource enabled =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t cell_is_pointer[] = {1};",
      "static const AihcInfo cell_info = {.identity = 1, .field_is_pointer = cell_is_pointer, .field_count = 1, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
      "static const AihcInfo leaf_info = {.identity = 2, .field_count = 0, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
      "static AihcValue *make_node(AihcCapability *capability, const AihcInfo *info, uint64_t words) {",
      "  aihc_ensure_heap(capability, words, 0, 0, 0);",
      "  AihcValue *value = (AihcValue *)capability->heap_next;",
      "  capability->heap_next += 8 * words;",
      "  value->header = (AihcSlot)(uintptr_t)info;",
      "  return value;",
      "}",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  if (aihc_rts_statistics_enabled() != " <> (if enabled then "1" else "0") <> ") return 1;",
      "  AihcCapability *capability = aihc_machine_new(1);",
      "  AihcMachine *machine = capability->machine;",
      "  machine->globals[0] = (AihcSlot)make_node(capability, &leaf_info, 1);",
      "  for (int index = 0; index < 1000; ++index) {",
      "    AihcValue *cell = make_node(capability, &cell_info, 2);",
      "    aihc_set_field(capability, cell, 0, machine->globals[0]);",
      "    machine->globals[0] = (AihcSlot)cell;",
      "  }",
      "  aihc_heap_account(capability);",
      "  if (machine->gc_count == 0) return 2;",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_GC_COUNT) != machine->gc_count) return 3;",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_MAJOR_GC_COUNT) != machine->gc_full_count) return 4;",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_ALLOCATED_BYTES) != capability->heap_allocated_bytes) return 5;",
      "  uint64_t live = aihc_rts_statistic(AIHC_STATISTIC_LIVE_BYTES);",
      "  if (live == 0 || live != machine->heap_live_bytes) return 6;",
      "  /* The list only grows, so the last collection kept the most bytes. */",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_MAX_LIVE_BYTES) != live) return 7;",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_PEAK_HEAP_BYTES) != machine->heap_peak_bytes) return 8;",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_GC_TIME_NS) != machine->gc_time_ns) return 9;",
      "  if (aihc_rts_statistic(AIHC_STATISTIC_LAST_GENERATION) != machine->gc_last_generation) return 10;",
      "  return 0;",
      "}"
    ]

-- | Check the environment parser of aihc_runtime_options.lir on crafted
-- environments, then take the real one. Build a live list of 1000 cells so
-- the 64-byte initial space collects many times, and end the program the
-- given way.
statisticsSource :: StatisticsEnding -> String
statisticsSource ending =
  unlines
    ( [ "#include \"aihc_runtime.h\"",
        "#include \"aihc_runtime_internal.h\"",
        "#include <stdlib.h>",
        "#include <string.h>",
        "/* The allocation protocol of compiled code: reserve the words of the",
        "   object, then bump the heap pointer and write the header. The runtime has",
        "   no allocator to call, so a program here does what a backend does. */",
        "static inline AihcValue *place_node(AihcCapability *capability,",
        "                                    const AihcInfo *info, uint64_t words) {",
        "  AihcValue *value = (AihcValue *)capability->heap_next;",
        "  capability->heap_next += 8 * words;",
        "  value->header = (AihcSlot)(uintptr_t)info;",
        "  return value;",
        "}",
        "static inline AihcValue *make_node(AihcCapability *capability,",
        "                                   const AihcInfo *info, uint64_t words) {",
        "  aihc_ensure_heap(capability, words, 0, 0, 0);",
        "  return place_node(capability, info, words);",
        "}",
        "static const uint8_t cell_is_pointer[] = {1};",
        "static const AihcInfo cell_info = {.identity = 1, .field_is_pointer = cell_is_pointer, .field_count = 1, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
        "static const AihcInfo leaf_info = {.identity = 2, .field_count = 0, .frame_kind = AIHC_FRAME_NONE, .object_kind = AIHC_OBJECT_NODE};",
        "static char *const crafted[] = {\"OTHER=1\", \"AIHC_RTS_STATS=crafted\", \"AIHC_RTS_STATSX=no\", NULL};",
        "static char *const empty_value[] = {\"AIHC_RTS_STATS=\", NULL};",
        "/* The missing terminator makes this buffer malformed. */",
        "static const char malformed[] = \"AIHC_RTS_STATS=x\";",
        "static int path_is(const char *expected) {",
        "  const char *path = aihc_rts_stats_path();",
        "  if (expected == NULL || path == NULL) return expected == path;",
        "  return strcmp(path, expected) == 0;",
        "}",
        "int main(int argc, char *const argv[]) {",
        "  aihc_program_arguments_initialize(argc, argv);",
        "  if (!path_is(NULL)) return 1;",
        "  aihc_environment_initialize(crafted);",
        "  if (!path_is(\"crafted\")) return 2;",
        "  if (aihc_runtime_environment_initialize(malformed, sizeof(malformed) - 1) != -1) return 3;",
        "  if (!path_is(\"crafted\")) return 4;",
        "  aihc_environment_initialize(empty_value);",
        "  if (!path_is(NULL)) return 5;",
        "  aihc_program_environment_initialize();",
        "  if (!path_is(getenv(\"AIHC_RTS_STATS\"))) return 6;",
        "  AihcCapability *capability = aihc_machine_new(1);",
        "  aihc_reset_heap_allocated_bytes(capability);",
        "  capability->machine->globals[0] = (AihcSlot)make_node(capability, &leaf_info, 1);",
        "  for (int index = 0; index < 1000; ++index) {",
        "    AihcValue *cell = make_node(capability, &cell_info, 2);",
        "    aihc_set_field(capability, cell, 0, capability->machine->globals[0]);",
        "    capability->machine->globals[0] = (AihcSlot)cell;",
        "  }",
        "  /* Compiled code allocates without telling the runtime, so the total",
        "     is only exact once the bump pointer has been accounted for. */",
        "  aihc_heap_account(capability);",
        "  if (capability->heap_allocated_bytes != 16008) return 7;",
        "  if (capability->machine->gc_count == 0) return 8;",
        "  if (capability->machine->heap_peak_bytes == 0) return 9;"
      ]
        <> endingLines
        <> ["}"]
    )
  where
    endingLines =
      case ending of
        EndsWithProcessExit -> ["  aihc_exit_process(0);"]
        EndsWithReturn ->
          [ "  aihc_runtime_statistics_report();",
            "  return 0;"
          ]

-- | Dynamic allocation consumes space and preserves roots without a prior reservation.
dynamicAllocationSource :: String
dynamicAllocationSource =
  unlines
    [ "#include \"aihc_runtime_internal.h\"",
      "static const uint8_t fields[] = {0};",
      "static const AihcInfo info = {.field_is_pointer = fields, .field_count = 1, .object_kind = AIHC_OBJECT_NODE};",
      "int main(void) {",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  uint8_t *before = capability->heap_next;",
      "  AihcValue *first = aihc_heap_allocate(capability, 2, 0, 0, NULL, NULL);",
      "  if ((uint8_t *)first != before || capability->heap_next != before + 2 * sizeof(AihcSlot)) return 1;",
      "  first->header = (AihcSlot)(uintptr_t)&info;",
      "  first->fields[0] = 17;",
      "  AihcSlot root = (AihcSlot)(uintptr_t)first;",
      "  for (unsigned index = 0; index < 8; ++index) {",
      "    AihcValue *next = aihc_heap_allocate(capability, 2, 0, 1, &root, NULL);",
      "    next->header = (AihcSlot)(uintptr_t)&info;",
      "    next->fields[0] = index;",
      "    if ((AihcSlot)(uintptr_t)next == root || ((AihcValue *)(uintptr_t)root)->fields[0] != 17) return 2;",
      "  }",
      "  const uint64_t words = AIHC_LARGE_OBJECT_BYTES / sizeof(AihcSlot);",
      "  AihcValue *large = aihc_heap_allocate(capability, words, 0, 1, &root, NULL);",
      "  large->header = (AihcSlot)(uintptr_t)&info;",
      "  large->fields[0] = 99;",
      "  if ((AihcSlot)(uintptr_t)large == root || ((AihcValue *)(uintptr_t)root)->fields[0] != 17) return 3;",
      "  return 0;",
      "}"
    ]

-- | The heap profile of the RTS options -hT and -hi.
--
-- The program keeps three objects live through one full collection and
-- drops them before the next one. With -i0, each full collection takes a
-- census. The program writes the band and the bytes of each object to
-- @expected@, and each band must lose exactly those bytes between the two
-- censuses. The exit adds an empty sample. The two censuses see the same
-- other objects, so the test does not depend on the objects of the
-- runtime itself.
heapProfileTest :: String -> String -> TestTree
heapProfileTest name option =
  runtimeProgramTestWith name ["+RTS", option, "-i0", "-poheap", "-RTS"] environment heapProfileSource check
  where
    environment directory = [("AIHC_HEAP_TEST_DIRECTORY", directory)]
    check directory = do
      profile <- readFile (directory </> "heap.hp")
      expected <- readFile (directory </> "expected")
      let samples = heapSamples (lines profile)
      (live, dropped) <- case drop (length samples - 3) samples of
        [kept, freed, final] | final == Map.empty -> pure (kept, freed)
        _ -> assertFailure ("two censuses and an empty last sample:\n" <> profile)
      let bands = [(band, read bytes) | line <- lines expected, [band, bytes] <- [words line]] :: [(String, Integer)]
      assertEqual "the program wrote three bands" 3 (length bands)
      mapM_
        ( \(band, bytes) ->
            assertEqual
              ("the bytes that band " <> band <> " lost:\n" <> profile)
              bytes
              (Map.findWithDefault 0 band live - Map.findWithDefault 0 band dropped)
        )
        bands

-- | The memory log of the RTS option -om<file>.
--
-- The defect: a region group keeps the count of a run that changed its kind
-- or went back to the free list, so the groups do not add up to the mapped
-- bytes. The host mappings have a count of their own, so on each line the
-- groups must add up to that count. The program keeps a large array live
-- through one full collection and drops it before the next one. The large
-- group must hold the array after the first cycle and lose it after the
-- second. The exit writes the last line. The cost is one run of a small C
-- program, below one second.
memoryLogTest :: TestTree
memoryLogTest =
  runtimeProgramTestWith "-om writes the memory accounts of each gen2 cycle" ["+RTS", "-ommemory.tsv", "-RTS"] environment memoryLogSource check
  where
    environment directory = [("AIHC_HEAP_TEST_DIRECTORY", directory)]
    groups = ["nursery_bytes", "gen1_bytes", "gen2_bytes", "large_bytes", "pinned_bytes", "stack_bytes", "compact_bytes", "free_bytes"]
    check directory = do
      text <- readFile (directory </> "memory.tsv")
      (header, rows) <- case map (splitOn '\t') (lines text) of
        header : rows -> pure (header, rows)
        [] -> assertFailure "the memory log is empty"
      let records = [Map.fromList (zip header row) | row <- rows]
          number record key = case Map.lookup key record of
            Just value | [(n, "")] <- reads value -> pure (n :: Integer)
            _ -> assertFailure ("the column " <> key <> " of the memory log:\n" <> text)
      let events = map (Map.findWithDefault "" "event") records
          cycles = [record | record <- records, Map.lookup "event" record == Just "cycle"]
      assertBool ("two cycles and the exit in the memory log:\n" <> text) (length cycles >= 2 && drop (length events - 1) events == ["exit"])
      mapM_
        ( \record -> do
            mapped <- number record "mapped_bytes"
            parts <- traverse (number record) groups
            assertEqual ("the groups add up to the mapped bytes:\n" <> text) mapped (sum parts)
        )
        records
      large <- traverse (`number` "large_bytes") (drop (length cycles - 2) cycles)
      case large of
        [kept, dropped] -> assertBool ("the large group holds the array, then loses it:\n" <> text) (kept >= 800000 && dropped < kept)
        _ -> assertFailure text
    splitOn separator line = case break (== separator) line of
      (field, []) -> [field]
      (field, _ : rest) -> field : splitOn separator rest

memoryLogSource :: String
memoryLogSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <stdlib.h>",
      "#include <unistd.h>",
      "int main(int argc, char *const argv[]) {",
      "  if (chdir(getenv(\"AIHC_HEAP_TEST_DIRECTORY\")) != 0) return 1;",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  if (!aihc_memory_log_enabled) return 2;",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  AihcSlot roots[1];",
      "  aihc_ensure_heap(capability, aihc_array_words(100000), 0, NULL, NULL);",
      "  roots[0] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 100000, 0);",
      "  aihc_gc_collect_generation(capability, 2, 1, roots, NULL);",
      "  aihc_gc_collect_generation(capability, 2, 0, NULL, NULL);",
      "  aihc_runtime_statistics_report();",
      "  return 0;",
      "}"
    ]

-- | The defect: after an explicit full collection, the process keeps the
-- memory of the data that the collection found dead. The collection sweeps
-- only one slice of gen2, and the free list keeps the free regions with
-- their pages. The compiler asks for this collection before it starts the
-- linker, so the build and the linker do not both hold the memory of the
-- build (issue #4265). The program builds a chain of 2,048 arrays of 16 KiB.
-- These are below the size of a large object, so they go into gen2 segments.
-- Then it drops the chain and asks for a full collection. The resident
-- memory must fall by more than 24 MiB of the 32 MiB. Linux, macOS, and
-- FreeBSD give the resident memory. The cost is one run of a small C
-- program, below one second.
memoryReturnSource :: String
memoryReturnSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <stdio.h>",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  AihcSlot roots[1] = {0};",
      "  for (int index = 0; index < 2048; ++index) {",
      "    aihc_ensure_heap(capability, aihc_array_words(2000), 1, roots, NULL);",
      "    roots[0] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 2000, roots[0]);",
      "  }",
      "  aihc_gc_collect_generation(capability, 2, 1, roots, NULL);",
      "  uint64_t kept = aihc_host_resident_bytes();",
      "  roots[0] = 0;",
      "  aihc_gc_collect_generation(capability, 2, 0, NULL, NULL);",
      "  uint64_t left = aihc_host_resident_bytes();",
      "  fprintf(stderr, \"resident with the chain %llu, after the collection %llu\\n\", (unsigned long long)kept, (unsigned long long)left);",
      "  if (kept == 0) return 1;",
      "  return kept > left && kept - left > (UINT64_C(24) << 20) ? 0 : 2;",
      "}"
    ]

-- | The samples of a profile in the GHC .hp format: the bands between each
-- BEGIN_SAMPLE line and its END_SAMPLE line.
heapSamples :: [String] -> [Map String Integer]
heapSamples rows =
  case dropWhile (not . isBegin) rows of
    [] -> []
    _ : rest ->
      let (sample, after) = break isEnd rest
       in Map.fromList [(band, read bytes) | row <- sample, [band, bytes] <- [words row]] : heapSamples (drop 1 after)
  where
    isBegin row = take 1 (words row) == ["BEGIN_SAMPLE"]
    isEnd row = take 1 (words row) == ["END_SAMPLE"]

-- | Keep a boxed array, a byte array, and a constructor whose info table
-- names a cost-centre descriptor, as a unit built with --profile does.
-- Write the band of each in the mode that the options selected.
heapProfileSource :: String
heapProfileSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <inttypes.h>",
      "#include <stdio.h>",
      "#include <stdlib.h>",
      "#include <unistd.h>",
      "static const uint8_t leaf_is_pointer[] = {0};",
      "static const AihcCostCentre leaf_centre = {AIHC_COST_CENTRE_MAGIC, \"Leaf\", \"Test.Heap\", \"heap-test\"};",
      "static const struct { AihcInfo info; const AihcCostCentre *centre; } leaf = {",
      "  {.identity = 1, .field_is_pointer = leaf_is_pointer, .field_count = 1, .object_kind = AIHC_OBJECT_NODE}, &leaf_centre};",
      "static void band(FILE *file, const char *kind, const AihcValue *object, const char *named) {",
      "  uint64_t bytes = sizeof(AihcSlot) * aihc_value_words(object);",
      "  if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_BY_TYPE) fprintf(file, \"%s %\" PRIu64 \"\\n\", kind, bytes);",
      "  else if (named != NULL) fprintf(file, \"%s %\" PRIu64 \"\\n\", named, bytes);",
      "  else fprintf(file, \"%s@0x%\" PRIxPTR \" %\" PRIu64 \"\\n\", kind, (uintptr_t)aihc_value_info_table(object), bytes);",
      "}",
      "int main(int argc, char *const argv[]) {",
      "  if (chdir(getenv(\"AIHC_HEAP_TEST_DIRECTORY\")) != 0) return 1;",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_NONE) return 2;",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  AihcSlot roots[3];",
      "  aihc_ensure_heap(capability, aihc_array_words(100), 0, NULL, NULL);",
      "  roots[0] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 100, 0);",
      "  aihc_ensure_heap(capability, aihc_byte_array_words(1000, 0, 1), 1, roots, NULL);",
      "  roots[1] = (AihcSlot)(uintptr_t)aihc_byte_array_new(capability, 1000);",
      "  aihc_ensure_heap(capability, 2, 2, roots, NULL);",
      "  AihcValue *node = aihc_gc_allocate(capability, 2);",
      "  node->header = (AihcSlot)(uintptr_t)&leaf.info;",
      "  node->fields[0] = 5;",
      "  roots[2] = (AihcSlot)(uintptr_t)node;",
      "  aihc_gc_collect_generation(capability, 2, 3, roots, NULL);",
      "  FILE *expected = fopen(\"expected\", \"w\");",
      "  if (expected == NULL) return 3;",
      "  band(expected, \"MUT_ARR_PTRS\", aihc_untag(roots[0]), NULL);",
      "  band(expected, \"ARR_WORDS\", aihc_untag(roots[1]), NULL);",
      "  band(expected, \"CONSTR\", aihc_untag(roots[2]), \"CONSTR:heap-test:Test.Heap:Leaf\");",
      "  if (fclose(expected) != 0) return 4;",
      "  aihc_gc_collect_generation(capability, 2, 0, NULL, NULL);",
      "  aihc_runtime_statistics_report();",
      "  return 0;",
      "}"
    ]

-- | The census of -he puts the bytes of each object into the band of its
-- era. The program keeps an array of era 1 and an array of era 2 through
-- one collection, which copies both. Then it drops the array of era 2 and
-- collects again. The first census must show the two arrays in their own
-- eras, so the copy kept the era word. The second census must show no
-- band for era 2. The program has the archive of a profile build, because
-- only that build has era words.
heapEraTest :: TestTree
heapEraTest =
  testCase "-he gives each era a band of live bytes" $
    withSystemTempDirectory "aihc-runtime" $ \directory -> do
      (programExit, programErr) <-
        runRuntimeProgram
          heapErasCArguments
          directory
          ["+RTS", "-he", "-i0", "-poheap", "-RTS"]
          (\path -> [("AIHC_HEAP_TEST_DIRECTORY", path)])
          heapEraSource
      assertEqual ("runtime diagnostics:\n" <> programErr) ExitSuccess programExit
      profile <- readFile (directory </> "heap.hp")
      expected <- readFile (directory </> "expected")
      let samples = heapSamples (lines profile)
      (both, kept) <- case drop (length samples - 3) samples of
        [first, second, final] | final == Map.empty -> pure (first, second)
        _ -> assertFailure ("two censuses and an empty last sample:\n" <> profile)
      (keptBytes, droppedBytes) <- case map read (words expected) of
        [a, b] -> pure (a, b)
        _ -> assertFailure ("the program wrote two sizes:\n" <> expected)
      assertEqual ("the bands of the first census:\n" <> profile) ["1", "2"] (Map.keys both)
      assertEqual ("the bytes of era 2 in the first census:\n" <> profile) droppedBytes (Map.findWithDefault 0 "2" both)
      assertBool ("era 1 holds the kept array in the first census:\n" <> profile) (Map.findWithDefault 0 "1" both >= keptBytes)
      assertEqual ("the bands of the second census:\n" <> profile) ["1"] (Map.keys kept)
      assertEqual
        ("era 1 keeps its bytes in the second census:\n" <> profile)
        (Map.findWithDefault 0 "1" both)
        (Map.findWithDefault 0 "1" kept)

-- | A program without era words cannot give the census of -he. The option
-- must stop the program with a message that names the cause.
heapEraRefusedTest :: TestTree
heapEraRefusedTest =
  testCase "-he stops a program that has no era words" $
    withSystemTempDirectory "aihc-runtime" $ \directory -> do
      (programExit, programErr) <-
        runRuntimeProgram [] directory ["+RTS", "-he", "-RTS"] (const []) heapEraRefusedSource
      assertBool ("the program must fail:\n" <> programErr) (programExit /= ExitSuccess)
      assertBool
        ("the message names the profile build:\n" <> programErr)
        ("the RTS option -he needs a program built with aihc build --profile" `T.isInfixOf` T.pack programErr)

-- | Allocate one array in era 1 and one in era 2. Collect with both as roots,
-- then with only the array of era 1. Write the bytes of the two arrays to
-- @expected@.
heapEraSource :: String
heapEraSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "#include <inttypes.h>",
      "#include <stdio.h>",
      "#include <stdlib.h>",
      "#include <unistd.h>",
      "int main(int argc, char *const argv[]) {",
      "  if (chdir(getenv(\"AIHC_HEAP_TEST_DIRECTORY\")) != 0) return 1;",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  if (aihc_heap_profile_mode != AIHC_HEAP_PROFILE_BY_ERA) return 2;",
      "  if (getUserEra() != 1) return 3;",
      "  AihcCapability *capability = aihc_machine_new(0);",
      "  AihcSlot roots[2];",
      "  aihc_ensure_heap(capability, aihc_array_words(100), 0, NULL, NULL);",
      "  roots[0] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 100, 0);",
      "  if (incrementUserEra(1) != 2) return 4;",
      "  aihc_ensure_heap(capability, aihc_array_words(300), 1, roots, NULL);",
      "  roots[1] = (AihcSlot)(uintptr_t)aihc_array_new(capability, 300, 0);",
      "  aihc_gc_collect_generation(capability, 2, 2, roots, NULL);",
      "  FILE *expected = fopen(\"expected\", \"w\");",
      "  if (expected == NULL) return 5;",
      "  fprintf(expected, \"%\" PRIu64 \" %\" PRIu64 \"\\n\",",
      "          sizeof(AihcSlot) * aihc_value_words(aihc_untag(roots[0])),",
      "          sizeof(AihcSlot) * aihc_value_words(aihc_untag(roots[1])));",
      "  if (fclose(expected) != 0) return 6;",
      "  aihc_gc_collect_generation(capability, 2, 1, roots, NULL);",
      "  aihc_runtime_statistics_report();",
      "  return 0;",
      "}"
    ]

-- | Read the RTS options. The option -he must stop the program first.
heapEraRefusedSource :: String
heapEraRefusedSource =
  unlines
    [ "#include \"aihc_runtime.h\"",
      "#include \"aihc_runtime_internal.h\"",
      "int main(int argc, char *const argv[]) {",
      "  aihc_program_arguments_initialize(argc, argv);",
      "  return 0;",
      "}"
    ]

-- | Read a JSON file that the runtime writes. The file must hold one object.
readJsonObject :: String -> FilePath -> IO [(Text, J.Value)]
readJsonObject what path = do
  bytes <- BS.readFile path
  case J.parseJson bytes of
    Left err -> assertFailure (what <> " JSON: " <> T.unpack (J.renderParseError err))
    Right (J.Object members) -> pure members
    Right _ -> assertFailure (what <> " JSON: expected an object")

-- | A member of a JSON object whose value must be an integer.
integerMember :: String -> (Text, J.Value) -> IO (String, Integer)
integerMember what (key, value) = case value of
  J.Number n | Just i <- J.numberToInteger n -> pure (T.unpack key, i)
  _ -> assertFailure (what <> " JSON: the value of " <> T.unpack key <> " is not an integer")

jsonInt :: Integer -> J.Value
jsonInt = J.Number . J.numberFromInteger
