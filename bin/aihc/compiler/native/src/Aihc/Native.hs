{-# LANGUAGE OverloadedStrings #-}

-- | Architecture-neutral support shared by backend code generators.
module Aihc.Native
  ( Amd64Level (..),
    NativeCpsCall (..),
    NativeCpsTransfer (..),
    NativeRuntimeCall (..),
    NativeTarget (..),
    OptimizationLevel (..),
    WasmSysroot (..),
    backendArchiver,
    backendSymbolReader,
    backendCompiler,
    cxxStandardLibraryArguments,
    executableLinkArguments,
    PositionIndependence (..),
    nativeTargetHasFrameworks,
    handwrittenCArguments,
    filePrefixMapArguments,
    handwrittenCOverrideArguments,
    buildAddrLiteralPool,
    defaultOptimizationLevel,
    runtimeOptimizationLevel,
    executableEntryName,
    executableEntryParts,
    hostNativeTarget,
    llvmCodeGenerationArguments,
    llvmLto,
    llvmLtoArguments,
    llvmLtoLinkArguments,
    llvmLtoPartitionArguments,
    lldReadsClangBitcode,
    nativeTargetTriple,
    nativeTargetStoreDirectory,
    nativeCpsPrimitiveCall,
    nativeCpsPrimitiveCalls,
    nativeRuntimePrimitiveCall,
    nativeRuntimePrimitiveCalls,
    optimizationArgument,
    parseNativeTarget,
    parseOptimizationLevel,
    readWasmClangProcessWithExitCode,
    renderLinkedFunctionSymbol,
    renderLinkedConstructorInfoSymbol,
    renderLinkedPartialConstructorInfoSymbol,
    renderLinkedGlobalSymbol,
    targetRunsOnHost,
    renderNativeTarget,
    renderOptimizationLevel,
    wasmClangCommand,
    wasmSysroot,
    wasmSysrootArchives,
  )
where

import Aihc.Grin.Syntax
import Control.Monad (filterM)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.List (intercalate, sort)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Array qualified as TA
import Data.Text.Internal (Text (..))
import Data.Text.Unsafe qualified as TU
import Data.Word (Word8)
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (addTrailingPathSeparator, (</>))
import System.IO.Error (tryIOError)
import System.Info qualified as System
import System.Process (readProcessWithExitCode)

-- | The fixed linked global that starts each executable.
executableEntryName :: Text
executableEntryName = T.intercalate "\0" [package, moduleName, name]
  where
    (package, moduleName, name) = executableEntryParts

-- | The package, module, and name of the global that starts each
-- executable.
executableEntryParts :: (Text, Text, Text)
executableEntryParts = ("exe", "Aihc.Entry", "entry")

-- | A complete backend and executable target.
-- Every target consumes Lir. See @docs/lir.md@.
data NativeTarget
  = AppleArm64
  | LinuxAmd64 !Amd64Level
  | Llvm
  | Wasm32Wasip3
  deriving (Eq, Ord, Show)

-- | The processors that the code of an AMD64 target runs on. Only the names
-- of the target, instruction selection, and the runtime depend on it.
data Amd64Level
  = -- | A processor with LZCNT, BMI1, BMI2, FMA3, and POPCNT: Intel since
    -- Haswell (2013) and AMD since Excavator (2015).
    Amd64Modern
  | -- | Each x86-64 processor. The code uses the baseline of the
    -- architecture, with SSE2.
    Amd64Portable
  deriving (Bounded, Enum, Eq, Ord, Show)

renderNativeTarget :: NativeTarget -> String
renderNativeTarget target =
  case target of
    AppleArm64 -> "apple-arm64"
    LinuxAmd64 Amd64Modern -> "linux-amd64"
    LinuxAmd64 Amd64Portable -> "linux-amd64-portable"
    Llvm -> "llvm"
    Wasm32Wasip3 -> "wasm32-wasip3"

parseNativeTarget :: String -> Either String NativeTarget
parseNativeTarget value =
  case value of
    "apple-arm64" -> Right AppleArm64
    "arm64-apple-darwin" -> Right AppleArm64
    "linux-amd64" -> Right (LinuxAmd64 Amd64Modern)
    "x86_64-unknown-linux-gnu" -> Right (LinuxAmd64 Amd64Modern)
    "linux-amd64-portable" -> Right (LinuxAmd64 Amd64Portable)
    "llvm" -> Right Llvm
    "wasm32-wasip3" -> Right Wasm32Wasip3
    "wasip3" -> Right Wasm32Wasip3
    _ -> Left "target must be apple-arm64, linux-amd64, linux-amd64-portable, llvm, or wasm32-wasip3"

-- | Render a NUL-separated logical linker identity as a readable, reversible
-- object symbol. ASCII letters and digits stay intact, components use a single
-- underscore separator, and only literal underscores or unsafe UTF-8 bytes
-- are escaped.
--
-- An escape is @__@, an optional decimal repeat count, and then either a
-- single-letter code from 'escapeCodes' or @x@ and two hex digits. Reading it
-- back is unambiguous: the count stops at the first non-digit, which is the
-- code. Both the count and the codes exist because tuple constructors are
-- almost entirely punctuation, and spelling @(,,,)@ out one @__x2c@ at a time
-- made the symbol grow with the arity and the object file grow with its cube.
--
-- Reading it back needs the components to be non-empty, which
-- 'Aihc.Grin.Syntax.grinScopedName' guarantees by always supplying a package,
-- a module, and a base name. An empty one would put two separators in a row,
-- and a run of underscores cannot say how it was split.
--
-- The compiler makes the symbol of each function that a module defines or
-- uses. Thus the bytes of the name go through one loop into one array, with
-- no intermediate string. An escape has at most five bytes for each byte of
-- the name, and this gives the size of the array.
renderLinkedFunctionSymbol :: Text -> Text
renderLinkedFunctionSymbol (Text source offset size)
  | size == 0 = T.empty
  | otherwise = runST $ do
      target <- TA.new (TU.lengthWord8 unstructuredPrefix + 5 * size)
      start <- if structured offset then pure 0 else writeText target 0 unstructuredPrefix
      written <- render target start offset
      TA.shrinkM target written
      array <- TA.unsafeFreeze target
      pure (Text array 0 written)
  where
    end = offset + size
    structured index
      | index >= end = False
      | TA.unsafeIndex source index == 0 = True
      | otherwise = structured (index + 1)
    -- Copy a byte that stays intact, and escape the run of another byte.
    render :: TA.MArray s -> Int -> Int -> ST s Int
    render target position index
      | index >= end = pure position
      | asciiAlphaNumeric byte = TA.unsafeWrite target position byte *> render target (position + 1) (index + 1)
      | byte == 0 = TA.unsafeWrite target position underscore *> render target (position + 1) (index + 1)
      | otherwise = do
          let after = runEnd byte (index + 1)
              count = after - index
          TA.unsafeWrite target position underscore
          TA.unsafeWrite target (position + 1) underscore
          -- A count of one stays implicit so that every name has one spelling.
          next <- if count == 1 then pure (position + 2) else writeText target (position + 2) (T.pack (show count))
          next' <- writeCode target next byte
          render target next' after
      where
        byte = TA.unsafeIndex source index
    runEnd byte index
      | index < end && TA.unsafeIndex source index == byte = runEnd byte (index + 1)
      | otherwise = index
    writeCode :: TA.MArray s -> Int -> Word8 -> ST s Int
    writeCode target position byte =
      case lookup byte escapeCodes of
        Just code -> (position + 1) <$ TA.unsafeWrite target position code
        Nothing -> do
          TA.unsafeWrite target position lowerX
          TA.unsafeWrite target (position + 1) (hexDigit (byte `shiftR` 4))
          TA.unsafeWrite target (position + 2) (hexDigit (byte .&. 0x0f))
          pure (position + 3)
    writeText :: TA.MArray s -> Int -> Text -> ST s Int
    writeText target position (Text array from count) =
      (position + count) <$ TA.copyI count target position array from
    hexDigit nibble
      | nibble < 10 = 48 + nibble
      | otherwise = 87 + nibble
    asciiAlphaNumeric byte =
      (byte >= 48 && byte <= 57)
        || (byte >= 65 && byte <= 90)
        || (byte >= 97 && byte <= 122)
    underscore = 95
    lowerX = 120

-- | The start of the symbol of a name with no components.
unstructuredPrefix :: Text
unstructuredPrefix = "aihc_entry_"

-- | Short escape codes for the bytes that Haskell names use most, measured
-- over the installed store. A coded escape costs three bytes where the hex
-- form costs five.
--
-- A code may be neither @x@, which introduces the hex form, nor a digit,
-- which a repeat count uses. Any byte without a code still round-trips
-- through the hex form, so this table is a size choice and not a limit on
-- what can be named.
escapeCodes :: [(Word8, Word8)]
escapeCodes = [(ascii source, ascii code) | (source, code) <- table]
  where
    ascii = fromIntegral . fromEnum
    table =
      [ ('_', 'u'),
        (',', 'c'),
        ('.', 'd'),
        ('-', 'm'),
        ('(', 'p'),
        (')', 'q'),
        ('$', 's'),
        ('#', 'h'),
        ('\'', 'r'),
        ('>', 'g'),
        ('=', 'e'),
        ('<', 'l'),
        ('*', 'a'),
        (':', 'o'),
        ('/', 'f'),
        ('+', 't'),
        ('[', 'k'),
        (']', 'j')
      ]

-- | Render the object symbol for one static Haskell value.
renderLinkedGlobalSymbol :: Text -> Text
renderLinkedGlobalSymbol = renderLinkedFunctionSymbol

-- | Render the object symbol for the saturated form of one constructor.
renderLinkedConstructorInfoSymbol :: Text -> Int -> Text
renderLinkedConstructorInfoSymbol name remaining =
  "aihc_c_" <> renderLinkedFunctionSymbol name <> "_" <> T.pack (show remaining)

-- | Render the object symbol for the unsaturated form of one constructor.
-- Every stage between the bare constructor and the saturated one shares this
-- info table and records its own width in the object, so one constructor
-- needs one such symbol however many arguments it takes.
renderLinkedPartialConstructorInfoSymbol :: Text -> Text
renderLinkedPartialConstructorInfoSymbol name =
  "aihc_constructor_" <> renderLinkedFunctionSymbol name <> "_partial"

hostNativeTarget :: Maybe NativeTarget
hostNativeTarget
  | System.os == "darwin" && System.arch `elem` ["aarch64", "arm64"] = Just AppleArm64
  | System.os == "linux" && System.arch == "x86_64" = Just (LinuxAmd64 Amd64Modern)
  | otherwise = Nothing

-- | Whether the code of a target runs on the machine that aihc runs on. The
-- LLVM target is always that machine. An AMD64 host runs the code of each
-- AMD64 level: aihc itself is code for a modern processor.
targetRunsOnHost :: NativeTarget -> Bool
targetRunsOnHost target =
  case (target, hostNativeTarget) of
    (Llvm, _) -> True
    (LinuxAmd64 _, Just (LinuxAmd64 _)) -> True
    (_, host) -> Just target == host

-- | The Clang triple of one target. It selects the C ABI and the libc the
-- objects are compiled against, which is not the same question as the
-- interface a finished program speaks.
--
-- The WebAssembly target compiles for @wasm32-wasip3@, the triple of the
-- libc that wasi-sdk builds for WASI 0.3. That libc keeps its stack pointer
-- and its thread-local storage behind functions, calls the host through the
-- component model, and blocks in a call with the waitable-set builtins, so
-- the runtime and the libc have to agree on it.
nativeTargetTriple :: NativeTarget -> String
nativeTargetTriple target =
  case target of
    AppleArm64 -> "arm64-apple-darwin"
    LinuxAmd64 _ -> "x86_64-unknown-linux-gnu"
    Llvm -> "llvm"
    Wasm32Wasip3 -> "wasm32-wasip3"

-- | Render the stable store directory for one compilation target.
nativeTargetStoreDirectory :: NativeTarget -> FilePath
nativeTargetStoreDirectory target =
  case target of
    AppleArm64 -> "arm64-macos-apple"
    LinuxAmd64 Amd64Modern -> "amd64-linux-gnu"
    LinuxAmd64 Amd64Portable -> "amd64-linux-gnu-portable"
    Llvm -> "llvm"
    Wasm32Wasip3 -> "wasm32-wasip3"

-- | The @-O@ level of a build. The level names what the build is for,
-- and "Aihc.Cli.OptimizationPlan" expands it into the scope of the build
-- and the System FC passes to run; no pass reads the level. It is also
-- the level Clang receives for the C sources of a package and for the
-- LLVM output of the @llvm@ target. The object backends do not read it.
data OptimizationLevel
  = O0
  | O1
  | O2
  | Os
  deriving (Eq, Ord, Show, Enum, Bounded)

defaultOptimizationLevel :: OptimizationLevel
defaultOptimizationLevel = O0

-- | The level the runtime and entry archives are compiled at. They are
-- compiled once per target, before any program names a level, and they
-- stay hot for the whole life of every program linked against them.
runtimeOptimizationLevel :: OptimizationLevel
runtimeOptimizationLevel = O2

-- | Parse the argument of a @-O@ option.
parseOptimizationLevel :: String -> Either String OptimizationLevel
parseOptimizationLevel value =
  case value of
    "0" -> Right O0
    "1" -> Right O1
    "2" -> Right O2
    "s" -> Right Os
    _ -> Left "expected 0, 1, 2 or s"

-- | The argument of a level, as the @-O@ option takes it.
renderOptimizationLevel :: OptimizationLevel -> String
renderOptimizationLevel level =
  case level of
    O0 -> "0"
    O1 -> "1"
    O2 -> "2"
    Os -> "s"

-- | The Clang argument of a level.
optimizationArgument :: OptimizationLevel -> String
optimizationArgument level = "-O" <> renderOptimizationLevel level

-- | Whether a build is a link-time optimized build of the @llvm@ target.
-- A @--lto@ build of that target compiles every input to LLVM bitcode
-- rather than to machine code: the program, the runtime units, the C
-- sources of the packages and the C wrappers of their @capi@ imports. The
-- link then optimizes the whole program as one module, so a call from the
-- program into the runtime, or from a runtime unit into the collector, is
-- inlined like a call inside one unit.
--
-- Such a build links no archive. An archive tool reads each member to
-- build the symbol table of an archive, and a linker reads that table to
-- choose members: an @llvm-ar@ of an older LLVM refuses bitcode from a
-- newer Clang, and GNU ld rejects an archive whose table it cannot read.
-- The archive of a package is built without a table, and the link takes
-- the wrapper objects of each package as objects, beside the C objects it
-- takes as objects already.
--
-- The other targets are not such a build: the object backends write
-- machine code, and the WebAssembly target assembles text that no LTO
-- reads.
llvmLto :: NativeTarget -> Bool -> Bool
llvmLto target lto = target == Llvm && lto

-- | The Clang argument that compiles an input of a link-time optimized
-- build of the @llvm@ target to bitcode; see 'llvmLto'. The same argument
-- goes on the link, where Clang passes the optimizer of the linker its
-- level; the link takes the level of the build beside it.
llvmLtoArguments :: NativeTarget -> Bool -> [String]
llvmLtoArguments target lto = ["-flto" | llvmLto target lto]

-- | The arguments of the link of a link-time optimized build: the LTO
-- argument, and the level the optimizer of the linker runs at. A link that
-- reads no bitcode takes none.
--
-- At @-Os@, the link also removes the local symbols. LLVM gives each
-- @internal@ function and datum of the program a local symbol with its
-- name, and the linker keeps these symbols. MicroHs has approximately
-- 86,000 of them, and they make 5 MB of a 13 MB executable. The object
-- backends name their local symbols with the linker-private prefix @l@,
-- so their executables do not keep them. At the other levels, the symbols
-- stay for profilers and debuggers.
llvmLtoLinkArguments :: NativeTarget -> Bool -> OptimizationLevel -> [String]
llvmLtoLinkArguments target lto level =
  case llvmLtoArguments target lto of
    [] -> []
    arguments -> arguments <> [optimizationArgument level] <> llvmLinkCodeGenerationArguments <> ["-Wl,-x" | level == Os]

-- | The arguments that let the link of a link-time optimized build
-- generate the code of the whole program in parallel partitions; see
-- 'llvmLto'. The link first optimizes the program as one module. Then the
-- code generator of LLVM runs on one thread, unless the module is split
-- into partitions. For the 192 MB of bitcode of @aihc-tc-bench@ at @-O2@,
-- that code generation took approximately 5 minutes on one thread.
--
-- Only LLD links the partitions correctly. With GNU ld and the LLVM gold
-- plugin, a partition refers to a thread-local variable of another
-- partition as an ordinary symbol, and the link fails with "TLS definition
-- mismatches non-TLS reference". LLVM 18 and LLVM 21 both do this, also
-- for a small C program. The runtime has thread-local variables. Thus a
-- link uses partitions only when LLD is available, and then it links with
-- LLD.
--
-- The argument tells whether LLD is available. LLD is available only if it
-- can read the bitcode of Clang; see 'lldReadsClangBitcode'. The partitions
-- change the layout of the code, so the executable depends on their count.
-- Thus the count is the constant 'llvmLtoPartitions', and it does not depend on the
-- machine. The same input then gives the same executable on each machine.
-- LLD generates the code of the partitions on at most one thread for each
-- core, and the number of threads does not change the output. The linker of
-- macOS takes no partition count, so a link there gives no argument.
llvmLtoPartitionArguments :: NativeTarget -> Bool -> Bool -> [String]
llvmLtoPartitionArguments target lto lld
  | llvmLto target lto && System.os /= "darwin" && lld = ["-fuse-ld=lld", "-Wl,--lto-partitions=" <> show llvmLtoPartitions]
  | otherwise = []

-- | The count of partitions of a link-time optimized link; see
-- 'llvmLtoPartitionArguments'. It is a constant, because the executable
-- depends on it. A machine with fewer cores runs some partitions one after
-- the other.
llvmLtoPartitions :: Int
llvmLtoPartitions = 8

-- | Whether an LLD can read the bitcode that a Clang writes. The arguments
-- are the outputs of @clang --version@ and @ld.lld --version@.
--
-- The LTO of LLD reads bitcode with the LLVM of LLD. An LLVM reads the
-- bitcode of the same or an older LLVM, but not of a newer LLVM. A
-- machine can have a Clang and an LLD from different LLVM releases. For
-- example, a benchmark machine had Clang 21.1.8 and LLD 19.1.7, and each
-- @-O2@ and @-Os@ build of the @llvm@ target failed with "Unknown attribute
-- kind". Thus LLD must have the same or a newer LLVM major version. If a
-- version is not known, this gives False.
lldReadsClangBitcode :: String -> String -> Bool
lldReadsClangBitcode clangVersion lldVersion =
  case (llvmMajorVersion clangVersion, llvmMajorVersion lldVersion) of
    (Just clang, Just lld) -> lld >= clang
    _ -> False

-- | The major version in the first line of the @--version@ output of an
-- LLVM tool, for example 21 in "clang version 21.1.8" and 19 in
-- "Ubuntu LLD 19.1.7 (compatible with GNU linkers)".
llvmMajorVersion :: String -> Maybe Int
llvmMajorVersion output =
  listToMaybe
    [ read major
    | word <- words (takeWhile (/= '\n') output),
      let (major, rest) = span isDigit word,
      not (null major),
      take 1 rest == "."
    ]

-- | The LLVM code generator options of the @llvm@ target.
--
-- On x86-64, LLVM shrink-wrapping breaks a @tailcc@ function whose tail
-- calls need stack argument areas of different sizes. X86 calculates one
-- return address change for the function, but shrink-wrapping puts the
-- stack adjustment on some paths only. On a path without the adjustment,
-- the tail call moves the stack pointer too high. The Lir of AIHC makes
-- such functions, and the programs then fail at exit. Thus this target
-- disables shrink-wrapping on x86-64. See AIHC issue #2566 and LLVM issue
-- #109279. AArch64 keeps the adjustment in the entry block, so it does not
-- need this.
--
-- Clang gives these options to the code generator of each compile. A
-- compile with @-flto@ runs no code generator, so the link must also get
-- them; see 'llvmLinkCodeGenerationArguments'.
llvmCodeGenerationArguments :: [String]
llvmCodeGenerationArguments = concat [["-mllvm", option] | option <- llvmX86CodeGenerationOptions]

-- | The options of 'llvmCodeGenerationArguments' for the LTO link. Clang
-- does not give @-mllvm@ to the LTO code generator of the linker, so each
-- option goes to the linker directly. A Mach-O linker takes it after
-- @-mllvm@, and an ELF linker takes it as a plugin option.
llvmLinkCodeGenerationArguments :: [String]
llvmLinkCodeGenerationArguments
  | System.os == "darwin" = ["-Wl,-mllvm," <> option | option <- llvmX86CodeGenerationOptions]
  | otherwise = ["-Wl,-plugin-opt=" <> option | option <- llvmX86CodeGenerationOptions]

-- | The code generator options of the @llvm@ target on an x86-64 host;
-- see 'llvmCodeGenerationArguments'.
llvmX86CodeGenerationOptions :: [String]
llvmX86CodeGenerationOptions = ["-enable-shrink-wrap=false" | System.arch == "x86_64"]

-- | Arguments for compiling handwritten C: the runtime sources and the C
-- sources of a Hackage package, as opposed to the code aihc generates.
--
-- The runtime takes 'runtimeOptimizationLevel'. It is compiled once per
-- backend and collector, before any program names a level, and it stays hot
-- for the whole life of every program linked against it. An optimizing
-- level is also required rather than merely wanted there: the runtime
-- builds with -Werror, and glibc's features.h raises #warning when
-- _FORTIFY_SOURCE is set without -O, which the Nixpkgs Clang wrapper does.
-- The C sources of a package take the level of the build.
--
-- Callers append their own arguments, so a caller that wants a different level
-- can still override this by passing one later on the command line.
handwrittenCArguments :: OptimizationLevel -> [String]
handwrittenCArguments level = [optimizationArgument level]

-- | Arguments that remove the given directories from each path that Clang
-- puts into an object: in @__FILE__@, in @assert@ messages, and in debug
-- information. A file in one of the directories is then named by its path
-- relative to that directory, as GHC under Cabal names a C source of a
-- package. Thus the object does not change when the directories move.
filePrefixMapArguments :: [FilePath] -> [String]
filePrefixMapArguments directories =
  ["-ffile-prefix-map=" <> addTrailingPathSeparator directory <> "=" | directory <- directories]

-- | Arguments that follow the options of a package, so that they take
-- precedence over them. A package can set its own level in @cc-options@,
-- as the runtime does with @-O2@. A build at @-Os@ asks for small code in
-- the whole program, so its level replaces the level of the package.
handwrittenCOverrideArguments :: OptimizationLevel -> [String]
handwrittenCOverrideArguments level = [optimizationArgument level | level == Os]

-- | Select the compiler driver and target arguments.
backendCompiler :: NativeTarget -> IO (FilePath, [String])
backendCompiler target =
  case target of
    -- No -O flag, matching the other targets. These arguments compile the code
    -- aihc generates, which aihc has already optimised before emitting it, so
    -- Clang's optimiser was redundant work on the hottest path in the compiler:
    -- containers spent 32.7 s of a 39.8 s install in Clang at -O2, against
    -- 8.1 s through the in-house arm64 backend. Handwritten C is a separate
    -- case; see handwrittenCArguments.
    Llvm -> pure ("clang", ["-Wno-override-module"] <> llvmCodeGenerationArguments <> (if System.os == "darwin" then [] else elfCodeArguments))
    Wasm32Wasip3 -> do
      compiler <- fromMaybe "clang" <$> lookupEnv "AIHC_WASM_CLANG"
      pure
        ( compiler,
          [ "--target=" <> nativeTargetTriple target,
            "-mtail-call",
            "-mmultivalue",
            "-mreference-types",
            "-msign-ext"
          ]
        )
    AppleArm64 -> do
      -- A Linux host compiles for macOS with the SDK headers named by
      -- AIHC_APPLE_SDK and, because the nixpkgs Clang wrapper injects Linux
      -- arguments, usually an unwrapped Clang named by AIHC_APPLE_CLANG.
      compiler <- fromMaybe "clang" <$> lookupEnv "AIHC_APPLE_CLANG"
      sdk <- lookupEnv "AIHC_APPLE_SDK"
      pure (compiler, ["--target=" <> nativeTargetTriple target, appleMinimumVersionArgument] <> maybe [] (\root -> ["-isysroot", root]) sdk)
    LinuxAmd64 _ -> nativeCompiler
  where
    -- An ELF linker removes unreachable code one section at a time, so
    -- Clang puts each function and each variable in its own section. A
    -- Mach-O object is divided at its symbols instead.
    nativeCompiler = pure ("clang", ["--target=" <> nativeTargetTriple target] <> elfCodeArguments)

-- | The oldest macOS that the objects of the Apple target run on. The triple
-- has no macOS version. On a macOS host, Clang then uses the version of the
-- host. On a Linux host, Clang uses a macOS version older than 10.7, and
-- that version has no thread-local storage. Thus, the argument gives one
-- version, and the objects are the same on each host.
--
-- macOS 12 is the first macOS on which the linker writes chained fixups.
-- With an older version, the linker writes rebase opcodes in
-- @__LINKEDIT@, and these opcodes make the executable larger. For example,
-- they are 209 KB of the aihc-tc-bench executable at @-Os@.
appleMinimumVersionArgument :: String
appleMinimumVersionArgument = "-mmacos-version-min=12.0"

-- | The Clang arguments of all code for an ELF target.
--
-- An ELF executable links as a PIE by default, so the objects must be
-- position independent. The default of Clang is not the same on all
-- systems. Upstream Clang compiles position-independent code by default,
-- but the Clang of Fedora does not (#3317). Thus the arguments set @-fPIE@
-- explicitly. An object with @-fPIE@ also links into an executable that
-- is not a PIE.
elfCodeArguments :: [String]
elfCodeArguments = "-fPIE" : elfSectionArguments

-- | The Clang arguments that give each function and each variable its own
-- ELF section.
elfSectionArguments :: [String]
elfSectionArguments = ["-ffunction-sections", "-fdata-sections"]

-- | Whether an ELF executable is position independent (PIE). The kernel
-- loads a PIE at a random address (ASLR), so an attacker cannot know the
-- address of its code and data. A Mach-O executable on arm64 and a
-- WebAssembly component ignore this setting.
data PositionIndependence
  = PositionIndependent
  | -- | The executable loads at a fixed address. This is less safe: the
    -- addresses of all code and static data are known before the program
    -- starts.
    PositionDependent
  deriving (Eq, Show)

-- | The link arguments of an executable. The linker removes the functions
-- and the data that nothing reaches from the entry. On macOS, the
-- executable also exports no symbol: nothing loads it as a library, so the
-- export trie is dead weight. An ELF executable exports no symbol unless
-- the link asks for it.
--
-- AIHC info tables and static closures hold absolute pointers. In an ELF
-- PIE, the dynamic loader writes each of these pointers at load time. A
-- usual @R_X86_64_RELATIVE@ entry is 24 bytes for each pointer, which
-- makes the executable approximately 40% larger. Thus the link packs the
-- relative relocations (@DT_RELR@). The pointers are adjacent, so a bitmap
-- word of 8 bytes holds up to 63 of them. glibc 2.36 and later read
-- @DT_RELR@. An older linker ignores the option with a warning. The
-- constant data with pointers is in @.data.rel.ro@, not @.rodata@, so the
-- executable has no text relocations (@DT_TEXTREL@).
--
-- The registry of info table sources is a section that the runtime reads
-- through its start and stop symbols. GNU ld keeps a section that these
-- symbols name. LLD 13 and later do not, so a link with LLD and
-- @--gc-sections@ removes the section. The option @-z nostart-stop-gc@
-- gives the behavior of GNU ld to LLD.
--
-- The WebAssembly linker removes unreachable functions without an
-- argument, and exports only what the link names.
executableLinkArguments :: PositionIndependence -> NativeTarget -> [String]
executableLinkArguments independence target =
  case target of
    AppleArm64 -> appleArguments
    LinuxAmd64 _ -> elfArguments
    Llvm
      | System.os == "darwin" -> appleArguments
      | otherwise -> elfArguments
    Wasm32Wasip3 -> []
  where
    appleArguments = ["-Wl,-dead_strip", "-Wl,-no_exported_symbols"]
    elfArguments =
      "-Wl,--gc-sections" : "-Wl,-z,nostart-stop-gc" : case independence of
        PositionIndependent -> ["-pie", "-Wl,-z,pack-relative-relocs"]
        PositionDependent -> ["-no-pie"]

-- | Whether the linker of a target takes macOS frameworks. Cabal gives the
-- @frameworks@ of a package to the linker on macOS only. The @llvm@ target
-- compiles for the host, so the host decides.
nativeTargetHasFrameworks :: NativeTarget -> Bool
nativeTargetHasFrameworks target =
  case target of
    AppleArm64 -> True
    LinuxAmd64 _ -> False
    Llvm -> System.os == "darwin"
    Wasm32Wasip3 -> False

-- | The link arguments that add the C++ standard library of a target, for a
-- program that links a package with @cxx-sources@. The C driver links only
-- libc, so the library is named the way GHC's @system-cxx-std-lib@ does it:
-- @libc++@ on macOS and @libstdc++@ on Linux. The @llvm@ target compiles
-- for the host, so the host decides.
--
-- The WASI sysroot holds a libc and no C++ library, so the WebAssembly
-- target has no answer; see 'Aihc.Hackage.Cabal.targetFlagOverrides' for
-- how a package avoids needing one there.
cxxStandardLibraryArguments :: NativeTarget -> Either String [String]
cxxStandardLibraryArguments target =
  case target of
    AppleArm64 -> Right ["-lc++"]
    LinuxAmd64 _ -> Right ["-lstdc++"]
    Llvm
      | System.os == "darwin" -> Right ["-lc++"]
      | otherwise -> Right ["-lstdc++"]
    Wasm32Wasip3 -> Left "the wasm32-wasip3 target has no C++ standard library: its sysroot supplies libc only, so a package with cxx-sources cannot be linked"

-- | The WASI sysroot that supplies libc to the WebAssembly target. The
-- runtime allocates, copies memory, and aborts through libc like every other
-- target, and a program can call any other function of it, so a sysroot is
-- required rather than optional. It has to be one that wasi-sdk 34 or later
-- builds for @wasm32-wasip3@: the libc of the other targets calls the host
-- through WASI preview 1, which the component of a program cannot import.
data WasmSysroot = WasmSysroot
  { wasmSysrootInclude :: !FilePath,
    wasmSysrootLibc :: !FilePath,
    -- | The compiler runtime archive of the target, which a link adds after
    -- the libc. A sysroot that does not carry one leaves it out.
    wasmSysrootBuiltins :: !(Maybe FilePath),
    -- | The archive of the @mmap@ emulation of the libc. WASI has no true
    -- @mmap@, and @sys/mman.h@ stops with an error unless the code defines
    -- @_WASI_EMULATED_MMAN@. Some packages include the header only for its
    -- constants, such as @memory@. A sysroot that does not carry the
    -- archive leaves it out, and the C compilations do not define the
    -- macro.
    wasmSysrootEmulatedMman :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | The archives of the sysroot that a link adds after all other inputs,
-- in order: the @mmap@ emulation, the libc, and the compiler runtime.
wasmSysrootArchives :: WasmSysroot -> [FilePath]
wasmSysrootArchives sysroot =
  maybeToList (wasmSysrootEmulatedMman sysroot) <> [wasmSysrootLibc sysroot] <> maybeToList (wasmSysrootBuiltins sysroot)

-- | Locate the WASI sysroot. @AIHC_WASM_SYSROOT@ names one directly.
-- Otherwise the well-known installation prefixes are searched, so an
-- ordinary Homebrew or wasi-sdk installation needs no configuration.
wasmSysroot :: IO WasmSysroot
wasmSysroot = do
  override <- lookupEnv "AIHC_WASM_SYSROOT"
  case override of
    Just root -> do
      found <- readWasmSysroot root
      maybe (ioError (userError (missingWasmSysrootMessage (Just root)))) pure found
    Nothing -> do
      found <- traverse readWasmSysroot wasmSysrootCandidates
      case catMaybes found of
        sysroot : _ -> pure sysroot
        [] -> ioError (userError (missingWasmSysrootMessage Nothing))

-- | Read one candidate directory, which is a sysroot when it holds both the
-- headers and the libc archive of a supported target directory.
readWasmSysroot :: FilePath -> IO (Maybe WasmSysroot)
readWasmSysroot root = do
  includes <- filterM (\directory -> doesFileExist (directory </> "stdlib.h")) [root </> "include" </> name | name <- wasmSysrootTargetNames]
  archives <- filterM doesFileExist [root </> "lib" </> name </> "libc.a" | name <- wasmSysrootTargetNames]
  builtins <- findWasmBuiltins root
  emulatedMman <- listToMaybe <$> filterM doesFileExist [root </> "lib" </> name </> "libwasi-emulated-mman.a" | name <- wasmSysrootTargetNames]
  pure $ case (includes, archives) of
    (include : _, archive : _) -> Just WasmSysroot {wasmSysrootInclude = include, wasmSysrootLibc = archive, wasmSysrootBuiltins = builtins, wasmSysrootEmulatedMman = emulatedMman}
    _ -> Nothing

-- | The target directory names of the libc that the target links.
wasmSysrootTargetNames :: [FilePath]
wasmSysrootTargetNames = ["wasm32-wasip3"]

-- | The compiler runtime archive for the target. @AIHC_WASM_BUILTINS@ names
-- one. Otherwise the sysroot itself is searched, and then the layout of a
-- wasi-sdk installation, which keeps the archive in the lib directory of its
-- compiler beside the sysroot.
findWasmBuiltins :: FilePath -> IO (Maybe FilePath)
findWasmBuiltins root = do
  override <- lookupEnv "AIHC_WASM_BUILTINS"
  let inSysroot = [root </> "lib" </> directory </> "libclang_rt.builtins.a" | directory <- ["wasm32-wasip3", "wasm32-unknown-wasip3"]]
      compilerLibrary = root </> ".." </> ".." </> "lib" </> "clang"
  versions <- do
    exists <- doesDirectoryExist compilerLibrary
    if exists then sort <$> listDirectory compilerLibrary else pure []
  let inCompiler = [compilerLibrary </> version </> "lib" </> "wasm32-unknown-wasip3" </> "libclang_rt.builtins.a" | version <- versions]
  found <- filterM doesFileExist (maybe [] pure override <> inSysroot <> inCompiler)
  pure (listToMaybe found)

-- | The installation prefixes searched when the environment names none.
wasmSysrootCandidates :: [FilePath]
wasmSysrootCandidates =
  [ "/opt/homebrew/opt/wasi-libc/share/wasi-sysroot",
    "/usr/local/opt/wasi-libc/share/wasi-sysroot",
    "/home/linuxbrew/.linuxbrew/opt/wasi-libc/share/wasi-sysroot",
    "/opt/wasi-sdk/share/wasi-sysroot",
    "/usr/local/share/wasi-sysroot",
    "/usr/share/wasi-sysroot"
  ]

missingWasmSysrootMessage :: Maybe FilePath -> String
missingWasmSysrootMessage rejected =
  unlines
    ( introduction
        <> [ "",
             "Install the sysroot of wasi-sdk 34 or later, which carries the libc of",
             "the wasm32-wasip3 target, and when it is outside a standard prefix, set",
             "AIHC_WASM_SYSROOT to the directory holding include/wasm32-wasip3 and",
             "lib/wasm32-wasip3/libc.a. The link also needs wasm-component-ld and",
             "the compiler runtime archive libclang_rt.builtins.a of the target:",
             "",
             "  https://github.com/WebAssembly/wasi-sdk/releases",
             "",
             "The searched prefixes are:"
           ]
        <> ["  " <> candidate | candidate <- wasmSysrootCandidates]
    )
  where
    introduction =
      case rejected of
        Just root ->
          [ "AIHC_WASM_SYSROOT does not name a WASI sysroot: " <> root,
            "It holds no " <> intercalate " or " [name <> "/libc.a" | name <- wasmSysrootTargetNames] <> " under lib."
          ]
        Nothing -> ["The wasm32-wasip3 target requires a WASI sysroot and none was found."]

-- | Select an archive tool that keeps object files for the selected target.
backendArchiver :: NativeTarget -> IO FilePath
backendArchiver target = do
  override <- lookupEnv "AIHC_LLVM_AR"
  case override of
    Just archiver -> pure archiver
    Nothing -> do
      llvmArchiver <- findExecutable "llvm-ar"
      case llvmArchiver of
        Just archiver -> pure archiver
        Nothing -> do
          archiver <- fromMaybe "ar" <$> findExecutable "ar"
          if System.os == "darwin" && target `notElem` [AppleArm64, Llvm] && archiver == "/usr/bin/ar"
            then ioError (userError "The selected target requires LLVM ar. Set AIHC_LLVM_AR to its path.")
            else pure archiver

-- | The tool that lists the symbols of an object, if the machine has one.
backendSymbolReader :: IO (Maybe FilePath)
backendSymbolReader = do
  llvmReader <- findExecutable "llvm-nm"
  maybe (findExecutable "nm") (pure . Just) llvmReader

-- | Deduplicate address literals and assign short, unit-local assembly labels.
buildAddrLiteralPool :: GrinProgram -> [(ByteString, Text)]
buildAddrLiteralPool program =
  [ (value, ".Laihc_addr_" <> T.pack (show index))
  | (index, value) <- zip [0 :: Int ..] values
  ]
  where
    values = Set.toAscList (Set.fromList [value | GrinLitAddr value <- grinProgramLiterals program])

-- | Select the ordinary Clang driver used for WebAssembly objects. Nix can
-- override only the executable to bypass its host-target compiler wrapper.
-- The sysroot is not part of this: an assembly input needs no headers, and
-- the C compilations add it themselves.
wasmClangCommand :: Maybe FilePath -> (FilePath, [String])
wasmClangCommand override =
  (fromMaybe "clang" override, ["--target=" <> nativeTargetTriple Wasm32Wasip3])

-- | Run Clang and, after a WebAssembly compilation failure, inspect its
-- registered targets so a target-limited installation gets an actionable
-- diagnostic without obscuring Clang's original error.
readWasmClangProcessWithExitCode :: FilePath -> [String] -> IO (ExitCode, String, String)
readWasmClangProcessWithExitCode clang arguments = do
  result@(exitCode, stdout, stderr) <- readProcessWithExitCode clang arguments ""
  case exitCode of
    ExitSuccess -> pure result
    ExitFailure _ -> do
      targetsResult <- tryIOError (readProcessWithExitCode clang ["-print-targets"] "")
      pure
        ( exitCode,
          stdout,
          case targetsResult of
            Right (ExitSuccess, targets, _targetsStderr)
              | not (hasWasm32Target targets) -> appendWasm32TargetNotice stderr
            _ -> stderr
        )

hasWasm32Target :: String -> Bool
hasWasm32Target = any lineIsWasm32Target . lines
  where
    lineIsWasm32Target line =
      case words line of
        target : _ -> target == "wasm32"
        [] -> False

appendWasm32TargetNotice :: String -> String
appendWasm32TargetNotice originalError =
  originalError
    <> separator
    <> unlines
      [ "AIHC notice: this Clang installation does not include the wasm32 target.",
        "The default Clang shipped with macOS omits WebAssembly support. Install LLVM Clang",
        "with Homebrew (`brew install llvm`) or Nix",
        "(`nix shell nixpkgs#llvmPackages.clang-unwrapped`), then set AIHC_WASM_CLANG",
        "to that Clang executable."
      ]
  where
    separator
      | null originalError = ""
      | last originalError == '\n' = "\n"
      | otherwise = "\n\n"

-- | Control transfer performed after a native CPS runtime call returns.
data NativeCpsTransfer
  = NativeCpsEnterContinuation
  | NativeCpsResumeScheduler
  deriving (Eq, Show)

-- | Architecture-neutral native ABI description for a CPS primitive.
data NativeCpsCall = NativeCpsCall
  { nativeCpsCallSymbol :: !Text,
    nativeCpsCallOperandCount :: !Int,
    nativeCpsCallPassContinuation :: !Bool,
    nativeCpsCallTransfer :: !NativeCpsTransfer
  }
  deriving (Eq, Show)

-- | Architecture-neutral native ABI description for a direct runtime
-- primitive. The machine is an implicit runtime argument rather than a GRIN
-- operand, and the result count describes the logical GRIN result independently
-- of the C function's return type.
data NativeRuntimeCall = NativeRuntimeCall
  { nativeRuntimeCallForeignCall :: !GrinForeignCall,
    nativeRuntimeCallPassMachine :: !Bool,
    nativeRuntimeCallResultCount :: !Int
  }
  deriving (Eq, Show)

nativeCpsPrimitiveCall :: Text -> Maybe NativeCpsCall
nativeCpsPrimitiveCall name = lookup name nativeCpsPrimitiveCalls

nativeCpsPrimitiveCalls :: [(Text, NativeCpsCall)]
nativeCpsPrimitiveCalls =
  [ enters "fork#" "aihc_fork" 1,
    enters "newMVar#" "aihc_mvar_new" 0,
    resumes "readMVar#" "aihc_mvar_read" 1,
    resumes "takeMVar#" "aihc_mvar_take" 1,
    resumes "putMVar#" "aihc_mvar_put" 2,
    resumes "yield#" "aihc_yield" 0,
    resumes "noDuplicate#" "aihc_no_duplicate" 0,
    resumes "awaitIO#" "aihc_await_io" 1,
    resumes "aihcControl0#" "aihc_control0" 2,
    resumes "aihcResume#" "aihc_continuation_resume" 2,
    resumes "maskAsyncExceptions#" "aihc_mask_async_exceptions" 1,
    resumes "maskUninterruptible#" "aihc_mask_uninterruptible" 1,
    resumes "unmaskAsyncExceptions#" "aihc_unmask_async_exceptions" 1,
    resumes "killThread#" "aihc_throw_to" 2
  ]
  where
    enters primitive symbol operands =
      (primitive, NativeCpsCall symbol operands False NativeCpsEnterContinuation)
    resumes primitive symbol operands =
      (primitive, NativeCpsCall symbol operands True NativeCpsResumeScheduler)

-- | Runtime calls shared by native backends. Representation-preserving
-- primitives such as freeze and thaw deliberately have no entry here.
nativeRuntimePrimitiveCall :: Text -> Maybe NativeRuntimeCall
nativeRuntimePrimitiveCall name = lookup name nativeRuntimePrimitiveCalls

nativeRuntimePrimitiveCalls :: [(Text, NativeRuntimeCall)]
nativeRuntimePrimitiveCalls =
  [ machineCall "newArray#" "aihc_array_new" [GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "newTVar#" "aihc_mutvar_new" [GrinForeignWord64] GrinForeignAddr,
    machineCall "readTVar#" "aihc_tvar_read" [GrinForeignAddr] GrinForeignWord64,
    machineCall "readTVarIO#" "aihc_tvar_read_io" [GrinForeignAddr] GrinForeignWord64,
    runtimeCall True 0 "writeTVar#" "aihc_tvar_write" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    runtimeCall True 0 "stmBegin#" "aihc_stm_begin" [] GrinForeignWord64,
    runtimeCall True 1 "stmCommit#" "aihc_stm_commit" [] GrinForeignWord64,
    runtimeCall True 1 "stmAbort#" "aihc_stm_abort" [] GrinForeignWord64,
    machineCall "adoptIOHandle#" "aihc_io_adopt" [GrinForeignInt64, GrinForeignInt64] GrinForeignAddr,
    call "stdinIOHandle#" "aihc_io_stdin" [] GrinForeignAddr,
    call "stdoutIOHandle#" "aihc_io_stdout" [] GrinForeignAddr,
    call "stderrIOHandle#" "aihc_io_stderr" [] GrinForeignAddr,
    call "ioHandleDescriptor#" "aihc_io_handle_descriptor" [GrinForeignAddr] GrinForeignInt64,
    call "ioHandlePosition#" "aihc_io_handle_position" [GrinForeignAddr] GrinForeignInt64,
    call "ioHandleSetPosition#" "aihc_io_handle_set_position" [GrinForeignAddr, GrinForeignInt64] GrinForeignInt64,
    call "ioHandleSize#" "aihc_io_handle_size" [GrinForeignAddr] GrinForeignInt64,
    call "closeIOHandle#" "aihc_io_close" [GrinForeignAddr] GrinForeignInt64,
    call "ioOpenResultError#" "aihc_io_open_result_error" [GrinForeignAddr] GrinForeignInt64,
    call "takeIOResult#" "aihc_io_take_result" [GrinForeignAddr] GrinForeignInt64,
    call "takeIOOpenResult#" "aihc_io_take_open_result" [GrinForeignAddr] GrinForeignAddr,
    call "setProgramArguments#" "aihc_program_arguments_replace" [GrinForeignAddr, GrinForeignInt64] GrinForeignInt64,
    call "setProgramEnvironment#" "aihc_program_environment_replace" [GrinForeignAddr, GrinForeignInt64] GrinForeignInt64,
    machineCall "submitIORead#" "aihc_io_submit_read" [GrinForeignAddr, GrinForeignAddr, GrinForeignInt64, GrinForeignInt64] GrinForeignAddr,
    machineCall "submitIOWrite#" "aihc_io_submit_write" [GrinForeignAddr, GrinForeignAddr, GrinForeignInt64, GrinForeignInt64] GrinForeignAddr,
    machineCall "submitIOOpen#" "aihc_io_submit_open" [GrinForeignAddr, GrinForeignInt64, GrinForeignInt64] GrinForeignAddr,
    machineCall "submitIOWait#" "aihc_io_submit_wait" [GrinForeignAddr, GrinForeignInt64, GrinForeignInt64] GrinForeignAddr,
    machineCall "stmWaitRequest#" "aihc_stm_wait_request" [] GrinForeignAddr,
    machineCall "stmWaitResult#" "aihc_stm_wait_result" [GrinForeignAddr] GrinForeignInt64,
    machineCall "newDelayTVar#" "aihc_tvar_delay" [GrinForeignInt64, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "stmActive#" "aihc_stm_active" [] GrinForeignWord64,
    machineCall "newMutVar#" "aihc_mutvar_new" [GrinForeignWord64] GrinForeignAddr,
    call "compactAllocateBlock#" "aihc_compact_allocate_block" [GrinForeignWord64, GrinForeignAddr] GrinForeignAddr,
    machineCall "compactNew#" "aihc_compact_new" [GrinForeignWord64] GrinForeignAddr,
    call "compactContains#" "aihc_compact_contains" [GrinForeignAddr, GrinForeignAddr] GrinForeignInt64,
    call "compactContainsAny#" "aihc_compact_contains_any" [GrinForeignAddr] GrinForeignInt64,
    machineProcedure "compactResize#" "aihc_compact_resize" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    call "compactSize#" "aihc_compact_size" [GrinForeignAddr] GrinForeignWord64,
    call "aihcCompactCanCopy#" "aihc_compact_can_copy" [GrinForeignAddr] GrinForeignInt64,
    call "aihcInfoSource#" "aihc_info_source_of" [GrinForeignAddr] GrinForeignAddr,
    call "aihcClosureShape#" "aihc_closure_shape" [GrinForeignAddr] GrinForeignInt64,
    call "aihcClosureFieldIsPointer#" "aihc_closure_field_is_pointer" [GrinForeignAddr, GrinForeignWord64] GrinForeignInt64,
    call "aihcClosurePointer#" "aihc_closure_pointer" [GrinForeignAddr, GrinForeignWord64] GrinForeignAddr,
    call "aihcClosureWord#" "aihc_closure_word" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    call "aihcCompactNextPointer#" "aihc_compact_next_pointer" [GrinForeignAddr, GrinForeignWord64] GrinForeignInt64,
    call "aihcCompactGetPointer#" "aihc_compact_get_pointer" [GrinForeignAddr, GrinForeignWord64] GrinForeignAddr,
    procedure "aihcCompactSetPointer#" "aihc_compact_set_pointer" [GrinForeignAddr, GrinForeignWord64, GrinForeignAddr] GrinForeignWord64,
    machineCall "aihcCompactClone#" "aihc_compact_clone" [GrinForeignAddr, GrinForeignAddr] GrinForeignAddr,
    machineCall "makeStableName#" "aihc_stable_name_make" [GrinForeignAddr] GrinForeignAddr,
    -- The weak pointer calls. See "Weak pointers" in aihc_gc.c. A weak
    -- object goes on a weak list of the machine, and a read takes the read
    -- barrier of the gen2 cycle, so these calls take the machine.
    machineCall "aihcWeakNew#" "aihc_weak_new" [GrinForeignAddr, GrinForeignAddr, GrinForeignAddr, GrinForeignAddr, GrinForeignWord64] GrinForeignAddr,
    call "aihcWeakState#" "aihc_weak_state" [GrinForeignAddr] GrinForeignInt64,
    machineCall "aihcWeakRead#" "aihc_weak_read" [GrinForeignAddr, GrinForeignInt64] GrinForeignAddr,
    machineCall "aihcWeakKill#" "aihc_weak_kill" [GrinForeignAddr, GrinForeignAddr] GrinForeignInt64,
    machineCall "aihcWeakSetForeignFinalizers#" "aihc_weak_set_foreign_finalizers" [GrinForeignAddr, GrinForeignAddr, GrinForeignAddr] GrinForeignInt64,
    machineCall "aihcWeakSetDispatch#" "aihc_weak_set_dispatch" [GrinForeignAddr] GrinForeignInt64,
    machineCall "aihcWeakPending#" "aihc_weak_pending" [] GrinForeignInt64,
    machineCall "aihcWeakTake#" "aihc_weak_take" [] GrinForeignAddr,
    machineCall "newPromptTag#" "aihc_prompt_tag_new" [] GrinForeignAddr,
    -- The thread that runs now is a field of the machine, so this call takes
    -- the machine. It only reads that field, and it allocates nothing.
    machineCall "myThreadId#" "aihc_my_thread_id" [] GrinForeignAddr,
    -- The call reads the wait fields of a thread record under the object
    -- lock, so it takes the machine. It allocates nothing.
    machineCall "aihcThreadStatus#" "aihc_thread_status" [GrinForeignAddr] GrinForeignInt64,
    -- The runtime keeps the bound threads in a table of the machine, so
    -- these calls take the machine. They allocate nothing on the heap.
    machineCall "aihcBindThread#" "aihc_bind_thread" [GrinForeignAddr] GrinForeignInt64,
    machineCall "aihcThreadBound#" "aihc_thread_bound" [GrinForeignAddr] GrinForeignInt64,
    -- The runtime keeps the signal dispatch action as a root of the
    -- capability, so this call takes the machine. It allocates nothing.
    machineCall "aihcSetSignalDispatch#" "aihc_signal_set_dispatch" [GrinForeignAddr] GrinForeignInt64,
    -- The runtime keeps the deadlock exception as a root of the capability,
    -- so this call takes the machine. It allocates nothing.
    machineCall "aihcSetDeadlockException#" "aihc_set_deadlock_exception" [GrinForeignAddr] GrinForeignInt64,
    -- The masking state is a field of the thread that runs now.
    machineCall "getMaskingState#" "aihc_get_masking_state" [] GrinForeignInt64,
    machineProcedure "copyArray#" "aihc_array_copy" [GrinForeignAddr, GrinForeignWord64, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    machineProcedure "copyMutableArray#" "aihc_array_copy" [GrinForeignAddr, GrinForeignWord64, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    machineCall "cloneArray#" "aihc_array_clone_frozen" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "cloneMutableArray#" "aihc_array_clone" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "freezeArray#" "aihc_array_clone_frozen" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "thawArray#" "aihc_array_clone" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    -- The small-array family shares the boxed-array representation, so every
    -- entry below names the boxed-array runtime function of the same shape.
    machineCall "newSmallArray#" "aihc_array_new" [GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineProcedure "copySmallArray#" "aihc_array_copy" [GrinForeignAddr, GrinForeignWord64, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    machineProcedure "copySmallMutableArray#" "aihc_array_copy" [GrinForeignAddr, GrinForeignWord64, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    machineCall "cloneSmallArray#" "aihc_array_clone_frozen" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "cloneSmallMutableArray#" "aihc_array_clone" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "freezeSmallArray#" "aihc_array_clone_frozen" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "thawSmallArray#" "aihc_array_clone" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    procedure "shrinkSmallMutableArray#" "aihc_array_shrink" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    machineCall "resizeSmallMutableArray#" "aihc_array_resize" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    -- The MVar operations that never block, so they are runtime calls rather
    -- than the CPS calls that takeMVar# and putMVar# need. tryTakeMVar# and
    -- tryReadMVar# give a flag and the contents; the runtime function
    -- returns the contents, or zero for an empty variable, and the lowering
    -- derives the flag.
    machineCall "tryTakeMVar#" "aihc_mvar_try_take" [GrinForeignAddr] GrinForeignWord64,
    machineCall "tryReadMVar#" "aihc_mvar_try_read" [GrinForeignAddr] GrinForeignWord64,
    machineCall "tryPutMVar#" "aihc_mvar_try_put" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    call "aihcInitArray#" "aihc_array_initialize" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "aihcInitArrayClone#" "aihc_array_initialize_clone" [GrinForeignAddr, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "aihcInitArrayFrozenClone#" "aihc_array_initialize_frozen_clone" [GrinForeignAddr, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    machineCall "aihcInitArrayResize#" "aihc_array_initialize_resize" [GrinForeignAddr, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    call "aihcInitByteArray#" "aihc_byte_array_initialize" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    call "aihcInitByteArrayResize#" "aihc_byte_array_initialize_resize" [GrinForeignAddr, GrinForeignAddr, GrinForeignWord64] GrinForeignAddr,
    call "aihcByteArrayPinned#" "aihc_byte_array_pin" [GrinForeignAddr] GrinForeignWord64,
    call "aihcArrayWords#" "aihc_array_words" [GrinForeignWord64] GrinForeignWord64,
    call "aihcByteArrayWords#" "aihc_byte_array_words" [GrinForeignWord64, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "aihcResizeByteArrayWords#" "aihc_byte_array_resize_words" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    machineCall "newByteArray#" "aihc_byte_array_new" [GrinForeignWord64] GrinForeignAddr,
    machineCall "newPinnedByteArray#" "aihc_byte_array_new_pinned" [GrinForeignWord64] GrinForeignAddr,
    machineCall "newAlignedPinnedByteArray#" "aihc_byte_array_new_aligned_pinned" [GrinForeignWord64, GrinForeignWord64] GrinForeignAddr,
    procedure "shrinkMutableByteArray#" "aihc_byte_array_shrink" [GrinForeignAddr, GrinForeignWord64] GrinForeignWord64,
    machineCall "resizeMutableByteArray#" "aihc_byte_array_resize" [GrinForeignAddr, GrinForeignWord64] GrinForeignAddr,
    call "fetchAddIntArray#" "aihc_byte_array_fetch_add_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "fetchSubIntArray#" "aihc_byte_array_fetch_sub_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "fetchAndIntArray#" "aihc_byte_array_fetch_and_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "fetchNandIntArray#" "aihc_byte_array_fetch_nand_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "fetchOrIntArray#" "aihc_byte_array_fetch_or_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "fetchXorIntArray#" "aihc_byte_array_fetch_xor_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "casIntArray#" "aihc_byte_array_compare_and_swap_word" [GrinForeignAddr, GrinForeignWord64, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "compareByteArrays#" "aihc_byte_array_compare" [GrinForeignAddr, GrinForeignWord64, GrinForeignAddr, GrinForeignWord64, GrinForeignWord64] GrinForeignWord64,
    call "expDouble#" "exp" [GrinForeignDouble] GrinForeignDouble,
    call "logDouble#" "log" [GrinForeignDouble] GrinForeignDouble,
    call "sinDouble#" "sin" [GrinForeignDouble] GrinForeignDouble,
    call "cosDouble#" "cos" [GrinForeignDouble] GrinForeignDouble,
    call "tanDouble#" "tan" [GrinForeignDouble] GrinForeignDouble,
    call "asinDouble#" "asin" [GrinForeignDouble] GrinForeignDouble,
    call "acosDouble#" "acos" [GrinForeignDouble] GrinForeignDouble,
    call "atanDouble#" "atan" [GrinForeignDouble] GrinForeignDouble,
    call "sinhDouble#" "sinh" [GrinForeignDouble] GrinForeignDouble,
    call "coshDouble#" "cosh" [GrinForeignDouble] GrinForeignDouble,
    call "tanhDouble#" "tanh" [GrinForeignDouble] GrinForeignDouble,
    call "asinhDouble#" "asinh" [GrinForeignDouble] GrinForeignDouble,
    call "expm1Double#" "expm1" [GrinForeignDouble] GrinForeignDouble,
    call "log1pDouble#" "log1p" [GrinForeignDouble] GrinForeignDouble,
    call "acoshDouble#" "acosh" [GrinForeignDouble] GrinForeignDouble,
    call "atanhDouble#" "atanh" [GrinForeignDouble] GrinForeignDouble,
    call "**##" "pow" [GrinForeignDouble, GrinForeignDouble] GrinForeignDouble,
    call "expFloat#" "expf" [GrinForeignFloat] GrinForeignFloat,
    call "logFloat#" "logf" [GrinForeignFloat] GrinForeignFloat,
    call "sinFloat#" "sinf" [GrinForeignFloat] GrinForeignFloat,
    call "cosFloat#" "cosf" [GrinForeignFloat] GrinForeignFloat,
    call "tanFloat#" "tanf" [GrinForeignFloat] GrinForeignFloat,
    call "asinFloat#" "asinf" [GrinForeignFloat] GrinForeignFloat,
    call "acosFloat#" "acosf" [GrinForeignFloat] GrinForeignFloat,
    call "atanFloat#" "atanf" [GrinForeignFloat] GrinForeignFloat,
    call "sinhFloat#" "sinhf" [GrinForeignFloat] GrinForeignFloat,
    call "coshFloat#" "coshf" [GrinForeignFloat] GrinForeignFloat,
    call "tanhFloat#" "tanhf" [GrinForeignFloat] GrinForeignFloat,
    call "asinhFloat#" "asinhf" [GrinForeignFloat] GrinForeignFloat,
    call "expm1Float#" "expm1f" [GrinForeignFloat] GrinForeignFloat,
    call "log1pFloat#" "log1pf" [GrinForeignFloat] GrinForeignFloat,
    call "acoshFloat#" "acoshf" [GrinForeignFloat] GrinForeignFloat,
    call "atanhFloat#" "atanhf" [GrinForeignFloat] GrinForeignFloat,
    call "powerFloat#" "powf" [GrinForeignFloat, GrinForeignFloat] GrinForeignFloat
  ]
  where
    call = runtimeCall False 1
    procedure = runtimeCall False 0
    machineCall = runtimeCall True 1
    machineProcedure = runtimeCall True 0

-- | Describe one runtime call in the shared native ABI.
runtimeCall :: Bool -> Int -> Text -> Text -> [GrinForeignType] -> GrinForeignType -> (Text, NativeRuntimeCall)
runtimeCall passMachine resultCount primitive symbol arguments result =
  ( primitive,
    NativeRuntimeCall
      { nativeRuntimeCallForeignCall =
          GrinForeignCall
            { grinForeignCallName = "$runtime$" <> symbol,
              grinForeignCallSymbol = symbol,
              grinForeignCallTarget = GrinForeignFunction,
              grinForeignCallSignature =
                GrinForeignSignature
                  { grinForeignArgumentTypes = arguments,
                    grinForeignResultType = result,
                    grinForeignEffect = GrinForeignPure
                  }
            },
        nativeRuntimeCallPassMachine = passMachine,
        nativeRuntimeCallResultCount = resultCount
      }
  )
