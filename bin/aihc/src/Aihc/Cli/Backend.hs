-- | The Lir backend of each target. Every target lowers GC-GRIN to Lir and
-- compiles the Lir module with one backend: a direct object writer for
-- Apple ARM64, Linux AMD64, and Linux ARM64, or a text form that Clang
-- assembles for LLVM and WebAssembly.
module Aihc.Cli.Backend
  ( BackendOutput (..),
    ModuleParts (..),
    compileLirWith,
    compileLirTo,
    compileLirObject,
    compileEntryObject,
    compileEntryObjectFor,
    compileGrinTo,
    compileGrinToFor,
    lirModuleDefinesCode,
    lowerTargetFor,
    renderLirModule,
    nativeSourceExtension,
    nativeSourceIsLir,
  )
where

import Aihc.Amd64.Lir qualified as Amd64
import Aihc.Arm64.Lir qualified as Arm64
import Aihc.Grin.Gc (GcGrinProgram)
import Aihc.Lir.Lint qualified as Lint
import Aihc.Lir.Lower (LowerTarget, amd64Target, appleArm64Target, linuxArm64Target, posixTarget64, wasip3Target)
import Aihc.Lir.Lower qualified as Lower
import Aihc.Lir.Pretty (renderModule)
import Aihc.Lir.Syntax (Item (..), Module (..))
import Aihc.Llvm.Lir qualified as Llvm
import Aihc.Native (NativeTarget (..), backendCompiler, llvmLtoArguments, optimizationArgument, runtimeOptimizationLevel)
import Aihc.Native.Emit (ModuleParts (..), NativeSteps)
import Aihc.Wasm.Lir qualified as Wasm
import Control.Monad (unless, when)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Exit (ExitCode (..))
import System.FilePath (takeBaseName, (</>))
import System.Process (readProcessWithExitCode)

data BackendOutput
  = -- | A finished object file.
    BackendObject !BL.ByteString
  | -- | A source file for the compiler driver of the target.
    BackendSource !Text

-- | The lowering target of a native target.
lowerTargetFor :: NativeTarget -> LowerTarget
lowerTargetFor target =
  case target of
    AppleArm64 -> appleArm64Target
    LinuxAmd64 -> amd64Target
    LinuxArm64 -> linuxArm64Target
    Wasm32Wasip3 -> wasip3Target
    _ -> posixTarget64

-- | Compile one Lir module for the target. The object backends lint the
-- module only when asked to; the text backends always do.
compileLirWith :: Bool -> NativeTarget -> Module -> Either String BackendOutput
compileLirWith lint target lirModule =
  case target of
    AppleArm64 -> either (Left . show) (Right . BackendObject) (Arm64.compileLirObjectWith Arm64.DarwinPlatform lint lirModule)
    LinuxAmd64 -> either (Left . show) (Right . BackendObject) (Amd64.compileLirObjectWith lint lirModule)
    LinuxArm64 -> either (Left . show) (Right . BackendObject) (Arm64.compileLirObjectWith Arm64.LinuxPlatform lint lirModule)
    Llvm -> either (Left . show) (Right . BackendSource) (Llvm.compileLirModule lirModule)
    Wasm32Wasip3 -> either (Left . show) (Right . BackendSource) (Wasm.compileLirModule lirModule)

-- | Write a native object, or return source for an external compiler.
compileLirTo :: Bool -> NativeTarget -> Module -> FilePath -> IO (Maybe Text)
compileLirTo lint target lirModule path = case target of
  AppleArm64 -> Arm64.writeLirObjectWith Arm64.DarwinPlatform lint lirModule path >> pure Nothing
  LinuxAmd64 -> Amd64.writeLirObjectWith lint lirModule path >> pure Nothing
  LinuxArm64 -> Arm64.writeLirObjectWith Arm64.LinuxPlatform lint lirModule path >> pure Nothing
  _ -> do
    output <- either (ioError . userError . ("Lir backend failed: " <>)) pure (compileLirWith lint target lirModule)
    case output of
      BackendObject bytes -> BL.writeFile path bytes >> pure Nothing
      BackendSource source -> pure (Just source)

-- | Compile one Lir module to an object. An object target writes the object
-- directly. A text target writes the backend source as @name@ with the
-- source extension of the target under @directory@ and lets the compiler
-- driver of the target assemble it.
-- LLVM uses the runtime optimization level for these standalone units,
-- which include the RTS helpers and executable entry code. A @--lto@ build
-- of the LLVM target compiles them to bitcode, so that the link optimizes
-- them with the program; see 'llvmLtoArguments'.
compileLirObject :: Bool -> NativeTarget -> String -> Module -> FilePath -> FilePath -> IO ()
compileLirObject lto target name lirModule directory object = do
  output <- compileLirTo True target lirModule object
  case output of
    Nothing -> pure ()
    Just source -> do
      let sourcePath = directory </> name <> nativeSourceExtension target
      TIO.writeFile sourcePath source
      (compiler, arguments) <- backendCompiler target
      let optimizationArguments = [optimizationArgument runtimeOptimizationLevel | target == Llvm] <> llvmLtoArguments target lto
      (exitCode, _stdout, stderr) <- readProcessWithExitCode compiler (arguments <> optimizationArguments <> ["-c", sourcePath, "-o", object]) ""
      case exitCode of
        ExitSuccess -> pure ()
        ExitFailure _ -> ioError (userError (compiler <> " failed (" <> show exitCode <> "): " <> stderr))

-- | Whether a Lir module has anything to put in an object. A unit that holds
-- only constants, or only inline functions, is there to be included by the
-- others and produces no object.
--
-- The runtime reaches this with one module, @rts.lir@, which includes its
-- code-free units rather than naming them, so nothing it installs answers
-- False here. The check stays for a package that names such a unit itself.
lirModuleDefinesCode :: Module -> Bool
lirModuleDefinesCode lirModule = any definesCode (moduleItems lirModule)
  where
    definesCode item =
      case item of
        ItemFunction _ -> True
        ItemGlobal _ -> True
        ItemData _ -> True
        ItemInfoSources _ -> True
        ItemExternFunction _ -> False
        ItemExternData _ -> False
        ItemConstant _ -> False
        ItemInclude _ -> False

-- | Compile the entry unit of an executable to @object@. The entry starts
-- the runtime and enters the program; the entry of every executable is the
-- same, so it is generated rather than read from a source. With the
-- cost-centre flag, the entry starts the cost-centre profiler. The entry also holds the default RTS options of the executable.
compileEntryObject :: Bool -> Bool -> [Text] -> NativeTarget -> FilePath -> FilePath -> IO ()
compileEntryObject = compileEntryObjectFor Lower.IndirectEntries

-- | 'compileEntryObject' for a program with the given entry calls.
compileEntryObjectFor :: Lower.EntryCalls -> Bool -> Bool -> [Text] -> NativeTarget -> FilePath -> FilePath -> IO ()
compileEntryObjectFor calls lto profileCostCentres runtimeOptions target directory object = do
  entryModule <- either (ioError . userError . ("Lir entry generation failed: " <>) . show) pure (Lower.lowerEntryFor calls (lowerTargetFor target) profileCostCentres runtimeOptions)
  compileLirObject lto target (takeBaseName object) entryModule directory object

-- | Compile GC-GRIN to the object at @path@, or to the source at
-- @sourcePath@ for the compiler driver of the target. The result tells
-- whether a source was written. The object backends and the WebAssembly
-- backend take each Lir item as conversion produces it, so the Lir module is
-- never complete in memory. The Lir of the module is written to @lirPath@
-- when one is given. The LLVM target writes IR for the code goal, and the
-- other targets ignore it. The WebAssembly target uses the static code
-- model.
compileGrinTo :: Bool -> Lower.ModuleSettings -> Llvm.CodeGoal -> NativeTarget -> Maybe FilePath -> GcGrinProgram -> FilePath -> FilePath -> IO Bool
compileGrinTo = compileGrinToFor Wasm.Static Nothing Nothing

-- | 'compileGrinTo' with the code model of the WebAssembly target. The other
-- targets do not read the code model. With parts, the object backends lower
-- and encode a large module in parts, on more than one thread. See
-- 'Aihc.Native.Emit.writeGrinObjectPartsWith'. The object then depends on
-- the module only, not on the threads. The other targets do not write
-- parts. With a clock, the object backends add the time of each
-- native step to it. The other targets do not read the clock.
compileGrinToFor :: Wasm.CodeModel -> Maybe ModuleParts -> Maybe NativeSteps -> Bool -> Lower.ModuleSettings -> Llvm.CodeGoal -> NativeTarget -> Maybe FilePath -> GcGrinProgram -> FilePath -> FilePath -> IO Bool
compileGrinToFor model parts steps lint settings goal target lirPath gcProgram sourcePath path = case target of
  AppleArm64 -> fromMaybe (Arm64.writeGrinObjectWith Arm64.DarwinPlatform (parts >>= modulePartsTemplates) steps lint settings lirPath gcProgram path) (parts >>= \moduleParts -> Arm64.writeGrinObjectPartsWith Arm64.DarwinPlatform steps lint settings moduleParts lirPath gcProgram path) >> pure False
  LinuxAmd64 -> fromMaybe (Amd64.writeGrinObjectWith (parts >>= modulePartsTemplates) steps lint settings lirPath gcProgram path) (parts >>= \moduleParts -> Amd64.writeGrinObjectPartsWith steps lint settings moduleParts lirPath gcProgram path) >> pure False
  LinuxArm64 -> fromMaybe (Arm64.writeGrinObjectWith Arm64.LinuxPlatform (parts >>= modulePartsTemplates) steps lint settings lirPath gcProgram path) (parts >>= \moduleParts -> Arm64.writeGrinObjectPartsWith Arm64.LinuxPlatform steps lint settings moduleParts lirPath gcProgram path) >> pure False
  Wasm32Wasip3 -> do
    let produce output = Lower.lowerModuleTo (lowerTargetFor target) settings (const output) gcProgram >>= either (ioError . userError . ("Lir generation failed: " <>) . show) pure
    Wasm.writeLirItems model lint produce lirPath sourcePath
    pure True
  Llvm -> do
    lirModule <- either (ioError . userError . ("Lir generation failed: " <>) . show) pure (Lower.lowerModule (lowerTargetFor target) settings gcProgram)
    mapM_ (\dump -> TIO.writeFile dump (renderLirModule lirModule)) lirPath
    when lint $ do
      let items = moduleItems lirModule
          errors = Lint.unreferencedDataErrors items (foldMap Lint.itemDataReferences items)
      unless (null errors) (ioError (userError ("Lir lint failed:\n" <> unlines (map (T.unpack . Lint.renderLintError) errors))))
    source <- either (ioError . userError . ("Lir backend failed: " <>) . show) pure (Llvm.compileLirModuleFor goal lirModule)
    TIO.writeFile sourcePath source
    pure True

-- | The Lir text of a module, as the object backends dump it: one item to
-- a line group, with a final newline.
renderLirModule :: Module -> Text
renderLirModule lirModule =
  foldMap (\item -> renderModule (Module [item]) <> "\n") (moduleItems lirModule)

-- | The extension of the source kept next to an object. An object target
-- keeps the Lir text.
nativeSourceExtension :: NativeTarget -> String
nativeSourceExtension target =
  case target of
    AppleArm64 -> ".lir"
    LinuxAmd64 -> ".lir"
    LinuxArm64 -> ".lir"
    Llvm -> ".ll"
    Wasm32Wasip3 -> ".s"

-- | Whether the source kept beside the object of a target is the Lir text.
-- An object backend writes the object itself, so Lir is the last form of
-- the module there is to keep.
nativeSourceIsLir :: NativeTarget -> Bool
nativeSourceIsLir target =
  case target of
    AppleArm64 -> True
    LinuxAmd64 -> True
    LinuxArm64 -> True
    Llvm -> False
    Wasm32Wasip3 -> False
