module Main (main) where

import Aihc.Cabal (Package, cabalVersion, parseHookedBuildInfo, parseValue)
import Aihc.Cpp qualified as Cpp
import Aihc.Hackage.Cabal qualified as HC
import Aihc.Hackage.Cpp (builtinCppMacros, cabalMacrosHeader, cppMacrosFromOptions, injectSyntheticCppMacros)
import Aihc.Hackage.Headers (HeaderTarget (..), compilerHeaderTexts)
import Aihc.Hackage.Package (Arch (..), OS (..), archName, buildArch, buildOS, mkFlagName, mkPackageName, osName, parsePackageDescription)
import Aihc.Hackage.Release (GhcRelease (..), emulatedGhc, showVersionBranch)
import Aihc.Hackage.Preprocessor (SourceFilter (..), literateFilter, sourceFilter)
import Aihc.Hackage.Unlit (LayoutChecks (..), LiterateProblem (..), layoutChecksOption, unlit)
import Control.Exception (bracket, try)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog (Property, property, success)
import System.Directory (createDirectory, createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.IO.Error (ioeGetErrorString)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main =
  defaultMain . testGroup "aihc-hackage" $
    [ testCase "generates Cabal Paths module as a normal source file" test_generatesPathsModule,
      testCase "names the target platform in the directories of a Paths module" test_pathsModuleTargetPlatform,
      testCase "collects exposed modules from active conditional library branches" test_collectsConditionalExposedModules,
      testCase "reports each listed module without a source file" test_reportsMissingModules,
      testCase "evaluates impl(ghc) conditions against the emulated compiler" test_evaluatesImplConditions,
      testCase "defines MIN_VERSION macros from resolved dependency versions" test_minVersionMacros,
      testCase "writes the same macros into a cabal_macros.h header" test_cabalMacrosHeader,
      testCase "defines MIN_TOOL_VERSION macros for the build tools" test_toolVersionMacros,
      testCase "defines MIN_VERSION macros from VERSION options of packages that are not dependencies" test_versionOptionMacros,
      testCase "reports source lines unshifted by the synthetic macro header" test_diagnosticsUseSourceLineNumbers,
      testCase "uses target byte order through ghcconfig.h" test_ghcconfigByteOrder,
      testCase "names the C type representations of the target in HsBaseConfig.h" test_hsBaseConfigTypes,
      testCase "names the event backends of the target in EventConfig.h" test_eventConfigBackends,
      testCase "defines the pointer tag macros in MachDeps.h" test_machDepsTagBits,
      testCase "extracts active build tool dependency names" test_extractsBuildToolDependencyNames,
      testCase "detects packages that default to Haskell98" test_detectsHaskell98DefaultLanguage,
      testCase "ignores inactive Haskell98 default-language branches" test_ignoresInactiveHaskell98DefaultLanguage,
      testCase "detects active custom preprocessor options" test_detectsCustomPreprocessorOptions,
      testCase "collects C sources and compile options from library cabal files" test_collectsCSources,
      testCase "turns text's simdutf flag off for wasm32" test_wasmTextSimdutfOverride,
      testCase "reads the Configure build type and merges a configure buildinfo" test_configureBuildInfo,
      testCase "finds preprocessor sources by suffix after the plain ones" test_findsPreprocessorSources,
      testCase "reads the unlit program of a component" test_readsLiterateFilter,
      testCase "keeps the columns of a program in bird tracks" test_unlitKeepsColumns,
      testCase "reads bird tracks, LaTeX blocks and CPP lines in one literate source" test_unlitReportStyles,
      testCase "reads the code blocks of a Markdown source" test_unlitMarkdown,
      testCase "reports errors in literate markup" test_unlitProblems,
      testCase "reads the source filter of the OPTIONS_GHC pragmas of a module" test_readsSourceFilter,
      testCase "adds the pkg-config flags of pkgconfig-depends" test_pkgconfigDepends,
      testCase "defines the platform macros of the target for Haskell CPP" test_platformCppMacros,
      testProperty "Hedgehog options" prop_dummy
    ]

-- | Keep the repository Hedgehog options accepted by this test suite.
prop_dummy :: Property
prop_dummy = property success

test_generatesPathsModule :: Assertion
test_generatesPathsModule =
  withTempDir "aihc-hackage-paths" $ \root -> do
    let cabalFile = root </> "paths-demo.cabal"
        srcDir = root </> "src"
        sourceFile = srcDir </> "PathsUser.hs"
    createDirectoryIfMissing True srcDir
    writeFile cabalFile pathsDemoCabal
    writeFile sourceFile pathsUserSource

    cabalBytes <- BS.readFile cabalFile
    gpd <-
      case parsePackageDescription cabalBytes of
        Right parsed -> pure parsed
        Left err -> assertFailure ("failed to parse test cabal file: " <> err)

    files <- HC.collectComponentFiles gpd root
    let paths = map HC.fileInfoPath files
        generated = root </> ".aihc-autogen" </> "Paths_paths_demo.hs"
    assertBool "expected package source module to be selected" (any ("src/PathsUser.hs" `isSuffixOf`) paths)
    assertBool "expected generated Paths module to be selected" (generated `elem` paths)

    generatedSource <- readFile generated
    assertBool "expected Cabal module header" ("module Paths_paths_demo" `isInfixOf` generatedSource)
    assertBool "expected version export" ("version :: Version" `isInfixOf` generatedSource)
    assertBool "expected getDataDir export" ("getDataDir" `isInfixOf` generatedSource)
    assertBool "expected getDataFileName export" ("getDataFileName :: FilePath -> IO FilePath" `isInfixOf` generatedSource)

    case filter ((== generated) . HC.fileInfoPath) files of
      [info] -> assertEqual "expected generated module to depend on its package and base" [T.pack "paths-demo", T.pack "base"] (HC.fileInfoDependencies info)
      _ -> assertFailure "expected exactly one FileInfo for generated Paths module"

-- | A cross build must write the directories of the target into the
-- Paths module, not those of the platform that runs the compiler.
test_pathsModuleTargetPlatform :: Assertion
test_pathsModuleTargetPlatform =
  withTempDir "aihc-hackage-paths-target" $ \root -> do
    let srcDir = root </> "src"
        (targetOs, targetArch) =
          if buildOS == Linux then (OSX, AArch64) else (Linux, X86_64)
        targetPlatform = archName targetArch <> "-" <> osName targetOs <> "-ghc-"
        hostPlatform = archName buildArch <> "-" <> osName buildOS <> "-ghc-"
    createDirectoryIfMissing True srcDir
    writeFile (srcDir </> "PathsUser.hs") pathsUserSource
    gpd <- parseTestCabal pathsDemoCabal
    _ <- HC.collectLibraryFilesFor targetOs targetArch gpd root
    generatedSource <- readFile (root </> ".aihc-autogen" </> "Paths_paths_demo.hs")
    assertBool "expected the target platform in the data directory" (("/usr/local/share/" <> targetPlatform) `isInfixOf` generatedSource)
    assertBool "expected no host platform in the module" (not (hostPlatform `isInfixOf` generatedSource))

test_collectsConditionalExposedModules :: Assertion
test_collectsConditionalExposedModules =
  withTempDir "aihc-hackage-conditional-exposed" $ \root -> do
    let cabalFile = root </> "conditional-exposed.cabal"
        srcDir = root </> "src" </> "Control" </> "Category"
        sourceFile = srcDir </> "Unicode.hs"
    createDirectoryIfMissing True srcDir
    writeFile cabalFile conditionalExposedCabal
    writeFile sourceFile "module Control.Category.Unicode where\n"

    cabalBytes <- BS.readFile cabalFile
    gpd <-
      case parsePackageDescription cabalBytes of
        Right parsed -> pure parsed
        Left err -> assertFailure ("failed to parse test cabal file: " <> err)

    files <- HC.collectComponentFiles gpd root
    let paths = map HC.fileInfoPath files
    assertBool "expected conditionally exposed module to be selected" (any ("src/Control/Category/Unicode.hs" `isSuffixOf`) paths)

-- A build without the missing modules was a success before. A generated
-- module has no source file, and it is not an error.
test_reportsMissingModules :: Assertion
test_reportsMissingModules =
  withTempDir "aihc-hackage-missing-modules" $ \root -> do
    createDirectoryIfMissing True (root </> "src")
    writeFile (root </> "src" </> "Present.hs") "module Present where\n"
    package <-
      parseTestCabal $
        unlines
          [ "cabal-version: 2.4",
            "name: missing-demo",
            "version: 1.0",
            "build-type: Simple",
            "library",
            "  exposed-modules: Present, Absent.First",
            "  other-modules: Absent.Second, Paths_missing_demo, PackageInfo_missing_demo, Generated",
            "  autogen-modules: Generated",
            "  hs-source-dirs: src",
            "  build-depends: base",
            "  default-language: Haskell2010"
          ]
    result <- try (HC.collectLibraryFiles package root)
    case result of
      Right _ -> assertFailure "expected an error for the missing modules"
      Left err ->
        assertEqual
          "the error names the missing modules only"
          ("The package missing-demo-1.0 has no source file for these modules of the library: Absent.First, Absent.Second. The source directories are: " <> root </> "src")
          (ioeGetErrorString err)

-- A package that guards a @build-depends@ on @impl(ghc >= X)@ must take the
-- same branch as its @#if __GLASGOW_HASKELL__@ does, whatever compiler built
-- aihc itself. Both read the emulated release.
test_evaluatesImplConditions :: Assertion
test_evaluatesImplConditions = do
  let compilerVersion = releaseCompilerVersion emulatedGhc
      major = take 2 compilerVersion
      next = init major ++ [last major + 2]
      cabalSource = implConditionalCabal (showVersionBranch major) (showVersionBranch next)
  gpd <- parseTestCabal cabalSource
  assertEqual "exposed modules" ["Current.Branch"] (map T.unpack (HC.collectLibraryExposedModules gpd))
  let macro name = T.unpack <$> Map.lookup (T.pack name) builtinCppMacros
  let ghcVersionMacro = case major of
        (majorFirst : majorSecond : _) -> show (majorFirst * 100 + majorSecond)
        _ -> "the emulated GHC version needs two components"
  assertEqual "__GLASGOW_HASKELL__" (Just ghcVersionMacro) (macro "__GLASGOW_HASKELL__")
  assertEqual "__GLASGOW_HASKELL_FULL_VERSION__" (Just (show (showVersionBranch compilerVersion))) (macro "__GLASGOW_HASKELL_FULL_VERSION__")

-- The synthetic @MIN_VERSION_*@ macros compare against the resolved
-- dependency versions the way Cabal's @cabal_macros.h@ does.
test_minVersionMacros :: Assertion
test_minVersionMacros = do
  let versions = Map.fromList [(T.pack "base", [4, 21, 2, 0])]
      injected = injectSyntheticCppMacros "Demo.hs" [] versions (map T.pack ["base", "unknown-pkg"]) [] (T.pack "body\n")
      macroLines = T.lines injected
      hasLine expected = assertBool expected (T.pack expected `elem` macroLines)
  hasLine "#define VERSION_base \"4.21.2.0\""
  hasLine "#define MIN_VERSION_base(major1,major2,minor) ((major1) < 4 || (major1) == 4 && (major2) < 21 || (major1) == 4 && (major2) == 21 && (minor) <= 2)"
  hasLine "#define MIN_VERSION_unknown_pkg(major1,major2,minor) 1"
  let compilerVersion = releaseCompilerVersion emulatedGhc
  hasLine ("#define MIN_VERSION_ghc(major1,major2,minor) " <> atLeastThree compilerVersion)
  assertBool "MIN_VERSION_GLASGOW_HASKELL is a comparison" (any (T.pack "#define MIN_VERSION_GLASGOW_HASKELL(ma,mi,pl1,pl2) (" `T.isPrefixOf`) macroLines)
  hasLine "#line 1 \"Demo.hs\""
  assertEqual "source follows the macros" (Just (T.pack "body")) (Just (last macroLines))
  where
    atLeastThree version =
      let (a, b, c) = case take 3 (version ++ repeat 0) of
            [x, y, z] -> (show x, show y, show z)
            _ -> error "unreachable"
       in "((major1) < " <> a <> " || (major1) == " <> a <> " && (major2) < " <> b <> " || (major1) == " <> a <> " && (major2) == " <> b <> " && (minor) <= " <> c <> ")"

-- The splice package of a module gives the versions of the dependencies of
-- the module that it does not have as VERSION_ options. Their MIN_VERSION_
-- macros must be defined, or an #if on them selects the wrong branch.
test_versionOptionMacros :: Assertion
test_versionOptionMacros = do
  let injected = injectSyntheticCppMacros "Demo.hs" ["-DVERSION_monad_logger=\"0.3.42\""] Map.empty [] [] (T.pack "body\n")
      macroLines = T.lines injected
  assertBool
    "MIN_VERSION_monad_logger is defined"
    (T.pack "#define MIN_VERSION_monad_logger(major1,major2,minor) ((major1) < 0 || (major1) == 0 && (major2) < 3 || (major1) == 0 && (major2) == 3 && (minor) <= 42)" `elem` macroLines)

-- Cabal defines a MIN_TOOL_VERSION_ macro for GHC and for each build tool.
-- The alex lexers of yi-language select their code with
-- @#if MIN_TOOL_VERSION_alex(3,2,0)@. Without the macro, the @#if@ is 0 and
-- selects the code for an old alex, which does not type check.
test_toolVersionMacros :: Assertion
test_toolVersionMacros = do
  let injected = injectSyntheticCppMacros "Demo.hs" [] Map.empty [] (map T.pack ["alex", "hspec-discover", "ghc"]) (T.pack "body\n")
      macroLines = T.lines injected
      hasLine expected = assertBool expected (T.pack expected `elem` macroLines)
  hasLine "#define MIN_TOOL_VERSION_alex(major1,major2,minor) 1"
  hasLine "#define MIN_TOOL_VERSION_hspec_discover(major1,major2,minor) 1"
  assertBool
    "MIN_TOOL_VERSION_ghc is a comparison"
    (any (T.pack "#define MIN_TOOL_VERSION_ghc(major1,major2,minor) ((major1) < " `T.isPrefixOf`) macroLines)
  assertEqual "one MIN_TOOL_VERSION_ghc macro" 1 (length (filter (T.pack "#define MIN_TOOL_VERSION_ghc" `T.isPrefixOf`) macroLines))
  let header = T.lines (cabalMacrosHeader [] Map.empty [] [T.pack "alex"])
  assertBool "the cabal_macros.h header has the tool macro" (T.pack "#define MIN_TOOL_VERSION_alex(major1,major2,minor) 1" `elem` header)
  let overridden = T.lines (injectSyntheticCppMacros "Demo.hs" ["-UMIN_TOOL_VERSION_alex"] Map.empty [] [T.pack "alex"] (T.pack "body\n"))
  assertBool "an explicit -U wins" (not (any (T.pack "#define MIN_TOOL_VERSION_alex" `T.isPrefixOf`) overridden))

-- The header a C-compiler-driven preprocessor is given carries the same
-- dependency macros, plus the @__GLASGOW_HASKELL__@ family that aihc's own
-- CPP pass supplies through its macro map instead. It carries no @#line@
-- directive: it is a file of its own, not a prefix of the source.
test_cabalMacrosHeader :: Assertion
test_cabalMacrosHeader = do
  let versions = Map.fromList [(T.pack "base", [4, 21, 2, 0])]
      headerLines = T.lines (cabalMacrosHeader [] versions [T.pack "base"] [])
      hasLine expected = assertBool expected (T.pack expected `elem` headerLines)
  hasLine "#define MIN_VERSION_base(major1,major2,minor) ((major1) < 4 || (major1) == 4 && (major2) < 21 || (major1) == 4 && (major2) == 21 && (minor) <= 2)"
  hasLine "#define VERSION_base \"4.21.2.0\""
  assertBool "__GLASGOW_HASKELL__ is defined" (any (T.pack "#define __GLASGOW_HASKELL__ " `T.isPrefixOf`) headerLines)
  assertBool "the word macros stay out, the C headers define those" (not (any (T.pack "WORD_SIZE_IN_BITS" `T.isInfixOf`) headerLines))
  assertBool "no #line directive" (not (any (T.pack "#line" `T.isPrefixOf`) headerLines))
  -- A name the package settles itself is left alone, as in the source pass.
  let overridden = T.lines (cabalMacrosHeader ["-UMIN_VERSION_base", "-U__GLASGOW_HASKELL__"] versions [T.pack "base"] [])
  assertBool "an explicit -U wins" (not (any (T.pack "#define MIN_VERSION_base" `T.isPrefixOf`) overridden))
  assertBool "an explicit -U wins for the compiler macros" (not (any (T.pack "#define __GLASGOW_HASKELL__ " `T.isPrefixOf`) overridden))

-- The synthetic macro header shifts every line of the file it is prepended
-- to, so it ends with a @#line@ directive. Without it a diagnostic names a
-- line as many lines below the real one as the header is long.
test_diagnosticsUseSourceLineNumbers :: Assertion
test_diagnosticsUseSourceLineNumbers = do
  let path = "Demo.hs"
      versions = Map.fromList [(T.pack "base", [4, 21, 2, 0])]
      source = T.pack "module Demo where\n#warning demo warning\ndata Flag = Flag\n"
      injected = injectSyntheticCppMacros path [] versions [T.pack "base"] [] source
      config =
        Cpp.defaultConfig
          { Cpp.configInputFile = path,
            Cpp.configMacros = Map.mapKeys TE.encodeUtf8 (Map.map TE.encodeUtf8 (cppMacrosFromOptions []))
          }
  assertBool "the header must actually prepend lines" (length (T.lines injected) > length (T.lines source))
  case Cpp.preprocess config (TE.encodeUtf8 injected) of
    Cpp.Done result ->
      case Cpp.resultDiagnostics result of
        [diagnostic] -> do
          assertEqual "warning line" 2 (Cpp.diagLine diagnostic)
          assertEqual "warning file" path (Cpp.diagFile diagnostic)
        diagnostics -> assertFailure ("expected one diagnostic, got " <> show (length diagnostics))
    Cpp.NeedInclude request _ -> assertFailure ("unexpected include request: " <> show (Cpp.includePath request))

-- The missing ghcconfig.h stops the CPP pass for an Alex scanner.
-- Alex also needs the target byte order to read its tables.
test_ghcconfigByteOrder :: Assertion
test_ghcconfigByteOrder = mapM_ check [False, True]
  where
    check bigEndian = do
      let target = HeaderTarget 8 8 bigEndian (T.pack "linux") (T.pack "x86_64")
          headers = compilerHeaderTexts target
          source = BSC.pack "#include \"ghcconfig.h\"\n#include \"ghcconfig.h\"\n#ifdef WORDS_BIGENDIAN\nbig\n#else\nlittle\n#endif\n"
          drive step = case step of
            Cpp.Done result -> pure result
            Cpp.NeedInclude request resume ->
              case lookup (Cpp.includePath request) headers of
                Just content -> drive (resume (Just (TE.encodeUtf8 content)))
                Nothing -> assertFailure ("missing include: " <> Cpp.includePath request)
      result <- drive (Cpp.preprocess Cpp.defaultConfig source)
      assertEqual "CPP diagnostics" [] (Cpp.resultDiagnostics result)
      assertEqual
        "target byte order"
        [BSC.pack (if bigEndian then "big" else "little")]
        (concatMap BSC.words (filter (not . BSC.isPrefixOf (BSC.pack "#line ")) (BSC.lines (Cpp.resultOutput result))))

-- lens uses the HTYPE_ macros as the types that the newtypes of
-- Foreign.C.Types unwrap to. A long and a size_t are narrower on wasm32.
-- data-endian uses HTYPE_SSIZE_T. A mode_t is narrower on darwin.
test_hsBaseConfigTypes :: Assertion
test_hsBaseConfigTypes = do
  check (HeaderTarget 8 8 False (T.pack "linux") (T.pack "x86_64")) "Int64 Word64 Int32 Int64 Word32"
  check (HeaderTarget 8 8 False (T.pack "darwin") (T.pack "aarch64")) "Int64 Word64 Int32 Int64 Word16"
  check (HeaderTarget 4 4 False (T.pack "wasi") (T.pack "wasm32")) "Int32 Word32 Int32 Int32 Word32"
  where
    check target expected = do
      let headers = compilerHeaderTexts target
          source = BSC.pack "#include \"HsBaseConfig.h\"\nHTYPE_LONG HTYPE_SIZE_T HTYPE_INT HTYPE_SSIZE_T HTYPE_MODE_T\n"
          drive step = case step of
            Cpp.Done result -> pure result
            Cpp.NeedInclude request resume ->
              case lookup (Cpp.includePath request) headers of
                Just content -> drive (resume (Just (TE.encodeUtf8 content)))
                Nothing -> assertFailure ("missing include: " <> Cpp.includePath request)
      result <- drive (Cpp.preprocess Cpp.defaultConfig source)
      assertEqual "CPP diagnostics" [] (Cpp.resultDiagnostics result)
      assertEqual
        "type macros"
        (BSC.words (BSC.pack expected))
        (concatMap BSC.words (filter (not . BSC.isPrefixOf (BSC.pack "#line ")) (BSC.lines (Cpp.resultOutput result))))

-- usb includes EventConfig.h, which a GHC installation ships. Without the
-- header, the CPP pass stops with a missing include. The header tells the
-- event backend of the operating system of the target.
test_eventConfigBackends :: Assertion
test_eventConfigBackends = do
  check (HeaderTarget 8 8 False (T.pack "darwin") (T.pack "aarch64")) "kqueue"
  check (HeaderTarget 8 8 False (T.pack "linux") (T.pack "x86_64")) "epoll"
  check (HeaderTarget 4 4 False (T.pack "wasi") (T.pack "wasm32")) "poll"
  where
    check target expected = do
      let headers = compilerHeaderTexts target
          source = BSC.pack "#include \"EventConfig.h\"\n#if defined(HAVE_KQUEUE)\nkqueue\n#elif defined(HAVE_EPOLL)\nepoll\n#elif defined(HAVE_POLL)\npoll\n#endif\n"
          drive step = case step of
            Cpp.Done result -> pure result
            Cpp.NeedInclude request resume ->
              case lookup (Cpp.includePath request) headers of
                Just content -> drive (resume (Just (TE.encodeUtf8 content)))
                Nothing -> assertFailure ("missing include: " <> Cpp.includePath request)
      result <- drive (Cpp.preprocess Cpp.defaultConfig source)
      assertEqual "CPP diagnostics" [] (Cpp.resultDiagnostics result)
      assertEqual
        "event backend"
        [BSC.pack expected]
        (concatMap BSC.words (filter (not . BSC.isPrefixOf (BSC.pack "#line ")) (BSC.lines (Cpp.resultOutput result))))

-- ghc-heap reads TAG_BITS from MachDeps.h in an hsc2hs file. Without the
-- macro, the C compiler stops on Constants.hsc. The Haskell word is eight
-- bytes on each target, thus the value is 3 also on wasm32.
test_machDepsTagBits :: Assertion
test_machDepsTagBits = do
  check (HeaderTarget 8 8 False (T.pack "darwin") (T.pack "aarch64"))
  check (HeaderTarget 4 4 False (T.pack "wasi") (T.pack "wasm32"))
  where
    check target = do
      let headers = compilerHeaderTexts target
          source = BSC.pack "#include \"MachDeps.h\"\nTAG_BITS\n#if TAG_MASK == 7\nmask7\n#endif\n"
          drive step = case step of
            Cpp.Done result -> pure result
            Cpp.NeedInclude request resume ->
              case lookup (Cpp.includePath request) headers of
                Just content -> drive (resume (Just (TE.encodeUtf8 content)))
                Nothing -> assertFailure ("missing include: " <> Cpp.includePath request)
      result <- drive (Cpp.preprocess Cpp.defaultConfig source)
      assertEqual "CPP diagnostics" [] (Cpp.resultDiagnostics result)
      assertEqual
        "pointer tag macros"
        (BSC.words (BSC.pack "3 mask7"))
        (concatMap BSC.words (filter (not . BSC.isPrefixOf (BSC.pack "#line ")) (BSC.lines (Cpp.resultOutput result))))

test_extractsBuildToolDependencyNames :: Assertion
test_extractsBuildToolDependencyNames = do
  gpd <- parseTestCabal buildToolDependsCabal
  assertEqual
    "expected active modern and legacy build tools"
    (sort ["alex", "genprimopcode"])
    (sort (map T.unpack (HC.buildToolDependencyNames gpd)))

test_detectsHaskell98DefaultLanguage :: Assertion
test_detectsHaskell98DefaultLanguage = do
  explicit <- parseTestCabal haskell98DefaultLanguageCabal
  missing <- parseTestCabal missingDefaultLanguageCabal
  supported <- parseTestCabal haskell2010DefaultLanguageCabal
  assertBool "explicit Haskell98 default-language is unsupported" (HC.packageDefaultsToHaskell98 explicit)
  assertBool "missing default-language falls back to Haskell98" (HC.packageDefaultsToHaskell98 missing)
  assertBool "Haskell2010 default-language is supported" (not (HC.packageDefaultsToHaskell98 supported))

test_ignoresInactiveHaskell98DefaultLanguage :: Assertion
test_ignoresInactiveHaskell98DefaultLanguage = do
  gpd <- parseTestCabal inactiveHaskell98DefaultLanguageCabal
  assertBool "inactive Haskell98 branch should not filter the package" (not (HC.packageDefaultsToHaskell98 gpd))

test_collectsCSources :: Assertion
test_collectsCSources = do
  gpd <- parseTestCabal cSourcesCabal
  info <- expectRight (HC.collectLibraryCCompileInfo gpd "/pkg")
  assertEqual
    "expected C sources from the cabal file"
    ["/pkg/cbits/helper.c"]
    (HC.cCompileSources info)
  assertEqual
    "expected include directories from the cabal file"
    ["/pkg/cbits"]
    (HC.cCompileIncludeDirs info)
  assertEqual
    "expected cc-options from the cabal file"
    ["-std=c11"]
    (HC.cCompileCcOptions info)
  -- GHC gives the values of @-optc@ to the C compiler, and the values of
  -- @-optcxx@ to the C++ compiler. A package such as @pcre2@ defines the
  -- macros of its C sources and of its capi imports only there.
  assertEqual
    "expected the -optc options of ghc-options"
    ["-DEQUALS", "-DATTACHED", "-DSEPARATE"]
    (HC.cCompileGhcCcOptions info)
  assertEqual
    "expected the -optcxx options of ghc-options"
    ["-DCXX"]
    (HC.cCompileGhcCxxOptions info)
  assertEqual
    "expected C++ sources from the cabal file"
    ["/pkg/cbits/fast.cpp"]
    (HC.cCompileCxxSources info)
  assertEqual
    "expected cxx-options from the cabal file"
    ["-std=c++17"]
    (HC.cCompileCxxOptions info)
  assertEqual
    "expected Lir units from the x-aihc-lir-sources field"
    ["/pkg/lir/helpers.lir", "/pkg/lir/enter.lir", "/pkg/lir/with space.lir"]
    (HC.cCompileLirSources info)
  assertBool
    "inactive javascript C source is not selected"
    (not (any ("js.c" `isSuffixOf`) (HC.cCompileSources info)))

-- The WASI sysroot has no C++ standard library, so the target turns off the
-- flag that gives @text@ its C++ validator. Every other target keeps the
-- default, and the override reaches the C++ sources, the exposed modules,
-- and the CPP options alike.
--
-- The same target also turns @pure-haskell@ on, because @text@ reaches its C
-- routines through a @size_t@ that is narrower than an @Int@ there: see
-- 'HC.targetFlagOverrides'. That override has to drop the C sources and
-- define @PURE_HASKELL@ for the Haskell ones.
test_wasmTextSimdutfOverride :: Assertion
test_wasmTextSimdutfOverride =
  withTempDir "aihc-hackage-text-simdutf" $ \root -> do
    gpd <- parseTestCabal textSimdutfCabal
    let internal = root </> "src" </> "Data" </> "Text" </> "Internal" </> "Validate"
    createDirectoryIfMissing True internal
    writeFile (root </> "src" </> "Data" </> "Text.hs") "module Data.Text where\n"
    writeFile (internal </> "Simd.hs") "module Data.Text.Internal.Validate.Simd where\n"
    hostInfo <- expectRight (HC.collectLibraryCCompileInfoFor buildOS buildArch gpd root)
    wasmInfo <- expectRight (HC.collectLibraryCCompileInfoFor Wasi Wasm32 gpd root)
    assertEqual "host compiles the C++ validator" [root </> "simdutf/simdutf.cpp"] (HC.cCompileCxxSources hostInfo)
    assertEqual "wasm32 compiles no C++" [] (HC.cCompileCxxSources wasmInfo)
    assertEqual "wasm32 compiles no C shim" [] (HC.cCompileSources wasmInfo)
    hostFiles <- HC.collectLibraryFilesFor buildOS buildArch gpd root
    wasmFiles <- HC.collectLibraryFilesFor Wasi Wasm32 gpd root
    assertBool "host defines SIMDUTF" (all (elem "-DSIMDUTF" . HC.fileInfoCppOptions) hostFiles)
    assertBool "wasm32 does not define SIMDUTF" (not (any (elem "-DSIMDUTF" . HC.fileInfoCppOptions) wasmFiles))
    assertEqual
      "host compiles the C measuring routine and the simdutf shim"
      [root </> "cbits/measure_off.c", root </> "simdutf/hs_simdutf.c"]
      (HC.cCompileSources hostInfo)
    assertBool "host does not define PURE_HASKELL" (all (notElem "-DPURE_HASKELL" . HC.fileInfoCppOptions) hostFiles)
    assertBool "wasm32 defines PURE_HASKELL" (all (elem "-DPURE_HASKELL" . HC.fileInfoCppOptions) wasmFiles)
    assertEqual
      "the overrides name both flags"
      [(mkFlagName "simdutf", False), (mkFlagName "pure-haskell", True)]
      (HC.targetFlagOverrides Wasm32 (mkPackageName "text"))
    assertEqual "another package keeps its flags on wasm32" [] (HC.targetFlagOverrides Wasm32 (mkPackageName "bytestring"))
    assertEqual "text keeps its flags elsewhere" [] (HC.targetFlagOverrides buildArch (mkPackageName "text"))

test_configureBuildInfo :: Assertion
test_configureBuildInfo = do
  gpd <- parseTestCabal configureCabal
  assertEqual "build type" HC.Configure (HC.packageBuildType gpd)
  assertEqual "autogen includes" ["DemoConfig.h"] (HC.collectLibraryAutogenIncludesFor buildOS buildArch gpd)
  hooked <- case parseValue (parseHookedBuildInfo (BSC.pack "cc-options: -DHOOKED\ncpp-options: -DHOOKED_HS\ninclude-dirs: generated\n")) of
    Right parsed -> pure parsed
    Left errs -> assertFailure ("failed to parse test buildinfo: " <> show errs)
  let file = HC.FileInfo "/pkg/src/Demo.hs" "src/Demo.hs" [] ["-DFROM_CABAL"] ["/pkg/include"] Nothing [T.pack "base"] [] Nothing Nothing Nothing CheckLayout Nothing Nothing
  cInfo <- expectRight (HC.collectLibraryCCompileInfo gpd "/pkg")
  (files, cInfo') <- expectRight (HC.applyHookedBuildInfo (cabalVersion gpd) "/build" hooked [HC.prependIncludeDirs ["/build/include"] file] cInfo)
  assertEqual "cpp options" [["-DFROM_CABAL", "-DHOOKED_HS"]] (map HC.fileInfoCppOptions files)
  assertEqual "include dirs" [["/build/generated", "/build/include", "/pkg/include"]] (map HC.fileInfoIncludeDirs files)
  assertEqual "cc options" ["-DHOOKED", "-std=c11"] (HC.cCompileCcOptions cInfo')
  assertEqual "C include dirs" ["/build/generated", "/pkg/include"] (HC.cCompileIncludeDirs cInfo')
  assertEqual "C sources" ["/pkg/cbits/helper.c"] (HC.cCompileSources cInfo')

-- The packages of @pkgconfig-depends@ give their flags as Cabal gives them.
-- An @-I@ directory reaches the CPP pass of the Haskell sources and the C
-- compiles. The link flags become libraries, library directories and
-- linker options. Before the change, aihc ignored the field, so the header
-- of a library such as @libusb-1.0@ was not found.
test_pkgconfigDepends :: Assertion
test_pkgconfigDepends = do
  gpd <- parseTestCabal pkgconfigDependsCabal
  cInfo <- expectRight (HC.collectLibraryCCompileInfo gpd "/pkg")
  assertEqual "pkg-config packages" ["libusb-1.0", "zlib"] (HC.cCompilePkgconfigDepends cInfo)
  let file = HC.FileInfo "/pkg/src/Demo.hs" "src/Demo.hs" [] [] ["/pkg/include"] Nothing [T.pack "base"] [] Nothing Nothing Nothing CheckLayout Nothing Nothing
      (files, cInfo') =
        HC.applyPkgConfigFlags
          ["-I/usr/include/libusb-1.0", "-DUSB"]
          ["-L/usr/lib", "-lusb-1.0", "-pthread"]
          [file]
          cInfo
  assertEqual "Haskell include dirs" [["/pkg/include", "/usr/include/libusb-1.0"]] (map HC.fileInfoIncludeDirs files)
  assertEqual "C include dirs" ["/pkg/include", "/usr/include/libusb-1.0"] (HC.cCompileIncludeDirs cInfo')
  assertEqual "cc options" ["-DUSB"] (HC.cCompileCcOptions cInfo')
  assertEqual "extra libraries" ["usb-1.0"] (HC.cCompileExtraLibraries cInfo')
  assertEqual "extra library dirs" ["/usr/lib"] (HC.cCompileExtraLibDirs cInfo')
  assertEqual "ld options" ["-pthread"] (HC.cCompileLdOptions cInfo')

pkgconfigDependsCabal :: String
pkgconfigDependsCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: demo",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: Demo",
      "  hs-source-dirs: src",
      "  include-dirs: include",
      "  pkgconfig-depends: libusb-1.0 >= 1.0.16, zlib",
      "  default-language: Haskell2010"
    ]

-- GHC defines @<os>_HOST_OS@ and @<arch>_HOST_ARCH@ for each Haskell
-- source that it preprocesses. @http-streams@ selects its certificate store
-- with @#if defined(darwin_HOST_OS)@. Without the macros, the CPP pass took
-- the branch for another system, and name resolution failed.
test_platformCppMacros :: Assertion
test_platformCppMacros =
  withTempDir "aihc-hackage-platform" $ \root -> do
    writeFile (root </> "Demo.hs") "module Demo where\n"
    gpd <- parseTestCabal platformDemoCabal
    selected <- mapM (selectedBranch gpd root) [(OSX, AArch64), (Linux, X86_64), (Wasi, Wasm32)]
    assertEqual "the branch of each platform" [["darwin aarch64"], ["linux x86_64"], ["wasi wasm32"]] selected
  where
    source =
      BSC.pack
        ( unlines
            [ "#if defined(darwin_HOST_OS) && defined(aarch64_HOST_ARCH)",
              "darwin aarch64",
              "#elif defined(linux_HOST_OS) && defined(x86_64_HOST_ARCH)",
              "linux x86_64",
              "#elif defined(wasi_HOST_OS) && defined(wasm32_HOST_ARCH)",
              "wasi wasm32",
              "#else",
              "other",
              "#endif"
            ]
        )
    selectedBranch gpd root (os, arch) = do
      files <- HC.collectLibraryFilesFor os arch gpd root
      case files of
        [file] -> do
          let config =
                Cpp.defaultConfig
                  { Cpp.configInputFile = HC.fileInfoPath file,
                    Cpp.configMacros = Map.mapKeys TE.encodeUtf8 (Map.map TE.encodeUtf8 (cppMacrosFromOptions (HC.fileInfoCppOptions file)))
                  }
          case Cpp.preprocess config source of
            Cpp.Done result ->
              pure [line | line <- lines (BSC.unpack (Cpp.resultOutput result)), not (null line), take 1 line /= "#"]
            Cpp.NeedInclude request _ -> assertFailure ("unexpected include request: " <> show (Cpp.includePath request))
        _ -> assertFailure ("expected one source file, got " <> show (length files))

platformDemoCabal :: String
platformDemoCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: demo",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: Demo",
      "  default-language: Haskell2010"
    ]

-- A module found as @.hsc@ is marked for hsc2hs, one found as @.x@ for
-- alex, and one found as @.y@ for happy; one that also ships as
-- plain Haskell takes the plain file, as under Cabal. Nothing in the cabal
-- file has to name the tool. A module found as @.cpphs@ needs no tool,
-- because the CPP pass of aihc reads it.
test_findsPreprocessorSources :: Assertion
test_findsPreprocessorSources =
  withTempDir "aihc-hackage-preprocessor" $ \root -> do
    let srcDir = root </> "src"
    createDirectoryIfMissing True srcDir
    writeFile
      (root </> "demo.cabal")
      ( unlines
          [ "cabal-version: 3.0",
            "name: demo",
            "version: 0.1.0.0",
            "",
            "library",
            "  exposed-modules: Generated, Grammar, Lexer, Plain, Template",
            "  hs-source-dirs: src",
            "  default-language: Haskell2010"
          ]
      )
    writeFile (srcDir </> "Generated.hsc") "module Generated where\n"
    writeFile (srcDir </> "Grammar.y") "{\nmodule Grammar where\n}\n"
    writeFile (srcDir </> "Lexer.x") "{\nmodule Lexer where\n}\n"
    writeFile (srcDir </> "Plain.hsc") "module Plain where\n"
    writeFile (srcDir </> "Plain.hs") "module Plain where\n"
    writeFile (srcDir </> "Template.cpphs") "module Template where\n"
    gpd <- parseTestCabal =<< readFile (root </> "demo.cabal")
    files <- HC.collectLibraryFiles gpd root
    assertEqual
      "sources and their preprocessors"
      [(srcDir </> "Generated.hsc", Just HC.Hsc2hs), (srcDir </> "Grammar.y", Just HC.Happy), (srcDir </> "Lexer.x", Just HC.Alex), (srcDir </> "Plain.hs", Nothing), (srcDir </> "Template.cpphs", Nothing)]
      (sort [(HC.fileInfoPath file, HC.fileInfoPreprocessor file) | file <- files])

configureCabal :: String
configureCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: demo",
      "version: 0.1.0.0",
      "build-type: Configure",
      "",
      "library",
      "  exposed-modules: Demo",
      "  hs-source-dirs: src",
      "  include-dirs: include",
      "  autogen-includes: DemoConfig.h",
      "  c-sources: cbits/helper.c",
      "  cc-options: -std=c11",
      "  default-language: Haskell2010"
    ]

-- A module selects a source filter with @-F@ and @-pgmF@ in the pragmas
-- above its header, as the main module of an hspec test suite does.
test_readsSourceFilter :: Assertion
test_readsSourceFilter = do
  assertEqual
    "the pragma of hspec-discover"
    (Just (SourceFilter "hspec-discover" []))
    (sourceFilter (T.pack "{-# OPTIONS_GHC -F -pgmF hspec-discover #-}\n"))
  assertEqual
    "options after comments and other pragmas"
    (Just (SourceFilter "tool" ["--a", "--b"]))
    (sourceFilter (T.pack "-- | Main.\n{- a {- nested -} comment -}\n{-# LANGUAGE CPP #-}\n{-# OPTIONS_GHC -F #-}\n{-# OPTIONS_GHC -pgmFtool -optF --a -optF--b #-}\nmodule Main where\n"))
  assertEqual "no -F" Nothing (sourceFilter (T.pack "{-# OPTIONS_GHC -pgmF tool #-}\n"))
  assertEqual "a pragma after the header" Nothing (sourceFilter (T.pack "module Main where\n{-# OPTIONS_GHC -F -pgmF tool #-}\n"))

-- A component selects its own unlit program with @-pgmL@ in its
-- @ghc-options@, as the README test suite of @servant-client@ does.
test_readsLiterateFilter :: Assertion
test_readsLiterateFilter = do
  assertEqual "the option of markdown-unlit" (Just (SourceFilter "markdown-unlit" [])) (literateFilter ["-Wall", "-pgmL", "markdown-unlit"])
  assertEqual "a later program and the -optL values" (Just (SourceFilter "second" ["--a", "--b"])) (literateFilter ["-pgmLfirst", "-optL", "--a", "-pgmL", "second", "-optL--b"])
  assertEqual "no -pgmL" Nothing (literateFilter ["-optL", "--a"])

-- | The code after a space and the code after a tab must keep the same
-- column. The @let@ blocks of @happy-meta@ need this.
test_unlitKeepsColumns :: Assertion
test_unlitKeepsColumns =
  assertEqual
    "a space replaces each bird track"
    (T.pack "        a = 1\n \tb = 2\n", [])
    (unlit CheckLayout (T.pack ">       a = 1\n>\tb = 2\n"))

-- | As in GHC, the start line of a LaTeX block can have indentation, a bird
-- track in the block is program text, and an interpreter line is not a CPP
-- line.
test_unlitReportStyles :: Assertion
test_unlitReportStyles =
  assertEqual
    "each other line is empty"
    (T.unlines (map T.pack ["", "#if A", "  a = 1", "#endif", "", "", "", "  b = 2", "> 3", "", ""]), [])
    ( unlit CheckLayout . T.unlines . map T.pack $
        ["#! /usr/bin/env runhaskell", "#if A", "> a = 1", "#endif", "", "Text.", "  \\begin{code}", "  b = 2", "> 3", "\\end{code}", "```haskell"]
    )

-- | Only the blocks of the class @haskell@ are program text. A block in a
-- list item loses the indentation of its fence. A longer fence can contain
-- a shorter fence.
test_unlitMarkdown :: Assertion
test_unlitMarkdown =
  assertEqual
    "only the haskell blocks stay"
    (T.unlines (map T.pack ["", "", "a = do", "  b", "", "", "", "", "", "", "c = 1", "", "", "", "", "", ""]), [])
    ( unlit CheckLayout . T.unlines . map T.pack $
        ["# Title", "  ```haskell", "  a = do", "    b", "  ```", "````text", "```haskell", "```", "````", "~~~ {.haskell .top}", "c = 1", "~~~", "```haskell ignore", "d", "```", "```console", "```"]
    )

-- | GHC rejects these sources. With @-optL -q@, it reports only the block
-- without an end.
test_unlitProblems :: Assertion
test_unlitProblems = do
  assertEqual "a comment line before a program line" [2] (problems CheckLayout ["Text.", "> a = 1"])
  assertEqual "a comment line after a program line" [1] (problems CheckLayout ["> a = 1", "Text."])
  assertEqual "an end line without a start line" [3] (problems CheckLayout ["> a = 1", "", "\\end{code}"])
  assertEqual "a start line without an end line" [1] (problems CheckLayout ["\\begin{code}", "a = 1"])
  assertEqual "no program" [1] (problems CheckLayout ["Text."])
  assertEqual "-optL -q ignores the layout" [] (problems quiet ["Text.", "> a = 1", "Text.", "\\end{code}"])
  assertEqual "-optL -q does not ignore a missing end line" [1] (problems quiet ["\\begin{code}", "a = 1"])
  where
    quiet = layoutChecksOption ["-Wall", "-optL", "-q"]
    problems checks = map literateProblemLine . snd . unlit checks . T.unlines . map T.pack

test_detectsCustomPreprocessorOptions :: Assertion
test_detectsCustomPreprocessorOptions = do
  hsp <- parseTestCabal customPreprocessorCabal
  inactive <- parseTestCabal inactiveCustomPreprocessorCabal
  pgmFOnly <- parseTestCabal pgmFWithoutFPreprocessorCabal
  assertBool "expected -F with -pgmF to require filtering" (HC.packageUsesCustomPreprocessor hsp)
  assertBool "expected inactive custom preprocessor options to be ignored" (not (HC.packageUsesCustomPreprocessor inactive))
  assertBool "expected -pgmF without -F not to enable preprocessing" (not (HC.packageUsesCustomPreprocessor pgmFOnly))

expectRight :: Either String a -> IO a
expectRight = either assertFailure pure

parseTestCabal :: String -> IO Package
parseTestCabal source =
  case parsePackageDescription (BSC.pack source) of
    Right parsed -> pure parsed
    Left err -> assertFailure ("failed to parse test cabal file: " <> err)

pathsDemoCabal :: String
pathsDemoCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: paths-demo",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: PathsUser",
      "  autogen-modules: Paths_paths_demo",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010"
    ]

pathsUserSource :: String
pathsUserSource =
  unlines
    [ "module PathsUser where",
      "import Paths_paths_demo (version, getDataDir, getDataFileName)",
      "pathsVersion = version",
      "pathsDataDir = getDataDir",
      "pathsDataFileName = getDataFileName"
    ]

implConditionalCabal :: String -> String -> String
implConditionalCabal current next =
  unlines
    [ "cabal-version: 3.0",
      "name: impl-conditional",
      "version: 0.1.0.0",
      "",
      "library",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  if impl(ghc >= " <> next <> ")",
      "    exposed-modules: Future.Branch",
      "  elif impl(ghc >= " <> current <> ")",
      "    exposed-modules: Current.Branch",
      "  else",
      "    exposed-modules: Old.Branch"
    ]

conditionalExposedCabal :: String
conditionalExposedCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: conditional-exposed",
      "version: 0.1.0.0",
      "",
      "flag old-base",
      "  default: False",
      "  manual: True",
      "",
      "library",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  if flag(old-base)",
      "    build-depends: base >= 3.0 && < 3.0.3.1",
      "  else",
      "    exposed-modules: Control.Category.Unicode",
      "    build-depends: base >= 3.0.3.1 && < 5"
    ]

buildToolDependsCabal :: String
buildToolDependsCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: build-tool-demo",
      "version: 0.1.0.0",
      "",
      "flag generated",
      "  default: False",
      "  manual: True",
      "",
      "library",
      "  exposed-modules: BuildToolDemo",
      "  hs-source-dirs: src",
      "  build-tool-depends: genprimopcode:genprimopcode >= 0",
      "  build-tools: alex >= 3",
      "  default-language: Haskell2010",
      "  if flag(generated)",
      "    build-tool-depends: inactive-tool:inactive-tool >= 0"
    ]

haskell98DefaultLanguageCabal :: String
haskell98DefaultLanguageCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: haskell98-language",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: Haskell98Language",
      "  hs-source-dirs: src",
      "  default-language: Haskell98"
    ]

missingDefaultLanguageCabal :: String
missingDefaultLanguageCabal =
  unlines
    [ "cabal-version: 1.10",
      "name: missing-language",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: MissingLanguage",
      "  hs-source-dirs: src"
    ]

haskell2010DefaultLanguageCabal :: String
haskell2010DefaultLanguageCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: haskell2010-language",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: Haskell2010Language",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010"
    ]

inactiveHaskell98DefaultLanguageCabal :: String
inactiveHaskell98DefaultLanguageCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: inactive-haskell98-language",
      "version: 0.1.0.0",
      "",
      "flag legacy",
      "  default: False",
      "  manual: True",
      "",
      "library",
      "  exposed-modules: InactiveHaskell98Language",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  if flag(legacy)",
      "    default-language: Haskell98"
    ]

cSourcesCabal :: String
cSourcesCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: c-sources-demo",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: CSourcesDemo",
      "  hs-source-dirs: src",
      "  c-sources: cbits/helper.c",
      "  include-dirs: cbits",
      "  cc-options: -std=c11",
      "  ghc-options: -Wall -optc=-DEQUALS -optc-DATTACHED -optc -DSEPARATE -optcxx=-DCXX -O2",
      "  x-aihc-lir-sources: lir/helpers.lir, lir/enter.lir, \"lir/with space.lir\"",
      "  default-language: Haskell2010",
      "  cxx-sources: cbits/fast.cpp",
      "  cxx-options: -std=c++17",
      "  if arch(javascript)",
      "    c-sources: cbits/js.c"
    ]

-- The shape of the simdutf branch of text-2.1.4.
textSimdutfCabal :: String
textSimdutfCabal =
  unlines
    [ "cabal-version: 3.0",
      "name: text",
      "version: 2.1.4",
      "",
      "flag simdutf",
      "  default: True",
      "  manual: True",
      "",
      "flag pure-haskell",
      "  default: False",
      "  manual: True",
      "",
      "library",
      "  exposed-modules: Data.Text",
      "  hs-source-dirs: src",
      "  default-language: Haskell2010",
      "  if arch(javascript) || flag(pure-haskell)",
      "    cpp-options: -DPURE_HASKELL",
      "  else",
      "    c-sources: cbits/measure_off.c",
      "  if flag(simdutf) && !(arch(javascript) || flag(pure-haskell))",
      "    exposed-modules: Data.Text.Internal.Validate.Simd",
      "    include-dirs: simdutf",
      "    c-sources: simdutf/hs_simdutf.c",
      "    cxx-sources: simdutf/simdutf.cpp",
      "    cxx-options: -std=c++17",
      "    cpp-options: -DSIMDUTF"
    ]

customPreprocessorCabal :: String
customPreprocessorCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: custom-preprocessor-demo",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: CustomPreprocessorDemo",
      "  ghc-options: -F -pgmFtrhsx -Wall",
      "  build-depends: base",
      "  default-language: Haskell2010"
    ]

inactiveCustomPreprocessorCabal :: String
inactiveCustomPreprocessorCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: inactive-custom-preprocessor-demo",
      "version: 0.1.0.0",
      "",
      "flag generated",
      "  default: False",
      "  manual: True",
      "",
      "library",
      "  exposed-modules: InactiveCustomPreprocessorDemo",
      "  build-depends: base",
      "  default-language: Haskell2010",
      "  if flag(generated)",
      "    ghc-options: -F -pgmFtrhsx"
    ]

pgmFWithoutFPreprocessorCabal :: String
pgmFWithoutFPreprocessorCabal =
  unlines
    [ "cabal-version: 2.4",
      "name: pgmf-without-f-demo",
      "version: 0.1.0.0",
      "",
      "library",
      "  exposed-modules: PgmFWithoutFDemo",
      "  ghc-options: -pgmFtrhsx -Wall",
      "  build-depends: base",
      "  default-language: Haskell2010"
    ]

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir prefix action = do
  tempRoot <- getTemporaryDirectory
  (tempFile, tempHandle) <- openTempFile tempRoot (prefix ++ "-XXXXXX")
  hClose tempHandle
  removeFile tempFile
  createDirectory tempFile
  bracket
    (pure tempFile)
    removeDirectoryRecursive
    action
