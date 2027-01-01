module Aihc.Cli.Options
  ( Command (..),
    BuildOptions (..),
    CacheAction (..),
    CacheCollectOptions (..),
    CacheOptions (..),
    CoverageAction (..),
    CoverageOptions (..),
    FlattenOptions (..),
    FuzzOptions (..),
    InstallOptions (..),
    LinkExeOptions (..),
    PlanCommandOptions (..),
    PlanOptions (..),
    ReplEngine (..),
    ReplOptions (..),
    RunOptions (..),
    NativeSplicePackage,
    SpliceOptions (..),
    ThSandboxing (..),
    TestOptions (..),
    UpgradeOptions (..),
    defaultBuildOptions,
    defaultInstallOptions,
    defaultPlanOptions,
    parseCommandIO,
    parseCommandPure,
    fuzzOptionsParser,
  )
where

import Aihc.Cli.BuildCache (parseSize)
import Aihc.Cli.BuiltinTool (Hsc2hsSource, parseHsc2hsSource)
import Aihc.Cli.OptimizationPlan (ObjectModel (..), parseObjectModel, renderObjectModel)
import Aihc.Cli.Warning (WarningOptions (..), parseWarningSetting)
import Aihc.Hackage.Package (PackageName, Version, parsePackageIdentifier, parseVersionString)
import Aihc.Native (NativeTarget, OptimizationLevel (..), defaultOptimizationLevel, hostNativeTarget, parseNativeTarget, parseOptimizationLevel, renderNativeTarget, renderOptimizationLevel)
import Aihc.PackagePlan (CoreLibsMode (..), parseCoreLibsMode, renderCoreLibsMode)
import Aihc.PackagePlan.Project (ProjectSelection (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)
import Options.Applicative qualified as OA

data Command
  = CmdBuild !SpliceOptions !WarningOptions !(Maybe Hsc2hsSource) !BuildOptions
  | CmdCache !CacheOptions
  | CmdCoverage !CoverageOptions
  | CmdFlatten !SpliceOptions !WarningOptions !(Maybe Hsc2hsSource) !FlattenOptions
  | CmdFuzz !SpliceOptions !WarningOptions !(Maybe Hsc2hsSource) !FuzzOptions
  | CmdInstall !SpliceOptions !WarningOptions !(Maybe Hsc2hsSource) !InstallOptions
  | CmdLinkExe !LinkExeOptions
  | CmdPlan !PlanCommandOptions
  | CmdRepl !ReplOptions
  | CmdRun !SpliceOptions !WarningOptions !(Maybe Hsc2hsSource) !RunOptions
  | CmdTest !SpliceOptions !WarningOptions !(Maybe Hsc2hsSource) !TestOptions
  | CmdUpgrade !UpgradeOptions
  | CmdVersion
  deriving (Eq, Show)

-- | Install a release of aihc, and make the link @aihc@ select it.
data UpgradeOptions = UpgradeOptions
  { -- | Only tell the user if a newer release is available.
    upgradeCheckOnly :: !Bool,
    -- | The release to install. The default is the latest release.
    upgradeToVersion :: !(Maybe Version)
  }
  deriving (Eq, Show)

-- | A report of the @.tix@ file of a program that @--coverage@ built.
data CoverageOptions = CoverageOptions
  { coverageTixFile :: !FilePath,
    -- | The directories of the @.mix@ files. Without one, the command
    -- finds each directory @hpc@ below the current directory.
    coverageMixDirectories :: ![FilePath],
    -- | Report only the modules whose names start with one of these.
    coverageModules :: ![String],
    -- | The directory that the source paths of the @.mix@ files are
    -- relative to: the root of the package.
    coverageSourceDirectory :: !(Maybe FilePath),
    coverageAction :: !CoverageAction
  }
  deriving (Eq, Show)

data CoverageAction
  = -- | Print the summary, and with 'True' one line for each module.
    CoverageReport !Bool
  | -- | Write the LCOV file.
    CoverageLcov !FilePath
  deriving (Eq, Show)

-- | Where the Template Haskell splices of a build run.
data SpliceOptions = SpliceOptions
  { spliceSandboxing :: !ThSandboxing,
    -- | The packages whose splices run with no sandbox, whatever
    -- 'spliceSandboxing' is.
    spliceNativePackages :: ![NativeSplicePackage]
  }
  deriving (Eq, Show)

-- | The sandbox of a package that the user does not name with
-- @--unsafe-disable-th-sandbox@ (@--th-sandboxing@).
data ThSandboxing
  = -- | The splices of each package run in the WebAssembly sandbox.
    ThSandboxingOnByDefault
  | -- | The splices of each package run as native code with no sandbox,
    -- if the host can run the code of the target. For a different target,
    -- the splices run in the WebAssembly sandbox.
    ThSandboxingOffByDefault
  deriving (Eq, Show)

-- | A package whose Template Haskell splices run as native code with no
-- sandbox (@--unsafe-disable-th-sandbox=PACKAGE@). A package without a
-- version names each version.
type NativeSplicePackage = (PackageName, Maybe Version)

-- | Build one executable, and then run it with the arguments.
data RunOptions = RunOptions
  { -- | The build of the executable. The default optimization level is 1.
    runBuildOptions :: !BuildOptions,
    -- | The arguments of the executable. Put them after @--@.
    runArguments :: ![String]
  }
  deriving (Eq, Show)

-- | Build one executable with edge counters, and then fuzz it.
data FuzzOptions = FuzzOptions
  { fuzzBuildOptions :: !BuildOptions,
    -- | The directory of the corpus and of the failures. The default is
    -- @.aihc-fuzz/NAME@ in the working directory.
    fuzzDirectory :: !(Maybe FilePath),
    fuzzSeedInputs :: ![FilePath],
    fuzzDictionaries :: ![FilePath],
    fuzzRandomSeed :: !(Maybe Word64),
    fuzzJobs :: !(Maybe Int),
    fuzzRuns :: !(Maybe Int),
    fuzzMaxTime :: !(Maybe Int),
    fuzzTimeout :: !Int,
    fuzzMemory :: !Int,
    fuzzMaxLength :: !Int,
    fuzzCull :: !Bool
  }
  deriving (Eq, Show)

-- | Build an executable, or every executable of a Cabal package.
--
-- What is built follows from the input: a Haskell source file is the main
-- module of one executable, and a directory is a local Cabal package. A
-- target of the project, such as @exe:NAME@, @PKG:exe:NAME@ or @PKG@,
-- names a package of @cabal.project@. Anything else is the name of a
-- Hackage package with an optional version, as @install@ takes it.
data BuildOptions = BuildOptions
  { buildInput :: !String,
    -- | Where the imports of a main module are found. A Cabal package
    -- names its own source directories.
    buildSourceDirectories :: ![FilePath],
    -- | The installed packages a main module is built against. A Cabal
    -- package names its own in @build-depends@.
    buildPackageConstraints :: ![String],
    buildTarget :: !NativeTarget,
    buildStoreRoot :: !(Maybe FilePath),
    buildBuildRoot :: !(Maybe FilePath),
    buildWorkspace :: !(Maybe FilePath),
    -- | Retain the intermediate output of each phase beside the object of
    -- the module it belongs to. Only the modules of the executable keep
    -- them: an installed dependency is built as @install@ builds it.
    buildKeepCore :: !Bool,
    -- | Write the optimization remarks of each unit beside its artifacts.
    buildRemarks :: !Bool,
    buildKeepGrin :: !Bool,
    buildKeepLir :: !Bool,
    buildKeepNative :: !Bool,
    buildLint :: !Bool,
    buildCheckPrimBounds :: !Bool,
    -- | Count the heap objects the program allocates, by info table, and
    -- write the counts to the runtime statistics. The flag implies a
    -- whole-program build.
    buildProfileAllocations :: !Bool,
    -- | Count the entries of each function, in one counter row for each
    -- capability, and write the counts to the AIHC_TICKY file.
    buildTicky :: !Bool,
    -- | Put tick boxes in the modules of the named packages, and write the
    -- counts to a @.tix@ file when the program stops. See "Program
    -- coverage" in the user guide.
    buildCoverage :: !Bool,
    -- | Give each function of each unit a late cost centre, and write the
    -- cost-centre profile of time and allocation when the program exits.
    buildProfile :: !Bool,
    -- | Give each private function of each unit a named symbol in the
    -- object, for a profiler such as @perf@.
    buildDebugSymbols :: !Bool,
    -- | Give each unit a table of the source of each of its info tables.
    buildInfoTableMap :: !Bool,
    buildLto :: !Bool,
    buildOptimization :: !OptimizationLevel,
    -- | The level of the packages that are not local. Without a level, they
    -- have the level of 'Aihc.Cli.Install.defaultDependencyLevel'.
    buildDependencyOptimization :: !(Maybe OptimizationLevel),
    -- | How a program at @-O2@ or @-Os@ evaluates and applies.
    buildObjectModel :: !ObjectModel,
    buildNoLink :: !Bool,
    -- | Install the store packages below the executables, and build no
    -- local package and no executable.
    buildOnlyDependencies :: !Bool,
    -- | Link an ELF executable at a fixed address, without ASLR.
    buildNoPie :: !Bool,
    -- | Link each executable as an image for an engine. For
    -- @wasm32-wasip3@, the image is a core module for the WebAssembly
    -- engine, not a component. For a native target, the image is an
    -- executable with each member of each archive, and it exports each
    -- symbol. See "Aihc.Wasm.Engine".
    buildEngineImage :: !Bool,
    buildVerbose :: !Bool,
    buildPrintTimings :: !Bool,
    -- | Write the stage report of the compile to this file. See
    -- "Aihc.Cli.StageReport".
    buildTimingReport :: !(Maybe FilePath),
    -- | The executable of a main module, or the directory the executables
    -- of a package go under; a link bundle takes the place of an executable
    -- with @--no-link@.
    buildOutput :: !(Maybe FilePath),
    -- | The executables of a package to plan and build. An empty list
    -- selects every buildable executable.
    buildExecutables :: ![String],
    buildPlanOptions :: !PlanOptions
  }
  deriving (Eq, Show)

-- | The options of @aihc build@ for a target and an input, with no other
-- option.
defaultBuildOptions :: NativeTarget -> String -> BuildOptions
defaultBuildOptions target input =
  BuildOptions
    { buildInput = input,
      buildSourceDirectories = [],
      buildPackageConstraints = [],
      buildTarget = target,
      buildStoreRoot = Nothing,
      buildBuildRoot = Nothing,
      buildWorkspace = Nothing,
      buildKeepCore = False,
      buildRemarks = False,
      buildKeepGrin = False,
      buildKeepLir = False,
      buildKeepNative = False,
      buildLint = False,
      buildCheckPrimBounds = False,
      buildProfileAllocations = False,
      buildTicky = False,
      buildCoverage = False,
      buildProfile = False,
      buildDebugSymbols = False,
      buildInfoTableMap = False,
      buildLto = False,
      buildOptimization = O0,
      buildDependencyOptimization = Nothing,
      buildObjectModel = EnumeratedObjects,
      buildNoLink = False,
      buildOnlyDependencies = False,
      buildNoPie = False,
      buildEngineImage = False,
      buildVerbose = False,
      buildPrintTimings = False,
      buildTimingReport = Nothing,
      buildOutput = Nothing,
      buildExecutables = [],
      buildPlanOptions = defaultPlanOptions
    }

-- | Build the test suites of a Cabal package, and run each of them.
--
-- The input is a local Cabal package directory, or a target of the
-- project, such as @test:NAME@, @PKG:test:NAME@ or @PKG@. The input @all@
-- names every package of the project.
data TestOptions = TestOptions
  { -- | The build of the test suites. The default optimization level is 1.
    -- The field 'buildExecutables' names the test suites to build and run.
    -- An empty list selects every buildable test suite.
    testBuildOptions :: !BuildOptions,
    -- | The arguments that each test suite receives.
    testArguments :: ![String]
  }
  deriving (Eq, Show)

-- | Read Haskell inputs and evaluate each of them in one engine.
data ReplOptions = ReplOptions
  { -- | The engine that runs the code of the inputs.
    replEngine :: !ReplEngine,
    -- | The packages that an input can import, as constraints. The package
    -- @base@ is always available.
    replPackageConstraints :: ![String],
    replStoreRoot :: !(Maybe FilePath),
    -- | The directory of the session. The default is a temporary directory
    -- that the command removes at its end.
    replBuildRoot :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | The engine of a repl session. See "Aihc.Cli.Repl".
data ReplEngine
  = -- | A native program that loads the code of each input. It has no
    -- sandbox.
    ReplEngineNative
  | -- | A WebAssembly instance in Node.js, with a sandbox.
    ReplEngineWasm
  deriving (Eq, Show)

-- | The native engine on a host that aihc supports, and the WebAssembly
-- engine on a different host.
defaultReplEngine :: ReplEngine
defaultReplEngine = maybe ReplEngineWasm (const ReplEngineNative) hostNativeTarget

-- | Solve the dependency plan of a package as @build@ does, and print it
-- without a build. The plan is always solved again, without a lock.
data PlanCommandOptions = PlanCommandOptions
  { planCommandInput :: !String,
    planCommandTarget :: !NativeTarget,
    planCommandWorkspace :: !(Maybe FilePath),
    -- | The executables of the package whose dependencies the plan takes.
    -- An empty list takes every executable.
    planCommandExecutables :: ![String],
    planCommandVerbose :: !Bool,
    -- | The plan reads the lock only with 'planLocked'. It writes the lock
    -- only with 'planUpdate' or 'planUpdatePackages'.
    planCommandPlanOptions :: !PlanOptions
  }
  deriving (Eq, Show)

-- | How the dependency plan is solved and kept, see
-- @docs/dependency-resolution.md@.
data PlanOptions = PlanOptions
  { -- | @NAME RANGE@, @NAME +flag@ or @NAME -flag@ restrictions on the
    -- plan.
    planConstraints :: ![String],
    -- | Fail instead of rewriting a stale or absent @aihc.lock@.
    planLocked :: !Bool,
    -- | Ignore the lock for every package and rewrite it.
    planUpdate :: !Bool,
    -- | Ignore the lock for these packages and their dependents.
    planUpdatePackages :: ![String],
    -- | Where the project of the input is found. The packages and the
    -- constraints of the project apply when the input is one of its
    -- packages.
    planProject :: !ProjectSelection,
    -- | Read and write @aihc.lock@. A caller whose constraints pin each
    -- version, such as the Template Haskell build, sets 'False', so it
    -- does not change a lock file of the user.
    planUseLock :: !Bool,
    -- | Do not use the network. Hackage answers come from the cache, at
    -- any age, and releases come from the download cache.
    planOffline :: !Bool,
    -- | Hackage releases at a version and a revision that the plan takes
    -- with no version list. The Template Haskell build sets them.
    planPins :: !(Map PackageName (Version, Int)),
    -- | Local packages by name, with the directory of each. The plan takes
    -- each of them from its directory and not from Hackage. The Template
    -- Haskell build gives the local packages of the plan of the module.
    planLocalPackages :: !(Map PackageName FilePath),
    -- | Obey or ignore the version ranges of the dependencies on the core
    -- libraries.
    planCoreLibs :: !CoreLibsMode,
    -- | Accept a plan with a package that has known defects.
    planAllowKnownBad :: !Bool,
    -- | Keep a plan with a known incompatibility. Without it, the plan
    -- gets the constraints that correct the incompatibilities.
    planKeepIncompatible :: !Bool,
    -- | Apply the patches of aihc to the Hackage releases that have them.
    planPackagePatches :: !Bool
  }
  deriving (Eq, Show)

-- | Take the lock as it is, or solve and write it. A library caller gets
-- no project: only the command line looks for @cabal.project@.
defaultPlanOptions :: PlanOptions
defaultPlanOptions = PlanOptions [] False False [] ProjectIgnored True False Map.empty Map.empty CoreLibsFlexible False False True

-- | Show or collect the shared build cache.
data CacheOptions = CacheOptions
  { cacheStoreRoot :: !(Maybe FilePath),
    -- | The cache directory, instead of the directory of the store.
    cacheDirectory :: !(Maybe FilePath),
    cacheAction :: !CacheAction
  }
  deriving (Eq, Show)

data CacheAction
  = CacheShowStatistics
  | CacheCollect !CacheCollectOptions
  | -- | Serve the cache directory on the standard streams, for a remote
    -- build through @ssh@.
    CacheServe
  deriving (Eq, Show)

data CacheCollectOptions = CacheCollectOptions
  { -- | The size limit in bytes, instead of the configured limit.
    cacheCollectMaxSize :: !(Maybe Integer),
    cacheCollectKeepCompilers :: !(Maybe Int),
    cacheCollectDryRun :: !Bool
  }
  deriving (Eq, Show)

-- | Link an executable from a bundle that @build --no-link@ wrote.
data LinkExeOptions = LinkExeOptions
  { linkExeBundle :: !FilePath,
    linkExeOutputFile :: !FilePath
  }
  deriving (Eq, Show)

-- | Write a package as plain Haskell after its preprocessors and its
-- splices. See "Aihc.Cli.Flatten".
data FlattenOptions = FlattenOptions
  { -- | The directory of the flat package. It must be empty or absent.
    flattenOutput :: !FilePath,
    -- | Write a name of a splice that no module exports.
    flattenAllowHidden :: !Bool,
    -- | The install that builds the package. The command sets the options
    -- that it needs, such as @--reinstall@.
    flattenInstall :: !InstallOptions
  }
  deriving (Eq, Show)

data InstallOptions = InstallOptions
  { installPackageTarget :: !String,
    installStoreRoot :: !(Maybe FilePath),
    installBuildRoot :: !(Maybe FilePath),
    installImmutable :: !Bool,
    installKeepCore :: !Bool,
    -- | Write the optimization remarks of each unit beside its artifacts.
    installRemarks :: !Bool,
    installKeepGrin :: !Bool,
    installKeepNative :: !Bool,
    installLint :: !Bool,
    installCheckPrimBounds :: !Bool,
    installLto :: !Bool,
    installOptimization :: !OptimizationLevel,
    -- | The level of the packages that are not local. Without a level, they
    -- have the level of 'Aihc.Cli.Install.defaultDependencyLevel'. The
    -- package that the user names always has the level of
    -- 'installOptimization'.
    installDependencyOptimization :: !(Maybe OptimizationLevel),
    installReinstall :: !Bool,
    installNoCode :: !Bool,
    -- | Compile the modules of the package for a shared module of the
    -- WebAssembly engine. The dependencies of the package keep the static
    -- code model. See "Aihc.Wasm.Engine".
    installPositionIndependent :: !Bool,
    installVerbose :: !Bool,
    installPrintTimings :: !Bool,
    -- | Write the stage report of the compile to this file. See
    -- "Aihc.Cli.StageReport".
    installTimingReport :: !(Maybe FilePath),
    installTarget :: !NativeTarget,
    installWorkspace :: !(Maybe FilePath),
    installPlanOptions :: !PlanOptions
  }
  deriving (Eq, Show)

-- | The options of @aihc install@ for a target and an input, with no other
-- option.
defaultInstallOptions :: NativeTarget -> String -> InstallOptions
defaultInstallOptions target input =
  InstallOptions
    { installPackageTarget = input,
      installStoreRoot = Nothing,
      installBuildRoot = Nothing,
      installImmutable = False,
      installKeepCore = False,
      installRemarks = False,
      installKeepGrin = False,
      installKeepNative = False,
      installLint = False,
      installCheckPrimBounds = False,
      installLto = False,
      installOptimization = O0,
      installDependencyOptimization = Nothing,
      installReinstall = False,
      installNoCode = False,
      installPositionIndependent = False,
      installVerbose = False,
      installPrintTimings = False,
      installTimingReport = Nothing,
      installTarget = target,
      installWorkspace = Nothing,
      installPlanOptions = defaultPlanOptions
    }

parseCommandIO :: IO Command
parseCommandIO = OA.execParser parserInfo

parseCommandPure :: [String] -> Either String Command
parseCommandPure args =
  case OA.execParserPure OA.defaultPrefs parserInfo args of
    OA.Success command -> Right command
    OA.Failure failure ->
      let (message, _) = OA.renderFailure failure "aihc"
       in Left message
    OA.CompletionInvoked _ -> Left "completion invoked"

parserInfo :: OA.ParserInfo Command
parserInfo =
  OA.info
    ((commandParser OA.<|> versionCommand) OA.<**> OA.helper)
    ( OA.fullDesc
        <> OA.header "aihc - command-line interface for the aihc compiler"
    )

-- | The @--version@ option prints the version and the compiler identity.
versionCommand :: OA.Parser Command
versionCommand =
  OA.flag'
    CmdVersion
    ( OA.long "version"
        <> OA.help "Print the version and the compiler identity of aihc, and exit"
    )

commandParser :: OA.Parser Command
commandParser =
  OA.subparser
    ( OA.command
        "build"
        ( OA.info
            (CmdBuild <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> buildOptionsParser defaultOptimizationLevel OA.<**> OA.helper)
            (OA.progDesc "Build one Haskell executable from a main module, or every executable of a Cabal package from a local directory or Hackage")
        )
        <> OA.command
          "cache"
          ( OA.info
              (CmdCache <$> cacheOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Show or collect the shared build cache")
          )
        <> OA.command
          "coverage"
          ( OA.info
              (CmdCoverage <$> coverageOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Report the program coverage of a .tix file that a program built with --coverage wrote")
          )
        <> OA.command
          "flatten"
          ( OA.info
              (CmdFlatten <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> flattenOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Write the library of a Cabal package as plain Haskell, after its preprocessors and its Template Haskell splices. The result is correct only for the target, the dependency versions, and the flags of the build")
          )
        <> OA.command
          "fuzz"
          ( OA.info
              (CmdFuzz <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> fuzzOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Build one Haskell executable that reads its standard input, and find inputs that make it fail. The coverage of each input guides the search")
          )
        <> OA.command
          "install"
          ( OA.info
              (CmdInstall <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> installOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Build and install one Cabal library from a local directory or Hackage")
          )
        <> OA.command
          "link-exe"
          ( OA.info
              (CmdLinkExe <$> linkExeOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Link one Haskell executable from a bundle written by build --no-link")
          )
        <> OA.command
          "plan"
          ( OA.info
              (CmdPlan <$> planCommandOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Solve the dependency plan of a Cabal package, and print one line for each package in dependency order")
          )
        <> OA.command
          "repl"
          ( OA.info
              (CmdRepl <$> replOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Read Haskell declarations, statements, and expressions, and evaluate each of them in one WebAssembly instance")
          )
        <> OA.command
          "run"
          ( OA.info
              (CmdRun <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> runOptionsParser OA.<**> OA.helper)
              ( OA.progDesc "Build one Haskell executable at optimization level 1 by default, and then run it. Put the arguments of the executable after --. The exit code of aihc is the exit code of the executable"
              )
          )
        <> OA.command
          "test"
          ( OA.info
              (CmdTest <$> spliceOptionsParser <*> warningOptionsParser <*> hsc2hsOption <*> testOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Build the test suites of a Cabal package, or of every package of the project with all, at optimization level 1 by default, and run each of them")
          )
        <> OA.command
          "upgrade"
          ( OA.info
              (CmdUpgrade <$> upgradeOptionsParser OA.<**> OA.helper)
              (OA.progDesc "Install the latest release of aihc as aihc-VERSION beside this executable, and make the link aihc select it. The older versions stay")
          )
    )

upgradeOptionsParser :: OA.Parser UpgradeOptions
upgradeOptionsParser =
  UpgradeOptions
    <$> OA.switch
      ( OA.long "check"
          <> OA.help "Only tell if a newer release is available, and change nothing"
      )
    <*> OA.optional
      ( OA.option
          (OA.eitherReader (\text -> maybe (Left ("incorrect version: " <> text)) Right (parseVersionString text)))
          ( OA.long "version"
              <> OA.metavar "VERSION"
              <> OA.help "Install or select the release VERSION. It can be older than this aihc"
          )
      )

coverageOptionsParser :: OA.Parser CoverageOptions
coverageOptionsParser =
  OA.subparser
    ( OA.command
        "report"
        ( OA.info
            (options (CoverageReport <$> OA.switch (OA.long "per-module" <> OA.help "Also give one line for each module")) OA.<**> OA.helper)
            (OA.progDesc "Print the parts of the program that the run covered, in the form of hpc report")
        )
        <> OA.command
          "lcov"
          ( OA.info
              (options (CoverageLcov <$> OA.strOption (OA.long "output" <> OA.short 'o' <> OA.metavar "FILE" <> OA.help "Write the LCOV file to FILE")) OA.<**> OA.helper)
              (OA.progDesc "Write the coverage in the LCOV format, for genhtml and editors")
          )
    )
  where
    options action =
      (\directories modules source tix act -> CoverageOptions tix directories modules source act)
        <$> OA.many (OA.strOption (OA.long "hpcdir" <> OA.metavar "DIR" <> OA.help "Read the .mix files in DIR. Give the option again to add a directory. The default is each directory hpc below the current directory"))
        <*> OA.many (OA.strOption (OA.long "module" <> OA.metavar "PREFIX" <> OA.help "Report only the modules whose names start with PREFIX. Give the option again to add a prefix"))
        <*> OA.optional (OA.strOption (OA.long "srcdir" <> OA.metavar "DIR" <> OA.help "The root of the package of the sources. The default is the current directory"))
        <*> OA.strArgument (OA.metavar "TIX" <> OA.help "The .tix file")
        <*> action

cacheOptionsParser :: OA.Parser CacheOptions
cacheOptionsParser =
  OA.subparser
    ( OA.command
        "stats"
        ( OA.info
            (CacheOptions <$> cacheStoreOption <*> cacheDirectoryOption <*> pure CacheShowStatistics OA.<**> OA.helper)
            (OA.progDesc "Show the size, the build roots, and the hits and misses of the cache")
        )
        <> OA.command
          "gc"
          ( OA.info
              (CacheOptions <$> cacheStoreOption <*> cacheDirectoryOption <*> (CacheCollect <$> cacheCollectOptionsParser) OA.<**> OA.helper)
              (OA.progDesc "Remove the cache entries that no build root uses, the least recently used first, until the cache is at its size limit")
          )
        <> OA.command
          "serve"
          ( OA.info
              ( CacheOptions
                  <$> cacheStoreOption
                  <*> cacheDirectoryOption
                  <*> ( CacheServe
                          <$ OA.switch
                            ( OA.long "stdio"
                                <> OA.help "Read the requests from the standard input, and write the answers to the standard output. This is the only mode"
                            )
                      )
                  OA.<**> OA.helper
              )
              (OA.progDesc "Serve the cache to a remote build. A build with the cache URL ssh://HOST/PATH starts this command on HOST through ssh")
          )
    )
  where
    cacheDirectoryOption =
      OA.optional
        ( OA.strOption
            ( OA.long "dir"
                <> OA.metavar "DIR"
                <> OA.help "Use the cache in DIR"
            )
        )
    cacheStoreOption = storeRootOption "The store whose cache to use. The cache is the cas directory of the store, unless the configuration names a different directory"

cacheCollectOptionsParser :: OA.Parser CacheCollectOptions
cacheCollectOptionsParser =
  CacheCollectOptions
    <$> OA.optional
      ( OA.option
          (OA.eitherReader parseSize)
          ( OA.long "max-size"
              <> OA.metavar "SIZE"
              <> OA.help "Use this size limit, such as 5GiB, instead of the configured limit"
          )
      )
    <*> OA.optional
      ( OA.option
          OA.auto
          ( OA.long "keep-compilers"
              <> OA.metavar "N"
              <> OA.help "Also remove the entries of all compilers except the N most recently used"
          )
      )
    <*> OA.switch
      ( OA.long "dry-run"
          <> OA.help "Show what the collection removes, and remove nothing"
      )

replOptionsParser :: OA.Parser ReplOptions
replOptionsParser =
  ReplOptions
    <$> OA.option
      (OA.eitherReader parseEngine)
      ( OA.long "engine"
          <> OA.metavar "native|wasm"
          <> OA.value defaultReplEngine
          <> OA.showDefaultWith renderEngine
          <> OA.help "Select the engine that runs the inputs. The native engine loads native code into a native program, and it can use the native code of the packages. It has no sandbox: the code has all the access of the user. The wasm engine runs WebAssembly code in Node.js, with a sandbox. The default is native on a host that aihc supports"
      )
    <*> OA.many
      ( OA.strOption
          ( OA.long "package"
              <> OA.short 'p'
              <> OA.metavar "CONSTRAINT"
              <> OA.help "Add a package that an input can import"
          )
      )
    <*> storeRootOption "Override the aihc store root"
    <*> buildRootOption "Keep the files of the session under DIR. The default is a temporary directory"

testOptionsParser :: OA.Parser TestOptions
testOptionsParser =
  TestOptions
    <$> testBuildOptionsParser
    <*> OA.many
      ( OA.strOption
          ( OA.long "test-option"
              <> OA.metavar "ARG"
              <> OA.help "Give ARG to each test suite. Give the option again to add an argument"
          )
      )

-- | The build of the test suites. The order is the order of the fields of
-- 'BuildOptions'. A field without an option of the command has the value of
-- 'defaultBuildOptions'.
testBuildOptionsParser :: OA.Parser BuildOptions
testBuildOptionsParser =
  BuildOptions
    <$> OA.strArgument
      ( OA.metavar "INPUT"
          <> OA.help "Local Cabal package directory, project target (test:NAME, PKG:test:NAME or PKG), or all for every package of the project"
      )
    <*> pure [] -- buildSourceDirectories
    <*> pure [] -- buildPackageConstraints
    <*> nativeTargetOption
    <*> storeRootOption "Override the aihc store root"
    <*> buildRootOption "Write the module artifacts under DIR instead of .aihc-target"
    <*> workspaceOption
    <*> keepCoreOption
    <*> remarksOption
    <*> keepGrinOption
    <*> keepLirOption
    <*> keepNativeOption
    <*> lintOption
    <*> checkPrimBoundsOption
    <*> pure False -- buildProfileAllocations
    <*> pure False -- buildTicky
    <*> coverageOption "Count the evaluations of each part of the local packages, write a .tix file for each test suite, and report the coverage. The local packages get no System FC passes. POSIX targets only"
    <*> pure False -- buildProfile
    <*> pure False -- buildDebugSymbols
    <*> pure False -- buildInfoTableMap
    <*> ltoOption
    -- A test suite runs its code, as run does, so the default level is 1.
    <*> optimizationOptionWith O1
    <*> dependencyOptimizationOption
    <*> objectModelOption
    <*> pure False -- buildNoLink
    <*> pure False -- buildOnlyDependencies
    <*> pure False -- buildNoPie
    <*> pure False -- buildEngineImage
    <*> OA.switch
      ( OA.long "verbose"
          <> OA.short 'v'
          <> OA.help "Print each build step"
      )
    <*> pure False -- buildPrintTimings
    <*> pure Nothing -- buildTimingReport
    <*> pure Nothing -- buildOutput
    <*> OA.many
      ( OA.strOption
          ( OA.long "test-suite"
              <> OA.metavar "NAME"
              <> OA.help "Build and run only the test suite NAME of a package. Give the option again to add a test suite"
          )
      )
    <*> planOptionsParser


runOptionsParser :: OA.Parser RunOptions
runOptionsParser =
  RunOptions
    <$> buildOptionsParser O1
    <*> OA.many
      ( OA.strArgument
          ( OA.metavar "-- ARGS..."
              <> OA.help "The arguments of the executable"
          )
      )

fuzzOptionsParser :: OA.Parser FuzzOptions
fuzzOptionsParser =
  FuzzOptions
    <$> buildOptionsParser O1
    <*> OA.optional (OA.strOption (OA.long "directory" <> OA.metavar "DIR" <> OA.help "Keep the corpus in DIR/corpus and the failures in DIR/failures. The default is .aihc-fuzz/NAME"))
    <*> OA.many (OA.strOption (OA.long "seeds" <> OA.metavar "PATH" <> OA.help "Use the file PATH, or each file below the directory PATH, as a first input. Give the option again to add a path"))
    <*> OA.many (OA.strOption (OA.long "dictionary" <> OA.metavar "FILE" <> OA.help "Put the tokens of FILE into the inputs. The file has the format of an AFL dictionary. Give the option again to add a file"))
    <*> OA.optional (OA.option OA.auto (OA.long "random-seed" <> OA.metavar "N" <> OA.help "Start the random numbers with N. The same number, first inputs, and executable give the same run. The default is a new number for each run"))
    <*> OA.optional (positive "jobs" "N" "Run N programs at the same time. The number does not change the result. The default is the number of capabilities of aihc")
    <*> OA.optional (positive "runs" "N" "Stop after N mutated inputs")
    <*> OA.optional (positive "max-time" "SECONDS" "Stop after SECONDS")
    <*> (positive "timeout" "MS" "The limit of the CPU time of one run. A run that uses more is a failure. The default is 2000" OA.<|> pure 2000)
    <*> (positive "memory" "MIB" "The limit of the heap of one run. The default is 1024" OA.<|> pure 1024)
    <*> (positive "max-length" "BYTES" "The largest length of an input. The default is 4096" OA.<|> pure 4096)
    <*> OA.switch (OA.long "cull" <> OA.help "Do not fuzz. Remove each file of the corpus that the coverage of the corpus does not need")
  where
    positive name metavar help = OA.option (OA.eitherReader (parsePositive name)) (OA.long name <> OA.metavar metavar <> OA.help help)
    parsePositive name text =
      case reads text of
        [(number, "")] | number > (0 :: Int) -> Right number
        _ -> Left ("--" <> name <> " needs a positive number")

-- | The options of a build. The parameter is the default optimization
-- level.
buildOptionsParser :: OptimizationLevel -> OA.Parser BuildOptions
buildOptionsParser defaultLevel =
  BuildOptions
    <$> OA.strArgument
      ( OA.metavar "INPUT"
          <> OA.help "Main Haskell module, local Cabal package directory, project target (exe:NAME, PKG:exe:NAME or PKG), or a Hackage package name with an optional version (NAME[-VERSION])"
      )
    <*> sourceDirectoryOptions
    <*> OA.many
      ( OA.strOption
          ( OA.long "package"
              <> OA.short 'p'
              <> OA.metavar "CONSTRAINT"
              <> OA.help "Add an installed package constraint for a main module"
          )
      )
    <*> nativeTargetOption
    <*> storeRootOption "Override the aihc store root"
    <*> buildRootOption "Write the module artifacts under DIR instead of .aihc-target"
    <*> workspaceOption
    <*> keepCoreOption
    <*> remarksOption
    <*> keepGrinOption
    <*> keepLirOption
    <*> keepNativeOption
    <*> lintOption
    <*> checkPrimBoundsOption
    <*> OA.switch
      ( OA.long "profile-allocations"
          <> OA.help "Count the heap objects that the program allocates, by info table, and write the counts to the AIHC_RTS_STATS file"
      )
    <*> OA.switch
      ( OA.long "ticky"
          <> OA.help "Count the entries of each function, also in the dependencies, and write the counts to the AIHC_TICKY file (default PROGRAM.ticky.json). POSIX targets only"
      )
    <*> coverageOption "Count the evaluations of each part of the local packages, and write the counts to the HPCTIXFILE file (default PROGRAM.tix) and the boxes to .mix files. The local packages get no System FC passes. POSIX targets only"
    <*> OA.switch
      ( OA.long "profile"
          <> OA.help "Give each top-level function a late cost centre after optimization. Write time and allocation by cost-centre stack to AIHC_PROFILE (default PROGRAM.prof). Write folded stacks to PROGRAM.folded. On Apple silicon, include retired instructions when available and write PROGRAM.instructions.folded. POSIX targets only"
      )
    <*> OA.switch
      ( OA.long "debug-symbols"
          <> OA.help "Give each private function a named symbol in the objects, also in the dependencies. Then a profiler such as perf can name the functions. The executables become larger. The WebAssembly target ignores this option"
      )
    <*> OA.switch
      ( OA.long "info-table-map"
          <> OA.help "Give each unit, also in the dependencies, a table of the source of each info table. Then GHC.InfoProv.whereFrom, the heap profile -hi, and the eventlog can name the objects. The executables become larger. POSIX targets only"
      )
    <*> ltoOption
    <*> optimizationOptionWith defaultLevel
    <*> dependencyOptimizationOption
    <*> objectModelOption
    <*> OA.switch
      ( OA.long "no-link"
          <> OA.help "Compile only: write the objects, archives, and a link.args response file to a bundle directory instead of linking"
      )
    <*> OA.switch
      ( OA.long "only-dependencies"
          <> OA.help "Install only the Hackage packages and the core libraries that the executables need. Build no local package and no executable"
      )
    <*> OA.switch
      ( OA.long "no-pie"
          <> OA.help "Link a Linux executable at a fixed address, not as a position-independent executable (PIE). WARNING: This disables address space layout randomization (ASLR) for the code and static data of the program. An attacker can then use known addresses to exploit a memory defect, for example in C code that the program calls. Use this option only for programs that do not process untrusted input. Without PIE, the executable is approximately 0.4% smaller. It also starts faster, because the loader does not write the pointers of the static data. For a 17 MB program, the difference is approximately 3 ms. Apple and WebAssembly targets ignore this option"
      )
    <*> OA.switch
      ( OA.long "wasm-image"
          <> OA.internal
          <> OA.help "Link each executable as an image for an engine. For wasm32-wasip3, the image is a core module and not a component. For a native target, the image is an executable that has all the code of its packages and exports each symbol"
      )
    <*> OA.switch
      ( OA.long "verbose"
          <> OA.short 'v'
          <> OA.help "Print each build step"
      )
    <*> OA.switch
      ( OA.long "print-timings"
          <> OA.help "Print compiler stage timings"
      )
    <*> timingReportOption
    <*> OA.optional
      ( OA.strOption
          ( OA.long "output"
              <> OA.short 'o'
              <> OA.metavar "PATH"
              <> OA.help "Write the executable of a main module to PATH, or the executables of a package under the directory PATH; with --no-link, the link bundles take their place"
          )
      )
    <*> executableOptions "Build only the executable NAME of a package, and plan only its dependencies. Give the option again to add an executable"
    <*> planOptionsParser

planCommandOptionsParser :: OA.Parser PlanCommandOptions
planCommandOptionsParser =
  PlanCommandOptions
    <$> OA.strArgument
      ( OA.metavar "INPUT"
          <> OA.help "Local Cabal package directory, project target (exe:NAME, PKG:exe:NAME or PKG), or a Hackage package name with an optional version (NAME[-VERSION])"
      )
    <*> nativeTargetOption
    <*> workspaceOption
    <*> executableOptions "Plan only the dependencies of the executable NAME, and of the library. Give the option again to add an executable"
    <*> OA.switch
      ( OA.long "verbose"
          <> OA.short 'v'
          <> OA.help "Print each planning step"
      )
    <*> planOptionsParser

-- | Look for @cabal.project@ from the working directory up, unless an
-- option names the project file or turns the project off.
projectOption :: OA.Parser ProjectSelection
projectOption =
  ProjectFileAt
    <$> OA.strOption
      ( OA.long "project-file"
          <> OA.metavar "FILE"
          <> OA.help "Read the project from FILE instead of the first cabal.project in the working directory or a parent directory"
      )
      OA.<|> OA.flag
        ProjectSearch
        ProjectIgnored
        ( OA.long "ignore-project"
            <> OA.help "Do not read a cabal.project file"
        )

constraintOptions :: OA.Parser [String]
constraintOptions =
  OA.many
    ( OA.strOption
        ( OA.long "constraint"
            <> OA.metavar "CONSTRAINT"
            <> OA.help "Restrict the dependency plan: NAME RANGE fixes the versions of a package, NAME +flag and NAME -flag fix one of its cabal flags"
        )
    )

executableOptions :: String -> OA.Parser [String]
executableOptions description =
  OA.many
    ( OA.strOption
        ( OA.long "executable"
            <> OA.metavar "NAME"
            <> OA.help description
        )
    )

-- | The warning flags, in the order of the command line. The flags select
-- the stored warnings that the build shows. They are not an input of a
-- compile step, so a change of the flags compiles no module again.
warningOptionsParser :: OA.Parser WarningOptions
warningOptionsParser =
  WarningOptions
    <$> OA.many
      ( ( parseWarningSetting
            <$> OA.strOption
              ( OA.short 'W'
                  <> OA.metavar "FLAG"
                  <> OA.help "Select the warnings of the local packages, as the -W options of GHC do. -WNAME shows the warnings of a flag or of a group (default, extra, all, everything). -Wno-NAME hides them. -Werror makes each shown warning an error, and -Werror=NAME does that for one flag or group. -Wwarn and -Wwarn=NAME cancel -Werror. A later option overrides an earlier one. A change of these options does not compile a module again"
              )
        )
          OA.<|> OA.flag'
            (parseWarningSetting "no-everything")
            ( OA.short 'w'
                <> OA.help "Hide all warnings. This is the same as -Wno-everything"
            )
      )

-- | The @--hsc2hs@ option of the commands that build. 'Nothing' means
-- that the command line does not give it. See "Aihc.Cli.BuiltinTool".
hsc2hsOption :: OA.Parser (Maybe Hsc2hsSource)
hsc2hsOption =
  OA.optional
    ( OA.option
        (OA.eitherReader parseHsc2hsSource)
        ( OA.long "hsc2hs"
            <> OA.metavar "builtin|system|PATH"
            <> OA.help "Select the hsc2hs for the .hsc files of the packages. With builtin, the default, aihc uses its own hsc2hs, and downloads it from aihc-bootstrap when a package first needs it. With system, aihc uses the hsc2hs on the PATH. Any other value is the path of an hsc2hs. Without this option, the variable AIHC_HSC2HS can give the path"
        )
    )

spliceOptionsParser :: OA.Parser SpliceOptions
spliceOptionsParser = SpliceOptions <$> thSandboxingOption <*> nativeSplicePackagesOption

parseEngine :: String -> Either String ReplEngine
parseEngine text =
  case text of
    "native" -> Right ReplEngineNative
    "wasm" -> Right ReplEngineWasm
    _ -> Left ("Invalid value " <> text <> ". Give native or wasm")

renderEngine :: ReplEngine -> String
renderEngine engine =
  case engine of
    ReplEngineNative -> "native"
    ReplEngineWasm -> "wasm"

thSandboxingOption :: OA.Parser ThSandboxing
thSandboxingOption =
  OA.option
    (OA.eitherReader parseSandboxing)
    ( OA.long "th-sandboxing"
        <> OA.metavar "on-by-default|off-by-default"
        <> OA.value ThSandboxingOffByDefault
        <> OA.showDefaultWith renderSandboxing
        <> OA.help "Select where the Template Haskell splices of a package run. With off-by-default, the splices run as native code with no sandbox, if the host can run the code of the target. When you compile for a different target, the splices run in the WebAssembly sandbox. With on-by-default, the splices run in the WebAssembly sandbox. Then --unsafe-disable-th-sandbox can remove the sandbox for a package. WARNING: A splice with no sandbox has all the access of the user. Use off-by-default only for packages that you trust"
    )
  where
    parseSandboxing text =
      case text of
        "on-by-default" -> Right ThSandboxingOnByDefault
        "off-by-default" -> Right ThSandboxingOffByDefault
        _ -> Left ("Invalid value " <> text <> ". Give on-by-default or off-by-default")
    renderSandboxing sandboxing =
      case sandboxing of
        ThSandboxingOnByDefault -> "on-by-default"
        ThSandboxingOffByDefault -> "off-by-default"

nativeSplicePackagesOption :: OA.Parser [NativeSplicePackage]
nativeSplicePackagesOption =
  OA.many
    ( OA.option
        (OA.eitherReader parsePackage)
        ( OA.long "unsafe-disable-th-sandbox"
            <> OA.metavar "PACKAGE"
            <> OA.help "Run the Template Haskell splices of PACKAGE (NAME or NAME-VERSION) as native code, not in the WebAssembly sandbox. For an executable, give the name of the executable. Give the option again to add a package. WARNING: A splice of PACKAGE then has all the access of the user. It can read and write files, start processes, and use the network. Use this option only for packages that you trust"
        )
    )
  where
    parsePackage text = maybe (Left ("Invalid package " <> text <> ". Give NAME or NAME-VERSION")) Right (parsePackageIdentifier text)

-- | The @--coverage@ switch, with the help text of the command.
coverageOption :: String -> OA.Parser Bool
coverageOption help = OA.switch (OA.long "coverage" <> OA.help help)

workspaceOption :: OA.Parser (Maybe FilePath)
workspaceOption =
  OA.optional
    ( OA.strOption
        ( OA.long "workspace"
            <> OA.metavar "DIR"
            <> OA.help "Take the sources of a dependency from DIR/NAME before Hackage"
        )
    )

planOptionsParser :: OA.Parser PlanOptions
planOptionsParser =
  PlanOptions
    <$> constraintOptions
    <*> lockedOption
    <*> updateOption
    <*> updatePackageOptions
    <*> projectOption
    <*> pure True
    <*> offlineOption
    <*> pure Map.empty
    <*> pure Map.empty
    <*> coreLibsOption
    <*> allowKnownBadOption
    <*> keepIncompatibleOption
    <*> packagePatchesOption

-- | The @--core-libs@ option of the commands that plan.
coreLibsOption :: OA.Parser CoreLibsMode
coreLibsOption =
  OA.option
    (OA.eitherReader parseCoreLibsMode)
    ( OA.long "core-libs"
        <> OA.metavar "strict|flexible"
        <> OA.value CoreLibsFlexible
        <> OA.showDefaultWith renderCoreLibsMode
        <> OA.help "Select how the plan uses the version ranges of the dependencies on base, ghc-prim, ghc-bignum, ghc-internal, template-haskell, and rts. With strict, the plan obeys the ranges. With flexible, the plan ignores the ranges"
    )

-- | The @--unsafe-allow-known-bad-libraries@ option of the commands that
-- plan.
allowKnownBadOption :: OA.Parser Bool
allowKnownBadOption =
  OA.switch
    ( OA.long "unsafe-allow-known-bad-libraries"
        <> OA.help "Accept a plan with a package that has known defects, for example cryptonite. Without this option, such a plan is an error. WARNING: These packages are not maintained or have known bugs"
    )

-- | The @--no-package-patches@ option of the commands that plan.
packagePatchesOption :: OA.Parser Bool
packagePatchesOption =
  not
    <$> OA.switch
      ( OA.long "no-package-patches"
          <> OA.help "Use each Hackage release with no change. Without this option, aihc applies its own patches to the few releases that need the internals of GHC, for example ghc-lib-parser"
      )

-- | The @--keep-incompatible-constraints@ option of the commands that
-- plan.
keepIncompatibleOption :: OA.Parser Bool
keepIncompatibleOption =
  OA.switch
    ( OA.long "keep-incompatible-constraints"
        <> OA.help "Keep a plan with a known incompatibility. Without this option, the plan gets the constraints that correct the known incompatibilities, and the plan is solved again"
    )

lockedOption :: OA.Parser Bool
lockedOption =
  OA.switch
    ( OA.long "locked"
        <> OA.help "Take the plan from aihc.lock and fail if the lock is absent or stale, instead of solving and rewriting it"
    )

updateOption :: OA.Parser Bool
updateOption =
  OA.switch
    ( OA.long "update"
        <> OA.help "Ignore aihc.lock, solve the plan afresh, and rewrite the lock"
    )

updatePackageOptions :: OA.Parser [String]
updatePackageOptions =
  OA.many
    ( OA.strOption
        ( OA.long "update-package"
            <> OA.metavar "NAME"
            <> OA.help "Ignore what aihc.lock says about NAME and the packages that depend on it, and rewrite the lock"
        )
    )

-- | The @--offline@ switch of the commands that plan.
offlineOption :: OA.Parser Bool
offlineOption =
  OA.switch
    ( OA.long "offline"
        <> OA.help "Do not use the network. Take each Hackage answer and each release from the cache of aihc, and fail if the cache does not have it"
    )

linkExeOptionsParser :: OA.Parser LinkExeOptions
linkExeOptionsParser =
  LinkExeOptions
    <$> OA.strArgument
      ( OA.metavar "BUNDLE"
          <> OA.help "Directory that contains the link.args response file from build --no-link"
      )
    <*> OA.strOption
      ( OA.long "output"
          <> OA.short 'o'
          <> OA.metavar "FILE"
          <> OA.help "Write the executable to FILE"
      )

sourceDirectoryOptions :: OA.Parser [FilePath]
sourceDirectoryOptions =
  defaultDirectory
    <$> OA.many
      ( OA.strOption
          ( OA.long "source-dir"
              <> OA.short 'i'
              <> OA.metavar "DIR"
              <> OA.help "Add a source directory. The default directory is ."
          )
      )
  where
    defaultDirectory [] = ["."]
    defaultDirectory directories = directories

-- | The flags that keep the output of a compiler phase beside the object of
-- the module. Each phase writes its own files: @core@ for System FC, the
-- three @grin@ files for GRIN, @.lir@ for Lir, and the source the C driver
-- of the target compiles. A target whose object the backend writes itself
-- has no such source, so its @--keep-native@ output is the Lir text.
keepCoreOption :: OA.Parser Bool
keepCoreOption =
  OA.switch
    ( OA.long "keep-core"
        <> OA.help "Retain Core (System FC) files"
    )

-- | See "Aihc.Fc.Remark".
remarksOption :: OA.Parser Bool
remarksOption =
  OA.switch
    ( OA.long "remarks"
        <> OA.help "Write the optimization remarks of each unit to a remarks.jsonl file beside its artifacts. A remark records a decision of an optimization pass and its reason. Read the files with 'aihc-dev remarks'"
    )

keepGrinOption :: OA.Parser Bool
keepGrinOption =
  OA.switch
    ( OA.long "keep-grin"
        <> OA.help "Retain GRIN files"
    )

keepLirOption :: OA.Parser Bool
keepLirOption =
  OA.switch
    ( OA.long "keep-lir"
        <> OA.help "Retain Lir files"
    )

keepNativeOption :: OA.Parser Bool
keepNativeOption =
  OA.switch
    ( OA.long "keep-native"
        <> OA.help "Retain native output files"
    )

lintOption :: OA.Parser Bool
lintOption =
  OA.switch
    ( OA.long "lint"
        <> OA.help "Run compiler intermediate-language lint checks"
    )

-- | Check the index of every array primitive, as GHC does under
-- @-fcheck-prim-bounds@. The checks change the generated code, so the flag
-- is part of the identity of an installed package.
checkPrimBoundsOption :: OA.Parser Bool
checkPrimBoundsOption =
  OA.switch
    ( OA.long "check-prim-bounds"
        <> OA.help "Check the index of every array primitive against the array length and abort on an out-of-bounds access (GHC -fcheck-prim-bounds)"
    )

-- | Compile each module to System FC only. @build@ merges the System FC of
-- every module of the program and compiles the merged program once.
-- @-O2@ and @-Os@ imply the flag, which selects the same build at @-O0@
-- and @-O1@. The build is part of the identity of an installed package, so
-- its packages are separate store entries.
ltoOption :: OA.Parser Bool
ltoOption =
  OA.switch
    ( OA.long "lto"
        <> OA.help "Compile each module to System FC only and compile the merged program of the executable once. -O2 and -Os imply this"
    )

-- | Select the optimization level for the compiler and native tools.
optimizationOption :: OA.Parser OptimizationLevel
optimizationOption = optimizationOptionWith defaultOptimizationLevel

-- | The @-O@ option with a default level.
optimizationOptionWith :: OptimizationLevel -> OA.Parser OptimizationLevel
optimizationOptionWith defaultLevel =
  OA.option
    (OA.eitherReader parseOptimizationLevel)
    ( OA.short 'O'
        <> OA.metavar "LEVEL"
        <> OA.value defaultLevel
        <> OA.showDefaultWith renderOptimizationLevel
        <> OA.help "Optimization level: 0, 1, 2 or s. Level 0 runs no System FC pass, s runs the shrinking inliner, 1 and 2 also run the growing one. Levels 2 and s compile the whole program at once, and every level is the level Clang receives for C sources"
    )

-- | Select the optimization level of the packages that are not local.
dependencyOptimizationOption :: OA.Parser (Maybe OptimizationLevel)
dependencyOptimizationOption =
  OA.optional
    ( OA.option
        (OA.eitherReader parseOptimizationLevel)
        ( OA.long "dependency-optimization"
            <> OA.metavar "LEVEL"
            <> OA.help "Optimization level of the Hackage packages, the core libraries, and the build tools (default: 1 at -O0 without --lto, and the level of -O in all other cases). A level that is different from the level of -O needs a build of each module: use the levels 0 and 1 without --lto"
        )
    )

-- | Select the object model of a whole-program build. The packages of the
-- store are the same for each model, because only the link reads it.
objectModelOption :: OA.Parser ObjectModel
objectModelOption =
  OA.option
    (OA.eitherReader parseObjectModel)
    ( OA.long "object-model"
        <> OA.metavar "MODEL"
        <> OA.value EnumeratedObjects
        <> OA.showDefaultWith renderObjectModel
        <> OA.help "How a program at -O2 or -Os evaluates thunks and applies closures: enumerated selects a direct call with the tag of the object, indirect jumps through its info table. The other levels and WebAssembly always use indirect"
    )

-- | The target defaults to the host. A host without a native backend has no
-- default, so the flag is required there and the help text says so.
nativeTargetOption :: OA.Parser NativeTarget
nativeTargetOption =
  OA.option
    (OA.eitherReader parseNativeTarget)
    ( OA.long "target"
        <> OA.metavar "TARGET"
        <> maybe (OA.help (targetHelp <> ". This host is unsupported, so there is no default target")) defaultTarget hostNativeTarget
    )
  where
    targetHelp = "Target: apple-arm64, linux-amd64, linux-amd64-portable, linux-arm64, or wasm32-wasip3"
    defaultTarget target =
      OA.value target
        <> OA.showDefaultWith renderNativeTarget
        <> OA.help (targetHelp <> ". The default is the host")

buildRootOption :: String -> OA.Parser (Maybe FilePath)
buildRootOption description =
  OA.optional
    ( OA.strOption
        ( OA.long "build-root"
            <> OA.metavar "DIR"
            <> OA.help description
        )
    )

storeRootOption :: String -> OA.Parser (Maybe FilePath)
storeRootOption description =
  OA.optional
    ( OA.strOption
        ( OA.long "store"
            <> OA.metavar "DIR"
            <> OA.help description
        )
    )

flattenOptionsParser :: OA.Parser FlattenOptions
flattenOptionsParser =
  FlattenOptions
    <$> OA.strOption
      ( OA.long "output"
          <> OA.short 'o'
          <> OA.metavar "DIR"
          <> OA.help "Write the flat package to DIR. DIR must be empty or absent"
      )
    <*> OA.switch
      ( OA.long "allow-hidden-names"
          <> OA.help "Write a name that a splice uses and that no module exports. The flat module imports the module that defines the name, and a comment at its start gives the name. The flat package compiles only when that module exports the name"
      )
    <*> installOptionsParser

installOptionsParser :: OA.Parser InstallOptions
installOptionsParser =
  InstallOptions
    <$> OA.strArgument
      ( OA.metavar "PACKAGE"
          <> OA.help "Local Cabal package directory, package of the project, or a Hackage package name with an optional version (NAME[-VERSION])"
      )
    <*> storeRootOption "Override the aihc store root"
    <*> buildRootOption "Build a local package under DIR instead of its .aihc-target directory"
    <*> OA.switch
      ( OA.long "immutable"
          <> OA.help "Install a local package into the store, as if it were a Hackage release"
      )
    <*> keepCoreOption
    <*> remarksOption
    <*> keepGrinOption
    <*> keepNativeOption
    <*> lintOption
    <*> checkPrimBoundsOption
    <*> ltoOption
    <*> optimizationOption
    <*> dependencyOptimizationOption
    <*> OA.switch
      ( OA.long "reinstall"
          <> OA.help "Build the package again when it exists"
      )
    <*> OA.switch
      ( OA.long "no-code"
          <> OA.help "Do not generate compiler or native code"
      )
    <*> OA.switch
      ( OA.long "position-independent"
          <> OA.internal
          <> OA.help "Compile the modules of the package for a shared module of the WebAssembly engine. Only the wasm32-wasip3 target accepts this option"
      )
    <*> OA.switch
      ( OA.long "verbose"
          <> OA.short 'v'
          <> OA.help "Print each installation step"
      )
    <*> OA.switch
      ( OA.long "print-timings"
          <> OA.help "Print compiler stage timings"
      )
    <*> timingReportOption
    <*> nativeTargetOption
    <*> workspaceOption
    <*> planOptionsParser

timingReportOption :: OA.Parser (Maybe FilePath)
timingReportOption =
  OA.optional
    ( OA.strOption
        ( OA.long "timing-report"
            <> OA.metavar "FILE"
            <> OA.help "Write the time and the source throughput of each compiler stage for each module group to FILE. The groups with the lowest throughput come first"
        )
    )
