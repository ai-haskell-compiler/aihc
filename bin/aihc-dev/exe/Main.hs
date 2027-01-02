module Main (main) where

import Aihc.Cli qualified as Cli
import Aihc.Cli.Lto (demoteToEntry, entryName, readPrograms)
import Aihc.Cli.OptimizationPlan (OptimizationPlan (..), optimizationPlan)
import Aihc.Cli.PlayBundle (BundleStats (..), LoadedBundle (..), loadBundle)
import Aihc.Cli.PlayBundleStore (StoreBundleInfo (..), writeStoreBundle, writeStoreRuntime)
import Aihc.Dev.Explore (ExploreOptions (..), runExplore)
import Aihc.Dev.Frontend (FrontendOptions (..), runFrontend)
import Aihc.Dev.Fuzz qualified as Fuzz
import Aihc.Dev.Fuzz.CLI qualified as FuzzCLI
import Aihc.Dev.PipelineExamples (PipelineExamplesOptions (..), runPipelineExamples)
import Aihc.Dev.Remarks qualified as Remarks
import Aihc.Dev.Stackage (StackageAction (..), StackageOptions (..), runStackage, runStackageWorker)
import Aihc.Dev.Stackage.Corpus (Phase (..), parsePhase)
import Aihc.Dev.Stackage.Prepare (compilerCommand)
import Aihc.Dev.Ticky qualified as Ticky
import Aihc.Fc qualified as Fc
import Aihc.Native (Amd64Level (..), NativeTarget (..), OptimizationLevel (..), hostNativeTarget, parseNativeTarget, parseOptimizationLevel, renderOptimizationLevel)
import Aihc.Resolve (PackageId (..))
import Aihc.Tc (TcInterface (..))
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (foldM_, unless, when)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTime)
import Options.Applicative
import System.Environment (getArgs, withArgs)
import System.Exit (exitFailure)
import System.IO (stderr)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    -- The arguments after this command are the arguments of aihc.
    command' : compilerArguments | command' == compilerCommand -> withArgs compilerArguments Cli.main
    _ -> execParser opts >>= runCommand
  where
    opts =
      info
        (commandParser <**> helper)
        ( fullDesc
            <> header "aihc-dev - developer tools for the aihc compiler"
        )

-- | Top-level command type. New subcommands are added here.
data Command
  = Fuzz FuzzCLI.Command
  | Frontend FrontendOptions
  | PipelineExamples PipelineExamplesOptions
  | PlayBundle FilePath FilePath
  | PlayRuntime FilePath FilePath
  | FcPrint FilePath
  | FcPasses PackageId [FilePath] OptimizationLevel [String] (Maybe FilePath) [String]
  | RemarksQuery RemarksOptions
  | Explore FilePath OptimizationLevel (Maybe NativeTarget) Bool
  | TickyDiff TickyDiffOptions
  | Stackage StackageOptions
  | -- | The process that a measured run of @stackage@ starts.
    StackageWorker Phase NativeTarget FilePath [String]

data TickyDiffOptions = TickyDiffOptions
  { tickyBefore :: FilePath,
    tickyAfter :: FilePath,
    tickyOptions :: Ticky.DiffOptions,
    tickyTop :: Int,
    tickyMarkdown :: Bool,
    tickyUnmatched :: Bool
  }

commandParser :: Parser Command
commandParser =
  subparser
    ( command
        "fuzz"
        ( info
            (Fuzz <$> FuzzCLI.commandParser <**> helper)
            (progDesc "Continuously run Hedgehog properties in parallel")
        )
        <> command
          "frontend"
          ( info
              (Frontend <$> frontendParser <**> helper)
              (progDesc "Preprocess, parse, resolve and type check packages one phase at a time, timing each phase")
          )
        <> command
          "pipeline-examples"
          ( info
              (PipelineExamples <$> pipelineExamplesParser <**> helper)
              (progDesc "Compile the pipeline examples of the AIHC Manual and write their System FC, GRIN and Lir programs")
          )
        <> command
          "play-bundle"
          ( info
              (PlayBundle <$> strOption (long "store" <> metavar "DIR" <> help "The store with the core libraries, or its platform directory") <*> strOption (long "output" <> metavar "FILE" <> help "The bundle file to write") <**> helper)
              (progDesc "Write the naming and type facts of the core libraries of a store as the bundle of the playground helper of The Lazy Reader")
          )
        <> command
          "play-runtime"
          ( info
              (PlayRuntime <$> strOption (long "store" <> metavar "DIR") <*> strOption (long "output" <> metavar "DIR") <**> helper)
              (progDesc "Copy the core archives and C objects for the browser linker")
          )
        <> command
          "fc-print"
          ( info
              (FcPrint <$> strArgument (metavar "FILE" <> help "A core file of the store or of a build root") <**> helper)
              (progDesc "Print a binary System FC file in the System FC text format")
          )
        <> command
          "fc-passes"
          ( info
              (fcPassesParser <**> helper)
              (progDesc "Run the System FC passes of a level on a core file, lint after each pass, and print the declarations that fail the lint")
          )
        <> command
          "remarks"
          ( info
              (remarksParser <**> helper)
              (progDesc "Print the optimization remarks that a build with --remarks wrote: one line for each remark, or a summary")
          )
        <> command
          "explore"
          ( info
              (exploreParser <**> helper)
              (progDesc "Build a program at each optimization level and show its Haskell source next to its System FC and GRIN in a terminal explorer")
          )
        <> command
          "ticky-diff"
          ( info
              (tickyDiffParser <**> helper)
              (progDesc "Compare two ticky reports (*.ticky.json) and print the functions with the largest change of a counter")
          )
        <> command
          "stackage"
          ( info
              (Stackage <$> stackageParser <**> helper)
              (progDesc "Measure the compiler over a Stackage snapshot up to a phase, on one core")
          )
    )
    <|> subparser
      ( command
          "stackage-worker"
          ( info
              (StackageWorker <$> argument (maybeReader (parsePhase . T.pack)) (metavar "PHASE") <*> option (eitherReader parseNativeTarget) (long "target" <> metavar "TARGET" <> value (LinuxAmd64 Amd64Modern) <> help "The target of the objects (default: linux-amd64)") <*> strArgument (metavar "DIR") <*> many (strArgument (metavar "PACKAGE...")))
              (progDesc "Measure a phase over the corpus of DIR. The stackage command starts this command")
          )
          <> internal
      )

stackageParser :: Parser StackageOptions
stackageParser =
  subparser
    ( phase "prepare" StackagePrepare "Download, configure and preprocess the packages, and expand their splices with 'aihc flatten'. The command continues an earlier preparation"
        <> phase "parse" (StackageMeasure PhaseParse) "Measure the parser"
        <> phase "resolve" (StackageMeasure PhaseResolve) "Measure the parser and name resolution"
        <> phase "typecheck" (StackageMeasure PhaseTypecheck) "Measure the parser, name resolution and the type checker"
        <> phase "desugar" (StackageMeasure PhaseDesugar) "Measure the front end and the desugarer"
        <> phase "optimize" (StackageMeasure PhaseOptimize) "Measure the front end, the desugarer and the System FC passes of -O1"
        <> phase "codegen" (StackageMeasure PhaseCodegen) "Measure all phases from the parser to the objects, at -O1"
    )
  where
    phase name selected description = command name (info (options selected <**> helper) (progDesc description))
    options selected =
      StackageOptions selected
        <$> strOption (long "snapshot" <> metavar "NAME" <> value "lts-25" <> showDefault <> help "The snapshot: lts-X for the newest release of LTS X, lts-X.Y, or nightly-YYYY-MM-DD")
        <*> strOption (long "state" <> metavar "DIR" <> value ".aihc-target/stackage-bench" <> showDefault <> help "The directory of the corpora, the known failures, and the interfaces of the current run")
        <*> option auto (long "timeout" <> metavar "MINUTES" <> value 10 <> showDefault <> help "Stop a measured run after MINUTES, and print the results so far")
        <*> option auto (long "unit-timeout" <> metavar "SECONDS" <> value 60 <> showDefault <> help "Stop a module group after SECONDS, and store it as a failure")
        <*> switch (long "retry-failures" <> help "Try the stored failures again: the failures of the phase, or the modules and the packages that 'prepare' could not make")
        <*> preparing True (not <$> switch (long "no-flatten" <> help "Do not expand splices, and do not use the splices that an earlier preparation expanded"))
        <*> preparing Nothing (optional (strOption (long "hidden-names" <> metavar "DIR" <> help "Export also the hidden names that the flat modules of the corpus in DIR use")))
        <*> preparing 1800 (option auto (long "flatten-timeout" <> metavar "SECONDS" <> value 1800 <> showDefault <> help "The most time to flatten one package"))
        <*> preparing Nothing (optional (option auto (long "flatten-jobs" <> metavar "N" <> help "The number of packages to flatten at once. Each one can use 8 GB of memory (default: one half of the cores)")))
        <*> many (T.pack <$> strOption (long "package" <> metavar "NAME" <> help "Use only the package NAME and the packages below it. Use the option again to add a package"))
        <*> option auto (long "slowest" <> metavar "N" <> value 0 <> help "Print the N slowest module groups")
        <*> optional (option (eitherReader parseNativeTarget) (long "target" <> metavar "TARGET" <> help "The target of the corpus (default: linux-amd64)"))
      where
        -- A measured run does not prepare the corpus.
        preparing unused parser = if selected == StackagePrepare then parser else pure unused

tickyDiffParser :: Parser Command
tickyDiffParser =
  fmap TickyDiff $
    TickyDiffOptions
      <$> strArgument (metavar "BEFORE" <> help "The ticky report of the first build")
      <*> strArgument (metavar "AFTER" <> help "The ticky report of the second build")
      <*> ( Ticky.DiffOptions
              <$> (T.pack <$> strOption (long "counter" <> metavar "NAME" <> value "entries" <> showDefault <> help "The counter to compare and to sort by"))
              <*> many (T.pack <$> strOption (long "prefix" <> metavar "TEXT" <> help "Keep only the functions whose name starts with TEXT, such as 'exe:Main:' or 'text:'. Use the option again to keep more prefixes"))
          )
      <*> option auto (long "top" <> metavar "N" <> value 30 <> showDefault <> help "Show the N rows with the largest change. 0 shows all rows")
      <*> switch (long "markdown" <> help "Print a Markdown table to paste into a pull request")
      <*> switch (long "unmatched" <> help "Show each function that only one report has on its own line, and not only the sum of each report")

fcPassesParser :: Parser Command
fcPassesParser =
  FcPasses . PackageId
    <$> strOption (long "prim-package" <> metavar "ID" <> help "The unit id of the aihc-prim package that the core files build against, such as the directory name of aihc-prim in the store")
    <*> some (strArgument (metavar "FILE" <> help "Core files of a build root. Several files merge into one whole program, as the --lto link merges them"))
    <*> option
      (eitherReader parseOptimizationLevel)
      (short 'O' <> metavar "LEVEL" <> value O2 <> help "The optimization level whose passes run: 0, 1, 2 or s (default: 2)")
    <*> many (strOption (long "show" <> metavar "NAME" <> help "Print the declaration NAME before the passes and after each pass"))
    <*> optional (strOption (long "remarks" <> metavar "FILE" <> help "Write the optimization remarks of the passes to FILE as JSON Lines"))
    <*> many (strOption (long "remarks-for" <> metavar "NAME" <> help "Keep only the remarks whose subject or target is NAME: a full name such as 'pkg:Data.Foo:go', or its end, such as 'Data.Foo:go' or 'go'. Use the option again to add a name"))

-- | The options of @aihc-dev remarks@.
data RemarksOptions = RemarksOptions
  { remarksInput :: FilePath,
    remarksQuery :: Remarks.RemarkQuery,
    remarksSummary :: Bool,
    remarksJson :: Bool
  }

remarksParser :: Parser Command
remarksParser =
  fmap RemarksQuery $
    RemarksOptions
      <$> strArgument (metavar "PATH" <> value ".aihc-target" <> showDefault <> help "The build root of a build with --remarks, a directory of a store, or one remarks.jsonl file")
      <*> ( Remarks.RemarkQuery
              <$> many (T.pack <$> strOption (long "package" <> metavar "NAME" <> help "Keep the remarks of the values of the package NAME, such as 'exe' for a main module, or 'containers'"))
              <*> many (T.pack <$> strOption (long "module" <> metavar "NAME" <> help "Keep the remarks of the values of the module NAME, such as 'Main'"))
              <*> many (T.pack <$> strOption (long "subject" <> metavar "NAME" <> help "Keep the remarks of the value NAME: a full name such as 'exe:Main:go', or its end after a colon, such as 'Main:go' or 'go'"))
              <*> many (T.pack <$> strOption (long "target" <> metavar "NAME" <> help "Keep the remarks about the value NAME"))
              <*> many (T.pack <$> strOption (long "status" <> metavar "STATUS" <> help "Keep the remarks with this status: applied, missed, or analysis"))
              <*> many (T.pack <$> strOption (long "pass" <> metavar "NAME" <> help "Keep the remarks of this pass, such as 'inline grow' or 'inline grow [1]'"))
              <*> many (T.pack <$> strOption (long "reason" <> metavar "CODE" <> help "Keep the remarks with this reason code, such as growth-above-site-limit"))
          )
      <*> switch (long "summary" <> help "Print the number of sites for each pass, status, and reason")
      <*> switch (long "json" <> help "Print the remarks as JSON Lines")

exploreParser :: Parser Command
exploreParser =
  Explore
    <$> strArgument (metavar "INPUT" <> help "Main Haskell module or local Cabal package directory")
    <*> option
      (eitherReader parseOptimizationLevel)
      (short 'O' <> metavar "LEVEL" <> value O2 <> help "The first optimization level to show: 0, 1, 2 or s (default: 2)")
    <*> optional (option (eitherReader parseNativeTarget) (long "target" <> metavar "TARGET" <> help "Target: apple-arm64, linux-amd64, linux-amd64-portable, linux-arm64, or wasm32-wasip3 (default: the host)"))
    <*> switch (long "wrap" <> help "Wrap long lines at word boundaries. The z key changes this mode")

pipelineExamplesParser :: Parser PipelineExamplesOptions
pipelineExamplesParser =
  PipelineExamplesOptions
    <$> strArgument
      ( metavar "EXAMPLES_DIR"
          <> help "Directory with one directory for each example, each with Example.hs and description.md"
      )
    <*> strOption
      ( long "output"
          <> metavar "DIR"
          <> help "Directory to replace with the generated programs and Markdown"
      )

frontendParser :: Parser FrontendOptions
frontendParser =
  FrontendOptions
    <$> many
      ( strArgument
          ( metavar "PACKAGE..."
              <> help "A package directory or a versioned Hackage package (NAME-VERSION), processed in order; each is checked against the ones before it, and the core libraries are not added"
          )
      )
    <*> optional
      ( option
          auto
          ( long "jobs"
              <> short 'j'
              <> metavar "N"
              <> help "Work on N units at once within a phase (default: the capabilities of the process)"
          )
      )
    <*> switch
      ( long "verbose"
          <> help "Print what each phase does"
      )
    <*> optional
      ( strOption
          ( long "corpus"
              <> metavar "DIR"
              <> help "Also process the packages of DIR/plan.tsv, the output of 'aihc plan'. The source of each package is in DIR/NAME-VERSION, for example from 'aihc flatten'. A package that fails does not stop the run"
          )
      )
    <*> switch
      ( long "resolve-only"
          <> help "Stop after name resolution"
      )
    <*> option
      auto
      ( long "iterations"
          <> metavar "N"
          <> value 1
          <> help "Resolve and type check each package N times, and give the minimum times (default: 1)"
      )
    <*> option
      auto
      ( long "slowest"
          <> metavar "N"
          <> value 0
          <> help "Print the N units that take the longest time in the last phase: the type check, or name resolution with --resolve-only"
      )
    <*> optional
      ( option
          (eitherReader parseNativeTarget)
          ( long "target"
              <> metavar "TARGET"
              <> help "Target whose headers the preprocessor sees: apple-arm64, linux-amd64, linux-amd64-portable, linux-arm64, or wasm32-wasip3 (default: the host)"
          )
      )
    <*> pure (\_ _ -> pure ())

runCommand :: Command -> IO ()
runCommand (Fuzz fuzzCommand) =
  Fuzz.runCommand fuzzCommand
runCommand (Frontend options) =
  runFrontend options
runCommand (PipelineExamples options) =
  runPipelineExamples options
runCommand (PlayRuntime store output) = writeStoreRuntime store output
runCommand (PlayBundle store output) = do
  info' <- writeStoreBundle store output
  TIO.hPutStrLn stderr ("wrote " <> T.pack output <> " from " <> T.intercalate ", " (storeBundlePackages info') <> " (" <> T.pack (show (storeBundleModules info')) <> " modules)")
  -- Read the bundle back, so a bundle that does not load fails here and
  -- not in the browser.
  bytes <- BS.readFile output
  started <- getMonotonicTime
  loaded <- either (ioError . userError) pure (loadBundle bytes)
  let stats = loadedStats loaded
  _ <- evaluate (force (loadedExports loaded))
  _ <- evaluate (Map.size (tcInterfaceTermMap (loadedInterface loaded)))
  headerDone <- getMonotonicTime
  _ <- evaluate (force (loadedInterface loaded))
  factsDone <- getMonotonicTime
  TIO.hPutStrLn stderr ("naming section: " <> T.pack (show (statsNamingBytes stats)) <> " bytes, type section: " <> T.pack (show (statsTypeBytes stats)) <> " bytes, " <> T.pack (show (statsFacts stats)) <> " facts")
  let interface = loadedInterface loaded
  TIO.hPutStrLn stderr ("terms " <> T.pack (show (Map.size (tcInterfaceTermMap interface))) <> ", tycons " <> T.pack (show (Map.size (tcInterfaceTyConMap interface))) <> ", data types " <> T.pack (show (Map.size (tcInterfaceDataTypeMap interface))) <> ", classes " <> T.pack (show (Map.size (tcInterfaceClassMap interface))) <> ", instances " <> T.pack (show (Map.size (tcInterfaceInstanceMap interface))) <> ", data family instances " <> T.pack (show (Map.size (tcInterfaceDataFamilyInstanceMap interface))) <> ", type family instances " <> T.pack (show (Map.size (tcInterfaceTypeFamilyInstanceMap interface))) <> ", pattern synonyms " <> T.pack (show (Map.size (tcInterfacePatSynMap interface))) <> ", foreign imports " <> T.pack (show (Map.size (tcInterfaceForeignImportMap interface))))
  TIO.hPutStrLn stderr ("header and naming decoded in " <> T.pack (show (round ((headerDone - started) * 1000) :: Int)) <> " ms, every fact decoded in " <> T.pack (show (round ((factsDone - headerDone) * 1000) :: Int)) <> " ms")
runCommand (Explore input level target wrap) = do
  resolved <- case target <|> hostNativeTarget of
    Just found -> pure found
    Nothing -> do
      TIO.hPutStrLn stderr "This host is not a supported target; pass --target"
      exitFailure
  runExplore ExploreOptions {exploreInput = input, exploreLevel = level, exploreTarget = resolved, exploreWrap = wrap}
runCommand (FcPasses primPackage paths level shown remarksPath remarksFor) = do
  (program, env) <- case paths of
    [path] -> do
      loaded <- Fc.readProgramFile path
      case loaded of
        Left message -> TIO.hPutStrLn stderr message >> exitFailure
        -- One module: the passes run as they run in a build that is not
        -- whole-program, so the module is the home of the new values.
        Right program -> pure (program, Fc.PassEnv primPackage (Fc.declaredHome program) Nothing mempty (isJust remarksPath))
    _ -> do
      programs <- readPrograms paths
      let merged = Fc.pruneProgram [entryName] (demoteToEntry [entryName] (Fc.mergePrograms programs))
      TIO.hPutStrLn stderr ("merged " <> T.pack (show (length programs)) <> " modules, " <> T.pack (show (length (Fc.programDecls merged))) <> " reachable declarations")
      pure (merged, (Fc.programEnv primPackage [entryName]) {Fc.envRemarks = isJust remarksPath})
  let passes = planPasses (optimizationPlan True level)
      showDecls label next =
        mapM_
          (\(name, text) -> when (maybe False ((`elem` map T.pack shown) . Fc.nameText) name) (TIO.putStrLn ("-- " <> label) >> TIO.putStrLn text))
          (Fc.renderProgramSections next)
      check label next = do
        showDecls label next
        -- An unused import is not a defect of the program: the merge keeps
        -- the imports of every module.
        let errors = [lintError | lintError <- Fc.lintProgram primPackage next, not (isUnusedImport lintError)]
            isUnusedImport lintError = case lintError of
              Fc.UnusedImport {} -> True
              _ -> False
        unless (null errors) $ do
          TIO.hPutStrLn stderr ("lint failed " <> label <> ":")
          mapM_ (TIO.hPutStrLn stderr . ("  " <>) . T.pack . show) errors
          let failing = [T.pack (takeWhile (/= ':') context) | Fc.UnevaluatedStrictField context _ _ <- errors]
          mapM_
            (\(name, text) -> when (maybe False ((`elem` failing) . Fc.nameText) name) (TIO.putStrLn text))
            (Fc.renderProgramSections next)
      wanted record = null remarksFor || Remarks.recordAbout (map T.pack remarksFor) record
      step current (index, pass) = do
        let (next, report) = Fc.runPass env pass current
            records = filter wanted (map (Fc.remarkRecord "program" (Fc.reportPass report) (Fc.reportPhase report) index) (Fc.reportRemarks report))
        TIO.hPutStrLn stderr (Fc.reportPass report <> ": size " <> T.pack (show (Fc.reportBefore report)) <> " -> " <> T.pack (show (Fc.reportAfter report)))
        check ("after " <> Fc.reportPass report) (Fc.passProgram next)
        mapM_ (\path -> TIO.appendFile path (T.unlines (map Fc.encodeRecord records))) remarksPath
        pure next
  check "before the passes" program
  mapM_
    (\path -> TIO.writeFile path (Fc.renderRemarkFile (T.pack (renderOptimizationLevel level)) "program" []))
    remarksPath
  foldM_ step (Fc.startPasses program) (zip [0 :: Int ..] passes)
runCommand (RemarksQuery options) = do
  loaded <- Remarks.readRemarks (remarksInput options) >>= either (\message -> TIO.hPutStrLn stderr (T.pack message) >> exitFailure) pure
  when (null loaded) $
    TIO.hPutStrLn stderr "The build made no remarks. A build at level 0 runs no pass: use -O1, -O2, or -Os with --remarks."
  let records = Remarks.queryRecords (remarksQuery options) loaded
  if remarksSummary options
    then TIO.putStr (Remarks.renderSummary records)
    else
      if remarksJson options
        then TIO.putStr (T.unlines (map Fc.encodeRecord records))
        else mapM_ (TIO.putStrLn . Fc.renderRecord) records
runCommand (Stackage options) = runStackage options
runCommand (StackageWorker phase target root packages) = runStackageWorker phase target root (map T.pack packages)
runCommand (TickyDiff options) = do
  let load path = Ticky.readTickyReport path >>= either (\message -> TIO.hPutStrLn stderr (T.pack message) >> exitFailure) pure
  before <- load (tickyBefore options)
  after <- load (tickyAfter options)
  let counter = Ticky.diffCounter (tickyOptions options)
      counters = Set.unions [Map.keysSet (Ticky.functionCounters function) | report <- [before, after], function <- Ticky.reportFunctions report]
  unless (Set.member counter counters || all (null . Ticky.reportFunctions) [before, after]) $ do
    TIO.hPutStrLn stderr ("The reports have no counter " <> counter <> ". The counters are: " <> T.intercalate ", " (Set.toList counters))
    exitFailure
  let render = if tickyMarkdown options then Ticky.renderDiffMarkdown else Ticky.renderDiffText
      limit = if tickyTop options <= 0 then Nothing else Just (tickyTop options)
  TIO.putStr (render limit (tickyUnmatched options) (Ticky.tickyDiff (tickyOptions options) before after))
runCommand (FcPrint path) = do
  loaded <- Fc.readProgramFile path
  case loaded of
    Left message -> do
      TIO.hPutStrLn stderr message
      exitFailure
    Right program -> TIO.putStrLn (Fc.renderProgram program)
