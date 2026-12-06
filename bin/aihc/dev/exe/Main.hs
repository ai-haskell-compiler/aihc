module Main (main) where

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
import Aihc.Dev.Ticky qualified as Ticky
import Aihc.Fc qualified as Fc
import Aihc.Native (NativeTarget, OptimizationLevel (..), hostNativeTarget, parseNativeTarget, parseOptimizationLevel)
import Aihc.Resolve (PackageId (..))
import Aihc.Tc (TcInterface (..))
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (foldM_, unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTime)
import Options.Applicative
import System.Exit (exitFailure)
import System.IO (stderr)

main :: IO ()
main = do
  cmd <- execParser opts
  runCommand cmd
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
              (progDesc "Build a program and print the optimization remarks of its System FC passes: one line for each remark, or a summary")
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
    )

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
    remarksJson :: Bool,
    remarksLevel :: OptimizationLevel,
    remarksLto :: Bool,
    remarksTarget :: Maybe NativeTarget,
    remarksStore :: Maybe FilePath,
    remarksAllPackages :: Bool,
    remarksSave :: Maybe FilePath
  }

remarksParser :: Parser Command
remarksParser =
  fmap RemarksQuery $
    RemarksOptions
      <$> strArgument (metavar "INPUT" <> help "Main Haskell module or local Cabal package directory to build, or a remark file (*.jsonl) of an earlier run")
      <*> ( Remarks.RemarkQuery
              <$> many (T.pack <$> strOption (long "subject" <> metavar "NAME" <> help "Keep the remarks of the value NAME: a full name such as 'exe:Main:go', or its end after a colon, such as 'Main:go' or 'go'"))
              <*> many (T.pack <$> strOption (long "target" <> metavar "NAME" <> help "Keep the remarks about the value NAME"))
              <*> many (T.pack <$> strOption (long "status" <> metavar "STATUS" <> help "Keep the remarks with this status: applied, missed, or analysis"))
              <*> many (T.pack <$> strOption (long "pass" <> metavar "NAME" <> help "Keep the remarks of this pass, such as 'inline grow' or 'inline grow [1]'"))
              <*> many (T.pack <$> strOption (long "reason" <> metavar "CODE" <> help "Keep the remarks with this reason code, such as growth-above-site-limit"))
          )
      <*> switch (long "summary" <> help "Print the number of sites for each pass, status, and reason")
      <*> switch (long "json" <> help "Print the remarks as JSON Lines")
      <*> option (eitherReader parseOptimizationLevel) (short 'O' <> metavar "LEVEL" <> value O2 <> help "The optimization level of the build: 0, 1, 2 or s (default: 2)")
      <*> switch (long "lto" <> help "Build a whole program, as 'aihc build --lto' does")
      <*> optional (option (eitherReader parseNativeTarget) (long "target-platform" <> metavar "TARGET" <> help "Target of the build: apple-arm64, linux-amd64, llvm, or wasm32-wasip3 (default: the host)"))
      <*> optional (strOption (long "store" <> metavar "DIR" <> help "Use the store DIR for the build. A dependency that the store has gives no remarks. The default is a new store, and the build then compiles each dependency"))
      <*> switch (long "all-packages" <> help "Keep the remarks of the dependencies and of the generated modules too. The default keeps the values of the modules in the directory of INPUT")
      <*> optional (strOption (long "save" <> metavar "FILE" <> help "Write all remarks of the build to FILE as JSON Lines, before the filters. Give FILE as INPUT to a later run"))

exploreParser :: Parser Command
exploreParser =
  Explore
    <$> strArgument (metavar "INPUT" <> help "Main Haskell module or local Cabal package directory")
    <*> option
      (eitherReader parseOptimizationLevel)
      (short 'O' <> metavar "LEVEL" <> value O2 <> help "The first optimization level to show: 0, 1, 2 or s (default: 2)")
    <*> optional (option (eitherReader parseNativeTarget) (long "target" <> metavar "TARGET" <> help "Target: apple-arm64, linux-amd64, llvm, or wasm32-wasip3 (default: the host)"))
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
    <$> some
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
      ( option
          (eitherReader parseNativeTarget)
          ( long "target"
              <> metavar "TARGET"
              <> help "Target whose headers the preprocessor sees: apple-arm64, linux-amd64, llvm, or wasm32-wasip3 (default: the host)"
          )
      )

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
  TIO.hPutStrLn stderr ("naming section: " <> T.pack (show (statsNamingBytes stats)) <> " bytes, " <> T.pack (show (statsTyCons stats)) <> " type constructors, type section: " <> T.pack (show (statsTypeBytes stats)) <> " bytes, " <> T.pack (show (statsFacts stats)) <> " facts")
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
        check ("after " <> Fc.reportPass report) next
        mapM_ (\path -> BL8.appendFile path (BL8.unlines (map Remarks.encodeRecord records))) remarksPath
        pure next
  check "before the passes" program
  mapM_
    (\path -> BL8.writeFile path (BL8.unlines [Remarks.encodeHeader (Remarks.RemarkHeader (T.pack (show level)) (map T.pack paths))]))
    remarksPath
  foldM_ step program (zip [0 :: Int ..] passes)
runCommand (RemarksQuery options) = do
  let input = remarksInput options
  loaded <-
    if ".jsonl" `List.isSuffixOf` input
      then Remarks.readRemarkFile input >>= either (\message -> TIO.hPutStrLn stderr (T.pack message) >> exitFailure) pure
      else do
        target <- case remarksTarget options <|> hostNativeTarget of
          Just found -> pure found
          Nothing -> TIO.hPutStrLn stderr "This host is not a supported target; pass --target-platform" >> exitFailure
        TIO.hPutStrLn stderr ("Building " <> T.pack input <> " ...")
        records <-
          Remarks.buildRemarks
            Remarks.RemarkBuild
              { Remarks.remarkInput = input,
                Remarks.remarkTarget = target,
                Remarks.remarkLevel = remarksLevel options,
                Remarks.remarkLto = remarksLto options,
                Remarks.remarkStore = remarksStore options,
                Remarks.remarkAllPackages = remarksAllPackages options
              }
        mapM_
          (\path -> BL8.writeFile path (BL8.unlines (Remarks.encodeHeader (Remarks.RemarkHeader (T.pack (show (remarksLevel options))) [T.pack input]) : map Remarks.encodeRecord records)))
          (remarksSave options)
        pure records
  let records = Remarks.queryRecords (remarksQuery options) loaded
  if remarksSummary options
    then TIO.putStr (Remarks.renderSummary records)
    else
      if remarksJson options
        then BL8.putStr (BL8.unlines (map Remarks.encodeRecord records))
        else mapM_ (TIO.putStrLn . Fc.renderRecord) records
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
