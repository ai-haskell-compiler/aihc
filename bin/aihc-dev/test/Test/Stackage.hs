module Test.Stackage (stackageTests) where

import Aihc.Cabal (ModuleRenaming (..))
import Aihc.Dev.Stackage (StackageAction (..), StackageOptions (..), preparationTarget, runStackage, targetSuffix)
import Aihc.Dev.Stackage.Corpus
import Aihc.Dev.Stackage.Prepare (PrepareOptions (..), applyHiddenNames, failureRecord, flattenFailedPath, flattenedBefore, hasFlatText)
import Aihc.Dev.Stackage.Queue (runBuilds)
import Aihc.Dev.Stackage.Report
import Aihc.Dev.Stackage.Snapshot
import Aihc.Hackage.Cabal (buildContextFor)
import Aihc.Hackage.Package (Arch (..), OS (..), mkFlagAssignment, mkPackageName, parsePackageDescription, unPackageName)
import Aihc.Native (Amd64Level (..), NativeTarget (..))
import Aihc.Parser (ParserConfig (..), defaultConfig, parseModule)
import Aihc.Parser.Syntax (Extension (..))
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace (..))
import Control.Concurrent.MVar (modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Exception (try)
import Control.Monad (when)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (createDirectoryIfMissing, renameDirectory)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (ioeGetErrorString)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

stackageTests :: TestTree
stackageTests =
  testGroup
    "stackage"
    [ -- Defect: the parent starts the measured process again after a
      -- failure, and the units of the open package count two times.
      testCase "a package that starts again counts one time" $ do
        let cost = UnitCost 9 1 1 8 1 2 3 7 1 2 6 5 1 4 2 1
            setup = mempty {costResolve = 5, costResolvePackage = 5}
            unit = UnitFinished "a-1" "A" 1 100 10 cost
            record = mempty {costResolve = 2, costResolvePackage = 2}
            coverage = summarizeEvents [PackageStarted "a-1", PackagePrepared "a-1" setup, unit, UnitStarted PhaseResolve "a-1" "B", PackageStarted "a-1", PackagePrepared "a-1" setup, unit, UnitSkipped "a-1" 1 "known failure", PackageFinished "a-1" record]
        assertEqual "bytes" 100 (coverageBytes coverage)
        assertEqual "cost" (cost <> setup <> record) (coverageCost coverage)
        assertEqual "left out" (Map.fromList [("known failure", 1)]) (coverageSkipped coverage),
      -- Defect: the total adds the parts of a phase again.
      testCase "the total contains each part of a phase one time" $ do
        let second = 1000000000
            cost = UnitCost (10 * second) second second (20 * second) second (2 * second) (3 * second) (30 * second) (4 * second) (5 * second) (40 * second) (50 * second) (6 * second) (60 * second) (7 * second) (8 * second)
            report = renderReport PhaseCodegen [] (summarizeEvents [PackageStarted "a-1", UnitFinished "a-1" "A" 1 100 10 cost]) 1 0
        assertEqual "total" [["all", "210.00"]] [take 2 columns | columns@("all" : _) <- map T.words report],
      -- Defect: a column of the index moves, and a run reads a module with
      -- the extensions or the boot file of a different module.
      testCase "the index keeps the data of a package" $ do
        let modu = CorpusModule "A.B" "src/A/B.hs" "/text/0.hs" (Just ("/text/0.hs-boot", [CPP])) 12 3 [LambdaCase, MagicHash] True False
            package =
              CorpusPackage
                { corpusName = "a-b",
                  corpusVersion = "1.2",
                  corpusDependencies = ["aihc-prim", "c"],
                  corpusAbsent = ["d"],
                  corpusQuoteLibraryBelow = True,
                  corpusExposed = ["A.B", "R"],
                  corpusReexports = Map.fromList [("R", ("c-1", "C"))],
                  corpusAliases = Map.fromList [("L", "A.B")],
                  corpusMixins = [("c", HidingRenaming ["C"]), ("c", ModuleRenaming [("C", "D"), ("E", "E")]), ("e", DefaultRenaming)],
                  corpusModules = [modu, modu {corpusModuleName = "A.C", corpusModuleBoot = Nothing, corpusModuleExtensions = []}],
                  corpusProblems = [CorpusProblem (Just "A.D") "no parse", CorpusProblem Nothing "no source"]
                }
        assertEqual "package" [package, package] (parseCorpus (renderCorpusPackage package <> renderCorpusPackage package)),
      -- Defect: the index has absolute paths, and a copy of the corpus on a
      -- different machine reads files that are not there.
      testCase "a corpus operates in a different directory" . withSystemTempDirectory "stackage" $ \state -> do
        let old = statePaths (state </> "old")
            new = statePaths (state </> "new")
            textOf paths = stateText paths </> "a-1" </> "0.hs"
            package paths = CorpusPackage "a" "1" [] [] False [] Map.empty Map.empty [] [CorpusModule "A" "A.hs" (textOf paths) (Just (textOf paths <> "-boot", [])) 1 1 [] False False] []
        createDirectoryIfMissing True (stateRoot old)
        replaceCorpus old (pure ((), [package old]))
        renameDirectory (stateRoot old) (stateRoot new)
        found <- readCorpus (stateIndex new)
        assertEqual "packages" [package new] found,
      -- Defect: a package selects a dependency that the snapshot does not
      -- have, although a different flag assignment does not need it. Then
      -- each package above it is blocked.
      testCase "the plan selects the flag whose dependencies are in the snapshot" $ do
        let cabal name body = either error id (parsePackageDescription (TE.encodeUtf8 (T.unlines (["cabal-version: 2.4", "name: " <> name, "version: 1"] <> body))))
            packages =
              Map.fromList
                [ (mkPackageName "top", cabal "top" ["flag new", "  default: True", "library", "  if flag(new)", "    build-depends: absent", "  else", "    build-depends: below"]),
                  (mkPackageName "below", cabal "below" ["library"])
                ]
            planned = planSnapshot (Linux, X86_64) Set.empty Map.empty packages
        assertEqual
          "the packages in dependency order, with their dependencies"
          [("below", []), ("top", ["below"])]
          [(unPackageName (plannedPackageName package), map unPackageName (plannedPackageDependencies package)) | package <- planned]
        assertEqual "the absent packages" [["aihc-prim"], ["aihc-prim"]] [map unPackageName (plannedPackageAbsent package) | package <- planned],
      -- Defect: a package stays in the corpus although a package below it
      -- is not there, and then all its modules fail.
      testCase "a package leaves the corpus with the packages above it" $ do
        let package name below = PlannedPackage (mkPackageName name) (mkFlagAssignment []) Set.empty (map mkPackageName below) []
            planned = [package "low" [], package "plugin-user" ["low"], package "middle" ["plugin-user"], package "top" ["low", "middle"], package "other" ["low"]]
            (kept, gone) = withoutPackages (Set.fromList [mkPackageName "plugin-user", mkPackageName "unknown"]) planned
        assertEqual "the packages that stay" ["low", "other"] (map (unPackageName . plannedPackageName) kept)
        assertEqual "the packages that leave" ["middle", "plugin-user", "top"] (map unPackageName (Set.toAscList gone)),
      -- Defects: a package that needs the library ghc stays in the corpus, or
      -- a failure of the network removes packages from the corpus.
      testCase "finds the packages that need a package outside the snapshot" $ do
        let package name absent = PlannedPackage (mkPackageName name) (mkFlagAssignment []) Set.empty [] (map mkPackageName absent)
            inSnapshot = Set.fromList (map mkPackageName ["plugin", "no-cabal-file", "other"])
        assertEqual
          "the packages that leave"
          ["plugin"]
          (map unPackageName (Set.toAscList (needsAbsentPackage inSnapshot [package "plugin" ["ghc"], package "other" ["no-cabal-file"]]))),
      -- Defects: a package stays in the corpus without the modules that its
      -- Setup.hs makes, and then the modules above it fail. Or a package
      -- that compiles without its Setup.hs leaves the corpus.
      testCase "finds the modules that only a custom setup makes" $ do
        let made buildType present =
              either
                (assertFailure . show)
                (\description -> pure (setupModules (buildContextFor Linux X86_64) description present))
                (parsePackageDescription (TE.encodeUtf8 (T.unlines ["cabal-version: 2.0", "name: p", "version: 1", "build-type: " <> buildType, "custom-setup", "  setup-depends: base", "library", "  exposed-modules: A, B, C, Paths_p", "  other-modules: Hidden", "  autogen-modules: B, C, Hidden, Paths_p", "  if os(windows)", "    autogen-modules: W"])))
        made "Custom" ["A", "C"] >>= assertEqual "a module with no file" ["B"]
        made "Custom" ["A", "B", "C"] >>= assertEqual "all modules have a file" []
        made "Configure" ["A"] >>= assertEqual "a configure script makes the modules" [],
      -- Defects: a flat module uses a constructor that its module hides, or
      -- the new export makes a name of a different module ambiguous.
      testCase "a hidden name is an export, and an open import hides it if necessary" $ do
        let hidden = Map.fromList [("M", Set.fromList [GlobalName text (PackageId "p-1") "M" ResolutionNamespaceTerm | text <- ["Hidden", "+++", "hash#"]] <> Set.singleton (GlobalName "Kind" (PackageId "p-1") "M" ResolutionNamespaceType))]
            change source = applyHiddenNames [] hidden hidden (snd (parseModule defaultConfig {parserExtensions = [PackageImports]} source)) source
        assertEqual
          "the module of the names"
          "module M ((+++), data Hidden, type Kind, hash#, T (..)) where\ndata T = Shown\ndata H = Hidden\ntype Kind = ()\n(+++) = hash# ()\n"
          (change "module M (T (..)) where\ndata T = Shown\ndata H = Hidden\ntype Kind = ()\n(+++) = hash# ()\n")
        -- Defect: an old release has the names in a different module, and its
        -- module M does not compile with the new exports.
        assertEqual
          "a module that does not have the names"
          "module M (module L) where\nimport L\n"
          (change "module M (module L) where\nimport L\n")
        assertEqual
          "the module that imports"
          "module N where\nimport M hiding (data Hidden)\nimport qualified M as Q\nimport \"q\" M\nimport M (T)\ndata N = Hidden\n"
          (change "module N where\nimport M\nimport qualified M as Q\nimport \"q\" M\nimport M (T)\ndata N = Hidden\n")
        assertEqual
          "the module that exports its imports, without MagicHash"
          "module N (module M) where\nimport M hiding ((+++), data Hidden, type Kind)\n"
          (change "module N (module M) where\nimport M\n"),
      -- Defects: a preparation on macOS changes the downloaded Linux corpus,
      -- or a Linux host puts the same corpus in two directories.
      testCase "the corpus is for AMD64 Linux on each host" $ do
        let made host = either (const Nothing) Just . preparationTarget (Just host)
            portable = LinuxAmd64 Amd64Portable
        assertEqual "the targets" [Nothing, Just portable, Just AppleArm64] [made AppleArm64 Nothing, made portable Nothing, made portable (Just AppleArm64)]
        assertEqual "the directories" ["", "", "-arm64-macos-apple"] (map targetSuffix [Nothing, Just portable, Just AppleArm64]),
      -- Defects: a measured run starts a preparation, which runs configure
      -- scripts. Or it changes the files of a different run. Or it reads
      -- the text of a preparation that stopped.
      testCase "a measured run needs a complete corpus that no other command uses" . withSystemTempDirectory "stackage" $ \state -> do
        let paths = statePaths (state </> "lts-1.0")
            options = StackageOptions {stackageAction = StackageMeasure PhaseParse, stackageSnapshot = "lts-1.0", stackageState = state, stackageTimeout = 1, stackageUnitTimeout = 1, stackageRetryFailures = False, stackageFlatten = False, stackageHiddenNames = Nothing, stackageFlattenTimeout = 1, stackageFlattenJobs = Nothing, stackagePackages = [], stackageSlowest = 0, stackageTarget = Nothing}
            stops message = do
              result <- try (runStackage options)
              let text = either ioeGetErrorString (const "no error") result
              assertBool text (message `isInfixOf` text)
        stops "is not prepared"
        createDirectoryIfMissing True (stateRoot paths)
        writeText (stateIndex paths) ""
        withStateLock paths (stops "command uses")
        stopped <- try (replaceCorpus paths (ioError (userError "stop"))) :: IO (Either IOError ())
        assertEqual "preparation" (Left "stop") (either (Left . ioeGetErrorString) Right stopped)
        stops "is not prepared",
      -- Defects: the corpus keeps the flat text of a package whose patch
      -- changed, or uses flat text with --no-flatten.
      testCase "the corpus uses only the flat text of the same patches" . withSystemTempDirectory "stackage" $ \state -> do
        let paths = statePaths state
            options flatten = PrepareOptions {prepareTarget = LinuxAmd64 Amd64Modern, prepareFlatten = flatten, prepareHiddenNames = Nothing, prepareFlattenSeconds = 1, prepareFlattenJobs = 1, prepareRetry = False}
        createDirectoryIfMissing True (stateFlat paths </> "a-1")
        writeText (stateFlat paths </> "a-1" </> ".aihc-patches") "patches 12\n"
        found <- sequence [hasFlatText (options flatten) paths "a-1" patches | (flatten, patches) <- [(True, Just "12"), (True, Just "34"), (True, Nothing), (False, Just "12")]]
        assertEqual "used" [True, False, False, False] found,
      -- Defect: a package that failed with an old compiler stays a failure,
      -- although the new compiler can flatten it.
      testCase "a failure counts only for the same compiler and the same patches" . withSystemTempDirectory "stackage" $ \state -> do
        let paths = statePaths state
            options retry = PrepareOptions {prepareTarget = LinuxAmd64 Amd64Modern, prepareFlatten = True, prepareHiddenNames = Nothing, prepareFlattenSeconds = 1, prepareFlattenJobs = 1, prepareRetry = retry}
        createDirectoryIfMissing True (takeDirectory (flattenFailedPath paths "a-1"))
        writeText (flattenFailedPath paths "a-1") ("failed\n" <> failureRecord "old" (Just "12"))
        -- A record of a version that did not store the compiler.
        writeText (flattenFailedPath paths "b-1") "failed\npatches 12\n"
        found <- sequence [flattenedBefore (options retry) paths compiler package (Just patches) | (retry, compiler, package, patches) <- [(False, "old", "a-1", "12"), (False, "new", "a-1", "12"), (False, "old", "a-1", "34"), (True, "old", "a-1", "12"), (False, "old", "b-1", "12")]]
        assertEqual "results" [Just False, Nothing, Nothing, Nothing, Nothing] found,
      -- Defects: two builds compile the same dependency at the same time, or
      -- a build waits for a dependency that is in the store. The first build
      -- ends only after the third, which needs a stored dependency. Thus the
      -- third must start before the second.
      testCase "a build waits for a dependency that a different build compiles" $ do
        ended <- newMVar []
        thirdEnded <- newEmptyMVar
        runBuilds 2 [(Set.fromList ["shared", "old"], "first"), (Set.fromList ["shared"], "second"), (Set.fromList ["old" :: String], "third")] $ \stored item -> do
          when (item == "first") (stored (Set.fromList ["old"]))
          when (item == "first") (readMVar thirdEnded)
          modifyMVar_ ended (pure . (item :))
          when (item == "third") (putMVar thirdEnded ())
        order <- readMVar ended
        assertEqual "the order of the ends" ["third", "first", "second" :: String] (reverse order)
    ]
