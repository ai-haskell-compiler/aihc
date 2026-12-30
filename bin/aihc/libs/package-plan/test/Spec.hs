module Main (main) where

import Aihc.Cabal (Package, packageVersion)
import Aihc.Hackage.Cabal (FileInfo (..))
import Aihc.Hackage.Cache (HackageCache (..), hackageCacheUnder)
import Aihc.Hackage.Fetch (hackageSourceFor, newOfflineHackageSource)
import Aihc.Hackage.Source (HackageSource (..))
import Aihc.Hackage.Package
  ( Arch (..),
    OS (..),
    PackageName,
    Version,
    VersionRange,
    anyVersion,
    mkFlagAssignment,
    mkFlagName,
    mkPackageName,
    parsePackageDescription,
    parseVersionRangeString,
    parseVersionString,
    showVersion,
    unFlagAssignment,
    unFlagName,
    unPackageName,
  )
import Aihc.Hackage.Query (HackageQueries, QueryOptions (..), defaultQueryOptions, newHackageQueries, queriesCache)
import Aihc.Hackage.Unlit (LayoutChecks (..))
import Aihc.PackagePlan
import Aihc.PackagePlan.Incompatibility
import Aihc.PackagePlan.Lock
import Aihc.PackagePlan.Project
import Aihc.PackagePlan.Solver
import Aihc.PackagePlan.Source (ParsedInterfaceFile (..), bootFileInfo, parseInterfaceBytes)
import Aihc.Parser.Syntax (ImportDecl (..), Module (..))
import Control.Concurrent (myThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, bracket, onException, try)
import Control.Monad (forM_, void)
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Either (fromLeft, isRight)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text qualified as T
import Hedgehog (Gen, Property, annotate, assert, cover, forAll, property, success, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main =
  defaultMain . testGroup "aihc-package-plan" $
    [ testCase "flips an automatic flag when its default branch cannot be satisfied" test_flipsFlagUnderConflict,
      testCase "turns off an automatic flag that needs a missing pkg-config module" test_pkgConfigFlag,
      testCase "rejects a version whose library is not buildable on the target" test_rejectsUnbuildableLibrary,
      testCase "ignores the version range of a ghc-prim dependency" test_ignoresGhcPrimRange,
      testCase "obeys the core library ranges when a plan obeys them" test_obeysUnboundedRangesFirst,
      testCase "backtracks to an older version when the newest conflicts" test_backtracksOnVersionConflict,
      testCase "backjumps past choices a failure does not blame" test_backjumpsPastIrrelevantChoices,
      testCase "learns a conflict once under a chain of dependents" test_learnsConflictUnderDependentChain,
      testCase "keeps the default of a flag after a backjump past its package" test_flagKeepsDefaultAfterBackjump,
      testCase "plans the dependencies of a sub-library that a different package uses" test_subLibraryOfOtherPackage,
      testCase "tries deprecated versions last" test_deprecatedLast,
      testCase "keeps the preferred version of a lock" test_prefersLockedVersion,
      testCase "maps boot library names to their standins" test_aliasesBootLibraries,
      testCase "plans ghc-experimental from its standin without Hackage" test_plansGhcExperimentalStandin,
      testCase "maps the package of a boot library import to its standin" test_aliasesImportPackages,
      testCase "keeps the CPP lines of a literate source" test_literateSourceKeepsCppLines,
      testCase "finds the boot file beside the source of a preprocessed module" test_preprocessedModuleBootFile,
      testCase "reads the code blocks of a literate source" test_literateSourceCodeBlocks,
      testCase "runs CPP on a .cpphs source without the CPP extension" test_cpphsSourceRunsCpp,
      testCase "explains a failed solve" test_explainsFailure,
      testCase "reports an unknown package" test_reportsUnknownPackage,
      testCase "reports a package that aihc cannot build and does not use older releases" test_reportsUnsupportedPackage,
      testCase "applies version and flag constraints" test_appliesConstraints,
      testCase "finds a known incompatibility and its fix" test_findsKnownIncompatibility,
      testCase "only searches flags that guard build-depends" test_searchableFlags,
      testCase "round-trips the lock file" test_lockRoundTrip,
      testCase "reads the flags of a lock in the JSON format 1" test_readsJsonLock,
      testCase "verifies a lock against the roots" test_verifiesLock,
      testCase "parses constraint arguments" test_parsesConstraints,
      testCase "plans local packages and honours a lock" test_plansLocalPackages,
      testCase "plans the build tools of a library for the host" test_plansBuildTools,
      testCase "plans an executable of a local root as a tool of its test suite" test_plansOwnExecutableTool,
      testCase "refuses a plan with a package that has known defects" test_refusesKnownBadPackage,
      testCase "package lock fixtures" test_packageLockFixtures,
      testCase "patches of a Hackage release" test_releasePatches,
      testCase "parses a project file" test_parsesProjectFile,
      testCase "plans the packages and targets of a project" test_plansProject,
      testCase "plans each component of a project package with tests: True" test_plansWholeProjectPackages,
      testCase "installs only the selected components of a whole project package" test_installsSelectedComponents,
      testCase "plans a project package that a root depends on as its library" test_plansWholeProjectDependency,
      testCase "ignores the core library ranges only with flexible core libraries" test_coreLibsMode,
      testCase "stops the background questions when the plan fails" test_stopsBackgroundQuestions,
      testProperty "finds a plan exactly when one exists" prop_solvesExactlyWhenPlanExists
    ]

-- | One version of a package in a generated universe. The flag, when
-- there is one, is automatic and guards the dependencies of its two
-- branches.
data SmallVersion = SmallVersion
  { smallName :: String,
    smallVersion :: Int,
    smallDeprecated :: Bool,
    smallDependencies :: [(String, [Int])],
    smallFlag :: Maybe (Bool, [(String, [Int])], [(String, [Int])])
  }
  deriving (Show)

smallVersionNumbers :: [Int]
smallVersionNumbers = [1, 2, 3]

-- | A universe of at most four packages beside the root, each with some
-- of three versions. Every version depends on any of the other packages
-- in any set of versions, the empty set included, and may have a flag
-- with dependencies in each branch. The generator leaves out a dependency
-- of a package on itself, which the solver drops, and a package with no
-- version, which the solver treats as unknown; both are tested on their
-- own.
genUniverse :: Gen [SmallVersion]
genUniverse = do
  names <- flip take ["a", "b", "c", "d"] <$> Gen.int (Range.linear 1 4)
  root <- genVersion names "root" 0
  others <- concat <$> mapM (\name -> Gen.subsequence smallVersionNumbers >>= \versions -> mapM (genVersion names name) (if null versions then [1] else versions)) names
  pure (root : others)
  where
    genVersion names name number = do
      deprecated <- Gen.bool
      always <- genDependencies names name
      flag <- Gen.frequency [(2, pure Nothing), (1, Just <$> ((,,) <$> Gen.bool <*> genDependencies names name <*> genDependencies names name))]
      pure (SmallVersion name number deprecated always flag)
    genDependencies names name =
      concat <$> mapM (\other -> Gen.frequency [(1, pure []), (1, (\versions -> [(other, versions)]) <$> Gen.subsequence smallVersionNumbers)]) (filter (/= name) names)

smallUniverse :: [SmallVersion] -> Universe
smallUniverse versions =
  universe
    [ (smallName small, smallVersionText (smallVersion small), smallDeprecated small, if smallName small == "root" then local else hackage, smallCabal small)
    | small <- versions
    ]

smallVersionText :: Int -> String
smallVersionText 0 = "0.1"
smallVersionText number = show number <> ".0"

smallCabal :: SmallVersion -> String
smallCabal small =
  cabalFile
    (smallName small)
    (smallVersionText (smallVersion small))
    (maybe [] (\(def, _, _) -> ["flag f", "  default: " <> show def, "  manual: False"]) (smallFlag small))
    ( dependsLine (smallDependencies small)
        <> case smallFlag small of
          Nothing -> []
          Just (_, whenOn, whenOff) ->
            [line | not (null whenOn), line <- "if flag(f)" : map ("  " <>) (dependsLine whenOn)]
              <> [line | not (null whenOff), line <- "if !flag(f)" : map ("  " <>) (dependsLine whenOff)]
    )
  where
    dependsLine deps = ["build-depends: " <> intercalate ", " [name <> " " <> smallRange versions | (name, versions) <- deps] | not (null deps)]
    smallRange [] = "<1"
    smallRange versions = intercalate " || " ["==" <> smallVersionText number | number <- versions]

-- | Whether some choice of a version and a flag value for each package,
-- or of leaving it out, satisfies every dependency.
smallPlanExists :: [SmallVersion] -> Bool
smallPlanExists versions = any consistent choices
  where
    names = Map.keys (Map.fromList [(smallName small, ()) | small <- versions, smallName small /= "root"])
    choices =
      sequence
        ( [Just ("root", number, flag) | SmallVersion "root" number _ _ _ <- versions, flag <- [False, True]]
            : [Nothing : [Just (name, smallVersion small, flag) | small <- versions, smallName small == name, flag <- [False, True]] | name <- names]
        )
    consistent choice = all (satisfied (Map.fromList [(name, number) | Just (name, number, _) <- choice])) choice
    satisfied present (Just (name, number, flag)) =
      case [small | small <- versions, smallName small == name, smallVersion small == number] of
        small : _ -> all (\(dependency, allowed) -> maybe False (`elem` allowed) (Map.lookup dependency present)) (dependenciesUnder small flag)
        [] -> False
    satisfied _ Nothing = True
    dependenciesUnder small flag =
      smallDependencies small <> maybe [] (\(_, whenOn, whenOff) -> if flag then whenOn else whenOff) (smallFlag small)

-- | The solver finds a plan exactly when a search over every combination
-- finds one, and a plan it finds passes 'verifySolution'.
prop_solvesExactlyWhenPlanExists :: Property
prop_solvesExactlyWhenPlanExists = property $ do
  small <- forAll genUniverse
  let packages = smallUniverse small
      config = configFor ["root"]
      solved = solveWith packages config
  annotate (either renderSolveFailure (show . chosen) solved)
  cover 20 (fromString "a plan exists") (smallPlanExists small)
  cover 20 (fromString "no plan exists") (not (smallPlanExists small))
  cover 20 (fromString "a flag is searched") (any (maybe False (\(_, whenOn, whenOff) -> not (null whenOn && null whenOff)) . smallFlag) small)
  isRight solved === smallPlanExists small
  case solved of
    Left _ -> success
    Right solution -> do
      let recorded = Map.map (\assignment -> (assignmentVersion assignment, Nothing, assignmentFlags assignment)) solution
          verified = runIdentity (verifySolution (inputsFor packages) config recorded)
      annotate (fromLeft "verified" verified)
      assert (isRight verified)

-- | Ask nothing of Hackage: the tests answer from a cache they write
-- themselves under the directory, so they neither reach the network nor
-- read the cache of the machine they run on.
offlineQueries :: FilePath -> QueryOptions
offlineQueries directory = (defaultQueryOptions (testCache directory)) {queryAllowNetwork = False, queryVerbose = False}

-- | The Hackage cache of a test, under its temporary directory.
testCache :: FilePath -> HackageCache
testCache directory = hackageCacheUnder (directory </> "cache")

-- | A pure package universe: every candidate with its cabal file.
type Universe = Map.Map PackageName [(Candidate, String)]

universe :: [(String, String, Bool, CandidateSource, String)] -> Universe
universe entries =
  Map.fromListWith
    (flip (<>))
    [ (mkPackageName name, [(Candidate (mkPackageName name) (version versionText) Nothing deprecated source, cabal)])
    | (name, versionText, deprecated, source, cabal) <- entries
    ]

version :: String -> Version
version text = fromMaybe (error ("invalid test version " <> text)) (parseVersionString text)

range :: String -> VersionRange
range text = fromMaybe (error ("invalid test range " <> text)) (parseVersionRangeString text)

parseCabal :: String -> Package
parseCabal source =
  case parsePackageDescription (BSC.pack source) of
    Right parsed -> parsed
    Left err -> error ("failed to parse test cabal file: " <> err)

-- Every release in a universe is at revision zero, as the first upload of
-- a release is. A candidate reads the revision a preference names, the way
-- the Hackage candidates do, so that a lock file naming one is honoured.
inputsFor :: Universe -> SolverInputs Identity
inputsFor packages =
  SolverInputs
    { inputsCandidates = \name preference ->
        Identity
          [ candidate {candidateRevision = revisionFor preference candidate}
          | candidate <- map fst (Map.findWithDefault [] name packages)
          ],
      inputsPinnedCandidates = \name wanted revision ->
        Identity
          [ candidate {candidateRevision = revision}
          | candidate <- map fst (Map.findWithDefault [] name packages),
            candidateVersion candidate == wanted
          ],
      inputsDescription = \candidate ->
        Identity
          ( case [cabal | (known, cabal) <- Map.findWithDefault [] (candidateName candidate) packages, sameRelease known candidate] of
              cabal : _ -> (fromMaybe 0 (candidateRevision candidate), parseCabal cabal)
              [] -> error ("no cabal file for " <> show candidate)
          ),
      inputsPrefetch = \_ -> Identity (),
      inputsPrefetchDescriptions = \_ -> Identity ()
    }
  where
    revisionFor preference candidate =
      case preference of
        Just wanted | preferredVersion wanted == candidateVersion candidate -> preferredRevision wanted
        _ -> Nothing

    sameRelease known candidate =
      candidateVersion known == candidateVersion candidate
        && candidateSource known == candidateSource candidate

configFor :: [String] -> SolverConfig
configFor roots =
  SolverConfig
    { configPlatform = (Linux, X86_64),
      configAliases = Map.fromList [(mkPackageName "base", mkPackageName "aihc-base")],
      configUnbounded = Set.empty,
      configConstraints = [],
      configPreferences = Map.empty,
      configRoots = Map.fromList [(mkPackageName root, noStanzas) | root <- roots],
      configGoals = [],
      configUnsupported = Map.empty,
      configPkgConfigModules = Nothing,
      configSubLibraries = mempty,
      configMaxConflicts = 100
    }

solveWith :: Universe -> SolverConfig -> Either SolveFailure Solution
solveWith packages config = runIdentity (solve (inputsFor packages) config)

cabalFile :: String -> String -> [String] -> [String] -> String
cabalFile name versionText flags library =
  unlines
    ( [ "cabal-version: 3.0",
        "name: " <> name,
        "version: " <> versionText,
        "build-type: Simple"
      ]
        <> flags
        <> ["library", "  default-language: Haskell2010"]
        <> map ("  " <>) library
    )

core :: CandidateSource
core = CandidateCore "/core/aihc-base"

hackage :: CandidateSource
hackage = CandidateHackage

local :: CandidateSource
local = CandidateLocal "/work/root"

baseEntry :: (String, String, Bool, CandidateSource, String)
baseEntry = ("aihc-base", "4.21.2.0", False, core, cabalFile "aihc-base" "4.21.2.0" [] [])

chosen :: Solution -> [(String, String)]
chosen solution = [(unPackageName name, showVersion (assignmentVersion assignment)) | (name, assignment) <- Map.toAscList solution]

flagsOf :: Solution -> String -> [(String, Bool)]
flagsOf solution name =
  [(unFlagName flag, value) | (flag, value) <- unFlagAssignment (assignmentFlags (solution Map.! mkPackageName name))]

expectSolution :: Either SolveFailure Solution -> IO Solution
expectSolution = either (assertFailure . renderSolveFailure) pure

-- The unix and filepath case from the design: the default branch of
-- unix's automatic os-string flag needs filepath below 1.5, the root needs
-- 1.5 or newer, and flipping the flag adds os-string instead.
test_flipsFlagUnderConflict :: Assertion
test_flipsFlagUnderConflict = do
  let packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, unix, filepath >=1.5"]),
            ( "unix",
              "2.8.8.0",
              False,
              hackage,
              cabalFile
                "unix"
                "2.8.8.0"
                ["flag os-string", "  default: False", "  manual: False"]
                [ "build-depends: base",
                  "if flag(os-string)",
                  "  build-depends: os-string >=2.0.0",
                  "else",
                  "  build-depends: filepath >=1.4.100.0 && <1.5.0.0"
                ]
            ),
            ("filepath", "1.5.5.0", False, hackage, cabalFile "filepath" "1.5.5.0" [] ["build-depends: base"]),
            ("filepath", "1.4.300.0", False, hackage, cabalFile "filepath" "1.4.300.0" [] ["build-depends: base"]),
            ("os-string", "2.0.11", False, hackage, cabalFile "os-string" "2.0.11" [] ["build-depends: base"])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual
    "chosen versions"
    [("aihc-base", "4.21.2.0"), ("filepath", "1.5.5.0"), ("os-string", "2.0.11"), ("root", "0.1"), ("unix", "2.8.8.0")]
    (chosen solution)
  assertEqual "unix flips os-string" [("os-string", True)] (flagsOf solution "unix")
  assertEqual "filepath has no decided flags" [] (flagsOf solution "filepath")
  assertEqual "the root is local" (CandidateLocal "/work/root") (assignmentSource (solution Map.! mkPackageName "root"))

-- The zlib case: the automatic flag pkg-config is on by default and
-- selects pkgconfig-depends: zlib. The other branch links the library with
-- extra-libraries. When the host has no zlib module, cabal-install selects
-- the other branch, so the solver does that too. A missing module only
-- changes the first value: when the other branch cannot be satisfied, the
-- plan keeps the default.
test_pkgConfigFlag :: Assertion
test_pkgConfigFlag = do
  let packages otherBranch =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, zlib"]),
            ( "zlib",
              "0.7.1.1",
              False,
              hackage,
              cabalFile
                "zlib"
                "0.7.1.1"
                ["flag pkg-config", "  default: True", "  manual: False"]
                ( [ "build-depends: base",
                    "if flag(pkg-config)",
                    "  pkgconfig-depends: zlib",
                    "else",
                    "  extra-libraries: z"
                  ]
                    <> ["  build-depends: " <> dependency | Just dependency <- [otherBranch]]
                )
            )
          ]
      withModules modules = (configFor ["root"]) {configPkgConfigModules = Just (Set.fromList modules)}
  missing <- expectSolution (solveWith (packages Nothing) (withModules []))
  assertEqual "the flag selects the branch without the module" [("pkg-config", False)] (flagsOf missing "zlib")
  present <- expectSolution (solveWith (packages Nothing) (withModules ["zlib"]))
  assertEqual "the flag keeps its default" [] (flagsOf present "zlib")
  blocked <- expectSolution (solveWith (packages (Just "unknown-package")) (withModules []))
  assertEqual "the other branch cannot be satisfied" [("pkg-config", True)] (flagsOf blocked "zlib")

-- The store case: store-0.2.1.2 has "buildable: False" on each
-- architecture other than x86. A dependency on that version gives a library
-- without modules. Thus the solver must select an older version whose
-- library is buildable on the target.
test_rejectsUnbuildableLibrary :: Assertion
test_rejectsUnbuildableLibrary = do
  let packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, store"]),
            ("store", "0.1", False, hackage, cabalFile "store" "0.1" [] ["build-depends: base"]),
            ("store", "0.2", False, hackage, cabalFile "store" "0.2" [] ["build-depends: base", "if arch(x86_64)", "  buildable: False"])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "chosen versions" [("aihc-base", "4.21.2.0"), ("root", "0.1"), ("store", "0.1")] (chosen solution)

-- The ghc-bignum case: ghc-bignum-1.3 needs ghc-prim below 0.10, and
-- aihc-prim is 0.13.0. Each ghc-prim dependency is a dependency on
-- aihc-prim, whatever its range.
test_ignoresGhcPrimRange :: Assertion
test_ignoresGhcPrimRange = do
  let packages =
        universe
          [ baseEntry,
            ("aihc-prim", "0.13.0", False, core, cabalFile "aihc-prim" "0.13.0" [] []),
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, ghc-prim >= 0.5.1.0 && < 0.10"])
          ]
      config = (configFor ["root"]) {configAliases = Map.fromList [(mkPackageName "base", mkPackageName "aihc-base"), (mkPackageName "ghc-prim", mkPackageName "aihc-prim")]}
  solution <- expectSolution (solveWith packages config)
  assertEqual "chosen versions" [("aihc-base", "4.21.2.0"), ("aihc-prim", "0.13.0"), ("root", "0.1")] (chosen solution)

-- The wai-extra case: the newest json needs clock below 2, and only an
-- old json that needs base below 4.9 accepts clock 2. clock has fewer
-- versions than json, so the solver decides clock first. When the solver
-- ignores the base ranges, it takes clock 2 and then the old json,
-- although the newest json with clock 1 obeys each range.
test_obeysUnboundedRangesFirst :: Assertion
test_obeysUnboundedRangesFirst = do
  let json versionText library = ("json", versionText, False, hackage, cabalFile "json" versionText [] library)
      packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, json, clock"]),
            ("clock", "1.0", False, hackage, cabalFile "clock" "1.0" [] ["build-depends: base"]),
            ("clock", "2.0", False, hackage, cabalFile "clock" "2.0" [] ["build-depends: base"]),
            json "0.8" ["build-depends: base >=4.5 && <4.9, clock >=1"],
            json "0.9" ["build-depends: base >=4.5 && <4.9, clock >=1"],
            json "2.3" ["build-depends: base >=4.12 && <5, clock <2"]
          ]
      config = (configFor ["root"]) {configUnbounded = Set.singleton (mkPackageName "aihc-base")}
  solution <- expectSolution (solveWith packages config)
  assertEqual "chosen versions" [("aihc-base", "4.21.2.0"), ("clock", "1.0"), ("json", "2.3"), ("root", "0.1")] (chosen solution)

-- The process case: the root's automatic os-string flag defaults to off,
-- its default branch pins filepath below 1.5, and directory needs 1.5 or
-- newer, so the whole default branch is doomed. directory has the most
-- candidates, so it is decided last, below two packages that have nothing
-- to do with the conflict. Chronological backtracking re-derives the same
-- directory failure once per pair of those irrelevant versions. The
-- conflict must go straight back to the flag; the 100-conflict budget of
-- "configFor" is the test.
test_backjumpsPastIrrelevantChoices :: Assertion
test_backjumpsPastIrrelevantChoices = do
  let noise name index =
        (name, show index <> ".0", False, hackage, cabalFile name (show index <> ".0") [] ["build-depends: base"])
      directoryEntry index =
        ("directory", "1.3." <> show index, False, hackage, cabalFile "directory" ("1.3." <> show index) [] ["build-depends: base, filepath >=1.5"])
      packages =
        universe
          ( [ baseEntry,
              ( "root",
                "0.1",
                False,
                local,
                cabalFile
                  "root"
                  "0.1"
                  ["flag os-string", "  default: False", "  manual: False"]
                  [ "build-depends: base, directory, noise-a, noise-b",
                    "if flag(os-string)",
                    "  build-depends: filepath >=1.5.0.0",
                    "else",
                    "  build-depends: filepath >=1.4.100.0 && <1.5.0.0"
                  ]
              ),
              ("filepath", "1.5.5.0", False, hackage, cabalFile "filepath" "1.5.5.0" [] ["build-depends: base"]),
              ("filepath", "1.4.300.0", False, hackage, cabalFile "filepath" "1.4.300.0" [] ["build-depends: base"])
            ]
              <> map (noise "noise-a") [1 .. 10 :: Int]
              <> map (noise "noise-b") [1 .. 10 :: Int]
              <> map directoryEntry [1 .. 12 :: Int]
          )
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual
    "chosen versions"
    [ ("aihc-base", "4.21.2.0"),
      ("directory", "1.3.12"),
      ("filepath", "1.5.5.0"),
      ("noise-a", "10.0"),
      ("noise-b", "10.0"),
      ("root", "0.1")
    ]
    (chosen solution)
  assertEqual "the root flips os-string" [("os-string", True)] (flagsOf solution "root")

-- The pandoc case, reduced. The root has an automatic flag f, on by
-- default, that pulls in the chain c3 -> c2 -> c1 -> t, and the root also
-- needs the leaf l. Every version of t needs s, and every version of s
-- needs l at 1, but l has two versions and the newest is 2. Each package
-- of the chain has ten versions, and each of them is a dependent of the
-- next, so a search that returns to the most recent blamed choice tries
-- the chain combinations one by one before it reaches l. The 100-conflict
-- budget of "configFor" is the test. A solver that keeps what it learns
-- finds the plan with l at 1 directly.
test_learnsConflictUnderDependentChain :: Assertion
test_learnsConflictUnderDependentChain = do
  let chain name next =
        [ (name, show index <> ".0", False, hackage, cabalFile name (show index <> ".0") [] ["build-depends: base, " <> next])
        | index <- [1 .. 10 :: Int]
        ]
      packages =
        universe
          ( [ baseEntry,
              ( "root",
                "0.1",
                False,
                local,
                cabalFile
                  "root"
                  "0.1"
                  ["flag f", "  default: True", "  manual: False"]
                  [ "build-depends: base, l",
                    "if flag(f)",
                    "  build-depends: c3"
                  ]
              ),
              ("l", "2.0", False, hackage, cabalFile "l" "2.0" [] ["build-depends: base"]),
              ("l", "1.0", False, hackage, cabalFile "l" "1.0" [] ["build-depends: base"]),
              ("s", "1.0", False, hackage, cabalFile "s" "1.0" [] ["build-depends: base, l ==1.0"])
            ]
              <> chain "c3" "c2"
              <> chain "c2" "c1"
              <> chain "c1" "t"
              <> [("t", show index <> ".0", False, hackage, cabalFile "t" (show index <> ".0") [] ["build-depends: base, s"]) | index <- [1 .. 3 :: Int]]
          )
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual
    "chosen versions"
    [ ("aihc-base", "4.21.2.0"),
      ("c1", "10.0"),
      ("c2", "10.0"),
      ("c3", "10.0"),
      ("l", "1.0"),
      ("root", "0.1"),
      ("s", "1.0"),
      ("t", "3.0")
    ]
    (chosen solution)
  assertEqual "the flag keeps its default" [("f", True)] (flagsOf solution "root")
  -- With l pinned at 2 the only way out is the flag.
  pinned <- expectSolution (solveWith packages (configFor ["root"]) {configConstraints = [ConstraintVersion (mkPackageName "l") (range "==2.0")]})
  assertEqual "the chain is dropped" [("aihc-base", "4.21.2.0"), ("l", "2.0"), ("root", "0.1")] (chosen pinned)
  assertEqual "the flag is turned off" [("f", False)] (flagsOf pinned "root")

-- The hakyll and citeproc case, reduced. p has an automatic flag f, off
-- by default, and decides before q. The newest q needs z at 1, and z 1
-- needs a package that does not exist. The conflict backjumps past the
-- decision of p, but the term of its flag stays. The flag must wait for
-- p and take its default again.
test_flagKeepsDefaultAfterBackjump :: Assertion
test_flagKeepsDefaultAfterBackjump = do
  let packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, p, q"]),
            ( "p",
              "1.0",
              False,
              hackage,
              cabalFile
                "p"
                "1.0"
                ["flag f", "  default: False", "  manual: False"]
                ["build-depends: base", "if flag(f)", "  build-depends: x"]
            ),
            ("x", "1.0", False, hackage, cabalFile "x" "1.0" [] ["build-depends: base"]),
            ("q", "1.0", False, hackage, cabalFile "q" "1.0" [] ["build-depends: base"]),
            ("q", "2.0", False, hackage, cabalFile "q" "2.0" [] ["build-depends: base, z ==1.0"]),
            ("z", "1.0", False, hackage, cabalFile "z" "1.0" [] ["build-depends: base, missing"]),
            ("z", "2.0", False, hackage, cabalFile "z" "2.0" [] ["build-depends: base"])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "chosen versions" [("aihc-base", "4.21.2.0"), ("p", "1.0"), ("q", "1.0"), ("root", "0.1")] (chosen solution)
  assertEqual "the flag keeps its default" [("f", False)] (flagsOf solution "p")

-- The newest a needs c at 1, but b needs c at 2, so a goes back a version.
test_backtracksOnVersionConflict :: Assertion
test_backtracksOnVersionConflict = do
  let packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: a, b"]),
            ("a", "2.0", False, hackage, cabalFile "a" "2.0" [] ["build-depends: c ==1.*"]),
            ("a", "1.0", False, hackage, cabalFile "a" "1.0" [] ["build-depends: c"]),
            ("b", "1.0", False, hackage, cabalFile "b" "1.0" [] ["build-depends: c ==2.*"]),
            ("c", "2.0", False, hackage, cabalFile "c" "2.0" [] []),
            ("c", "1.0", False, hackage, cabalFile "c" "1.0" [] [])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "chosen versions" [("a", "1.0"), ("b", "1.0"), ("c", "2.0"), ("root", "0.1")] (chosen solution)

-- A sub-library that only a different package uses is a part of the plan,
-- with its dependencies. A sub-library that no package uses is not.
test_subLibraryOfOtherPackage :: Assertion
test_subLibraryOfOtherPackage = do
  let subLibrary name dependency =
        ["library " <> name, "  visibility: public", "  default-language: Haskell2010", "  build-depends: " <> dependency]
      packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, CandidateLocal "/work/root", cabalFile "root" "0.1" [] ["build-depends: base, dep:used"]),
            ("dep", "1.0", False, hackage, cabalFile "dep" "1.0" (subLibrary "used" "x" <> subLibrary "unused" "y") ["build-depends: base"]),
            ("x", "1.0", False, hackage, cabalFile "x" "1.0" [] ["build-depends: base"]),
            ("y", "1.0", False, hackage, cabalFile "y" "1.0" [] ["build-depends: base"])
          ]
      config = configFor ["root"]
  solution <- expectSolution (solveWith packages config)
  assertEqual "chosen versions" [("aihc-base", "4.21.2.0"), ("dep", "1.0"), ("root", "0.1"), ("x", "1.0")] (chosen solution)
  let recorded = Map.map (\assignment -> (assignmentVersion assignment, Just (assignmentRevision assignment), assignmentFlags assignment)) solution
  assertEqual "the recorded plan is valid" (Right solution) (runIdentity (verifySolution (inputsFor packages) config recorded))

test_deprecatedLast :: Assertion
test_deprecatedLast = do
  let packages =
        universe
          [ ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: x"]),
            ("x", "2.0", True, hackage, cabalFile "x" "2.0" [] []),
            ("x", "1.0", False, hackage, cabalFile "x" "1.0" [] [])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "the non-deprecated version wins" [("root", "0.1"), ("x", "1.0")] (chosen solution)
  let onlyDeprecated = universe [("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: x"]), ("x", "2.0", True, hackage, cabalFile "x" "2.0" [] [])]
  deprecated <- expectSolution (solveWith onlyDeprecated (configFor ["root"]))
  assertEqual "a deprecated version is still a candidate" [("root", "0.1"), ("x", "2.0")] (chosen deprecated)

test_prefersLockedVersion :: Assertion
test_prefersLockedVersion = do
  let packages =
        universe
          [ ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: x"]),
            ("x", "2.0", False, hackage, cabalFile "x" "2.0" [] []),
            ("x", "1.0", False, hackage, cabalFile "x" "1.0" [] [])
          ]
      preferences = Map.fromList [(mkPackageName "x", Preference (version "1.0") (Just 0) (mkFlagAssignment []))]
  solution <- expectSolution (solveWith packages (configFor ["root"]) {configPreferences = preferences})
  assertEqual "the locked version is kept" [("root", "0.1"), ("x", "1.0")] (chosen solution)
  fresh <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "without the lock the newest wins" [("root", "0.1"), ("x", "2.0")] (chosen fresh)

test_aliasesBootLibraries :: Assertion
test_aliasesBootLibraries = do
  let packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base >=4.21 && <4.22"])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "base resolves to the standin" [("aihc-base", "4.21.2.0"), ("root", "0.1")] (chosen solution)
  assertEqual "the dependency is recorded under the standin" [mkPackageName "aihc-base"] (Map.keys (assignmentDependencies (solution Map.! mkPackageName "root")))
  let tooOld = universe [baseEntry, ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base <4.20"])]
  case solveWith tooOld (configFor ["root"]) of
    Right _ -> assertFailure "a range that excludes the standin must fail"
    Left failure -> assertBool ("names the standin: " <> renderSolveFailure failure) ("root-0.1 needs aihc-base <4.20, which no version of aihc-base satisfies" `isInfixOf` renderSolveFailure failure)

-- | GHC 9.10 and later have GHC.Profiling.Eras only in ghc-experimental.
-- The Hackage release of ghc-experimental needs the internal modules of
-- GHC. Thus the plan must take the standin from core-libs, also when it
-- has no Hackage.
test_plansGhcExperimentalStandin :: Assertion
test_plansGhcExperimentalStandin =
  withTempDir "aihc-package-plan-experimental" $ \directory -> do
    let root = directory </> "root"
    createDirectoryIfMissing True root
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, ghc-experimental"])
    planned <-
      planPackages
        PlanRequest
          { requestRoots = [RootLocal root],
            requestGoals = [],
            requestExecutables = Nothing,
            requestTestSuites = False,
            requestCheckBuildTools = True,
            requestProjectPackages = Map.empty,
            requestWholePackages = Set.empty,
            requestWorkspaces = [],
            requestHackage = Nothing,
            requestPlatform = (Linux, X86_64),
            requestConstraints = [],
            requestPatches = Nothing,
            requestCoreLibs = CoreLibsStrict,
            requestPins = Map.empty,
            requestLockFile = Nothing,
            requestLockMode = LockNormal,
            requestAllowKnownBad = False,
            requestPkgConfigModules = Nothing,
            requestVerbose = const (pure ())
          }
    rootPlan <- case plannedRoots planned of
      [plan] -> pure plan
      plans -> assertFailure ("expected one root, got " <> show (length plans))
    assertEqual
      "ghc-experimental is the standin from core-libs"
      [PlanCore]
      [planOrigin plan | plan <- planDependencyPlans rootPlan, planName plan == mkPackageName "aihc-experimental"]

-- | A package-qualified import names a boot library as the source spells
-- it. The plan builds the standin, so the import must name the standin.
test_aliasesImportPackages :: Assertion
test_aliasesImportPackages = do
  let source =
        BSC.pack
          ( unlines
              [ "{-# LANGUAGE PackageImports #-}",
                "module M where",
                "import \"template-haskell\" Language.Haskell.TH",
                "import \"containers\" Data.Map"
              ]
          )
      fileInfo =
        FileInfo
          { fileInfoPath = "M.hs",
            fileInfoName = "M.hs",
            fileInfoExtensions = [],
            fileInfoCppOptions = [],
            fileInfoIncludeDirs = [],
            fileInfoLanguage = Nothing,
            fileInfoDependencies = [],
            fileInfoBuildTools = [],
            fileInfoPreprocessor = Nothing,
            fileInfoC2hsHeader = Nothing,
            fileInfoLiterateFilter = Nothing,
            fileInfoLayoutChecks = CheckLayout,
            fileInfoIgnoreAsserts = Nothing,
            fileInfoUnboxStrictFields = Nothing
          }
  parsed <- parseInterfaceBytes "." "." Map.empty fileInfo source
  assertEqual
    "the boot library import names the standin, and the other import is unchanged"
    [Just "aihc-template-haskell", Just "containers"]
    (map (fmap T.unpack . importDeclPackage) (moduleImports (parsedFileModule parsed)))

-- | The output of a preprocessor is not in the source directory. The boot
-- file of the module is beside the source file, and not beside the output.
test_preprocessedModuleBootFile :: Assertion
test_preprocessedModuleBootFile =
  withTempDir "aihc-package-plan-boot" $ \directory -> do
    let root = directory </> "package"
        output = directory </> "preprocess" </> "src" </> "M.hs"
        fileInfo =
          FileInfo
            { fileInfoPath = output,
              fileInfoName = "src" </> "M.hsc",
              fileInfoExtensions = [],
              fileInfoCppOptions = [],
              fileInfoIncludeDirs = [],
              fileInfoLanguage = Nothing,
              fileInfoDependencies = [],
              fileInfoBuildTools = [],
              fileInfoPreprocessor = Nothing,
              fileInfoC2hsHeader = Nothing,
              fileInfoLiterateFilter = Nothing,
              fileInfoLayoutChecks = CheckLayout,
              fileInfoIgnoreAsserts = Nothing,
              fileInfoUnboxStrictFields = Nothing
            }
    createDirectoryIfMissing True (root </> "src")
    createDirectoryIfMissing True (directory </> "preprocess" </> "src")
    writeFile (root </> "src" </> "M.hsc") "module M where\n"
    writeFile (root </> "src" </> "M.hs-boot") "module M where\n"
    writeFile output "module M where\n"
    boot <- bootFileInfo root fileInfo
    assertEqual
      "the boot file is the file in the source directory"
      (Just (root </> "src" </> "M.hs-boot", "src" </> "M.hs-boot"))
      (fmap (\info -> (fileInfoPath info, fileInfoName info)) boot)

-- | GHC removes the bird tracks of a literate source before CPP, and keeps
-- each line that starts with @#@. Thus CPP must remove the branch that
-- the condition does not select.
test_literateSourceKeepsCppLines :: Assertion
test_literateSourceKeepsCppLines = do
  let source =
        BSC.pack
          ( unlines
              [ "> {-# LANGUAGE CPP #-}",
                "> module M where",
                "#ifdef DEBUG",
                "> value = 1",
                "#else",
                "> value = 2",
                "#endif"
              ]
          )
      fileInfo =
        FileInfo
          { fileInfoPath = "M.lhs",
            fileInfoName = "M.lhs",
            fileInfoExtensions = [],
            fileInfoCppOptions = [],
            fileInfoIncludeDirs = [],
            fileInfoLanguage = Nothing,
            fileInfoDependencies = [],
            fileInfoBuildTools = [],
            fileInfoPreprocessor = Nothing,
            fileInfoC2hsHeader = Nothing,
            fileInfoLiterateFilter = Nothing,
            fileInfoLayoutChecks = CheckLayout,
            fileInfoIgnoreAsserts = Nothing,
            fileInfoUnboxStrictFields = Nothing
          }
  parsed <- parseInterfaceBytes "." "." Map.empty fileInfo source
  assertEqual
    "CPP keeps only the branch without DEBUG"
    ["value = 2"]
    (filter ("value" `isPrefixOf`) (map (T.unpack . T.strip) (T.lines (parsedFileSource parsed))))

-- | A literate source can put its code between @\\begin{code}@ and
-- @\\end{code}@ lines instead of bird tracks. The text outside the blocks
-- is not code, and the module header is in the first block.
test_literateSourceCodeBlocks :: Assertion
test_literateSourceCodeBlocks = do
  let source =
        BSC.pack
          ( unlines
              [ "\\begin{code}",
                "module M (value) where",
                "import Data.Maybe (fromMaybe)",
                "\\end{code}",
                "",
                "\\section{The value}",
                "value = text outside a code block",
                "\\begin{code}",
                "value = fromMaybe 1 Nothing",
                "\\end{code}"
              ]
          )
      fileInfo =
        FileInfo
          { fileInfoPath = "M.lhs",
            fileInfoName = "M.lhs",
            fileInfoExtensions = [],
            fileInfoCppOptions = [],
            fileInfoIncludeDirs = [],
            fileInfoLanguage = Nothing,
            fileInfoDependencies = [],
            fileInfoBuildTools = [],
            fileInfoPreprocessor = Nothing,
            fileInfoC2hsHeader = Nothing,
            fileInfoLiterateFilter = Nothing,
            fileInfoLayoutChecks = CheckLayout,
            fileInfoIgnoreAsserts = Nothing,
            fileInfoUnboxStrictFields = Nothing
          }
  parsed <- parseInterfaceBytes "." "." Map.empty fileInfo source
  assertEqual
    "the imports come from the first code block, and the source parses"
    (["Data.Maybe"], 0)
    (map (T.unpack . importDeclModule) (moduleImports (parsedFileModule parsed)), length (parsedFileParseDiagnostics parsed))
  assertEqual
    "only the code blocks give code lines"
    ["value = fromMaybe 1 Nothing"]
    (filter ("value" `isPrefixOf`) (map (T.unpack . T.strip) (T.lines (parsedFileSource parsed))))

-- | Cabal runs CPP on a @.cpphs@ source before the compile, also when the
-- extensions do not enable CPP. @libarchive@ has such a module.
test_cpphsSourceRunsCpp :: Assertion
test_cpphsSourceRunsCpp = do
  let source =
        BSC.pack
          ( unlines
              [ "module M where",
                "#if defined(DEBUG)",
                "value = 1",
                "#else",
                "value = 2",
                "#endif"
              ]
          )
      fileInfo =
        FileInfo
          { fileInfoPath = "M.cpphs",
            fileInfoName = "M.cpphs",
            fileInfoExtensions = [],
            fileInfoCppOptions = [],
            fileInfoIncludeDirs = [],
            fileInfoLanguage = Nothing,
            fileInfoDependencies = [],
            fileInfoBuildTools = [],
            fileInfoPreprocessor = Nothing,
            fileInfoC2hsHeader = Nothing,
            fileInfoLiterateFilter = Nothing,
            fileInfoLayoutChecks = CheckLayout,
            fileInfoIgnoreAsserts = Nothing,
            fileInfoUnboxStrictFields = Nothing
          }
  parsed <- parseInterfaceBytes "." "." Map.empty fileInfo source
  assertEqual
    "CPP keeps only the branch without DEBUG, and the source parses"
    (["value = 2"], 0)
    (filter ("value" `isPrefixOf`) (map (T.unpack . T.strip) (T.lines (parsedFileSource parsed))), length (parsedFileParseDiagnostics parsed))

-- The explanation of a failed solve is the derivation of the final
-- incompatibility: each line combines two facts into a new one, and the
-- last line concludes that no plan exists.
test_explainsFailure :: Assertion
test_explainsFailure = do
  let packages =
        universe
          [ ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: a, c ==2.*"]),
            ("a", "2.0", False, hackage, cabalFile "a" "2.0" [] ["build-depends: c ==1.*"]),
            ("a", "1.0", False, hackage, cabalFile "a" "1.0" [] ["build-depends: c <1"]),
            ("c", "2.0", False, hackage, cabalFile "c" "2.0" [] []),
            ("c", "1.0", False, hackage, cabalFile "c" "1.0" [] [])
          ]
  case solveWith packages (configFor ["root"]) of
    Right solution -> assertFailure ("expected a failure, got " <> show (chosen solution))
    Left failure ->
      assertEqual
        "the explanation"
        [ "Because a-2.0 needs c >=1 && <2 and a-1.0 needs c <1, which no version of c satisfies, every version of a requires c-1.0.",
          "And because root-0.1 needs a, root-0.1 requires c-1.0.",
          "And because root-0.1 needs c >=2 && <3 and the root needs root, no plan exists."
        ]
        (lines (renderSolveFailure failure))

-- The solver must not go back to an older release to avoid a package that
-- aihc cannot build. The version range of the dependency on it does not
-- change that. An automatic flag can avoid it, because the release stays
-- the same.
test_reportsUnsupportedPackage :: Assertion
test_reportsUnsupportedPackage = do
  let packages midFlags midLibrary =
        universe
          [ ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: mid"]),
            ("mid", "2.0", False, hackage, cabalFile "mid" "2.0" midFlags midLibrary),
            ("mid", "1.0", False, hackage, cabalFile "mid" "1.0" [] []),
            ("bad", "1.0", False, hackage, cabalFile "bad" "1.0" [] [])
          ]
      config = (configFor ["root"]) {configUnsupported = Map.singleton (mkPackageName "bad") "no reason"}
      needsBad = packages [] ["build-depends: bad >=7"]
  case solveWith needsBad config of
    Left failure@(NeedsUnsupported _) ->
      assertEqual
        "the message"
        [ "The plan needs packages that aihc cannot build:",
          "  bad: no reason.",
          "    Dependency chain: root-0.1 -> mid-2.0 -> bad"
        ]
        (lines (renderSolveFailure failure))
    Left failure -> assertFailure (renderSolveFailure failure)
    Right found -> assertFailure ("expected a failure, got " <> show (chosen found))
  older <- expectSolution (solveWith needsBad config {configConstraints = [ConstraintVersion (mkPackageName "mid") (range "<2")]})
  assertEqual "a constraint selects the older mid" [("mid", "1.0"), ("root", "0.1")] (chosen older)
  flagged <- expectSolution (solveWith (packages ["flag fast", "  default: True", "  manual: False"] ["if flag(fast)", "  build-depends: bad"]) config)
  assertEqual "the flag avoids bad" [("mid", "2.0"), ("root", "0.1")] (chosen flagged)

test_reportsUnknownPackage :: Assertion
test_reportsUnknownPackage = do
  let packages = universe [("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: nowhere"])]
  case solveWith packages (configFor ["root"]) of
    Right _ -> assertFailure "an unknown package must fail"
    Left failure -> assertBool (renderSolveFailure failure) ("root-0.1 needs nowhere, which is an unknown package" `isInfixOf` renderSolveFailure failure)

test_appliesConstraints :: Assertion
test_appliesConstraints = do
  let packages =
        universe
          [ ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: x"]),
            ("x", "2.0", False, hackage, cabalFile "x" "2.0" ["flag fast", "  default: True", "  manual: False"] ["if flag(fast)", "  build-depends: y"]),
            ("x", "1.0", False, hackage, cabalFile "x" "1.0" [] []),
            ("y", "1.0", False, hackage, cabalFile "y" "1.0" [] [])
          ]
      constrained = (configFor ["root"]) {configConstraints = [ConstraintVersion (mkPackageName "x") (range "<2")]}
  solution <- expectSolution (solveWith packages constrained)
  assertEqual "the version constraint holds" [("root", "0.1"), ("x", "1.0")] (chosen solution)
  let flagged = (configFor ["root"]) {configConstraints = [ConstraintFlag (mkPackageName "x") (mkFlagName "fast") False]}
  withFlag <- expectSolution (solveWith packages flagged)
  assertEqual "the flag constraint drops y" [("root", "0.1"), ("x", "2.0")] (chosen withFlag)
  assertEqual "the constrained flag is recorded" [("fast", False)] (flagsOf withFlag "x")
  unconstrained <- expectSolution (solveWith packages (configFor ["root"]))
  assertEqual "by default the flag stays on" [("root", "0.1"), ("x", "2.0"), ("y", "1.0")] (chosen unconstrained)
  assertEqual "a searched flag at its default is recorded" [("fast", True)] (flagsOf unconstrained "x")

test_findsKnownIncompatibility :: Assertion
test_findsKnownIncompatibility = do
  let packages =
        universe
          [ ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: recaptcha"]),
            ("recaptcha", "0.1.0.4", False, hackage, cabalFile "recaptcha" "0.1.0.4" [] ["build-depends: xhtml"]),
            ("xhtml", "3000.4.0.0", False, hackage, cabalFile "xhtml" "3000.4.0.0" [] []),
            ("xhtml", "3000.2.2.1", False, hackage, cabalFile "xhtml" "3000.2.2.1" [] [])
          ]
  solution <- expectSolution (solveWith packages (configFor ["root"]))
  let found = findIncompatibilities knownIncompatibilities solution
  assertEqual
    "the plan has the incompatibility"
    [("recaptcha", "0.1.0.4", "xhtml", "3000.4.0.0")]
    [ ( unPackageName (incompatibilityPackage (foundIncompatibility entry)),
        showVersion (foundPackageVersion entry),
        unPackageName (incompatibilityDependency (foundIncompatibility entry)),
        showVersion (foundDependencyVersion entry)
      )
    | entry <- found
    ]
  assertEqual "the fix is a constraint argument" ["xhtml <3000.3"] (map (renderIncompatibilityConstraint . foundIncompatibility) found)
  let fixed = (configFor ["root"]) {configConstraints = map (incompatibilityConstraint . foundIncompatibility) found}
  fixedSolution <- expectSolution (solveWith packages fixed)
  assertEqual "the fix selects an older xhtml" [("recaptcha", "0.1.0.4"), ("root", "0.1"), ("xhtml", "3000.2.2.1")] (chosen fixedSolution)
  assertEqual "the fixed plan has no incompatibility" [] (findIncompatibilities knownIncompatibilities fixedSolution)

test_searchableFlags :: Assertion
test_searchableFlags = do
  let gpd =
        parseCabal
          ( cabalFile
              "x"
              "1.0"
              [ "flag deps",
                "  default: True",
                "  manual: False",
                "flag modules",
                "  default: True",
                "  manual: False",
                "flag manual-deps",
                "  default: True",
                "  manual: True",
                "flag tests",
                "  default: True",
                "  manual: False"
              ]
              [ "if flag(deps)",
                "  build-depends: y",
                "if flag(modules)",
                "  exposed-modules: X.Fast",
                "if flag(manual-deps)",
                "  build-depends: z"
              ]
              <> unlines
                [ "test-suite spec",
                  "  type: exitcode-stdio-1.0",
                  "  main-is: Spec.hs",
                  "  default-language: Haskell2010",
                  "  if flag(tests)",
                  "    build-depends: hspec"
                ]
          )
  assertEqual "only the automatic flag guarding library deps" ["deps"] (map unFlagName (searchableFlags (Linux, X86_64) Nothing gpd))
  assertEqual "a root with tests also searches the test flag" ["deps", "tests"] (map unFlagName (searchableFlags (Linux, X86_64) (Just (Stanzas True False Nothing)) gpd))
  assertEqual
    "the library dependencies under the defaults"
    ["y", "z"]
    (map unPackageName (Map.keys (candidateDependencies (Linux, X86_64) Map.empty Set.empty (mkFlagAssignment []) Set.empty Nothing gpd)))
  assertEqual
    "the dependencies with tests requested"
    ["hspec", "y", "z"]
    (map unPackageName (Map.keys (candidateDependencies (Linux, X86_64) Map.empty Set.empty (mkFlagAssignment []) Set.empty (Just (Stanzas True False Nothing)) gpd)))

test_lockRoundTrip :: Assertion
test_lockRoundTrip = do
  let unixEntry =
        LockEntry
          (mkPackageName "unix")
          (version "2.8.8.0")
          LockHackage
          (Just 1)
          (mkFlagAssignment [(mkFlagName "os-string", True)])
          (Just (replicate 64 'a'))
          (Just (replicate 64 'b'))
          (Just (map mkPackageName ["aihc-base", "aihc-prim"]))
      entries =
        [ unixEntry,
          LockEntry (mkPackageName "aihc-base") (version "4.21.2.0") LockCore Nothing (mkFlagAssignment []) Nothing Nothing (Just []),
          LockEntry (mkPackageName "root") (version "0.1") LockLocal Nothing (mkFlagAssignment []) Nothing Nothing Nothing
        ]
      lock =
        LockFile
          { lockCompiler = "ghc-9.12.4",
            lockIndexState = Just "2026-09-17T00:00:00Z",
            lockPlatforms = Map.fromList [(platformKey Linux X86_64, entries), (platformKey OSX AArch64, take 1 entries)]
          }
      rendered = renderLockFile lock
  assertEqual "the platform key" "linux-x86_64" (platformKey Linux X86_64)
  assertBool ("one package per line:\n" <> BLC.unpack rendered) ("  {name = \"aihc-base\", version = \"4.21.2.0\", source = \"core\", depends = []}," `isInfixOf` BLC.unpack rendered)
  case parseLockFile rendered of
    Left problem -> assertFailure ("failed to parse the rendered lock: " <> show problem)
    Right parsed -> do
      assertEqual "compiler" (lockCompiler lock) (lockCompiler parsed)
      assertEqual "index state" (lockIndexState lock) (lockIndexState parsed)
      assertEqual "entries sorted by name" (Map.map (map lockName) (lockPlatforms parsed)) (Map.fromList [(platformKey Linux X86_64, map mkPackageName ["aihc-base", "root", "unix"]), (platformKey OSX AArch64, [mkPackageName "unix"])])
      assertEqual "the unix entry" (Just unixEntry) (lookup (mkPackageName "unix") [(lockName entry, entry) | entry <- lockPlatforms parsed Map.! platformKey Linux X86_64])
  assertBool "an unsupported format is rejected" $
    case parseLockFile (BLC.pack "format = 99\ncompiler = \"ghc-9.12.4\"\n[platforms]\n") of
      Left (LockInvalid problem) -> "unsupported lock format" `isInfixOf` problem
      _ -> False

-- A format 1 lock pins a flag that the solver default turns on. When aihc
-- ignored the file, the solver turned the flag on again.
test_readsJsonLock :: Assertion
test_readsJsonLock = do
  let json =
        BLC.pack . unlines $
          [ "{",
            "  \"format\": 1,",
            "  \"compiler\": \"ghc-9.12.4\",",
            "  \"platforms\": {",
            "    \"linux-x86_64\": [",
            "      {\"name\": \"haskeline\", \"version\": \"0.8.5.0\", \"source\": \"hackage\", \"revision\": 0, \"flags\": {\"terminfo\":false}}",
            "    ]",
            "  }",
            "}"
          ]
      expected = LockEntry (mkPackageName "haskeline") (version "0.8.5.0") LockHackage (Just 0) (mkFlagAssignment [(mkFlagName "terminfo", False)]) Nothing Nothing Nothing
  case parseLockFile json of
    Left problem -> assertFailure ("failed to parse a format 1 lock: " <> show problem)
    Right parsed -> do
      assertEqual "compiler" "ghc-9.12.4" (lockCompiler parsed)
      assertEqual "the entries" (Map.fromList [(platformKey Linux X86_64, [expected])]) (lockPlatforms parsed)
  assertBool "a JSON lock of format 2 is rejected" $
    case parseLockFile (BLC.pack "{\"format\": 2, \"compiler\": \"ghc-9.12.4\", \"platforms\": {}}") of
      Left (LockInvalid problem) -> "unsupported lock format" `isInfixOf` problem
      _ -> False

test_verifiesLock :: Assertion
test_verifiesLock = do
  let packages =
        universe
          [ baseEntry,
            ("root", "0.1", False, local, cabalFile "root" "0.1" [] ["build-depends: base, x >=1 && <2"]),
            ("x", "2.0", False, hackage, cabalFile "x" "2.0" [] ["build-depends: base"]),
            ("x", "1.0", False, hackage, cabalFile "x" "1.0" [] ["build-depends: base"]),
            ("y", "1.0", False, hackage, cabalFile "y" "1.0" [] [])
          ]
      config = configFor ["root"]
      recorded names = Map.fromList [(mkPackageName name, (version v, r, mkFlagAssignment [])) | (name, v, r) <- names]
      verify names = runIdentity (verifySolution (inputsFor packages) config (recorded names))
  case verify [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "1.0", Just 0)] of
    Left problem -> assertFailure ("a valid lock was rejected: " <> problem)
    Right solution -> assertEqual "the locked versions" [("aihc-base", "4.21.2.0"), ("root", "0.1"), ("x", "1.0")] (chosen solution)
  assertEqual
    "a missing root"
    (Left "the root needs root, which is not listed")
    (fmap chosen (verify [("aihc-base", "4.21.2.0", Nothing), ("x", "1.0", Just 0)]))
  assertEqual
    "a dependency out of range"
    (Left "root-0.1 needs x >=1 && <2, but 2.0 is listed")
    (fmap chosen (verify [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "2.0", Just 0)]))
  assertEqual
    "a version Hackage does not have"
    (Left "no candidate x-0.5")
    (fmap chosen (verify [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "0.5", Just 0)]))
  assertEqual
    "an entry nothing reaches"
    (Left "y is no longer needed")
    (fmap chosen (verify [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "1.0", Just 0), ("y", "1.0", Just 0)]))
  assertEqual
    "a constraint the lock contradicts"
    (Left "a constraint needs x >=2, but 1.0 is listed")
    (fmap chosen (runIdentity (verifySolution (inputsFor packages) config {configConstraints = [ConstraintVersion (mkPackageName "x") (range ">=2")]} (recorded [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "1.0", Just 0)]))))
  -- A project can constrain a package that this plan does not use, as the
  -- cabal.project of a project constrains a package for one of its members.
  assertEqual
    "a constraint on a package that the plan does not use"
    (Right [("aihc-base", "4.21.2.0"), ("root", "0.1"), ("x", "1.0")])
    (fmap chosen (runIdentity (verifySolution (inputsFor packages) config {configConstraints = [ConstraintVersion (mkPackageName "y") (range "==1.0")]} (recorded [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "1.0", Just 0)]))))
  -- cabal.project can fix a flag, and the command line can then give it the
  -- other value. The last constraint wins, as in the solver.
  let flag = ConstraintFlag (mkPackageName "x") (mkFlagName "fast")
      overridden = runIdentity (verifySolution (inputsFor packages) config {configConstraints = [flag False, flag True]} (recorded [("aihc-base", "4.21.2.0", Nothing), ("root", "0.1", Nothing), ("x", "1.0", Just 0)]))
  assertEqual "a flag with two constraints" (Right [("fast", True)]) (fmap (`flagsOf` "x") overridden)

test_parsesConstraints :: Assertion
test_parsesConstraints = do
  assertEqual "a version range" (Right [ConstraintVersion (mkPackageName "filepath") (range "==1.5.5.0")]) (parseConstraint "filepath ==1.5.5.0")
  assertEqual "a bare name is any version" (Right [ConstraintVersion (mkPackageName "filepath") anyVersion]) (parseConstraint "filepath")
  assertEqual
    "flags"
    (Right [ConstraintFlag (mkPackageName "unix") (mkFlagName "os-string") True, ConstraintFlag (mkPackageName "unix") (mkFlagName "old") False])
    (parseConstraint "unix +os-string -old")
  assertBool "garbage is rejected" (either (const True) (const False) (parseConstraint "unix >>> 1"))

-- A library with a @build-tool-depends@ entry gets a plan of the tool:
-- the package of the tool with its executable, solved apart from the plan.
-- A @build-tools@ entry that names no package and no known tool stays a
-- plan error.
-- A plan with cryptonite, at any version, is an error. The message gives
-- the chain of dependencies to it and the option that accepts the plan.
-- With the option, the same request gives a plan.
test_refusesKnownBadPackage :: Assertion
test_refusesKnownBadPackage =
  withTempDir "aihc-package-plan" $ \directory -> do
    let root = directory </> "root"
        mid = directory </> "mid"
        bad = directory </> "cryptonite"
    mapM_ (createDirectoryIfMissing True) [root, mid, bad]
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, mid"])
    writeFile (mid </> "mid.cabal") (cabalFile "mid" "1.0" [] ["build-depends: base, cryptonite"])
    writeFile (bad </> "cryptonite.cabal") (cabalFile "cryptonite" "0.30" [] ["build-depends: base"])
    let request =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Nothing,
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    refused <- try (planPackages request)
    case refused of
      Right _ -> assertFailure "the plan with cryptonite is not refused"
      Left (problem :: IOException) -> do
        let message = show problem
        assertBool message ("cryptonite-0.30: it is no longer maintained" `isInfixOf` message)
        assertBool message ("Dependency chain: root -> mid -> cryptonite" `isInfixOf` message)
        assertBool message ("--unsafe-allow-known-bad-libraries" `isInfixOf` message)
    allowed <- planPackages request {requestAllowKnownBad = True}
    assertBool "the accepted plan has cryptonite" (Map.member (mkPackageName "cryptonite") (plannedPlans allowed))

test_plansBuildTools :: Assertion
test_plansBuildTools =
  withTempDir "aihc-package-plan" $ \directory -> do
    let root = directory </> "root"
        dep = directory </> "dep"
        gen = directory </> "gen"
    mapM_ (createDirectoryIfMissing True) [root, dep, gen]
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, dep"])
    writeFile (dep </> "dep.cabal") (cabalFile "dep" "1.0" [] ["build-depends: base", "build-tool-depends: gen:gen-exe >=2"])
    writeFile
      (gen </> "gen.cabal")
      ( cabalFile "gen" "2.0" [] ["build-depends: base"]
          <> unlines ["executable gen-exe", "  default-language: Haskell2010", "  main-is: Main.hs", "  build-depends: base"]
      )
    queries <- newHackageQueries (offlineQueries directory)
    let request =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Just (hackageSourceFor queries),
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    planned <- planPackages request
    depPlan <- maybe (assertFailure "the plan has no dep") pure (Map.lookup (mkPackageName "dep") (plannedPlans planned))
    assertEqual
      "the tool of dep is the executable of gen"
      [("gen", "gen-exe", "2.0")]
      [ (unPackageName (planName toolRoot), T.unpack (buildToolExecutable (toolPlanTool toolPlan)), showVersion (packageVersion (planDescription toolRoot)))
      | toolPlan <- planBuildTools depPlan,
        let toolRoot = toolPlanRoot toolPlan
      ]
    assertBool "the tool is not a package of the plan" (Map.notMember (mkPackageName "gen") (plannedPlans planned))
    assertEqual "the root has no tools" [] [planName (toolPlanRoot toolPlan) | rootPlan <- plannedRoots planned, toolPlan <- planBuildTools rootPlan]
    -- The test suite of a root can run a tool, for example hspec-discover.
    -- The build of the test suite needs the plan of the tool, and the
    -- build of the library of the root does not.
    writeFile
      (root </> "root.cabal")
      ( cabalFile "root" "0.1" [] ["build-depends: base, dep"]
          <> unlines ["test-suite spec", "  type: exitcode-stdio-1.0", "  default-language: Haskell2010", "  main-is: Spec.hs", "  build-depends: base", "  build-tool-depends: gen:gen-exe"]
      )
    tested <- planPackages request {requestTestSuites = True}
    testedRoot <- case plannedRoots tested of
      [plan] -> pure plan
      _ -> assertFailure "the plan has no root"
    assertEqual "the test suite of the root has the tool" ["gen-exe"] [T.unpack (buildToolExecutable (toolPlanTool toolPlan)) | toolPlan <- planComponentBuildTools testedRoot]
    assertEqual "the library of the root has no tools" [] [planName (toolPlanRoot toolPlan) | toolPlan <- planBuildTools testedRoot]
    -- Cabal format 3.0 removes the build-tools field.
    writeFile
      (dep </> "dep.cabal")
      (unlines ["cabal-version: 2.4", "name: dep", "version: 1.0", "build-type: Simple", "library", "  default-language: Haskell2010", "  build-depends: base", "  build-tools: frobnicate"])
    unknown <- try (planPackages request)
    case unknown of
      Right _ -> assertFailure "a build-tools entry without a package must stay a plan error"
      Left err -> assertBool (show err) ("frobnicate" `isInfixOf` show (err :: IOException))

-- A test suite can run an executable of its own package, as arbtt does.
-- Cabal builds the executable first. The plan of the tool takes the
-- package from the directory of the root, also when the name of the
-- directory is not the name of the package. A library cannot run an
-- executable of its own package.
test_plansOwnExecutableTool :: Assertion
test_plansOwnExecutableTool =
  withTempDir "aihc-package-plan" $ \directory -> do
    let root = directory </> "root-0.1"
        withTool library =
          cabalFile "root" "0.1" [] (["build-depends: base"] <> library)
            <> unlines ["executable root-exe", "  default-language: Haskell2010", "  main-is: Main.hs", "  build-depends: base"]
            <> unlines ["test-suite spec", "  type: exitcode-stdio-1.0", "  default-language: Haskell2010", "  main-is: Spec.hs", "  build-depends: base", "  build-tool-depends: root:root-exe"]
    createDirectoryIfMissing True root
    writeFile (root </> "root.cabal") (withTool [])
    queries <- newHackageQueries (offlineQueries directory)
    let request =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Just [],
              requestTestSuites = True,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Just (hackageSourceFor queries),
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    planned <- planPackages request
    rootPlan <- case plannedRoots planned of
      [plan] -> pure plan
      _ -> assertFailure "the plan has no root"
    assertEqual
      "the test suite runs the executable of the root, from the directory of the root"
      [("root", "root-exe", root, PlanLocal)]
      [ (unPackageName (planName toolRoot), T.unpack (buildToolExecutable (toolPlanTool toolPlan)), planSourcePath toolRoot, planOrigin toolRoot)
      | toolPlan <- planComponentBuildTools rootPlan,
        let toolRoot = toolPlanRoot toolPlan
      ]
    writeFile (root </> "root.cabal") (withTool ["build-tool-depends: root:root-exe"])
    refused <- try (planPackages request)
    case refused of
      Right _ -> assertFailure "a library that runs an executable of its own package must stay a plan error"
      Left err -> assertBool (show err) ("a library cannot run one" `isInfixOf` show (err :: IOException))

-- A root beside a sibling package plans without asking Hackage: the
-- siblings and the core libraries are the only candidates. The plan is the
-- same when Hackage is disabled. No lock is
-- written for such a plan, but a lock that is present is read, and
-- @--locked@ takes a valid one and refuses a stale one.
test_plansLocalPackages :: Assertion
test_plansLocalPackages =
  withTempDir "aihc-package-plan" $ \directory -> do
    let root = directory </> "root"
        dep = directory </> "dep"
        lockFile = root </> lockFileName
    createDirectoryIfMissing True root
    createDirectoryIfMissing True dep
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base >=4.21, dep >=1"])
    writeFile (dep </> "dep.cabal") (cabalFile "dep" "1.0" [] ["build-depends: base"])
    queries <- newHackageQueries (offlineQueries directory)
    let request mode =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Just (hackageSourceFor queries),
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Just lockFile,
              requestLockMode = mode,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    planned <- planPackages (request LockNormal)
    withoutHackage <- planPackages (request LockNormal) {requestHackage = Nothing}
    assertEqual "the siblings and the core libraries satisfy the plan without Hackage" (plannedSolution planned) (plannedSolution withoutHackage)
    rootPlan <- case plannedRoots planned of
      [plan] -> pure plan
      plans -> assertFailure ("expected one root, got " <> show (length plans))
    assertEqual "the root is local" PlanLocal (planOrigin rootPlan)
    assertEqual
      "the dependencies of the root, with the implicit aihc-prim"
      ["aihc-base", "aihc-prim", "dep"]
      (map (unPackageName . planName) (planDependencyPlans rootPlan))
    assertEqual "the sibling is local" [PlanLocal] [planOrigin plan | plan <- planDependencyPlans rootPlan, planName plan == mkPackageName "dep"]
    assertEqual "core libraries come from core-libs" [PlanCore] [planOrigin plan | plan <- planDependencyPlans rootPlan, planName plan == mkPackageName "aihc-base"]
    written <- doesFileExist lockFile
    assertBool "no lock is written for a plan without Hackage packages" (not written)
    locked <- try (planPackages (request LockLocked))
    case locked of
      Right _ -> assertFailure "--locked must refuse an absent lock"
      Left err -> assertBool (show err) ("--locked forbids solving" `isInfixOf` show (err :: IOException))
    let entry name versionText source = LockEntry (mkPackageName name) (version versionText) source Nothing (mkFlagAssignment []) Nothing Nothing Nothing
        lock entries = LockFile "ghc-9.12.4" Nothing (Map.fromList [(platformKey Linux X86_64, entries)])
        coreEntries = [entry "aihc-base" "4.21.2.0" LockCore, entry "aihc-internal" "9.1204.0" LockCore, entry "aihc-prim" "0.13.0" LockCore, entry "aihc-rts" "1.0.2" LockCore]
    writeLockFile lockFile (lock (coreEntries <> [entry "dep" "1.0" LockLocal, entry "root" "0.1" LockLocal]))
    fromLock <- planPackages (request LockLocked)
    assertEqual "the locked plan has the same packages" (Map.keys (plannedSolution planned)) (Map.keys (plannedSolution fromLock))
    writeLockFile lockFile (lock (coreEntries <> [entry "dep" "0.9" LockLocal, entry "root" "0.1" LockLocal]))
    stale <- try (planPackages (request LockLocked))
    case stale of
      Right _ -> assertFailure "--locked must refuse a stale lock"
      Left err -> assertBool (show err) ("is stale" `isInfixOf` show (err :: IOException))
    -- Without --locked the stale lock is solved around; the local plan is
    -- the same as before and still writes no lock.
    again <- planPackages (request LockNormal)
    assertEqual "the plan after a stale lock" (Map.keys (plannedSolution planned)) (Map.keys (plannedSolution again))

-- | Use package fixtures in an isolated Hackage cache.
test_packageLockFixtures :: Assertion
test_packageLockFixtures =
  withTempDir "aihc-package-lock" $ \directory -> do
    let fixtures = "libs/package-plan/test/fixtures/locks"
        cache = hackageDownloadDir (testCache directory)
        -- The answers Hackage would give for dep, cached so that the plan
        -- resolves it without a request.
        queryDirectory = hackageQueryDir (testCache directory)
    createDirectoryIfMissing True (queryDirectory </> "versions")
    createDirectoryIfMissing True (queryDirectory </> "cabal")
    writeFile (queryDirectory </> "versions" </> "dep.json") "{\"1.0\":\"normal\"}"
    depCabal <- readFile (fixtures </> "hackage/dep-1.0.cabal")
    writeFile (queryDirectory </> "cabal" </> "dep-1.0-latest.cabal") depCabal
    let packageDirectory = cache </> "dep-1.0"
    createDirectoryIfMissing True packageDirectory
    writeFile (packageDirectory </> "dep.cabal") depCabal
    -- The download marker holds the digest of the release archive.
    let archiveDigest = replicate 64 'c'
    writeFile (packageDirectory </> ".complete") archiveDigest
    queries <- newHackageQueries (offlineQueries directory)
    let lockFile = directory </> lockFileName
        request root mode =
          PlanRequest
            { requestRoots = [root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Just (hackageSourceFor queries),
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = case root of
                RootLocal _ -> Just lockFile
                RootHackage _ _ -> Nothing,
              requestLockMode = mode,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    forM_ [Nothing, Just (version "1.0")] $ \requestedVersion -> do
      let hackageRequest = request (RootHackage "dep" requestedVersion) LockNormal
      planned <- planPackages hackageRequest
      assertEqual "Hackage root" [PlanHackage] (map planOrigin (plannedRoots planned))
      exists <- doesFileExist lockFile
      assertBool "Hackage targets must not create a lock file" (not exists)
      writeFile lockFile "invalid local lock"
      forM_ [LockNormal, LockLocked, LockUpdateAll, LockUpdate [mkPackageName "dep"]] $ \mode -> do
        _ <- planPackages hackageRequest {requestLockMode = mode}
        contents <- readFile lockFile
        assertEqual "Hackage targets must preserve the local lock file" "invalid local lock" contents
      removeFile lockFile
    let localRequest = request (RootLocal (fixtures </> "local")) LockNormal
    _ <- planPackages localRequest
    exists <- doesFileExist lockFile
    assertBool "local packages with Hackage dependencies need a lock file" exists
    -- Each entry gives its dependencies, and a Hackage entry gives the
    -- digests of its archive and of its cabal file. The digest of the
    -- cabal file is the SHA-256 of the fixture dep-1.0.cabal.
    let entriesOf file = Map.fromList [(unPackageName (lockName entry), entry) | entry <- lockPlatforms file Map.! platformKey Linux X86_64]
        readEntries = do
          contents <- readLockFile lockFile
          case contents of
            Just (Right file) -> pure (entriesOf file)
            other -> assertFailure ("expected a valid lock, got " <> show other)
        checkEntries entries = do
          assertEqual "the dependencies of root" (Just ["aihc-prim", "dep"]) (map unPackageName <$> (lockDepends =<< Map.lookup "root" entries))
          assertEqual "the dependencies of dep" (Just ["aihc-prim"]) (map unPackageName <$> (lockDepends =<< Map.lookup "dep" entries))
          assertEqual "the archive digest of dep" (Just archiveDigest) (lockArchiveDigest =<< Map.lookup "dep" entries)
          assertEqual
            "the cabal file digest of dep"
            (Just "67a706a0de6e03faa4601be537d83d2c0419b9d08d32225eca495c315b799006")
            (lockCabalDigest =<< Map.lookup "dep" entries)
          assertEqual "a local package has no digest" (Nothing, Nothing) (let root = entries Map.! "root" in (lockArchiveDigest root, lockCabalDigest root))
    readEntries >>= checkEntries
    -- A lock from an earlier aihc has no digests and no dependencies. A
    -- plan that takes it writes them.
    solvedLock <- readLockFile lockFile
    case solvedLock of
      Just (Right file) ->
        writeLockFile lockFile file {lockPlatforms = map (\entry -> entry {lockArchiveDigest = Nothing, lockCabalDigest = Nothing, lockDepends = Nothing}) <$> lockPlatforms file}
      other -> assertFailure ("expected a valid lock, got " <> show other)
    _ <- planPackages localRequest
    readEntries >>= checkEntries
    -- In offline mode with a marker of an earlier aihc, the archive
    -- digest is not known. The plan keeps the digest of the lock.
    writeFile (packageDirectory </> ".complete") ""
    _ <- planPackages localRequest
    readEntries >>= checkEntries
    _ <- planPackages localRequest {requestLockMode = LockLocked}
    -- A locked plan reads no version list. The list of a package changes
    -- on Hackage, but its cabal file at the locked revision does not, so
    -- the cache of a locked plan can be fixed once.
    -- A new handle has no answers in memory, so it reads the cache.
    removeFile (queryDirectory </> "versions" </> "dep.json")
    freshQueries <- newHackageQueries (offlineQueries directory)
    locked <- planPackages localRequest {requestLockMode = LockLocked, requestHackage = Just (hackageSourceFor freshQueries)}
    -- A pinned release also needs no version list, with no lock file.
    -- The Template Haskell build plans with pins and with no lock.
    revision <- case Map.lookup (mkPackageName "dep") (plannedPlans locked) >>= planRevision of
      Just found -> pure found
      Nothing -> assertFailure "the locked plan must take dep from Hackage at a revision"
    pinnedQueries <- newHackageQueries (offlineQueries directory)
    _ <-
      planPackages
        localRequest
          { requestLockFile = Nothing,
            requestPins = Map.singleton (mkPackageName "dep") (version "1.0", revision),
            requestHackage = Just (hackageSourceFor pinnedQueries)
          }
    -- Without Hackage, dep has no source. The plan must fail and name
    -- dep and the package that needs it, also when the lock has dep.
    withoutHackage <- try (planPackages localRequest {requestHackage = Nothing})
    case withoutHackage of
      Right _ -> assertFailure "a plan without Hackage must not take dep from Hackage"
      Left err -> do
        let message = show (err :: IOException)
        assertBool message ("no local package provides:" `isInfixOf` message)
        assertBool message ("dep, needed by root-1.0 (==1.0)" `isInfixOf` message)
    hackageRoot <- try (planPackages (request (RootHackage "dep" Nothing) LockNormal) {requestHackage = Nothing})
    case hackageRoot of
      Right _ -> assertFailure "a Hackage root must not plan without Hackage"
      Left err -> do
        let message = show (err :: IOException)
        assertBool message ("dep, needed by the root" `isInfixOf` message)
    checkHackageBootLibraryVersion (directory </> "boot") queries
    checkSolveWithoutArchives (testCache directory) (directory </> "solve")

-- | A patch changes the Cabal file that the solver reads and a copy of the
-- release. The Cabal file of dep needs a package that does not exist, so
-- the plan fails without the patch. The download and the digests in the
-- lock stay as Hackage gives them, because a Nix build fetches the original
-- files with these digests.
test_releasePatches :: Assertion
test_releasePatches =
  withTempDir "aihc-release-patches" $ \directory -> do
    let cache = testCache directory
        archive = hackageDownloadDir cache </> "dep-1.0"
        patches = directory </> "patches"
        root = directory </> "root"
        lockFile = directory </> lockFileName
        archiveDigest = replicate 64 'c'
        cabalDigest = "2bb23aade5d15b534be480aa36d7186ca55b64c03ac810a38bc5fca4126157f1"
        original = cabalFile "dep" "1.0" [] ["build-depends: base, nowhere", "exposed-modules: Dep"]
        source = "module Dep where\nanswer :: Int\nanswer = 41"
        writeRevision contents = writeFile (hackageQueryDir cache </> "cabal" </> "dep-1.0-latest.cabal") contents
    createDirectoryIfMissing True (hackageQueryDir cache </> "versions")
    createDirectoryIfMissing True (hackageQueryDir cache </> "cabal")
    writeFile (hackageQueryDir cache </> "versions" </> "dep.json") "{\"1.0\":\"normal\"}"
    writeRevision original
    createDirectoryIfMissing True archive
    writeFile (archive </> "dep.cabal") original
    writeFile (archive </> "Dep.hs") source
    writeFile (archive </> ".complete") archiveDigest
    createDirectoryIfMissing True root
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, dep"])
    createDirectoryIfMissing True (patches </> "dep-1.0")
    writeFile (patches </> "dep-1.0" </> ("cabal-" <> cabalDigest <> ".patch")) $
      unlines
        [ "A comment before the diff.",
          "--- a/dep.cabal",
          "+++ b/dep.cabal",
          "@@ -7 +7 @@",
          "-  build-depends: base, nowhere",
          "+  build-depends: base"
        ]
    writeFile (patches </> "dep-1.0" </> ("source-" <> archiveDigest <> ".patch")) $
      unlines
        [ "--- a/Dep.hs",
          "+++ b/Dep.hs",
          "@@ -1,3 +1,3 @@",
          "-module Dep where",
          "+module Dep (answer) where",
          " answer :: Int",
          "-answer = 41",
          "\\ No newline at end of file",
          "+answer = 42",
          "--- /dev/null",
          "+++ b/cbits/dep.c",
          "@@ -0,0 +1 @@",
          "+int dep;"
        ]
    let plan patchDirectory = do
          offline <- newOfflineHackageSource cache (const (pure ()))
          planPackages
            PlanRequest
              { requestRoots = [RootLocal root],
                requestGoals = [],
                requestExecutables = Nothing,
                requestTestSuites = False,
                requestCheckBuildTools = True,
                requestProjectPackages = Map.empty,
                requestWholePackages = Set.empty,
                requestWorkspaces = [],
                requestHackage = Just offline,
                requestPlatform = (Linux, X86_64),
                requestConstraints = [],
                requestPatches = patchDirectory,
                requestCoreLibs = CoreLibsFlexible,
                requestPins = Map.empty,
                requestLockFile = Just lockFile,
                requestLockMode = LockUpdateAll,
                requestAllowKnownBad = False,
                requestPkgConfigModules = Nothing,
                requestVerbose = const (pure ())
              }
        planFails what patchDirectory = do
          result <- try (plan patchDirectory)
          case result of
            Right _ -> assertFailure (what <> " must not get a plan")
            Left err -> assertBool (show err) ("nowhere" `isInfixOf` show (err :: IOException))
    planned <- plan (Just patches)
    let dep = plannedPlans planned Map.! mkPackageName "dep"
    patchedSource <- readFile (planSourcePath dep </> "Dep.hs")
    assertEqual "the patched module" "module Dep (answer) where\nanswer :: Int\nanswer = 42\n" patchedSource
    readFile (planSourcePath dep </> "cbits" </> "dep.c") >>= assertEqual "the new file" "int dep;\n"
    readFile (planCabalFile dep) >>= assertBool "the patched Cabal file" . not . isInfixOf "nowhere"
    readFile (archive </> "Dep.hs") >>= assertEqual "the downloaded module" source
    lock <- readLockFile lockFile
    case lock of
      Just (Right file) ->
        assertEqual
          "the digests of dep"
          [(Just archiveDigest, Just cabalDigest)]
          [(lockArchiveDigest entry, lockCabalDigest entry) | entry <- concat (Map.elems (lockPlatforms file)), lockName entry == mkPackageName "dep"]
      other -> assertFailure ("expected a valid lock, got " <> show other)
    planFails "the release with no patches" Nothing
    writeRevision (original <> "\n")
    planFails "a revision that the patch is not for" (Just patches)

-- The newest ghc-boot-th needs the Template Haskell AST of a newer
-- ghc-internal, but its bounds accept the emulated one. The plan must take
-- the version of the emulated release.
checkHackageBootLibraryVersion :: FilePath -> HackageQueries -> IO ()
checkHackageBootLibraryVersion directory queries = do
  let queryDirectory = hackageQueryDir (queriesCache queries)
      cache = hackageDownloadDir (queriesCache queries)
  createDirectoryIfMissing True (queryDirectory </> "versions")
  createDirectoryIfMissing True (queryDirectory </> "cabal")
  writeFile (queryDirectory </> "versions" </> "ghc-boot-th.json") "{\"9.12.4\":\"normal\",\"9.14.1\":\"normal\"}"
  forM_ ["9.12.4", "9.14.1"] $ \versionText -> do
    let contents = cabalFile "ghc-boot-th" versionText [] ["build-depends: base"]
        packageDirectory = cache </> ("ghc-boot-th-" <> versionText)
    writeFile (queryDirectory </> "cabal" </> ("ghc-boot-th-" <> versionText <> "-latest.cabal")) contents
    createDirectoryIfMissing True packageDirectory
    writeFile (packageDirectory </> "ghc-boot-th.cabal") contents
    writeFile (packageDirectory </> ".complete") ""
  let root = directory </> "root"
  createDirectoryIfMissing True root
  writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, ghc-boot-th"])
  planned <-
    planPackages
      PlanRequest
        { requestRoots = [RootLocal root],
          requestGoals = [],
          requestExecutables = Nothing,
          requestTestSuites = False,
          requestCheckBuildTools = True,
          requestProjectPackages = Map.empty,
          requestWholePackages = Set.empty,
          requestWorkspaces = [],
          requestHackage = Just (hackageSourceFor queries),
          requestPlatform = (Linux, X86_64),
          requestConstraints = [],
          requestPatches = Nothing,
          requestCoreLibs = CoreLibsFlexible,
          requestPins = Map.empty,
          requestLockFile = Nothing,
          requestLockMode = LockNormal,
          requestAllowKnownBad = False,
          requestPkgConfigModules = Nothing,
          requestVerbose = const (pure ())
        }
  assertEqual
    "the version of ghc-boot-th"
    (Just "9.12.4")
    (showVersion . assignmentVersion <$> Map.lookup (mkPackageName "ghc-boot-th") (plannedSolution planned))

-- @aihc plan@ needs only the solution. If it downloads the release
-- archives, a cold plan waits for each download, and an offline plan fails
-- when the cache has the Hackage answers but not the archives. Thus
-- 'solvePackages' must not download a release. The source is offline, so
-- a download fails at once and the check does not use the network.
checkSolveWithoutArchives :: HackageCache -> FilePath -> IO ()
checkSolveWithoutArchives cache directory = do
  let queryDirectory = hackageQueryDir cache
  createDirectoryIfMissing True (queryDirectory </> "versions")
  createDirectoryIfMissing True (queryDirectory </> "cabal")
  writeFile (queryDirectory </> "versions" </> "solo.json") "{\"1.0\":\"normal\"}"
  writeFile (queryDirectory </> "cabal" </> "solo-1.0-latest.cabal") (cabalFile "solo" "1.0" [] ["build-depends: base"])
  let root = directory </> "root"
  createDirectoryIfMissing True root
  writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, solo"])
  source <- newOfflineHackageSource cache (const (pure ()))
  descriptions <- newDescriptionCache
  solution <-
    solvePackages
      descriptions
      PlanRequest
        { requestRoots = [RootLocal root],
          requestGoals = [],
          requestExecutables = Nothing,
          requestTestSuites = False,
          requestCheckBuildTools = False,
          requestProjectPackages = Map.empty,
          requestWholePackages = Set.empty,
          requestWorkspaces = [],
          requestHackage = Just source,
          requestPlatform = (Linux, X86_64),
          requestConstraints = [],
          requestPatches = Nothing,
          requestCoreLibs = CoreLibsFlexible,
          requestPins = Map.empty,
          requestLockFile = Nothing,
          requestLockMode = LockNormal,
          requestAllowKnownBad = False,
          requestPkgConfigModules = Nothing,
          requestVerbose = const (pure ())
        }
  assertEqual
    "the version of solo, without its archive"
    (Just "1.0")
    (showVersion . assignmentVersion <$> Map.lookup (mkPackageName "solo") solution)

-- The fields of a project file that change a plan. The other fields, a
-- setup constraint and a stanza constraint have no effect.
test_parsesProjectFile :: Assertion
test_parsesProjectFile = do
  let text =
        unlines
          [ "-- a comment",
            "packages: a",
            "          b/*.cabal,",
            "  c",
            "optional-packages: extra/*",
            "Constraints: any.x ==1.0, setup.y <2, z +f -g, w installed,",
            "             v == { 1.0, 1.1 }",
            "tests: True",
            "",
            "package root",
            "  flags: +one -two three",
            "  ghc-options: -Wall"
          ]
  assertEqual
    "the project file"
    ( Right
        ProjectConfig
          { projectConfigPackages = ["a", "b/*.cabal", "c"],
            projectConfigOptionalPackages = ["extra/*"],
            projectConfigConstraints =
              [ ConstraintVersion (mkPackageName "x") (range "==1.0"),
                ConstraintFlag (mkPackageName "z") (mkFlagName "f") True,
                ConstraintFlag (mkPackageName "z") (mkFlagName "g") False,
                ConstraintVersion (mkPackageName "v") (range "==1.0 || ==1.1"),
                ConstraintFlag (mkPackageName "root") (mkFlagName "one") True,
                ConstraintFlag (mkPackageName "root") (mkFlagName "two") False,
                ConstraintFlag (mkPackageName "root") (mkFlagName "three") True
              ],
            projectConfigTests = Just True
          }
    )
    (parseProjectConfig text)
  forM_ ["if os(linux)\n  constraints: x ==1", "import: other.config", "source-repository-package\n  type: git"] $ \unsupported ->
    assertBool unsupported (either (const True) (const False) (parseProjectConfig ("packages: a\n" <> unsupported)))

-- A project names its packages with globs. A project package resolves
-- locally although it is not a sibling of the root, and the constraints of
-- the project and of its .local file apply. A target names a package and
-- its executables.
test_plansProject :: Assertion
test_plansProject =
  withTempDir "aihc-package-project" $ \directory -> do
    let root = directory </> "apps" </> "root"
        dep = directory </> "libs" </> "dep"
    createDirectoryIfMissing True root
    createDirectoryIfMissing True dep
    writeFile
      (root </> "root.cabal")
      ( cabalFile "root" "0.1" [] ["build-depends: base, dep"]
          <> unlines ["executable tool", "  main-is: Main.hs", "  build-depends: base"]
          <> unlines ["test-suite checks", "  type: exitcode-stdio-1.0", "  main-is: Checks.hs", "  build-depends: base"]
      )
    writeFile (dep </> "dep.cabal") (cabalFile "dep" "1.0" ["flag fast", "  manual: True", "  default: False"] ["build-depends: base"])
    writeFile (directory </> "cabal.project") "packages: apps/*\n          libs/dep/dep.cabal\noptional-packages: missing/*\n"
    writeFile (directory </> "cabal.project.local") "package dep\n  flags: +fast\n"
    found <- findProjectFile root
    canonical <- canonicalizePath directory
    assertEqual "the project file of a package directory" (Just (canonical </> "cabal.project")) found
    cache <- newDescriptionCache
    project <- loadProject cache (directory </> "cabal.project")
    assertEqual "the project packages" ["dep", "root"] (map unPackageName (Map.keys (projectPackages project)))
    assertEqual "the constraints of the .local file" [ConstraintFlag (mkPackageName "dep") (mkFlagName "fast") True] (projectConstraints project)
    let resolve = fmap (resolveProjectTarget project) . parseProjectTarget
        isError = maybe False (either (const True) (const False))
    assertEqual "exe:NAME" (Just (Right (Just (mkPackageName "root", [ProjectExecutable "tool"])))) (resolve "exe:tool")
    assertEqual "PKG:exe:NAME" (Just (Right (Just (mkPackageName "root", [ProjectExecutable "tool"])))) (resolve "root:exe:tool")
    assertEqual "PKG:NAME of an executable" (Just (Right (Just (mkPackageName "root", [ProjectExecutable "tool"])))) (resolve "root:tool")
    assertEqual "test:NAME" (Just (Right (Just (mkPackageName "root", [ProjectTestSuite "checks"])))) (resolve "test:checks")
    assertEqual "PKG:test:NAME" (Just (Right (Just (mkPackageName "root", [ProjectTestSuite "checks"])))) (resolve "root:test:checks")
    assertEqual "PKG:NAME of a test suite" (Just (Right (Just (mkPackageName "root", [ProjectTestSuite "checks"])))) (resolve "root:checks")
    assertEqual "the name of a test suite" (Just (Right (Just (mkPackageName "root", [ProjectTestSuite "checks"])))) (resolve "checks")
    assertEqual "a package" (Just (Right (Just (mkPackageName "dep", [])))) (resolve "dep")
    assertEqual "a name the project does not have" (Just (Right Nothing)) (resolve "containers")
    assertBool "an executable the project does not have" (isError (resolve "exe:other"))
    assertBool "a test suite the project does not have" (isError (resolve "test:tool"))
    assertBool "a component the package does not have" (isError (resolve "dep:checks"))
    let request =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Nothing,
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    planned <- planPackages (withProject project request)
    let depPlans = [plan | plan <- Map.elems (plannedPlans planned), planName plan == mkPackageName "dep"]
    assertEqual "the project package is local" [PlanLocal] (map planOrigin depPlans)
    assertEqual "the flag of the project applies" [[("fast", True)]] [[(unFlagName flag, on) | (flag, on) <- unFlagAssignment (planFlags plan)] | plan <- depPlans]
    withoutProject <- try (planPackages request)
    case withoutProject of
      Right _ -> assertFailure "without the project, dep has no source"
      Left err -> assertBool (show err) ("dep" `isInfixOf` show (err :: IOException))

-- With @tests: True@, the plan of a project package includes each of its
-- executables and test suites, whatever the command selects, as with
-- cabal. Then a build of one executable and a test of the package make the
-- same plan, and one lock is correct for both. Without the field, the plan
-- has only what the command selects.
test_plansWholeProjectPackages :: Assertion
test_plansWholeProjectPackages =
  withTempDir "aihc-package-project-tests" $ \directory -> do
    request <- writeWholeProjectFixture directory
    let plannedNames project = do
          planned <- planPackages (withProject project request)
          pure [name | name <- ["tooldep", "testdep"], Map.member (mkPackageName name) (plannedSolution planned)]
    cache <- newDescriptionCache
    selected <- plannedNames =<< loadProject cache (directory </> "cabal.project")
    assertEqual "without tests, only what the command selects" [] selected
    writeFile (directory </> "cabal.project.local") "tests: True\n"
    whole <- plannedNames =<< loadProject cache (directory </> "cabal.project")
    assertEqual "with tests: True, each executable and test suite" ["tooldep", "testdep"] whole

-- With @tests: True@, the solution has the dependencies of each component.
-- The plan of the root is the plan of its library, and each selected
-- component has its own dependencies. Thus the plan of the root has only
-- the dependencies of the library, for each selection. Otherwise a build
-- of one executable builds the dependencies of the test suites, and the
-- library has different dependencies for a build and for a test.
test_installsSelectedComponents :: Assertion
test_installsSelectedComponents =
  withTempDir "aihc-package-project-install" $ \directory -> do
    request <- writeWholeProjectFixture directory
    writeFile (directory </> "cabal.project.local") "tests: True\n"
    cache <- newDescriptionCache
    project <- loadProject cache (directory </> "cabal.project")
    let installedNames selection = do
          planned <- planPackages (withProject project (selection request))
          root <- case plannedRoots planned of
            [plan] -> pure plan
            plans -> assertFailure ("expected one root, got " <> show (length plans))
          pure [name | name <- ["tooldep", "testdep"], mkPackageName name `elem` map planName (planDependencyPlans root)]
    library <- installedNames id
    assertEqual "the library only" [] library
    tool <- installedNames (\r -> r {requestExecutables = Just ["tool"]})
    assertEqual "the library only, for the executable tool" [] tool
    tests <- installedNames (\r -> r {requestTestSuites = True})
    assertEqual "the library only, for the test suites" [] tests

-- With @tests: True@, each project package is a whole package. Only a
-- root has the components that the command selects. A project package that
-- a root depends on gives its library, so its plan has the dependencies of
-- the library only. Before, its plan also had the dependencies of its
-- executables, which the solution does not have, and the plan stopped at a
-- missing key.
test_plansWholeProjectDependency :: Assertion
test_plansWholeProjectDependency =
  withTempDir "aihc-package-project-dependency" $ \directory -> do
    forM_ ["app", "lib", "libtooldep"] $ \name -> createDirectoryIfMissing True (directory </> name)
    writeFile (directory </> "app" </> "app.cabal") (cabalFile "app" "0.1" [] ["build-depends: base, lib"])
    writeFile
      (directory </> "lib" </> "lib.cabal")
      ( cabalFile "lib" "1.0" [] ["build-depends: base"]
          <> unlines ["executable libtool", "  main-is: Main.hs", "  build-depends: base, libtooldep"]
      )
    writeFile (directory </> "libtooldep" </> "libtooldep.cabal") (cabalFile "libtooldep" "1.0" [] ["build-depends: base"])
    writeFile (directory </> "cabal.project") "packages: app lib libtooldep\ntests: True\n"
    cache <- newDescriptionCache
    project <- loadProject cache (directory </> "cabal.project")
    let request =
          PlanRequest
            { requestRoots = [RootLocal (directory </> "app")],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Nothing,
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    planned <- planPackages (withProject project request)
    libPlan <- maybe (assertFailure "the plan has no lib") pure (Map.lookup (mkPackageName "lib") (plannedPlans planned))
    assertEqual
      "the dependencies of the library of lib"
      ["aihc-base", "aihc-prim"]
      (map (unPackageName . planName) (planDependencyPlans libPlan))

-- The root needs versions of base and template-haskell that aihc does not
-- have. A strict plan fails. A flexible plan takes the standins.
-- | A plan that fails stops its background questions before it gives the
-- failure. Otherwise, a background thread shows a message while the caller
-- shows the failure, and the characters of the two mix on stderr.
--
-- The root needs a version of dep that Hackage does not have. The solver
-- gives a hint for dep, and a background thread asks for the versions of
-- dep. That thread waits in its question until the plan ends. It must not
-- continue then.
test_stopsBackgroundQuestions :: Assertion
test_stopsBackgroundQuestions =
  withTempDir "aihc-package-plan" $ \directory -> do
    let root = directory </> "root"
        queryDirectory = hackageQueryDir (testCache directory)
    createDirectoryIfMissing True root
    createDirectoryIfMissing True (queryDirectory </> "versions")
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base, dep ==2.0"])
    writeFile (queryDirectory </> "versions" </> "dep.json") "{\"1.0\":\"normal\"}"
    queries <- newHackageQueries (offlineQueries directory)
    planThread <- myThreadId
    asked <- newEmptyMVar
    planEnded <- newEmptyMVar
    outcome <- newEmptyMVar
    let source = hackageSourceFor queries
        -- The solver asks only after a background thread asked. The
        -- background thread answers only after the plan ended.
        releases name = do
          self <- myThreadId
          if self == planThread
            then readMVar asked
            else do
              _ <- tryPutMVar asked ()
              (readMVar planEnded >> void (tryPutMVar outcome "continued"))
                `onException` tryPutMVar outcome "stopped"
          hackageReleases source name
        request =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Just source {hackageReleases = releases},
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = CoreLibsFlexible,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    planned <- try (planPackages request)
    case planned of
      Right _ -> assertFailure "the plan must fail: Hackage has no dep ==2.0"
      Left err -> assertBool (show err) ("dep" `isInfixOf` show (err :: IOException))
    putMVar planEnded ()
    result <- takeMVar outcome
    assertEqual "the background question after the plan" "stopped" result

test_coreLibsMode :: Assertion
test_coreLibsMode =
  withTempDir "aihc-package-core-libs" $ \directory -> do
    let root = directory </> "root"
    createDirectoryIfMissing True root
    writeFile (root </> "root.cabal") (cabalFile "root" "0.1" [] ["build-depends: base <4, template-haskell ==2.21.*"])
    let request mode =
          PlanRequest
            { requestRoots = [RootLocal root],
              requestGoals = [],
              requestExecutables = Nothing,
              requestTestSuites = False,
              requestCheckBuildTools = True,
              requestProjectPackages = Map.empty,
              requestWholePackages = Set.empty,
              requestWorkspaces = [],
              requestHackage = Nothing,
              requestPlatform = (Linux, X86_64),
              requestConstraints = [],
              requestPatches = Nothing,
              requestCoreLibs = mode,
              requestPins = Map.empty,
              requestLockFile = Nothing,
              requestLockMode = LockNormal,
              requestAllowKnownBad = False,
              requestPkgConfigModules = Nothing,
              requestVerbose = const (pure ())
            }
    strict <- try (planPackages (request CoreLibsStrict)) :: IO (Either IOException PlannedPackages)
    assertBool "a strict plan fails" (either (const True) (const False) strict)
    flexible <- planPackages (request CoreLibsFlexible)
    assertBool
      "a flexible plan has the standins"
      (all (`Map.member` plannedSolution flexible) (map mkPackageName ["aihc-base", "aihc-template-haskell"]))

-- | A project with the package root and two local dependencies. The
-- executable of root uses tooldep and its test suite uses testdep. The
-- request selects no executable and no test suite.
writeWholeProjectFixture :: FilePath -> IO PlanRequest
writeWholeProjectFixture directory = do
  let root = directory </> "root"
  forM_ ["root", "tooldep", "testdep"] $ \name -> createDirectoryIfMissing True (directory </> name)
  writeFile
    (root </> "root.cabal")
    ( cabalFile "root" "0.1" [] ["build-depends: base"]
        <> unlines ["executable tool", "  main-is: Main.hs", "  build-depends: base, tooldep"]
        <> unlines ["test-suite checks", "  type: exitcode-stdio-1.0", "  main-is: Checks.hs", "  build-depends: base, testdep"]
    )
  forM_ ["tooldep", "testdep"] $ \name ->
    writeFile (directory </> name </> (name <> ".cabal")) (cabalFile name "1.0" [] ["build-depends: base"])
  writeFile (directory </> "cabal.project") "packages: root tooldep testdep\n"
  pure
    PlanRequest
      { requestRoots = [RootLocal root],
        requestGoals = [],
        requestExecutables = Just [],
        requestTestSuites = False,
        requestCheckBuildTools = True,
        requestProjectPackages = Map.empty,
        requestWholePackages = Set.empty,
        requestWorkspaces = [],
        requestHackage = Nothing,
        requestPlatform = (Linux, X86_64),
        requestConstraints = [],
        requestPatches = Nothing,
        requestCoreLibs = CoreLibsFlexible,
        requestPins = Map.empty,
        requestLockFile = Nothing,
        requestLockMode = LockNormal,
        requestAllowKnownBad = False,
        requestPkgConfigModules = Nothing,
        requestVerbose = const (pure ())
      }

-- | A fresh directory under the system temporary directory, removed
-- afterwards. The temporary file only reserves a unique name.
withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir prefix action = do
  tmp <- getTemporaryDirectory
  bracket
    ( do
        (path, handle) <- openTempFile tmp prefix
        hClose handle
        removeFile path
        createDirectory path
        pure path
    )
    removeDirectoryRecursive
    action
