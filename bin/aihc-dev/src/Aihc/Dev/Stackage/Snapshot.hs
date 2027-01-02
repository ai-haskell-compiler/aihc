-- | The packages of a Stackage snapshot, and a flag assignment for each.
--
-- A snapshot has one version of each package. Thus there is no version to
-- solve. The plan of a package only selects its Cabal flags, so that its
-- dependencies are in the snapshot.
module Aihc.Dev.Stackage.Snapshot
  ( Snapshot (..),
    resolveSnapshot,
    loadSnapshot,
    PlannedPackage (..),
    planSnapshot,
    withoutPackages,
    needsAbsentPackage,
    needsWindows,
    needsCustomSetup,
    setupModules,
  )
where

import Aihc.Cabal (Package, flagDefault, flagManual, packageFlags)
import Aihc.Cabal qualified as Cabal
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (Arch, FlagAssignment, OS, PackageName, mkFlagAssignment, mkFlagName, mkPackageName, unPackageName, withinRange)
import Aihc.Hackage.Release (emulatedGhc, releaseHackageBootLibraries, showVersionBranch)
import Aihc.Http (HttpClient, httpGet, newHttpClient)
import Aihc.PackagePlan (packageAliases)
import Aihc.PackagePlan.Solver (candidateDependencies, searchableFlags, unbuildableLibraries, usedSubLibraries)
import Data.ByteString.Lazy qualified as BL
import Data.Char (isDigit)
import Data.Graph (flattenSCC, stronglyConnComp)
import Data.List (find, isPrefixOf, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time.Calendar (fromGregorianValid)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))
import Text.Read (readMaybe)

data Snapshot = Snapshot
  { -- | The full name, such as @lts-25.2@.
    snapshotName :: !Text,
    -- | The version of the GHC of the snapshot.
    snapshotCompiler :: !Text,
    -- | The version of each Hackage package, the boot packages included.
    snapshotPackages :: !(Map Text Text),
    snapshotFlags :: !(Map Text (Map Text Bool))
  }
  deriving (Eq, Show)

-- | Change a name with no minor version, such as @lts-25@ or @lts25@, to
-- the name of its newest snapshot. A full name does not change.
resolveSnapshot :: String -> IO Text
resolveSnapshot given
  | [year, month, day] <- pieces, "nightly" `isPrefixOf` given, Just _ <- fromGregorianValid (toInteger year) month day = pure (T.pack given)
  | "lts" `isPrefixOf` given, [major, minor] <- pieces = pure (ltsName major minor)
  | "lts" `isPrefixOf` given, [major] <- pieces = do
      client <- newHttpClient
      newest client major Nothing 0
  | otherwise = ioError (userError ("Unknown snapshot name: " <> given <> ". Give lts-X, lts-X.Y, or nightly-YYYY-MM-DD."))
  where
    pieces = numbers given
    ltsName major minor = T.pack ("lts-" <> show major <> "." <> show minor)
    -- The snapshots of an LTS version have consecutive numbers.
    newest :: HttpClient -> Int -> Maybe Text -> Int -> IO Text
    newest client major found minor = do
      let name = ltsName major minor
      result <- httpGet client (snapshotUrl name)
      case (result, found) of
        (Right _, _) -> newest client major (Just name) (minor + 1)
        (Left _, Just latest) -> pure latest
        (Left problem, Nothing) -> ioError (userError ("Could not find the snapshot " <> given <> ": " <> problem))

numbers :: String -> [Int]
numbers text =
  case dropWhile (not . isDigit) text of
    "" -> []
    rest -> let (digits, others) = span isDigit rest in fromMaybe 0 (readMaybe digits) : numbers others

snapshotUrl :: Text -> String
snapshotUrl name =
  "https://raw.githubusercontent.com/commercialhaskell/stackage-snapshots/master/" <> case numbers (T.unpack name) of
    [year, month, day] -> "nightly/" <> show year <> "/" <> show month <> "/" <> show day <> ".yaml"
    pieces -> "lts/" <> foldr1 (\left right -> left <> "/" <> right) (map show pieces) <> ".yaml"

-- | Read a snapshot. The directory keeps the downloads, because a snapshot
-- does not change.
loadSnapshot :: FilePath -> Text -> IO Snapshot
loadSnapshot directory name = do
  createDirectoryIfMissing True directory
  client <- newHttpClient
  text <- cached client (directory </> "snapshot.yaml") (snapshotUrl name)
  snapshot <- either failure pure (parseSnapshot name text)
  hints <- cached client (directory </> "global-hints.yaml") "https://raw.githubusercontent.com/commercialhaskell/stackage-content/master/stack/global-hints.yaml"
  let boot = parseGlobalHints (snapshotCompiler snapshot) hints
      -- A core library of aihc replaces each of these packages, or the
      -- package is a part of GHC. The emulated GHC names the parts of GHC
      -- that aihc takes from Hackage.
      replaced package = Map.member (mkPackageName (T.unpack package)) packageAliases || "ghc" `T.isPrefixOf` package || package `elem` ["haddock-api", "Win32", "system-cxx-std-lib"]
      fromHackage = Map.fromList [(T.pack package, T.pack (showVersionBranch version)) | (package, version) <- releaseHackageBootLibraries emulatedGhc]
  if Map.null boot
    then failure ("global-hints.yaml has no boot packages for GHC " <> T.unpack (snapshotCompiler snapshot))
    else pure snapshot {snapshotPackages = Map.unions [snapshotPackages snapshot, Map.filterWithKey (\package _ -> not (replaced package)) boot, fromHackage]}
  where
    failure :: String -> IO a
    failure problem = ioError (userError ("The snapshot " <> T.unpack name <> ": " <> problem))
    cached client path url = do
      exists <- doesFileExist path
      if exists
        then TIO.readFile path
        else do
          bytes <- httpGet client url >>= either failure pure
          -- A run that stops here must not leave a part of the file.
          BL.writeFile (path <> ".partial") bytes
          renameFile (path <> ".partial") path
          pure (TE.decodeUtf8Lenient (BL.toStrict bytes))

-- | Read the packages, the flags and the compiler of a snapshot file. The
-- file has a simple form, so this function does not need a YAML library.
parseSnapshot :: Text -> Text -> Either String Snapshot
parseSnapshot name text
  | T.null compiler = Left "the file gives no compiler"
  | Map.null packages = Left "the file gives no packages"
  | otherwise = Right (Snapshot name compiler packages flags)
  where
    sections = sectionsOf (T.lines text)
    section key = concat [body | (found, body) <- sections, found == key]
    compiler = fromMaybe "" (listToMaybe [version | line <- section "resolver", Just version <- [T.stripPrefix "compiler: ghc-" (T.strip line)]])
    packages =
      Map.fromList
        [ (T.dropEnd 1 package, version)
        | line <- section "packages",
          Just release <- [T.stripPrefix "- hackage: " line],
          let (package, version) = T.breakOnEnd "-" (T.takeWhile (/= '@') (T.strip release)),
          not (T.null package)
        ]
    flags =
      Map.fromList
        [ (package, Map.fromList [(T.strip flag, T.strip value == "true") | line <- body, (flag, value) <- [T.drop 1 <$> T.breakOn ":" line]])
        | (package, body) <- sectionsOf (map (T.drop 2) (section "flags"))
        ]

-- | The version of each boot package of a GHC, from @global-hints.yaml@.
parseGlobalHints :: Text -> Text -> Map Text Text
parseGlobalHints compiler text =
  Map.fromList
    [ (T.strip package, T.filter (`notElem` ("'\"" :: String)) (T.strip version))
    | (key, body) <- sectionsOf (T.lines text),
      key == "ghc-" <> compiler,
      line <- body,
      (package, version) <- [T.drop 1 <$> T.breakOn ":" line],
      not (T.null version)
    ]

-- | The keys that start at the first column, each with the lines below it.
sectionsOf :: [Text] -> [(Text, [Text])]
sectionsOf textLines =
  case dropWhile inside textLines of
    [] -> []
    key : rest ->
      let (body, others) = span inside rest
       in (T.takeWhile (/= ':') key, filter (not . T.null . T.strip) body) : sectionsOf others
  where
    inside line = T.null line || T.head line `elem` (" -#" :: String)

-- | A package of the snapshot with its selected flags.
data PlannedPackage = PlannedPackage
  { plannedPackageName :: !PackageName,
    plannedPackageFlags :: !FlagAssignment,
    -- | The sub-libraries that other packages use.
    plannedPackageSubLibraries :: !(Set Text),
    -- | The dependencies of the libraries that the snapshot has.
    plannedPackageDependencies :: ![PackageName],
    -- | The dependencies that the snapshot does not have.
    plannedPackageAbsent :: ![PackageName]
  }
  deriving (Eq, Show)

-- | Select the flags of each package, and put the packages in dependency
-- order. The keys are the canonical names.
planSnapshot :: (OS, Arch) -> Set PackageName -> Map Text (Map Text Bool) -> Map PackageName Package -> [PlannedPackage]
planSnapshot platform coreLibraries givenFlags descriptions = ordered (settle Map.empty)
  where
    -- The use of a sub-library adds the dependencies of that library. The
    -- sets only grow, thus this ends.
    settle demanded =
      let planned = Map.mapWithKey (\name -> planPackage name (Map.findWithDefault Set.empty name demanded)) descriptions
          used =
            Map.unionsWith
              Set.union
              [ MonoidMap.toMap (usedSubLibraries platform packageAliases (plannedPackageFlags package) (plannedPackageSubLibraries package) Nothing description)
              | (package, description) <- Map.elems (Map.intersectionWith (,) planned descriptions)
              ]
          next = Map.unionWith Set.union demanded used
       in if next == demanded then Map.elems planned else settle next

    planPackage name demanded description =
      PlannedPackage
        { plannedPackageName = name,
          plannedPackageFlags = flags,
          plannedPackageSubLibraries = demanded,
          plannedPackageDependencies = present,
          plannedPackageAbsent = absent
        }
      where
        fixed = Map.mapKeys (mkFlagName . T.unpack) (Map.findWithDefault Map.empty (T.pack (unPackageName name)) givenFlags)
        defaults = Map.fromList [(Cabal.flagName flag, flagDefault flag) | flag <- packageFlags description, not (flagManual flag)]
        -- An assignment near the defaults comes first. The limit keeps the
        -- number of the assignments small.
        choices = take 8 [flag | flag <- searchableFlags platform Nothing description, Map.notMember flag fixed]
        assignments = map (mkFlagAssignment . Map.toList . Map.union fixed . Map.fromList) (mapM (\flag -> let value = Map.findWithDefault True flag defaults in [(flag, value), (flag, not value)]) choices)
        needs assignment = Map.toList (candidateDependencies platform packageAliases coreLibraries assignment demanded Nothing description)
        available (dependency, _) = Map.member dependency descriptions
        inRange (dependency, range) = maybe False ((`withinRange` range) . Cabal.packageVersion) (Map.lookup dependency descriptions) || dependency `Set.member` coreLibraries
        -- An assignment with a library that is not buildable can have no
        -- dependencies. It is not a good assignment.
        buildable assignment = null (unbuildableLibraries platform assignment demanded description)
        flags =
          fromMaybe (maybe (mkFlagAssignment (Map.toList fixed)) id (listToMaybe assignments)) $
            listToMaybe [found | test <- [all inRange, all available], Just found <- [find (\assignment -> buildable assignment && test (needs assignment)) assignments]]
        (present, absent) = partition (`Map.member` descriptions) (implicit (map fst (needs flags)))
        -- The syntax uses names of the primitive package, thus each package
        -- can see it.
        implicit dependencies
          | unPackageName name `elem` ["aihc-prim", "aihc-rts"] || primitive `elem` dependencies = dependencies
          | otherwise = primitive : dependencies
        primitive = mkPackageName "aihc-prim"

    ordered planned = concatMap flattenSCC (stronglyConnComp [(package, plannedPackageName package, plannedPackageDependencies package) | package <- planned])

-- | Remove packages from a plan, and also each package above them. The plan
-- is in dependency order. The second result is the names that are gone.
withoutPackages :: Set PackageName -> [PlannedPackage] -> ([PlannedPackage], Set PackageName)
withoutPackages unwanted planned = (filter ((`Set.notMember` gone) . plannedPackageName) planned, gone)
  where
    gone = grow (Set.intersection unwanted (Set.fromList (map plannedPackageName planned)))
    -- Packages can depend on each other through their sub-libraries, thus
    -- one pass in dependency order is not always sufficient.
    grow found
      | next == found = found
      | otherwise = grow next
      where
        next = foldl' add found planned
        add below package
          | any (`Set.member` below) (plannedPackageDependencies package) = Set.insert (plannedPackageName package) below
          | otherwise = below

-- | The packages that need a package that the snapshot does not have, such as
-- the library @ghc@, or @Win32@ on Linux. The argument has the packages of the
-- snapshot. If the preparation could not read one of these, the packages above
-- it are not in the result. Thus a failure of the network does not make the
-- corpus smaller.
needsAbsentPackage :: Set PackageName -> [PlannedPackage] -> Set PackageName
needsAbsentPackage inSnapshot planned =
  Set.fromList [plannedPackageName package | package <- planned, any (`Set.notMember` inSnapshot) (plannedPackageAbsent package)]

-- | The packages that compile only on Windows, and what they need. aihc has no
-- target for Windows. The dependencies of these packages do not show this, thus
-- 'needsAbsentPackage' does not find them.
needsWindows :: Map PackageName Text
needsWindows = Map.fromList [(mkPackageName "windns", "the header of the DNS library of Windows")]

-- | The exposed modules of the library of a package that only its custom
-- @Setup.hs@ can make. The argument has the modules with a source file. The
-- preparation runs no @Setup.hs@. Most packages with a custom @Setup.hs@
-- compile without it, and they stay in the corpus. A library can also list
-- a hidden module that it does not import, thus a hidden module is not in
-- the result.
setupModules :: HackageCabal.BuildContext -> Package -> [Text] -> [Text]
setupModules context description present
  | HackageCabal.packageBuildType description `elem` [HackageCabal.Custom, HackageCabal.Hooks] =
      [ name
      | (_, tree) <- HackageCabal.installedLibraryTrees evalCond (HackageCabal.contextSubLibraries context) description,
        let build = HackageCabal.collectMergedBuildInfo evalCond tree,
        HackageCabal.isBuildable build,
        name <- Cabal.autogenModules build,
        name `elem` Cabal.exposedModules build,
        name `notElem` present,
        -- Cabal makes these two, not the program of the package.
        not (any (`T.isPrefixOf` name) ["Paths_", "PackageInfo_"])
      ]
  | otherwise = []
  where
    evalCond = HackageCabal.conditionEvaluatorIn context description

-- | The packages whose library does not compile without the CPP macros that
-- their @Setup.hs@ gives, and what is missing. The Cabal file does not show
-- this. 'setupModules' finds the packages with modules from @Setup.hs@.
needsCustomSetup :: Map PackageName Text
needsCustomSetup =
  Map.fromList
    [ (mkPackageName "ghc-paths", "the CPP macros with the paths of GHC"),
      (mkPackageName "nix-paths", "the CPP macros with the paths of the Nix tools")
    ]
