-- |
-- Module      : Aihc.PackagePlan.Project
-- Description : The cabal.project file
--
-- A project file names the local packages of a project and the constraints
-- of its plan, as @cabal@ reads it. The file is found in the working
-- directory or in a parent directory, and the files @FILE.freeze@ and
-- @FILE.local@ add to it when they exist.
--
-- These fields have an effect:
--
-- * @packages@ and @optional-packages@: directories, @.cabal@ files, or
--   globs of them, relative to the directory of the project file. A glob
--   can use @*@ in a path segment and @{a,b}@ alternatives. An entry of
--   @packages@ must match a package. An entry of @optional-packages@ can
--   match none.
--
-- * @constraints@: version and flag constraints. The @any.@ qualifier is
--   the same as no qualifier. A constraint on a setup dependency, and a
--   constraint such as @installed@ or @test@, do not change the plan of a
--   library or an executable, so they have no effect.
--
-- * @flags@ in a @package NAME@ section: the flag constraints of NAME.
--
-- * @tests@: with @True@, the plan of a project package includes all of
--   its components: the library, each executable, and each test suite, as
--   with @cabal@. Then each command that plans the package makes the same
--   plan, and one lock file is correct for all of them.
--
-- The project file does not support conditionals, @import@ and
-- @source-repository-package@. Such a file is an error, because a plan
-- without them can be a different plan. The other fields, such as @jobs@,
-- do not change the plan, and the parser ignores them.
module Aihc.PackagePlan.Project
  ( -- * The project file
    ProjectConfig (..),
    parseProjectConfig,
    projectFileName,

    -- * Projects
    Project (..),
    ProjectPackage (..),
    ProjectSelection (..),
    selectProject,
    findProjectFile,
    loadProject,
    projectPackageAt,
    withProject,

    -- * Targets
    ProjectComponent (..),
    ProjectTarget (..),
    parseProjectTarget,
    resolveProjectTarget,
  )
where

import Aihc.Cabal (Component (..), ComponentKind (..), Package (..))
import Aihc.Hackage.Package (PackageName, mkFlagName, mkPackageName, packageNameOf, unPackageName)
import Aihc.PackagePlan (DescriptionCache, PlanRequest (..), cachedSourcePackageDescriptionAt, parseConstraint, parseDescriptionsAhead)
import Aihc.PackagePlan.Solver (Constraint (..))
import Control.Monad (forM, unless, void, when)
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.List (isPrefixOf, isSuffixOf, nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import System.Directory
  ( canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    getCurrentDirectory,
    getHomeDirectory,
    listDirectory,
  )
import System.FilePath (isAbsolute, joinPath, splitDirectories, takeDirectory, (</>))

-- | The name of the project file that @cabal@ looks for.
projectFileName :: FilePath
projectFileName = "cabal.project"

-- | The fields of a project file that change a plan.
data ProjectConfig = ProjectConfig
  { projectConfigPackages :: ![String],
    projectConfigOptionalPackages :: ![String],
    -- | The constraints of the @constraints@ field and of the @flags@ of
    -- each @package@ section, in file order.
    projectConfigConstraints :: ![Constraint],
    -- | The value of the @tests@ field. A later file, such as the
    -- @.local@ file, replaces the value of an earlier one.
    projectConfigTests :: !(Maybe Bool)
  }
  deriving (Eq, Show)

instance Semigroup ProjectConfig where
  ProjectConfig a b c d <> ProjectConfig a' b' c' d' = ProjectConfig (a <> a') (b <> b') (c <> c') (maybe d Just d')

instance Monoid ProjectConfig where
  mempty = ProjectConfig [] [] [] Nothing

-- | One line of a project file without its indentation. Comment lines and
-- blank lines are not lines.
data Line = Line !Int !String

-- | A field with its value, or a section with its header and body.
data Item
  = Field !String !String
  | Section ![String] ![Item]

-- | Parse the text of a project file.
parseProjectConfig :: String -> Either String ProjectConfig
parseProjectConfig text = mconcat <$> mapM topItem (items (projectLines text))
  where
    topItem item =
      case item of
        Field name value ->
          case name of
            "packages" -> Right mempty {projectConfigPackages = entries value}
            "optional-packages" -> Right mempty {projectConfigOptionalPackages = entries value}
            "constraints" -> (\cs -> mempty {projectConfigConstraints = cs}) . concat <$> mapM projectConstraint (constraintItems value)
            "tests" -> (\on -> mempty {projectConfigTests = Just on}) <$> boolean name value
            "import" -> Left "aihc does not support import in a project file"
            _ -> Right mempty
        Section header body ->
          case map (map toLower) header of
            ["package", "*"] -> Right mempty
            ["package", _] -> packageSection (header !! 1) body
            "source-repository-package" : _ -> Left "aihc does not support source-repository-package in a project file"
            keyword : _
              | keyword `elem` ["if", "elif", "else"] -> Left "aihc does not support conditionals in a project file"
            _ -> Right mempty

    packageSection name body = do
      let package = mkPackageName name
      flags <- forM [value | Field "flags" value <- body] (mapM flagWord . words)
      pure mempty {projectConfigConstraints = [ConstraintFlag package flag on | (flag, on) <- concat flags]}

    flagWord word =
      case word of
        '+' : flag@(_ : _) -> Right (mkFlagName flag, True)
        '-' : flag@(_ : _) -> Right (mkFlagName flag, False)
        flag@(c : _) | isAlphaNum c -> Right (mkFlagName flag, True)
        _ -> Left ("Invalid flag in a project file: " <> word)

    boolean name value =
      case map toLower <$> words value of
        ["true"] -> Right True
        ["false"] -> Right False
        _ -> Left ("Invalid value of " <> name <> " in a project file: expected True or False")

    -- The entries of a list of paths, separated by white space or commas.
    entries = words . map (\c -> if c == ',' then ' ' else c)

-- | The constraints of one item of the @constraints@ field.
projectConstraint :: String -> Either String [Constraint]
projectConstraint item =
  case words item of
    [] -> Right []
    qualified : rest ->
      case qualifier qualified of
        Nothing -> Right []
        Just name
          | rest `elem` [["installed"], ["source"], ["test"], ["bench"], ["benchmarks"], ["tests"]] -> Right []
          | otherwise -> parseConstraint (unwords (name : rest))
  where
    -- The package of a qualified name, or 'Nothing' for a setup qualifier.
    qualifier name
      | Just rest <- T.stripPrefix "any." (T.pack name) = Just (T.unpack rest)
      | "setup." `isPrefixOf` name = Nothing
      | ':' `elem` name = Nothing
      | otherwise = Just name

-- | The items of a @constraints@ value: commas separate them, but not a
-- comma inside the braces of a version set such as @== { 1.0, 1.1 }@.
constraintItems :: String -> [String]
constraintItems = filter (not . all isSpace) . go (0 :: Int) ""
  where
    go _ current [] = [reverse current]
    go depth current (c : rest) =
      case c of
        ',' | depth == 0 -> reverse current : go depth "" rest
        '{' -> go (depth + 1) (c : current) rest
        '}' -> go (max 0 (depth - 1)) (c : current) rest
        _ -> go depth (c : current) rest

projectLines :: String -> [Line]
projectLines = mapMaybe line . lines
  where
    line raw =
      let text = filter (/= '\r') raw
          (indent, rest) = span (`elem` [' ', '\t']) text
       in if all isSpace rest || "--" `isPrefixOf` rest
            then Nothing
            else Just (Line (length indent) (dropWhileEnd isSpace rest))
    dropWhileEnd p = reverse . dropWhile p . reverse

-- | Group lines by indentation. A line with a field name and a colon starts
-- a field, and the lines below it with more indentation continue its
-- value. Any other line is the header of a section, and the lines below it
-- with more indentation are its body.
items :: [Line] -> [Item]
items [] = []
items (Line indent text : rest) =
  let (body, after) = span (\(Line i _) -> i > indent) rest
   in case fieldName text of
        Just (name, value) -> Field name (unlines (value : [t | Line _ t <- body])) : items after
        Nothing -> Section (words text) (items body) : items after
  where
    fieldName line =
      let (name, after) = span (\c -> isAlphaNum c || c `elem` ['-', '_']) line
       in case dropWhile (== ' ') after of
            ':' : value | not (null name) -> Just (map toLower name, value)
            _ -> Nothing

-- | A project: its file, its local packages, and the constraints its plan
-- takes.
data Project = Project
  { projectFile :: !FilePath,
    projectRoot :: !FilePath,
    projectPackages :: !(Map PackageName ProjectPackage),
    projectConstraints :: ![Constraint],
    -- | The plan of a project package includes all of its components.
    projectTests :: !Bool
  }
  deriving (Eq, Show)

-- | A local package of a project.
data ProjectPackage = ProjectPackage
  { -- | The canonical path of the package directory.
    projectPackageDirectory :: !FilePath,
    -- | The names of the executables, buildable or not, in file order.
    projectPackageExecutables :: ![String],
    -- | The names of the test suites, buildable or not, in file order.
    projectPackageTestSuites :: ![String]
  }
  deriving (Eq, Show)

-- | How a command finds its project.
data ProjectSelection
  = -- | Look for @cabal.project@ in the working directory and its parents.
    ProjectSearch
  | -- | Use this project file.
    ProjectFileAt !FilePath
  | -- | Use no project.
    ProjectIgnored
  deriving (Eq, Show)

-- | Load the project that the selection names, if there is one.
selectProject :: DescriptionCache -> ProjectSelection -> IO (Maybe Project)
selectProject cache selection =
  case selection of
    ProjectIgnored -> pure Nothing
    ProjectFileAt path -> do
      exists <- doesFileExist path
      unless exists (ioError (userError ("The project file " <> path <> " does not exist")))
      Just <$> loadProject cache path
    ProjectSearch -> do
      found <- findProjectFile =<< getCurrentDirectory
      traverse (loadProject cache) found

-- | The first @cabal.project@ in the directory or in one of its parents.
findProjectFile :: FilePath -> IO (Maybe FilePath)
findProjectFile start = canonicalizePath start >>= go
  where
    go directory = do
      let candidate = directory </> projectFileName
      exists <- doesFileExist candidate
      let parent = takeDirectory directory
      if exists
        then pure (Just candidate)
        else if parent == directory then pure Nothing else go parent

-- | Read a project file, its @.freeze@ file and its @.local@ file, and find
-- its packages.
loadProject :: DescriptionCache -> FilePath -> IO Project
loadProject cache path = do
  file <- canonicalizePath path
  let root = takeDirectory file
  configs <- forM [file, file <> ".freeze", file <> ".local"] $ \candidate -> do
    exists <- doesFileExist candidate
    if not exists
      then pure mempty
      else do
        text <- readFile candidate
        either (\problem -> ioError (userError (candidate <> ": " <> problem))) pure (parseProjectConfig text)
  let config = mconcat configs
  when (null (projectConfigPackages config) && null (projectConfigOptionalPackages config)) $
    ioError (userError ("The project file " <> file <> " names no packages"))
  required <- forM (projectConfigPackages config) $ \entry -> do
    found <- packageDirectories root entry
    when (null found) $
      ioError (userError ("The entry " <> entry <> " of " <> file <> " matches no package"))
    pure found
  optional <- mapM (packageDirectories root) (projectConfigOptionalPackages config)
  let directories = nub (concat required <> concat optional)
  -- The loop below reads the packages one after the other. This parses
  -- their Cabal files first, at the same time.
  parseDescriptionsAhead [void (cachedSourcePackageDescriptionAt cache directory) | directory <- directories]
  packages <- forM directories $ \directory -> do
    (_, description) <- cachedSourcePackageDescriptionAt cache directory
    let executables = [T.unpack name | Component (Executable name) _ <- packageComponents description]
        testSuites = [T.unpack name | Component (TestSuite name) _ <- packageComponents description]
    pure (packageNameOf description, ProjectPackage directory executables testSuites)
  let duplicates = [name | (name, count) <- Map.toList (Map.fromListWith (+) [(name, 1 :: Int) | (name, _) <- packages]), count > 1]
  unless (null duplicates) $
    ioError (userError ("The project " <> file <> " has more than one package " <> unwords (map unPackageName duplicates)))
  pure
    Project
      { projectFile = file,
        projectRoot = root,
        projectPackages = Map.fromList packages,
        projectConstraints = projectConfigConstraints config,
        projectTests = projectConfigTests config == Just True
      }

-- | The canonical package directories that one entry of @packages@ names.
packageDirectories :: FilePath -> String -> IO [FilePath]
packageDirectories root entry = do
  when ("://" `T.isInfixOf` T.pack entry || ".tar.gz" `isSuffixOf` entry) $
    ioError (userError ("aihc does not support the project package " <> entry <> ": use a local directory"))
  home <- getHomeDirectory
  let expanded = case entry of
        '~' : '/' : rest -> home </> rest
        _ -> entry
      absolute = if isAbsolute expanded then expanded else root </> expanded
  matches <- concat <$> mapM globPaths (expandBraces absolute)
  directories <- forM matches $ \match ->
    if ".cabal" `isSuffixOf` match
      then do
        isFile <- doesFileExist match
        pure [takeDirectory match | isFile]
      else do
        isDirectory <- doesDirectoryExist match
        hasCabal <- if isDirectory then any (".cabal" `isSuffixOf`) <$> listDirectory match else pure False
        pure [match | hasCabal]
  nub <$> mapM canonicalizePath (concat directories)

-- | Expand the @{a,b}@ alternatives of a glob.
expandBraces :: String -> [String]
expandBraces text =
  case break (== '{') text of
    (before, '{' : rest)
      | (inside, '}' : after) <- break (== '}') rest ->
          [before <> choice <> tail' | choice <- splitOn ',' inside, tail' <- expandBraces after]
    _ -> [text]
  where
    splitOn c s = case break (== c) s of
      (a, _ : b) -> a : splitOn c b
      (a, []) -> [a]

-- | The existing paths that a glob with @*@ in its segments matches.
globPaths :: FilePath -> IO [FilePath]
globPaths glob =
  case splitDirectories glob of
    [] -> pure []
    first : segments -> go first segments
  where
    go path [] = do
      exists <- (||) <$> doesFileExist path <*> doesDirectoryExist path
      pure [path | exists]
    go path (segment : rest)
      | segment == "." = go path rest
      | '*' `notElem` segment = go (joinPath [path, segment]) rest
      | otherwise = do
          isDirectory <- doesDirectoryExist path
          names <- if isDirectory then sort <$> listDirectory path else pure []
          let matching = [name | name <- names, not ("." `isPrefixOf` name) || "." `isPrefixOf` segment, matchSegment segment name]
          concat <$> mapM (\name -> go (path </> name) rest) matching

-- | Match one path segment against a glob in which @*@ matches any text.
matchSegment :: String -> String -> Bool
matchSegment glob name =
  case glob of
    [] -> null name
    '*' : rest -> any (matchSegment rest) (suffixes name)
    c : rest -> case name of
      n : names -> c == n && matchSegment rest names
      [] -> False
  where
    suffixes s =
      s : case s of
        [] -> []
        _ : xs -> suffixes xs

-- | The project package at a directory, if the directory is one.
projectPackageAt :: Project -> FilePath -> IO (Maybe PackageName)
projectPackageAt project directory = do
  canonical <- canonicalizePath directory
  pure (lookupDirectory canonical)
  where
    lookupDirectory canonical =
      case [name | (name, package) <- Map.toList (projectPackages project), projectPackageDirectory package == canonical] of
        name : _ -> Just name
        [] -> Nothing

-- | Give a plan request the packages and the constraints of a project. The
-- constraints of the project come before those of the command line.
withProject :: Project -> PlanRequest -> PlanRequest
withProject project request =
  request
    { requestProjectPackages = Map.map projectPackageDirectory (projectPackages project) <> requestProjectPackages request,
      requestConstraints = projectConstraints project <> requestConstraints request,
      requestWholePackages =
        if projectTests project
          then Map.keysSet (projectPackages project) <> requestWholePackages request
          else requestWholePackages request
    }

-- | A target as @cabal build@ names it.
data ProjectTarget
  = -- | @PKG@: a package of the project, or with no such package, the one
    -- executable or test suite of that name.
    TargetName !String
  | -- | @exe:NAME@ or @PKG:exe:NAME@.
    TargetExecutable !(Maybe String) !String
  | -- | @test:NAME@ or @PKG:test:NAME@.
    TargetTestSuite !(Maybe String) !String
  | -- | @PKG:NAME@: the executable or the test suite @NAME@ of @PKG@.
    TargetComponent !String !String
  deriving (Eq, Show)

-- | A component of a project package that a target selects.
data ProjectComponent
  = ProjectExecutable !String
  | ProjectTestSuite !String
  deriving (Eq, Ord, Show)

-- | Parse a target. A text without a colon is a name. Other forms that
-- @cabal@ accepts, such as @lib:NAME@ and @bench:NAME@, name components
-- that aihc does not build.
parseProjectTarget :: String -> Maybe ProjectTarget
parseProjectTarget text =
  case splitColons text of
    [name] | valid name -> Just (TargetName name)
    ["exe", name] | valid name -> Just (TargetExecutable Nothing name)
    ["test", name] | valid name -> Just (TargetTestSuite Nothing name)
    [package, "exe", name] | valid package, valid name -> Just (TargetExecutable (Just package) name)
    [package, "test", name] | valid package, valid name -> Just (TargetTestSuite (Just package) name)
    [package, name] | valid package, valid name, package `notElem` kinds -> Just (TargetComponent package name)
    _ -> Nothing
  where
    kinds = ["lib", "flib", "exe", "test", "bench"]
    valid name = not (null name) && all (\c -> isAlphaNum c || c `elem` ['-', '_', '.']) name
    splitColons s = case break (== ':') s of
      (a, _ : b) -> a : splitColons b
      (a, []) -> [a]

-- | The package of a target and the components that it selects. An empty
-- list selects the whole package. A name that is neither a package nor a
-- component of the project is 'Nothing', and a component target that the
-- project does not have is an error.
resolveProjectTarget :: Project -> ProjectTarget -> Either String (Maybe (PackageName, [ProjectComponent]))
resolveProjectTarget project target =
  case target of
    TargetName name
      | Map.member (mkPackageName name) packages -> Right (Just (mkPackageName name, []))
      | otherwise ->
          case owners (anyComponent name) of
            [] -> Right Nothing
            [(package, component)] -> Right (Just (package, [component]))
            several -> Left (ambiguous name (map fst several))
    TargetExecutable package name -> inPackage package "executable" (ProjectExecutable name)
    TargetTestSuite package name -> inPackage package "test suite" (ProjectTestSuite name)
    TargetComponent packageText name -> do
      let package = mkPackageName packageText
      info <- packageInfo packageText
      case [component | component <- anyComponent name, has info component] of
        [] -> Left ("The package " <> packageText <> " has no executable or test suite " <> name)
        component : _ -> Right (Just (package, [component]))
  where
    packages = projectPackages project
    packageInfo packageText =
      maybe (Left ("The project " <> projectFile project <> " has no package " <> packageText)) Right (Map.lookup (mkPackageName packageText) packages)
    anyComponent name = [ProjectExecutable name, ProjectTestSuite name]
    componentName component =
      case component of
        ProjectExecutable name -> name
        ProjectTestSuite name -> name
    has info component =
      case component of
        ProjectExecutable name -> name `elem` projectPackageExecutables info
        ProjectTestSuite name -> name `elem` projectPackageTestSuites info
    owners components = [(package, component) | (package, info) <- Map.toList packages, component <- components, has info component]
    inPackage (Just packageText) kind component = do
      info <- packageInfo packageText
      if has info component
        then Right (Just (mkPackageName packageText, [component]))
        else Left ("The package " <> packageText <> " has no " <> kind <> " " <> componentName component)
    inPackage Nothing kind component =
      case owners [component] of
        [] -> Left ("The project " <> projectFile project <> " has no " <> kind <> " " <> componentName component)
        [(package, _)] -> Right (Just (package, [component]))
        several -> Left (ambiguous (componentName component) (map fst several))
    ambiguous name several =
      "More than one package of the project has the component " <> name <> ": " <> unwords (map unPackageName several) <> ". Use PKG:" <> name
