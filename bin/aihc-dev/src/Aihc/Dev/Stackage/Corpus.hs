-- | The files that @aihc-dev stackage@ keeps in its state directory: the
-- corpus, the known failures, and the events of a run.
--
-- The corpus has the text of each library module of a Stackage snapshot
-- after the preprocessors. A module with splices has the text that
-- @aihc flatten@ wrote. Thus a measured run needs no preprocessor, and it
-- runs no code of a package.
module Aihc.Dev.Stackage.Corpus
  ( -- * Files
    StatePaths (..),
    statePaths,
    withStateLock,

    -- * The corpus
    CorpusPackage (..),
    CorpusModule (..),
    CorpusProblem (..),
    corpusIdentity,
    renderCorpusPackage,
    parseCorpus,
    readCorpus,
    writeCorpus,
    replaceCorpus,

    -- * Known failures
    Phase (..),
    phaseName,
    parsePhase,
    Failure (..),
    failureHides,
    readFailures,
    appendFailure,
    writeFailures,

    -- * Events of a run
    Event (..),
    UnitCost (..),
    renderEvent,
    parseEvent,
    oneLine,

    -- * Text files
    readText,
    writeText,
  )
where

import Aihc.Cabal (ModuleRenaming (..))
import Aihc.Hackage.Mixin (PackageMixin)
import Aihc.Parser.Syntax (Extension, extensionName)
import Control.Exception (finally, tryJust)
import Control.Monad (guard, when)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Read (decimal)
import Data.Word (Word64)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hTryLock, hUnlock)
import System.Directory (doesFileExist, removeFile, renameFile)
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.IO (IOMode (ReadWriteMode), hClose, openFile)
import System.IO.Error (isAlreadyInUseError)

-- | Where the parts of the state of one snapshot are.
data StatePaths = StatePaths
  { stateRoot :: !FilePath,
    -- | The list of the packages and the modules of the corpus.
    stateIndex :: !FilePath,
    -- | The text of the modules, one directory for each package.
    stateText :: !FilePath,
    -- | The outputs of the preprocessors and of the configure scripts.
    stateWork :: !FilePath,
    -- | The packages that @aihc flatten@ wrote, and its logs.
    stateFlat :: !FilePath,
    stateFailures :: !FilePath,
    -- | The interfaces and the events of the current run.
    stateRun :: !FilePath,
    stateEvents :: !FilePath
  }

statePaths :: FilePath -> StatePaths
statePaths root =
  StatePaths
    { stateRoot = root,
      stateIndex = root </> "corpus.tsv",
      stateText = root </> "text",
      stateWork = root </> "work",
      stateFlat = root </> "flat",
      stateFailures = root </> "failures.tsv",
      stateRun = root </> "run",
      stateEvents = root </> "run" </> "events.tsv"
    }

-- | Run an action that uses the directory of a snapshot. A second action on
-- the same directory fails, because it would change the files of the first.
--
-- The processes that the action starts can keep the lock. Thus the lock
-- also protects from a process that continues after its parent.
withStateLock :: StatePaths -> IO a -> IO a
withStateLock paths action = do
  opened <- tryJust (guard . isAlreadyInUseError) (openFile (stateRoot paths </> "lock") ReadWriteMode)
  -- A different thread of this process can also have the file.
  case opened of
    Left () -> busy
    Right handle -> (`finally` hClose handle) $ do
      locked <- hTryLock handle ExclusiveLock
      if locked then action `finally` hUnlock handle else busy
  where
    busy = ioError (userError ("A different 'aihc-dev stackage' command uses " <> stateRoot paths <> ". Wait until it is complete."))

data CorpusPackage = CorpusPackage
  { corpusName :: !Text,
    corpusVersion :: !Text,
    -- | The names of the packages of the corpus that the package imports
    -- from. They are before the package in the corpus.
    corpusDependencies :: ![Text],
    -- | The dependencies that the corpus does not have.
    corpusAbsent :: ![Text],
    -- | Whether the package sees the quote library only through a package
    -- below its dependencies, as an install gives it.
    corpusQuoteLibraryBelow :: !Bool,
    -- | The modules that a package above can import, with the reexports.
    corpusExposed :: ![Text],
    -- | Each reexport with its original package unit and module.
    corpusReexports :: !(Map Text (Text, Text)),
    -- | The aliases that the modules of the package see.
    corpusAliases :: !(Map Text Text),
    -- | The Cabal mixins that change the modules of the dependencies.
    corpusMixins :: ![PackageMixin],
    corpusModules :: ![CorpusModule],
    corpusProblems :: ![CorpusProblem]
  }
  deriving (Eq, Show)

data CorpusModule = CorpusModule
  { corpusModuleName :: !Text,
    -- | The name of the source file in spans.
    corpusModuleFile :: !FilePath,
    corpusModuleText :: !FilePath,
    -- | The text of the boot file and its extensions.
    corpusModuleBoot :: !(Maybe (FilePath, [Extension])),
    corpusModuleBytes :: !Int,
    corpusModuleTokens :: !Int,
    corpusModuleExtensions :: ![Extension],
    -- | The module has a splice that is not expanded.
    corpusModuleSplices :: !Bool,
    -- | The module uses the quote library.
    corpusModuleQuotes :: !Bool
  }
  deriving (Eq, Show)

-- | A module that the preparation could not write, or a package when there
-- is no module name.
data CorpusProblem = CorpusProblem
  { problemModule :: !(Maybe Text),
    problemMessage :: !Text
  }
  deriving (Eq, Show)

-- | The package unit id.
corpusIdentity :: CorpusPackage -> Text
corpusIdentity package = corpusName package <> "-" <> corpusVersion package

-- | The lines of a package in the index. Each line starts with a letter
-- that gives its kind.
renderCorpusPackage :: CorpusPackage -> Text
renderCorpusPackage package =
  T.unlines $
    [ row ["P", corpusName package, corpusVersion package, if corpusQuoteLibraryBelow package then "quotes-below" else "-"],
      row ("D" : corpusDependencies package),
      row ("A" : corpusAbsent package),
      row ("E" : corpusExposed package)
    ]
      <> [row ["R", alias, unit, original] | (alias, (unit, original)) <- Map.toList (corpusReexports package)]
      <> [row ["L", alias, original] | (alias, original) <- Map.toList (corpusAliases package)]
      <> [row (["I", name] <> renamingFields renaming) | (name, renaming) <- corpusMixins package]
      <> [row ["S", number index, extensions] | (extensions, index) <- Map.toList sets]
      <> map moduleRow (corpusModules package)
      <> [row ["X", maybe "-" oneLine (problemModule problem), oneLine (problemMessage problem)] | problem <- corpusProblems package]
  where
    row = T.intercalate "\t"
    number = T.pack . show
    renamingFields renaming =
      case renaming of
        DefaultRenaming -> ["all"]
        HidingRenaming names -> "hiding" : names
        ModuleRenaming names -> "only" : concat [[original, name] | (original, name) <- names]
    renderSet = T.intercalate "," . map extensionName
    setsOf modu = corpusModuleExtensions modu : [extensions | Just (_, extensions) <- [corpusModuleBoot modu]]
    -- The modules of a package use only a small number of extension sets.
    sets = Map.fromList (zip (Map.keys (Map.fromList [(renderSet extensions, ()) | modu <- corpusModules package, extensions <- setsOf modu])) [0 :: Int ..])
    setIndex extensions = maybe "0" number (Map.lookup (renderSet extensions) sets)
    moduleRow modu =
      row
        [ "M",
          corpusModuleName modu,
          T.pack (corpusModuleFile modu),
          T.pack (corpusModuleText modu),
          number (corpusModuleBytes modu),
          number (corpusModuleTokens modu),
          setIndex (corpusModuleExtensions modu),
          flag (corpusModuleSplices modu),
          flag (corpusModuleQuotes modu),
          maybe "-" (T.pack . fst) (corpusModuleBoot modu),
          maybe "-" (setIndex . snd) (corpusModuleBoot modu)
        ]
    flag value = if value then "1" else "0"

-- | The packages of an index, in dependency order. The lines of a package
-- are read only when a caller reads the package.
readCorpus :: FilePath -> IO [CorpusPackage]
readCorpus path = map (mapTextPaths (takeDirectory path </>)) . parseCorpus <$> readText path

-- | Write an index. The index gives the text files relative to its own
-- directory. Thus a different machine can use a copy of the directory.
writeCorpus :: FilePath -> [CorpusPackage] -> IO ()
writeCorpus path = writeText path . T.concat . map (renderCorpusPackage . mapTextPaths (makeRelative (takeDirectory path)))

mapTextPaths :: (FilePath -> FilePath) -> CorpusPackage -> CorpusPackage
mapTextPaths change package = package {corpusModules = map changeModule (corpusModules package)}
  where
    changeModule modu =
      modu
        { corpusModuleText = change (corpusModuleText modu),
          corpusModuleBoot = first change <$> corpusModuleBoot modu
        }

-- | Run an action that writes the text of the corpus and gives its packages,
-- and then write the index. There is no index while the text changes. Thus a
-- preparation that stops leaves no index for text that is not there.
replaceCorpus :: StatePaths -> IO (result, [CorpusPackage]) -> IO result
replaceCorpus paths write = do
  exists <- doesFileExist (stateIndex paths)
  when exists (removeFile (stateIndex paths))
  (result, packages) <- write
  writeCorpus (stateIndex paths) packages
  pure result

parseCorpus :: Text -> [CorpusPackage]
parseCorpus = map parsePackageRows . packageRows . T.lines
  where
    packageRows [] = []
    packageRows (package : rest) =
      let (own, others) = break ("P\t" `T.isPrefixOf`) rest
       in (package : own) : packageRows others

-- | The view of a package from the fields of a mixin row.
renamingOf :: [Text] -> Maybe ModuleRenaming
renamingOf fields =
  case fields of
    ["all"] -> Just DefaultRenaming
    "hiding" : names -> Just (HidingRenaming names)
    "only" : names -> Just (ModuleRenaming (pairs names))
    _ -> Nothing
  where
    pairs (original : name : rest) = (original, name) : pairs rest
    pairs _ = []

parsePackageRows :: [Text] -> CorpusPackage
parsePackageRows textRows =
  CorpusPackage
    { corpusName = name,
      corpusVersion = version,
      corpusDependencies = names "D",
      corpusAbsent = names "A",
      corpusQuoteLibraryBelow = below,
      corpusExposed = names "E",
      corpusReexports = Map.fromList [(alias, (unit, original)) | ["R", alias, unit, original] <- rows],
      corpusAliases = Map.fromList [(alias, original) | ["L", alias, original] <- rows],
      corpusMixins = [(package, renaming) | "I" : package : fields <- rows, Just renaming <- [renamingOf fields]],
      corpusModules =
        [ CorpusModule
            { corpusModuleName = modu,
              corpusModuleFile = T.unpack file,
              corpusModuleText = T.unpack text,
              corpusModuleBoot = if boot == "-" then Nothing else Just (T.unpack boot, extensionsOf bootSet),
              corpusModuleBytes = readNumber bytes,
              corpusModuleTokens = readNumber tokens,
              corpusModuleExtensions = extensionsOf set,
              corpusModuleSplices = splices == "1",
              corpusModuleQuotes = quotes == "1"
            }
        | ["M", modu, file, text, bytes, tokens, set, splices, quotes, boot, bootSet] <- rows
        ],
      corpusProblems = [CorpusProblem (if modu == "-" then Nothing else Just modu) message | ["X", modu, message] <- rows]
    }
  where
    rows = map (T.splitOn "\t") textRows
    (name, version, below) = case rows of
      ["P", found, foundVersion, quotes] : _ -> (found, foundVersion, quotes == "quotes-below")
      _ -> error ("The corpus index has a bad row: " <> show (take 1 textRows))
    names kind = concat [found | found' : found <- rows, found' == kind]
    sets = Map.fromList [(index, mapMaybe (`Map.lookup` extensionTable) (T.splitOn "," list)) | ["S", index, list] <- rows]
    extensionsOf index = Map.findWithDefault [] index sets

extensionTable :: Map Text Extension
extensionTable = Map.fromList [(extensionName extension, extension) | extension <- [minBound .. maxBound]]

readNumber :: (Integral a) => Text -> a
readNumber = either (const 0) fst . decimal

-- | The phases of the front end. Each phase needs the phases before it.
data Phase
  = PhaseParse
  | PhaseResolve
  | PhaseTypecheck
  | PhaseDesugar
  | PhaseOptimize
  | PhaseCodegen
  deriving (Eq, Ord, Show, Enum, Bounded)

phaseName :: Phase -> Text
phaseName phase =
  case phase of
    PhaseParse -> "parse"
    PhaseResolve -> "resolve"
    PhaseTypecheck -> "typecheck"
    PhaseDesugar -> "desugar"
    PhaseOptimize -> "optimize"
    PhaseCodegen -> "codegen"

parsePhase :: Text -> Maybe Phase
parsePhase name = lookup name [(phaseName phase, phase) | phase <- [minBound .. maxBound]]

-- | A module group that a phase did not accept.
data Failure = Failure
  { failurePhase :: !Phase,
    -- | The package unit id.
    failurePackage :: !Text,
    failureModules :: ![Text],
    -- | @error@, @exception@, @timeout@, or @crash@.
    failureKind :: !Text,
    failureMessage :: !Text
  }
  deriving (Eq, Show)

-- | Whether a run of the phase leaves the modules out. A run of an earlier
-- phase does not reach the failure.
failureHides :: Phase -> Failure -> Bool
failureHides phase failure = failurePhase failure <= phase

readFailures :: FilePath -> IO [Failure]
readFailures path = do
  exists <- doesFileExist path
  if exists then mapMaybe parseFailure . T.lines <$> readText path else pure []

parseFailure :: Text -> Maybe Failure
parseFailure line =
  case T.splitOn "\t" line of
    [phase, package, modules, kind, message] -> do
      found <- parsePhase phase
      Just (Failure found package (T.splitOn "+" modules) kind message)
    _ -> Nothing

appendFailure :: FilePath -> Failure -> IO ()
appendFailure path = BS.appendFile path . TE.encodeUtf8 . renderFailure

writeFailures :: FilePath -> [Failure] -> IO ()
writeFailures path = writeText path . T.concat . map renderFailure

renderFailure :: Failure -> Text
renderFailure failure =
  T.intercalate
    "\t"
    [ phaseName (failurePhase failure),
      failurePackage failure,
      T.intercalate "+" (failureModules failure),
      failureKind failure,
      oneLine (failureMessage failure)
    ]
    <> "\n"

-- | The first 300 characters of a message, on one line.
oneLine :: Text -> Text
oneLine = T.take 300 . T.unwords . T.split isSpace . T.strip

-- | The cost of one module group, or the cost of a package that belongs to
-- no module group. The unit is one nanosecond of CPU time.
--
-- The cost of a phase contains all its work. The other fields are parts of
-- the cost of their phase, thus a sum of the phases must not add them.
data UnitCost = UnitCost
  { costParse :: !Word64,
    -- | The part of 'costParse' that reads the text of the modules from the
    -- disk.
    costParseRead :: !Word64,
    -- | The part of 'costParse' that parses only the imports of all modules,
    -- to find the module groups and their order.
    costParseImports :: !Word64,
    costResolve :: !Word64,
    -- | The part of 'costResolve' that prepares a package: the module
    -- groups, the packages below, and the record of the interfaces.
    costResolvePackage :: !Word64,
    -- | The part of 'costResolve' that reads interfaces from the disk.
    costResolveRead :: !Word64,
    -- | The part of 'costResolve' that writes interfaces to the disk.
    costResolveWrite :: !Word64,
    costTypecheck :: !Word64,
    -- | The part of 'costTypecheck' that reads interfaces from the disk.
    costTypecheckRead :: !Word64,
    -- | The part of 'costTypecheck' that writes interfaces to the disk.
    costTypecheckWrite :: !Word64,
    costDesugar :: !Word64,
    costOptimize :: !Word64,
    -- | The part of 'costOptimize' that reads optimizer interfaces from the
    -- disk.
    costOptimizeRead :: !Word64,
    costCodegen :: !Word64,
    -- | The part of 'costCodegen' that makes and changes GRIN.
    costCodegenGrin :: !Word64,
    -- | The part of 'costCodegen' that makes Lir and the object.
    costCodegenNative :: !Word64
  }
  deriving (Eq, Show)

instance Semigroup UnitCost where
  left <> right =
    UnitCost
      { costParse = costParse left + costParse right,
        costParseRead = costParseRead left + costParseRead right,
        costParseImports = costParseImports left + costParseImports right,
        costResolve = costResolve left + costResolve right,
        costResolvePackage = costResolvePackage left + costResolvePackage right,
        costResolveRead = costResolveRead left + costResolveRead right,
        costResolveWrite = costResolveWrite left + costResolveWrite right,
        costTypecheck = costTypecheck left + costTypecheck right,
        costTypecheckRead = costTypecheckRead left + costTypecheckRead right,
        costTypecheckWrite = costTypecheckWrite left + costTypecheckWrite right,
        costDesugar = costDesugar left + costDesugar right,
        costOptimize = costOptimize left + costOptimize right,
        costOptimizeRead = costOptimizeRead left + costOptimizeRead right,
        costCodegen = costCodegen left + costCodegen right,
        costCodegenGrin = costCodegenGrin left + costCodegenGrin right,
        costCodegenNative = costCodegenNative left + costCodegenNative right
      }

instance Monoid UnitCost where
  mempty = UnitCost 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

-- | What the measured process tells its parent, one event on each line. The
-- parent reads the last event to find the work that does not end.
data Event
  = -- | The process starts a package. The events of an earlier start of the
    -- package do not count.
    PackageStarted !Text
  | -- | The process starts a phase of a module group.
    UnitStarted !Phase !Text !Text
  | -- | A module group with its number of modules, bytes, tokens, and cost.
    UnitFinished !Text !Text !Int !Int !Int !UnitCost
  | -- | A module group that a phase did not accept, with its cost.
    UnitFailed !Text !Text !Int !UnitCost
  | -- | A module group that the run left out: its number of modules, and
    -- the reason.
    UnitSkipped !Text !Int !Text
  | -- | The cost of a package before its first module group. A run that
    -- stops in the package keeps this cost.
    PackagePrepared !Text !UnitCost
  | -- | A complete package, with the rest of its cost that belongs to no
    -- module group.
    PackageFinished !Text !UnitCost
  | RunFinished
  deriving (Eq, Show)

renderEvent :: Event -> Text
renderEvent event =
  T.intercalate "\t" fields <> "\n"
  where
    fields = case event of
      PackageStarted package -> ["package", package]
      UnitStarted phase package unit -> ["start", phaseName phase, package, unit]
      UnitFinished package unit modules bytes tokens cost -> ["done", package, unit, number modules, number bytes, number tokens] <> costFields cost
      UnitFailed package unit modules cost -> ["failed", package, unit, number modules] <> costFields cost
      UnitSkipped package modules reason -> ["skipped", package, number modules, reason]
      PackagePrepared package cost -> ["prepared", package] <> costFields cost
      PackageFinished package cost -> ["finished", package] <> costFields cost
      RunFinished -> ["end"]
    costFields cost =
      map
        (number . ($ cost))
        [ costParse,
          costParseRead,
          costParseImports,
          costResolve,
          costResolvePackage,
          costResolveRead,
          costResolveWrite,
          costTypecheck,
          costTypecheckRead,
          costTypecheckWrite,
          costDesugar,
          costOptimize,
          costOptimizeRead,
          costCodegen,
          costCodegenGrin,
          costCodegenNative
        ]
    number :: (Show a) => a -> Text
    number = T.pack . show

parseEvent :: Text -> Maybe Event
parseEvent line =
  case T.splitOn "\t" line of
    ["package", package] -> Just (PackageStarted package)
    ["start", phase, package, unit] -> (\found -> UnitStarted found package unit) <$> parsePhase phase
    "done" : package : unit : modules : bytes : tokens : costs -> UnitFinished package unit (readNumber modules) (readNumber bytes) (readNumber tokens) <$> parseCost costs
    "failed" : package : unit : modules : costs -> UnitFailed package unit (readNumber modules) <$> parseCost costs
    ["skipped", package, modules, reason] -> Just (UnitSkipped package (readNumber modules) reason)
    "prepared" : package : costs -> PackagePrepared package <$> parseCost costs
    "finished" : package : costs -> PackageFinished package <$> parseCost costs
    ["end"] -> Just RunFinished
    _ -> Nothing
  where
    parseCost costs =
      case map readNumber costs of
        [parse, parseRead, imports, resolve, package, resolveRead, resolveWrite, typecheck, typecheckRead, typecheckWrite, desugar, optimize, optimizeRead, codegen, grin, native] ->
          Just (UnitCost parse parseRead imports resolve package resolveRead resolveWrite typecheck typecheckRead typecheckWrite desugar optimize optimizeRead codegen grin native)
        _ -> Nothing

-- | Read a UTF-8 file. The encoding does not depend on the locale.
readText :: FilePath -> IO Text
readText path = TE.decodeUtf8Lenient <$> BS.readFile path

-- | Write a UTF-8 file. A run that stops here leaves no part of the file.
writeText :: FilePath -> Text -> IO ()
writeText path text = do
  BS.writeFile (path <> ".partial") (TE.encodeUtf8 text)
  renameFile (path <> ".partial") path
