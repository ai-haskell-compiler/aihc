-- | Measure the compiler against a Stackage snapshot.
--
-- @aihc-dev stackage prepare@ makes the corpus, see
-- "Aihc.Dev.Stackage.Prepare". The commands @parse@, @resolve@,
-- @typecheck@, @desugar@, @optimize@ and @codegen@ measure the compiler up
-- to that phase over the corpus. Each
-- of them starts one process that uses one core, see
-- "Aihc.Dev.Stackage.Measure". A run uses no result of an earlier run.
--
-- The measured process can stop: a module group can use too much time or
-- too much memory. This module then writes the group to the file of the
-- known failures, and starts the process again. The next runs leave the
-- known failures out.
--
-- All platforms use one corpus: the text for AMD64 Linux. The front end does
-- not depend on the platform, but the text does, because CPP, hsc2hs, and the
-- conditions of a Cabal file select the code of one platform. Thus @codegen@
-- makes the objects of that platform on each host. It does not link them.
module Aihc.Dev.Stackage
  ( StackageOptions (..),
    StackageAction (..),
    runStackage,
    runStackageWorker,
    preparationTarget,
    targetSuffix,
  )
where

import Aihc.Dev.Stackage.Corpus
import Aihc.Dev.Stackage.Measure (measureCorpus, selectPackages)
import Aihc.Dev.Stackage.Prepare (PrepareOptions (..), prepareCorpus)
import Aihc.Dev.Stackage.Report (corpusLines, count, decimals, renderReport, summarizeEvents)
import Aihc.Dev.Stackage.Snapshot (loadSnapshot, resolveSnapshot)
import Aihc.Native (Amd64Level (..), NativeTarget (..), hostNativeTarget, nativeTargetStoreDirectory, renderNativeTarget)
import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.List (foldl')
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTime)
import GHC.Conc (getNumCapabilities)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getFileSize, makeAbsolute, removeDirectoryRecursive)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), SeekMode (AbsoluteSeek), hFlush, hSeek, stdout, withBinaryFile)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (getPid, getProcessExitCode, spawnProcess, waitForProcess)

data StackageAction
  = -- | Make the corpus.
    StackagePrepare
  | -- | Measure the compiler up to this phase.
    StackageMeasure !Phase
  deriving (Eq, Show)

data StackageOptions = StackageOptions
  { stackageAction :: !StackageAction,
    stackageSnapshot :: !String,
    -- | The directory with one directory for each snapshot.
    stackageState :: !FilePath,
    -- | The most time of a measured run, in minutes.
    stackageTimeout :: !Double,
    -- | The most time of one module group, in seconds.
    stackageUnitTimeout :: !Double,
    stackageRetryFailures :: !Bool,
    -- | Expand the splices of the corpus.
    stackageFlatten :: !Bool,
    -- | The most time to flatten one package, in seconds.
    stackageFlattenTimeout :: !Int,
    -- | The number of packages to flatten at once. The default is one half
    -- of the cores.
    stackageFlattenJobs :: !(Maybe Int),
    -- | Measure only these packages and the packages below them.
    stackagePackages :: ![Text],
    stackageSlowest :: !Int,
    stackageTarget :: !(Maybe NativeTarget)
  }

-- | The target of a preparation, from the host and the option @--target@. The
-- C preprocessors need the headers of Linux. Thus a different host makes the
-- corpus only if the option asks for it, and a downloaded corpus stays
-- complete.
preparationTarget :: Maybe NativeTarget -> Maybe NativeTarget -> Either String NativeTarget
preparationTarget host option =
  case (option, host) of
    (Just target, _) -> Right target
    (Nothing, Just target@(LinuxAmd64 _)) -> Right target
    _ -> Left "The corpus is for AMD64 Linux, and this host cannot make all of it. Run 'just stackage-corpus download', or prepare the corpus on AMD64 Linux. To prepare the text of a different target, give --target."

-- | The end of the name of a corpus. The texts of two targets can differ.
-- Thus each target that is not AMD64 Linux has a directory of its own.
targetSuffix :: Maybe NativeTarget -> FilePath
targetSuffix option =
  case option of
    Nothing -> ""
    Just (LinuxAmd64 _) -> ""
    Just target -> "-" <> nativeTargetStoreDirectory target

-- | The target of the code of a measured run: the target of the corpus.
corpusTarget :: Maybe NativeTarget -> NativeTarget
corpusTarget = fromMaybe (LinuxAmd64 Amd64Modern)

runStackage :: StackageOptions -> IO ()
runStackage options = do
  root <- makeAbsolute (stackageState options)
  createDirectoryIfMissing True root
  let aliasFile = root </> snapshotName <> suffix <> ".name"
      snapshotName = filter (/= '/') (stackageSnapshot options)
      pathsOf name = statePaths (root </> T.unpack name <> suffix)
      suffix = targetSuffix (stackageTarget options)
      prepare = do
        target <- either (ioError . userError) pure (preparationTarget hostNativeTarget (stackageTarget options))
        name <- resolveSnapshot (stackageSnapshot options)
        let paths = pathsOf name
        createDirectoryIfMissing True (stateRoot paths)
        withStateLock paths $ do
          snapshot <- loadSnapshot (stateRoot paths) name
          TIO.putStrLn ("Prepare " <> name)
          -- A measured run uses this name, and it needs no network.
          writeText aliasFile name
          cores <- getNumCapabilities
          prepareCorpus
            PrepareOptions
              { prepareTarget = target,
                prepareFlatten = stackageFlatten options,
                prepareFlattenSeconds = stackageFlattenTimeout options,
                prepareFlattenJobs = fromMaybe (max 1 (cores `div` 2)) (stackageFlattenJobs options),
                prepareRetry = stackageRetryFailures options
              }
            paths
            snapshot
          corpus <- readCorpus (stateIndex paths)
          TIO.putStr (T.unlines (corpusLines corpus))
  case stackageAction options of
    StackagePrepare -> prepare
    StackageMeasure phase -> do
      known <- doesFileExist aliasFile
      -- A preparation runs the configure scripts of the packages. Thus a
      -- measured run never starts one.
      name <- if known then T.strip <$> readText aliasFile else pure (T.pack snapshotName)
      let paths = pathsOf name
      prepared <- doesFileExist (stateIndex paths)
      unless prepared $ ioError (userError ("The snapshot " <> T.unpack name <> " is not prepared. Run 'aihc-dev stackage prepare' first."))
      withStateLock paths (measure options name phase paths)

-- | The process that a measured run starts.
runStackageWorker :: Phase -> NativeTarget -> FilePath -> [Text] -> IO ()
runStackageWorker phase target root = measureCorpus phase target (statePaths root)

-- | What the measured process does now.
data Work = Work
  { workPhase :: !Phase,
    workPackage :: !Text,
    workModules :: ![Text],
    -- | The process reads the imports of the package.
    workLoads :: !Bool,
    -- | The time at which the work started.
    workSince :: !Double
  }

-- | How the measured process stopped.
data Stopped
  = RunComplete
  | OutOfTime
  | Broken !String

measure :: StackageOptions -> Text -> Phase -> StatePaths -> IO ()
measure options name phase paths = do
  corpus <- selectPackages (stackagePackages options) <$> readCorpus (stateIndex paths)
  let selected = Set.fromList (map corpusIdentity corpus)
  -- A run must not read an interface of an earlier run.
  old <- doesDirectoryExist (stateRun paths)
  when old (removeDirectoryRecursive (stateRun paths))
  createDirectoryIfMissing True (stateRun paths)
  -- The time can end before the process writes its first event.
  writeText (stateEvents paths) ""
  when (stackageRetryFailures options) $ readFailures (stateFailures paths) >>= writeFailures (stateFailures paths) . filter (\failure -> not (failureHides phase failure && failurePackage failure `Set.member` selected))
  TIO.putStrLn ("Measure " <> phaseName phase <> " on " <> name <> " with one core, at most " <> decimals 1 (stackageTimeout options) <> " min")
  hFlush stdout
  started <- getMonotonicTime
  stopped <- supervise options phase paths corpus (started + 60 * stackageTimeout options)
  ended <- getMonotonicTime
  events <- mapMaybe parseEvent . T.lines <$> readText (stateEvents paths)
  failures <- filter (failureHides phase) <$> readFailures (stateFailures paths)
  TIO.putStr . T.unlines $
    [ case stopped of
        RunComplete -> "The run is complete."
        OutOfTime -> "The run stopped at the time limit. The numbers are for the part before the limit."
        Broken problem -> "The run stopped: " <> T.pack problem
    ]
      <> renderReport phase corpus (summarizeEvents events) (ended - started) (stackageSlowest options)
      <> ["", "Known failures up to this phase: " <> count (length failures) <> " module groups in " <> T.pack (stateFailures paths)]
      <> ["  " <> phaseName key <> " " <> kind <> ": " <> count number | ((key, kind), number) <- Map.toList (Map.fromListWith (+) [((failurePhase failure, failureKind failure), 1) | failure <- failures])]
  case stopped of
    Broken problem -> ioError (userError problem)
    _ -> pure ()

-- | Run the measured process until the corpus or the time ends. A module
-- group that stops the process, or that uses more than its time, becomes a
-- known failure.
supervise :: StackageOptions -> Phase -> StatePaths -> [CorpusPackage] -> Double -> IO Stopped
supervise options phase paths corpus deadline = loop
  where
    modulesOf = Map.fromList [(corpusIdentity package, map corpusModuleName (corpusModules package)) | package <- corpus]
    loop = do
      program <- getExecutablePath
      offset <- eventsSize
      outcome <- bracket (spawnProcess program arguments) kill (watch offset "" Nothing)
      case outcome of
        Left stopped -> pure stopped
        Right (kind, work) ->
          case work of
            Nothing -> pure (Broken ("the measured process stopped before its first package (" <> T.unpack kind <> ")"))
            Just (Work at package modules _ _) -> do
              appendFailure (stateFailures paths) (Failure at package modules kind (if kind == "timeout" then "no result after " <> decimals 0 (stackageUnitTimeout options) <> " s" else "the process stopped"))
              TIO.putStrLn ("  " <> kind <> ": " <> package <> " " <> T.take 80 (T.intercalate "+" modules))
              hFlush stdout
              loop
    arguments =
      ["stackage-worker", "--target", renderNativeTarget (corpusTarget (stackageTarget options)), T.unpack (phaseName phase), stateRoot paths]
        <> map T.unpack (stackagePackages options)
        -- The limit of the heap protects the machine.
        <> ["+RTS", "-N1", "-M10G", "-RTS"]
    kill process = do
      running <- getProcessExitCode process
      when (isNothing running) $ getPid process >>= mapM_ (signalProcess sigKILL)
      waitForProcess process
    eventsSize = do
      exists <- doesFileExist (stateEvents paths)
      if exists then getFileSize (stateEvents paths) else pure 0

    -- The current work is the last event and the time at which it came.
    watch offset partial current process = do
      exit <- getProcessExitCode process
      size <- eventsSize
      new <- if size > offset then readFrom offset (fromInteger (size - offset)) else pure ""
      now <- getMonotonicTime
      let (complete, rest) = BS.breakEnd (== 10) (partial <> new)
          events = mapMaybe parseEvent (T.lines (TE.decodeUtf8Lenient complete))
          next = foldl' (follow now) current events
      if
        | RunFinished `elem` events -> Left RunComplete <$ waitForProcess process
        | now >= deadline -> pure (Left OutOfTime)
        | Just code <- exit -> pure (Right (if code == ExitSuccess then "stop" else "crash", next))
        | Just work <- next, now - workSince work > stackageUnitTimeout options -> pure (Right ("timeout", next))
        | otherwise -> threadDelay 50000 >> watch size rest next process
    readFrom offset size = withBinaryFile (stateEvents paths) ReadMode $ \handle -> hSeek handle AbsoluteSeek offset >> BS.hGet handle size
    -- A module group starts one time for each of its phases. The time limit
    -- is for all of its phases. The process reads the imports of a package
    -- before its first module group, thus the phase of the package is the
    -- parser until then.
    follow now before event =
      case event of
        UnitStarted at package unit
          | Just (Work _ samePackage sameModules _ since) <- before,
            samePackage == package,
            sameModules == modules ->
              Just (Work at package modules False since)
          | otherwise -> Just (Work at package modules False now)
          where
            modules = T.splitOn "+" unit
        PackageStarted package -> whole True package
        UnitFinished package _ _ _ _ _ -> whole loads package
        UnitFailed package _ _ _ -> whole loads package
        UnitSkipped package _ _ -> whole loads package
        PackagePrepared package _ -> whole loads package
        PackageFinished package _ -> whole False package
        RunFinished -> Nothing
      where
        loads = maybe False workLoads before
        whole load package = Just (Work (if load then PhaseParse else phase) package (Map.findWithDefault [] package modulesOf) load now)
