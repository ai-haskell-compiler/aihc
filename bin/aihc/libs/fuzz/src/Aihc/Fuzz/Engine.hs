{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TupleSections #-}

-- | The loop of the fuzzer.
--
-- The work goes in rounds. A round has three steps:
--
-- 1. Select the entries of the corpus that the round uses, and trim them.
-- 2. Make the mutated inputs, and run each of them.
-- 3. Look at the results in the order of the inputs. Add each input with
--    novel coverage to the corpus.
--
-- Only step 3 changes the coverage and the corpus. The seed of each input
-- comes from the number of its round and its position in the round. Thus
-- the number of jobs does not change the result, and a run with the same
-- seed gives the same corpus.
module Aihc.Fuzz.Engine
  ( Settings (..),
    Progress (..),
    FoundFailure (..),
    fuzz,
    cullCorpus,
    silentLimit,
  )
where

import Aihc.Fuzz.Corpus
import Aihc.Fuzz.Coverage
import Aihc.Fuzz.Mutate (MutateSettings (..), mutate)
import Aihc.Fuzz.Random (Seed, below, childSeed, runDraw)
import Aihc.Fuzz.Target
import Control.Concurrent.Async (forConcurrently_)
import Control.Monad (filterM, foldM, forM, forM_, unless, when)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeFile)
import System.FilePath (takeExtension, (<.>), (</>))

data Settings = Settings
  { settingsTarget :: !TargetSpec,
    settingsSeed :: !Seed,
    -- | The number of programs that run at the same time.
    settingsJobs :: !Int,
    settingsMutate :: !MutateSettings,
    -- | The directory with the inputs that have novel coverage.
    settingsCorpus :: !FilePath,
    -- | The directory with the inputs that make the program fail.
    settingsFailures :: !FilePath,
    -- | Files and directories with more first inputs. The fuzzer does not
    -- change them.
    settingsSeedInputs :: ![FilePath],
    -- | Stop after this number of mutated inputs.
    settingsRuns :: !(Maybe Int),
    -- | Stop after the round in which this time ends.
    settingsMaxTime :: !(Maybe NominalDiffTime),
    -- | Receives the number of the files that are longer than the largest
    -- length, if there are such files. The fuzzer uses only their start.
    settingsCutInputs :: !(Int -> IO ()),
    -- | Receives an action that gives the progress of 'fuzz' at any time,
    -- also in a round and while the first inputs run.
    settingsStarted :: !(IO Progress -> IO ()),
    -- | Receives an action that gives the progress of 'cullCorpus' at any
    -- time: the files that are done, and all the files.
    settingsCullStarted :: !(IO (Int, Int) -> IO ()),
    -- | Receives each new failure.
    settingsFound :: !(FoundFailure -> IO ()),
    -- | Runs one time, when the fuzzer does not save a failure because of
    -- 'silentLimit'.
    settingsSilentLimit :: !(IO ())
  }

data Progress = Progress
  { -- | The mutated inputs up to now.
    progressInputs :: !Int,
    -- | All runs of the program: the runs of the mutated inputs, and the
    -- runs that examine a novel input again or that trim an input.
    progressRuns :: !Int,
    progressCorpus :: !Int,
    progressFavored :: !Int,
    -- | The control-flow edges that the inputs used.
    progressEdges :: !Int,
    -- | The runs that failed, and the different failures.
    progressFailedRuns :: !Int,
    progressFailures :: !Int,
    progressElapsed :: !NominalDiffTime
  }

data FoundFailure = FoundFailure
  { foundPath :: !FilePath,
    foundFailure :: !Failure
  }

data State = State
  { stateSettings :: !Settings,
    stateTargets :: ![Target],
    stateCorpus :: !Corpus,
    stateSeen :: !Seen,
    -- | The edges of the runs that failed with a message.
    stateSeenFailures :: !Seen,
    -- | The edges of the runs that failed without a message. They are
    -- separate, so that a timeout cannot hide an exception.
    stateSeenSilent :: !Seen,
    -- | The number of saved failures without a message. It is one more than
    -- the limit after the fuzzer ignored such a failure.
    stateSilent :: !(IORef Int),
    stateSignatures :: !(IORef (Set String)),
    stateEdges :: !(IORef Int),
    stateInputs :: !(IORef Int),
    stateFailedRuns :: !(IORef Int),
    stateTrimmed :: !(IORef IntSet.IntSet),
    stateStart :: !UTCTime
  }

-- | What a run gives to the loop.
data Outcome
  = NothingNew
  | -- | The input has novel coverage.
    Novel !ByteString !Trace
  | -- | The program failed. The failure is absent when its edges are not
    -- new. The input is then not interesting.
    Failing !(Maybe (ByteString, Failure, Trace))

-- | The number of mutated inputs in one round. A larger round has less
-- wait time between the jobs. A smaller round uses a new input earlier.
roundSize :: Int
roundSize = 512

-- | The largest number of saved failures without a message. Different paths
-- to one endless loop have different edges. Thus, one defect can give many
-- such failures.
silentLimit :: Int
silentLimit = 20

-- | Fuzz until a limit of the settings. Give the last progress.
fuzz :: Settings -> IO Progress
fuzz settings =
  withState settings $ \state -> do
    settingsStarted settings (currentProgress state)
    loadInputs state
    size <- corpusSize (stateCorpus state)
    when (size == 0) $
      ioError (userError "The program fails for each first input. Give an input that the program accepts with --seeds")
    let loop !number = do
          progress <- currentProgress state
          let left = maybe roundSize (subtract (progressInputs progress)) (settingsRuns settings)
              late = maybe False (<= progressElapsed progress) (settingsMaxTime settings)
          if left <= 0 || late
            then pure progress
            else do
              fuzzRound state (childSeed (settingsSeed settings) number) (min roundSize left)
              loop (number + 1)
    loop 0

withState :: Settings -> (State -> IO a) -> IO a
withState settings action = do
  mapM_ (createDirectoryIfMissing True) [settingsCorpus settings, settingsFailures settings]
  start <- getCurrentTime
  withTargets (max 1 (settingsJobs settings)) [] $ \targets -> do
    state <-
      State settings targets
        <$> newCorpus
        <*> newSeen
        <*> newSeen
        <*> newSeen
        <*> newIORef 0
        <*> newIORef Set.empty
        <*> newIORef 0
        <*> newIORef 0
        <*> newIORef 0
        <*> newIORef IntSet.empty
        <*> pure start
    action state
  where
    withTargets :: Int -> [Target] -> ([Target] -> IO a) -> IO a
    withTargets count targets use
      | count == 0 = use targets
      | otherwise = withTarget (settingsTarget settings) (\target -> withTargets (count - 1) (target : targets) use)

currentProgress :: State -> IO Progress
currentProgress state = do
  now <- getCurrentTime
  Progress
    <$> readIORef (stateInputs state)
    <*> (sum <$> mapM (readIORef . targetRuns) (stateTargets state))
    <*> corpusSize (stateCorpus state)
    <*> favoredCount (stateCorpus state)
    <*> readIORef (stateEdges state)
    <*> readIORef (stateFailedRuns state)
    <*> (Set.size <$> readIORef (stateSignatures state))
    <*> pure (diffUTCTime now (stateStart state))

-- | Apply a function to each element, with one thread for each target. The
-- results have the order of the elements.
parallel :: State -> (Target -> a -> IO b) -> [a] -> IO [b]
parallel state function elements = do
  slots <- forM elements (\value -> (,) value <$> newIORef Nothing)
  queue <- newIORef slots
  forConcurrently_ (stateTargets state) $ \target -> do
    let work = do
          taken <- atomicModifyIORef' queue $ \waiting -> case waiting of
            [] -> ([], Nothing)
            slot : rest -> (rest, Just slot)
          forM_ taken $ \(value, result) -> do
            !new <- function target value
            writeIORef result (Just new)
            work
    work
  forM slots $ \(_, result) ->
    readIORef result >>= maybe (ioError (userError "A job of the fuzzer gave no result")) pure

-- | Run an input. An input with novel coverage runs a second time, and only
-- the coverage of both runs counts. An input that fails must also fail in
-- the second run.
examine :: State -> Target -> ByteString -> IO Outcome
examine state target input = do
  status <- runTarget target input
  case status of
    RunPassed -> do
      novel <- countersAreNovel (stateSeen state) (targetCounters target)
      if not novel
        then pure NothingNew
        else do
          first <- readTrace (targetCounters target)
          again <- runTarget target input
          second <- readTrace (targetCounters target)
          pure (if again == RunPassed then Novel input (commonTrace first second) else NothingNew)
    RunFailed original -> do
      trace <- edgesOnly <$> readTrace (targetCounters target)
      new <- traceIsNovel (seenFailures state original) trace
      if not new
        then pure (Failing Nothing)
        else do
          again <- runTarget target input
          pure $ case again of
            RunPassed -> NothingNew
            RunFailed failure -> Failing (Just (input, failure, trace))

-- | Add the result of a run to the state. The depth is the number of
-- mutations between a first input and this input.
merge :: State -> Int -> Outcome -> IO ()
merge state depth outcome =
  case outcome of
    NothingNew -> pure ()
    Novel input trace -> do
      -- An earlier result of the round can have the same coverage.
      novel <- traceIsNovel (stateSeen state) trace
      when novel $ do
        edges <- addTrace (stateSeen state) trace
        modifyIORef' (stateEdges state) (+ edges)
        _ <- addEntry (stateCorpus state) depth input trace
        writeInput (settingsCorpus (stateSettings state)) input
    Failing found -> do
      modifyIORef' (stateFailedRuns state) (+ 1)
      forM_ found $ \(input, failure, trace) -> do
        new <- traceIsNovel (seenFailures state failure) trace
        known <- Set.member (signature input failure) <$> readIORef (stateSignatures state)
        when new $ do
          _ <- addTrace (seenFailures state failure) trace
          allowed <- if failureHasMessage failure then pure True else takeSilent state
          when (allowed && not known) $ do
            modifyIORef' (stateSignatures state) (Set.insert (signature input failure))
            (smaller, smallerFailure) <- shrinkFailure state input failure
            saveFailure state smaller smallerFailure

-- | The edges that a failure is compared with.
seenFailures :: State -> Failure -> Seen
seenFailures state failure
  | failureHasMessage failure = stateSeenFailures state
  | otherwise = stateSeenSilent state

-- | The mark of a different failure. The text does not identify a failure
-- without a message. The mark then has the input, and the edges tell whether
-- the failure is different.
signature :: ByteString -> Failure -> String
signature input failure
  | failureHasMessage failure = failureSignature failure
  | otherwise = renderFailureKind (failureKind failure) <> "\n" <> inputName input

-- | Count one more failure without a message. The result is false at the
-- limit.
takeSilent :: State -> IO Bool
takeSilent state = do
  count <- readIORef (stateSilent state)
  when (count == silentLimit) (settingsSilentLimit (stateSettings state))
  when (count <= silentLimit) (writeIORef (stateSilent state) (count + 1))
  pure (count < silentLimit)

fuzzRound :: State -> Seed -> Int -> IO ()
fuzzRound state seed size = do
  let corpus = stateCorpus state
      settings = stateSettings state
  updateFavored corpus
  picked <- pickEntries corpus (childSeed seed 0) size
  trimEntries state (IntSet.toAscList (IntSet.fromList (map fst picked)))
  mapM_ (markFuzzed corpus . fst) picked
  entries <- corpusEntries corpus
  let count = IntMap.size entries
      parents = concat [replicate share number | (number, share) <- picked]
      make (position, number) = runDraw (childSeed seed position) $ do
        partner <- below count
        mutate
          (settingsMutate settings)
          (if partner == number then Nothing else Just (entryInput (entries IntMap.! partner)))
          (entryInput (entries IntMap.! number))
  outcomes <- parallel state (\target task -> examine state target (make task)) (zip [1 ..] parents)
  forM_ (zip parents outcomes) $ \(number, outcome) ->
    merge state (entryDepth (entries IntMap.! number) + 1) outcome
  modifyIORef' (stateInputs state) (+ length parents)

-- | Run the first inputs: the corpus of an earlier run, the seed inputs,
-- and the failures of an earlier run. Small inputs are first, so a small
-- input gets into the corpus before a large input with the same coverage.
-- Without a file, the first input is empty.
loadInputs :: State -> IO ()
loadInputs state = do
  let settings = stateSettings state
      limit = mutateMaxLength (settingsMutate settings)
      -- Give the start of the file, and whether the file is too long.
      readInput path = do
        input <- BS.readFile path
        let !start = BS.take limit input
            !long = BS.length input > limit
        pure (start, long)
  -- A description of a failure is not an input.
  failures <- inputFiles (settingsFailures settings) >>= mapM BS.readFile . filter ((/= descriptionExtension) . takeExtension)
  files <- concat <$> mapM inputFiles (settingsCorpus settings : settingsSeedInputs settings)
  (inputs, tooLong) <- unzip <$> mapM readInput files
  let cut = length (filter id tooLong)
  when (cut > 0) (settingsCutInputs settings cut)
  let ordered = Set.toList (Set.fromList [(BS.length input, input) | input <- if null inputs then [BS.empty] else inputs])
  -- A failure of an earlier run that still occurs is not a new failure.
  let runFailure target input = do
        status <- runTarget target input
        trace <- edgesOnly <$> readTrace (targetCounters target)
        pure (input, status, trace)
  results <- parallel state runFailure failures
  modifyIORef' (stateSignatures state) (Set.union (Set.fromList [signature input failure | (input, RunFailed failure, _) <- results]))
  let silent = [trace | (_, RunFailed failure, trace) <- results, not (failureHasMessage failure)]
  mapM_ (addTrace (stateSeenSilent state)) silent
  writeIORef (stateSilent state) (min silentLimit (length silent))
  forM_ (chunks roundSize (map snd ordered)) $ \chunk -> do
    outcomes <- parallel state (examine state) chunk
    mapM_ (merge state 0) outcomes

chunks :: Int -> [a] -> [[a]]
chunks size values =
  case splitAt size values of
    ([], _) -> []
    (chunk, rest) -> chunk : chunks size rest

-- | The files of a directory and of the directories in it, in the order of
-- their names.
inputFiles :: FilePath -> IO [FilePath]
inputFiles path = do
  directory <- doesDirectoryExist path
  if directory
    then listDirectory path >>= fmap concat . mapM (inputFiles . (path </>)) . sortOn id
    else do
      exists <- doesFileExist path
      unless exists (ioError (userError ("The input " <> path <> " does not exist")))
      pure [path]

-- Trim

-- | Trim the entries that had no trim. A shorter input runs faster, and a
-- mutation of it has a larger effect.
trimEntries :: State -> [Int] -> IO ()
trimEntries state numbers = do
  let corpus = stateCorpus state
      directory = settingsCorpus (stateSettings state)
  trimmed <- readIORef (stateTrimmed state)
  let waiting = filter (`IntSet.notMember` trimmed) numbers
  inputs <- mapM (fmap entryInput . lookupEntry corpus) waiting
  results <- parallel state trimInput inputs
  forM_ (zip3 waiting inputs results) $ \(number, old, new) ->
    when (old /= new) $ do
      replaceInput corpus number new
      writeInput directory new
      removeFile (directory </> inputName old)
  modifyIORef' (stateTrimmed state) (IntSet.union (IntSet.fromList waiting))

-- | Remove the parts of the input that do not change its trace.
trimInput :: Target -> ByteString -> IO ByteString
trimInput target input = do
  original <- traceOf input
  -- A run can fail here although it passed before, for example when the
  -- host is slow. There is then no trace to keep.
  case original of
    Nothing -> pure input
    Just _ -> shrinkInput (fmap (== original) . traceOf) input
  where
    traceOf bytes = do
      status <- runTarget target bytes
      if status == RunPassed then Just <$> readTrace (targetCounters target) else pure Nothing

-- | Remove the parts of the input that the failure does not need. Give the
-- shorter input and its failure. The text of this failure can have other
-- numbers than the text of the original failure. Each run with a timeout
-- takes the full time limit, so such an input stays as it is.
shrinkFailure :: State -> ByteString -> Failure -> IO (ByteString, Failure)
shrinkFailure state input failure =
  case stateTargets state of
    target : _ | failureKind failure /= FailureTimeout -> do
      latest <- newIORef failure
      let accepts bytes = do
            status <- runTarget target bytes
            case status of
              RunFailed other | failureSignature other == failureSignature failure -> True <$ writeIORef latest other
              _ -> pure False
          go bytes = do
            smaller <- shrinkInput accepts bytes
            if BS.length smaller < BS.length bytes then go smaller else pure smaller
      smallest <- go input
      (,) smallest <$> readIORef latest
    _ -> pure (input, failure)

-- | Remove blocks while the test accepts the result. The first blocks have
-- one sixteenth of the length, and the last blocks have one 1024th of the
-- length. These are the steps of the trim stage of AFL.
shrinkInput :: (ByteString -> IO Bool) -> ByteString -> IO ByteString
shrinkInput accepts input = foldM removeBlocks input (takeWhile (> 0) sizes)
  where
    power = until (>= BS.length input) (* 2) 1 :: Int
    sizes = case filter (>= 1) [power `div` divisor | divisor <- [16, 32, 64, 128, 256, 512, 1024]] of
      [] -> [1]
      found -> found
    removeBlocks bytes size = go bytes 0
      where
        go !current !position
          | position >= BS.length current = pure current
          | otherwise = do
              let candidate = BS.take position current <> BS.drop (position + size) current
              accepted <- accepts candidate
              if accepted then go candidate position else go current (position + size)

-- Files

writeInput :: FilePath -> ByteString -> IO ()
writeInput directory input = BS.writeFile (directory </> inputName input) input

-- | The name of the file of an input: the start of its SHA-256 hash.
inputName :: ByteString -> FilePath
inputName input = concatMap hex (BS.unpack (BS.take 8 (SHA256.hash input)))
  where
    hex byte = (if byte < 16 then "0" else "") <> showHex byte ""

descriptionExtension :: String
descriptionExtension = ".txt"

saveFailure :: State -> ByteString -> Failure -> IO ()
saveFailure state input failure = do
  let directory = settingsFailures (stateSettings state)
      path = directory </> inputName input
  -- The input is the second file, so an input always has its description.
  BS.writeFile (path <.> drop 1 descriptionExtension) (BS8.pack (renderFailureKind (failureKind failure) <> "\n\n") <> failureErrors failure)
  writeInput directory input
  settingsFound (stateSettings state) (FoundFailure path failure)

-- | Remove the files of the corpus that the coverage does not need. Give
-- the number of files before and after. An input that fails stays, because
-- it is not part of the coverage.
cullCorpus :: Settings -> IO (Int, Int)
cullCorpus settings =
  withState settings $ \state -> do
    files <- inputFiles (settingsCorpus settings)
    inputs <- mapM (\path -> (,) path <$> BS.readFile path) files
    let ordered = sortOn (\(path, input) -> (BS.length input, path)) inputs
    done <- newIORef 0
    settingsCullStarted settings ((,length files) <$> readIORef done)
    traces <- parallel state (\target input -> traceTwice target input <* atomicModifyIORef' done (\count -> (count + 1, ()))) (map snd ordered)
    let passed = [(path, trace) | ((path, _), Just trace) <- zip ordered traces]
        kept = IntSet.fromList (cull (map snd passed))
        removed = [path | (position, (path, _)) <- zip [0 ..] passed, IntSet.notMember position kept]
    mapM_ removeFile removed
    left <- filterM doesFileExist files
    pure (length files, length left)
  where
    traceTwice target input = do
      first <- traceOf target input
      second <- traceOf target input
      -- A lazy result keeps the two traces of each input in memory.
      pure $! case (first, second) of
        (Just left, Just right) -> Just $! commonTrace left right
        _ -> Nothing
    traceOf target input = do
      status <- runTarget target input
      if status == RunPassed then Just <$> readTrace (targetCounters target) else pure Nothing
