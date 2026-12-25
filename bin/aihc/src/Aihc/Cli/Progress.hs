-- | The progress that @install@ and @build@ show while they run.
--
-- The commands report events: the plan, and what happens to each package
-- and executable of it. A reporter turns the events into output. On a
-- terminal the output is a live frame that redraws in place; elsewhere it
-- is one line for each event that matters, so that a log stays readable.
module Aihc.Cli.Progress
  ( ProgressItem (..),
    ProgressEvent (..),
    ProgressReporter (..),
    quietProgress,
    withProgress,
    nestedProgress,
    progressTaskObserver,
    renderProgressItem,
  )
where

import Aihc.Cli.TaskGraph (TaskKind (..), TaskObserver (..))
import Aihc.Cli.Terminal (liveTerminal, terminalSize)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.DeepSeq (force)
import Control.Exception (SomeException, evaluate, mask, throwIO, try)
import Control.Monad (forever, unless, void)
import Data.Foldable (fold)
import Data.List (dropWhileEnd, foldl', intercalate, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (BufferMode (..), Handle, hFlush, hGetBuffering, hPutStr, hPutStrLn, hSetBuffering)

-- | What the progress is about: a package of the plan, named with its
-- version, or an executable, named as its Cabal file names it.
data ProgressItem
  = ItemPackage !Text
  | ItemExecutable !Text
  | ItemTestSuite !Text
  deriving (Eq, Ord, Show)

renderProgressItem :: ProgressItem -> String
renderProgressItem item =
  case item of
    ItemPackage name -> T.unpack name
    ItemExecutable name -> T.unpack name <> " (executable)"
    ItemTestSuite name -> T.unpack name <> " (test suite)"

-- | What a command reports while it runs.
data ProgressEvent
  = -- | The items of the plan, in the order they build.
    ProgressPlan ![ProgressItem]
  | -- | The item is read, configured, and preprocessed.
    ProgressPrepare !ProgressItem
  | -- | The store holds the item, so nothing builds.
    ProgressStore !ProgressItem
  | -- | The item builds, with its module count. Its modules parse from
    -- here on, and wait for the dependencies they import.
    ProgressBuild !ProgressItem !Int
  | -- | A unit of the item type checks. The time of the item counts from
    -- the first of these, because its parse tasks run long before its
    -- dependencies are complete.
    ProgressCompile !ProgressItem
  | -- | This many more modules of the item are compiled.
    ProgressModules !ProgressItem !Int
  | -- | The item links.
    ProgressLink !ProgressItem
  | -- | The item is complete.
    ProgressDone !ProgressItem
  | -- | A task graph runs with this many workers.
    ProgressWorkers !Int
  | ProgressTaskStart !TaskKind
  | ProgressTaskEnd !TaskKind
  | -- | A line that stays, for a verbose message or a timing report.
    ProgressLog !String
  | -- | A line that stays, but only if no earlier event of this kind had
    -- the same text.
    ProgressLogOnce !String
  deriving (Show)

data ProgressReporter = ProgressReporter
  { progressReport :: ProgressEvent -> IO (),
    -- | Whether the lines the reporter shows can carry colors.
    progressColor :: Bool
  }

-- | A reporter that writes the log lines to the handle and drops the rest.
-- A library caller, such as a test, uses it.
quietProgress :: Handle -> ProgressReporter
quietProgress handle = ProgressReporter {progressReport = report, progressColor = False}
  where
    report event =
      case event of
        ProgressLog message -> evaluateLog event >> hPutStrLn handle message
        ProgressLogOnce message -> evaluateLog event >> hPutStrLn handle message
        _ -> pure ()

-- | The reporter of a build that runs in a build, such as the build of a
-- splice package or of a build tool. The outer build does not have the
-- packages and the tasks of the inner build, so only the log lines go to
-- the outer reporter. Many inner builds can give the same warning, for
-- example about the remote build cache. The outer reporter shows it one
-- time.
nestedProgress :: ProgressReporter -> ProgressReporter
nestedProgress outer = ProgressReporter {progressReport = report, progressColor = False}
  where
    report event =
      case event of
        ProgressLog message -> progressReport outer (ProgressLogOnce message)
        ProgressLogOnce _ -> progressReport outer event
        _ -> pure ()

-- | Run an action with a reporter that writes to the handle. A terminal
-- gets the live frame, unless @TERM@ is @dumb@ or the Cabal flag
-- @pretty-ui@ is off. Everything else gets one line for each event that
-- matters. @NO_COLOR@ removes the colors.
withProgress :: Handle -> (ProgressReporter -> IO a) -> IO a
withProgress handle action = do
  live <- liveTerminal handle
  noColor <- lookupEnv "NO_COLOR"
  if live
    then withLiveProgress handle (isNothing noColor) action
    else withPlainProgress handle action

-- | Count the workers and the running tasks of a graph for the reporter.
progressTaskObserver :: ProgressReporter -> TaskObserver
progressTaskObserver reporter =
  TaskObserver
    { observeWorkers = progressReport reporter . ProgressWorkers,
      observeTaskStart = progressReport reporter . ProgressTaskStart,
      observeTaskEnd = progressReport reporter . ProgressTaskEnd
    }

-- * State

data ItemState
  = ItemWaiting
  | -- | The time the item started to configure.
    ItemPreparing !Word64
  | ItemInStore
  | -- | Module count, modules compiled, the time the build started, and
    -- the time the first unit type checked.
    ItemBuilding !Int !Int !Word64 !(Maybe Word64)
  | -- | Module count and start time.
    ItemLinking !Int !Word64
  | -- | Module count and elapsed time.
    ItemDone !Int !Word64
  deriving (Eq, Show)

data ProgressState = ProgressState
  { stateItems :: !(Map ProgressItem ItemState),
    -- | The items in plan order. An item the plan did not name comes last.
    stateOrder :: ![ProgressItem],
    stateWorkers :: !Int,
    -- | The running tasks of each kind.
    stateActive :: !(MonoidMap TaskKind (Sum Int)),
    -- | The lines of the 'ProgressLogOnce' events.
    stateLogged :: !(Set String),
    stateStart :: !Word64
  }

initialState :: Word64 -> ProgressState
initialState = ProgressState Map.empty [] 0 MonoidMap.empty Set.empty

-- | Apply an event. An item that is complete stays complete: a later
-- graph of the same command finds it in the store, or builds it again in
-- place, and neither changes what the user sees.
applyEvent :: Word64 -> ProgressEvent -> ProgressState -> ProgressState
applyEvent now event state =
  case event of
    ProgressPlan items -> foldl' (\acc item -> setItem item ItemWaiting acc) state items
    ProgressPrepare item -> transition item (const (ItemPreparing now))
    ProgressStore item -> transition item (const ItemInStore)
    ProgressBuild item total -> transition item (const (ItemBuilding total 0 now Nothing))
    ProgressCompile item -> transition item compiles
    ProgressModules item count -> transition item (compiled count)
    ProgressLink item -> transition item links
    ProgressDone item -> transition item done
    ProgressWorkers count -> state {stateWorkers = count}
    ProgressTaskStart kind -> state {stateActive = MonoidMap.adjust (+ 1) kind (stateActive state)}
    ProgressTaskEnd kind -> state {stateActive = MonoidMap.adjust (subtract 1) kind (stateActive state)}
    ProgressLog _ -> state
    ProgressLogOnce message -> state {stateLogged = Set.insert message (stateLogged state)}
  where
    compiles current =
      case current of
        ItemBuilding total count start Nothing -> ItemBuilding total count start (Just now)
        other -> other
    compiled count current =
      case current of
        ItemBuilding total before start compiling -> ItemBuilding total (min total (before + count)) start compiling
        other -> other
    links current =
      case current of
        ItemBuilding total _ start compiling -> ItemLinking total (fromMaybe start compiling)
        other -> other
    done current =
      case current of
        ItemBuilding total _ start compiling -> ItemDone total (now - fromMaybe start compiling)
        ItemLinking total start -> ItemDone total (now - start)
        _ -> ItemDone 0 0
    transition item step =
      case Map.lookup item (stateItems state) of
        Just (ItemDone _ _) -> state
        Just current -> setItem item (step current) state
        Nothing -> setItem item (step ItemWaiting) state
    setItem item value acc =
      acc
        { stateItems = Map.insert item value (stateItems acc),
          stateOrder = if item `elem` stateOrder acc then stateOrder acc else stateOrder acc <> [item]
        }

itemState :: ProgressState -> ProgressItem -> ItemState
itemState state item = fromMaybe ItemWaiting (Map.lookup item (stateItems state))

-- | Whether the event moved the item to a state it was not in before.
changedTo :: ProgressState -> ProgressState -> ProgressItem -> Bool
changedTo before after item = itemState before item /= itemState after item

countItems :: (ItemState -> Bool) -> ProgressState -> Int
countItems predicate state = length (filter predicate (Map.elems (stateItems state)))

isDone, isInStore, isWaiting :: ItemState -> Bool
isDone value = case value of ItemDone _ _ -> True; _ -> False
isInStore value = value == ItemInStore
isWaiting value = value == ItemWaiting

-- * Plain output

-- | One line for each event that changes what a reader of a log wants to
-- know: the plan, and each item that the store holds, builds, links, or
-- completes.
withPlainProgress :: Handle -> (ProgressReporter -> IO a) -> IO a
withPlainProgress handle action = do
  now <- getMonotonicTimeNSec
  stateVar <- newMVar (initialState now)
  -- The events come from every worker thread, and the handle is not
  -- buffered, so the write stays under the lock and is one string: a write
  -- outside the lock, or one write for each line, interleaves with the
  -- writes of the other threads.
  let report event = do
        evaluateLog event
        modifyMVar_ stateVar $ \before -> do
          at <- getMonotonicTimeNSec
          let after = applyEvent at event before
              lines' = plainLines before after event
          unless (null lines') $ do
            hPutStr handle (concatMap (<> "\n") lines')
            hFlush handle
          pure after
  action ProgressReporter {progressReport = report, progressColor = False}

-- | Evaluate the text of a log line before a reporter takes its lock.
-- The text can be lazy: the line of a System FC pass gives the size of the
-- program after the pass, so the evaluation of the text runs the pass. In
-- the lock, that evaluation stops each other worker at its next event.
evaluateLog :: ProgressEvent -> IO ()
evaluateLog event =
  case event of
    ProgressLog message -> void (evaluate (force message))
    ProgressLogOnce message -> void (evaluate (force message))
    _ -> pure ()

-- | The lines of a log message. A message of a splice or of a child process
-- can have CRLF line ends. The live output clears the rest of each line
-- after its text. After a carriage return, that erases the text.
logLines :: String -> [String]
logLines = map (dropWhileEnd (== '\r')) . lines

plainLines :: ProgressState -> ProgressState -> ProgressEvent -> [String]
plainLines before after event =
  case event of
    ProgressPlan items -> planHeading items : map (("  " <>) . renderProgressItem) items
    ProgressStore item | changed item -> ["store  " <> renderProgressItem item]
    ProgressBuild item total | changed item -> ["build  " <> renderProgressItem item <> " (" <> renderModules total <> ")"]
    ProgressLink item | changed item -> ["link   " <> renderProgressItem item]
    ProgressDone item
      | changed item,
        ItemDone _ elapsed <- itemState after item ->
          ["built  " <> renderProgressItem item <> " in " <> renderElapsed elapsed]
    ProgressLog message -> logLines message
    ProgressLogOnce message | message `Set.notMember` stateLogged before -> logLines message
    _ -> []
  where
    changed = changedTo before after

planHeading :: [ProgressItem] -> String
planHeading items =
  "Plan: "
    <> intercalate
      ", "
      ( [renderCount packages "package" | packages > 0]
          <> [renderCount executables "executable" | executables > 0]
          <> [renderCount testSuites "test suite" | testSuites > 0]
      )
  where
    packages = length [() | ItemPackage _ <- items]
    executables = length [() | ItemExecutable _ <- items]
    testSuites = length [() | ItemTestSuite _ <- items]

renderCount :: Int -> String -> String
renderCount count noun = show count <> " " <> noun <> (if count == 1 then "" else "s")

renderModules :: Int -> String
renderModules count
  | count == 0 = "no modules"
  | otherwise = renderCount count "module"

-- | A duration with one decimal below one minute, and as minutes and
-- seconds above it.
renderElapsed :: Word64 -> String
renderElapsed nanoseconds
  | seconds < 60 = showFFloat (Just 1) seconds " s"
  | otherwise = show minutes <> " min " <> show remainder <> " s"
  where
    seconds = fromIntegral nanoseconds / 1e9 :: Double
    whole = nanoseconds `div` 1000000000
    (minutes, remainder) = whole `divMod` 60

-- * Live output

-- | What the frame thread and the event handlers share.
data LiveState = LiveState
  { liveProgress :: !ProgressState,
    -- | The lines that stay, newest first, written before the next frame.
    livePending :: ![String],
    -- | How many lines the frame on the screen has.
    liveFrameLines :: !Int,
    liveTick :: !Int
  }

-- | A frame at the bottom of the terminal that redraws ten times a second,
-- below the lines that stay. The frame shows the items that build, with
-- a bar each, how many wait, and how busy the workers are.
withLiveProgress :: Handle -> Bool -> (ProgressReporter -> IO a) -> IO a
withLiveProgress handle color action = do
  now <- getMonotonicTimeNSec
  liveVar <- newMVar (LiveState (initialState now) [] 0 0)
  let report event = do
        evaluateLog event
        modifyMVar_ liveVar $ \live -> do
          at <- getMonotonicTimeNSec
          let before = liveProgress live
              after = applyEvent at event before
          width <- terminalWidth handle
          pure
            live
              { liveProgress = after,
                livePending = reverse (liveLines color width before after event) <> livePending live
              }
      reporter = ProgressReporter {progressReport = report, progressColor = color}
      setup = do
        buffering <- hGetBuffering handle
        hSetBuffering handle (BlockBuffering Nothing)
        hPutStr handle hideCursor
        hFlush handle
        pure buffering
      -- After a failure the last frame stays on the screen, above the
      -- message of the failure: it tells how far the command got.
      teardown failed buffering = do
        modifyMVar_ liveVar $ \live -> do
          now' <- getMonotonicTimeNSec
          (width, height) <- terminalSize handle
          let pending = reverse (livePending live)
              frame = if failed then renderFrame color width height now' (liveTick live) (liveProgress live) else []
          hPutStr handle (drawFrame (liveFrameLines live) (pending <> frame) <> showCursor)
          hFlush handle
          pure live {livePending = [], liveFrameLines = 0}
        hSetBuffering handle buffering
  mask $ \restore -> do
    buffering <- setup
    result <-
      try . restore $
        withAsync (forever (threadDelay 100000 >> redrawLive handle color liveVar)) $ \_ ->
          action reporter
    teardown (either (const True) (const False) result) buffering
    either (throwIO :: SomeException -> IO a) pure result

redrawLive :: Handle -> Bool -> MVar LiveState -> IO ()
redrawLive handle color liveVar =
  modifyMVar_ liveVar $ \live -> do
    now <- getMonotonicTimeNSec
    (width, height) <- terminalSize handle
    let pending = reverse (livePending live)
        frame = renderFrame color width height now (liveTick live) (liveProgress live)
    hPutStr handle (drawFrame (liveFrameLines live) (pending <> frame))
    hFlush handle
    pure live {livePending = [], liveFrameLines = length frame, liveTick = liveTick live + 1}

terminalWidth :: Handle -> IO Int
terminalWidth handle = fst <$> terminalSize handle

-- | Replace the old frame of the given height with the new lines. The
-- output moves up over the old frame and writes each new line over the
-- old line, then clears the rest of that line. Then it clears the lines
-- below. The output does not clear the old frame first: the terminal can
-- show the screen between two writes, and an empty frame then flickers.
-- A terminal that supports synchronized output shows the change as one
-- update. Other terminals ignore the two mode sequences.
drawFrame :: Int -> [String] -> String
drawFrame count newLines =
  beginUpdate
    <> moveUp
    <> concatMap (<> "\ESC[K\n") newLines
    <> "\ESC[J"
    <> endUpdate
  where
    moveUp
      | count <= 0 = ""
      | otherwise = "\ESC[" <> show count <> "A\r"

beginUpdate, endUpdate :: String
beginUpdate = "\ESC[?2026h"
endUpdate = "\ESC[?2026l"

hideCursor, showCursor :: String
hideCursor = "\ESC[?25l"
showCursor = "\ESC[?25h"

-- | The lines of the live output that stay: the plan, and each item that
-- completes. An item the store holds is counted in the frame and not
-- listed, so that a plan with many installed packages stays short.
liveLines :: Bool -> Int -> ProgressState -> ProgressState -> ProgressEvent -> [String]
liveLines color width before after event =
  case event of
    ProgressPlan items -> planHeading items : wrapItems width (map renderProgressItem items)
    ProgressDone item
      | changedTo before after item,
        ItemDone total elapsed <- itemState after item ->
          [ sgr color green "✔ "
              <> renderProgressItem item
              <> sgr color dim ("  " <> intercalate "  " ([renderModules total | total > 0] <> [renderElapsed elapsed]))
          ]
    ProgressLog message -> logLines message
    ProgressLogOnce message | message `Set.notMember` stateLogged before -> logLines message
    _ -> []

-- | Lay the names out in rows of the width, indented by two columns.
wrapItems :: Int -> [String] -> [String]
wrapItems width = go [] 0
  where
    limit = max 20 width - 2
    go row used names =
      case names of
        [] -> [flush row | not (null row)]
        name : rest
          | null row -> go [name] (length name) rest
          | used + 2 + length name <= limit -> go (name : row) (used + 2 + length name) rest
          | otherwise -> flush row : go [name] (length name) rest
    flush row = "  " <> intercalate "  " (reverse row)

-- | The frame: a bar of every module of the plan, the items that received
-- work last, several to a line, and a line that counts the rest. The
-- frame keeps a small height whatever the size of the plan: a plan of
-- many dozens of packages has most of them parsed and waiting for the
-- units they import, and listing those says nothing new.
renderFrame :: Bool -> Int -> Int -> Word64 -> Int -> ProgressState -> [String]
renderFrame color width height now tick state
  | Map.null (stateItems state) = [truncateLine width (sgr color cyan (spinner tick) <> " Solving the plan · " <> renderClock (now - stateStart state))]
  | otherwise = map (truncateLine width) (summaryLine : workLines <> statusLine)
  where
    values = Map.elems (stateItems state)
    total = Map.size (stateItems state)
    built = countItems isDone state
    inStore = countItems isInStore state
    modulesTotal = sum (map itemModules values)
    modulesDone = sum (map itemModulesDone values)
    busy = getSum (fold (stateActive state))
    kinds = [show count <> " " <> kindName kind | (kind, Sum count) <- MonoidMap.toList (stateActive state)]
    -- The first line fits 80 columns: the store count and the kinds of
    -- the running tasks go on the status line.
    summaryLine =
      sgr color cyan (spinner tick)
        <> " "
        <> renderBar color 16 modulesTotal modulesDone
        <> " "
        <> sgr color bold (show modulesDone <> "/" <> show modulesTotal <> " modules")
        <> " · "
        <> show built
        <> "/"
        <> show total
        <> " packages"
        <> " · "
        <> show busy
        <> "/"
        <> show (stateWorkers state)
        <> " threads · "
        <> renderClock (now - stateStart state)
    -- The items with work under way, in the order that their work
    -- started. This order does not change while an item works, so an entry
    -- does not move from one frame to the next. An item whose units have
    -- not type checked yet is parsed and waits for the units it imports;
    -- it is counted, not listed.
    working =
      map
        snd
        ( sortOn
            fst
            [ (started, (item, value))
            | item <- stateOrder state,
              let value = itemState state item,
              Just started <- [itemStarted value]
            ]
        )
    waiting = length (filter isWaiting values)
    rows = max 1 (min 3 (height - 3))
    (workLines, shownCount) = packEntries width rows (map renderWork working)
    hidden = length working - shownCount
    statusParts =
      [show inStore <> " in store" | inStore > 0]
        <> ["tasks: " <> intercalate ", " kinds | not (null kinds)]
        <> ["… " <> show hidden <> " more" | hidden > 0]
        <> [show waiting <> " waiting" | waiting > 0]
    statusLine = ["  " <> sgr color dim (intercalate " · " statusParts) | not (null statusParts)]
    renderWork (item, value) =
      renderProgressItem item
        <> " "
        <> case value of
          ItemPreparing _ -> sgr color dim "configuring"
          ItemBuilding 0 _ _ _ -> sgr color dim "no modules"
          -- The count has the width of the total, so that the entry keeps
          -- its width and the entries after it do not move.
          ItemBuilding modules done _ _ ->
            let totalText = show modules
             in sgr color dim (padLeftWith ' ' (length totalText) (show done) <> "/" <> totalText)
          ItemLinking _ _ -> sgr color dim "linking"
          _ -> ""

-- | The modules of an item, and the modules of it that are compiled.
itemModules, itemModulesDone :: ItemState -> Int
itemModules value =
  case value of
    ItemBuilding modules _ _ _ -> modules
    ItemLinking modules _ -> modules
    ItemDone modules _ -> modules
    _ -> 0
itemModulesDone value =
  case value of
    ItemBuilding _ done _ _ -> done
    ItemLinking modules _ -> modules
    ItemDone modules _ -> modules
    _ -> 0

-- | When the work of an item started: the time it started to configure,
-- or the time its first unit type checked. A link keeps the time of the
-- type check. Nothing for an item that waits, that the store holds, that
-- is complete, or whose units have not type checked yet.
itemStarted :: ItemState -> Maybe Word64
itemStarted value =
  case value of
    ItemPreparing start -> Just start
    ItemBuilding _ _ _ (Just start) -> Just start
    ItemLinking _ start -> Just start
    _ -> Nothing

-- | Pack the entries into at most the given number of rows of the width,
-- separated by dots and indented by two columns. The result is the rows
-- and how many entries they hold. The width of an entry counts its
-- visible characters, not its escape sequences.
packEntries :: Int -> Int -> [String] -> ([String], Int)
packEntries width rows = go [] 0 [] 0
  where
    limit = max 20 width - 3
    go done count row used entries
      | length done == rows = (reverse done, count)
      | otherwise =
          case entries of
            [] -> (reverse (flush row done), count)
            entry : rest
              | null row -> go done (count + 1) [entry] (visibleLength entry) rest
              | used + 3 + visibleLength entry <= limit -> go done (count + 1) (entry : row) (used + 3 + visibleLength entry) rest
              | otherwise -> go (flush row done) count [] 0 entries
    flush row done = if null row then done else ("  " <> intercalate " · " (reverse row)) : done

-- | The columns a string takes, without its escape sequences.
visibleLength :: String -> Int
visibleLength = length . stripEscapes
  where
    stripEscapes text =
      case text of
        [] -> []
        '\ESC' : rest -> stripEscapes (drop 1 (dropWhile (/= 'm') rest))
        character : rest -> character : stripEscapes rest

renderBar :: Bool -> Int -> Int -> Int -> String
renderBar color cells total done =
  sgr color green (replicate filled '█') <> sgr color dim (replicate (cells - filled) '░')
  where
    filled
      | total <= 0 = 0
      | otherwise = min cells ((done * cells) `div` total)

kindName :: TaskKind -> String
kindName kind =
  case kind of
    TaskPackage -> "package"
    TaskParse -> "parse"
    TaskResolve -> "resolve"
    TaskTypeCheck -> "type-check"
    TaskBackend -> "backend"

spinner :: Int -> String
spinner tick = [frames !! (tick `mod` length frames)]
  where
    frames = "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏"

-- | Minutes and seconds, as a clock shows them.
renderClock :: Word64 -> String
renderClock nanoseconds = show minutes <> ":" <> padLeftWith '0' 2 (show seconds)
  where
    (minutes, seconds) = (nanoseconds `div` 1000000000) `divMod` 60

-- | Cut a line at the width, so that it does not wrap and move the frame.
-- The escape sequences take no columns and are kept whole.
truncateLine :: Int -> String -> String
truncateLine width = go (max 1 width - 1)
  where
    go remaining text =
      case text of
        [] -> []
        '\ESC' : rest ->
          let (sequence', after) = break (== 'm') rest
           in '\ESC' : sequence' <> take 1 after <> go remaining (drop 1 after)
        character : rest
          | remaining <= 0 -> []
          | otherwise -> character : go (remaining - 1) rest

sgr :: Bool -> String -> String -> String
sgr color code text
  | color && not (null text) = "\ESC[" <> code <> "m" <> text <> "\ESC[0m"
  | otherwise = text

bold, dim, green, cyan :: String
bold = "1"
dim = "2"
green = "32"
cyan = "36"

padLeftWith :: Char -> Int -> String -> String
padLeftWith fill width text = replicate (width - length text) fill <> text
