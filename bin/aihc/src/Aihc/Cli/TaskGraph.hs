module Aihc.Cli.TaskGraph
  ( NextTask (..),
    Task (..),
    TaskGraph,
    TaskId (..),
    TaskKind (..),
    TaskObserver (..),
    TaskTiming (..),
    addTasks,
    noTaskObserver,
    allocateTaskIds,
    endTask,
    packageTask,
    renderDuration,
    renderTaskTimeline,
    runTaskGraph,
    runTaskGraphWith,
    runTaskGraphWithSlots,
  )
where

import Aihc.Cli.WorkerSlots (WorkerSlots, giveWorkerSlot, newWorkerSlots, takeWorkerSlot, workerSlotCount)
import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.Async (replicateConcurrently_)
import Control.Concurrent.STM
  ( STM,
    TVar,
    atomically,
    modifyTVar',
    newTVarIO,
    readTVar,
    readTVarIO,
    retry,
    writeTVar,
  )
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (foldl', sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)

-- | The identity of a task within one graph. The caller numbers its tasks,
-- so the graph stores and compares machine integers: naming the tasks made
-- every dependency edge a comparison of module names joined into a string.
newtype TaskId = TaskId Int
  deriving (Eq, Ord, Show)

data TaskKind
  = -- | A task of a package as a whole: prepare, partition, or finish.
    TaskPackage
  | TaskTypeCheck
  | TaskResolve
  | TaskParse
  | TaskBackend
  deriving (Eq, Show)

instance Ord TaskKind where
  compare left right = compare (taskKindPriority left) (taskKindPriority right)

-- | The usual order in which a worker takes ready tasks. A task that is late in
-- the pipeline of a unit goes first: its unit then ends and its data dies.
-- If the early phases went first, the parse trees and the System FC of
-- most units of a large graph would be live at one time.
taskKindPriority :: TaskKind -> Int
taskKindPriority kind =
  case kind of
    TaskPackage -> 0
    TaskBackend -> 1
    TaskTypeCheck -> 2
    TaskResolve -> 3
    TaskParse -> 4

data Task = Task
  { taskId :: !TaskId,
    taskKind :: !TaskKind,
    taskOrder :: !Int,
    taskDependencies :: !(Set TaskId),
    -- | An estimate of the time of the task, or 0 if there is no estimate.
    -- Only the ratio of two costs has a meaning. Refer to 'takeReadyTask'.
    taskCost :: !Int,
    -- | The work of the task. The result can name the task that uses the data
    -- of this task. Refer to 'NextTask'.
    taskAction :: !(IO (Maybe NextTask))
  }

-- | A task that takes its input from the task that ends. If the next task
-- waits only for the task that ends, the same worker runs it at once, with
-- an action that has the input. The input then stays in the local heap of
-- the worker. If the next task also waits for a different task, the store
-- action puts the input where the 'taskAction' of the next task finds it.
-- The collector copies a stored value into the global heap, and this copy
-- is slow for a large tree.
data NextTask = NextTask
  { nextTaskId :: !TaskId,
    nextTaskAction :: !(IO (Maybe NextTask)),
    nextTaskStore :: !(IO ())
  }

-- | The work of a task that gives no data to a next task.
endTask :: IO () -> IO (Maybe NextTask)
endTask = (Nothing <$)

-- | A task of a package as a whole, with no estimate of its time. It gives
-- no data to a next task.
packageTask :: Int -> TaskId -> Set TaskId -> IO () -> Task
packageTask order name dependencies action =
  Task
    { taskId = name,
      taskKind = TaskPackage,
      taskOrder = order,
      taskDependencies = dependencies,
      taskCost = 0,
      taskAction = endTask action
    }

data TaskTiming = TaskTiming
  { -- | The number of the worker slot that the task took when it started.
    -- The number is one to the slot count, or more than the count for a
    -- task that took a slot when no slot was free.
    timingSlot :: !Int,
    timingTask :: !TaskId,
    timingKind :: !TaskKind,
    timingStart :: !Word64,
    timingEnd :: !Word64
  }
  deriving (Eq, Show)

-- | What a graph tells about its run: how many workers it has, and when
-- a task of a kind starts and ends. The progress output counts them.
data TaskObserver = TaskObserver
  { observeWorkers :: Int -> IO (),
    observeTaskStart :: TaskKind -> IO (),
    observeTaskEnd :: TaskKind -> IO ()
  }

noTaskObserver :: TaskObserver
noTaskObserver = TaskObserver (const (pure ())) (const (pure ())) (const (pure ()))

data ReadyTask = ReadyTask !TaskKind !Int !TaskId
  deriving (Eq, Ord, Show)

data TaskState = TaskState
  { stateReady :: !(Set ReadyTask),
    -- | The ready tasks that have a cost, in the order of their chains.
    stateReadyChains :: !(Set (Int, TaskId)),
    -- | The cost of the longest chain that starts at a task: its own cost
    -- and the cost of the tasks after it. Only the tasks in the graph count.
    -- When a package adds its units, the chains below them become longer.
    stateChains :: !(Map TaskId Int),
    -- | The cost of all tasks in the graph that are not complete.
    stateRemainingCost :: !Int,
    stateWaitCounts :: !(MonoidMap TaskId (Sum Int)),
    stateDependents :: !(MonoidMap TaskId [TaskId]),
    -- | The tasks that ran, which a task added later can depend on.
    stateCompleted :: !(Set TaskId),
    -- | The tasks added and not yet run, the running ones among them.
    stateRemaining :: !Int
  }

-- | A graph that runs. A task that runs can add tasks to it, each with
-- dependencies on tasks already in the graph, run or not. The graph ends
-- when every task added has run, so a task that adds tasks does so before
-- it ends.
data TaskGraph = TaskGraph
  { graphTasks :: !(TVar (Map TaskId Task)),
    graphState :: !(TVar TaskState),
    graphNextId :: !(TVar Int),
    graphTimings :: !(IORef [TaskTiming])
  }

runTaskGraph :: Int -> [Task] -> IO [TaskTiming]
runTaskGraph requestedWorkers tasks = runTaskGraphWith noTaskObserver requestedWorkers (`addTasks` tasks)

-- | Run a graph that the seed action fills. The seed runs before the
-- workers start, and its tasks add the rest.
runTaskGraphWith :: TaskObserver -> Int -> (TaskGraph -> IO ()) -> IO [TaskTiming]
runTaskGraphWith observer requestedWorkers seed = do
  slots <- newWorkerSlots requestedWorkers
  runTaskGraphWithSlots observer slots 0 seed

-- | Run a graph with slots that the caller made, and with a number of
-- threads more than the slots. A task runs only on a thread that holds a
-- slot. Thus the slots limit the tasks that use the processor, and the
-- threads more than the slots run the tasks that start while other tasks
-- wait in 'withoutWorkerSlot'.
runTaskGraphWithSlots :: TaskObserver -> WorkerSlots -> Int -> (TaskGraph -> IO ()) -> IO [TaskTiming]
runTaskGraphWithSlots observer slots waitingThreads seed = do
  graph <-
    TaskGraph
      <$> newTVarIO Map.empty
      <*> newTVarIO (TaskState Set.empty Set.empty Map.empty 0 MonoidMap.empty MonoidMap.empty Set.empty 0)
      <*> newTVarIO 0
      <*> newIORef []
  seed graph
  let workers = workerSlotCount slots
  observeWorkers observer workers
  replicateConcurrently_ (workers + max 0 waitingThreads) (runWorker observer slots graph)
  sortOn timingStart <$> readIORef (graphTimings graph)

-- | A range of identifiers no other task of the graph has: the first of
-- @count@ consecutive ones.
allocateTaskIds :: TaskGraph -> Int -> IO Int
allocateTaskIds graph count =
  atomically $ do
    next <- readTVar (graphNextId graph)
    writeTVar (graphNextId graph) (next + count)
    pure next

-- | Add tasks to the graph. Each dependency is a task of the graph, added
-- before or in this call. A cycle among the tasks is not checked: the
-- callers build their graphs from a dependency order that is already
-- acyclic, and a phase of a unit only ever waits on an earlier phase of
-- the same unit or on a unit before it.
addTasks :: TaskGraph -> [Task] -> IO ()
addTasks graph tasks = do
  known <- readTVarIO (graphTasks graph)
  let added = Map.fromList [(taskId task, task) | task <- tasks]
      duplicateCount = length tasks - Map.size added
      duplicates = Map.keysSet (Map.intersection known added)
      missingIds = Set.fromList [identifier | task <- tasks, identifier <- Set.toList (taskDependencies task), Map.notMember identifier added, Map.notMember identifier known]
  when (duplicateCount /= 0 || not (Set.null duplicates)) $
    ioError (userError "Task graph has duplicate task identifiers")
  unless (Set.null missingIds) $
    ioError (userError ("Task graph has missing dependencies: " <> show (Set.toAscList missingIds)))
  atomically $ do
    modifyTVar' (graphTasks graph) (Map.union added)
    taskMap <- readTVar (graphTasks graph)
    modifyTVar' (graphState graph) (\state -> foldl' addTask (extendChains taskMap tasks state) tasks)
  where
    addTask state task =
      let waiting = Set.size (taskDependencies task Set.\\ stateCompleted state)
          added = if waiting == 0 then insertReady task state else state
       in added
            { stateRemainingCost = stateRemainingCost state + taskCost task,
              stateWaitCounts = MonoidMap.set (taskId task) (Sum waiting) (stateWaitCounts state),
              stateDependents = addTaskDependents (stateDependents state) task,
              stateRemaining = stateRemaining state + 1
            }

addTaskDependents :: MonoidMap TaskId [TaskId] -> Task -> MonoidMap TaskId [TaskId]
addTaskDependents dependents task =
  foldl'
    (flip (MonoidMap.adjust (taskId task :)))
    dependents
    (Set.toList (taskDependencies task))

-- | Put new tasks into 'stateChains', and make the chains below them
-- longer. A task usually has a larger number than its dependencies. Thus
-- the walk takes the largest number first, and visits most tasks one time.
extendChains :: Map TaskId Task -> [Task] -> TaskState -> TaskState
extendChains taskMap tasks state0 = walk (Set.fromList (map taskId tasks)) start
  where
    start = state0 {stateChains = foldl' (\chains task -> Map.insert (taskId task) (taskCost task) chains) (stateChains state0) tasks}
    walk pending state =
      case Set.maxView pending of
        Nothing -> state
        Just (identifier, rest) ->
          let above = chainOf state identifier
              dependencies = maybe [] (Set.toList . taskDependencies) (Map.lookup identifier taskMap)
              (pending', state') = foldl' (raise above) (rest, state) dependencies
           in walk pending' state'
    raise above (pending, state) identifier =
      case (Map.lookup identifier taskMap, Map.lookup identifier (stateChains state)) of
        (Just task, Just old)
          | new > old ->
              ( Set.insert identifier pending,
                state
                  { stateChains = Map.insert identifier new (stateChains state),
                    stateReadyChains =
                      if Set.member (old, identifier) (stateReadyChains state)
                        then Set.insert (new, identifier) (Set.delete (old, identifier) (stateReadyChains state))
                        else stateReadyChains state
                  }
              )
          where
            new = above + taskCost task
        -- A complete task has no chain.
        _ -> (pending, state)

chainOf :: TaskState -> TaskId -> Int
chainOf state identifier = Map.findWithDefault 0 identifier (stateChains state)

insertReady :: Task -> TaskState -> TaskState
insertReady task state =
  state
    { stateReady = Set.insert (readyTask task) (stateReady state),
      stateReadyChains =
        if taskCost task > 0
          then Set.insert (chainOf state (taskId task), taskId task) (stateReadyChains state)
          else stateReadyChains state
    }

removeReady :: ReadyTask -> TaskState -> TaskState
removeReady ready@(ReadyTask _ _ identifier) state =
  state
    { stateReady = Set.delete ready (stateReady state),
      stateReadyChains = Set.delete (chainOf state identifier, identifier) (stateReadyChains state)
    }

readyTask :: Task -> ReadyTask
readyTask task = ReadyTask (taskKind task) (taskOrder task) (taskId task)

runWorker :: TaskObserver -> WorkerSlots -> TaskGraph -> IO ()
runWorker observer slots graph = do
  thread <- myThreadId
  taken <- atomically (takeReadyTask slots thread graph)
  case taken of
    Nothing -> pure ()
    Just (ready@(ReadyTask _ _ identifier), slot) -> do
      taskMap <- readTVarIO (graphTasks graph)
      let task = fromMaybe (error "missing ready task") (Map.lookup identifier taskMap)
      runTask slot ready (taskAction task)
      atomically (giveWorkerSlot slots thread)
      runWorker observer slots graph
  where
    runTask slot ready@(ReadyTask kind _ identifier) action = do
      observeTaskStart observer kind
      started <- getMonotonicTimeNSec
      result <- try action
      ended <- getMonotonicTimeNSec
      observeTaskEnd observer kind
      atomicModifyIORef' (graphTimings graph) (\items -> (TaskTiming slot identifier kind started ended : items, ()))
      case result of
        Left exception -> throwIO (exception :: SomeException)
        Right Nothing -> atomically (completeTask graph ready)
        Right (Just next) -> do
          kept <- atomically (completeAndTakeNext graph ready (nextTaskId next))
          case kept of
            Just readyNext -> runTask slot readyNext (nextTaskAction next)
            Nothing -> do
              nextTaskStore next
              atomically (completeTask graph ready)

-- | Complete a task and take the next task, if the next task waits only for
-- the task that ends. Otherwise, change nothing.
completeAndTakeNext :: TaskGraph -> ReadyTask -> TaskId -> STM (Maybe ReadyTask)
completeAndTakeNext graph ready next = do
  state <- readTVar (graphState graph)
  taskMap <- readTVar (graphTasks graph)
  case Map.lookup next taskMap of
    Just task | MonoidMap.get next (stateWaitCounts state) == Sum 1 -> do
      completeTask graph ready
      modifyTVar' (graphState graph) (removeReady (readyTask task))
      pure (Just (readyTask task))
    _ -> pure Nothing

-- | Take a ready task and a slot for it, or nothing when the graph ended.
-- The result has the number of the slot.
--
-- Usually, the first task in the order of 'ReadyTask' goes. But the graph
-- needs at least the time of its longest chain. If that chain starts late,
-- it runs alone at the end. Thus, the task with the longest chain goes
-- first when the chain is critical: it is not much shorter than the time
-- of the remaining tasks on all slots. The costs are only estimates. For
-- this reason, a chain is critical from two thirds of that time.
--
-- The longest chain does not always go first. The type checks of the
-- modules that no other module imports would then come last, and also
-- their errors.
takeReadyTask :: WorkerSlots -> ThreadId -> TaskGraph -> STM (Maybe (ReadyTask, Int))
takeReadyTask slots thread graph = do
  let stateVar = graphState graph
  state <- readTVar stateVar
  taskMap <- readTVar (graphTasks graph)
  case Set.lookupMin (stateReady state) of
    Just first@(ReadyTask kind _ firstId) -> do
      slot <- takeWorkerSlot slots thread
      let critical chain = 3 * chain * workerSlotCount slots >= 2 * stateRemainingCost state
          ready =
            case Set.lookupMax (stateReadyChains state) of
              Just (chain, longest)
                | kind /= TaskPackage, longest /= firstId, critical chain -> maybe first readyTask (Map.lookup longest taskMap)
              _ -> first
      writeTVar stateVar (removeReady ready state)
      pure (Just (ready, slot))
    Nothing
      | stateRemaining state == 0 -> pure Nothing
      | otherwise -> retry

completeTask :: TaskGraph -> ReadyTask -> STM ()
completeTask graph (ReadyTask _ _ identifier) = do
  taskMap <- readTVar (graphTasks graph)
  modifyTVar' (graphState graph) (complete taskMap)
  -- Keep task metadata for later dependencies, but release completed actions.
  modifyTVar' (graphTasks graph) (Map.adjust (\task -> task {taskAction = pure Nothing}) identifier)
  where
    complete taskMap state =
      let dependents = MonoidMap.get identifier (stateDependents state)
          (waitCounts, newlyReady) = foldl' (unlock taskMap) (stateWaitCounts state, []) dependents
          unlocked = foldl' (flip insertReady) state newlyReady
       in unlocked
            { stateChains = Map.delete identifier (stateChains state),
              stateRemainingCost = stateRemainingCost state - maybe 0 taskCost (Map.lookup identifier taskMap),
              stateWaitCounts = waitCounts,
              stateDependents = MonoidMap.nullify identifier (stateDependents state),
              stateCompleted = Set.insert identifier (stateCompleted state),
              stateRemaining = stateRemaining state - 1
            }

    unlock taskMap (waitCounts, ready) dependent =
      let nextWaitCounts = MonoidMap.adjust (subtract 1) dependent waitCounts
       in if MonoidMap.nullKey dependent nextWaitCounts
            then case Map.lookup dependent taskMap of
              Just task -> (nextWaitCounts, task : ready)
              Nothing -> error "missing dependent task"
            else (nextWaitCounts, ready)

-- | The timeline of a compile. The phases are the serial stretches that
-- run between the task graphs, as label and duration; they report no task,
-- so they are the idle stretches of the timeline.
renderTaskTimeline :: Bool -> [(String, Word64)] -> [TaskTiming] -> String
renderTaskTimeline _ phases [] = unlines (renderPhases phases <> ["Frontend time: 0.000 ns", "Compile time: 0.000 ns"])
renderTaskTimeline useColor phases timings =
  unlines
    ( map renderSlot slotNumbers
        <> [axis, renderLegend]
        <> renderPhases phases
        <> [ "Frontend time: " <> renderDuration frontend,
             "Compile time: " <> renderDuration total
           ]
        <> map renderKindTotal [TaskPackage, TaskParse, TaskResolve, TaskTypeCheck, TaskBackend]
    )
  where
    start = minimum (map timingStart timings)
    end = maximum (map timingEnd timings)
    total = max 1 (end - start)
    frontend =
      case [timingEnd timing | timing <- timings, timingKind timing == TaskTypeCheck] of
        [] -> 0
        typeCheckEnds -> max 1 (maximum typeCheckEnds - start)
    width = 60
    slotNumbers = [1 .. maximum (map timingSlot timings)]
    labelWidth = length (show (maximum slotNumbers))
    renderSlot slot =
      "Slot "
        <> padLeft labelWidth (show slot)
        <> " |"
        <> concat [symbolAt slot column | column <- [0 .. width - 1]]
        <> "|"
    symbolAt slot column =
      case [ timingKind timing
           | timing <- timings,
             timingSlot timing == slot,
             containsColumn column timing
           ] of
        kind : _ -> kindSymbol useColor kind
        [] -> "."
    containsColumn column timing =
      let columnStart = start + (fromIntegral column * total) `div` fromIntegral width
          columnEnd = start + (fromIntegral (column + 1) * total) `div` fromIntegral width
       in timingStart timing <= columnEnd && columnStart <= timingEnd timing
    axis = replicate (5 + labelWidth + 2) ' ' <> "0" <> replicate (width - 2) ' ' <> renderDuration total
    renderLegend =
      unwords
        [ kindSymbol useColor TaskPackage <> "=package",
          kindSymbol useColor TaskParse <> "=parse",
          kindSymbol useColor TaskResolve <> "=resolve",
          kindSymbol useColor TaskTypeCheck <> "=type-check",
          kindSymbol useColor TaskBackend <> "=backend",
          ".=idle"
        ]
    renderKindTotal kind =
      let matching = [timing | timing <- timings, timingKind timing == kind]
          totalNs = sum [timingEnd timing - timingStart timing | timing <- matching]
          spanNs =
            case matching of
              [] -> 0
              _ -> maximum (map timingEnd matching) - minimum (map timingStart matching)
       in kindSymbol useColor kind
            <> " total: "
            <> renderDuration totalNs
            <> ", spanning "
            <> renderSpanDuration spanNs

renderPhases :: [(String, Word64)] -> [String]
renderPhases phases = [name <> " time: " <> renderDuration duration | (name, duration) <- phases]

kindSymbol :: Bool -> TaskKind -> String
kindSymbol useColor kind = colorize useColor (kindColor kind) [kindGlyph kind]

kindGlyph :: TaskKind -> Char
kindGlyph kind =
  case kind of
    TaskPackage -> '▆'
    TaskParse -> '▁'
    TaskResolve -> '▂'
    TaskTypeCheck -> '▄'
    TaskBackend -> '█'

kindColor :: TaskKind -> String
kindColor kind =
  case kind of
    TaskPackage -> "33"
    TaskParse -> "37"
    TaskResolve -> "32"
    TaskTypeCheck -> "34"
    TaskBackend -> "35"

colorize :: Bool -> String -> String -> String
colorize useColor color value
  | useColor = "\ESC[" <> color <> "m" <> value <> "\ESC[0m"
  | otherwise = value

renderDuration :: Word64 -> String
renderDuration = renderScaledDuration durationDecimalPlaces

renderSpanDuration :: Word64 -> String
renderSpanDuration = renderScaledDuration spanDecimalPlaces

renderScaledDuration :: (Double -> Int) -> Word64 -> String
renderScaledDuration decimalPlaces nanoseconds
  | nanoseconds >= 60000000000 = renderUnit 60000000000 "min"
  | nanoseconds >= 1000000000 = renderUnit 1000000000 "s"
  | nanoseconds >= 1000000 = renderUnit 1000000 "ms"
  | nanoseconds >= 1000 = renderUnit 1000 "µs"
  | otherwise = renderUnit 1 "ns"
  where
    renderUnit divisor unit =
      let value = fromIntegral nanoseconds / divisor :: Double
       in showFFloat (Just (decimalPlaces value)) value "" <> " " <> unit

durationDecimalPlaces :: Double -> Int
durationDecimalPlaces value
  | value >= 100 = 1
  | value >= 10 = 2
  | otherwise = 3

spanDecimalPlaces :: Double -> Int
spanDecimalPlaces value
  | value >= 100 = 0
  | value >= 10 = 1
  | otherwise = 2

padLeft :: Int -> String -> String
padLeft width value = replicate (max 0 (width - length value)) ' ' <> value
