-- | The stage report of a compile: the time of each compiler stage for
-- each unit, and the throughput of the stage in lexer tokens of source for
-- each second. A unit is a strongly connected group of modules. Each table
-- starts at the unit with the lowest throughput, so a source that is
-- much slower than the other sources of a stage is at the top.
--
-- @--timing-report FILE@ writes the report.
module Aihc.Cli.StageReport
  ( Stage (..),
    UnitClock,
    UnitTimes (..),
    newUnitClock,
    addStageTime,
    addPassTimes,
    addNativeStepTimes,
    markStageReused,
    timeStage,
    stageClockNSec,
    readUnitTimes,
    renderStageReport,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (sort, sortOn, zip4)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Control.Concurrent (getNumCapabilities)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)

-- | A stage of the compile of a unit, in pipeline order.
data Stage
  = -- | The parse of the modules: the header in the parse task, and the
    -- declarations when the resolve task first takes the tree. It
    -- includes the read of the file and CPP.
    StageParse
  | -- | The run of the splices of the unit.
    StageSplice
  | -- | Name resolution, without the parse and the splices.
    StageResolve
  | -- | The type check, without the splices.
    StageTypeCheck
  | StageDesugar
  | -- | The System FC optimizer.
    StageOptimize
  | -- | The conversion to GRIN and the GRIN passes.
    StageGrin
  | -- | The generation of native code or WebAssembly.
    StageNative
  | -- | The rest of the backend task: the read of the interfaces and the
    -- write of the stamps.
    StageBackendOther
  deriving (Eq, Ord, Enum, Bounded, Show)

stageName :: Stage -> String
stageName stage =
  case stage of
    StageParse -> "parse"
    StageSplice -> "splice"
    StageResolve -> "resolve"
    StageTypeCheck -> "type-check"
    StageDesugar -> "desugar"
    StageOptimize -> "optimize"
    StageGrin -> "grin"
    StageNative -> "native"
    StageBackendOther -> "backend-other"

data ClockState = ClockState
  { clockTimes :: !(Map Stage Word64),
    -- | The time of each System FC pass, summed over the modules of the
    -- unit.
    clockPasses :: !(Map Text Word64),
    -- | The time of each step of the native stage, summed over the modules
    -- of the unit.
    clockNativeSteps :: !(Map Text Word64),
    -- | The stages that reused their artifacts and did no work.
    clockReused :: !(Set Stage)
  }

-- | The stage times of one unit. The tasks of a unit run one after the
-- other, so two tasks do not write the clock at the same time.
newtype UnitClock = UnitClock (IORef ClockState)

newUnitClock :: IO UnitClock
newUnitClock = UnitClock <$> newIORef (ClockState Map.empty Map.empty Map.empty Set.empty)

addStageTime :: UnitClock -> Stage -> Word64 -> IO ()
addStageTime (UnitClock ref) stage nanoseconds =
  atomicModifyIORef' ref (\state -> (state {clockTimes = Map.insertWith (+) stage nanoseconds (clockTimes state)}, ()))

-- | Add the time of each System FC pass of a module to the unit. A pass
-- that runs more than one time adds each run.
addPassTimes :: UnitClock -> [(Text, Word64)] -> IO ()
addPassTimes (UnitClock ref) passes =
  atomicModifyIORef' ref (\state -> (state {clockPasses = Map.unionWith (+) (clockPasses state) (Map.fromListWith (+) passes)}, ()))

-- | Add the time of each native step of the modules of a unit.
addNativeStepTimes :: UnitClock -> [(Text, Word64)] -> IO ()
addNativeStepTimes (UnitClock ref) steps =
  atomicModifyIORef' ref (\state -> (state {clockNativeSteps = Map.unionWith (+) (clockNativeSteps state) (Map.fromListWith (+) steps)}, ()))

markStageReused :: UnitClock -> Stage -> IO ()
markStageReused (UnitClock ref) stage =
  atomicModifyIORef' ref (\state -> (state {clockReused = Set.insert stage (clockReused state)}, ()))

-- | Run the action and add its time to the stage. The time that the
-- action adds to other stages of the same clock is not part of the stage:
-- for example, the resolve task parses the declarations and can run the
-- splices.
timeStage :: UnitClock -> Stage -> IO a -> IO a
timeStage clock@(UnitClock ref) stage action = do
  before <- totalTime <$> readIORef ref
  started <- stageClockNSec
  result <- action
  ended <- stageClockNSec
  after <- totalTime <$> readIORef ref
  let elapsed = ended - started
      nested = min elapsed (after - before)
  addStageTime clock stage (elapsed - nested)
  pure result
  where
    totalTime = sum . Map.elems . clockTimes

-- | The clock of the stage times, in nanoseconds. With one capability, it
-- is the CPU time of the process and of its child processes that ended.
-- Then the tasks run one after the other, and a stage time does not include
-- the time that the process waits for a processor while other processes
-- use the machine. With more capabilities, the CPU time of the process
-- does not belong to one task, so the clock is the wall clock.
stageClockNSec :: IO Word64
stageClockNSec = do
  capabilities <- getNumCapabilities
  if capabilities == 1
    then do
      cpu <- c_aihc_cpu_time_ns
      if cpu == 0 then getMonotonicTimeNSec else pure cpu
    else getMonotonicTimeNSec

foreign import ccall unsafe "aihc_cpu_time_ns"
  c_aihc_cpu_time_ns :: IO Word64

-- | The times of a unit, for the report.
data UnitTimes = UnitTimes
  { unitTimesPackage :: !Text,
    -- | The names of the modules of the unit, joined with @+@.
    unitTimesLabel :: !Text,
    unitTimesModules :: !Int,
    -- | The size of the sources of the modules: for each module, its file
    -- or its text after CPP, whichever is larger.
    unitTimesBytes :: !Int,
    -- | The number of lexer tokens of the sources after CPP, without the
    -- tokens of the layout rule. The size of a source in tokens does not
    -- change with its comments and its indentation.
    unitTimesTokens :: !Int,
    -- | The time of each stage that did work.
    unitTimesStages :: !(Map Stage Word64),
    -- | The time of each System FC pass, summed over the modules of the
    -- unit. It is empty when the optimize stage reused its artifacts.
    unitTimesPasses :: !(Map Text Word64),
    -- | The time of each native step, summed over the modules of the unit.
    -- It is empty when the native stage reused its artifacts.
    unitTimesNativeSteps :: !(Map Text Word64)
  }

readUnitTimes :: Text -> Text -> Int -> Int -> Int -> UnitClock -> IO UnitTimes
readUnitTimes package label modules bytes tokens (UnitClock ref) = do
  state <- readIORef ref
  pure
    UnitTimes
      { unitTimesPackage = package,
        unitTimesLabel = label,
        unitTimesModules = modules,
        unitTimesBytes = bytes,
        unitTimesTokens = tokens,
        unitTimesStages = Map.withoutKeys (clockTimes state) (clockReused state),
        unitTimesPasses = if Set.member StageOptimize (clockReused state) then Map.empty else clockPasses state,
        unitTimesNativeSteps = if Set.member StageNative (clockReused state) then Map.empty else clockNativeSteps state
      }

-- | One row of a table: a unit and its time in one stage, or in all
-- stages.
data Row = Row
  { rowUnit :: !UnitTimes,
    rowNs :: !Word64
  }

-- | Tokens for each second.
rowThroughput :: Row -> Double
rowThroughput row = fromIntegral (unitTimesTokens (rowUnit row)) / (fromIntegral (max 1 (rowNs row)) / 1e9)

-- | The report of a build with the given number of capabilities. Each table has the rows of one stage, and the last table
-- has the sum of the stages of each unit that did all of its frontend
-- work. Each table starts at the lowest throughput.
renderStageReport :: Int -> [UnitTimes] -> String
renderStageReport capabilities units =
  unlines $
    [ "# aihc stage report",
      "#",
      "# A unit is a strongly connected group of modules. Tokens is the number of",
      "# lexer tokens of the sources after CPP, without the tokens of the layout rule.",
      "# Bytes is the size of the sources: for each module, its file or its text after",
      "# CPP, whichever is larger.",
      "# Throughput is tokens / time, in thousands of tokens for each second (ktok/s).",
      "# slowdown = median throughput of the stage / throughput of the unit.",
      "# excess_ms = time of the unit - time at the median throughput of the stage.",
      "# A stage that reused its artifacts from an earlier build is not in the report.",
      "# Each table starts at the lowest throughput.",
      "# With one capability, the times are CPU times of the process and of the C",
      "# compilers that it runs. Other processes on the machine do not change them.",
      "# With more capabilities, the times are wall times of the tasks. In a parallel",
      "# build, a task also waits for locks and for the collections of the garbage",
      "# collector. For times with less noise, build with one capability: +RTS -N1 -RTS.",
      "# Capabilities of this build: " <> show capabilities,
      "",
      "# Summary",
      renderColumns
        (True : repeat False)
        (["stage", "units", "time_ms", "tokens", "bytes", "ktok_per_s", "median_ktok_per_s"] : map summaryRow tables)
    ]
      <> concatMap renderTable tables
      <> renderPassTable units
      <> renderNativeStepTable units
  where
    tables =
      [ (stageName stage, rows)
      | stage <- [minBound .. maxBound],
        -- A stage with no time did no work for the unit: for example, the
        -- backend of a unit under @--lto@ only stores its System FC.
        let rows = [Row unit time | unit <- units, Just time <- [Map.lookup stage (unitTimesStages unit)], time > 0],
        not (null rows)
      ]
        <> [ ("total", rows)
           | let rows =
                   [ Row unit (sum (Map.elems (unitTimesStages unit)))
                   | unit <- units,
                     Map.member StageTypeCheck (unitTimesStages unit)
                   ],
             not (null rows)
           ]

summaryRow :: (String, [Row]) -> [String]
summaryRow (name, rows) =
  [ name,
    show (length rows),
    renderMs totalNs,
    show totalTokens,
    show totalBytes,
    renderThousands (fromIntegral totalTokens / (fromIntegral (max 1 totalNs) / 1e9)),
    renderThousands (median (map rowThroughput rows))
  ]
  where
    totalNs = sum (map rowNs rows)
    totalTokens = sum (map (unitTimesTokens . rowUnit) rows)
    totalBytes = sum (map (unitTimesBytes . rowUnit) rows)

renderTable :: (String, [Row]) -> [String]
renderTable (name, rows) =
  [ "",
    "# " <> name,
    renderColumns
      (replicate 7 False <> [True, True])
      ( ["ktok_per_s", "slowdown", "excess_ms", "time_ms", "tokens", "bytes", "modules", "package", "unit"]
          : map renderRow (sortOn rowThroughput rows)
      )
  ]
  where
    middle = median (map rowThroughput rows)
    renderRow row =
      let unit = rowUnit row
          throughput = rowThroughput row
          expectedNs = fromIntegral (unitTimesTokens unit) / max 1e-9 middle * 1e9
       in [ renderThousands throughput,
            showFFloat (Just 1) (middle / max 1e-9 throughput) "x",
            showFFloat (Just 1) ((fromIntegral (rowNs row) - expectedNs) / 1e6) "",
            renderMs (rowNs row),
            show (unitTimesTokens unit),
            show (unitTimesBytes unit),
            show (unitTimesModules unit),
            T.unpack (unitTimesPackage unit),
            T.unpack (unitTimesLabel unit)
          ]

-- | The table of the System FC passes of a per-module build: for each
-- pass, its time summed over all the units, its part of the optimize
-- stage of those units, and the unit where it took the most time. The
-- table starts at the pass with the most time. A build with no pass times
-- has no table.
renderPassTable :: [UnitTimes] -> [String]
renderPassTable units
  | null passes = []
  | otherwise =
      [ "",
        "# FC passes",
        "# The time of each System FC pass, summed over the modules of each unit.",
        "# A pass that runs more than one time has the sum of its runs.",
        "# percent = time of the pass / time of the optimize stage of the units with passes.",
        "# The optimize stage also has the graft and the strip of the interfaces.",
        "# Without --print-timings, the graft is lazy, and the first pass has its time.",
        renderColumns
          ([True] <> replicate 4 False <> [True, True])
          ( ["pass", "units", "time_ms", "percent", "max_ms", "max_package", "max_unit"]
              : map renderPass (sortOn (\(_, rows) -> negate (sum (map snd rows))) (Map.toList passes))
          )
      ]
  where
    timed = [unit | unit <- units, not (Map.null (unitTimesPasses unit))]
    passes = Map.fromListWith (flip (<>)) [(name, [(unit, ns)]) | unit <- timed, (name, ns) <- Map.toList (unitTimesPasses unit)]
    optimizeNs = sum [Map.findWithDefault 0 StageOptimize (unitTimesStages unit) | unit <- timed]
    renderPass (name, rows) =
      let total = sum (map snd rows)
          (slowest, slowestNs) = foldr1 (\a b -> if snd b > snd a then b else a) rows
       in [ T.unpack name,
            show (length rows),
            renderMs total,
            showFFloat (Just 1) (100 * fromIntegral total / fromIntegral (max 1 optimizeNs) :: Double) "",
            renderMs slowestNs,
            T.unpack (unitTimesPackage slowest),
            T.unpack (unitTimesLabel slowest)
          ]

-- | The table of the native steps: for each step, its time summed over all
-- the units, its part of the native stage of those units, and the unit
-- where it took the most time. The rows are in the order of the steps in
-- the native stage. A build with no step times has no table.
renderNativeStepTable :: [UnitTimes] -> [String]
renderNativeStepTable units
  | null steps = []
  | otherwise =
      [ "",
        "# native steps",
        "# The time of each step of the native stage, summed over the modules of each unit.",
        "# lower: GC-GRIN to Lir. select: register allocation and instruction selection.",
        "# encode: the reload filter and the machine code. seal: branch relaxation.",
        "# finish: the layout and the write of the object.",
        "# percent = time of the step / time of the native stage of the units with steps.",
        "# The native stage also has the C wrappers of capi imports and the empty objects.",
        renderColumns
          ([True] <> replicate 4 False <> [True, True])
          ( ["step", "units", "time_ms", "percent", "max_ms", "max_package", "max_unit"]
              : map renderStep (sortOn (stepOrder . fst) (Map.toList steps))
          )
      ]
  where
    timed = [unit | unit <- units, not (Map.null (unitTimesNativeSteps unit))]
    steps = Map.fromListWith (flip (<>)) [(name, [(unit, ns)]) | unit <- timed, (name, ns) <- Map.toList (unitTimesNativeSteps unit)]
    nativeNs = sum [Map.findWithDefault 0 StageNative (unitTimesStages unit) | unit <- timed]
    stepOrder name = (lookup name (zip ["lower", "select", "encode", "seal", "finish"] [0 :: Int ..]), name)
    renderStep (name, rows) =
      let total = sum (map snd rows)
          (slowest, slowestNs) = foldr1 (\a b -> if snd b > snd a then b else a) rows
       in [ T.unpack name,
            show (length rows),
            renderMs total,
            showFFloat (Just 1) (100 * fromIntegral total / fromIntegral (max 1 nativeNs) :: Double) "",
            renderMs slowestNs,
            T.unpack (unitTimesPackage slowest),
            T.unpack (unitTimesLabel slowest)
          ]

median :: [Double] -> Double
median [] = 0
median values =
  let sorted = sort values
      count = length sorted
   in if even count
        then (sorted !! (count `div` 2 - 1) + sorted !! (count `div` 2)) / 2
        else sorted !! (count `div` 2)

renderMs :: Word64 -> String
renderMs nanoseconds = showFFloat (Just 3) (fromIntegral nanoseconds / 1e6 :: Double) ""

-- | A number for each second, in thousands for each second.
renderThousands :: Double -> String
renderThousands perSecond = showFFloat (Just 1) (perSecond / 1000) ""

-- | Align the columns. A column with a 'True' alignment goes to the left,
-- and the others go to the right. The last column is not padded, so a
-- long unit name does not add spaces to the ends of the other lines.
renderColumns :: [Bool] -> [[String]] -> String
renderColumns lefts rows =
  init . unlines $ map renderLine rows
  where
    widths = foldr (zipWith max . map length) (repeat 0) rows
    renderLine cells =
      unwords
        [ pad isLeft isLast width cell
        | (index, isLeft, width, cell) <- zip4 [0 :: Int ..] lefts widths cells,
          let isLast = index == length cells - 1
        ]
    pad isLeft isLast width cell
      | isLeft && isLast = cell
      | isLeft = cell <> replicate (width - length cell) ' '
      | otherwise = replicate (width - length cell) ' ' <> cell
