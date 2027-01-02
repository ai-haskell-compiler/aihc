-- | The results of a run of @aihc-dev stackage@, as text.
module Aihc.Dev.Stackage.Report
  ( Coverage (..),
    summarizeEvents,
    renderReport,
    corpusLines,
    decimals,
    count,
  )
where

import Aihc.Dev.Stackage.Corpus
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Numeric (showFFloat)

-- | The size of the corpus.
corpusLines :: [CorpusPackage] -> [Text]
corpusLines corpus =
  [ "Corpus: " <> count (length corpus) <> " packages, " <> count (length modules) <> " modules, " <> megabytes (sum (map corpusModuleBytes modules)) <> " MB, " <> count (sum (map corpusModuleTokens modules)) <> " tokens",
    "  modules with splices: " <> count (length (filter corpusModuleSplices modules)) <> " in " <> count (length (filter (any corpusModuleSplices . corpusModules) corpus)) <> " packages",
    "  not in the corpus: " <> count (length [() | package <- corpus, CorpusProblem (Just _) _ <- corpusProblems package]) <> " modules, " <> count (length [() | package <- corpus, CorpusProblem Nothing _ <- corpusProblems package]) <> " packages"
  ]
  where
    modules = concatMap corpusModules corpus

-- | What a run did.
data Coverage = Coverage
  { coveragePackages :: !Int,
    coverageModules :: !Int,
    coverageBytes :: !Int,
    coverageTokens :: !Int,
    -- | The cost of the module groups that passed, and of the packages.
    coverageCost :: !UnitCost,
    coverageFailed :: !Int,
    -- | The cost of the module groups that failed.
    coverageFailedCost :: !UnitCost,
    -- | The number of the modules for each reason to leave them out.
    coverageSkipped :: !(Map Text Int),
    coverageUnits :: ![(Text, Text, UnitCost)]
  }
  deriving (Eq, Show)

-- | Add the events of a run. The process can start a package again. Then
-- only the events after the last start of the package count.
summarizeEvents :: [Event] -> Coverage
summarizeEvents events = foldl' add (Coverage 0 0 0 0 mempty 0 mempty Map.empty []) (concatMap reverse (Map.elems byPackage))
  where
    byPackage = foldl' collect Map.empty events
    collect found event =
      case event of
        PackageStarted package -> Map.insert package [] found
        UnitStarted {} -> found
        UnitFinished package _ _ _ _ _ -> keep package
        UnitFailed package _ _ _ -> keep package
        UnitSkipped package _ _ -> keep package
        PackagePrepared package _ -> keep package
        PackageFinished package _ -> keep package
        RunFinished -> found
      where
        keep package = Map.insertWith (<>) package [event] found
    add coverage event =
      case event of
        UnitFinished package unit modules bytes tokens cost ->
          coverage
            { coverageModules = coverageModules coverage + modules,
              coverageBytes = coverageBytes coverage + bytes,
              coverageTokens = coverageTokens coverage + tokens,
              coverageCost = coverageCost coverage <> cost,
              coverageUnits = (package, unit, cost) : coverageUnits coverage
            }
        UnitFailed _ _ modules cost -> coverage {coverageFailed = coverageFailed coverage + modules, coverageFailedCost = coverageFailedCost coverage <> cost}
        UnitSkipped _ modules reason -> coverage {coverageSkipped = Map.insertWith (+) reason modules (coverageSkipped coverage)}
        PackagePrepared _ cost -> coverage {coverageCost = coverageCost coverage <> cost}
        PackageFinished _ cost -> coverage {coveragePackages = coveragePackages coverage + 1, coverageCost = coverageCost coverage <> cost}
        PackageStarted _ -> coverage
        UnitStarted {} -> coverage
        RunFinished -> coverage

renderReport :: Phase -> [CorpusPackage] -> Coverage -> Double -> Int -> [Text]
renderReport phase corpus coverage elapsed slowest =
  [ "",
    "Packages: " <> count (coveragePackages coverage) <> " of " <> count (length corpus),
    "Modules:  " <> count (coverageModules coverage) <> " of " <> count total <> " passed, " <> count (coverageFailed coverage) <> " failed, " <> count (sum (coverageSkipped coverage)) <> " left out, " <> count (max 0 (total - coverageModules coverage - coverageFailed coverage - sum (coverageSkipped coverage))) <> " not reached"
  ]
    <> ["  left out, " <> reason <> ": " <> count number | (reason, number) <- Map.toList (coverageSkipped coverage)]
    <> [ "Size:     " <> megabytes (coverageBytes coverage) <> " MB, " <> count (coverageTokens coverage) <> " tokens",
         "Time:     " <> decimals 1 elapsed <> " s elapsed, " <> decimals 1 (seconds (totalCost (coverageFailedCost coverage))) <> " s CPU in modules that failed",
         "",
         row "phase" ["CPU s", "MB/s", "toks/s"]
       ]
    -- A row that starts with spaces is a part of the row of its phase.
    <> map phaseRow (concat [rows | (first, rows) <- phaseRows, phase >= first])
    <> [phaseRow ("all", totalCost) | phase > PhaseParse]
    <> concat
      [ "" : "The slowest module groups:" : [decimals 2 (seconds (totalCost cost)) <> " s  " <> package <> " " <> unit | (package, unit, cost) <- take slowest (sortOn (\(_, _, cost) -> Down (totalCost cost)) (coverageUnits coverage))]
      | slowest > 0
      ]
  where
    total = sum [length (corpusModules package) + length [() | CorpusProblem (Just _) _ <- corpusProblems package] | package <- corpus]
    seconds :: Word64 -> Double
    seconds time = fromIntegral time / 1e9
    totalCost cost = sum (map ($ cost) [costParse, costResolve, costTypecheck, costDesugar, costOptimize, costCodegen])
    phaseRows =
      [ (PhaseParse, [("parse", costParse)]),
        ( PhaseResolve,
          [ ("  read source", costParseRead),
            ("  parse imports", costParseImports),
            ("resolve", costResolve),
            ("  prepare package", costResolvePackage),
            ("  read interfaces", costResolveRead),
            ("  write interfaces", costResolveWrite)
          ]
        ),
        ( PhaseTypecheck,
          [ ("typecheck", costTypecheck),
            ("  read interfaces", costTypecheckRead),
            ("  write interfaces", costTypecheckWrite)
          ]
        ),
        (PhaseDesugar, [("desugar", costDesugar)]),
        ( PhaseOptimize,
          [ ("optimize", costOptimize),
            ("  read interfaces", costOptimizeRead)
          ]
        ),
        ( PhaseCodegen,
          [ ("codegen", costCodegen),
            ("  GRIN", costCodegenGrin),
            ("  native code", costCodegenNative)
          ]
        )
      ]
    row label columns = T.justifyLeft 18 ' ' label <> T.concat (map (T.justifyRight 14 ' ') columns)
    phaseRow (label, select) =
      let time = seconds (select (coverageCost coverage))
          rate amount = if time > 0 then amount / time else 0
       in row label [decimals 2 time, decimals 3 (rate (fromIntegral (coverageBytes coverage) / 1e6)), count (round (rate (fromIntegral (coverageTokens coverage))))]

decimals :: Int -> Double -> Text
decimals places number = T.pack (showFFloat (Just places) number "")

-- | A size in MB. One MB is 1,000,000 bytes.
megabytes :: Int -> Text
megabytes bytes = decimals 2 (fromIntegral bytes / 1e6)

-- | A number with a comma between each group of three digits.
count :: Int -> Text
count number
  | number < 0 = "-" <> count (negate number)
  | otherwise = T.intercalate "," (reverse (map T.reverse (T.chunksOf 3 (T.reverse (T.pack (show number))))))
