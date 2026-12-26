-- | The @coverage@ command: reports of the @.tix@ file of a program that
-- @--coverage@ built, with the @.mix@ files of its modules.
--
-- The files have the formats of GHC's @hpc@ package, thus the @hpc@ tool of
-- GHC can also read them. This module reads them itself, so a report needs
-- no tool of GHC. See "Program coverage" in the user guide.
module Aihc.Cli.Coverage
  ( TixModule (..),
    MixFile (..),
    ModuleCoverage (..),
    Summary (..),
    readTixFile,
    parseTix,
    parseMix,
    loadCoverage,
    findMixDirectories,
    summarize,
    renderSummary,
    renderModuleTable,
    renderLcov,
    runCoverage,
  )
where

import Aihc.Cli.Options (CoverageAction (..), CoverageOptions (..))
import Aihc.Fc.Coverage (BoxLabel (..), CondBox (..), CoverageBox (..))
import Control.Monad (filterM, forM, unless, when)
import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf, sort, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Monoid (Sum (..))
import Data.Text qualified as T
import Data.Word (Word32)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Text.ParserCombinators.ReadP qualified as P
import Text.Printf (printf)

-- | The counters of one module in a @.tix@ file.
data TixModule = TixModule
  { tixName :: !String,
    tixHash :: !Word32,
    tixCounts :: ![Integer]
  }
  deriving (Eq, Show)

-- | The boxes of one module in a @.mix@ file.
data MixFile = MixFile
  { -- | The source file of the module, relative to its package.
    mixSource :: !FilePath,
    mixHash :: !Word32,
    mixBoxes :: ![CoverageBox]
  }
  deriving (Eq, Show)

-- | One module with its boxes and their counts.
data ModuleCoverage = ModuleCoverage
  { coverageName :: !String,
    coverageSource :: !FilePath,
    coverageEntries :: ![(CoverageBox, Integer)]
  }
  deriving (Eq, Show)

-- | The counts of a report, as @hpc report@ gives them.
data Summary = Summary
  { expressionsUsed :: !(Sum Int),
    expressionsTotal :: !(Sum Int),
    topLevelUsed :: !(Sum Int),
    topLevelTotal :: !(Sum Int),
    localUsed :: !(Sum Int),
    localTotal :: !(Sum Int),
    alternativesUsed :: !(Sum Int),
    alternativesTotal :: !(Sum Int),
    -- | For each kind of Boolean test: the tests with both results, with
    -- only 'True', with only 'False', and with no evaluation.
    booleans :: !(Map.Map CondBox (Sum Int, Sum Int, Sum Int, Sum Int))
  }
  deriving (Eq, Show)

instance Semigroup Summary where
  left <> right =
    Summary
      { expressionsUsed = expressionsUsed left + expressionsUsed right,
        expressionsTotal = expressionsTotal left + expressionsTotal right,
        topLevelUsed = topLevelUsed left + topLevelUsed right,
        topLevelTotal = topLevelTotal left + topLevelTotal right,
        localUsed = localUsed left + localUsed right,
        localTotal = localTotal left + localTotal right,
        alternativesUsed = alternativesUsed left + alternativesUsed right,
        alternativesTotal = alternativesTotal left + alternativesTotal right,
        booleans = Map.unionWith add4 (booleans left) (booleans right)
      }
    where
      add4 (a, b, c, d) (e, f, g, h) = (a + e, b + f, c + g, d + h)

instance Monoid Summary where
  mempty = Summary 0 0 0 0 0 0 0 0 Map.empty

-- | Run a @coverage@ command.
runCoverage :: CoverageOptions -> IO ()
runCoverage options = do
  tix <- readTixFile (coverageTixFile options)
  directories <-
    if null (coverageMixDirectories options)
      then findMixDirectories "."
      else pure (coverageMixDirectories options)
  modules <- loadCoverage directories (filter (selected . tixName) tix)
  case coverageAction options of
    CoverageReport perModule -> do
      putStr (renderSummary (foldMap summarize modules))
      when perModule (putStr (renderModuleTable modules))
    CoverageLcov output -> do
      root <- makeAbsolute (fromMaybe "." (coverageSourceDirectory options))
      writeFile output (renderLcov root modules)
  where
    selected name = null (coverageModules options) || any (`isPrefixOf` name) (coverageModules options)

-- | The modules of a @.tix@ file.
readTixFile :: FilePath -> IO [TixModule]
readTixFile path = do
  text <- readFile path
  either (\message -> ioError (userError (path <> ": " <> message))) pure (parseTix text)

-- | Join each module of a @.tix@ file with its @.mix@ file from the first
-- directory that has one with the same hash. Two components of a package
-- can have a module of the same name, so the hash selects the build. A
-- module without such a @.mix@ file gets a warning and no report.
loadCoverage :: [FilePath] -> [TixModule] -> IO [ModuleCoverage]
loadCoverage directories modules =
  fmap catMaybes . forM modules $ \tix -> do
    found <- filterM doesFileExist [directory </> tixName tix <> ".mix" | directory <- directories]
    parsed <- forM found $ \path -> do
      result <- parseMix <$> readFile path
      case result of
        Left message -> Nothing <$ hPutStrLn stderr (path <> ": " <> message)
        Right mix -> pure (Just mix)
    case [mix | Just mix <- parsed, mixHash mix == tixHash tix, length (mixBoxes mix) == length (tixCounts tix)] of
      mix : _ -> pure (Just (ModuleCoverage (tixName tix) (mixSource mix) (zip (mixBoxes mix) (tixCounts tix))))
      []
        | null found -> Nothing <$ hPutStrLn stderr ("No .mix file for the module " <> tixName tix)
        | otherwise -> Nothing <$ hPutStrLn stderr ("The .tix file and the .mix files are from different builds of the module " <> tixName tix)

-- | The directories with @.mix@ files below a directory, such as a build
-- root.
findMixDirectories :: FilePath -> IO [FilePath]
findMixDirectories root = go (6 :: Int) root
  where
    go depth directory
      | depth <= 0 = pure []
      | otherwise = do
          entries <- listDirectory directory
          children <- filterM (doesDirectoryExist . (directory </>)) [entry | entry <- sort entries, entry /= ".git"]
          let here = [directory </> child | child <- children, child == "hpc"]
          below <- concat <$> mapM (go (depth - 1) . (directory </>)) [child | child <- children, child /= "hpc"]
          pure (here <> below)

-- | The counts of a module.
summarize :: ModuleCoverage -> Summary
summarize module' =
  mempty
    { expressionsUsed = used [() | (CoverageBox {boxLabel = ExpBox _}, count) <- entries, count > 0],
      expressionsTotal = Sum (length [() | (CoverageBox {boxLabel = ExpBox _}, _) <- entries]),
      topLevelUsed = used [() | (CoverageBox {boxLabel = TopLevelBox _}, count) <- entries, count > 0],
      topLevelTotal = Sum (length [() | (CoverageBox {boxLabel = TopLevelBox _}, _) <- entries]),
      localUsed = used [() | (CoverageBox {boxLabel = LocalBox _}, count) <- entries, count > 0],
      localTotal = Sum (length [() | (CoverageBox {boxLabel = LocalBox _}, _) <- entries]),
      alternativesUsed = used [() | (CoverageBox {boxLabel = ExpBox True}, count) <- entries, count > 0],
      alternativesTotal = Sum (length [() | (CoverageBox {boxLabel = ExpBox True}, _) <- entries]),
      booleans = Map.fromListWith add [(kind, classify result) | ((kind, _), result) <- Map.toList tests]
    }
  where
    entries = coverageEntries module'
    used = Sum . length
    -- The two boxes of a test have the same span and kind.
    tests =
      Map.fromListWith
        (\(a, b) (c, d) -> (a || c, b || d))
        [ ((kind, spanOf box), (result && count > 0, not result && count > 0))
        | (box@CoverageBox {boxLabel = BinBox kind result}, count) <- entries
        ]
    spanOf box = (boxStartLine box, boxStartColumn box, boxEndLine box, boxEndColumn box)
    classify (onTrue, onFalse) =
      case (onTrue, onFalse) of
        (True, True) -> (1, 0, 0, 0)
        (True, False) -> (0, 1, 0, 0)
        (False, True) -> (0, 0, 1, 0)
        (False, False) -> (0, 0, 0, 1)
    add (a, b, c, d) (e, f, g, h) = (a + e, b + f, c + g, d + h)

-- | The text of a summary, in the form of @hpc report@.
renderSummary :: Summary -> String
renderSummary summary =
  unlines
    ( [ line (expressionsUsed summary) (expressionsTotal summary) "expressions used",
        line bothTotal testTotal "boolean coverage"
      ]
        <> [ "     " <> line both (both + onlyTrue + onlyFalse + none) name <> details onlyTrue onlyFalse none
           | (kind, name) <- [(GuardBinBox, "guards"), (CondBinBox, "'if' conditions"), (QualBinBox, "qualifiers")],
             let (both, onlyTrue, onlyFalse, none) = Map.findWithDefault (0, 0, 0, 0) kind (booleans summary)
           ]
        <> [ line (alternativesUsed summary) (alternativesTotal summary) "alternatives used",
             line (localUsed summary) (localTotal summary) "local declarations used",
             line (topLevelUsed summary) (topLevelTotal summary) "top-level declarations used"
           ]
    )
  where
    counts = Map.elems (booleans summary)
    bothTotal = sum [both | (both, _, _, _) <- counts]
    testTotal = sum [a + b + c + d | (a, b, c, d) <- counts]
    line (Sum usedCount) (Sum total) name = printf "%3d%% %s (%d/%d)" (percent usedCount total) (name :: String) usedCount total
    details (Sum onlyTrue) (Sum onlyFalse) (Sum none) =
      concat
        ( [", " <> show onlyTrue <> " always True" | onlyTrue > 0]
            <> [", " <> show onlyFalse <> " always False" | onlyFalse > 0]
            <> [", " <> show none <> " unevaluated" | none > 0]
        )

-- | One line for each module: the parts of its expressions, top-level
-- values, and Boolean tests that the program covered.
renderModuleTable :: [ModuleCoverage] -> String
renderModuleTable modules =
  unlines
    ( ""
        : printf "%-50s %16s %16s %16s" ("module" :: String) ("expressions" :: String) ("top-level" :: String) ("booleans" :: String)
        : [ printf "%-50s %16s %16s %16s" (coverageName module') (cell (expressionsUsed s) (expressionsTotal s)) (cell (topLevelUsed s) (topLevelTotal s)) (cell both total)
          | module' <- sortOn coverageName modules,
            let s = summarize module'
                counts = Map.elems (booleans s)
                both = sum [a | (a, _, _, _) <- counts]
                total = sum [a + b + c + d | (a, b, c, d) <- counts]
          ]
    )
  where
    cell :: Sum Int -> Sum Int -> String
    cell (Sum usedCount) (Sum total) = printf "%3d%% %5d/%-5d" (percent usedCount total) usedCount total

percent :: Int -> Int -> Int
percent usedCount total
  | total == 0 = 100
  | otherwise = (100 * usedCount) `div` total

-- | The modules in the LCOV format, which @genhtml@ and many editors
-- read. Each top-level value is a function. The count of a line is the
-- largest count of the boxes that start on the line. Each Boolean test is a
-- branch with two sides. The source paths are below the root.
renderLcov :: FilePath -> [ModuleCoverage] -> String
renderLcov root modules = concatMap moduleRecord (sortOn coverageName modules)
  where
    moduleRecord module' =
      unlines
        ( ["TN:", "SF:" <> root </> coverageSource module']
            <> concat [["FN:" <> show (boxStartLine box) <> "," <> name, "FNDA:" <> show count <> "," <> name] | (box@CoverageBox {boxLabel = TopLevelBox names}, count) <- entries, let name = T.unpack (T.intercalate "." names)]
            <> [ "FNF:" <> show (length functions),
                 "FNH:" <> show (length [() | (_, count) <- functions, count > 0])
               ]
            <> [ "BRDA:" <> show line <> "," <> show block <> "," <> (if result then "0" else "1") <> "," <> show count
               | (block, ((line, _, _, _), sides)) <- zip [0 :: Int ..] (Map.toList branches),
                 (result, count) <- sides
               ]
            <> [ "BRF:" <> show (2 * Map.size branches),
                 "BRH:" <> show (length [() | sides <- Map.elems branches, (_, count) <- sides, count > 0])
               ]
            <> ["DA:" <> show line <> "," <> show count | (line, count) <- Map.toList lines']
            <> [ "LF:" <> show (Map.size lines'),
                 "LH:" <> show (Map.size (Map.filter (> 0) lines')),
                 "end_of_record"
               ]
        )
      where
        entries = coverageEntries module'
        functions = [(box, count) | (box@CoverageBox {boxLabel = TopLevelBox _}, count) <- entries]
        -- Each box gives a count to the line where it starts. A line has
        -- the largest count of its boxes, as genhtml requires: a line with
        -- an evaluated branch or function is an evaluated line.
        lines' = Map.fromListWith max [(boxStartLine box, count) | (box, count) <- entries]
        branches =
          Map.fromListWith
            (flip (<>))
            [ ((boxStartLine box, boxStartColumn box, boxEndLine box, boxEndColumn box), [(result, count)])
            | (box@CoverageBox {boxLabel = BinBox _ result}, count) <- entries
            ]

-- | The modules of the text of a @.tix@ file.
parseTix :: String -> Either String [TixModule]
parseTix = runParser tixParser
  where
    tixParser = do
      keyword "Tix"
      list tixModule
    tixModule = do
      keyword "TixModule"
      name <- stringLiteral
      hash <- number
      count <- number
      counts <- list number
      unless (length counts == fromInteger count) P.pfail
      pure (TixModule name (fromInteger hash) counts)

-- | The text of a @.mix@ file.
parseMix :: String -> Either String MixFile
parseMix = runParser mixParser
  where
    mixParser = do
      keyword "Mix"
      source <- stringLiteral
      -- The time of the source file: a date, a time and a zone.
      _ <- P.manyTill (P.satisfy (const True)) (P.string "UTC")
      hash <- number
      _ <- number
      boxes <- list entry
      pure (MixFile source (fromInteger hash) boxes)
    entry = do
      token "("
      startLine <- number
      token ":"
      startColumn <- number
      token "-"
      endLine <- number
      token ":"
      endColumn <- number
      token ","
      label <- boxLabelParser
      token ")"
      pure (CoverageBox (fromInteger startLine) (fromInteger startColumn) (fromInteger endLine) (fromInteger endColumn) label)
    boxLabelParser =
      P.choice
        [ keyword "ExpBox" >> ExpBox <$> bool,
          keyword "TopLevelBox" >> TopLevelBox . map T.pack <$> list stringLiteral,
          keyword "LocalBox" >> LocalBox . map T.pack <$> list stringLiteral,
          keyword "BinBox" >> (BinBox <$> condBox <*> bool)
        ]
    condBox = P.choice [GuardBinBox <$ keyword "GuardBinBox", CondBinBox <$ keyword "CondBinBox", QualBinBox <$ keyword "QualBinBox"]
    bool = P.choice [True <$ keyword "True", False <$ keyword "False"]

runParser :: P.ReadP a -> String -> Either String a
runParser parser text =
  case [result | (result, rest) <- P.readP_to_S (parser <* P.skipSpaces <* P.eof) text, all isSpace rest] of
    result : _ -> Right result
    [] -> Left "the file does not have the format of the hpc package"

token :: String -> P.ReadP ()
token text = P.skipSpaces >> () <$ P.string text

keyword :: String -> P.ReadP ()
keyword = token

number :: P.ReadP Integer
number = P.skipSpaces >> read <$> P.munch1 isDigit

stringLiteral :: P.ReadP String
stringLiteral = P.skipSpaces >> P.readS_to_P reads

list :: P.ReadP a -> P.ReadP [a]
list element = do
  token "["
  elements <- P.sepBy element (token ",")
  token "]"
  pure elements
