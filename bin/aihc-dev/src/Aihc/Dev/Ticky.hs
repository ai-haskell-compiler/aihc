-- | Compare two ticky reports (@*.ticky.json@), the files that a program
-- built with @aihc build --ticky@ writes when it stops.
--
-- The compiler gives numbers to generated functions in the order that it
-- makes them. A small change of the optimizer can change these numbers.
-- Thus the diff joins the functions of the two reports in two levels:
--
-- 1. The exact name.
-- 2. The 'stableKey' of the name: the name without the creation numbers.
--
-- Level 2 groups the names of the two reports by their key. When the
-- names of a group are the same in the two reports, each name is one row
-- of level 1. Otherwise, one row gives the sum of the group, because the
-- numbers do not tell which function of one report is which function of
-- the other. A group with names in only one report is unmatched.
module Aihc.Dev.Ticky
  ( TickyReport (..),
    TickyFunction (..),
    parseTickyReport,
    readTickyReport,
    stableKey,
    DiffOptions (..),
    defaultDiffOptions,
    Side (..),
    Match (..),
    DiffRow (..),
    TickyDiff (..),
    tickyDiff,
    rowChange,
    renderDiffText,
    renderDiffMarkdown,
  )
where

import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlpha, isDigit)
import Data.Foldable (toList)
import Data.List (sortBy, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Printf (printf)

-- | One ticky report.
data TickyReport = TickyReport
  { reportRows :: !Int,
    reportFunctions :: [TickyFunction]
  }
  deriving (Eq, Show)

-- | One function of a report. Each field of the JSON object with an
-- integer value is a counter, for example @entries@. Thus a counter that
-- the runtime adds later is available without a change of this module.
data TickyFunction = TickyFunction
  { functionName :: !Text,
    functionCounters :: !(Map Text Integer)
  }
  deriving (Eq, Show)

readTickyReport :: FilePath -> IO (Either String TickyReport)
readTickyReport path = do
  bytes <- BL.readFile path
  pure (either (Left . ((path <> ": ") <>)) Right (parseTickyReport bytes))

parseTickyReport :: BL.ByteString -> Either String TickyReport
parseTickyReport bytes = do
  value <- Aeson.eitherDecode bytes
  object <- case value of
    Object object -> Right object
    _ -> Left "the report is not a JSON object"
  version <- case KeyMap.lookup "version" object >>= integer of
    Just version -> Right version
    Nothing -> Left "the report has no version"
  if version /= 1
    then Left ("the report has version " <> show version <> ", and this tool reads version 1")
    else Right ()
  let rows = maybe 0 fromInteger (KeyMap.lookup "rows" object >>= integer)
  functions <- case KeyMap.lookup "functions" object of
    Just (Array items) -> traverse function (toList items)
    _ -> Left "the report has no functions array"
  Right (TickyReport rows functions)
  where
    function (Object fields) = case KeyMap.lookup "name" fields of
      Just (String name) ->
        Right
          ( TickyFunction
              name
              (Map.fromList [(Key.toText key, amount) | (key, field) <- KeyMap.toList fields, Just amount <- [integer field]])
          )
      _ -> Left "a function has no name"
    function _ = Left "a function is not a JSON object"
    integer field = case Aeson.fromJSON field of
      Aeson.Success (amount :: Integer) -> Just amount
      Aeson.Error _ -> Nothing

-- | The name without the numbers that the compiler gives in the order that
-- it makes functions. The package and the module stay the same. In the
-- function part, these numbers go:
--
-- * @_N@: the number that 'Aihc.Grin.Syntax.claimFunctionName' adds to a
--   name that is in use, for example @$f_closure_73@ and @$f_cont_2@. The
--   index of a specialised copy (@$sf_0@) and of a one-shot copy (@$of_1@)
--   has the same form.
-- * @$N@: the number of a floated value (@f$float$8@), of a lifted
--   constant (@f$3@ and @f$constant$3@), and of a dictionary (@d$2@). The
--   @$@ stays.
-- * @_unboxedN@: the number of an unboxed copy of a GRIN function.
-- * The unique at the end of the base name of a super-specialised copy
--   (@$ssgo1234@ and @$ss$fShowTuple2ab$cshowList29017@).
--
-- A number goes only when it ends at the end of the name, at @_@, or at
-- @$@. Thus the origin digest @$x\<hex\>@ of a value of another module stays,
-- and so do the representation codes such as @i32@.
stableKey :: Text -> Text
stableKey name = case T.splitOn ":" name of
  package : moduleName : rest@(_ : _) -> T.intercalate ":" [package, moduleName, T.pack (removeNumbers (T.unpack (T.intercalate ":" rest)))]
  _ -> T.pack (removeNumbers (T.unpack name))

-- | The state is whether the text is in the base name of a
-- super-specialised copy, and the previous character. The base name can
-- hold a @$@, as the method name @$fShowTuple2ab$cshowList@ does. Thus the
-- state stays until the unique goes.
removeNumbers :: String -> String
removeNumbers = go False ' '
  where
    go _ _ [] = []
    go super previous input@(character : rest)
      | Just after <- stripPrefix "$ss" input = case after of
          -- The copy of a function whose name has a @$@ prefix, such as a
          -- worker: @$ss$wgo1234@.
          '$' : more -> "$ss$" <> go True '$' more
          _ -> "$ss" <> go True 's' after
      | character == '_' || character == '$',
        (_ : _, after) <- span isDigit rest,
        boundary after =
          [character | character == '$'] <> go (super && character == '_') character after
      | Just after <- stripPrefix "_unboxed" input,
        (_ : _, after') <- span isDigit after,
        boundary after' =
          "_unboxed" <> go super 'd' after'
      | super,
        isDigit character,
        isAlpha previous || previous == '\'',
        (_, after) <- span isDigit input,
        boundary after =
          go False previous after
      | otherwise = character : go super character rest
    boundary [] = True
    boundary (next : _) = next == '_' || next == '$'

data DiffOptions = DiffOptions
  { -- | The counter to compare, for example @entries@.
    diffCounter :: !Text,
    -- | Keep only the functions whose name starts with one of these
    -- texts. No text keeps each function.
    diffPrefixes :: [Text]
  }
  deriving (Eq, Show)

defaultDiffOptions :: DiffOptions
defaultDiffOptions = DiffOptions {diffCounter = "entries", diffPrefixes = []}

-- | The functions of one side of a row: the number of names and the sum of
-- the counter.
data Side = Side
  { sideNames :: !Int,
    sideValue :: !Integer
  }
  deriving (Eq, Show)

data Match
  = -- | The same name in the two reports.
    MatchExact
  | -- | The same key, but not the same names.
    MatchKey
  | -- | Only one report has the key.
    MatchNone
  | -- | A line of the output that adds up other rows, such as the total.
    MatchSum
  deriving (Eq, Show)

data DiffRow = DiffRow
  { rowKey :: !Text,
    rowMatch :: !Match,
    rowBefore :: !Side,
    rowAfter :: !Side
  }
  deriving (Eq, Show)

data TickyDiff = TickyDiff
  { diffCounterName :: !Text,
    -- | The matched rows, the largest absolute change first.
    diffMatched :: [DiffRow],
    -- | The functions of only the first report, the largest value first.
    diffOnlyBefore :: [DiffRow],
    -- | The functions of only the second report, the largest value first.
    diffOnlyAfter :: [DiffRow],
    diffTotalBefore :: !Side,
    diffTotalAfter :: !Side
  }
  deriving (Eq, Show)

rowChange :: DiffRow -> Integer
rowChange row = sideValue (rowAfter row) - sideValue (rowBefore row)

-- | Join the functions of two reports. A function without the counter
-- has the value 0.
tickyDiff :: DiffOptions -> TickyReport -> TickyReport -> TickyDiff
tickyDiff options before after =
  TickyDiff
    { diffCounterName = diffCounter options,
      diffMatched = sortBy (comparing (\row -> (Down (abs (rowChange row)), rowKey row))) matched,
      diffOnlyBefore = sortBy (comparing (\row -> (Down (sideValue (rowBefore row)), rowKey row))) onlyBefore,
      diffOnlyAfter = sortBy (comparing (\row -> (Down (sideValue (rowAfter row)), rowKey row))) onlyAfter,
      diffTotalBefore = total beforeValues,
      diffTotalAfter = total afterValues
    }
  where
    beforeValues = values before
    afterValues = values after
    values report =
      Map.fromListWith
        (+)
        [ (functionName function, Map.findWithDefault 0 (diffCounter options) (functionCounters function))
        | function <- reportFunctions report,
          selected (functionName function)
        ]
    selected name = null (diffPrefixes options) || any (`T.isPrefixOf` name) (diffPrefixes options)
    total names = Side (Map.size names) (sum names)
    groups names = Map.fromListWith Map.union [(stableKey name, Map.singleton name value) | (name, value) <- Map.toList names]
    beforeGroups = groups beforeValues
    afterGroups = groups afterValues
    matched = concat (Map.elems (Map.intersectionWithKey joinGroup beforeGroups afterGroups))
    onlyBefore = [DiffRow name MatchNone (Side 1 value) (Side 0 0) | old <- Map.elems (beforeGroups `Map.difference` afterGroups), (name, value) <- Map.toList old]
    onlyAfter = [DiffRow name MatchNone (Side 0 0) (Side 1 value) | new <- Map.elems (afterGroups `Map.difference` beforeGroups), (name, value) <- Map.toList new]
    joinGroup key old new
      | Map.keysSet old == Map.keysSet new =
          [DiffRow name MatchExact (Side 1 value) (Side 1 (Map.findWithDefault 0 name new)) | (name, value) <- Map.toList old]
      | otherwise = [DiffRow key MatchKey (total old) (total new)]

-- | The diff as aligned text columns. With @Just n@, only the first @n@
-- matched rows show. With @True@, each unmatched function shows on its own
-- line; otherwise one line gives the sum of each side.
renderDiffText :: Maybe Int -> Bool -> TickyDiff -> Text
renderDiffText limit listUnmatched diff =
  T.unlines
    ( summaryLines diff
        <> [""]
        <> map line ((header, "function") : map rowCellList shown)
        <> moreLines limit diff
        <> map (line . rowCellList) (unmatchedRows <> [totalRow])
    )
  where
    shown = limited limit (diffMatched diff)
    unmatchedRows = unmatched listUnmatched diff
    totalRow = DiffRow "total" MatchSum (diffTotalBefore diff) (diffTotalAfter diff)
    header = ["before", "after", "change", "%", "share"]
    rowCellList row =
      let (beforeText, afterText, changeText, percentText, shareText) = rowCells diff row
       in ([beforeText, afterText, changeText, percentText, shareText], rowLabel row)
    -- Each number column is as wide as its widest cell, with two spaces
    -- in front. Thus a large count does not touch the next column.
    widths =
      foldr
        (zipWith max . map T.length . fst . rowCellList)
        (map T.length header)
        (shown <> unmatchedRows <> [totalRow])
    line (cells, label) = T.concat (zipWith (\width cell -> T.justifyRight (width + 2) ' ' cell) widths cells) <> "  " <> label

-- | The diff as a Markdown table, to paste into a pull request.
renderDiffMarkdown :: Maybe Int -> Bool -> TickyDiff -> Text
renderDiffMarkdown limit listUnmatched diff =
  T.unlines
    ( map (<> "  ") (summaryLines diff)
        <> [""]
        <> ["| Function | Before | After | Change | % | Share |", "| --- | ---: | ---: | ---: | ---: | ---: |"]
        <> map rowLine (limited limit (diffMatched diff))
        <> map (\text -> "| " <> text <> " | | | | | |") (moreLines limit diff)
        <> map rowLine (unmatched listUnmatched diff)
        <> [rowLine (DiffRow "total" MatchSum (diffTotalBefore diff) (diffTotalAfter diff))]
    )
  where
    rowLine row =
      let (beforeText, afterText, changeText, percentText, shareText) = rowCells diff row
          label = case rowMatch row of
            MatchSum
              | rowKey row == "total" -> "**total**"
              | otherwise -> rowKey row
            _ -> code (rowKey row) <> T.drop (T.length (rowKey row)) (rowLabel row)
       in "| " <> T.intercalate " | " [label, beforeText, afterText, changeText, percentText, shareText] <> " |"
    code text = "`" <> T.replace "|" "\\|" text <> "`"

limited :: Maybe Int -> [a] -> [a]
limited = maybe id take

unmatched :: Bool -> TickyDiff -> [DiffRow]
unmatched True diff = diffOnlyBefore diff <> diffOnlyAfter diff
unmatched False diff =
  [ DiffRow ("only in the first report: " <> count (length rows) "function") MatchSum (Side (length rows) (sum (map (sideValue . rowBefore) rows))) (Side 0 0)
  | let rows = diffOnlyBefore diff,
    not (null rows)
  ]
    <> [ DiffRow ("only in the second report: " <> count (length rows) "function") MatchSum (Side 0 0) (Side (length rows) (sum (map (sideValue . rowAfter) rows)))
       | let rows = diffOnlyAfter diff,
         not (null rows)
       ]

summaryLines :: TickyDiff -> [Text]
summaryLines diff =
  [ "Counter: " <> diffCounterName diff,
    "Functions: " <> showInt (sideNames (diffTotalBefore diff)) <> " in the first report, " <> showInt (sideNames (diffTotalAfter diff)) <> " in the second report",
    "Joined: "
      <> count (length [() | row <- diffMatched diff, rowMatch row == MatchExact]) "name"
      <> " by the exact name, "
      <> count (length keyed) "key"
      <> " without creation numbers ("
      <> showInt (sum (map (sideNames . rowBefore) keyed))
      <> " -> "
      <> showInt (sum (map (sideNames . rowAfter) keyed))
      <> " names), "
      <> showInt (length (diffOnlyBefore diff) + length (diffOnlyAfter diff))
      <> " unmatched"
  ]
  where
    keyed = [row | row <- diffMatched diff, rowMatch row == MatchKey]

-- | The line about the matched rows that do not show.
moreLines :: Maybe Int -> TickyDiff -> [Text]
moreLines limit diff = case maybe [] (`drop` diffMatched diff) limit of
  [] -> []
  hidden ->
    let (changed, same) = (length (filter ((/= 0) . rowChange) hidden), length (filter ((== 0) . rowChange) hidden))
     in ["(" <> count changed "more row" <> " with a change of " <> signed (sum (map rowChange hidden)) <> ", " <> count same "row" <> " with no change)"]

rowLabel :: DiffRow -> Text
rowLabel row = case rowMatch row of
  MatchKey -> rowKey row <> " [" <> showInt (sideNames (rowBefore row)) <> " -> " <> showInt (sideNames (rowAfter row)) <> " names]"
  _ -> rowKey row

rowCells :: TickyDiff -> DiffRow -> (Text, Text, Text, Text, Text)
rowCells diff row =
  ( side (rowBefore row),
    side (rowAfter row),
    signed change,
    if sideValue (rowBefore row) == 0
      then (if change == 0 then "" else "new")
      else if change == 0 then "0.0%" else T.pack (printf "%+.1f%%" (100 * fromInteger change / fromInteger (sideValue (rowBefore row)) :: Double)),
    if totalChange == 0 || change == 0
      then ""
      else T.pack (printf "%.1f%%" (100 * fromInteger change / fromInteger totalChange :: Double))
  )
  where
    change = rowChange row
    totalChange = sideValue (diffTotalAfter diff) - sideValue (diffTotalBefore diff)
    side value
      | sideNames value == 0 = "-"
      | otherwise = grouped (sideValue value)

count :: Int -> Text -> Text
count 1 noun = "1 " <> noun
count n noun = showInt n <> " " <> noun <> "s"

showInt :: Int -> Text
showInt = grouped . toInteger

signed :: Integer -> Text
signed value
  | value > 0 = "+" <> grouped value
  | otherwise = grouped value

-- | A number with a comma between each group of three digits.
grouped :: Integer -> Text
grouped value
  | value < 0 = "-" <> grouped (negate value)
  | otherwise = T.intercalate "," (reverse (map T.reverse (T.chunksOf 3 (T.reverse (T.pack (show value))))))
