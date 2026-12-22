{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Hackage.Unlit
-- Description : Remove the markup of literate Haskell sources
--
-- A literate source is a document that contains a program. This module keeps
-- the program and makes each other line empty, so the line numbers do not
-- change. There are three styles:
--
-- * Bird tracks: each line of the program starts with @>@.
-- * LaTeX: the program is between @\\begin{code}@ and @\\end{code}@ lines.
-- * Markdown: the program is in the fenced code blocks of the class
--   @haskell@.
--
-- The Haskell report defines the first two styles, and one file can use the
-- two together. For these styles, the module obeys the rules of the @unlit@
-- program of GHC.
--
-- GHC reads the Markdown style only with @-pgmL markdown-unlit@. Here, a
-- file has the Markdown style when it has no program in the first two
-- styles. GHC rejects such a file, so this rule changes no file that GHC
-- accepts. The rules for the code blocks are the default rules of
-- @markdown-unlit@, but the blocks always stay in their order. A file that
-- uses the @top@ class must thus name @markdown-unlit@ with @-pgmL@.
module Aihc.Hackage.Unlit
  ( LayoutChecks (..),
    layoutChecksOption,
    LiterateProblem (..),
    isLiterateFile,
    unlit,
  )
where

import Data.Char (isSpace)
import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (takeExtension)

-- | Whether 'unlit' reports a layout that is possibly an error, for example
-- a line without its @>@.
data LayoutChecks
  = CheckLayout
  | IgnoreLayout
  deriving (Eq, Show)

-- | The checks that the @ghc-options@ of a component ask for. GHC gives the
-- values of @-optL@ to its @unlit@ program. There, @-q@ stops the checks
-- and @-n@ starts them. The last of the two options decides.
layoutChecksOption :: [String] -> LayoutChecks
layoutChecksOption = go CheckLayout
  where
    go checks options =
      case options of
        [] -> checks
        "-optL" : value : rest -> go (choose checks value) rest
        option : rest -> go (maybe checks (choose checks) (stripPrefix "-optL" option)) rest
    choose checks value =
      case value of
        "-q" -> IgnoreLayout
        "-n" -> CheckLayout
        _ -> checks

-- | An error in the markup of a literate source.
data LiterateProblem = LiterateProblem
  { literateProblemLine :: !Int,
    literateProblemMessage :: !Text
  }
  deriving (Eq, Show)

-- | Whether the suffix of a file shows that it is a literate source.
isLiterateFile :: FilePath -> Bool
isLiterateFile path = takeExtension path `elem` [".lhs", ".lhs-boot"]

-- | The program of a literate source, and the errors in the markup.
unlit :: LayoutChecks -> Text -> (Text, [LiterateProblem])
unlit checks source
  | any lineIsCode reportLines = result reportLines
  | any lineIsCode markdownLines = result markdownLines
  | otherwise = (program, problems <> [LiterateProblem 1 noProgram | checks == CheckLayout])
  where
    sourceLines = T.lines source
    reportLines = unlitReport checks (zip [1 ..] sourceLines)
    markdownLines = unlitMarkdown sourceLines
    (program, problems) = result reportLines
    result scanned = (T.unlines (map lineText scanned), concatMap lineProblems scanned)
    noProgram = "this literate file has no program: use '>' lines, \\begin{code} blocks, or ```haskell blocks"

-- | One line of the output.
data ScannedLine = ScannedLine
  { lineText :: !Text,
    -- | Whether the markup gives this line as a part of the program. The
    -- start line of a LaTeX block counts too, as in GHC.
    lineIsCode :: !Bool,
    lineProblems :: [LiterateProblem]
  }

codeLine :: Text -> ScannedLine
codeLine text = ScannedLine text True []

emptyLine :: ScannedLine
emptyLine = ScannedLine "" False []

-- | The kind of a line that is not in a LaTeX block.
data LineKind
  = BlankLine
  | CommentLine
  | -- | A line with a bird track.
    ProgramLine
  | -- | A line that starts with @#@. CPP reads it after this step.
    CppLine
  | -- | A line that starts with @#!@, which names the interpreter of a
    -- script.
    InterpreterLine
  | BeginLine
  | EndLine
  deriving (Eq)

lineKind :: Text -> LineKind
lineKind line
  | "#!" `T.isPrefixOf` line = InterpreterLine
  | "#" `T.isPrefixOf` line = CppLine
  | ">" `T.isPrefixOf` line = ProgramLine
  | T.null content = BlankLine
  | "\\begin{code}" `T.isPrefixOf` content = BeginLine
  | isEndLine content = EndLine
  | otherwise = CommentLine
  where
    content = T.stripStart line

isEndLine :: Text -> Bool
isEndLine = T.isPrefixOf "\\end{code}"

-- | Read the bird tracks and the LaTeX blocks. The @>@ of a bird track
-- becomes a space. If it did not, the code after a space would move and the
-- code after a tab would not, and the layout rule would see other columns.
unlitReport :: LayoutChecks -> [(Int, Text)] -> [ScannedLine]
unlitReport checks = outside BlankLine
  where
    outside _ [] = []
    outside previous ((number, line) : rest) =
      case kind of
        ProgramLine ->
          (codeLine (T.cons ' ' (T.drop 1 line))) {lineProblems = concat [touches number | previous == CommentLine]}
            : continue
        CommentLine -> emptyLine {lineProblems = concat [touches (number - 1) | previous == ProgramLine]} : continue
        CppLine -> emptyLine {lineText = line} : continue
        EndLine -> emptyLine {lineProblems = layoutProblem number "\\end{code} without \\begin{code}"} : continue
        BeginLine -> latexBlock number rest
        BlankLine -> emptyLine : continue
        InterpreterLine -> emptyLine : continue
      where
        kind = lineKind line
        continue = outside kind rest
        touches at = layoutProblem at "a program line touches a comment line: put a blank line between them, or add the missing '>'"
        layoutProblem at message = [LiterateProblem at message | checks == CheckLayout]

    -- The end line of a block has no indentation, but the start line can
    -- have it. GHC reports a block without an end also without the checks.
    latexBlock number rest =
      case break (isEndLine . snd) rest of
        (block, []) -> begin [LiterateProblem number "\\begin{code} without \\end{code}"] : map (codeLine . snd) block
        (block, _ : after) -> begin [] : map (codeLine . snd) block <> (emptyLine : outside EndLine after)
    begin = ScannedLine "" True

-- | Read the fenced code blocks of a Markdown document.
unlitMarkdown :: [Text] -> [ScannedLine]
unlitMarkdown = go
  where
    go [] = []
    go (line : rest) =
      case openingFence line of
        Nothing -> emptyLine : go rest
        Just fence ->
          let (block, after) = break (closesFence fence) rest
              blockLine
                | fenceIsProgram fence = codeLine . dropIndentation (fenceIndentation fence)
                | otherwise = const emptyLine
           in emptyLine : map blockLine block <> map (const emptyLine) (take 1 after) <> go (drop 1 after)

-- | The first line of a fenced code block.
data Fence = Fence
  { fenceIndentation :: !Int,
    fenceCharacter :: !Char,
    fenceLength :: !Int,
    fenceIsProgram :: !Bool
  }

openingFence :: Text -> Maybe Fence
openingFence line =
  case T.uncons content of
    Just (character, _)
      | character `elem` ['`', '~'],
        let (marker, info) = T.span (== character) content,
        T.length marker >= 3,
        -- A line such as @```x```@ is code in a paragraph.
        character /= '`' || not (T.any (== '`') info) ->
          Just
            Fence
              { fenceIndentation = T.length indentation,
                fenceCharacter = character,
                fenceLength = T.length marker,
                fenceIsProgram = isProgram (fenceClasses info)
              }
    _ -> Nothing
  where
    (indentation, content) = T.span isSpace line
    isProgram classes = "haskell" `elem` classes && "ignore" `notElem` classes

-- | The classes in the text after a fence: @haskell ignore@ or
-- @{.haskell .ignore}@.
fenceClasses :: Text -> [Text]
fenceClasses info = T.words (T.replace "." " " list)
  where
    content = T.stripStart info
    list = maybe content (T.takeWhile (/= '}')) (T.stripPrefix "{" content)

closesFence :: Fence -> Text -> Bool
closesFence fence line =
  T.length content >= fenceLength fence && T.all (== fenceCharacter fence) content
  where
    content = T.strip line

-- | Remove the indentation of the fence from a line of its block. A line can
-- have less indentation.
dropIndentation :: Int -> Text -> Text
dropIndentation count line =
  T.drop (T.length (T.takeWhile isSpace (T.take count line))) line
