{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Doc.Comment
-- Description : Documentation comments and their attachment points
--
-- The compiler and @aihc-haddock@ share this module. The compiler makes the
-- documentation table of a module with it, see "Aihc.Doc.Table".
--
-- The parser drops comments, so documentation comments are recovered from the
-- token stream and attached to syntax by position. Every doc comment records
-- the code token before it and the code token after it. A @-- |@ comment
-- documents the node that starts at the following token; a @-- ^@ comment
-- documents the innermost eligible node that contains the preceding token.
--
-- GHC lets doc comments take part in layout: a @-- ^@ at or left of the
-- enclosing block's indentation closes that block. 'claimPrevWithin' emulates
-- this with a column check, so a comment at column one after a class body
-- documents the class rather than the last method.
module Aihc.Doc.Comment
  ( DocCommentKind (..),
    DocComment (..),
    collectDocComments,
    hasDocCommentMarker,
    docCommentPlainText,
    CommentIndex,
    buildCommentIndex,
    claimNextAt,
    claimPrevWithin,
    claimBetween,
    claimSections,
    namedChunkComments,
    unclaimedComments,
    spanOffsets,
    spanStartColumn,
  )
where

import Aihc.Parser.Syntax (Extension, SourceSpan, mergeSourceSpans, sourceSpanEndLine, sourceSpanEndOffset, sourceSpanStartCol, sourceSpanStartLine, sourceSpanStartOffset)
import Aihc.Parser.Token
  ( LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    lexModuleTokensWithSourceNameAndExtensions,
  )
import Data.Char (isAlphaNum)
import Data.Foldable (fold)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Text (Text)
import Data.Text qualified as T

data DocCommentKind
  = -- | @-- |@ or @{- | -}@: documents the following node.
    DocCommentNext
  | -- | @-- ^@ or @{- ^ -}@: documents the preceding node.
    DocCommentPrev
  | -- | @-- $name@: a named chunk referenced from the export list.
    DocCommentNamed Text
  | -- | @-- *@, @-- **@ ...: a section heading in the export list or the
    -- module body.
    DocCommentSection Int
  deriving (Eq, Show)

data DocComment = DocComment
  { docCommentKind :: DocCommentKind,
    docCommentSpan :: SourceSpan,
    -- | The comment text with the comment syntax and the marker removed,
    -- lines joined with newlines. Leading whitespace on continuation lines
    -- is kept because the markup parser needs it.
    docCommentText :: Text,
    -- | The first code token after the comment.
    docCommentNextToken :: Maybe SourceSpan,
    -- | The last code token before the comment.
    docCommentPrevToken :: Maybe SourceSpan
  }
  deriving (Eq, Show)

-- | True if the text can have a @-- |@ comment or a @-- ^@ comment. A text
-- without these markers has no documentation of a declaration, so a caller
-- that needs only such documentation does not lex that text. The text can
-- have a marker in a string, and then the result is also true.
hasDocCommentMarker :: Text -> Bool
hasDocCommentMarker input =
  any (`T.isInfixOf` input) ["-- |", "-- ^", "{-|", "{- |", "{-^", "{- ^"]

-- | The text of a comment for a reader: without the space that follows the
-- dashes of each continuation line, and without space at its end.
-- 'docCommentText' keeps that space, because the markup parser needs it.
docCommentPlainText :: DocComment -> Text
docCommentPlainText comment =
  case T.lines (docCommentText comment) of
    [] -> ""
    first : rest -> T.stripEnd (T.intercalate "\n" (first : map dropOneSpace rest))
  where
    dropOneSpace line = maybe line id (T.stripPrefix " " line)

-- | Lex the module and return its documentation comments in source order.
collectDocComments :: FilePath -> [Extension] -> Text -> [DocComment]
collectDocComments sourceName extensions input =
  go Nothing (filter fromSource (lexModuleTokensWithSourceNameAndExtensions sourceName extensions input))
  where
    fromSource tok = lexTokenOrigin tok == FromSource

    go _ [] = []
    go prevCode (tok : rest)
      -- A @-- ^@ after the comma that ends a record field documents that
      -- field, so separators do not count as the preceding token.
      | isCodeToken tok && lexTokenText tok `elem` [",", ";"] = go prevCode rest
      | isCodeToken tok = go (Just (lexTokenSpan tok)) rest
      | otherwise =
          case docCommentStart tok of
            Nothing -> go prevCode rest
            Just (kind, firstLine) ->
              let (continuation, rest') = takeContinuation tok rest
                  lastTok = if null continuation then tok else last continuation
                  text = T.intercalate "\n" (firstLine : map continuationText continuation)
                  comment =
                    DocComment
                      { docCommentKind = kind,
                        docCommentText = text,
                        docCommentSpan = mergeSourceSpans (lexTokenSpan tok) (lexTokenSpan lastTok),
                        docCommentNextToken = lexTokenSpan <$> firstCodeToken rest',
                        docCommentPrevToken = prevCode
                      }
               in comment : go prevCode rest'

    takeContinuation start toks =
      let step (prev, acc) remaining =
            case remaining of
              tok : more
                | lexTokenKind tok == TkLineComment,
                  startLineOf tok == endLineOf prev + 1,
                  not (startsNewDocComment tok) ->
                    step (tok, tok : acc) more
              _ -> (reverse acc, remaining)
       in step (start, []) toks

    firstCodeToken toks =
      case filter isCodeToken toks of
        tok : _ -> Just tok
        [] -> Nothing

-- | GHC's lexer continues a documentation comment over every following
-- @--@ line except a @-- $name@ chunk header. A @-- |@ or @-- *@ line directly
-- below a doc line is therefore markup inside it, such as a table row or a
-- bullet.
startsNewDocComment :: LexToken -> Bool
startsNewDocComment tok =
  case docCommentStart tok of
    Just (DocCommentNamed _, _) -> True
    _ -> False

isCodeToken :: LexToken -> Bool
isCodeToken tok =
  case lexTokenKind tok of
    TkLineComment -> False
    TkBlockComment -> False
    TkPragma _ -> False
    TkEOF -> False
    TkError _ -> False
    _ -> True

-- | Classify a comment token. Returns the kind and the text of its first line
-- with the marker removed.
docCommentStart :: LexToken -> Maybe (DocCommentKind, Text)
docCommentStart tok =
  case lexTokenKind tok of
    TkLineComment ->
      let body = T.dropWhile (== '-') (lexTokenText tok)
       in case T.uncons body of
            Just (' ', rest) -> classifyMarker rest
            _ -> Nothing
    TkBlockComment ->
      let inner = T.dropEnd 2 (T.drop 2 (lexTokenText tok))
          body = case T.uncons inner of
            Just (' ', rest) -> rest
            _ -> inner
       in classifyMarker body
    _ -> Nothing
  where
    classifyMarker body =
      case T.uncons body of
        Just ('|', rest) -> Just (DocCommentNext, dropOneSpace rest)
        Just ('^', rest) -> Just (DocCommentPrev, dropOneSpace rest)
        Just ('$', rest)
          | (name, remaining) <- T.span isChunkNameChar rest,
            not (T.null name) ->
              Just (DocCommentNamed name, dropOneSpace remaining)
        Just ('*', rest) ->
          let (stars, remaining) = T.span (== '*') rest
           in Just (DocCommentSection (1 + T.length stars), T.stripStart remaining)
        _ -> Nothing

    isChunkNameChar c = isAlphaNum c || c == '_' || c == '\''

    dropOneSpace text =
      case T.uncons text of
        Just (' ', rest) -> rest
        _ -> text

continuationText :: LexToken -> Text
continuationText tok = T.dropWhile (== '-') (lexTokenText tok)

startLineOf :: LexToken -> Int
startLineOf = sourceSpanStartLine . lexTokenSpan

endLineOf :: LexToken -> Int
endLineOf = sourceSpanEndLine . lexTokenSpan

spanOffsets :: SourceSpan -> (Int, Int)
spanOffsets sp = (sourceSpanStartOffset sp, sourceSpanEndOffset sp)

spanStartColumn :: SourceSpan -> Int
spanStartColumn = sourceSpanStartCol

-- Attachment index -------------------------------------------------------------

-- | Doc comments waiting to be attached. Claiming a comment removes it, so a
-- parent that claims a @-- |@ comment hides it from its children, and a child
-- that claims a @-- ^@ comment hides it from its parent.
data CommentIndex = CommentIndex
  { indexNext :: MonoidMap Int [DocComment],
    indexPrev :: [DocComment],
    indexNamed :: [DocComment],
    indexSections :: [DocComment]
  }

buildCommentIndex :: [DocComment] -> CommentIndex
buildCommentIndex comments =
  CommentIndex
    { indexNext = MonoidMap.fromList [(start, [c]) | c <- nexts, Just tokSpan <- [docCommentNextToken c], let (start, _) = spanOffsets tokSpan],
      indexPrev = prevs,
      indexNamed = named,
      indexSections = sections
    }
  where
    nexts = filter ((== DocCommentNext) . docCommentKind) comments
    prevs = filter ((== DocCommentPrev) . docCommentKind) comments
    named = [c | c <- comments, DocCommentNamed _ <- [docCommentKind c]]
    sections = [c | c <- comments, DocCommentSection _ <- [docCommentKind c]]

-- | Claim the @-- |@ comments whose following token starts at the given
-- offset.
claimNextAt :: Int -> CommentIndex -> ([DocComment], CommentIndex)
claimNextAt offset index =
  ( MonoidMap.get offset (indexNext index),
    index {indexNext = MonoidMap.nullify offset (indexNext index)}
  )

-- | Claim the @-- ^@ comments whose preceding token lies inside the node span
-- and that are indented past the enclosing item's column. Call this for
-- children before their parent so the innermost node wins.
claimPrevWithin :: Int -> SourceSpan -> CommentIndex -> ([DocComment], CommentIndex)
claimPrevWithin parentColumn nodeSpan index =
  let (nodeStart, nodeEnd) = spanOffsets nodeSpan
      eligible comment =
        spanStartColumn (docCommentSpan comment) > parentColumn
          && case spanOffsets <$> docCommentPrevToken comment of
            Just (tokStart, tokEnd) -> nodeStart <= tokStart && tokEnd <= nodeEnd
            Nothing -> False
      (claimed, remaining) = partition eligible (indexPrev index)
   in (claimed, index {indexPrev = remaining})

-- | Claim every section heading, named-chunk reference and @-- |@ comment
-- located inside the span, in source order. Used for the export list, where
-- comments sit between export items.
claimBetween :: SourceSpan -> CommentIndex -> ([DocComment], CommentIndex)
claimBetween sp index =
  let (start, end) = spanOffsets sp
      inside comment =
        let (cStart, cEnd) = spanOffsets (docCommentSpan comment)
         in start <= cStart && cEnd <= end
      (sections, sections') = partition inside (indexSections index)
      (named, named') = partition inside (indexNamed index)
      nextsInside = foldMap (filter inside) (indexNext index)
      nexts' = MonoidMap.map (filter (not . inside)) (indexNext index)
      claimed = sortBySpan (sections <> named <> nextsInside)
   in (claimed, index {indexSections = sections', indexNamed = named', indexNext = nexts'})
  where
    sortBySpan = map snd . Map.toAscList . Map.fromList . map (\c -> (spanOffsets (docCommentSpan c), c))

-- | Claim every section heading that is still unclaimed, in source order.
-- After the export list, these are the headings in the module body.
claimSections :: CommentIndex -> ([DocComment], CommentIndex)
claimSections index = (indexSections index, index {indexSections = []})

-- | Named chunks that were not consumed by an export list. They define the
-- module's @$name@ chunks.
namedChunkComments :: CommentIndex -> [(Text, DocComment)]
namedChunkComments index =
  [(name, c) | c <- indexNamed index, DocCommentNamed name <- [docCommentKind c]]

-- | Everything that never found a node.
unclaimedComments :: CommentIndex -> [DocComment]
unclaimedComments index =
  fold (indexNext index) <> indexPrev index <> indexSections index
