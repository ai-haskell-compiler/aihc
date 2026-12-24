{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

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
    declarationDocComments,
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
  )
where

import Aihc.Parser.Syntax (Extension, SourceSpan, applyExtensionSettings, applyImpliedExtensions, mergeSourceSpans, sourceSpanEndOffset, sourceSpanStartOffset, pattern SourceSpan)
import Aihc.Parser.Token
  ( LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    lexModuleTokensWithSourceNameAndExtensions,
    lexTokensWithSourceNameAndExtensions,
    readModuleHeaderExtensions,
  )
import Control.Applicative ((<|>))
import Data.Char (isAlphaNum)
import Data.Foldable (fold)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..))
import Data.Text.Unsafe qualified as TU
import Data.Word (Word8)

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
    -- | The column of the start of the comment. The first column is 1.
    docCommentColumn :: Int,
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
  tokenDocComments input (lexModuleTokensWithSourceNameAndExtensions sourceName extensions input)

-- | The @-- |@ comments and the @-- ^@ comments of a module that can
-- document a declaration or the module, in source order. The spans are those
-- of the top-level declarations, in the order of the declarations.
--
-- The result gives the same documentation of declarations as
-- 'collectDocComments', but the function lexes only a small part of the
-- text. A comment must be next to a declaration or in it. Thus, the function
-- does not lex a declaration without a marker of a documentation comment.
-- Such a declaration gives only its start, as the token after the comments
-- before it. Also, the function does not lex the text between two such
-- declarations if that text has no marker.
--
-- The offsets of the spans of a comment are those in the text. The column
-- of a @-- ^@ comment is correct. The result can have other comments, but it does not have all
-- headings and all named chunks.
declarationDocComments :: FilePath -> [Extension] -> Text -> [SourceSpan] -> [DocComment]
declarationDocComments sourceName extensions input spans =
  go 0 False (docCommentMarkers input) declarations
  where
    size = TU.lengthWord8 input
    effective = applyExtensionSettings (applyImpliedExtensions extensions) (readModuleHeaderExtensions input)

    -- The declarations that start with a code token. A pragma is not a
    -- code token, thus a comment before a pragma documents the declaration
    -- after the pragma.
    declarations
      | and (zipWith (<) starts (drop 1 starts)) = candidates
      | otherwise = []
      where
        starts = map (fst . spanOffsets) candidates
        candidates =
          [ span'
          | span' <- spans,
            let (start, end) = spanOffsets span',
            0 <= start && start < end && end <= size,
            byteAt start /= 123 -- An open brace.
          ]
    byteAt = textByte input

    -- The text from the first argument to the start of the declarations is
    -- not lexed yet. The second argument is true if a marker is in it.
    go from marked markers remaining =
      case remaining of
        [] -> segment from size (marked || not (null markers)) Nothing
        declaration : rest
          | isSkipped -> segment from start marked' (Just declaration) <> go cut False here rest
          | otherwise -> go from marked' here rest
          where
            (start, end) = spanOffsets declaration
            next = case rest of
              following : _ -> fst (spanOffsets following)
              [] -> size
            -- The span of a declaration can end in the declaration after it.
            cut = min end next
            (before, here) = span ((< start) . markerOffset) markers
            marked' = marked || not (null before)
            near = takeWhile ((< next) . markerOffset) here
            -- A @-- ^@ comment needs the last token before it and its own
            -- column. Thus, it must not come after a declaration that is
            -- not lexed, and the text after such a declaration must have
            -- the declaration after it on a new line.
            isSkipped =
              all ((>= cut) . markerOffset) near
                && not (any markerIsPrev near)
                && (next == size || byteAt (next - 1) == 10 || T.any (== '\n') (slice cut next))

    slice start end = TU.takeWord8 (end - start) (TU.dropWord8 start input)

    segment start end marked following
      | marked =
          [ comment
              { docCommentSpan = moveSpan (docCommentSpan comment),
                docCommentNextToken = (moveSpan <$> docCommentNextToken comment) <|> following,
                docCommentPrevToken = moveSpan <$> docCommentPrevToken comment
              }
          | let part = slice start end, comment <- tokenDocComments part (lexTokensWithSourceNameAndExtensions sourceName effective part)
          ]
      | otherwise = []
      where
        moveSpan span' = SourceSpan (sourceSpanStartOffset span' + start) (sourceSpanEndOffset span' + start)

-- | A position in a text that can be the start of a @-- |@ comment or a
-- @-- ^@ comment. The position can also be in a string or in a different
-- comment.
data Marker = Marker
  { -- | The byte offset of the @|@ or the @^@.
    markerOffset :: !Int,
    -- | Whether the marker is a @^@.
    markerIsPrev :: !Bool
  }

-- | The markers of a text, in source order: @-- |@, @{-|@, @{- |@, and the
-- same with a @^@. Each character of a marker is one byte, and no byte of a
-- longer character has the same value. Thus, the function reads the bytes.
docCommentMarkers :: Text -> [Marker]
docCommentMarkers input = go 2
  where
    size = TU.lengthWord8 input
    byteAt = textByte input
    go !index
      | index >= size = []
      | byte == 124 && opens = Marker index False : go (index + 1)
      | byte == 94 && opens = Marker index True : go (index + 1)
      | otherwise = go (index + 1)
      where
        byte = byteAt index
        opens =
          case byteAt (index - 1) of
            -- A space after two dashes, or after an open brace and a dash.
            32 -> index >= 3 && byteAt (index - 2) == 45 && (byteAt (index - 3) == 45 || byteAt (index - 3) == 123)
            45 -> byteAt (index - 2) == 123
            _ -> False

-- | The byte at an offset of a text. The offset must be in the text.
textByte :: Text -> Int -> Word8
textByte (Text array offset _) index = A.unsafeIndex array (offset + index)

-- | The documentation comments in the list of tokens of a text.
tokenDocComments :: Text -> [LexToken] -> [DocComment]
tokenDocComments input = go Nothing . filter fromSource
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
                        docCommentColumn = lexTokenStartCol tok,
                        docCommentNextToken = lexTokenSpan <$> firstCodeToken rest',
                        docCommentPrevToken = prevCode
                      }
               in comment : go prevCode rest'

    takeContinuation start toks =
      let step (prev, acc) remaining =
            case remaining of
              tok : more
                | lexTokenKind tok == TkLineComment,
                  isOnNextLine prev tok,
                  not (startsNewDocComment tok) ->
                    step (tok, tok : acc) more
              _ -> (reverse acc, remaining)
       in step (start, []) toks

    -- The text between the two tokens has one line break.
    isOnNextLine prev tok =
      let (_, end) = spanOffsets (lexTokenSpan prev)
          (start, _) = spanOffsets (lexTokenSpan tok)
       in T.count "\n" (TU.takeWord8 (start - end) (TU.dropWord8 end input)) == 1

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

spanOffsets :: SourceSpan -> (Int, Int)
spanOffsets sp = (sourceSpanStartOffset sp, sourceSpanEndOffset sp)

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
        docCommentColumn comment > parentColumn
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
