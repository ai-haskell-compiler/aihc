{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

module Aihc.Resolve.Span
  ( pushSourceSpan,
    knownSourceSpan,
    peelDeclSpan,
    peelPatternSpan,
    peelGuardQualifierSpan,
    peelImportItemSpan,
    peelExportSpecSpan,
    rhsSpan,
    spanStartNameSpan,
    importModuleNameSpan,
    importMemberNameSpan,
    declKeywordNameSpan,
  )
where

import Aihc.Parser.Syntax
  ( Decl (..),
    ExportSpec (..),
    GuardQualifier (..),
    ImportDecl (..),
    ImportItem (..),
    ImportLevel (..),
    Pattern (..),
    Rhs (..),
    SourceSpan,
    pattern SourceSpan,
  )
import Control.Applicative ((<|>))
import Aihc.Resolve.Types (knownSourceSpan)
import Data.Text (Text)
import Data.Text qualified as T

-- | The innermost span of a chain of span wrappers: the span of the
-- wrapper if it comes from a source file, and otherwise the span already in
-- hand.
pushSourceSpan :: Maybe SourceSpan -> SourceSpan -> Maybe SourceSpan
pushSourceSpan cur span' = knownSourceSpan span' <|> cur

-- | The innermost source span of a chain of declaration wrappers.
peelDeclSpan :: Decl -> (Maybe SourceSpan, Decl)
peelDeclSpan = go Nothing
  where
    go ambient (DeclSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient decl = (ambient, decl)

peelPatternSpan :: Pattern -> Maybe SourceSpan
peelPatternSpan = go Nothing
  where
    go ambient (PSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient _ = ambient

peelGuardQualifierSpan :: GuardQualifier -> Maybe SourceSpan
peelGuardQualifierSpan = go Nothing
  where
    go ambient (GuardSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient _ = ambient

peelImportItemSpan :: ImportItem -> Maybe SourceSpan
peelImportItemSpan = go Nothing
  where
    go ambient (ImportSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient _ = ambient

peelExportSpecSpan :: ExportSpec -> Maybe SourceSpan
peelExportSpecSpan = go Nothing
  where
    go ambient (ExportSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient _ = ambient

rhsSpan :: Rhs body -> Maybe SourceSpan
rhsSpan rhs =
  case rhs of
    UnguardedRhs anns _ _ -> knownSourceSpan anns
    GuardedRhss anns _ _ -> knownSourceSpan anns

-- | Narrow a span to the name that starts at it. There is nothing to narrow
-- when the syntax had no span to begin with.
spanStartNameSpan :: Maybe SourceSpan -> Text -> Maybe SourceSpan
spanStartNameSpan span' name = flip spanStartNameSpanAt name <$> span'

spanStartNameSpanAt :: SourceSpan -> Text -> SourceSpan
spanStartNameSpanAt (SourceSpan sourceName startLine startCol _ _ startOffset endOffset) name =
  let width = T.length name
   in SourceSpan
        sourceName
        startLine
        startCol
        startLine
        (startCol + width)
        startOffset
        (min endOffset (startOffset + width))

importModuleNameSpan :: ImportDecl -> Maybe SourceSpan
importModuleNameSpan importDecl =
  (\sp -> shiftSpanStartNameSpanAt sp prefixWidth (importDeclModule importDecl))
    <$> knownSourceSpan (importDeclSourceSpan importDecl)
  where
    prefixWidth =
      T.length "import "
        + safeWidth
        + sourcePragmaWidth
        + preQualifiedWidth
        + levelWidth
        + packageWidth
    safeWidth
      | importDeclSafe importDecl = T.length "safe "
      | otherwise = 0
    sourcePragmaWidth =
      case importDeclSourcePragma importDecl of
        Just _ -> T.length "{-# SOURCE #-} "
        Nothing -> 0
    preQualifiedWidth
      | importDeclQualified importDecl && not (importDeclQualifiedPost importDecl) = T.length "qualified "
      | otherwise = 0
    levelWidth =
      case importDeclLevel importDecl of
        Just ImportLevelQuote -> T.length "quote "
        Just ImportLevelSplice -> T.length "splice "
        Nothing -> 0
    packageWidth =
      case importDeclPackage importDecl of
        Just packageName -> T.length packageName + T.length "\"\" "
        Nothing -> 0

importMemberNameSpan :: Maybe SourceSpan -> Text -> Maybe SourceSpan
importMemberNameSpan span' name = flip importMemberNameSpanAt name <$> span'

importMemberNameSpanAt :: SourceSpan -> Text -> SourceSpan
importMemberNameSpanAt (SourceSpan sourceName startLine startCol endLine endCol startOffset endOffset) memberName =
  let width = T.length memberName
      (memberStartCol, memberStartOffset)
        | startLine == endLine =
            let col = max startCol (endCol - width - 1)
             in (col, startOffset + (col - startCol))
        | otherwise = (startCol, startOffset)
   in SourceSpan
        sourceName
        startLine
        memberStartCol
        endLine
        endCol
        memberStartOffset
        endOffset

shiftSpanStartNameSpanAt :: SourceSpan -> Int -> Text -> SourceSpan
shiftSpanStartNameSpanAt (SourceSpan sourceName startLine startCol _ _ startOffset endOffset) offset name =
  let shifted =
        SourceSpan
          sourceName
          startLine
          (startCol + offset)
          startLine
          (startCol + offset)
          (startOffset + offset)
          endOffset
   in spanStartNameSpanAt shifted name

-- | Narrow a declaration's span to the name that follows its keyword.
declKeywordNameSpan :: Text -> Maybe SourceSpan -> Text -> Maybe SourceSpan
declKeywordNameSpan keyword span' name =
  (\sp -> shiftSpanStartNameSpanAt sp (T.length keyword) name) <$> span'
