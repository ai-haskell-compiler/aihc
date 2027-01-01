{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The pragmas that the resolver reads or ignores.
module Aihc.Resolve.Pragma
  ( ruleLhsHeadIsTopLevel,
    ignoredPragma,
    completePragmaNames,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Name (resolvedNameTarget)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Types
import Data.Char (isUpper)
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Whether the head of a resolved rule left-hand side is a top-level
-- variable: the function of an application chain, or the operator of an
-- infix expression.
ruleLhsHeadIsTopLevel :: R.Expr -> Bool
ruleLhsHeadIsTopLevel expr =
  case expr of
    R.ESourceSpan _ inner -> ruleLhsHeadIsTopLevel inner
    R.EParen inner -> ruleLhsHeadIsTopLevel inner
    R.EApp fun _ -> ruleLhsHeadIsTopLevel fun
    R.ETypeApp fun _ -> ruleLhsHeadIsTopLevel fun
    R.EInfix _ op _ -> isTopLevelValue op
    R.EVar name -> isTopLevelValue name
    _ -> False
  where
    isTopLevelValue name =
      case resolvedNameTarget name of
        Just EntityGlobal {} -> R.nameType name == NameVarId || R.nameType name == NameVarSym
        _ -> False

-- | Pragmas that only give optimisation or documentation hints, and
-- pragmas with a keyword that GHC does not know.
-- The resolver accepts them and does not resolve their contents.
ignoredPragma :: PragmaType -> Bool
ignoredPragma pragma =
  case pragma of
    PragmaInline kind _
      | kind == "INLINE"
          || kind == "INLINABLE"
          || kind == "INLINEABLE"
          || kind == "NOINLINE"
          || kind == "NOINLINEABLE"
          || kind == "NOINLINABLE"
          || kind == "CONLIKE" ->
          True
    PragmaDeprecated _ -> True
    PragmaWarning _ -> True
    -- A cost-centre pragma on a declaration is a profiler hint.
    PragmaSCC _ -> True
    -- GHC ignores a file-header pragma between declarations.
    PragmaLanguage _ -> True
    PragmaUnknown rawText ->
      -- A phase such as @INLINE[1]@ is part of the first word.
      case T.words (T.toUpper (T.drop 3 rawText)) of
        keyword : _ ->
          let name = T.takeWhile (/= '[') keyword
           in name `elem` ignoredPragmaKeywords || name `notElem` ghcPragmaKeywords
        [] -> False
    _ -> False

-- | The names of a @COMPLETE@ pragma, such as @{-# COMPLETE P, (:>) :: T #-}@:
-- the constructors and pattern synonyms of the set, and the type if the
-- pragma gives one. The parser keeps the pragma as its source text. A
-- pragma that does not have this shape gives 'Nothing'.
completePragmaNames :: PragmaType -> Maybe ([Name], Maybe Name)
completePragmaNames pragma =
  case pragma of
    PragmaUnknown rawText -> do
      body <- T.stripSuffix "#-}" (T.strip rawText) >>= T.stripPrefix "{-#"
      rest <- T.stripPrefix "COMPLETE" (T.strip body)
      let (namesText, typeText) = T.breakOn "::" rest
      names <- mapM conLikeName (T.splitOn "," namesText)
      typeName <-
        case T.stripPrefix "::" typeText of
          Nothing -> pure Nothing
          Just text -> Just <$> conLikeName text
      if null names then Nothing else Just (names, typeName)
    _ -> Nothing
  where
    conLikeName text =
      let trimmed = T.strip text
          unparenthesized = fromMaybe trimmed (T.stripPrefix "(" trimmed >>= T.stripSuffix ")")
          name = T.strip unparenthesized
          (qualifier, local) = splitQualifier name
       in case T.uncons local of
            Just (first, _)
              | first == ':' -> Just (mkName qualifier NameConSym local)
              | isUpper first -> Just (mkName qualifier NameConId local)
            _ -> Nothing
    -- A qualified name such as @M.P@ has a qualifier of capitalized words.
    splitQualifier name =
      let parts = T.splitOn "." name
       in case reverse parts of
            local : qualifierParts@(_ : _)
              | not (T.null local),
                all (maybe False (isUpper . fst) . T.uncons) qualifierParts ->
                  (Just (T.intercalate "." (reverse qualifierParts)), local)
            _ -> (Nothing, name)

-- | The keywords of the pragmas that GHC knows. GHC ignores a pragma with a
-- different keyword, and gives only the warning -Wunrecognised-pragmas.
-- Thus, the resolver also ignores such a pragma.
ghcPragmaKeywords :: [Text]
ghcPragmaKeywords =
  ignoredPragmaKeywords
    <> [ "SOURCE",
         "SCC",
         "UNPACK",
         "NOUNPACK",
         "OVERLAPPABLE",
         "OVERLAPPING",
         "OVERLAPS",
         "INCOHERENT",
         "CTYPE",
         "LINE",
         "COLUMN",
         "GENERATED",
         "CORE"
       ]

-- | Keywords of hint pragmas that do not change name resolution. The
-- file-header keywords are here because GHC ignores such a pragma between
-- declarations.
ignoredPragmaKeywords :: [Text]
ignoredPragmaKeywords =
  [ "INLINE",
    "INLINABLE",
    "INLINEABLE",
    "NOINLINE",
    "NOINLINABLE",
    "NOINLINEABLE",
    "CONLIKE",
    "RULES",
    "SPECIALISE",
    "SPECIALIZE",
    "SPECIALISE_INLINE",
    "SPECIALIZE_INLINE",
    "MINIMAL",
    "COMPLETE",
    "ANN",
    "OPAQUE",
    "DEPRECATED",
    "WARNING",
    "CFILES",
    "LANGUAGE",
    "OPTIONS",
    "OPTIONS_GHC",
    "OPTIONS_HADDOCK",
    "INCLUDE",
    -- GHC ignores the pragmas of the HLint tool.
    "HLINT"
  ]
