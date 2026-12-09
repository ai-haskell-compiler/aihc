{-# LANGUAGE OverloadedStrings #-}

-- | The source preprocessors Cabal runs by file suffix.
--
-- Cabal selects a preprocessor by the suffix of the file it finds for a
-- module, not by the @build-tool-depends@ field: a module found as
-- @Foo.hsc@ goes through hsc2hs whether or not the cabal file names the
-- tool. aihc does the same. The table here is the only place that knows
-- which tools exist; the install pipeline asks it which suffixes to look
-- for and which tool a suffix means, and everything after the preprocess
-- step sees ordinary Haskell sources.
module Aihc.Hackage.Preprocessor
  ( Preprocessor (..),
    preprocessorForExtension,
    preprocessorExtensions,
    preprocessorToolName,
    preprocessorEnvironmentVariable,
    c2hsImports,
    SourceFilter (..),
    sourceFilter,
  )
where

import Data.Char (isSpace, toUpper)
import Data.List (stripPrefix)
import Data.Text (Text)
import Data.Text qualified as T

-- | A tool that turns a source file into a Haskell module.
data Preprocessor
  = -- | @.chs@ files: C bindings that c2hs writes as Haskell. c2hs reads
    -- the C headers with the C preprocessor of the target. A module can
    -- use the bindings of a different module with an @{\# import \#}@
    -- hook, and then c2hs reads the @.chi@ file of that module.
    C2hs
  | -- | @.hsc@ files: C constants, structure sizes and field offsets
    -- computed with the C compiler of the target.
    Hsc2hs
  | -- | @.x@ files: lexers that the alex lexer generator writes as
    -- Haskell.
    Alex
  | -- | @.y@ and @.ly@ files: parsers that the happy parser generator
    -- writes as Haskell.
    Happy
  deriving (Eq, Ord, Show, Bounded, Enum)

-- | The preprocessor a source file suffix selects, without the leading dot.
preprocessorForExtension :: String -> Maybe Preprocessor
preprocessorForExtension extension =
  case extension of
    "chs" -> Just C2hs
    "hsc" -> Just Hsc2hs
    "x" -> Just Alex
    "y" -> Just Happy
    "ly" -> Just Happy
    _ -> Nothing

-- | The suffixes that select a preprocessor, in the order Cabal tries them.
preprocessorExtensions :: [String]
preprocessorExtensions = ["chs", "hsc", "x", "y", "ly"]

-- | The name of the executable, which is also the name Cabal files use in
-- @build-tool-depends@.
preprocessorToolName :: Preprocessor -> String
preprocessorToolName preprocessor =
  case preprocessor of
    C2hs -> "c2hs"
    Hsc2hs -> "hsc2hs"
    Alex -> "alex"
    Happy -> "happy"

-- | The environment variable that names the executable instead of the
-- search path, in the manner of @AIHC_WASM_CLANG@.
preprocessorEnvironmentVariable :: Preprocessor -> String
preprocessorEnvironmentVariable preprocessor =
  case preprocessor of
    C2hs -> "AIHC_C2HS"
    Hsc2hs -> "AIHC_HSC2HS"
    Alex -> "AIHC_ALEX"
    Happy -> "AIHC_HAPPY"

-- | The modules that the @{\# import \#}@ hooks of a @.chs@ source name.
-- c2hs must process those modules first, because it reads their @.chi@
-- files.
c2hsImports :: Text -> [String]
c2hsImports source =
  [ T.unpack moduleName
  | hook <- drop 1 (T.splitOn "{#" source),
    moduleName <- case T.words (fst (T.breakOn "#}" hook)) of
      ["import", "qualified", name] -> [name]
      ["import", name] -> [name]
      _ -> []
  ]

-- | A custom preprocessor that a source file selects with the @-F@ and
-- @-pgmF@ options of GHC, for example @hspec-discover@. GHC runs it as
-- @program original input output options@, where the options are the
-- @-optF@ options.
data SourceFilter = SourceFilter
  { sourceFilterProgram :: FilePath,
    sourceFilterOptions :: [String]
  }
  deriving (Eq, Show)

-- | The custom preprocessor that the @OPTIONS_GHC@ and @OPTIONS@ pragmas of
-- the header of a source select. GHC runs the program only when the options
-- have @-F@ and @-pgmF@. The last @-pgmF@ option selects the program, and
-- each @-optF@ option adds an option in sequence.
sourceFilter :: Text -> Maybe SourceFilter
sourceFilter source =
  case program of
    Just name | enabled -> Just (SourceFilter name options)
    _ -> Nothing
  where
    arguments = concatMap (words . T.unpack) (headerOptions source)
    (enabled, program, options) = go (False, Nothing, []) arguments
    go state@(isEnabled, selected, collected) remaining =
      case remaining of
        [] -> (isEnabled, selected, reverse collected)
        "-F" : rest -> go (True, selected, collected) rest
        "-pgmF" : value : rest -> go (isEnabled, Just value, collected) rest
        "-optF" : value : rest -> go (isEnabled, selected, value : collected) rest
        argument : rest
          | Just value <- stripPrefix "-pgmF" argument, not (null value) -> go (isEnabled, Just value, collected) rest
          | Just value <- stripPrefix "-optF" argument, not (null value) -> go (isEnabled, selected, value : collected) rest
          | otherwise -> go state rest

-- | The text of each @OPTIONS_GHC@ and @OPTIONS@ pragma in the header of a
-- source. The header is the part before the first token that is not a
-- pragma, a comment, or white space. A first line that starts with @#!@ is
-- part of the header.
headerOptions :: Text -> [Text]
headerOptions source = go (skipShebang source)
  where
    skipShebang text
      | "#!" `T.isPrefixOf` text = T.dropWhile (/= '\n') text
      | otherwise = text
    go text =
      let rest = T.dropWhile isSpace text
       in case () of
            _
              | "{-#" `T.isPrefixOf` rest ->
                  let (body, after) = T.breakOn "#-}" (T.drop 3 rest)
                      (name, value) = T.break isSpace (T.stripStart body)
                      found = [value | T.map toUpper name `elem` ["OPTIONS_GHC", "OPTIONS"]]
                   in if T.null after then found else found <> go (T.drop 3 after)
              | "{-" `T.isPrefixOf` rest -> maybe [] go (skipBlockComment (T.drop 2 rest))
              | isLineComment rest -> go (T.dropWhile (/= '\n') rest)
              | otherwise -> []
    -- A line comment starts with two or more dashes that are not part of
    -- an operator symbol.
    isLineComment text =
      let (dashes, after) = T.span (== '-') text
       in T.length dashes >= 2 && maybe True (not . isSymbolCharacter . fst) (T.uncons after)
    isSymbolCharacter character = character `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    -- The text after a nested block comment, if the comment ends.
    skipBlockComment :: Text -> Maybe Text
    skipBlockComment = skip (1 :: Int)
      where
        skip depth text
          | T.null text = Nothing
          | "-}" `T.isPrefixOf` text = if depth == 1 then Just (T.drop 2 text) else skip (depth - 1) (T.drop 2 text)
          | "{-" `T.isPrefixOf` text = skip (depth + 1) (T.drop 2 text)
          | otherwise = skip depth (T.drop 1 text)
