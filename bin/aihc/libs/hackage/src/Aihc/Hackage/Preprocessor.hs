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
    GhcPreprocessor (..),
    sourceHeaderOptions,
    ghcPreprocessor,
  )
where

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

-- | A program that GHC runs on a Haskell source before it reads the
-- source, as the @-F@ and @-pgmF@ options select it. An example is
-- @hspec-discover@. GHC gives the program the name of the original source,
-- the input file, the output file, and then each @-optF@ argument.
data GhcPreprocessor = GhcPreprocessor
  { ghcPreprocessorProgram :: !String,
    ghcPreprocessorArguments :: ![String]
  }
  deriving (Eq, Show)

-- | The preprocessor that GHC options select. GHC runs the program of
-- @-pgmF@ only when @-F@ is also present. A @-pgmF@ or an @-optF@ takes
-- its argument in the same word or in the next word, as in GHC. The last
-- @-pgmF@ replaces each earlier one.
ghcPreprocessor :: [String] -> Maybe GhcPreprocessor
ghcPreprocessor = go False Nothing []
  where
    go enabled program arguments options =
      case options of
        [] | enabled -> (`GhcPreprocessor` reverse arguments) <$> program
        [] -> Nothing
        "-F" : rest -> go True program arguments rest
        "-pgmF" : value : rest -> go enabled (Just value) arguments rest
        "-optF" : value : rest -> go enabled program (value : arguments) rest
        option : rest
          | Just value <- stripPrefix "-pgmF" option, not (null value) -> go enabled (Just value) arguments rest
          | Just value <- stripPrefix "-optF" option, not (null value) -> go enabled program (value : arguments) rest
          | otherwise -> go enabled program arguments rest

-- | The options of the @OPTIONS_GHC@ and @OPTIONS@ pragmas in the header of
-- a Haskell source, in source order. The header is the part before the
-- first token that is not a pragma or a comment. Each pragma gives the
-- words of its body. A quoted option is not supported.
sourceHeaderOptions :: Text -> [String]
sourceHeaderOptions = go . T.dropWhile (== '\xFEFF')
  where
    go text
      | Just pragma <- T.stripPrefix "{-#" input =
          let (body, rest) = T.breakOn "#-}" pragma
           in if T.null rest
                then []
                else pragmaOptions body <> go (T.drop 3 rest)
      | Just comment <- T.stripPrefix "{-" input = maybe [] go (skipBlockComment (1 :: Int) comment)
      | isLineComment input = go (T.dropWhile (/= '\n') input)
      | Just line <- T.stripPrefix "#!" input = go (T.dropWhile (/= '\n') line)
      | otherwise = []
      where
        input = T.stripStart text

    pragmaOptions body =
      case T.words body of
        name : options | T.toUpper name `elem` ["OPTIONS_GHC", "OPTIONS"] -> map T.unpack options
        _ -> []

    -- Two or more dashes start a line comment only when no other symbol
    -- character follows them. For example, @-->@ is an operator.
    isLineComment input =
      case T.uncons (T.dropWhile (== '-') input) of
        _ | T.length (T.takeWhile (== '-') input) < 2 -> False
        Nothing -> True
        Just (next, _) -> next `notElem` ("!#$%&*+./<=>?@\\^|~:" :: String)

    -- The text after the end of a block comment. Block comments nest.
    skipBlockComment depth text
      | depth == 0 = Just text
      | Just rest <- T.stripPrefix "-}" text = skipBlockComment (depth - 1) rest
      | Just rest <- T.stripPrefix "{-" text = skipBlockComment (depth + 1) rest
      | Just (_, rest) <- T.uncons text = skipBlockComment depth rest
      | otherwise = Nothing
