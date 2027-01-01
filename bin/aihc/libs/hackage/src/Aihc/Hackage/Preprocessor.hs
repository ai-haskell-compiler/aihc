{-# LANGUAGE MultiWayIf #-}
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
    cppSourceExtension,
    preprocessorToolName,
    preprocessorEnvironmentVariable,
    c2hsImports,
    SourceFilter (..),
    sourceFilter,
    literateFilter,
    ignoreAssertsOption,
    moduleIgnoreAsserts,
    unboxStrictFieldsOption,
    moduleUnboxStrictFields,
    unoptimizedOption,
    moduleUnoptimized,
    moduleWarningOptions,
    usesCompilerPlugin,
  )
where

import Data.List (isPrefixOf, stripPrefix)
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

-- | The suffix of a Haskell source that needs CPP. Cabal gives a @.cpphs@
-- file to the C preprocessor of GHC and compiles the output. aihc needs no
-- tool for this. It reads the file as a Haskell source and runs its own CPP
-- pass on it, also when the extensions do not enable CPP. Cabal tries this
-- suffix after the suffixes in 'preprocessorExtensions'.
cppSourceExtension :: String
cppSourceExtension = "cpphs"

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

-- | A program that a module names as its source filter. GHC runs the
-- program when the options of the module have @-F@ and @-pgmF@. A test
-- suite of hspec has a main module with the pragma
-- @{\# OPTIONS_GHC -F -pgmF hspec-discover \#}@, and hspec-discover writes
-- the main module.
data SourceFilter = SourceFilter
  { -- | The value of @-pgmF@: a program name or a path.
    sourceFilterProgram :: String,
    -- | The values of @-optF@, in their order. GHC gives them to the
    -- program after the three paths.
    sourceFilterOptions :: [String]
  }
  deriving (Eq, Show)

-- | The source filter that the @OPTIONS_GHC@ and @OPTIONS@ pragmas at the
-- top of a module ask for. GHC reads these pragmas before the module
-- header, among comments. The filter applies only with @-F@ and @-pgmF@.
-- A later @-pgmF@ replaces an earlier one, as in GHC.
sourceFilter :: Text -> Maybe SourceFilter
sourceFilter source =
  case collect (False, Nothing, []) (concat (headerOptions source)) of
    (True, Just program, options) -> Just (SourceFilter program (reverse options))
    _ -> Nothing
  where
    collect state [] = state
    collect (enabled, program, options) (option : rest) =
      case option of
        "-F" -> collect (True, program, options) rest
        "-pgmF" | value : rest' <- rest -> collect (enabled, Just value, options) rest'
        "-optF" | value : rest' <- rest -> collect (enabled, program, value : options) rest'
        _
          | Just value <- stripPrefix "-pgmF" option, not (null value) -> collect (enabled, Just value, options) rest
          | Just value <- stripPrefix "-optF" option, not (null value) -> collect (enabled, program, value : options) rest
          | otherwise -> collect (enabled, program, options) rest

-- | The literate preprocessor that the @ghc-options@ of a component ask
-- for. GHC gives each literate source to the program of @-pgmL@ in place of
-- its own unlit program. A test suite of a README file uses this with
-- @-pgmL markdown-unlit@. GHC gives the values of @-optL@ to the program
-- before the other arguments. A later @-pgmL@ replaces an earlier one.
literateFilter :: [String] -> Maybe SourceFilter
literateFilter = collect (Nothing, [])
  where
    collect (program, options) [] = (`SourceFilter` reverse options) <$> program
    collect (program, options) (option : rest) =
      case option of
        "-pgmL" | value : rest' <- rest -> collect (Just value, options) rest'
        "-optL" | value : rest' <- rest -> collect (program, value : options) rest'
        _
          | Just value <- stripPrefix "-pgmL" option, not (null value) -> collect (Just value, options) rest
          | Just value <- stripPrefix "-optL" option, not (null value) -> collect (program, value : options) rest
          | otherwise -> collect (program, options) rest

-- | The choice of the options about assertions. @-fignore-asserts@ removes
-- each use of @assert@, and @-fno-ignore-asserts@ keeps it. An option for a
-- level also chooses: @-O0@ keeps each use, and each other level removes it.
-- The last of these options decides, as in GHC. 'Nothing' means that the
-- options do not choose. Then the optimization level of the build decides.
ignoreAssertsOption :: [String] -> Maybe Bool
ignoreAssertsOption = lastChoice "-fignore-asserts" "-fno-ignore-asserts" . map levelChoice
  where
    levelChoice option
      | option == "-O0" = "-fno-ignore-asserts"
      | option `elem` ["-O", "-O1", "-O2"] = "-fignore-asserts"
      | otherwise = option

-- | The choice of a module about assertions. The @OPTIONS_GHC@ and
-- @OPTIONS@ pragmas of the module come after the @ghc-options@ of its
-- component, as in GHC. Thus, a choice of the pragmas replaces the choice
-- of the component.
moduleIgnoreAsserts :: Maybe Bool -> Text -> Maybe Bool
moduleIgnoreAsserts = moduleChoice ignoreAssertsOption

-- | The choice of the options about strict fields.
-- @-funbox-strict-fields@ unpacks each strict field that can be unpacked,
-- and @-fno-unbox-strict-fields@ unpacks only the small ones. The last of
-- the two options decides, as in GHC. 'Nothing' means that the options do
-- not choose.
unboxStrictFieldsOption :: [String] -> Maybe Bool
unboxStrictFieldsOption = lastChoice "-funbox-strict-fields" "-fno-unbox-strict-fields"

-- | Whether a module unpacks each strict field that can be unpacked. A
-- choice of the pragmas of the module replaces the choice of the component,
-- as in 'moduleIgnoreAsserts'. Without a choice, the module unpacks only
-- the small fields.
moduleUnboxStrictFields :: Maybe Bool -> Text -> Bool
moduleUnboxStrictFields componentChoice source =
  moduleChoice unboxStrictFieldsOption componentChoice source == Just True

-- | The choice of the options about the optimization of a module. @-O0@
-- turns it off, and each other level turns it on. The last option decides,
-- as in GHC. 'Nothing' means that the options do not choose.
unoptimizedOption :: [String] -> Maybe Bool
unoptimizedOption = lastChoice "-O0" "-O" . map levelChoice
  where
    levelChoice option
      | option `elem` ["-O1", "-O2"] = "-O"
      | otherwise = option

-- | Whether a module asks for no optimization, with @-O0@. A choice of the
-- pragmas of the module replaces the choice of the component, as in
-- 'moduleIgnoreAsserts'.
moduleUnoptimized :: Maybe Bool -> Text -> Bool
moduleUnoptimized componentChoice source =
  moduleChoice unoptimizedOption componentChoice source == Just True

-- | The last choice between an option and its opposite.
lastChoice :: String -> String -> [String] -> Maybe Bool
lastChoice on off = foldl choose Nothing
  where
    choose current option
      | option == on = Just True
      | option == off = Just False
      | otherwise = current

-- | The choice of the pragmas of a module, or else that of its component.
moduleChoice :: ([String] -> Maybe Bool) -> Maybe Bool -> Text -> Maybe Bool
moduleChoice choiceOf componentChoice source =
  case choiceOf (concat (headerOptions source)) of
    Just choice -> Just choice
    Nothing -> componentChoice

-- | The options for warnings in the @OPTIONS_GHC@ and @OPTIONS@ pragmas of
-- a module, in their order.
moduleWarningOptions :: Text -> [Text]
moduleWarningOptions source =
  [T.pack option | option <- concat (headerOptions source), any (`isPrefixOf` option) ["-w", "-W", "-fwarn-", "-fno-warn-"]]

-- | Whether the @ghc-options@ of a component or the pragmas of a module
-- load a plugin of GHC. The forms are @-fplugin=\<module\>@ and
-- @-fplugin \<module\>@. An option such as @-fplugin-opt@ does not load one.
usesCompilerPlugin :: [String] -> Text -> Bool
usesCompilerPlugin componentOptions source =
  any loads (componentOptions <> concat (headerOptions source))
  where
    loads option = option == "-fplugin" || "-fplugin=" `isPrefixOf` option

-- | The words of each @OPTIONS_GHC@ and @OPTIONS@ pragma before the first
-- token of the module that is not a comment or a pragma.
headerOptions :: Text -> [[String]]
headerOptions text =
  let rest = T.stripStart text
   in if
        | "{-#" `T.isPrefixOf` rest ->
            let (body, after) = T.breakOn "#-}" (T.drop 3 rest)
             in case T.words body of
                  name : options
                    | T.toUpper name `elem` ["OPTIONS_GHC", "OPTIONS"] -> map T.unpack options : headerOptions (T.drop 3 after)
                  _ -> headerOptions (T.drop 3 after)
        | "{-" `T.isPrefixOf` rest -> headerOptions (dropBlockComment (0 :: Int) (T.drop 2 rest))
        | "--" `T.isPrefixOf` rest && T.all (== '-') (T.takeWhile (\c -> c == '-' || isSymbolCharacter c) rest) ->
            headerOptions (T.dropWhile (/= '\n') rest)
        | otherwise -> []
  where
    -- A line comment starts with two or more dashes and no other symbol
    -- character.
    isSymbolCharacter c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    -- The text after a block comment. Block comments nest.
    dropBlockComment depth remaining
      | T.null remaining = remaining
      | "-}" `T.isPrefixOf` remaining = if depth == 0 then T.drop 2 remaining else dropBlockComment (depth - 1) (T.drop 2 remaining)
      | "{-" `T.isPrefixOf` remaining = dropBlockComment (depth + 1) (T.drop 2 remaining)
      | otherwise = dropBlockComment depth (T.drop 1 remaining)
