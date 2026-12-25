{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Test.Resolver.Suite
  ( resolverGoldenTests,
    resolverUnitTests,
  )
where

import Aihc.Parser (defaultConfig)
import Aihc.Parser.Flat (parseModule)
import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Syntax (LanguageEdition (Haskell2010Edition))
import Aihc.Resolve (Identifier (..), Located (..), ModuleUnit (..), ResolveError (..), ResolveFailure (..), Resolved (..), ResolvedModule (..), SourceLocation (..), mkModuleSource, noModuleSource, prepareUnit, preparedBuiltins, preparedOwnExports, resolvePreparedUnit, resolvedModules, spanLocation, unnamedPackage)
import Aihc.Resolve.Syntax.Traverse (collectResolutions)
import Aihc.Resolve.Types (resolvedOf)
import Control.Monad (when)
import Data.Char (isDigit)
import Data.Data (Data, cast, gmapT)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import ResolverGolden (fixtureExtensions)
import qualified ResolverGolden as RG
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase, testCaseInfo)

resolverUnitTests :: TestTree
resolverUnitTests =
  testGroup
    "resolver-unit"
    [ testCase "dependency-backed GHC.Num supplies built-in fromInteger" testDependencyBackedGhcNum,
      testCase "infix operators have the spans of their tokens" testInfixOperatorSpans,
      testCase "unticked promoted constructors require DataKinds" testUntickedPromotion,
      testCase "a module export item names an import or the module itself" testModuleExportItem,
      testCase "a top-level binder from newName has its occurrence name" testTopLevelUniqueBinder
    ]

-- | The golden fixtures cannot show this case: a source name cannot have
-- the text @x#u<number>@ that the Template Haskell conversion gives a name
-- from @newName@. This test changes each name @x_u<number>@ of the parsed
-- modules to @x#u<number>@. The quasi-quoter @matrix@ of cobot declares
-- a type and a function in this way, and the module exports them by their
-- occurrence names, as GHC accepts.
testTopLevelUniqueBinder :: Assertion
testTopLevelUniqueBinder =
  case (parse scoringSource, parse useSource) of
    (Right scoring, Right use) -> do
      let unit modu = ModuleUnit unnamedPackage (fixtureExtensions Haskell2010Edition modu) modu mempty [] noModuleSource
          prepared = prepareUnit mempty [unit scoring, unit use]
          errors = either (map (resolveErrorName . located) . failureErrors) (const []) (resolvePreparedUnit (preparedBuiltins unnamedPackage [] prepared) prepared)
      assertEqual "resolve errors" [] errors
    (Left errors, _) -> assertFailure errors
    (_, Left errors) -> assertFailure errors
  where
    parse source =
      case parseModule defaultConfig source of
        ([], modu) -> Right (everywhere (\node -> fromMaybe node (cast . uniqueName =<< cast node)) modu)
        (errors, _) -> Left ("parse failure: " <> show errors)
    uniqueName :: Text -> Text
    uniqueName text =
      case T.breakOnEnd "_u" text of
        (prefix, number)
          | T.length prefix > 2,
            not (T.null number),
            T.all isDigit number ->
              T.dropEnd 2 prefix <> "#u" <> number
        _ -> text
    everywhere :: (forall a. (Data a) => a -> a) -> (forall a. (Data a) => a -> a)
    everywhere f = f . gmapT (everywhere f)
    scoringSource :: Text
    scoringSource =
      "module Scoring (Matrix (..), BLOSUM62 (..), blosum62) where\n\
      \class Matrix a where\n\
      \  score :: a -> a\n\
      \data BLOSUM62_u1 = BLOSUM62\n\
      \blosum62_u2 :: BLOSUM62_u1 -> BLOSUM62_u1\n\
      \blosum62_u2 x = x\n\
      \instance Matrix BLOSUM62_u1 where\n\
      \  score = blosum62_u2\n"
    useSource :: Text
    useSource =
      "module Use where\n\
      \import Scoring\n\
      \pick :: BLOSUM62 -> BLOSUM62\n\
      \pick = blosum62\n\
      \value :: BLOSUM62\n\
      \value = score BLOSUM62\n"

-- | The golden fixtures cannot show this error: a module export item has
-- no name that carries a resolution. This test reads the errors directly.
testModuleExportItem :: Assertion
testModuleExportItem = do
  assertEqual "module Other" ["Other"] (errorNames "module Lib (module Other) where\npresent = ()\n")
  assertEqual "module Lib" [] (errorNames "module Lib (module Lib) where\npresent = ()\n")
  where
    errorNames :: Text -> [Text]
    errorNames source =
      case parseModule defaultConfig source of
        ([], modu) ->
          let unit = ModuleUnit unnamedPackage (fixtureExtensions Haskell2010Edition modu) modu mempty [] noModuleSource
              prepared = prepareUnit mempty [unit]
           in either (map (resolveErrorName . located) . failureErrors) (const []) (resolvePreparedUnit (preparedBuiltins unnamedPackage [] prepared) prepared)
        (errors, _) -> error ("parse failure: " <> show errors)

testUntickedPromotion :: Assertion
testUntickedPromotion = do
  check False ""
  check True "{-# LANGUAGE DataKinds #-}\n"
  where
    check expected pragma =
      case parseModule defaultConfig (pragma <> source) of
        ([], modu) -> do
          let unit = ModuleUnit unnamedPackage (fixtureExtensions Haskell2010Edition modu) modu mempty [] noModuleSource
              prepared = prepareUnit mempty [unit]
              result = resolvePreparedUnit (preparedBuiltins unnamedPackage [] prepared) prepared
          assertEqual "constructor resolution" expected (either (const False) (const True) result)
        (errors, _) -> assertFailure ("parse failure: " <> show errors)
    source :: Text
    source = "module M where\ndata Flag = Off\ntype Selected = Off\n"

-- | The golden fixtures place each label at the node it annotates, so they
-- do not show the span that a resolution records. This test reads the
-- spans directly.
testInfixOperatorSpans :: Assertion
testInfixOperatorSpans =
  case parseModule defaultConfig source of
    ([], modu) -> do
      let unit = ModuleUnit unnamedPackage (fixtureExtensions Haskell2010Edition modu) modu mempty [] (mkModuleSource defaultConfig source)
          prepared = prepareUnit mempty [unit]
          resolved = either failureModules resolvedModules (resolvePreparedUnit (preparedBuiltins unnamedPackage [] prepared) prepared)
          uses =
            [ (locationStartLine at, locationStartCol at, locationEndCol at)
            | ann <- concatMap (collectResolutions resolvedOf . resolvedModuleSyntax) resolved,
              resolutionIdentifier ann `elem` [IdentifierNamed "k", IdentifierNamed "<+>"],
              Just at <- [resolutionSpan ann >>= spanLocation (moduleUnitSource unit)],
              locationStartLine at >= 4
            ]
      when (uses /= expected) $
        assertFailure ("operator spans: expected " <> show expected <> ", found " <> show uses)
    (errors, _) -> assertFailure ("parse failure: " <> show errors)
  where
    source :: Text
    source =
      "module M where\n\
      \k a b = a\n\
      \a <+> b = a\n\
      \f y = y `k` y\n\
      \g y = (y <+> y, (`k` y), (<+> y))\n"
    -- Line, start column and end column of each use of an operator.
    expected = [(4, 10, 11), (5, 10, 13), (5, 19, 20), (5, 27, 30)]

testDependencyBackedGhcNum :: Assertion
testDependencyBackedGhcNum =
  case (parse "GHC.Num" numSource, parse "Prelude" preludeSource) of
    (Right numModule, Right preludeModule) -> do
      let dependency = prepareUnit mempty [unit numModule]
          dependencyResult = resolvePreparedUnit (preparedBuiltins unnamedPackage [] dependency) dependency
          prelude = prepareUnit (preparedOwnExports dependency) [unit preludeModule]
          result = resolvePreparedUnit (preparedBuiltins unnamedPackage ["GHC.Num"] prelude) prelude
      case dependencyResult of
        Right _ ->
          case result of
            Right _ -> pure ()
            Left failure -> assertFailure ("failed to resolve built-in syntax through dependency exports: " <> show (failureErrors failure))
        Left failure -> assertFailure ("failed to resolve dependency module: " <> show (failureErrors failure))
    (Left errors, _) -> assertFailure errors
    (_, Left errors) -> assertFailure errors
  where
    unit modu = ModuleUnit unnamedPackage (fixtureExtensions Haskell2010Edition modu) modu mempty [] noModuleSource
    parse sourceName source =
      case parseModule defaultConfig source of
        ([], modu) -> Right modu
        (errors, _) -> Left (sourceName <> " parse failure: " <> show errors)
    numSource :: Text
    numSource =
      "module GHC.Num (Num (..)) where\n\
      \data Integer = Integer\n\
      \class Num a where\n\
      \  fromInteger :: Integer -> a\n"
    preludeSource :: Text
    preludeSource =
      "module Prelude (Num (..)) where\n\
      \import GHC.Num (Num (..))\n\
      \one = 1\n"

resolverGoldenTests :: IO TestTree
resolverGoldenTests = do
  cases <- RG.loadResolverCases
  checks <- mapM mkResolverCaseTest cases
  summary <- mkSummaryTest cases
  pure
    ( testGroup
        "resolver-golden"
        (checks <> [summary])
    )

mkResolverCaseTest :: RG.ResolverCase -> IO TestTree
mkResolverCaseTest meta = pure $ case RG.caseStatus meta of
  RG.StatusXFail -> testCaseInfo (RG.caseId meta) (assertXFailResolverCase meta >> pure "Known failure - to be fixed")
  RG.StatusXPass -> testCaseInfo (RG.caseId meta) (assertResolverCase meta >> pure "Known bug - to be fixed")
  _ -> testCase (RG.caseId meta) (assertResolverCase meta)

assertXFailResolverCase :: RG.ResolverCase -> Assertion
assertXFailResolverCase meta =
  case RG.evaluateResolverCase meta of
    (RG.OutcomeXFail, _details) -> pure ()
    (RG.OutcomeXPass, details) ->
      assertFailure
        ( "Unexpected pass in xfail resolver case "
            <> RG.caseId meta
            <> " reason="
            <> RG.caseReason meta
            <> " details="
            <> details
        )
    _ -> pure ()

assertResolverCase :: RG.ResolverCase -> Assertion
assertResolverCase meta =
  case RG.evaluateResolverCase meta of
    (RG.OutcomeFail, details) ->
      assertFailure
        ( "Regression in resolver case "
            <> RG.caseId meta
            <> " ("
            <> RG.caseCategory meta
            <> ") expected "
            <> show (RG.caseStatus meta)
            <> " reason="
            <> RG.caseReason meta
            <> " details="
            <> details
        )
    (RG.OutcomeXPass, details) ->
      assertFailure
        ( "Unexpected pass in xpass resolver case "
            <> RG.caseId meta
            <> " reason="
            <> RG.caseReason meta
            <> " details="
            <> details
        )
    _ -> pure ()

mkSummaryTest :: [RG.ResolverCase] -> IO TestTree
mkSummaryTest cases = do
  let outcomes = map evaluate cases
  pure $ testCase "summary" (assertNoRegressions outcomes)

evaluate :: RG.ResolverCase -> (RG.ResolverCase, RG.Outcome, String)
evaluate meta =
  let (outcome, details) = RG.evaluateResolverCase meta
   in (meta, outcome, details)

assertNoRegressions :: [(RG.ResolverCase, RG.Outcome, String)] -> Assertion
assertNoRegressions outcomes = do
  let (passN, xfailN, xpassN, failN) = RG.progressSummary outcomes
      totalN = passN + xfailN + xpassN + failN
      completion = pct passN totalN
  when (failN > 0 || xpassN > 0) $
    assertFailure
      ( "resolver golden regressions found. "
          <> "pass="
          <> show passN
          <> " xfail="
          <> show xfailN
          <> " xpass="
          <> show xpassN
          <> " fail="
          <> show failN
          <> " completion="
          <> show completion
          <> "%"
      )

pct :: Int -> Int -> Double
pct done totalN
  | totalN <= 0 = 0.0
  | otherwise = fromIntegral (done * 10000 `div` totalN) / 100.0
