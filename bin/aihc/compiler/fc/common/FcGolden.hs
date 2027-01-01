{-# LANGUAGE OverloadedStrings #-}

-- | Golden tests for System FC desugaring.
module FcGolden
  ( ExpectedStatus (..),
    LintExpectation (..),
    Outcome (..),
    FcCase (..),
    fixtureRoot,
    loadFcCases,
    evaluateFcCase,
  )
where

import Aihc.Fc (DemandRewrites (..), FcDesugarResult (..), InlinePolicy (..), Pass (..), PassEnv (..), PassReport (..), Program (..), SplitScope (..), SumResults (..), declaredHome, decodeProgram, encodeProgram, growPolicy, lintProgram, mergePrograms, parseProgram, quickPolicy, remarkRecord, renderParseError, renderProgram, renderRecord, runGraftedPasses, runPasses, shrinkPolicy)
import Aihc.Fc.Interface (Grafted (..), defaultInterfacePolicy, exposeInterfaceHelpers, graftIndexed, interfaceIndex, moduleInterface, stripInterfaces)
import Aihc.Json.Decode qualified as D
import Aihc.Json.Value qualified as J
import Aihc.Parser.Syntax (Extension)
import Aihc.Resolve (Package (..))
import Aihc.Testing.Desugar (desugarFixtureModules, primitivePackage)
import Aihc.Testing.Fixture (ExpectedStatus (..), Outcome (..), listFixtureFiles, parseStatus, trim, validateExtensions)
import Aihc.Yaml (readYamlFile)
import Control.Monad (when, (>=>))
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.Char (toLower)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist)

-- | Whether a fixture's Core is expected to pass the System FC lint.
--
-- 'LintXFail' is for a program the lint rejects for a reason the compiler
-- cannot fix yet, where the desugared Core is still worth pinning: the
-- fixture asserts its rendered output and the named lint failure is
-- tolerated. It is a tripwire, not a mute button -- once the lint accepts
-- the program the fixture fails and asks for the key to be dropped -- and
-- it needs a @reason@ saying which defect it stands for.
data LintExpectation
  = LintPass
  | LintXFail
  deriving (Eq, Show)

-- | Where the passes of a fixture run: on the merged program of the
-- modules, as a whole-program plan runs them, or on each module on its
-- own with the interfaces of the modules before it, as a per-module plan
-- runs them.
data FixtureScope
  = ProgramScope
  | ModuleScope
  deriving (Eq, Show)

data FcCase = FcCase
  { caseId :: !String,
    casePath :: !FilePath,
    caseExtensions :: ![Extension],
    caseModules :: ![Text],
    caseExpected :: !(Maybe String),
    caseStatus :: !ExpectedStatus,
    caseLint :: !LintExpectation,
    caseReason :: !String,
    -- | The System FC passes to run, in order. With any, the fixture pins
    -- the optimized program instead of the desugared modules.
    casePasses :: ![Pass],
    caseScope :: !FixtureScope,
    -- | Whether the fixture pins the optimization remarks of its passes,
    -- one line for each remark, instead of the optimized program.
    caseRemarks :: !Bool
  }
  deriving (Eq, Show)

fixtureRoot :: FilePath
fixtureRoot = "compiler/fc/test/Test/Fixtures/golden"

loadFcCases :: IO [FcCase]
loadFcCases = do
  exists <- doesDirectoryExist fixtureRoot
  if not exists
    then pure []
    else do
      paths <- listFixtureFiles fixtureRoot
      mapM loadFcCase paths

loadFcCase :: FilePath -> IO FcCase
loadFcCase path = do
  raw <- readYamlFile path
  case raw of
    Left err -> fail ("Invalid YAML fixture " <> T.unpack err)
    Right value -> case parseFcFixture path value of
      Left e -> fail e
      Right c -> pure c

parseFcFixture :: FilePath -> J.Value -> Either String FcCase
parseFcFixture path value = do
  (extNames, modules, expectedText, statusText, lintText, reasonText, passes, scopeText, remarks) <-
    first (T.unpack . D.renderDecodeError) $
      D.decodeValue
        ( D.objectWithExtraKeys $ do
            exts <- D.field "extensions" (D.list D.text)
            mods <- D.field "modules" parseModules
            expected <- D.optionalField "expected" parseExpectedValue
            status <- D.field "status" D.text
            lint <- D.fieldOr "lint" "pass" D.text
            reason <- D.fieldOr "reason" "" D.text
            passes <- D.fieldOr "passes" [] (D.list parsePass)
            scope <- D.fieldOr "scope" "program" D.text
            remarks <- D.fieldOr "remarks" False D.bool
            pure (exts, mods, expected, status, lint, reason, passes, scope, remarks)
        )
        value
  exts <- validateExtensions path extNames
  status <- parseStatus path statusText
  lint <- parseLintExpectation path lintText
  scope <- parseScope path scopeText
  let relPath = dropRootPrefix path
      expected = trim . T.unpack <$> expectedText
      reason = trim (T.unpack reasonText)
  -- A tolerated lint failure has to name the defect it stands for.
  when (lint == LintXFail && null reason) (Left ("lint: xfail needs a reason in " <> path))
  -- The remarks come from the passes of a whole program.
  when (remarks && (null passes || scope /= ProgramScope)) (Left ("remarks: true needs passes and the program scope in " <> path))
  pure
    FcCase
      { caseId = relPath,
        casePath = relPath,
        caseExtensions = exts,
        caseModules = modules,
        caseExpected = expected,
        caseStatus = status,
        caseLint = lint,
        caseReason = reason,
        casePasses = passes,
        caseScope = scope,
        caseRemarks = remarks
      }

-- | The scope of a fixture: @program@, the default, or @module@.
parseScope :: FilePath -> Text -> Either String FixtureScope
parseScope path text =
  case T.toLower text of
    "program" -> Right ProgramScope
    "module" -> Right ModuleScope
    other -> Left ("scope must be program or module, not " <> T.unpack other <> ", in " <> path)

-- | Select a System FC pass with its name.
-- An @inline@ entry also selects a policy and its limits.
-- The @demand@, @worker-wrapper@, and @simplify@ entries can select their mode or phase.
parsePass :: J.Value -> D.Decoder Pass
parsePass value =
  case value of
    J.String "full-laziness" -> pure PassFullLaziness
    J.String "float-root-lets" -> pure PassFloatRootLets
    J.String "lift-constants" -> pure PassLiftConstants
    J.String "unroll" -> pure PassUnroll
    J.String "liberate-case" -> pure PassLiberateCase
    J.String "state-tokens" -> pure PassStateTokens
    J.String "cse" -> pure PassCse
    J.String "eta" -> pure PassEtaExpand
    J.String "worker-wrapper" -> pure (PassWorkerWrapper SplitAllFunctions KeepSumResults)
    J.Object obj | Just (J.String "late") <- lookup "worker-wrapper" obj -> pure (PassWorkerWrapper SplitLateFunctions KeepSumResults)
    J.Object obj | Just (J.String "late-sums") <- lookup "worker-wrapper" obj -> pure (PassWorkerWrapper SplitLateFunctions SplitSumResults)
    J.Object obj | Just (J.String "local") <- lookup "worker-wrapper" obj -> pure (PassWorkerWrapper SplitLocalFunctions KeepSumResults)
    J.Object obj | Just (J.String "local-sums") <- lookup "worker-wrapper" obj -> pure (PassWorkerWrapper SplitLocalFunctions SplitSumResults)
    J.String "super-specialise" -> pure PassSuperSpecialise
    J.String "specialise" -> pure PassSpecialise
    J.String "list-producers" -> pure PassListFusion
    J.String "specialise-top" -> pure PassTopSpecialise
    J.String "call-patterns" -> pure (PassCallPatterns 0 (policySiteLimit growPolicy))
    J.String "recursive-patterns" -> pure PassRecursivePatterns
    J.String "demand" -> pure (PassDemand StrictLetsAndArguments)
    J.Object obj | Just (J.String "lets") <- lookup "demand" obj -> pure (PassDemand StrictLetsOnly)
    J.Object obj | Just (J.String "loop-arguments") <- lookup "demand" obj -> pure (PassDemand StrictLetsAndLoopArguments)
    J.String "simplify" -> pure (PassSimplify 0)
    J.Object obj | Just _ <- lookup "simplify" obj -> D.objectWithExtraKeys (PassSimplify <$> D.field "simplify" D.int) value
    J.Object _ -> D.objectWithExtraKeys (D.field "inline" parseInline) value
    _ -> D.failDecode "a pass must be eta, demand, worker-wrapper, specialise, simplify, full-laziness, lift-constants, or an object with inline"
  where
    parseInline inline =
      case inline of
        J.String name -> (\policy -> PassInline policy defaultRounds (defaultPhase policy)) <$> namedPolicy name
        J.Object _ -> D.objectWithExtraKeys inlineKnobs inline
        _ -> D.failDecode "inline must be shrink, grow, or an object with a policy"
    inlineKnobs = do
      base <- D.field "policy" (D.text >=> namedPolicy)
      phase <- D.fieldOr "phase" (defaultPhase base) D.int
      calleeLimit <- D.fieldOr "callee-limit" (policyCalleeLimit base) D.int
      siteLimit <- D.fieldOr "site-limit" (policySiteLimit base) D.int
      discount <- D.fieldOr "discount" (policyFunctionArgumentDiscount base) D.int
      valueGrowth <- D.fieldOr "value-growth" (policyValueGrowth base) D.int
      valueSlack <- D.fieldOr "value-slack" (policyValueSlack base) D.int
      requestedSiteLimit <- D.fieldOr "requested-site-limit" (policyRequestedSiteLimit base) D.int
      reducingSiteLimit <- D.fieldOr "reducing-site-limit" (policyReducingSiteLimit base) D.int
      deepCandidates <- D.fieldOr "deep-candidates" (policyDeepCandidates base) D.bool
      rounds <- D.fieldOr "rounds" defaultRounds D.int
      pure
        ( PassInline
            base
              { policyCalleeLimit = calleeLimit,
                policySiteLimit = siteLimit,
                policyFunctionArgumentDiscount = discount,
                policyValueGrowth = valueGrowth,
                policyValueSlack = valueSlack,
                policyRequestedSiteLimit = requestedSiteLimit,
                policyReducingSiteLimit = reducingSiteLimit,
                policyDeepCandidates = deepCandidates
              }
            rounds
            phase
        )
    defaultRounds = 4
    -- The phases of the optimization plans: the shrinking inliner is
    -- phase 2 and the growing one phase 1.
    defaultPhase policy = if policyName policy == policyName shrinkPolicy then 2 else 1
    namedPolicy :: Text -> D.Decoder InlinePolicy
    namedPolicy name =
      case name of
        "shrink" -> pure shrinkPolicy
        "grow" -> pure growPolicy
        "quick" -> pure quickPolicy
        _ -> D.failDecode "an inline policy must be shrink, quick, or grow"

parseModules :: J.Value -> D.Decoder [Text]
parseModules = D.list (\item -> case item of J.String t -> pure t; _ -> D.failDecode "each module must be a string")

parseExpectedValue :: J.Value -> D.Decoder Text
parseExpectedValue (J.String txt) = pure txt
parseExpectedValue value@(J.Array _) = T.intercalate "\n" <$> D.list parseLine value
  where
    parseLine (J.String t) = pure t
    parseLine _ = D.failDecode "each expected line must be a string"
parseExpectedValue _ = D.failDecode "expected must be a string or list"

evaluateFcCase :: FcCase -> (Outcome, String)
evaluateFcCase tc =
  case renderFcCase tc of
    Left details -> classifyFailure tc details
    Right actual -> classifySuccess tc actual

renderFcCase :: FcCase -> Either String String
renderFcCase tc =
  case desugarFixtureModules (caseExtensions tc) (caseModules tc) of
    Left details -> Left details
    Right fixtureResults
      | not (all dsSuccess fixtureResults) -> Left (unlines (concatMap dsErrors fixtureResults))
      | otherwise -> case (null (casePasses tc), caseScope tc) of
          (True, _) -> lintAndRenderResults fixtureResults
          (False, ProgramScope) -> lintAndRenderOptimized (map dsProgram fixtureResults)
          (False, ModuleScope) -> lintAndRenderModules (map dsProgram fixtureResults)
  where
    -- The modules merge into one program, as a whole-program build merges
    -- them, and the passes of the fixture run on it in order with every
    -- public value as a root.
    lintAndRenderOptimized programs =
      let (inlined, reports) = runPasses (PassEnv (packageId primitivePackage) Nothing Nothing mempty (caseRemarks tc)) (casePasses tc) (mergePrograms programs)
          remarkLines =
            unlines
              [ T.unpack (renderRecord (remarkRecord "program" (reportPass report) (reportPhase report) step remark))
              | (step, report) <- zip [0 ..] reports,
                remark <- reportRemarks report
              ]
       in case renderResult inlined of
            Left renderError -> Left renderError
            Right program ->
              let rendered = if caseRemarks tc then remarkLines else program
               in case (caseLint tc, lintProgram (packageId primitivePackage) inlined) of
                    (LintPass, []) -> Right rendered
                    (LintPass, lintErrors) -> Left (lintReport lintErrors rendered)
                    (LintXFail, []) -> Left ("System FC lint now accepts this program; drop the lint: xfail key.\nreason was: " <> caseReason tc <> "\nSystem FC output:\n" <> rendered)
                    (LintXFail, _) -> Right rendered
    -- Each module is optimized on its own, in the order the fixture gives
    -- its modules, with the interface of each module before it. The
    -- interface of a module comes from its desugared program, as it does
    -- in a build.
    lintAndRenderModules desugared =
      let primPackage = packageId primitivePackage
          programs = map (exposeInterfaceHelpers primPackage defaultInterfacePolicy) desugared
          interfaces = map (moduleInterface primPackage defaultInterfacePolicy) programs
          optimize index program =
            let interfaceIndexOf = interfaceIndex primPackage (take index interfaces)
                grafted = graftIndexed interfaceIndexOf program
                env = PassEnv primPackage (declaredHome program) Nothing (graftedExported grafted) False
                (optimized, allGrafted, _) = runGraftedPasses env interfaceIndexOf (casePasses tc) grafted
             in stripInterfaces primPackage allGrafted optimized
          results = zipWith optimize [0 ..] programs
       in case traverse renderResult results of
            Left renderError -> Left renderError
            Right rendered ->
              case (caseLint tc, concatMap (lintProgram primPackage) results) of
                (LintPass, []) -> Right (unlines rendered)
                (LintPass, lintErrors) -> Left (lintReport lintErrors (unlines rendered))
                (LintXFail, []) -> Left ("System FC lint now accepts this program; drop the lint: xfail key.\nreason was: " <> caseReason tc <> "\nSystem FC output:\n" <> unlines rendered)
                (LintXFail, _) -> Right (unlines rendered)
    lintAndRenderResults fixtureResults =
      case renderResults fixtureResults of
        Left renderError -> Left renderError
        Right rendered ->
          case (caseLint tc, concatMap (lintProgram (packageId primitivePackage) . dsProgram) fixtureResults) of
            (LintPass, []) -> Right rendered
            (LintPass, lintErrors) -> Left (lintReport lintErrors rendered)
            -- The Core is pinned even though the lint rejects it. When the
            -- lint stops rejecting it the fixture has to say so, so this
            -- reports rather than quietly passing.
            (LintXFail, []) ->
              Left
                ( "System FC lint now accepts this program; drop the lint: xfail key.\nreason was: "
                    <> caseReason tc
                    <> "\nSystem FC output:\n"
                    <> rendered
                )
            (LintXFail, _) -> Right rendered
    lintReport lintErrors rendered =
      unlines ["System FC lint error: " <> show lintError | lintError <- lintErrors]
        <> "\nSystem FC output:\n"
        <> rendered
    renderResults results =
      unlines <$> traverse (renderResult . dsProgram) results
    renderResult :: Program -> Either String String
    renderResult program =
      let rendered = renderProgram program
       in case parseProgram rendered of
            Left parseError -> Left ("System FC round-trip parse error:\n" <> renderParseError parseError <> "\n" <> T.unpack rendered)
            Right parsed
              | canonical /= rendered -> Left ("System FC round trip changed canonical syntax:\n" <> T.unpack canonical <> "\noriginal:\n" <> T.unpack rendered)
              -- The text keeps each part of the program but the source
              -- locations, so the parser gives back the same program, not
              -- only the same text. The binary format keeps the locations.
              | parsed /= program {programLocations = Map.empty} -> Left ("System FC round trip changed the program:\n" <> T.unpack rendered)
              | decodeProgram (BL.toStrict (encodeProgram program)) /= Right program -> Left ("System FC binary round trip changed the program:\n" <> T.unpack rendered)
              | otherwise -> Right (T.unpack rendered)
              where
                canonical = renderProgram parsed

classifySuccess :: FcCase -> String -> (Outcome, String)
classifySuccess tc actual =
  case caseStatus tc of
    StatusPass
      | outputMatches -> (OutcomePass, "")
      | otherwise ->
          ( OutcomeFail,
            "output mismatch\nexpected:\n" <> fromMaybe "" (caseExpected tc) <> "\nactual:\n" <> trim actual
          )
    StatusFail -> (OutcomeFail, "expected failure but desugaring succeeded")
    StatusXFail
      | outputMatches -> (OutcomeXPass, "")
      | otherwise -> (OutcomeXFail, "")
    StatusXPass
      | outputMatches -> (OutcomeXPass, "known bug still passes")
      | otherwise -> (OutcomeFail, "expected xpass output match but got: " <> trim actual)
  where
    outputMatches = maybe True (== trim actual) (caseExpected tc)

classifyFailure :: FcCase -> String -> (Outcome, String)
classifyFailure tc errDetails =
  case caseStatus tc of
    StatusPass -> (OutcomeFail, "expected success, got error: " <> errDetails)
    StatusFail -> (OutcomePass, "")
    StatusXFail -> (OutcomeXFail, "")
    StatusXPass -> (OutcomeFail, "expected xpass, got error: " <> errDetails)

parseLintExpectation :: FilePath -> Text -> Either String LintExpectation
parseLintExpectation path raw =
  case map toLower (trim (T.unpack raw)) of
    "pass" -> Right LintPass
    "xfail" -> Right LintXFail
    _ -> Left ("Invalid lint expectation in " <> path <> ": " <> T.unpack raw)

dropRootPrefix :: FilePath -> FilePath
dropRootPrefix path =
  maybe path T.unpack (T.stripPrefix (T.pack (fixtureRoot <> "/")) (T.pack path))
