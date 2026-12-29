{-# LANGUAGE OverloadedStrings #-}

-- | The System FC passes, as data.
--
-- A plan of optimization is a list of passes. Each pass is a pure
-- function from a program to a program and a report, and 'runPass' runs
-- one with the roots of the scope it runs in: the public values of a
-- module, or the entry of a whole program. No pass reads the
-- optimization level; the level chooses the list, once, at the command
-- line.
module Aihc.Fc.Pass
  ( Pass (..),
    PassEnv (..),
    moduleEnv,
    programEnv,
    PassReport (..),
    passName,
    passPhase,
    PassState (..),
    forcePassState,
    Unfoldings,
    startPasses,
    runPass,
    runGraftedPass,
    runPasses,
    finishPasses,
    passCopiesBodies,
    graftBeforePass,
    runGraftedPasses,
  )
where

import Aihc.Fc.Arity (EtaReport (..), etaExpandProgram)
import Aihc.Fc.CallPattern (CallPatternReport (..), callPatternProgram)
import Aihc.Fc.Canonical (canonicalForeignCalls)
import Aihc.Fc.ConstantLift (liftConstants)
import Aihc.Fc.Cse (CseReport (..), cseProgram)
import Aihc.Fc.Demand (DemandReport (..), DemandRewrites (..), demandProgram)
import Aihc.Fc.FullLaziness (floatRootLetsProgram, fullLazinessProgram)
import Aihc.Fc.Imports (pruneImports)
import Aihc.Fc.Inline (InlineConfig (..), InlinePolicy (..), InlineReport (..), inlineProgramWith)
import Aihc.Fc.Interface (Grafted (..), InterfaceIndex, graftMore, indexOffers, stripImportedValues)
import Aihc.Fc.LiberateCase (LiberateReport (..), liberateProgram)
import Aihc.Fc.ListFusion (listFusionProgram)
import Aihc.Fc.Name (Home, Name, Origin)
import Aihc.Fc.Offers (Offers, emptyOffers)
import Aihc.Fc.Remark (Remark, remarkList)
import Aihc.Fc.RecursivePattern (RecursivePatternReport (..), recursivePatternProgram)
import Aihc.Fc.Simplify (SimplifyReport (..), simplifyProgram)
import Aihc.Fc.Size (inlineSize, programSize)
import Aihc.Fc.TypeOf (typeEnvFromProgram)
import Aihc.Fc.Specialise (SpecialiseReport (..), specialiseProgram, specialiseTopProgram)
import Aihc.Fc.StateToken (StateTokenReport (..), stateTokenProgram)
import Aihc.Fc.SuperSpecialise (SuperReport (..), superSpecialiseProgram)
import Aihc.Fc.Syntax (Decl (..), Expr, InlineSpec (..), Program (..), ValDecl (..))
import Aihc.Fc.Views (exprValueNames)
import Aihc.Fc.Unroll (UnrollReport (..), unrollProgram)
import Aihc.Fc.WorkerWrapper (SplitScope (..), SumResults (..), WorkerWrapperReport (..), workerWrapperProgram)
import Aihc.Resolve (PackageId)
import Control.DeepSeq (rnf)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | What every pass needs besides the program: the identity of
-- @aihc-prim@, the module the pass makes new values in, and the values
-- the program must keep.
data PassEnv = PassEnv
  { envPrimPackage :: !PackageId,
    -- | The module that the passes optimize, or 'Nothing' for a whole
    -- program. A pass that makes a new top-level value from a value of
    -- another module puts the new value in this module. See
    -- 'Aihc.Fc.Name.derivedTopName'.
    envHome :: !Home,
    -- | The values the program must keep, or 'Nothing' to keep every
    -- public value.
    envRoots :: !(Maybe [Name]),
    -- | The public values that are copies of the values of other
    -- modules, from 'Aihc.Fc.Interface.graftIndexed'. Such a value
    -- keeps the cost of a public value, but the program does not have to
    -- keep it. Thus a pass can remove it when no other value reaches it.
    envImported :: !(Set Name),
    -- | Whether each pass that can make remarks makes them. See
    -- "Aihc.Fc.Remark". The remarks do not change the program.
    envRemarks :: !Bool
  }
  deriving (Eq, Show)

-- | The environment of the passes that run on one module. Every public
-- value of the module is a root.
moduleEnv :: PackageId -> Origin -> PassEnv
moduleEnv primPackage home = PassEnv {envPrimPackage = primPackage, envHome = Just home, envRoots = Nothing, envImported = Set.empty, envRemarks = False}

-- | The environment of the passes that run on a whole program. The roots
-- are the values the program must keep, and no declaration changes the
-- module it came from.
programEnv :: PackageId -> [Name] -> PassEnv
programEnv primPackage roots = PassEnv {envPrimPackage = primPackage, envHome = Nothing, envRoots = Just roots, envImported = Set.empty, envRemarks = False}

data Pass
  = -- | Arity analysis, then eta expansion of every top-level value to
    -- the arity it finds.
    PassEtaExpand
  | -- | Express local list producers with foldr/build.
    PassListFusion
  | -- | The inliner under a policy, for at most the given number of
    -- rounds, in a phase.
    PassInline !InlinePolicy !Int !Int
  | -- | One walk over every body with the local rewrites and no copy of
    -- any callee, in a phase.
    PassSimplify !Int
  | -- | Share closed constructor expressions through private constants.
    PassLiftConstants
  | -- | Share closed lifted computations across function calls.
    PassFullLaziness
  | -- | Move the lazy lets at the root of a top-level function to
    -- top-level values. @Aihc.Fc.FullLaziness@.
    PassFloatRootLets
  | -- | Copy the body of a small local loop at each call whose literal
    -- arguments decide its recursion, until no call is left.
    -- @Aihc.Fc.Unroll@.
    PassUnroll
  | -- | Copy a local loop that takes a free variable apart around its
    -- recursive call, so that only its first step evaluates the variable.
    -- @Aihc.Fc.LiberateCase@.
    PassLiberateCase
  | -- | Remove a read of a 'MutVar#' that an earlier read makes redundant,
    -- and a @touch#@ that a later @touch#@ of the same object makes
    -- redundant. @Aihc.Fc.StateToken@.
    PassStateTokens
  | -- | Use a let in scope for an equal pure expression, and share a safe
    -- primitive call that occurs more than once. @Aihc.Fc.Cse@.
    PassCse
  | -- | Demand analysis, then a case for every strict let, and with
    -- 'StrictLetsAndArguments' for every strict argument of a saturated
    -- call. @Aihc.Fc.Demand@.
    PassDemand !DemandRewrites
  | -- | Split each function in the scope that takes apart a strict
    -- parameter of a type with one constructor into a worker that takes
    -- the fields and an @INLINE@ wrapper. @Aihc.Fc.WorkerWrapper@.
    PassWorkerWrapper !SplitScope !SumResults
  | -- | Copy each local recursive function whose calls give a constant
    -- dictionary, with the dictionary in place of the parameter.
    -- @Aihc.Fc.Specialise@.
    PassSpecialise
  | -- | Specialize known dictionaries and function arguments within a code budget.
    PassSuperSpecialise
  | -- | Specialize top-level dictionary calls within a code growth limit.
    PassTopSpecialise
  | -- | Copy each local loop whose calls give a constructor in a position,
    -- with the fields in place of the parameter, in rounds with a
    -- simplifying walk in a phase. The walk copies a local function at a
    -- reducing site within the site limit. @Aihc.Fc.CallPattern@.
    PassCallPatterns !Int !Int
  | -- | Copy each recursive function that gives a constructor to itself,
    -- with the fields in place of the parameter. @Aihc.Fc.RecursivePattern@.
    PassRecursivePatterns
  | -- | Remove the copies of the public values of other modules, with
    -- the private values and the rules that only these copies need. No
    -- pass that comes later can then copy such a value, and none walks
    -- it. A whole program has no such copy, so the pass changes nothing
    -- there. 'Aihc.Fc.Interface.stripImportedValues'.
    PassStripImported
  deriving (Eq, Show)

-- | The phase a pass runs in. Phases count down as GHC's do, from 2 to
-- 0, and a rewrite rule names the phases it fires in.
passPhase :: Pass -> Maybe Int
passPhase pass =
  case pass of
    PassListFusion -> Nothing
    PassFullLaziness -> Nothing
    PassFloatRootLets -> Nothing
    PassLiftConstants -> Nothing
    PassUnroll -> Nothing
    PassLiberateCase -> Nothing
    PassStateTokens -> Nothing
    PassCse -> Nothing
    PassEtaExpand -> Nothing
    PassDemand _ -> Nothing
    PassWorkerWrapper _ _ -> Nothing
    PassSuperSpecialise -> Nothing
    PassRecursivePatterns -> Nothing
    PassTopSpecialise -> Nothing
    PassSpecialise -> Nothing
    PassStripImported -> Nothing
    PassCallPatterns phase _ -> Just phase
    PassInline _ _ phase -> Just phase
    PassSimplify phase -> Just phase

-- | What one pass did to a program.
data PassReport = PassReport
  { reportPass :: !Text,
    reportBefore :: !Int,
    reportAfter :: !Int,
    -- | What the pass counts besides the size, for a log line.
    reportDetail :: !Text,
    -- | The phase of the pass, if it has one.
    reportPhase :: !(Maybe Int),
    -- | The remarks of the pass. The list is empty without 'envRemarks'
    -- and for a pass that makes no remarks.
    reportRemarks :: [Remark]
  }
  deriving (Eq, Show)

passName :: Pass -> Text
passName pass =
  case pass of
    PassListFusion -> "list producers"
    PassFullLaziness -> "full laziness"
    PassFloatRootLets -> "float root lets"
    PassLiftConstants -> "lift constants"
    PassUnroll -> "unroll"
    PassLiberateCase -> "liberate case"
    PassStateTokens -> "state tokens"
    PassCse -> "cse"
    PassDemand StrictLetsOnly -> "demand"
    PassDemand StrictLetsAndArguments -> "demand arguments"
    PassDemand StrictLetsAndLoopArguments -> "demand loop arguments"
    PassWorkerWrapper SplitAllFunctions _ -> "worker/wrapper"
    PassWorkerWrapper SplitLateFunctions _ -> "worker/wrapper late"
    PassWorkerWrapper SplitLocalFunctions _ -> "worker/wrapper local"
    PassSuperSpecialise -> "super-specialise"
    PassTopSpecialise -> "specialise top"
    PassSpecialise -> "specialise"
    PassCallPatterns phase _ -> "call patterns [" <> T.pack (show phase) <> "]"
    PassRecursivePatterns -> "recursive patterns"
    PassEtaExpand -> "eta expand"
    PassStripImported -> "strip imported"
    PassInline policy _ phase -> "inline " <> policyName policy <> " [" <> T.pack (show phase) <> "]"
    PassSimplify phase -> "simplify [" <> T.pack (show phase) <> "]"

-- | The stable unfolding of each @INLINE@ value. Only the inliner reads
-- them. A site of such a value gets a copy of the unfolding, while the
-- passes optimize the body as the code of the calls that stay, as in GHC.
-- See 'Aihc.Fc.Inline.inlineProgramWith'.
--
-- An unfolding is the body of the value before the first inliner pass
-- that can make the program larger. GHC simplifies a stable unfolding
-- gently: it fires the rules, selects the methods of known dictionaries,
-- and puts small values in. The passes before that first pass do this
-- work, but copy no value that makes a body larger.
--
-- The unfoldings are not part of the program, so no other pass sees or
-- changes them. A pass can remove a value that an unfolding names, and
-- then the unfolding goes too: the value keeps its body as its copy.
data Unfoldings
  = -- | No pass that makes the program larger ran yet.
    UnfoldingsLater
  | Unfoldings !(Map Name Expr)
  deriving (Eq, Show)

-- | A program in the passes, with its unfoldings.
data PassState = PassState
  { passProgram :: !Program,
    passUnfoldings :: !Unfoldings,
    -- | The 'programSize' of the program, when a pass report already
    -- gave it. The field is lazy: only a report reads the size, and the
    -- next report then does not measure the same program again.
    passSize :: Maybe Int
  }
  deriving (Eq, Show)

-- | Evaluate the program and the unfoldings of a state completely.
--
-- A pass builds its result lazily, and a part that is not evaluated keeps
-- the input of the pass and the state of the pass. The inliner state alone
-- has each body of the program and the record of each visit. Thus the
-- driver evaluates each state before it runs the next pass. Without this
-- step, the states of the earlier passes stay in the heap until the
-- backend reads the last program.
--
-- The size is not evaluated: only a report reads it.
forcePassState :: PassState -> ()
forcePassState (PassState program unfoldings _) =
  rnf program `seq` case unfoldings of
    UnfoldingsLater -> ()
    Unfoldings bodies -> rnf bodies

-- | The state before the first pass.
startPasses :: Program -> PassState
startPasses program = PassState {passProgram = program, passUnfoldings = UnfoldingsLater, passSize = Nothing}

-- | The unfolding of each @INLINE@ value: its body now.
captureUnfoldings :: Program -> Map Name Expr
captureUnfoldings program =
  Map.fromList
    [ (valName declaration, valBody declaration)
    | DeclVal declaration <- programDecls program,
      InlineAlways _ <- [valInline declaration]
    ]

-- | Run one pass in an environment.
--
-- The report gives the size of the program before and after the pass.
-- The size after the pass goes into the next state, so the report of the
-- next pass does not measure the same program again. Each size is a lazy
-- value of the program that it measures, so a state keeps no program of
-- an earlier pass.
runPass :: PassEnv -> Pass -> PassState -> (PassState, PassReport)
runPass env = runPassWith (emptyOffers (envPrimPackage env)) env

-- | 'runPass' for one module with the interfaces of the modules below
-- it. An inliner pass can then copy an offered body that the graft did
-- not give, when a site names it. See "Aihc.Fc.Offers".
runGraftedPass :: InterfaceIndex -> PassEnv -> Pass -> PassState -> (PassState, PassReport)
runGraftedPass index = runPassWith (indexOffers index)

runPassWith :: Offers -> PassEnv -> Pass -> PassState -> (PassState, PassReport)
runPassWith offers env pass state@(PassState program UnfoldingsLater known) =
  case pass of
    PassInline policy _ _
      | policySiteLimit policy > 0 ->
          runPassWith offers env pass state {passUnfoldings = Unfoldings (captureUnfoldings program)}
    PassInline policy rounds phase ->
      let config = InlineConfig {inlinePolicy = policy, inlineRoots = envRoots env, inlineImported = envImported env, inlineRounds = rounds, inlinePhase = phase, inlineRemarks = envRemarks env}
          (inlined, _, report) = inlineProgramWith (envPrimPackage env) config offers Map.empty program
          after = programSize (envPrimPackage env) inlined
       in (PassState inlined UnfoldingsLater (Just after), inlineReport pass before after report)
    _ ->
      let (program', report) = runProgramPass env pass before after program
          after = programSize (envPrimPackage env) program'
       in (PassState program' UnfoldingsLater (Just after), report)
  where
    before = fromMaybe (programSize (envPrimPackage env) program) known
runPassWith offers env pass (PassState program (Unfoldings unfoldings) known) =
  case pass of
    PassInline policy rounds phase ->
      let config = InlineConfig {inlinePolicy = policy, inlineRoots = envRoots env, inlineImported = envImported env, inlineRounds = rounds, inlinePhase = phase, inlineRemarks = envRemarks env}
          (inlined, unfoldings', report) = inlineProgramWith (envPrimPackage env) config offers unfoldings program
          after = programSize (envPrimPackage env) inlined
       in ( PassState inlined (refreshUnfoldings (envPrimPackage env) inlined (keepUnfoldings program inlined unfoldings')) (Just after),
            inlineReport pass before after report
          )
    PassWorkerWrapper scope sums ->
      let (split, report) = workerWrapperProgram (envPrimPackage env) (envHome env) scope sums (Map.keysSet unfoldings) program
          after = programSize (envPrimPackage env) split
       in ( PassState split (keepUnfoldings program split unfoldings) (Just after),
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = T.pack (show (reportWorkers report)) <> " workers, " <> T.pack (show (reportUnboxedParameters report)) <> " unboxed parameters, " <> T.pack (show (reportConstructedResults report)) <> " constructed results",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    _ ->
      let (program', report) = runProgramPass env pass before after program
          after = programSize (envPrimPackage env) program'
       in (PassState program' (refreshUnfoldings (envPrimPackage env) program' (keepUnfoldings program program' unfoldings)) (Just after), report)
  where
    before = fromMaybe (programSize (envPrimPackage env) program) known

-- | The report of an inliner pass.
inlineReport :: Pass -> Int -> Int -> InlineReport -> PassReport
inlineReport pass before after report =
  PassReport
    { reportPass = passName pass,
      reportBefore = before,
      reportAfter = after,
      reportDetail = T.pack (show (reportInlinedSites report)) <> " sites, " <> T.pack (show (reportDroppedValues report)) <> " values dropped, " <> T.pack (show (reportRulesFired report)) <> " rules fired",
      reportPhase = passPhase pass,
      reportRemarks = remarkList (reportInlineRemarks report)
    }

-- | The unfoldings that stay valid after a pass: those of the values that
-- stay, when they name no value that the pass removed.
keepUnfoldings :: Program -> Program -> Map Name Expr -> Unfoldings
keepUnfoldings before after unfoldings =
  Unfoldings (Map.filterWithKey keep unfoldings)
  where
    values program = Set.fromList [valName declaration | DeclVal declaration <- programDecls program]
    remaining = values after
    removed = values before `Set.difference` remaining
    keep name unfolding =
      Set.member name remaining
        && (Set.null removed || Set.disjoint removed (exprValueNames unfolding))

-- | Take the body of a value as its unfolding when the body is not larger
-- than the unfolding. GHC simplifies a stable unfolding gently: it puts
-- the other @INLINE@ values in, fires the rules, and simplifies, but makes
-- no copy that grows it. A pass that makes a body smaller does such work,
-- and a pass that makes it larger copies values that the unfolding must
-- not get: those copies would go to each site of the value.
refreshUnfoldings :: PackageId -> Program -> Unfoldings -> Unfoldings
refreshUnfoldings primPackage program unfoldings0 =
  case unfoldings0 of
    UnfoldingsLater -> UnfoldingsLater
    Unfoldings unfoldings -> Unfoldings (Map.mapWithKey refresh unfoldings)
  where
    env = typeEnvFromProgram primPackage program
    bodies = Map.fromList [(valName declaration, valBody declaration) | DeclVal declaration <- programDecls program]
    refresh name unfolding =
      case Map.lookup name bodies of
        Just body
          | body /= unfolding,
            inlineSize env body <= inlineSize env unfolding ->
              body
        _ -> unfolding

-- | Run one pass that does not read the unfoldings.
-- The report takes the given sizes of the program before and after the
-- pass. See 'runPass'.
runProgramPass :: PassEnv -> Pass -> Int -> Int -> Program -> (Program, PassReport)
runProgramPass env pass before after program =
  case pass of
    PassListFusion ->
      let (rewritten, sites) = listFusionProgram primPackage program
       in (rewritten, PassReport (passName pass) (before) (after) (count sites "producers") (passPhase pass) [])
    PassFullLaziness ->
      let (floated, sites) = fullLazinessProgram primPackage home program
       in (floated, PassReport (passName pass) (before) (after) (count sites "floats") (passPhase pass) [])
    PassFloatRootLets ->
      let (floated, sites) = floatRootLetsProgram primPackage home program
       in (floated, PassReport (passName pass) (before) (after) (count sites "floats") (passPhase pass) [])
    PassLiftConstants ->
      let (lifted, constants, sites) = liftConstants primPackage home program
       in ( lifted,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count constants "constants" <> ", " <> count sites "sites",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassUnroll ->
      let (unrolled, report) = unrollProgram primPackage program
       in ( unrolled,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportUnrolledLoops report) "loops" <> ", " <> count (reportUnrollCopies report) "copies",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassLiberateCase ->
      let (liberated, report) = liberateProgram primPackage program
       in (liberated, PassReport (passName pass) before after (count (reportLiberatedLoops report) "loops") (passPhase pass) [])
    PassStateTokens ->
      let (rewritten, report) = stateTokenProgram primPackage program
       in ( rewritten,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportReusedReads report) "reads reused" <> ", " <> count (reportMergedTouches report) "touches merged",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassCse ->
      let (rewritten, report) = cseProgram primPackage program
       in ( rewritten,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportReusedExpressions report) "expressions reused" <> ", " <> count (reportSharedCalls report) "calls shared",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassDemand rewrites ->
      let (rewritten, report) = demandProgram primPackage rewrites program
       in ( rewritten,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportStrictValues report) "strict values" <> ", " <> count (reportStrictLets report) "strict lets" <> ", " <> count (reportStrictArguments report) "strict arguments",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassWorkerWrapper scope sums ->
      let (split, report) = workerWrapperProgram primPackage home scope sums Set.empty program
       in ( split,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportWorkers report) "workers" <> ", " <> count (reportUnboxedParameters report) "unboxed parameters" <> ", " <> count (reportConstructedResults report) "constructed results",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassSuperSpecialise ->
      let (specialised, report) = superSpecialiseProgram home program
       in ( specialised,
            PassReport
              (passName pass)
              (before)
              (after)
              (count (superCopies report) "copies" <> ", " <> count (superCalls report) "calls" <> ", " <> count (superLimits report) "limits")
              (passPhase pass)
              []
          )
    PassSpecialise ->
      let (specialised, report) = specialiseProgram program
       in ( specialised,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportSpecialisedBindings report) "bindings" <> ", " <> count (reportCopies report) "copies" <> ", " <> count (reportRewrittenCalls report) "calls",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassTopSpecialise ->
      let (specialised, report) = specialiseTopProgram primPackage home program
       in ( specialised,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportSpecialisedBindings report) "bindings" <> ", " <> count (reportCopies report) "copies" <> ", " <> count (reportRewrittenCalls report) "calls",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassCallPatterns phase siteLimit ->
      let (specialised, report) = callPatternProgram primPackage phase siteLimit program
       in ( specialised,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportCallPatternLoops report) "loops" <> ", " <> count (reportCallPatternCalls report) "calls" <> ", " <> count (reportCallPatternRounds report) "rounds",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassRecursivePatterns ->
      let (specialised, report) = recursivePatternProgram primPackage home program
       in ( specialised,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportRecursivePatternCopies report) "copies" <> ", " <> count (reportRecursivePatternCalls report) "calls",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassStripImported ->
      let imported = envImported env
          stripped
            | Set.null imported = program
            | otherwise = stripImportedValues primPackage imported program
          removed = length (programDecls program) - length (programDecls stripped)
       in (stripped, PassReport (passName pass) before after (count removed "declarations removed") (passPhase pass) [])
    PassEtaExpand ->
      let (expanded, report) = etaExpandProgram primPackage roots program
       in ( expanded,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (reportExpandedValues report) "values" <> ", " <> count (reportExpandedLocals report) "locals" <> ", " <> count (reportAddedLambdas report) "lambdas added",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
    PassInline policy rounds phase ->
      let config = InlineConfig {inlinePolicy = policy, inlineRoots = roots, inlineImported = envImported env, inlineRounds = rounds, inlinePhase = phase, inlineRemarks = envRemarks env}
          (inlined, _, report) = inlineProgramWith primPackage config (emptyOffers primPackage) Map.empty program
       in (inlined, inlineReport pass before after report)
    PassSimplify phase ->
      let (simplified, report) = simplifyProgram primPackage phase 0 program
       in ( simplified,
            PassReport
              { reportPass = passName pass,
                reportBefore = before,
                reportAfter = after,
                reportDetail = count (simplifyRulesFired report) "rules fired",
                reportPhase = passPhase pass,
                reportRemarks = []
              }
          )
  where
    primPackage = envPrimPackage env
    roots = envRoots env
    home = envHome env
    count n what = T.pack (show n) <> " " <> what

-- | Drop the imports that the program no longer reaches. The passes keep
-- every import and add the imports of the names they bring (see
-- 'Aihc.Fc.Imports.addTupleImports'), so a plan prunes one time, after its
-- last pass. A plan without passes leaves the program as it is.
finishPasses :: [Pass] -> Program -> Program
finishPasses passes program
  | null passes = program
  | otherwise = pruneImports program

-- | Run the passes in order, and collect the report of each.
runPasses :: PassEnv -> [Pass] -> Program -> (Program, [PassReport])
runPasses env passes program0 =
  let (final, reports) = List.foldl' step (startPasses program0, []) passes
   in (canonicalForeignCalls (finishPasses passes (passProgram final)), reverse reports)
  where
    step (state, reports) pass =
      let (state', report) = runPass env pass state
       in (state', report : reports)

-- | Whether a pass can copy the body of a value of another module. Before
-- such a pass, 'graftBeforePass' adds the offered bodies that the
-- program reaches now. See 'Aihc.Fc.Interface.graftMore'.
passCopiesBodies :: Pass -> Bool
passCopiesBodies pass =
  case pass of
    PassInline {} -> True
    PassTopSpecialise -> True
    PassSuperSpecialise -> True
    _ -> False

-- | Add the offered bodies that the program of a state reaches now, when
-- the next pass can copy them. The environment then names the new public
-- values as imported, so that the inliner can remove each one that no
-- call needs.
--
-- The graft that the result keeps names its values, but holds no
-- declaration: the state has the program, and a later pass must not keep
-- the program of an earlier pass in the heap.
--
-- A new value with an @INLINE@ pragma gets its body as its unfolding,
-- when the passes already took the unfoldings. Its body comes from the
-- interface, so it is the body of the source, as the unfolding of a value
-- of the first graft is.
graftBeforePass :: InterfaceIndex -> Pass -> (PassEnv, Grafted, PassState) -> (PassEnv, Grafted, PassState)
graftBeforePass index pass current@(env, grafted, state)
  | not (passCopiesBodies pass) = current
  | Set.null added = current
  | otherwise =
      ( env {envImported = graftedExported grafted'},
        grafted' {graftedProgram = program' {programDecls = []}},
        PassState program' unfoldings' Nothing
      )
  where
    program = passProgram state
    grafted' = graftMore index grafted program
    program' = graftedProgram grafted'
    values p = Set.fromList [valName declaration | DeclVal declaration <- programDecls p]
    added = values program' `Set.difference` values program
    unfoldings' =
      case passUnfoldings state of
        UnfoldingsLater -> UnfoldingsLater
        Unfoldings bodies -> Unfoldings (Map.union bodies (Map.restrictKeys (captureUnfoldings program') added))

-- | 'runPasses' for one module with the interfaces of the modules below
-- it: a graft before each pass that can copy an imported body. The
-- result has the graft of all the passes, for
-- 'Aihc.Fc.Interface.stripInterfaces'. The caller must strip the program,
-- because only the strip prunes the imports.
runGraftedPasses :: PassEnv -> InterfaceIndex -> [Pass] -> Grafted -> (Program, Grafted, [PassReport])
runGraftedPasses env0 index passes grafted0 =
  let (_, finalGrafted, final, reports) = List.foldl' step (env0 {envImported = graftedExported grafted0}, grafted0, startPasses (graftedProgram grafted0), []) passes
   in (canonicalForeignCalls (passProgram final), finalGrafted, reverse reports)
  where
    step (env, grafted, state, reports) pass =
      let (env', grafted', state') = graftBeforePass index pass (env, grafted, state)
          (state'', report) = runGraftedPass index env' pass state'
       in (env', grafted', state'', report : reports)
