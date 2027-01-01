-- | What an optimization level asks for, as a plan.
--
-- A level names a purpose: finish quickly, optimize each module, produce
-- fast code, or produce a small executable. 'optimizationPlan' expands
-- it once, at the command line, into the scope of the build, the System FC
-- passes to run, and the GRIN analyses to run. Everything downstream reads the plan, and no
-- pass reads the level. The level itself still reaches Clang, and it is
-- part of the identity of an installed package.
--
-- See @docs/optimization.md@.
module Aihc.Cli.OptimizationPlan
  ( OptimizationPlan (..),
    optimizationPlan,
    unoptimizedPasses,
    ObjectModel (..),
    parseObjectModel,
    renderObjectModel,
  )
where

import Aihc.Fc qualified as Fc
import Aihc.Native (OptimizationLevel (..))
import Aihc.Tc (DerivingTables (..), allDerivingTables, noDerivingTables)

-- | How a whole-program build evaluates a thunk and applies a closure. Only
-- a plan with 'planGrinPointsTo' reads it, and only a target that uses
-- pointer tags has the enumerated model.
data ObjectModel
  = -- | Each object has the address of its info table, and the program jumps
    -- to the code that the table names.
    IndirectObjects
  | -- | Each object has a tag word, and the program selects a direct call
    -- with it. See "Aihc.Grin.Enumerate".
    EnumeratedObjects
  deriving (Bounded, Enum, Eq, Show)

-- | The name of an object model on the command line.
renderObjectModel :: ObjectModel -> String
renderObjectModel model =
  case model of
    IndirectObjects -> "indirect"
    EnumeratedObjects -> "enumerated"

parseObjectModel :: String -> Either String ObjectModel
parseObjectModel name =
  maybe (Left ("unknown object model " <> show name <> ", use indirect or enumerated")) Right $
    lookup name [(renderObjectModel model, model) | model <- [minBound .. maxBound]]

data OptimizationPlan = OptimizationPlan
  { -- | Whether the modules of the program stop at System FC, to be
    -- merged and compiled once as one program.
    planWholeProgram :: !Bool,
    -- | The System FC passes, in order. They run on each module at a
    -- per-module scope, and on the merged program at a whole-program
    -- scope.
    planPasses :: ![Fc.Pass],
    -- | The derived instances that the type checker writes as tables. All
    -- other derived instances have code of their own. See
    -- 'DerivingTables'.
    planDerivingTables :: !DerivingTables,
    -- | Whether the whole program gets the heap points-to analysis of GRIN
    -- and the rewrites that its result permits.
    planGrinPointsTo :: !Bool,
    -- | Return constructors in registers. The whole-program GRIN must have
    -- the enumerated eval and apply.
    planGrinNodeResults :: !Bool,
    -- | Whether each module publishes its optimizer interface, and reads
    -- the interfaces of the modules it imports. Only a plan that
    -- optimizes each module on its own has a use for them: a
    -- whole-program plan already sees every module, and a plan without
    -- passes copies nothing. @-O0@ does not use them, see
    -- 'optimizationPlan'. See "Aihc.Fc.Interface".
    planModuleInterfaces :: !Bool
  }
  deriving (Eq, Show)

-- | The plan of a level, under the @--lto@ flag.
--
-- @-O0@ runs one round of the quick inliner in the last phase. The round
-- copies only a site that does not make the program larger. Its walk
-- also folds constants, selects the methods of known dictionaries, and
-- fires each rule. One round is one walk of each body, so it costs
-- little. See 'Fc.quickPolicy'. The round sees the module only, because
-- @-O0@ reads no optimizer interfaces. An interface holds the bodies of
-- small values. With interfaces, a change to such a body changes the
-- interface, and each importer compiles again. GHC also reads no
-- unfoldings at @-O0@. @-Os@ runs the shrinking inliner, the
-- specialization of top-level values, and the demand pass for loop
-- arguments. @-O1@ and @-O2@ share their initial shrinking passes with
-- @-Os@.
-- The growing inliner exposes calls before specialization in phase 2.
-- Eta expansion runs before the inliner, so
-- that a value it turns into a function is a saturated call for the
-- inliner to take, and again after it, because a call of a class method
-- hides the arity of the method until the selection is inlined. One
-- simplifying walk then reduces the applications and casts the second
-- expansion leaves behind. The state token pass and the common
-- subexpression pass then remove redundant reads, @touch#@ calls and
-- calculations, and constant lifting shares closed constructors.
--
-- @-O2@ and @-Os@ compile the whole program; @--lto@ asks for the same
-- scope at the other levels without changing their passes. @-O2@ and @-Os@
-- also run the heap points-to analysis of GRIN on the whole program. Each of
-- its rewrites removes code or replaces a runtime dispatch with a direct
-- jump, so it serves a small executable as well as a fast one. @-O2@
-- adds 'superSpecialisation', which makes copies of functions for known
-- dictionaries and function arguments. Only @-O2@ returns constructors in
-- registers. A function can then have two versions, which makes the text 1%
-- to 9% larger.
--
-- @-O1@ does not run the super-specialisation. Each module makes its own
-- copies, also of the values that it copies from the interfaces of its
-- imports. On the compile of the local packages of aihc, the copies made
-- 40% more code. That compile then used 31% more instructions, and the
-- compiler that the copies gave was only 4% faster.
--
-- A whole-program plan gives its passes the program as the desugarer
-- made it. No module runs a pass first. Nothing states this condition,
-- and nothing checks it.
--
-- A module scope is wanted at @-O2@ also. Its passes must not interfere
-- with the passes of the whole-program scope. The present passes do
-- interfere. One test gave each module the @-O1@ passes before the
-- merge. On all 34,811 modules of the @aihc-parser-stackage@ corpus,
-- that test cost 32.8% more cycles and 52.0% more allocation, and gave
-- 14.6% less text. The optimizer interfaces are not the cause. The same
-- test without them cost 35.7% more cycles.
--
-- Three passes commit a choice in each module, and each one fires
-- approximately ten times more often on 872 small scopes than on one
-- large scope. Full laziness floats 22,756 values against 2,709. The
-- worker and wrapper split makes 3,796 workers against 342. Constant
-- lifting makes 7,456 constants against 569. The whole-program scope
-- cannot undo these choices. For example, a wrapper gets an @INLINE@
-- pragma, and 'Fc.PassWorkerWrapper' splits only a function that has no
-- pragma. Thus the rules fire 895 times against 3,931, and the
-- points-to analysis of GRIN proves 721 single-entry thunks against
-- 1,667.
--
-- Thus a module scope at @-O2@ must give facts and must commit nothing.
-- Examples of such facts are the arity, the strictness, the result
-- shape, and the divergence of each exported value.
optimizationPlan :: Bool -> OptimizationLevel -> OptimizationPlan
optimizationPlan lto level =
  case level of
    O0 -> plan {planWholeProgram = lto, planPasses = unoptimizedPasses, planDerivingTables = allDerivingTables}
    O1 -> withInterfaces plan {planWholeProgram = lto, planPasses = shrink <> specialise <> split <> grow, planDerivingTables = largeTables}
    O2 -> withInterfaces plan {planWholeProgram = True, planPasses = superSpecialisation (shrink <> evaluate <> specialise <> reduce <> split <> grow), planGrinPointsTo = True, planGrinNodeResults = True}
    Os -> withInterfaces plan {planWholeProgram = True, planPasses = shrink <> evaluate <> specialiseSmall <> finish, planGrinPointsTo = True}
  where
    plan = OptimizationPlan {planWholeProgram = False, planPasses = [], planDerivingTables = noDerivingTables, planGrinPointsTo = False, planGrinNodeResults = False, planModuleInterfaces = False}
    -- The interfaces serve the plans that optimize each module on its
    -- own. A whole-program plan sees every module already, and a plan
    -- without passes copies nothing. @-O0@ does not use them.
    withInterfaces current = current {planModuleInterfaces = not (planWholeProgram current) && not (null (planPasses current))}
    -- The derived instances of a datatype with many fields are tables.
    largeTables = DerivingTables {derivingTablesCompare = Just 200, derivingTablesShow = Just 50}
    -- The phases count down from 2 to 0.
    -- Phase 2 keeps producer rules active until specialization finishes.
    -- The root lets move before each inliner group, so that a parser such
    -- as @p = let y = ... in (Λb. λs .... ) ▷ co@ is a function that the
    -- inliner can copy. The specialization and the inliner make new roots.
    shrink = [Fc.PassFloatRootLets, Fc.PassListFusion, Fc.PassEtaExpand, Fc.PassSpecialise, Fc.PassInline Fc.shrinkPolicy rounds 2]
    -- The early demand pass runs at @-O2@ and @-Os@ only. At @-O1@, the
    -- demand pass of 'grow' makes the cases of the strict lets.
    evaluate = [Fc.PassDemand Fc.StrictLetsOnly]
    -- First expose dictionary calls while producer rules remain active.
    -- Specialize before the final fusion and worker/wrapper passes.
    specialise = [Fc.PassFloatRootLets, Fc.PassInline growing rounds 2, Fc.PassTopSpecialise]
    -- The specialised copies get a second shrinking inliner and a second
    -- demand pass at @-O2@ only. At @-O1@, the inliner in phase 1 does
    -- the same work a little later. Without this group, the self-compile
    -- of aihc allocated 6% less, and the compiler that it made had the
    -- same speed and the same size.
    reduce = [Fc.PassInline Fc.shrinkPolicy rounds 2, Fc.PassDemand Fc.StrictLetsOnly]
    -- The wrappers are small INLINE values, which the growing inliner
    -- copies at each call. The shrinking inliner would keep them as calls,
    -- so -Os does not split. A worker body is new, and the growing
    -- inliner does not walk a body that calls no candidate, so a
    -- simplifying walk in the phase of the growing inliner follows.
    split = [Fc.PassWorkerWrapper Fc.SplitAllFunctions Fc.KeepSumResults, Fc.PassSimplify 1]
    -- The growing inliner makes new local loops, such as a fused take of
    -- an iterate, whose counter is still boxed. The eta expansion gives
    -- such a loop all its lambdas, the local split then takes the box
    -- off, and the simplifying walk reduces the copies of the wrapper at
    -- the calls. The late split also splits each top-level INLINE value
    -- that the growing inliner did not copy at all its calls, because a
    -- large one is only a candidate. One round of the growing inliner in
    -- phase 0 copies its wrapper at those calls, and also copies the
    -- values whose INLINE pragma names phase 0, which no earlier pass may
    -- copy; a strict let that such a copy exposes gets its case from the
    -- demand pass that follows. This pass also evaluates strict arguments
    -- with local value references. Call-pattern specialisation then copies
    -- the loops whose calls give a constructor in a position that the
    -- worker/wrapper split left boxed, because the loop does not always
    -- evaluate it. Its simplifying walks copy a local function at a call
    -- that the copy of a loop gives a constructor, within the site limit
    -- of the growing policy. A local split after the last round of the
    -- growing inliner splits the local functions that this round made,
    -- such as a fold whose result is a strict pair. The growing inliner
    -- in phase 0 is the last pass that copies the values of other
    -- modules, so their copies go away directly after it.
    grow = [Fc.PassFloatRootLets, Fc.PassSpecialise, Fc.PassInline growing rounds 1, Fc.PassEtaExpand, Fc.PassWorkerWrapper Fc.SplitLateFunctions sumResults, Fc.PassInline lastGrowing 1 0, Fc.PassStripImported] <> lateEta <> [Fc.PassWorkerWrapper Fc.SplitLocalFunctions sumResults, Fc.PassDemand Fc.StrictLetsAndArguments, Fc.PassUnroll, Fc.PassSimplify 0] <> liberate <> [Fc.PassCallPatterns 0 (Fc.policySiteLimit Fc.growPolicy), Fc.PassStateTokens, Fc.PassCse, Fc.PassFullLaziness, Fc.PassLiftConstants]
    -- The inliner in phase 0 copies values such as 'unstream' of 'text',
    -- whose loop returns an @ST@ action at each step. At @-O2@, the eta
    -- expansion gives such a loop the state token, so that a step makes no
    -- closure. The local split must see the new lambdas.
    lateEta = [Fc.PassEtaExpand | level == O2]
    -- A loop that evaluates a free variable at each step evaluates it only
    -- in its first step. The copies of the loops make the code larger. The
    -- simplifying walk removes the cases in the copies.
    liberate = concat [[Fc.PassLiberateCase, Fc.PassSimplify 0] | level == O2]
    -- The workers return a result such as a 'Maybe' as an unboxed sum at
    -- @-O2@ only. At @-O1@, the self-compile of aihc allocated 0.7% more,
    -- and the compiler that it made allocated only 1.2% less.
    sumResults = case level of
      O2 -> Fc.SplitSumResults
      _ -> Fc.KeepSumResults
    -- The specialization of -Os. A specialized copy replaces the calls
    -- that give a known dictionary, and the shrinking inliner then
    -- removes the dictionary selections in it. On the -Os benchmarks this
    -- made the executables smaller, because the general value and the
    -- dictionaries that the calls made often go away.
    specialiseSmall = [Fc.PassTopSpecialise, Fc.PassInline Fc.shrinkPolicy rounds 2]
    -- The shrinking inliner runs again in phases 1 and 0, so that a value
    -- whose INLINE pragma names a later phase, such as 'unsafeIndex' of
    -- 'vector', is a candidate. The demand pass evaluates the strict
    -- arguments of loop steps only. An accumulator that a loop step gives
    -- lazily makes a chain of thunks. The evaluation of all strict
    -- arguments made the -Os executables approximately 9% larger.
    finish = [Fc.PassInline Fc.shrinkPolicy rounds 1, Fc.PassInline Fc.shrinkPolicy rounds 0, Fc.PassEtaExpand, Fc.PassDemand Fc.StrictLetsAndLoopArguments, Fc.PassSimplify 0, Fc.PassStateTokens, Fc.PassCse, Fc.PassFullLaziness, Fc.PassLiftConstants]
    -- At @-O2@, the last growing inliner also takes the deeper callees of
    -- a copy, because no later pass can copy them. Without this, the
    -- larger limit of the policy made a loop that counts the elements of
    -- a vector run 48% more instructions. At @-O1@, the self-compile of
    -- aihc allocated 0.4% more with the deeper callees.
    growing = case level of
      O2 -> Fc.largeGrowPolicy
      _ -> Fc.growPolicy
    lastGrowing = growing {Fc.policyDeepCandidates = level == O2}
    -- The largest number of rounds of an inliner pass. At @-O1@, the later
    -- passes do most of the work of a third and a fourth round.
    rounds = case level of
      O1 -> 2
      _ -> 4

-- | The System FC passes of @-O0@. A per-module plan also gives them to a
-- module that has @-O0@ in its options.
unoptimizedPasses :: [Fc.Pass]
unoptimizedPasses = [Fc.PassInline Fc.quickPolicy 1 0]

-- | The super-specialisation of @-O2@. It runs after the first shrinking
-- inliner and before the first demand analysis. The passes at the end
-- clean up after it: the specialised copies expose new strict calls, so
-- demand analysis runs again, and sharing is restored after it.
--
-- It runs a second time after the first growing inliner, before the
-- specialisation of the top-level values. The growing inliner copies
-- wrappers such as @differenceWith f@ of @containers@, which give a new
-- lambda to a function such as @differenceWithKey@. The first run cannot see
-- these calls. In the breadth-first queries of @fgl@, each graph
-- decomposition called @differenceWithKey@ with an unknown function, which
-- boxed each key and returned a 'Just' that the caller took apart.
--
-- The copies of 'Fc.PassRecursivePatterns' come before the last demand
-- analysis, so the demand analysis and the simplifying walk also clean them.
superSpecialisation :: [Fc.Pass] -> [Fc.Pass]
superSpecialisation passes = insert passes <> [Fc.PassRecursivePatterns, Fc.PassDemand Fc.StrictLetsAndArguments, Fc.PassSimplify 0, Fc.PassCse, Fc.PassFullLaziness, Fc.PassLiftConstants]
  where
    insert (pass@(Fc.PassDemand _) : rest) = Fc.PassSuperSpecialise : Fc.PassSpecialise : Fc.PassInline Fc.shrinkPolicy 2 2 : pass : again rest
    insert (pass : rest) = pass : insert rest
    insert [] = []
    again (pass@Fc.PassTopSpecialise : rest) = Fc.PassSuperSpecialise : pass : rest
    again (pass : rest) = pass : again rest
    again [] = []
