{-# LANGUAGE OverloadedStrings #-}

-- | Inline the value declarations of one System FC program.
--
-- The inliner walks the value declarations from the leaves of the call
-- graph to the roots, as the non-recursive inliner of MLton does. At each
-- use of a non-recursive value it decides the site from the body of the
-- value and the arguments at the site, as GHC's @callSiteInline@ decides
-- from an unfolding, and when the policy accepts the site it puts a copy
-- of the body in place and simplifies the copy once with
-- "Aihc.Fc.Simplify". No copy is made for a rejected site, and no copy is
-- thrown away. A value that nothing uses after this is dropped when the
-- program does not need to keep it.
--
-- Every decision is local. A site is accepted from the callee, the
-- arguments at the site, and the value the site sits in; nothing depends
-- on what the walk did to any other value. The 'InlinePolicy' names the
-- limits, and the program as a whole has no budget: each accepted site
-- adds at most the callee limit, each value grows at most to its own
-- multiple, the sites that are free of that multiple share a second
-- multiple of the value, each cycle retains a loop breaker, and the
-- rounds are counted, so the growth of the program is bounded by
-- construction.
--
-- The desugarer already gives each dictionary method its own top-level
-- worker, so a dictionary is a small constructor application and a class
-- method applied to a known dictionary reduces to a direct call.
module Aihc.Fc.Inline
  ( InlinePolicy (..),
    shrinkPolicy,
    quickPolicy,
    growPolicy,
    largeGrowPolicy,
    InlineConfig (..),
    InlineReport (..),
    inlineProgramWith,
  )
where

import Aihc.Fc.CallArity (Use, localCredits, topCallAritiesFrom, topUses)
import Aihc.Fc.Demand (Signatures, evaluateSignatures, topLevelStrictness)
import Aihc.Fc.Diverge (Diverging, divergingValues)
import Aihc.Fc.Fold (hasLiteralPrimitiveCall)
import Aihc.Fc.Name
import Aihc.Fc.Offers (OfferedValue (..), Offers (..), completeProgram, expandWrappersWith, isDictionaryApplication, isDictionaryFunction, offeredDiverging)
import Aihc.Fc.Remark (InlineReason (..), Reason (..), Remarks)
import Aihc.Fc.Rules (RuleTable, ruleActiveIn, ruleTable)
import Aihc.Fc.Simplify
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.Traverse (foldlSubexpressions, mapSubexpressions)
import Aihc.Fc.TypeOf (TypeEnv, evaluateTypeEnv, typeEnvFromProgram, unionTypeEnv)
import Aihc.Fc.Views (castedSpine, collectSpine, exprMentionsAny, exprValueNames, functionArity, isConstructorName, maxLocalUnique)
import Aihc.Resolve (PackageId)
import Aihc.Util.Occurrences qualified as Occurrences
import Aihc.Util.Parallel (evaluateBefore, evaluateWhenReady, parallelMap)
import Control.DeepSeq (NFData (..), force)
import Control.Monad (guard, mfilter)
import Control.Monad.Trans.State.Strict (State, runState)
import Data.Foldable (fold)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | How the inliner decides at a use site. Every knob is a local limit:
-- on the callee, on the site, or on the value the site sits in.
data InlinePolicy = InlinePolicy
  { -- | The name the pass reports show.
    policyName :: !Text,
    -- | The largest body that is a candidate. A larger value is never
    -- copied, whatever the site. A value that is copied at every use and
    -- goes away is copied whatever its size.
    policyCalleeLimit :: !Int,
    -- | The largest growth one site may cause, after discounts. Zero
    -- takes a site only when the program does not grow.
    policySiteLimit :: !Int,
    -- | The discount one function argument of a call site takes off the
    -- growth of inlining it: a closure that is not allocated and a call
    -- that is direct, which no size of the result shows.
    policyFunctionArgumentDiscount :: !Int,
    -- | How far one top-level value may grow in the pass, as a percentage
    -- of its size when the pass began.
    policyValueGrowth :: !Int,
    -- | Nodes every value may grow by in the pass whatever its size, so
    -- that a small value can still take one useful copy.
    policyValueSlack :: !Int,
    -- | The largest growth a site of an @INLINE@ value within the callee
    -- limit may cause without a charge to the allowance of the value it
    -- lands in. A wrapper such as @(.)@ or @>>@ costs a few nodes, and
    -- such a copy must not starve the other sites of the value. A larger
    -- requested copy is decided like a measured site: the pragma makes
    -- the value a candidate whatever its size, and the growth then bounds
    -- the value as it bounds any other copy. Zero lets a requested copy
    -- go free only when the program does not grow.
    policyRequestedSiteLimit :: !Int,
    -- | The largest growth a site of an @INLINE@ value may cause without
    -- a charge to the allowance when it gives a projection, such as
    -- @const@, to a parameter that the callee calls. The callee limit does
    -- not apply. Such a copy has no thunk where the callee calls the
    -- parameter lazily. The allowance of the free sites also bounds the
    -- copy.
    policyProjectionSiteLimit :: !Int,
    -- | The largest growth a strong reducing site of an @INLINE@ value
    -- may cause without a charge to the allowance of the value it lands
    -- in, with the copies inside it. A site reduces strongly when it gives
    -- a constructor application or a known top-level value to a parameter
    -- that the callee scrutinises. The callee limit does not apply. Zero
    -- lets such a copy go free only when the program does not grow.
    policyReducingSiteLimit :: !Int,
    -- | How far the sites that are free of the allowance may grow one
    -- top-level value in the pass, as a percentage of its size when the
    -- pass began. A free site that does not fit is decided like a
    -- measured site.
    policyExemptGrowth :: !Int,
    -- | Nodes every value may grow by at the free sites in the pass
    -- whatever its size.
    policyExemptSlack :: !Int,
    -- | Whether the pass walks the copies of the values of other modules
    -- too. Such a copy is not code of the module, and the passes remove
    -- it at the end. Its walk only makes the body that a site copies
    -- better, in the same round or in a later pass.
    policyWalkImported :: !Bool,
    -- | Whether a walk can copy an offered body that the program does
    -- not declare. See "Aihc.Fc.Offers". Without it, a site copies only
    -- the bodies that the graft gave.
    policyOfferedBodies :: !Bool,
    -- | Whether the callees of a copy are candidates at each depth. See
    -- 'decideValue'. Without it, only the references of a value and
    -- their callees are candidates.
    policyDeepCandidates :: !Bool,
    -- | Whether the pass first puts each closed dictionary application at
    -- its uses. See 'expandDictionaries'. Without it, the program keeps one
    -- shared value for each such dictionary.
    policyExpandDictionaries :: !Bool
  }
  deriving (Eq, Show)

-- | Accept a site only when the program does not grow.
-- Limit candidate bodies to avoid repeated work on large rejected copies.
-- A removable value still bypasses this limit when its copies replace it.
-- The limit of 80 matches the grow policy. With deferred case alternatives,
-- it reduced the snappy-roundtrip shrink pass from 391 seconds to 9 seconds.
shrinkPolicy :: InlinePolicy
shrinkPolicy =
  InlinePolicy
    { policyName = "shrink",
      policyCalleeLimit = 80,
      policySiteLimit = 0,
      policyFunctionArgumentDiscount = 0,
      policyValueGrowth = 0,
      policyValueSlack = 0,
      policyRequestedSiteLimit = 0,
      policyProjectionSiteLimit = 0,
      policyReducingSiteLimit = 0,
      policyExemptGrowth = 0,
      policyExemptSlack = 0,
      policyWalkImported = True,
      policyOfferedBodies = True,
      policyDeepCandidates = False,
      policyExpandDictionaries = True
    }

-- | The shrinking policy without a walk of the copies of the values of
-- other modules. A site copies the body that the interface gives, and
-- only a body that the graft gave.
--
-- The plan of @-O0@ runs one round of this policy. In the base library,
-- the walk of the imported copies took a quarter of the time of the
-- pass. Without it, the core libraries compiled 8% faster, and the run
-- time of the benchmarks did not change. A later pass is not there to
-- use a better copy, so the walk gives little at @-O0@. The plans that
-- run more passes keep the walk: at @-O1@, the base library did not
-- compile faster without it.
--
-- The policy also keeps the shared value of each closed dictionary. No later
-- pass of @-O0@ makes a specialized copy for a dictionary or lifts a
-- constant. Thus a copy of the application at each use only makes more code,
-- and the program builds the dictionary again at each use.
quickPolicy :: InlinePolicy
quickPolicy =
  shrinkPolicy
    { policyName = "quick",
      policyWalkImported = False,
      policyOfferedBodies = False,
      policyExpandDictionaries = False
    }

-- | Accept a site that makes the program larger, within the limits.
--
-- The discount is the smallest that takes the wrappers of the IO monad;
-- a larger one takes no more of them, because the growth of such a
-- wrapper is a few nodes either way. A value may double, plus the slack
-- that lets a value of a few nodes take one copy.
--
-- A small @INLINE@ value whose copy costs a few nodes is copied at each
-- site whatever the allowance, as GHC does. Without that, the wrappers of
-- the IO monad and function composition stay calls in a large value that
-- other sites filled first. A larger copy of an @INLINE@ value charges
-- the allowance like any other: the @text@ package marks @==@ on @Text@
-- @INLINE@, and a parser compared text at eighteen thousand sites, so
-- copies that were free of the allowance made its program six times
-- larger and the compile ran out of memory. A large @INLINE@ value is
-- only a candidate: @text@ marks large functions @INLINE@ too, and to
-- copy them at every call made its example two and a half times larger.
--
-- A reducing site gives a known constructor to a parameter that the
-- callee scrutinises, and is free of the allowance within a site limit.
-- The reducing site limit of a strong reducing site of an @INLINE@ value
-- is the smallest round
-- number that takes the step of SHA-256 in the @SHA@ package: an @INLINE@
-- value that the block function calls sixty-four times in a chain, each
-- copy about 250 nodes with the arithmetic inside it. The copies took the
-- @sha-digest@ benchmark from 58 ms to 29 ms and its allocation from
-- 226 MB to 59 MB.
--
-- The free sites of one value share an allowance of their own: the size
-- of the value, plus a slack that holds a few large reducing copies.
-- Without it, a free copy was free with all the copies inside it. The
-- parsers of the aihc self-compile, chains of @INLINE@ binds of
-- @megaparsec@ and @StateT@ that each get a known continuation, took
-- seventy percent of the growth of the first growing pass in this way.
-- A half of the size and a slack of 256 made the parser benchmark run 2%
-- more instructions, and a quarter of the size of a large value made
-- @sha-digest@ allocate 2.7 times as much.
growPolicy :: InlinePolicy
growPolicy =
  InlinePolicy
    { policyName = "grow",
      policyCalleeLimit = 80,
      policySiteLimit = 100,
      policyFunctionArgumentDiscount = 6,
      policyValueGrowth = 100,
      policyValueSlack = 20,
      policyRequestedSiteLimit = 150,
      policyProjectionSiteLimit = 1000,
      policyReducingSiteLimit = 256,
      policyExemptGrowth = 100,
      policyExemptSlack = 1024,
      policyWalkImported = True,
      policyOfferedBodies = True,
      policyDeepCandidates = False,
      policyExpandDictionaries = True
    }

-- | The growing policy of @-O2@, with a larger reducing site limit.
--
-- The functions of the @vector@ package that write a stream to a vector
-- are large @INLINE@ values. The inliner first copies other values into
-- their specialised versions. A copy of such a version in a loop then
-- grows the loop by 230 to 430 nodes. With the limit of 'growPolicy', the
-- loop kept the call, and the call ran an unknown step function for each
-- element. With the larger limit, a loop that smooths a vector of
-- doubles ran up to nine times fewer instructions.
--
-- @-O1@ keeps the smaller limit, because such loops did not get faster
-- there.
largeGrowPolicy :: InlinePolicy
largeGrowPolicy = growPolicy {policyReducingSiteLimit = 450}

data InlineConfig = InlineConfig
  { inlinePolicy :: !InlinePolicy,
    -- | The values the program must keep. 'Nothing' keeps every public
    -- value. A root that the program does not declare has no effect.
    inlineRoots :: !(Maybe [Name]),
    -- | The public values that are copies of the values of other modules.
    -- They stay public for the decisions of a site, but the pass removes
    -- one that no kept value reaches.
    inlineImported :: !(Set Name),
    -- | The largest number of walks over the program.
    inlineRounds :: !Int,
    -- | The phase the pass runs in, which decides the rules that fire.
    inlinePhase :: !Int,
    -- | Whether the pass records a remark for each site that it decides.
    -- The remarks do not change the program that the pass makes.
    inlineRemarks :: !Bool
  }
  deriving (Eq, Show)

-- | What one run of the inliner did.
data InlineReport = InlineReport
  { reportInlinedSites :: !Int,
    reportDroppedValues :: !Int,
    reportRulesFired :: !Int,
    -- | The remarks of the pass, when the configuration asks for them.
    reportInlineRemarks :: Remarks
  }
  deriving (Eq, Show)

-- | Inline the values of a program, with the stable unfoldings of the
-- @INLINE@ values. A site of a value with a stable unfolding gets a copy
-- of the unfolding, and not of the current body. The body is the code of
-- the calls that stay, and the passes optimize it as any other body. The
-- unfolding is the body before the first pass that can make the program
-- larger (see 'Aihc.Fc.Pass.Unfoldings'). A copy of the small unfolding
-- is thus the copy that the source asked for, and the copies that went
-- into the body do not make each site larger.
--
-- The result has the unfoldings of the values that stay, with the same
-- expansions as the bodies.
--
-- The offers are the offered bodies of the modules below the program. A
-- walk can copy such a body when a site names it, also when the program
-- does not declare it. See "Aihc.Fc.Offers".
-- The result has each declaration and each import that these copies
-- need.
inlineProgramWith :: PackageId -> InlineConfig -> Offers -> Map Name Expr -> Program -> (Program, Map Name Expr, InlineReport)
inlineProgramWith primPackage config offers unfoldings program =
  let env = typeEnvFromProgram primPackage program
      expandsDictionaries = policyExpandDictionaries (inlinePolicy config)
      dictionaryExpanded = (if expandsDictionaries then expandDictionaries else id) (programDecls program)
      (lifted, supply1) = expandConstructorWrappers (maxLocalUnique program + 1) dictionaryExpanded
      (expandedUnfoldings, supply0) = runState (traverse (expandWrappersIn lifted . (if expandsDictionaries then expandDictionariesIn (programDecls program) else id)) unfoldings) supply1
      state0 = initialInliner config env offers lifted expandedUnfoldings supply0
      final = runRounds config (inlineRounds config) state0
      decls = rebuildDecls lifted final
      result =
        complete
          (tidyProgram program {programDecls = decls})
      -- Only a pass that takes offered bodies can bring a new name.
      complete
        | policyOfferedBodies (inlinePolicy config) = completeProgram offers changed
        | otherwise = id
      -- The program has an import for each name of its own declarations.
      -- Thus only a body that is not the body of the program can bring a
      -- name. The passes keep the object of a body that does not change.
      changed decl =
        case decl of
          DeclVal declaration
            | Just before <- Map.lookup (valName declaration) (inDecls final) -> not (sameObject (valBody before) (valBody declaration))
          _ -> False
      report =
        InlineReport
          { reportInlinedSites = inSites final,
            reportDroppedValues = length lifted - length decls,
            reportRulesFired = inRulesFired final,
            reportInlineRemarks = if inlineRemarks config then inlineRemarkSet config final else mempty
          }
   in (result, Map.restrictKeys (inUnfoldings final) (Map.keysSet (inBodies final)), report)

-- | Put the body of each constructor wrapper at its uses.
--
-- The desugarer gives each constructor that needs a wrapper one @$W@
-- function, so that code without the optimizer has one copy of the code
-- that evaluates the strict fields. The optimizer instead decides from the
-- construction at each use, as GHC does with its wrappers. Thus the inliner
-- first puts a copy of the wrapper body at each use. Each copy gets fresh
-- binders, from the given unique on. The result has the next free unique.
-- A wrapper body names no other wrapper, so one step expands all uses.
expandConstructorWrappers :: Int -> [Decl] -> ([Decl], Int)
expandConstructorWrappers supply0 decls
  | Map.null (constructorWrappers decls) = (decls, supply0)
  | otherwise = runState (mapM expand decls) supply0
  where
    substitute = expandWrappersIn decls
    wrappers = Map.keysSet (constructorWrappers decls)
    expand decl =
      case decl of
        DeclVal declaration
          | isConstructorWrapperName (valName declaration) -> pure decl
          -- A declaration without a use keeps its object.
          | not (exprMentionsAny wrappers (valBody declaration)) -> pure decl
          | otherwise -> (\body -> DeclVal declaration {valBody = body}) <$> substitute (valBody declaration)
        DeclRule rule -> (\lhs rhs -> DeclRule rule {ruleLhs = lhs, ruleRhs = rhs}) <$> substitute (ruleLhs rule) <*> substitute (ruleRhs rule)
        _ -> pure decl

-- | The bodies of the constructor wrappers of the declarations.
constructorWrappers :: [Decl] -> Map Name Expr
constructorWrappers decls =
  Map.fromList
    [ (valName declaration, valBody declaration)
    | DeclVal declaration <- decls,
      isConstructorWrapperName (valName declaration)
    ]

-- | Put a fresh copy of the body of each constructor wrapper of the
-- declarations at its uses in an expression.
expandWrappersIn :: [Decl] -> Expr -> State Int Expr
expandWrappersIn decls = expandWrappersWith (`Map.lookup` wrappers)
  where
    wrappers = constructorWrappers decls

-- | Put the body of each @INLINE@ dictionary application value at its uses.
--
-- The desugarer gives each closed dictionary application of a module a
-- private @INLINE@ top-level value, so that code without the optimizer
-- builds the dictionary once. A value has no arguments, so no call
-- decides a copy of it, and this step copies it at each use instead. The optimizer instead decides from the application
-- at each use: a case on it selects a method, and a specializer keys a
-- copy on it. GHC treats a dictionary function application the same way.
-- Thus the inliner first puts the application back at each use, and the
-- value goes away. A later pass that lifts constants can share the
-- applications that stay.
expandDictionaries :: [Decl] -> [Decl]
expandDictionaries decls
  | Map.null dictionaries = decls
  | otherwise = mapMaybe expand decls
  where
    dictionaries = dictionaryValues decls
    dictionaryNames = Map.keysSet dictionaries
    substitute = expandDictionariesIn decls
    expand decl =
      case decl of
        DeclVal declaration
          | Map.member (valName declaration) dictionaries -> Nothing
          -- A declaration without a use keeps its object.
          | not (exprMentionsAny dictionaryNames (valBody declaration)) -> Just decl
          | otherwise -> Just (DeclVal declaration {valBody = substitute (valBody declaration)})
        DeclRule rule -> Just (DeclRule rule {ruleLhs = substitute (ruleLhs rule), ruleRhs = substitute (ruleRhs rule)})
        _ -> Just decl

-- | The @INLINE@ dictionary application values of the declarations, see
-- 'expandDictionaries'.
dictionaryValues :: [Decl] -> Map Name Expr
dictionaryValues decls =
  Map.fromList
    [ (valName declaration, valBody declaration)
    | DeclVal declaration <- decls,
      isDictionaryApplication declaration
    ]

-- | Put the application of each @INLINE@ dictionary application value of
-- the declarations at its uses in an expression.
expandDictionariesIn :: [Decl] -> Expr -> Expr
expandDictionariesIn decls = substitute
  where
    dictionaries = dictionaryValues decls
    -- A body names the values of its sub-dictionaries. The application is
    -- closed, so the chain ends at globals, and each body expands once.
    expanded = Map.map substitute dictionaries
    substitute expression =
      case expression of
        ExVar name -> Map.findWithDefault expression name expanded
        _ -> mapSubexpressions substitute expression

-- * Driver

-- | Strict metadata prevents cache entries from retaining earlier inliner states.
data CandidateVersion = CandidateVersion !Int !CandidateSites !Bool !Bool
  deriving (Eq)

-- | Inputs and state changes of a visit that left the body unchanged.
-- Body versions replace expression comparisons. Dependencies include candidate
-- bodies, known values, and rule results. Rules stay fixed throughout the pass.
-- A cache hit preserves counters and the fresh-name supply.
data StableVisit = StableVisit
  { visitCandidates :: !(Map Name CandidateVersion),
    -- | What the visit saw for each reference: the known version, the
    -- arity, and the divergence, or 'Nothing' where there was none. Each
    -- map has the shape of the references, so a lookup builds it.
    visitKnown :: !(Map Name (Maybe Int)),
    visitArities :: !(Map Name (Maybe Int)),
    visitDiverging :: !(Map Name (Maybe Int)),
    visitCredit :: !Int,
    visitAllowance :: !Int,
    visitExemptAllowance :: !Int,
    -- | What the visit took from the allowance of the free sites.
    visitExemptPaid :: !Int,
    visitSupply :: !Int,
    visitSites :: !Int,
    visitRules :: !Int,
    visitExempt :: !Int
  }

data Inliner = Inliner
  { inEnv :: !TypeEnv,
    -- | The offered bodies of the modules below the program.
    inOffers :: !Offers,
    -- | The environment of a walk that can copy an offered body: the
    -- environment of the program, with the facts of the interfaces for
    -- the names that such a copy brings.
    inOfferEnv :: TypeEnv,
    inDecls :: !(Map Name ValDecl),
    inBodies :: !(Map Name Expr),
    inVersions :: !(Map Name Int),
    inVisits :: !(Map Name StableVisit),
    inRuleRefs :: !(MonoidMap Name (Set Name)),
    -- | The uses of each top-level value in each body.
    inBodyUses :: !(MonoidMap Name (MonoidMap Name (Sum Int))),
    -- | The calls in each body use the arities at the start of the round.
    inBodyCalls :: !(MonoidMap Name (MonoidMap Name (Sum Int))),
    -- | The current arity of each body.
    inBodyArities :: !(Map Name Int),
    -- | The size and guidance of each current body.
    inGuidance :: !(Map Name Guidance),
    -- | The current bodies that are known constructor applications.
    inKnown :: !(Map Name Expr),
    -- | The values each body references.
    inRefs :: !(MonoidMap Name (Set Name)),
    -- | The bodies that reference each value.
    inUsers :: !(MonoidMap Name (Set Name)),
    -- | The size each value may grow to in this pass: its size when the
    -- pass began, grown by the policy's percentage and slack.
    inLimits :: !(Map Name Int),
    -- | The growth that the free sites may still give each value in
    -- this pass. See 'policyExemptGrowth'.
    inExemptAllowances :: !(Map Name Int),
    -- | How often each top-level value occurs in the bodies at the start
    -- of the round. The walks of a round do not change the counts, and
    -- 'dropUnused' counts again at the end of the round. Thus the class
    -- of a candidate does not depend on the other walks of the round.
    inCounts :: !(MonoidMap Name (Sum Int)),
    -- | How many of these occurrences are calls that give the value
    -- every parameter, by the arities below.
    inCalls :: !(MonoidMap Name (Sum Int)),
    -- | The arity of each value at the start of the round. The call
    -- counts are kept by it, so that they stay comparable through the
    -- round.
    inArities :: !(Map Name Int),
    -- | The call arity of each value at the start of the round, by
    -- 'topCallAritiesFrom'. A copy made in the round can only remove a use
    -- or copy one with its arguments, so the arities hold for the round.
    inCallArities :: !(Map Name Int),
    -- | The uses of the top-level values in each body, for
    -- 'inCallArities'. A body that changes gets its uses again.
    inTopUses :: !(Map Name (Map Name Use)),
    -- | The values another scope can use in any way: the roots, the
    -- exported values, and the values a rule names. Their call arity is
    -- zero.
    inEscaping :: !(Set Name),
    inSupply :: !Int,
    inSites :: !Int,
    -- | Whether a body changed in the current round. A round that
    -- changes nothing ends the walk. A round that copies no value and
    -- fires no rule also ends the walk, see 'runRounds'.
    inChanged :: !Bool,
    inRoots :: !(Set Name),
    -- | The values the pass must keep: the roots without the imported
    -- copies, which stay only while a kept value reaches them.
    inKept :: !(Set Name),
    -- | The rules that fire in this pass, by head.
    inRules :: !RuleTable,
    -- | The values that the left-hand side of a rule names. The rules do
    -- not change in a pass, so the pass collects these names one time.
    inRuleLhsNames :: !(Set Name),
    -- | The library 'build'. See 'castIntoBuild'.
    inListBuild :: !(Maybe Name),
    -- | The values that a side of a rule names.
    inRuleNames :: !(Set Name),
    -- | The demand signatures of the values, from their bodies when the
    -- pass begins. A copy changes how a body computes its result, not
    -- what the body evaluates, so a signature holds for the whole pass.
    inSignatures :: !Signatures,
    -- | What the source said about inlining each value.
    inSpecs :: !(Map Name InlineSpec),
    -- | The dictionary functions: values whose body is a dictionary
    -- constructor under lambdas. A case on a call of one selects its
    -- field through the known values, and no other site takes a copy:
    -- a copy elsewhere builds the dictionary again at each evaluation,
    -- and the call no longer names the dictionary for the specializer.
    inDictionaryFunctions :: !(Set Name),
    -- | The template that each alias calls. See 'templateAliases'.
    inAliases :: !(Map Name Name),
    inRulesFired :: !Int,
    -- | The number of cases that a top-level known value reduced. See
    -- 'runRounds'.
    inKnownUsed :: !Int,
    -- | The sites that the pass took in each value, with their number.
    -- The map stays empty without 'inlineRemarks'.
    inApplied :: !(MonoidMap Name (MonoidMap (Name, InlineReason) (Sum Int))),
    -- | The sites that the last walk of each value did not take. A later
    -- walk of the value decides its sites again, so its remarks replace
    -- these. A walk that the pass skips keeps them, because the body and
    -- its candidates are the same.
    inMissed :: !(MonoidMap Name (MonoidMap (Name, InlineReason) (Sum Int))),
    -- | The stable unfolding of each @INLINE@ value that has one. A site
    -- of the value gets a copy of the unfolding. See 'inlineProgramWith'.
    inUnfoldings :: !(Map Name Expr),
    -- | The size and guidance of each unfolding.
    inUnfoldingGuidance :: !(Map Name Guidance),
    -- | The values each unfolding references.
    inUnfoldingRefs :: !(MonoidMap Name (Set Name)),
    -- | The part that holds the results of each value of the lower levels.
    -- Only 'inlineRound' fills the map. The entries are lazy, see 'Part'.
    inParts :: !(Map Name Part)
  }

-- | The results of some values of one level of 'inlineRound'. The walks of
-- the higher levels read them.
--
-- A part is a lazy value that one thread evaluates. Another thread that
-- reads the part waits for that thread. An evaluated part has no lazy data
-- in it: the evaluation of shared lazy data is costly.
data Part = Part
  { -- | The decision of each value of the part.
    partDecisions :: ![(Name, Decision)],
    -- | The values of the part that are not in the state of the start of
    -- the round.
    partStates :: !(Map Name ValueState),
    -- | The arities that are not the arities of the start of the round.
    partArities :: !(Map Name Int)
  }

-- | What the walk of a value reads of another value: its body and the data
-- of its body at the start of the level of the walk.
data ValueState = ValueState
  { stateBody :: Expr,
    stateVersion :: Int,
    stateGuidance :: Guidance,
    stateReferences :: Set Name,
    stateUses :: MonoidMap Name (Sum Int),
    -- | A unique above each unique that the round put in the body.
    stateSupply :: Int
  }

initialInliner :: InlineConfig -> TypeEnv -> Offers -> [Decl] -> Map Name Expr -> Int -> Inliner
initialInliner config env offers decls givenUnfoldings supply =
  evaluateFacts bodies initialFacts $
    Inliner
      { inEnv = env,
        inOffers = offers,
        inOfferEnv = if offersNull offers then env else unionTypeEnv env (offersEnv offers),
        inDecls = declarations,
        inBodies = bodies,
        inVersions = Map.map (const 0) bodies,
        inVisits = Map.empty,
        inRuleRefs = MonoidMap.fromMapWith (Set.unions . map (exprValueNames . ruleRhs)) rules,
        inBodyUses = uses,
        inBodyCalls = calls,
        inBodyArities = arities,
        inGuidance = guidance,
        inKnown = Map.intersectionWith const bodies (Map.filter factKnown facts),
        inRefs = references,
        inUsers = users,
        inLimits = Map.map (valueLimit (inlinePolicy config) . guidanceSize) guidance,
        inExemptAllowances = Map.map (exemptLimit (inlinePolicy config) . guidanceSize) guidance,
        inCounts = useCounts,
        inCalls = callCounts,
        inArities = arities,
        inCallArities = callArities,
        inTopUses = topUsesOfBodies,
        inEscaping = escaping,
        inSupply = supply,
        inSites = 0,
        inChanged = False,
        inRoots = roots,
        inKept = Set.filter (`Map.member` declarations) ruleReferences <> Set.difference roots (inlineImported config),
        inRules = rules,
        inRuleLhsNames = lhsNames,
        inListBuild = listBuildName decls,
        inRuleNames = lhsNames <> Set.unions [exprValueNames (ruleRhs rule) | entries <- Map.elems rules, rule <- entries],
        inSignatures = topLevelStrictness env decls,
        inSpecs = Map.union (Map.map snd aliases) (Map.map valInline declarations),
        inDictionaryFunctions = dictionaryFunctions,
        inAliases = Map.map fst aliases,
        inRulesFired = 0,
        inKnownUsed = 0,
        inApplied = mempty,
        inMissed = mempty,
        inUnfoldings = unfoldings,
        inUnfoldingGuidance = Map.map (candidateGuidance env arities) unfoldings,
        inUnfoldingRefs = unfoldingRefs,
        inParts = Map.empty
      }
  where
    -- The facts that need the data of all the bodies.
    initialFacts =
      [ facts `seq` (),
        users `seq` (),
        useCounts `seq` (),
        callCounts `seq` (),
        callArities `seq` (),
        dictionaryFunctions `seq` (),
        aliases `seq` ()
      ]
    users = MonoidMap.fromList [(callee, Set.singleton name) | (name, callees) <- MonoidMap.toList references, callee <- Set.toList callees]
    useCounts = fold uses
    callCounts = fold calls
    callArities = topCallAritiesFrom escaping (Map.elems topUsesOfBodies)
    dictionaryFunctions = Map.keysSet (Map.filter (\declaration -> isDictionaryFunction (valType declaration) (valBody declaration)) declarations)
    -- An unfolding that names its own value would copy a call of the
    -- value at each copy. Such a value keeps its body as the copy.
    unfoldings =
      Map.filterWithKey
        (\name unfolding -> Map.member name declarations && Set.notMember name (exprValueNames unfolding))
        givenUnfoldings
    unfoldingRefs = MonoidMap.fromMapWith (valueReferences declarations) unfoldings
    rules = ruleTable (inlinePhase config) decls
    lhsNames = Set.unions [exprValueNames (ruleLhs rule) | entries <- Map.elems rules, rule <- entries]
    declarations = Map.fromList [(valName declaration, declaration) | DeclVal declaration <- decls]
    bodies = Map.map valBody declarations
    -- The threads share the types and the arities, so these are evaluated
    -- first.
    arities = Map.map functionArity bodies
    facts = evaluateTypeEnv env `seq` arities `seq` Map.fromDistinctAscList (zip (Map.keys bodies) (parallelMap (factsOfBody env declarations arities arities) (Map.elems bodies)))
    topUsesOfBodies = Map.map factTopUses facts
    uses = MonoidMap.fromMapWith factUses facts
    calls = MonoidMap.fromMapWith factCalls facts
    guidance = Map.map factGuidance facts
    references = MonoidMap.fromMapWith factReferences facts
    -- A value a rule names stays, whether or not a body still calls it:
    -- the rule may put it in place later.
    roots =
      Set.filter (`Map.member` declarations) ruleReferences
        <> case inlineRoots config of
          Nothing -> Map.keysSet (Map.filter ((== Pub) . valVis) declarations)
          Just names -> Set.fromList names
    ruleReferences =
      Set.unions [exprValueNames (ruleLhs rule) <> exprValueNames (ruleRhs rule) | DeclRule rule <- decls]
    escaping = roots <> Map.keysSet (Map.filter ((== Pub) . valVis) declarations)
    aliases = templateAliases (Map.withoutKeys declarations escaping) declarations

-- | The values without a pragma whose body only calls an @INLINE@ value
-- with their own parameters, the template each one calls, and the pragma
-- of the alias. An instance method such as @mplus = pPlus@ is such an
-- alias. The alias is a template in every phase, and the template is not
-- copied into the alias. The alias thus stays small, and a site of the
-- alias gets the call of the template, which the template then decides
-- as its own site. When the template were copied into the alias, the
-- alias would be a large value without a pragma, and its sites would be
-- decided by their growth.
--
-- The alias does not take the activation of the template. The method
-- @foldr@ of @Foldable []@ calls @foldr@, which is @INLINE [1]@, and a
-- copy of the method in an earlier phase shows the call of @foldr@ to
-- the fusion rules.
--
-- A value that another scope can use is not an alias: no site in the
-- program gets its copy, so the copy of the template goes into it.
templateAliases :: Map Name ValDecl -> Map Name ValDecl -> Map Name (Name, InlineSpec)
templateAliases candidates declarations = Map.mapMaybe alias candidates
  where
    alias declaration = do
      InlineDefault <- Just (valInline declaration)
      (ExVar template, args) <- Just (collectSpine (underBinders (valBody declaration)))
      True <- Just (all trivialArgument args && template /= valName declaration)
      target <- Map.lookup template declarations
      InlineAlways _ <- Just (valInline target)
      pure (template, InlineAlways AlwaysActive)
    underBinders body =
      case body of
        ExTyLam _ inner -> underBinders inner
        ExLam _ inner -> underBinders inner
        _ -> body
    trivialArgument argument =
      case argument of
        Left _ -> True
        Right (ExVar name) -> isLocalName name
        Right _ -> False

-- | Whether a value's pragma lets a phase copy it. Without a pragma the
-- policy decides. @INLINE@ and @INLINABLE@ allow the phases their
-- activation names and forbid the rest; @NOINLINE@ forbids until its
-- activation, and a plain one forbids every phase.
inliningAllowed :: Int -> InlineSpec -> Bool
inliningAllowed phase spec =
  case spec of
    InlineDefault -> True
    InlineAlways activation -> ruleActiveIn phase activation
    InlineWhenUseful activation -> ruleActiveIn phase activation
    InlineNever activation -> ruleActiveIn phase activation

-- | Whether a value's pragma asks for it to be a candidate whatever its
-- size: @INLINE@ in its active phases. When such a value is within the
-- callee limit, a copy within the requested site limit is free of the
-- allowance, and a larger copy is decided like a measured site. The
-- shrinking policy sets that limit to zero, so it keeps its promise not
-- to grow the program.
inliningRequested :: Int -> InlineSpec -> Bool
inliningRequested phase spec =
  case spec of
    InlineAlways activation -> ruleActiveIn phase activation
    _ -> False

-- | The size a value of the given size may grow to under a policy.
valueLimit :: InlinePolicy -> Int -> Int
valueLimit policy size = size + size * policyValueGrowth policy `div` 100 + policyValueSlack policy

-- | The growth the free sites may give a value of the given size under a
-- policy.
exemptLimit :: InlinePolicy -> Int -> Int
exemptLimit policy size = size * policyExemptGrowth policy `div` 100 + policyExemptSlack policy

valueReferences :: Map Name ValDecl -> Expr -> Set Name
valueReferences declarations body =
  Set.filter (`Map.member` declarations) (exprValueNames body)

rebuildDecls :: [Decl] -> Inliner -> [Decl]
rebuildDecls decls final = mapMaybe rebuild decls
  where
    rebuild decl =
      case decl of
        DeclVal declaration ->
          case Map.lookup (valName declaration) (inBodies final) of
            Nothing -> Nothing
            Just body -> Just (DeclVal declaration {valBody = body})
        _ -> Just decl

-- | Walk the program in rounds, until a round makes no progress or the
-- rounds are done.
--
-- A round makes progress when it copies a value, fires a rule, or
-- reduces a case on a top-level known value. The last can select a
-- method of a known dictionary, and the method can be a site for the
-- next round, because the known values of a round are the bodies at its
-- start. A round that only changes bodies in other ways does not start
-- another round. In the module Data.Text of the text package, the
-- rounds after such a round copied nothing. They only moved the same
-- lets of a few bodies back and forth.
runRounds :: InlineConfig -> Int -> Inliner -> Inliner
runRounds config rounds st
  | rounds <= 0 = st
  | otherwise =
      let st' = dropUnused (inlineRound config st {inChanged = False})
          progress = inSites st' /= inSites st || inRulesFired st' /= inRulesFired st || inKnownUsed st' /= inKnownUsed st
       in if inChanged st' && progress then runRounds config (rounds - 1) st' else st'

-- | Walk the values from the leaves of the call graph to its roots, and
-- inline into each body the candidates that it references.
--
-- The values go in the order of their level in the call graph: a value
-- that calls no other value of the round has level zero, and each other
-- value has a level one above the highest level of its callees. Only the
-- members of a recursive group call a value of the same level. The walk of
-- a value reads the state at the start of its level. Thus a walk does not
-- see the changes that the other values of its level make, also not those
-- of the other members of its recursive group. The result does not depend
-- on the number of threads.
--
-- The walks run in parallel, and a walk does not wait for a complete
-- level. Each level has a number of parts, and a thread evaluates one part
-- at a time. The state of a level names the parts of the lower levels, and
-- a walk reads only the parts of the values that it can copy. A thread takes
-- a part when the parts of all its callees are complete. With a wait for
-- each complete level, one large body held all the threads.
inlineRound :: InlineConfig -> Inliner -> Inliner
inlineRound config st0 =
  evaluateFacts (inBodies st0) shared $
    evaluateWhenReady (zip (partCallees st0 levelOf [members | CyclicSCC members <- sccs] (map fst scheduled)) (map snd scheduled)) `seq`
      List.foldl' (\current (name, decision) -> applyDecision config current name decision) st0 (concatMap (partDecisions . snd) parts)
  where
    -- The walks of a level share the facts of the round. They are
    -- evaluated first, so that no two threads evaluate the same fact. A
    -- fact comes after the facts that it reads.
    shared =
      [ levelOf `seq` (),
        evaluateTypeEnv (inEnv st0) `seq` (),
        diverging `seq` (),
        evaluateSignatures (inSignatures st0) `seq` (),
        known `seq` (),
        knownNames `seq` (),
        offerEnv,
        blocked `seq` (),
        reducing `seq` (),
        knownVersions `seq` (),
        inTemplates `seq` (),
        chainOf `seq` ()
      ]
    -- Here we want to include all bodies as nodes, even those that don't
    -- reference any other values.
    -- A value calls the values its unfolding names too, at each copy of
    -- the unfolding. Thus a cycle through an unfolding is a cycle.
    graph = [(name, name, Set.toList (copyReferences st0 name)) | name <- Map.keys (inBodies st0)]
    sccs = stronglyConnComp graph
    -- The level of each value. The components come callees first.
    levelOf =
      List.foldl'
        ( \heights scc ->
            let names = flattenSCC scc
                group = Set.fromList names
                callees = [callee | name <- names, callee <- Set.toList (copyReferences st0 name), Set.notMember callee group]
                height = maximum (0 : [1 + Map.findWithDefault 0 callee heights | callee <- callees])
             in List.foldl' (\current name -> Map.insert name height current) heights names
        )
        Map.empty
        sccs
    levels =
      map (map snd) $
        List.groupBy (\left right -> fst left == fst right) $
          List.sortOn fst [(levelOf Map.! head (flattenSCC scc), scc) | scc <- sccs]
    -- The length of the longest chain of users of each value. A long chain
    -- of walks must not start late. Thus the parts whose values have the
    -- longest chains go first. A value has a longer chain than each of its
    -- users, so it goes before them.
    chainOf = List.foldl' extendChains Map.empty (reverse (concat levels))
    extendChains chains scc =
      let names = flattenSCC scc
          chain = maximum (0 : [Map.findWithDefault 0 name chains | name <- names])
          extendCallees current name = Set.foldl' (\inner callee -> Map.insertWith max callee (chain + 1) inner) current (copyReferences st0 name)
       in List.foldl' (\current name -> Map.insert name chain current) (List.foldl' extendCallees chains names) names
    scheduled = List.sortOn (\(names, _) -> Down (chainOf Map.! head names)) parts
    -- The parts of all levels, in the order of the levels, each with its
    -- values. This thread evaluates the states of the levels, so that the
    -- other threads share no lazy data other than the parts.
    parts = concat (reverse (snd (List.foldl' (\(st, done) group -> let (next, new) = level st group in next `seq` (next, new : done)) (st0, []) levels)))
    level st group =
      let names = force (partsOf (List.sortOn (\name -> Down (chainOf Map.! name)) (concatMap flattenSCC group)))
          cycles = [members | CyclicSCC members <- group]
          inCycle = Set.fromList (concat cycles)
          -- The state for the walks of the level. The guidance of a member
          -- of a recursive group can change with the lower levels, and the
          -- other members read it.
          current = withParts [(members, cyclePart st members (const DecisionNone)) | members <- cycles] st
          -- The arities for a walk that can copy an offered body. The
          -- arities of the program change in each level. The union does
          -- work only for the values of the program.
          offerArities
            | usesOffers = Map.union (inBodyArities st) (offersArities (inOffers st))
            | otherwise = inBodyArities st
          decide name
            | walked name = decideValue config known knownVersions knownNames diverging blocked reducing inTemplates offerArities current name
            | otherwise = DecisionNone
          new = current `seq` offerArities `seq` inCycle `seq` [(part, valuesPart st inCycle decide part) | part <- names]
          holders = LazyMap.fromList [(name, results) | (part, results) <- new, name <- part]
          decisionOf name = fromMaybe DecisionNone (Map.lookup name holders >>= List.lookup name . partDecisions)
          next = withParts [(members, cyclePart st members decisionOf) | members <- cycles] (withParts new st)
       in (next, new)
    -- The walks of a level share this environment too.
    offerEnv
      | usesOffers = evaluateTypeEnv (inOfferEnv st0) `seq` ()
      | otherwise = ()
    usesOffers = policyOfferedBodies (inlinePolicy config) && not (offersNull (inOffers st0))
    walked name = policyWalkImported (inlinePolicy config) || Set.notMember name (inlineImported config)
    known = knownValues st0
    -- Known values use the round-start bodies, so their versions must match.
    knownVersions = Map.restrictKeys (inVersions st0) (Map.keysSet known)
    -- The values that each known body names, for the dependencies of a
    -- visit. The known bodies stay the same through the round.
    knownNames = Map.map exprValueNames known
    diverging = divergingValues (inEnv st0) (Map.toList (inBodies st0))
    recursive = Set.fromList [name | CyclicSCC names <- sccs, name <- names]
    blocked = loopBreakers config st0 recursive
    reducing = recursive `Set.difference` blocked
    -- The uses that the copies of the templates add. A template is copied
    -- at every call in the phases its pragma names, so a use inside it is
    -- repeated once per call of the template.
    inTemplates =
      mconcat
        [ MonoidMap.fromSet (const uses) references
        | name <- Map.keys (inSpecs st0),
          isTemplate st0 name,
          let references = copiedReferences st0 name,
          let uses = MonoidMap.get name templateUses,
          uses > 0
        ]
    -- A use that does not give a template each argument can become a
    -- call in a later pass, and then it takes a copy. In phase 1, such a
    -- use counts too. If it does not count, the worker of a split
    -- function has one use, in its wrapper, and it moves back. The later
    -- call then finds no wrapper that is small.
    --
    -- In phase 2, only the calls count, because the functions are not
    -- split yet. A helper that stays out of an INLINE value of the source
    -- made a loop slower at -O2. In the last phase, only the calls count
    -- too, so that a wrapper that no call copied takes its worker back.
    templateUses
      | inlinePhase config == 1 = inCounts st0
      | otherwise = inCalls st0

-- | Evaluate the facts of a large program on all the capabilities, and then
-- the value that reads them. The first argument has the bodies of the
-- program. The facts of a module are not worth the threads.
evaluateFacts :: Map Name Expr -> [()] -> value -> value
evaluateFacts bodies facts value
  | Map.size bodies > 2000 = evaluateBefore facts value
  | otherwise = List.foldl' (flip seq) () facts `seq` value

-- | Keep enough calls opaque to break every cycle. Prefer a value that
-- cannot be copied, then a large body without an INLINE request.
-- Only small record consumers can leave a recursive group at known
-- constructor arguments. Larger copies can expose more recursive code
-- than the term-size limits account for.
--
-- The given set holds the values of the cycles of the call graph of the
-- round, so that the graph of all the values is built one time.
loopBreakers :: InlineConfig -> Inliner -> Set Name -> Set Name
loopBreakers config st recursive = fixed <> foldMap choose (components remaining)
  where
    fixed = Map.keysSet (Map.filterWithKey opaque (inBodies st)) <> Set.filter (not . smallRecordConsumer) recursive
    smallRecordConsumer name =
      let guidance = inGuidance st Map.! name
       in guidanceSize guidance <= policyCalleeLimit (inlinePolicy config)
            && not (guidanceLoops guidance)
            && recordConsumer Nothing (inBodies st Map.! name)
    recordConsumer parameter body =
      case body of
        ExTyLam _ inner -> recordConsumer parameter inner
        ExCast inner _ -> recordConsumer parameter inner
        ExPack _ _ inner -> recordConsumer parameter inner
        ExLam binder inner | Nothing <- parameter -> recordConsumer (Just (binderName binder)) inner
        ExCase scrutinee _ (Alt (AltData _) _ fields _ NE.:| [])
          | not (null fields),
            (ExVar name, []) <- castedSpine scrutinee ->
              Just name == parameter
        _ -> False
    opaque name body =
      not (isInlinable body)
        || Set.member name (inDictionaryFunctions st)
        || not (inliningAllowed (inlinePhase config) (spec name))
    spec name = Map.findWithDefault InlineDefault name (inSpecs st)
    remaining = Map.keysSet (inBodies st) `Set.difference` fixed
    components names =
      stronglyConnComp
        [(name, name, Set.toList (MonoidMap.get name (inRefs st) `Set.intersection` names)) | name <- Set.toList names]
    choose (AcyclicSCC _) = Set.empty
    choose (CyclicSCC names) =
      let selected = List.maximumBy (\left right -> compare (score left) (score right)) names
       in Set.insert selected (foldMap choose (components (Set.delete selected (Set.fromList names))))
    score name = (not (inliningRequested (inlinePhase config) (spec name)), guidanceSize (inGuidance st Map.! name), name)

-- | Whether a value is a template: its @INLINE@ pragma asks for a copy at
-- every call in the phases it names, so its body is what every call gets.
isTemplate :: Inliner -> Name -> Bool
isTemplate st name =
  case Map.lookup name (inSpecs st) of
    Just (InlineAlways _) -> True
    _ -> False

-- | The values that a body references, with the values that the
-- unfolding of the value references. A copy of the unfolding puts its
-- references at the site, so a value that the unfolding of a live value
-- names stays live.
copyReferences :: Inliner -> Name -> Set Name
copyReferences st name = MonoidMap.get name (inRefs st) <> MonoidMap.get name (inUnfoldingRefs st)

-- | The values that a copy of a value references: those of its unfolding,
-- or else those of its body.
copiedReferences :: Inliner -> Name -> Set Name
copiedReferences st name
  | Map.member name (inUnfoldings st) = MonoidMap.get name (inUnfoldingRefs st)
  | otherwise = MonoidMap.get name (inRefs st)

-- | Split the values of a level into the parts for the threads. The number
-- of parts does not depend on the number of threads.
partsOf :: [a] -> [[a]]
partsOf values = List.unfoldr next values
  where
    size = max 1 (length values `div` 32)
    next rest
      | null rest = Nothing
      | otherwise = Just (splitAt size rest)

-- | The positions of the parts that hold the callees of each part. The
-- arguments are the level of each value, the recursive groups, and the values
-- of each part.
--
-- A walk of one member of a recursive group reads the state of all the
-- members, and that state reads the callees of all of them. Also, a reader
-- of one member needs the decisions of all the members. A thread that reads
-- a part without its position can evaluate many levels of parts alone, while
-- the other threads wait for them.
partCallees :: Inliner -> Map Name Int -> [[Name]] -> [[Name]] -> [[Int]]
partCallees st levelOf cycles parts = placeOf `seq` groupCallees `seq` applyAll (IntSet.toList . IntSet.unions . map calleesOf) parts
  where
    applyAll :: (NFData b) => (a -> b) -> [a] -> [b]
    applyAll
      | Map.size (inBodies st) > 2000 = parallelMap
      | otherwise = map
    placeOf = List.foldl' joinMembers alone cycles
    alone = Map.fromList [(name, IntSet.singleton position) | (position, names) <- zip [0 ..] parts, name <- names]
    joinMembers places members =
      let joined = IntSet.unions [places Map.! member | member <- members]
       in List.foldl' (\current member -> Map.insert member joined current) places members
    groupCallees =
      placeOf `seq`
        Map.fromList
          [ (member, callees)
          | (members, callees) <- zip cycles (applyAll (IntSet.unions . map ownCallees) cycles),
            member <- members
          ]
    calleesOf name = fromMaybe (ownCallees name) (Map.lookup name groupCallees)
    ownCallees name =
      let level = levelOf Map.! name
       in IntSet.unions
            [ place
            | let references = copyReferences st name,
              callee <- Set.toList (references <> foldMap (\reference -> MonoidMap.get reference (inRuleRefs st)) references),
              Just calleeLevel <- [Map.lookup callee levelOf],
              calleeLevel < level,
              Just place <- [Map.lookup callee placeOf]
            ]

-- | Add the parts of a level, each with the names of its values. The map of
-- the arities gets lazy entries, which read the parts.
withParts :: [([Name], Part)] -> Inliner -> Inliner
withParts parts st =
  st
    { inParts = List.foldl' (\current (names, part) -> List.foldl' (\inner name -> LazyMap.insert name part inner) current names) (inParts st) parts,
      inBodyArities = List.foldl' (\current (names, part) -> List.foldl' (\inner name -> LazyMap.adjust (\arity -> Map.findWithDefault arity name (partArities part)) name inner) current names) (inBodyArities st) parts
    }

-- | The state of a value for the walks of a level.
valueState :: Inliner -> Name -> Maybe ValueState
valueState st name =
  case newState st name of
    Nothing -> startState <$> Map.lookup name (inBodies st)
    changed -> changed
  where
    startState body =
      ValueState
        { stateBody = body,
          stateVersion = inVersions st Map.! name,
          stateGuidance = inGuidance st Map.! name,
          stateReferences = MonoidMap.get name (inRefs st),
          stateUses = MonoidMap.get name (inBodyUses st),
          stateSupply = inSupply st
        }

-- | The state of a value, if a lower level changed it.
newState :: Inliner -> Name -> Maybe ValueState
newState st name = Map.lookup name (inParts st) >>= Map.lookup name . partStates

-- | The values that a body names, for the walks of a level. This is
-- 'stateReferences' of 'valueState' without the other lookups.
currentReferences :: Inliner -> Name -> Set Name
currentReferences st name = maybe (MonoidMap.get name (inRefs st)) stateReferences (newState st name)

-- | A map of states for a part, with each state evaluated.
evaluatedStates :: [(Name, ValueState)] -> Map Name ValueState
evaluatedStates states = Map.fromList [evaluated state `seq` (name, state) | (name, state) <- states]
  where
    evaluated state = stateBody state `seq` stateVersion state `seq` stateGuidance state `seq` stateReferences state `seq` stateUses state `seq` stateSupply state `seq` ()

-- | The state of a value at the start of its level, when that is not the
-- state of the start of the round. The arity of a callee can change the
-- guidance of the value.
levelState :: Inliner -> Name -> Maybe ValueState
levelState st name
  | any arityChanged (currentReferences st name) = refreshed <$> valueState st name
  | otherwise = Nothing
  where
    refreshed state = state {stateGuidance = refreshGuidance (inEnv st) (inBodyArities st) (stateBody state) (stateGuidance state)}
    arityChanged callee = maybe False (Map.member callee . partArities) (Map.lookup callee (inParts st))

-- | The new body of a decision and its data.
changedWalk :: Decision -> Maybe (Walk, BodyFacts)
changedWalk decision =
  case decision of
    DecisionWalked walk | Just facts <- walkFacts walk -> Just (walk, facts)
    _ -> Nothing

-- | The part of some values with their decisions. The state is that of the
-- start of the level. The members of the recursive groups get only their
-- decisions here, see 'cyclePart'.
--
-- The thread that evaluates the part does all the work of the decisions.
valuesPart :: Inliner -> Set Name -> (Name -> Decision) -> [Name] -> Part
valuesPart st inCycle decide names =
  Part
    { partDecisions = decisions,
      partStates = evaluatedStates [(name, state) | (name, decision) <- alone, Just state <- [settledState name decision]],
      partArities = Map.fromList [(name, factArity facts) | (name, decision) <- alone, Just (_, facts) <- [changedWalk decision], factArity facts /= inBodyArities st Map.! name]
    }
  where
    decisions = force [(name, decide name) | name <- names]
    alone = filter (\(name, _) -> Set.notMember name inCycle) decisions
    settledState name decision =
      case changedWalk decision of
        Just (walk, facts) ->
          Just
            ValueState
              { stateBody = walkBody walk,
                stateVersion = inVersions st Map.! name + 1,
                stateGuidance = factGuidance facts,
                stateReferences = factReferences facts,
                stateUses = factUses facts,
                stateSupply = ssSupply (walkState walk)
              }
        Nothing -> levelState st name

-- | The part of a recursive group, from the state of the start of its level
-- and the decision of each member.
--
-- The part has the state that 'applyDecision' gives. The change of the
-- arity of a member can change the guidance of the other members.
cyclePart :: Inliner -> [Name] -> (Name -> Decision) -> Part
cyclePart st names decisionOf
  | null changes = Part [] started Map.empty
  | otherwise =
      Part
        { partDecisions = [],
          partStates = evaluatedStates [(name, settledState name) | name <- names],
          partArities = Map.fromList [(name, arity) | (name, (_, facts)) <- changes, let arity = factArity facts, arity /= inBodyArities st Map.! name]
        }
  where
    changes = [(name, change) | name <- names, Just change <- [changedWalk (decisionOf name)]]
    started = evaluatedStates [(name, state) | name <- names, Just state <- [levelState st name]]
    starts = Map.fromList [(name, state) | name <- names, Just state <- [maybe (valueState st name) Just (Map.lookup name started)]]
    members = Map.keysSet starts
    -- The state of the members only, with the changes in the order of the
    -- level.
    settled =
      List.foldl'
        (\current (name, (walk, facts)) -> updateBodyWith current name (walkBody walk) facts)
        st
          { inBodies = Map.map stateBody starts,
            inVersions = Map.map stateVersion starts,
            inGuidance = Map.map stateGuidance starts,
            inRefs = MonoidMap.fromMapWith stateReferences starts,
            inBodyUses = MonoidMap.fromMapWith stateUses starts,
            inUsers = MonoidMap.fromListWith (<>) [(callee, Set.singleton name) | (name, state) <- Map.toList starts, callee <- Set.toList (Set.intersection members (stateReferences state))],
            inParts = Map.empty
          }
        changes
    supplies = Map.fromList [(name, ssSupply (walkState walk)) | (name, (walk, _)) <- changes]
    settledState name =
      case valueState settled name of
        Just state -> state {stateSupply = Map.findWithDefault (inSupply st) name supplies}
        Nothing -> starts Map.! name

-- | Decide the visit of a value against the given state: keep the body
-- by its stable visit, leave it alone, or simplify it with the candidates
-- that it references. The decision holds the walk and the facts of the
-- new body, so that the thread that decides also does the work. See
-- 'applyDecision'.
decideValue :: InlineConfig -> Map Name Expr -> Map Name Int -> Map Name (Set Name) -> Diverging -> Set Name -> Set Name -> MonoidMap Name (Sum Int) -> Map Name Int -> Inliner -> Name -> Decision
decideValue config known knownVersions knownNames diverging blocked reducing inTemplates offerArities st name =
  case valueState st name of
    Nothing -> DecisionNone
    Just own ->
      let body = stateBody own
          references = stateReferences own
          -- A copy of a candidate brings the calls of its own body. They
          -- stayed calls in the candidate because nothing was known about
          -- its parameters; at a site that gives a known argument, such a
          -- call can reduce, so the callees of the candidates are
          -- candidates too. Deeper callees are not: every level would
          -- try copies of copies at each site, for little more.
          --
          -- The last growing pass of @-O2@ also takes the deeper
          -- callees. A copy in that pass can expose a call that no later
          -- pass can copy. For example, a loop of @vector@ then called
          -- @primitive_@ with a known dictionary for each element.
          --
          -- The references and their callees, each one time. A map
          -- of the candidates collects them without a set of all of
          -- them first.
          candidates =
            List.foldl'
              (\found callee -> maybe found (\candidate -> Map.insert callee candidate found) (candidateOf callee))
              Map.empty
              (if policyDeepCandidates policy then Set.toList deepReferences else direct)
          direct = Set.toList references <> concatMap calleesOf (Set.toList references)
          calleesOf callee
            | Map.member callee (inUnfoldings st) = Set.toList (MonoidMap.get callee (inUnfoldingRefs st))
            | otherwise = Set.toList (currentReferences st callee)
          -- Follow a callee only when a copy exposes its calls again: it
          -- is an @INLINE@ value, which gives its source body to each
          -- site, or a known value, such as a dictionary, whose methods a
          -- site selects.
          deepReferences = follow directSet (concatMap calleesOf (filter exposesCalls (Set.toList directSet)))
          directSet = Set.fromList direct
          follow visited pending =
            case pending of
              [] -> visited
              callee : rest
                | Set.member callee visited -> follow visited rest
                | exposesCalls callee -> follow (Set.insert callee visited) (calleesOf callee <> rest)
                | otherwise -> follow (Set.insert callee visited) rest
          exposesCalls callee =
            Map.member callee known
              || ( Map.member callee (inUnfoldings st)
                     && inliningRequested (inlinePhase config) (Map.findWithDefault InlineDefault callee (inSpecs st))
                     && Set.notMember callee blocked
                 )
          candidateOf callee =
            listToMaybe
              [ Candidate calleeBody sites requested calleeGuidance
              | callee /= name,
                callee `Set.notMember` blocked,
                callee `Set.notMember` inDictionaryFunctions st,
                Map.lookup name (inAliases st) /= Just callee,
                let spec = Map.findWithDefault InlineDefault callee (inSpecs st),
                inliningAllowed (inlinePhase config) spec,
                Just current <- [valueState st callee],
                let currentBody = stateBody current
                    unfolding = mfilter (usableUnfolding currentBody) (Map.lookup callee (inUnfoldings st))
                    calleeBody = fromMaybe currentBody unfolding
                    calleeGuidance = fromMaybe (stateGuidance current) (unfolding *> Map.lookup callee (inUnfoldingGuidance st)),
                isInlinable calleeBody,
                let size = guidanceSize calleeGuidance
                    every = unconditional callee (Sum size)
                    requested = inliningRequested (inlinePhase config) spec
                    withinLimit = size <= policyCalleeLimit policy
                    sites
                      | callee `Set.member` reducing = SitesReducing
                      | every = SitesUnconditional
                      | requested = SitesRequested
                      | otherwise = SitesMeasured,
                -- A copy of a large value that diverges only brings the
                -- code of its error into the caller. A small one, such as
                -- @throwIO@, is a cheap copy.
                callee `Map.notMember` diverging || size <= divergingCopyLimit,
                -- A callee over the limit is never copied, unless every
                -- copy together replaces it or its pragma asks for it.
                every || requested || withinLimit
              ]
          candidateVersions =
            Map.mapWithKey
              ( \callee candidate ->
                  CandidateVersion
                    (maybe (inVersions st Map.! callee) stateVersion (newState st callee))
                    (candidateSites candidate)
                    (candidateRequested candidate)
                    (guidanceTailsKnown (candidateGuidanceOf candidate))
              )
              candidates
          -- The bodies that a call with constant arguments can
          -- specialise. See 'constantCallPattern'.
          patternStates =
            Map.mapMaybeWithKey
              ( \callee () -> do
                  state <- valueState st callee
                  guard $
                    callee /= name
                      && callPatternSpec (Map.findWithDefault InlineDefault callee (inSpecs st))
                      && Set.notMember callee (inRuleNames st)
                      && guidanceSize (stateGuidance state) <= callPatternBodyLimit
                  pure state
              )
              (Map.fromSet (const ()) references)
          -- The uniques of this walk are above those of each body that it
          -- can copy, also when a walk of this round made that body.
          supply = List.foldl' (\highest state -> max highest (stateSupply state)) (inSupply st) (Map.elems patternStates <> candidateStates)
          candidateStates = mapMaybe (valueState st) (Map.keys candidates)
          oldSize = guidanceSize (stateGuidance own)
          credit = Map.findWithDefault 0 name (inCallArities st)
          allowance = max 0 (Map.findWithDefault 0 name (inLimits st) - oldSize)
          exemptAllowance = max 0 (Map.findWithDefault 0 name (inExemptAllowances st))
          sameVisit previous =
            visitCandidates previous == candidateVersions
              && visitCredit previous == credit
              && visitAllowance previous == allowance
              && visitExemptAllowance previous == exemptAllowance
              && sameLookups (visitKnown previous) knownVersions
              && sameLookups (visitArities previous) arities
              && sameLookups (visitDiverging previous) diverging
          cached = Map.lookup name (inVisits st) >>= \previous -> if sameVisit previous then Just previous else Nothing
          -- Follow only bodies that the simplifier can expose at this visit.
          -- Ordinary callees outside the candidate map remain opaque.
          dependencies = close Set.empty (Set.toList initialReferences)
            where
              initialReferences =
                MonoidMap.nonNullKeys (stateUses own)
                  <> Map.keysSet candidates
                  <> Set.unions [MonoidMap.nonNullKeys (stateUses state) | state <- candidateStates]
              close visited pending = case pending of
                [] -> visited
                callee : rest
                  | Set.member callee visited -> close visited rest
                  | otherwise ->
                      close
                        (Set.insert callee visited)
                        ( Set.toList
                            ( Map.findWithDefault Set.empty callee knownNames
                                <> MonoidMap.get callee (inRuleRefs st)
                            )
                            <> rest
                        )
          visit start simplState =
            StableVisit
              candidateVersions
              (Map.fromSet (`Map.lookup` knownVersions) dependencies)
              (Map.fromSet (`Map.lookup` arities) dependencies)
              (Map.fromSet (`Map.lookup` diverging) dependencies)
              credit
              allowance
              exemptAllowance
              (exemptAllowance - ssExemptAllowance simplState)
              (ssSupply simplState - start)
              (ssInlined simplState)
              (ssRulesFired simplState)
              (ssExempt simplState)
          -- A body that references no candidate, scrutinises nothing
          -- known, and binds no local function that a call can reduce
          -- is left alone.
          skip =
            Map.null candidates
              && Map.null known
              && not (takesOffers && any offered (MonoidMap.nonNullKeys (stateUses own)))
              && not (hasLocalCandidate body)
              && not (hasLiteralPrimitiveCall body)
              && not (any (`Map.member` inRules st) (Set.toList (exprValueNames body)))
       in case cached of
            Just previous -> DecisionCached previous
            Nothing ->
              if skip
                then DecisionNone
                else
                  let simpl =
                        ( startSimpl
                            (if takesOffers then inOfferEnv st else inEnv st)
                            SimplFixed {spKnown = known, spArity = if takesOffers then offerArities else arities, spSiteLimit = policySiteLimit policy, spRequestedSiteLimit = policyRequestedSiteLimit policy, spProjectionSiteLimit = policyProjectionSiteLimit policy, spReducingSiteLimit = policyReducingSiteLimit policy, spDiscount = policyFunctionArgumentDiscount policy, spRules = inRules st, spSignatures = inSignatures st, spInTemplate = isTemplate st name && Map.notMember name (inUnfoldings st), spDiverging = diverging, spBodies = Map.map stateBody patternStates, spRuleNames = inRuleLhsNames st, spListBuild = inListBuild st, spRemarks = inlineRemarks config, spOffers = if takesOffers then offerLookup config st else noOffers}
                        )
                          { spInline = candidates,
                            spCredit = credit,
                            spCredits = localCredits credit body,
                            spOfferSites = takesOffers
                          }
                      (walked, simplState) = runState (simplifyExpr simpl body) (initialSimplState supply allowance exemptAllowance)
                      changed = walked /= body
                   in DecisionWalked
                        Walk
                          { walkBody = walked,
                            walkState = simplState,
                            walkChanged = changed,
                            walkExemptPaid = exemptAllowance - ssExemptAllowance simplState,
                            walkVisit =
                              if changed || inlineRounds config <= 1
                                then Nothing
                                else Just (visit supply simplState),
                            walkFacts = if changed then Just (bodyFacts st name walked) else Nothing
                          }
  where
    policy = inlinePolicy config
    arities = inBodyArities st
    offers = inOffers st
    -- The walk of a value that came from an interface takes offered
    -- bodies too. Such a value is not code of the module, but its sites
    -- copy its body. With the offered bodies, its walk makes that body
    -- ready one time. Without them, each site of the module did the same
    -- work again in its copy. On the packages that ListLike needs, the
    -- optimizer then took 7% more time.
    takesOffers = policyOfferedBodies policy && not (offersNull offers)
    offered used = Map.member used (offersValues offers) || Map.member used (offersRules offers)
    -- A removable value whose every use is a call that inlining takes
    -- goes away once every site holds a copy. When the copies together
    -- are no larger than the value, every site takes it. A use that is
    -- not such a call, a dictionary field for one, keeps the value, and
    -- its sites are decided by their growth like any other: a class
    -- method with one use, in its dictionary, is not free at the sites
    -- that select it from that dictionary. A use inside a template is
    -- repeated at every call of the template, so those calls count as
    -- uses too.
    unconditional callee size =
      removable callee
        && let uses = MonoidMap.get callee (inCounts st) + MonoidMap.get callee inTemplates
               calls = MonoidMap.get callee (inCalls st)
            in calls >= uses && uses * (size - 1) - (size + 1) <= 0
    removable callee = callee `Set.notMember` inRoots st

-- | The offered bodies that a walk can use, under the policy and the
-- phase of the pass. A name that the program declared when the pass
-- began gets nothing here: the program has its body, and the candidates
-- and the known values of the walk decide it.
--
-- A site of an offered body is decided as a requested site or a measured
-- site. The body is the body of the source, as the unfolding of an
-- @INLINE@ value is.
offerLookup :: InlineConfig -> Inliner -> OfferLookup
offerLookup config st =
  OfferLookup
    { offerCandidate = \callee -> do
        value <- undeclared callee
        let spec = valInline (offeredDecl value)
            requested = inliningRequested phase spec
            guidance = offeredGuidance value
            size = guidanceSize guidance
        if inliningAllowed phase spec
          && offeredCopies value
          && (requested || size <= policyCalleeLimit (inlinePolicy config))
          -- A copy of a large value that diverges only brings the code
          -- of its error into the caller.
          && (size <= divergingCopyLimit || null (offeredDiverging value))
          then Just (Candidate (offeredBody value) (if requested then SitesRequested else SitesMeasured) requested guidance)
          else Nothing,
      offerKnown = \callee -> do
        value <- undeclared callee
        if offeredKnown value then Just (offeredBody value) else Nothing,
      offerRules = \ruleHead -> filter (ruleActiveIn phase . ruleActivation) (Map.findWithDefault [] ruleHead (offersRules offers)),
      offerRuleNames = \callee -> any (ruleActiveIn phase) (Map.findWithDefault [] callee (offersRuleNames offers))
    }
  where
    phase = inlinePhase config
    offers = inOffers st
    undeclared callee
      | Map.member callee (inDecls st) = Nothing
      | otherwise = Map.lookup callee (offersValues offers)

-- | What the visit of a value decided. See 'decideValue'.
data Decision
  = -- | The visit leaves the state as it is.
    DecisionNone
  | -- | The body stays, by the stable visit of an earlier walk.
    DecisionCached !StableVisit
  | -- | The body was walked.
    DecisionWalked !Walk

-- | A walk of a body: the new body, the state at the end of the walk,
-- whether the body changed, the record of a walk that changed nothing,
-- and the facts of a changed body.
data Walk = Walk
  { walkBody :: !Expr,
    walkState :: !SimplState,
    -- | A comparison walks the whole body, so the thread of the walk
    -- makes it.
    walkChanged :: !Bool,
    -- | The part of the allowance of free sites that the walk used.
    walkExemptPaid :: !Int,
    walkVisit :: !(Maybe StableVisit),
    walkFacts :: !(Maybe BodyFacts)
  }

-- | The fields of the walk state, the stable visit, and the facts are
-- strict, so the body and the guidance are the rest of the normal form.
instance NFData Decision where
  rnf decision =
    case decision of
      DecisionNone -> ()
      DecisionCached previous -> previous `seq` ()
      DecisionWalked walk -> rnf (walkBody walk) `seq` rnf (walkFacts walk)

-- | The data of a changed body that 'updateBodyWith' keeps. A body of a level
-- names only values of lower levels, and the data of those values stays
-- the same through the level. Thus the thread that walks the body can
-- also count its data.
data BodyFacts = BodyFacts
  { factArity :: !Int,
    factUses :: !(MonoidMap Name (Sum Int)),
    factCalls :: !(MonoidMap Name (Sum Int)),
    factGuidance :: !Guidance,
    factReferences :: !(Set Name),
    factTopUses :: !(Map Name Use),
    factKnown :: !Bool
  }

-- | The arity, the uses, and the known form are strict fields, so the
-- guidance is the rest of the normal form.
instance NFData BodyFacts where
  rnf facts = forceGuidance (factGuidance facts)

-- | The data of a new body of the given value.
bodyFacts :: Inliner -> Name -> Expr -> BodyFacts
bodyFacts st name body =
  factsOfBody (inEnv st) (inDecls st) (inArities st) (Map.insert name (functionArity body) (inBodyArities st)) body

-- | The data of a body, from the declarations of the program, the arities
-- that decide which uses are calls, and the current arities.
factsOfBody :: TypeEnv -> Map Name ValDecl -> Map Name Int -> Map Name Int -> Expr -> BodyFacts
factsOfBody env declarations callArities arities body =
  BodyFacts
    { factArity = functionArity body,
      factUses = countTopUses body,
      factCalls = countTopCalls callArities body,
      factGuidance = candidateGuidance env arities body,
      factReferences = valueReferences declarations body,
      factTopUses = topUses body,
      factKnown = isKnownValue body
    }

-- | Put the result of a visit into the state.
applyDecision :: InlineConfig -> Inliner -> Name -> Decision -> Inliner
applyDecision config st name decision =
  case decision of
    DecisionNone -> st
    DecisionCached previous ->
      st
        { inSupply = inSupply st + visitSupply previous,
          inSites = inSites st + visitSites previous,
          inRulesFired = inRulesFired st + visitRules previous,
          inLimits = Map.adjust (+ visitExempt previous) name (inLimits st),
          inExemptAllowances = Map.adjust (subtract (visitExemptPaid previous)) name (inExemptAllowances st)
        }
    DecisionWalked walk ->
      let simplState = walkState walk
          changed = walkChanged walk
          (applied, missed) = MonoidMap.partitionKeys (\(_, reason) -> isInlined reason) (Occurrences.count (ssRemarks simplState))
          isInlined reason = case reason of
            Inlined {} -> True
            _ -> False
          visits = case walkVisit walk of
            Just stable -> Map.insert name stable (inVisits st)
            Nothing
              | changed -> Map.delete name (inVisits st)
              | otherwise -> inVisits st
          updated = case walkFacts walk of
            Just facts | changed -> updateBodyWith st name (walkBody walk) facts
            _ -> st
       in updated
            { inVisits = visits,
              inLimits = Map.adjust (+ ssExempt simplState) name (inLimits st),
              inExemptAllowances = Map.adjust (subtract (walkExemptPaid walk)) name (inExemptAllowances st),
              -- A walk that ran against an older state started
              -- from an older supply. Its names are new in its own
              -- body, and the supply stays above every name.
              inSupply = max (inSupply st) (ssSupply simplState),
              inSites = inSites st + ssInlined simplState,
              inRulesFired = inRulesFired st + ssRulesFired simplState,
              inKnownUsed = inKnownUsed st + ssKnownUsed simplState,
              inChanged = inChanged st || changed,
              inApplied = if inlineRemarks config then MonoidMap.adjust (applied <>) name (inApplied st) else inApplied st,
              inMissed = if inlineRemarks config then MonoidMap.set name missed (inMissed st) else inMissed st
            }

-- | Whether each key of the stored lookups gives the same answer in the
-- given map. The check makes no new map.
sameLookups :: (Eq value) => Map Name (Maybe value) -> Map Name value -> Bool
sameLookups stored current = Map.foldrWithKey (\key seen rest -> Map.lookup key current == seen && rest) True stored

-- | Update a changed body and its data before the next value. The data
-- of the new body comes from 'bodyFacts'.
updateBodyWith :: Inliner -> Name -> Expr -> BodyFacts -> Inliner
updateBodyWith st name body facts =
  List.foldl' refresh updated (Set.toList affected)
  where
    arity = factArity facts
    arities = Map.insert name arity (inBodyArities st)
    references = factReferences facts
    oldReferences = MonoidMap.get name (inRefs st)
    users =
      Set.foldl'
        (flip (MonoidMap.adjust (Set.insert name)))
        (Set.foldl' (flip (MonoidMap.adjust (Set.delete name))) (inUsers st) (oldReferences Set.\\ references))
        (references Set.\\ oldReferences)
    updated =
      updateKnown
        st
          { inBodies = Map.insert name body (inBodies st),
            inVersions = Map.adjust (+ 1) name (inVersions st),
            inVisits = Map.delete name (inVisits st),
            inBodyUses = MonoidMap.set name (factUses facts) (inBodyUses st),
            inBodyCalls = MonoidMap.set name (factCalls facts) (inBodyCalls st),
            inBodyArities = arities,
            inGuidance = Map.insert name (factGuidance facts) (inGuidance st),
            inRefs = MonoidMap.set name references (inRefs st),
            inUsers = users,
            inTopUses = Map.insert name (factTopUses facts) (inTopUses st)
          }
        name
        body
        (factKnown facts)
    -- An arity change can change the guidance and known constructors of its users.
    affected
      | arity == inBodyArities st Map.! name = Set.empty
      | otherwise = Set.delete name (MonoidMap.get name users)
    refresh current user =
      let userBody = inBodies current Map.! user
       in updateKnown
            current {inGuidance = Map.adjust (refreshGuidance (inEnv st) arities userBody) user (inGuidance current)}
            user
            userBody
            (isKnownValue userBody)
    updateKnown current user userBody isKnown =
      current
        { inKnown =
            if isKnown
              then Map.insert user userBody (inKnown current)
              else Map.delete user (inKnown current)
        }

-- | Drop every value that no root reaches.
dropUnused :: Inliner -> Inliner
dropUnused st
  -- Every value is reachable: no map loses a key, so the maps stay as
  -- they are, and only the data that an arity change affects is counted
  -- again.
  | allReachable =
      evaluateFacts (inBodies st) counted $
        st
          { inBodyCalls = calls,
            inCounts = useCounts,
            inCalls = callCounts,
            inArities = arities,
            inCallArities = callArities
          }
  | otherwise =
      evaluateFacts (inBodies st) counted $
        st
          { inBodies = live,
            inVersions = Map.restrictKeys (inVersions st) reachable,
            inVisits = Map.restrictKeys (inVisits st) reachable,
            inBodyUses = uses,
            inBodyCalls = calls,
            inBodyArities = arities,
            inGuidance = Map.restrictKeys (inGuidance st) reachable,
            inKnown = Map.restrictKeys (inKnown st) reachable,
            inRefs = MonoidMap.nullifyKeysNotIn reachable (inRefs st),
            inUsers = MonoidMap.map (`Set.intersection` reachable) (MonoidMap.nullifyKeysNotIn reachable (inUsers st)),
            inCounts = useCounts,
            inCalls = callCounts,
            inArities = arities,
            inCallArities = callArities,
            inTopUses = liveUses,
            inUnfoldings = Map.restrictKeys (inUnfoldings st) called,
            inUnfoldingGuidance = Map.restrictKeys (inUnfoldingGuidance st) called,
            inUnfoldingRefs = liveUnfoldingRefs
          }
  where
    counted = [useCounts `seq` (), callCounts `seq` (), callArities `seq` ()]
    useCounts = fold uses
    callCounts = fold calls
    callArities = topCallAritiesFrom (inEscaping st) (Map.elems liveUses)
    liveUnfoldingRefs = MonoidMap.nullifyKeysNotIn called (inUnfoldingRefs st)
    allReachable = Set.size reachable == Map.size (inBodies st) && Map.keysSet (inUnfoldings st) `Set.isSubsetOf` called
    keep restrict current = if allReachable then current else restrict current
    live = keep (`Map.restrictKeys` reachable) (inBodies st)
    liveUses = keep (`Map.restrictKeys` reachable) (inTopUses st)
    -- No live body references a removed value, so its cached data stays correct.
    arities = keep (`Map.restrictKeys` reachable) (inBodyArities st)
    uses = keep (MonoidMap.nullifyKeysNotIn reachable) (inBodyUses st)
    -- Only users of a changed arity need new call counts for the next round.
    changedArities = Map.keysSet (Map.differenceWith changed arities (inArities st))
    changed new old
      | new == old = Nothing
      | otherwise = Just new
    affected =
      Set.intersection reachable (Set.unions [MonoidMap.get name (inUsers st) | name <- Set.toList changedArities])
    calls =
      List.foldl'
        (\cached caller -> MonoidMap.set caller (countTopCalls arities (live Map.! caller)) cached)
        (keep (MonoidMap.nullifyKeysNotIn reachable) (inBodyCalls st))
        (Set.toList affected)
    -- An unfolding is copied only at a call, and the unfoldings do not
    -- leave the passes. Thus the unfolding of a value that no other live
    -- value references keeps nothing live, and it goes.
    (reachable, called) = close Set.empty Set.empty [(name, False) | name <- Set.toList (Set.filter (`Map.member` inBodies st) (inKept st))]
    close visited referenced pending =
      case pending of
        [] -> (visited, referenced)
        (name, isReference) : rest
          | Set.member name visited && (not isReference || Set.member name referenced) -> close visited referenced rest
          | otherwise ->
              let visited' = Set.insert name visited
                  referenced' = if isReference then Set.insert name referenced else referenced
                  body = if Set.member name visited then [] else Set.toList (MonoidMap.get name (inRefs st))
                  unfolding = if isReference then Set.toList (MonoidMap.get name (inUnfoldingRefs st)) else []
               in close visited' referenced' ([(callee, callee /= name) | callee <- body <> unfolding] <> rest)

-- | How often each top-level value of the arity map occurs in the head
-- of an application that gives it every parameter. A value of arity zero
-- is called by every occurrence.
countTopCalls :: Map Name Int -> Expr -> MonoidMap Name (Sum Int)
countTopCalls arities expr0 = go mempty expr0
  where
    -- The walk adds each call to one map, and walks an application spine
    -- through its casts without a list of its arguments.
    go :: MonoidMap Name (Sum Int) -> Expr -> MonoidMap Name (Sum Int)
    go counts expr = spine counts 0 expr
    spine :: MonoidMap Name (Sum Int) -> Int -> Expr -> MonoidMap Name (Sum Int)
    spine counts !values expr =
      case expr of
        ExApp function argument -> spine (go counts argument) (values + 1) function
        ExTyApp function _ -> spine counts values function
        ExCast body _ -> spine counts values body
        ExPack _ _ payload -> spine counts values payload
        ExVar name
          | Just arity <- Map.lookup name arities,
            values >= arity ->
              MonoidMap.adjust (+ 1) name counts
          | otherwise -> counts
        _ -> foldlSubexpressions go counts expr

countTopUses :: Expr -> MonoidMap Name (Sum Int)
countTopUses expr0 = go mempty expr0
  where
    -- The walk adds each use to one map.
    go :: MonoidMap Name (Sum Int) -> Expr -> MonoidMap Name (Sum Int)
    go counts expr =
      case expr of
        ExVar name
          | isTopName name -> MonoidMap.adjust (+ 1) name counts
          | otherwise -> counts
        _ -> foldlSubexpressions go counts expr

-- | The values whose body is a constructor application under lambdas. A
-- case on such a value selects a field without the case, when the field
-- is a cheap value or the alternative does not use it.
knownValues :: Inliner -> Map Name Expr
knownValues = withoutKnownLoops . inKnown

-- | Whether a site copies the unfolding of a value, and not its body.
--
-- An unfolding without a parameter is no function to copy. The source
-- body of @i2w = fromIntegral@ is such an unfolding. The simplifier makes
-- the body a function that converts the number, but the unfolding stays,
-- because this body is larger. The copy is then the body, when the body
-- names no other top-level value. A body with such a name keeps its call.
-- For example, the copies of @map = M.map@ of the @vector@ package start
-- a fusion that does not finish, and some programs then ran 76% more
-- instructions.
usableUnfolding :: Expr -> Expr -> Bool
usableUnfolding body unfolding =
  isInlinable unfolding || any (\name -> isTopName name && not (isConstructorName name)) (exprValueNames body)

-- | The largest value that diverges and that the inliner still copies.
divergingCopyLimit :: Int
divergingCopyLimit = 40

-- | The remarks of a pass, from its last state.
--
-- A remark of a site comes from the walk that decided the site. A call
-- whose callee was not a candidate has no such walk. For each such call
-- that the program still has, this function gives the first test that
-- the callee fails, as the program is at the end of the pass.
inlineRemarkSet :: InlineConfig -> Inliner -> Remarks
inlineRemarkSet config st =
  MonoidMap.fromList
    [ ((subject, target, ReasonInline reason), Sum count)
    | (subject, target, reason, count) <-
        sites (inApplied st <> inMissed st) <> opaque
    ]
  where
    live = inBodies st
    sites decisions =
      [ (subject, target, reason, count)
      | (subject, bySite) <- MonoidMap.toList (MonoidMap.nullifyKeysNotIn (Map.keysSet live) decisions),
        ((target, reason), Sum count) <- MonoidMap.toList bySite
      ]
    opaque =
      [ (subject, callee, reason, count)
      | (subject, body) <- Map.toList live,
        let decided = Set.map fst (MonoidMap.nonNullKeys (MonoidMap.get subject (inMissed st))),
        (callee, Sum count) <- MonoidMap.toList (countTopApplications body),
        callee /= subject,
        callee `Set.notMember` decided,
        Just reason <- [whyOpaque callee]
      ]
    policy = inlinePolicy config
    phase = inlinePhase config
    recursive = Set.fromList [name | CyclicSCC names <- stronglyConnComp [(name, name, Set.toList (MonoidMap.get name (inRefs st))) | name <- Map.keys live], name <- names]
    blocked = loopBreakers config st recursive
    diverging = divergingValues (inEnv st) (Map.toList live)
    whyOpaque callee =
      case Map.lookup callee live of
        Nothing -> Just NoBody
        Just body
          | callee `Set.member` inDictionaryFunctions st -> Just DictionaryFunction
          | not (inliningAllowed phase spec) -> Just (PragmaForbids (pragmaText spec) phase)
          | not (isInlinable body) -> Just NotAFunction
          | callee `Set.member` blocked -> Just LoopBreaker
          | callee `Map.member` diverging, size > divergingCopyLimit -> Just (DivergesAboveLimit size divergingCopyLimit)
          | not (inliningRequested phase spec), size > policyCalleeLimit policy -> Just (CalleeAboveLimit size (policyCalleeLimit policy))
          -- The callee was a candidate, and no walk decided this call.
          | otherwise -> Nothing
          where
            spec = Map.findWithDefault InlineDefault callee (inSpecs st)
            size = guidanceSize (inGuidance st Map.! callee)

-- | The pragma of a value as the source has it.
pragmaText :: InlineSpec -> Text
pragmaText spec =
  case spec of
    InlineDefault -> "none"
    InlineAlways activation -> "INLINE" <> activationText activation
    InlineWhenUseful activation -> "INLINABLE" <> activationText activation
    InlineNever NeverActive -> "NOINLINE"
    InlineNever activation -> "NOINLINE" <> activationText activation
  where
    activationText activation =
      case activation of
        AlwaysActive -> ""
        ActiveAfter n -> " [" <> T.show n <> "]"
        ActiveBefore n -> " [~" <> T.show n <> "]"
        NeverActive -> " [~]"

-- | How often each top-level value that is not a constructor occurs in
-- the head of an application with a value argument.
countTopApplications :: Expr -> MonoidMap Name (Sum Int)
countTopApplications expr0 = go mempty expr0
  where
    go :: MonoidMap Name (Sum Int) -> Expr -> MonoidMap Name (Sum Int)
    go counts expr = spine counts (0 :: Int) expr
    spine counts !values expr =
      case expr of
        ExApp function argument -> spine (go counts argument) (values + 1) function
        ExTyApp function _ -> spine counts values function
        ExCast body _ -> spine counts values body
        ExPack _ _ payload -> spine counts values payload
        ExVar name
          | values > 0, isTopName name, not (isConstructorName name) -> MonoidMap.adjust (+ 1) name counts
          | otherwise -> counts
        _ -> foldlSubexpressions go counts expr
