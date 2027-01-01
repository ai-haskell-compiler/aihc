{-# LANGUAGE ViewPatterns #-}

-- | The monad, the state and the environment of the simplifier, and the
-- candidates that the inliner gives it.
module Aihc.Fc.Simplify.Env
  ( isKnownConstructor,
    withoutKnownLoops,
    Candidate (..),
    Guidance (..),
    candidateGuidance,
    forceGuidance,
    refreshGuidance,
    ParameterGuidance (..),
    callArgumentCounts,
    underLambdas,
    CandidateSites (..),
    SimplFixed (..),
    OfferLookup (..),
    noOffers,
    candidateAt,
    knownTop,
    Scoped (..),
    emptyScoped,
    Simpl (..),
    startSimpl,
    SimplState (..),
    initialSimplState,
    SimplM,
    scrutinises,
    tailsKnownIn,
    AltContext (..),
    extendTypeBinder,
    opaqueVariable,
    freshLocal,
    freshenLets,
    freshenExpr,
    takeDone,
    startDone,
    keepDone,
  )
where

import Aihc.Fc.Demand (Signatures)
import Aihc.Fc.Diverge (Diverging)
import Aihc.Fc.Facts qualified as Facts
import Aihc.Fc.Facts (Facts, emptyFacts, factsMention)
import Aihc.Fc.Name
import Aihc.Fc.Remark (InlineReason (..))
import Aihc.Fc.Rules (RuleTable)
import Aihc.Fc.Simplify.Occurrence (Occurrences (..), exprBindsName, occurrences, unused)
import Aihc.Fc.Simplify.View (hasRecursiveGroup, isCheapValue, isConstructorValue, peelCasts)
import Aihc.Fc.Size (Known (..), inlineSize, inlineTailLeaves)
import Aihc.Fc.Subst (freshenExprFrom)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression)
import Aihc.Fc.TypeOf (TypeEnv (..), extendBinder)
import Aihc.Fc.Views (collectSpine, exprMentionsAny, exprValueNames, isConstructorName)
import Aihc.Tc.Types (Unique (..))
import Control.Monad.Trans.State.Strict (State, gets, modify', state)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- * Views of expressions

isKnownConstructor :: Map Name Int -> Expr -> Bool
isKnownConstructor arities expr =
  isConstructorValue expr && all (either (const True) (isCheapValue arities)) (snd (collectSpine (underBinders expr)))
  where
    underBinders body =
      case body of
        ExTyLam _ inner -> underBinders inner
        ExLam _ inner -> underBinders inner
        ExCast inner _ -> underBinders inner
        _ -> body

-- | Remove the known values that break a loop. A case on a known value
-- takes apart a copy of its body. If the body refers to its own
-- recursive group inside a lambda, the copy holds that reference, and the
-- simplification of the copy can take the reference apart again, without
-- an end. An example is
-- @loop p = Fresh (\b -> if b then run (loop p) b else p)@, where @run@
-- takes its argument apart. Thus such a value is not known.
--
-- A reference that is not inside a lambda stays. The copy only holds it
-- as a field, so each case takes apart at most what the program asks
-- for. A dictionary whose field is the dictionary is such a value.
withoutKnownLoops :: Map Name Expr -> Map Name Expr
withoutKnownLoops known = Map.withoutKeys known loops
  where
    groups =
      stronglyConnComp
        [ (name, name, Set.toList (Set.filter (`Map.member` known) (exprValueNames body)))
        | (name, body) <- Map.toList known
        ]
    loops =
      Set.fromList
        [ name
        | CyclicSCC names <- groups,
          let group = Set.fromList names,
          name <- names,
          Just body <- [Map.lookup name known],
          referenceInLambda group (parameters body)
        ]
    parameters body =
      case body of
        ExTyLam _ inner -> parameters inner
        ExLam _ inner -> parameters inner
        ExCast inner _ -> parameters inner
        _ -> body
    referenceInLambda group = go
      where
        go expr =
          case expr of
            ExLam _ inner -> exprMentionsAny group inner
            _ -> anySubexpression go expr

-- * Simplifier

data Candidate = Candidate
  { candidateBody :: !Expr,
    -- | How the sites of the candidate are decided.
    candidateSites :: !CandidateSites,
    -- | Whether the pragma of the value asks for its copies, whatever
    -- its size. A reducing site of such a value is decided by the
    -- reducing site limit.
    candidateRequested :: !Bool,
    -- | What a copy of the body costs, and what a site saves, computed
    -- once from the body. See 'Guidance'.
    candidateGuidanceOf :: !Guidance
  }

-- | The guidance of a candidate: what the inliner knows about a copy of
-- its body before it makes one. A site is decided from the guidance, the
-- body and the arguments at the site, as GHC's @callSiteInline@ decides
-- from an unfolding, so that no copy is made, simplified and thrown
-- away. See 'estimateGrowth'.
data Guidance = Guidance
  { -- | The size of the body.
    guidanceSize :: !Int,
    -- | Whether every tail of the body is a known constructor or a
    -- literal, so that a case on the result of a copy selects an
    -- alternative in each tail.
    guidanceTailsKnown :: !Bool,
    -- | The uses of each value parameter in the body.
    guidanceParameters :: Map Name ParameterGuidance,
    -- | Whether the body binds a local recursive group. See 'keepsLoop'.
    guidanceLoops :: !Bool,
    -- | The tail leaves of the body under its lambdas, at arguments that
    -- are not known. A site whose copy has more than one leaf charges
    -- the continuation of the site for each new leaf. See
    -- 'contextGrowth'.
    guidanceLeaves :: !Int
  }
  deriving (Eq, Show)

-- | The guidance of a body.
candidateGuidance :: TypeEnv -> Map Name Int -> Expr -> Guidance
candidateGuidance env arities body =
  Guidance
    { guidanceSize = inlineSize env body,
      guidanceTailsKnown = tailsKnownIn env arities (underLambdas body),
      guidanceParameters = bodyParameters body,
      guidanceLoops = hasRecursiveGroup body,
      guidanceLeaves = inlineTailLeaves env (underValueLambdas body)
    }

-- | The uses of each value parameter of a body. This is a part of
-- 'candidateGuidance' that does not walk the body for its size.
bodyParameters :: Expr -> Map Name ParameterGuidance
bodyParameters body = Map.fromList [(binderName binder, parameter binder) | binder <- parameters body]
  where
    parameters expr =
      case expr of
        ExLam binder inner -> binder : parameters inner
        ExTyLam _ inner -> parameters inner
        _ -> []
    parameter binder =
      ParameterGuidance
        { parameterScrutinised = scrutinises name body,
          parameterUsedOnce = case occurrences name body of
            Occurrences count _ -> count == 1,
          parameterCallArities = callArgumentCounts name body
        }
      where
        name = binderName binder

-- | Evaluate the lazy parts of a guidance, so that the threads that
-- read it later do not evaluate it again.
forceGuidance :: Guidance -> ()
forceGuidance guidance =
  Map.foldr
    (\parameter rest -> parameterScrutinised parameter `seq` parameterUsedOnce parameter `seq` sum (parameterCallArities parameter) `seq` rest)
    ()
    (guidanceParameters guidance)

-- | Update the guidance that depends on other bodies.
refreshGuidance :: TypeEnv -> Map Name Int -> Expr -> Guidance -> Guidance
refreshGuidance env arities body guidance =
  guidance {guidanceTailsKnown = tailsKnownIn env arities (underLambdas body)}

data ParameterGuidance = ParameterGuidance
  { -- | Whether a case uses the parameter as its scrutinee.
    parameterScrutinised :: Bool,
    -- | Whether the body uses the parameter one time.
    parameterUsedOnce :: Bool,
    -- | The value argument count at each call of the parameter.
    parameterCallArities :: [Int]
  }
  deriving (Eq, Show)

-- | The value argument count at each call of the given name.
callArgumentCounts :: Name -> Expr -> [Int]
callArgumentCounts name expr0 = go expr0 []
  where
    -- The walk puts the counts in front of the counts that come after
    -- them, so it appends no lists. It walks an application spine through
    -- its casts without a list of its arguments, and counts the value
    -- arguments on the way to the head. The order is the order of the
    -- calls in the expression: the head of a spine before its arguments.
    go :: Expr -> [Int] -> [Int]
    go expr rest = spine expr 0 rest
    spine :: Expr -> Int -> [Int] -> [Int]
    spine expr !values rest =
      case expr of
        ExApp function argument -> spine function (values + 1) (go argument rest)
        ExTyApp function _ -> spine function values rest
        ExCast body _ -> spine body values rest
        ExPack _ _ payload -> go payload rest
        ExUnpack _ _ package inner -> go package (go inner rest)
        ExVar var
          | var == name -> values : rest
          | otherwise -> rest
        ExLam _ inner -> go inner rest
        ExTyLam _ inner -> go inner rest
        ExLet bind inner -> go (bindRhs bind) (go inner rest)
        ExRec binds inner -> foldr (go . bindRhs) (go inner rest) binds
        ExCase scrutinee _ alternatives -> go scrutinee (foldr (go . altRhs) rest alternatives)
        ExForeignCall _ _ args -> foldr go rest args
        ExAbsurd scrutinee _ -> go scrutinee rest
        _ -> rest

-- | A body under its value lambdas, with its type lambdas in place, so
-- that the kinds of its type variables stay in scope.
underValueLambdas :: Expr -> Expr
underValueLambdas expr =
  case expr of
    ExLam _ body -> underValueLambdas body
    ExTyLam binder body -> ExTyLam binder (underValueLambdas body)
    _ -> expr

-- | A body under its lambdas: what a saturated call of it gives.
underLambdas :: Expr -> Expr
underLambdas expr =
  case expr of
    ExLam _ body -> underLambdas body
    ExTyLam _ body -> underLambdas body
    _ -> expr

-- | How the sites of a candidate are decided.
data CandidateSites
  = -- | Take every site, whatever its growth. The site charges the
    -- allowance with its growth.
    SitesUnconditional
  | -- | Take a site within the requested site limit without a charge to
    -- the allowance: the pragma of the value asks for each copy. Decide
    -- a larger site as a measured one.
    SitesRequested
  | -- | Take a site when its growth fits the site limit and the
    -- allowance.
    SitesMeasured
  | -- | Take a reducing site within its limit, free of the allowance,
    -- and no other site. A local function gets these sites: see
    -- 'localCandidateEnv'.
    SitesReducing
  deriving (Eq, Show)

-- | Fields that stay fixed throughout one simplifier traversal.
-- Share these fields instead of copies in each local environment.
data SimplFixed = SimplFixed
  { spKnown :: !(Map Name Expr),
    spArity :: !(Map Name Int),
    spSiteLimit :: !Int,
    -- | The largest growth a requested site may cause without a charge
    -- to the allowance.
    spRequestedSiteLimit :: !Int,
    -- | The largest growth a requested site may cause without a charge
    -- to the allowance when it gives a projection to a parameter that the
    -- callee calls. See 'givesProjection'.
    spProjectionSiteLimit :: !Int,
    -- | The largest growth a strong reducing site of a requested value
    -- may cause without a charge to the allowance, with the copies inside
    -- it.
    spReducingSiteLimit :: !Int,
    -- | The discount one function argument of a call site takes off the
    -- growth of inlining it.
    spDiscount :: !Int,
    -- | The rewrite rules that may fire, by the head of their left-hand
    -- side.
    spRules :: !RuleTable,
    -- | The demand signatures of the top-level values. A call evaluates
    -- the arguments that the signature of its head calls strict. See
    -- 'floatStrictArgument'.
    spSignatures :: !Signatures,
    -- | Whether the body under simplification is a template: a value
    -- whose @INLINE@ pragma asks for a copy at each call. See 'keepsLoop'.
    spInTemplate :: !Bool,
    -- | The top-level values that diverge, with the value arguments that
    -- a call gives before it diverges. A case or a strict let of such a
    -- call is the call. See "Aihc.Fc.Diverge".
    spDiverging :: !Diverging,
    -- | The bodies of the top-level values that a call with constant
    -- constructor arguments can specialise. See 'constantCallPattern'.
    spBodies :: !(Map Name Expr),
    -- | The values that the left-hand side of a rewrite rule names. See
    -- 'takesArgument'.
    spRuleNames :: !(Set Name),
    -- | The library 'build', if the program has it. See 'castIntoBuild'.
    spListBuild :: !(Maybe Name),
    -- | Whether the walk records a remark for each site that it decides.
    -- See "Aihc.Fc.Remark".
    spRemarks :: !Bool,
    -- | The offered bodies of the modules below the program, for the
    -- names that the program does not declare. See 'OfferLookup'.
    spOffers :: !OfferLookup
  }

-- | The offered bodies of the interfaces that a walk can use for a
-- top-level name that the program does not declare.
--
-- The graft gives a program only the offered bodies near its own values.
-- A copy of such a body can name a value that the graft did not give.
-- The walk then asks here, and it continues in the same walk. Thus the
-- depth of a chain of copies has no fixed limit. The limits of the site
-- policy bound the growth, as they do for each other copy.
--
-- Each function gives nothing for a name that the program declares.
data OfferLookup = OfferLookup
  { -- | The candidate of a value, when the policy and the phase of the
    -- pass permit a copy of its offered body.
    offerCandidate :: Name -> Maybe Candidate,
    -- | The offered body of a value that is a known constructor
    -- application, such as a dictionary.
    offerKnown :: Name -> Maybe Expr,
    -- | The offered rules of a head that are active in the phase of the
    -- pass.
    offerRules :: Name -> [RuleDecl],
    -- | Whether the left-hand side of such a rule names a value.
    offerRuleNames :: Name -> Bool
  }

-- | No offered bodies.
noOffers :: OfferLookup
noOffers = OfferLookup (const Nothing) (const Nothing) (const []) (const False)

-- | The candidate of a name at a site: a candidate of the walk, or else
-- an offered body. See 'OfferLookup'.
candidateAt :: Simpl -> Name -> Maybe Candidate
candidateAt env name =
  case Map.lookup name (spInline env) of
    Just candidate -> Just candidate
    Nothing
      | spOfferSites env, isTopName name, Set.notMember name (spOfferPath env) -> offerCandidate (spOffers (spFixed env)) name
      | otherwise -> Nothing

-- | The body of a top-level value that is a known constructor
-- application: a known value of the program, or else an offered body.
knownTop :: Simpl -> Name -> Maybe Expr
knownTop env name =
  case Map.lookup name (spKnown (spFixed env)) of
    Just body -> Just body
    Nothing
      | isTopName name -> offerKnown (spOffers (spFixed env)) name
      | otherwise -> Nothing

-- | Entries of local names whose values mention other local names.
--
-- A binder that binds such a name again removes the entry. A use of the
-- entry under that binder would put the name there, and the binder would
-- capture it.
data Scoped value = Scoped
  { scopedEntries :: !(Map Name value),
    -- | For each name that a value mentions, the entries that had the
    -- name when they came into scope. A binder then finds the entries
    -- that it removes without a look at every entry. An index entry stays
    -- when its entry goes away, so a reader must test it against
    -- 'scopedEntries'. The field is lazy, because only a binder with the
    -- name of a binder in scope reads it.
    scopedUsers :: MonoidMap Name (Set Name)
  }

emptyScoped :: Scoped value
emptyScoped = Scoped Map.empty MonoidMap.empty

-- | The environment of the walk.
--
-- Each name in the scope maps below is a name in 'teBinders' of 'spEnv'.
-- This is true for the keys, the names in the values, and the names of
-- the facts. The only exception is a key of 'spDone'. 'shadowNames'
-- needs this invariant: a binder whose name is not in 'teBinders' removes
-- nothing from these maps. Thus code that puts a local name in one of
-- the maps must also put its binder in 'spEnv'.
data Simpl = Simpl
  { spEnv :: !TypeEnv,
    spInline :: !(Map Name Candidate),
    -- | Local bindings whose right-hand side is a known constructor
    -- application.
    spLocals :: !(Scoped Expr),
    -- | The arity of each local function in scope: a lifted binding of a
    -- lambda. A partial application of such a function does no work, as
    -- one of a top-level function does not. See 'valueArity'.
    spLocalArities :: !(Map Name Int),
    -- | Local bindings whose right-hand side is a partial application of
    -- a known function to variables and literals. A call of such a binder
    -- is a call of the function with the arguments of both. See
    -- 'withLocalPartial'.
    spLocalPartials :: !(Map Name Expr),
    -- | Local dictionary bindings whose right-hand side is a call of a
    -- known top-level value, such as an instance function applied to
    -- dictionaries. A case on such a binder selects a field as a case on
    -- the call does, and the binding stays for the other uses.
    spLocalDictionaries :: !(Map Name Expr),
    -- | Alternatives that a variable cannot select in this scope.
    spExcluded :: !(MonoidMap Expr (Set AltCon)),
    -- | Strict bindings in scope whose right-hand side is a pure
    -- primitive call, keyed by that call. A later binding of the same call
    -- names the earlier binder instead: the earlier binding is evaluated
    -- on every path that reaches the later one.
    spCse :: !(Map Expr Name),
    -- | Local binders that hold a value in weak-head normal form: case
    -- binders, variable scrutinees inside their alternatives, binders of
    -- strict fields, and let binders of values.
    spEvaluated :: !(Set Name),
    -- | Local binders whose one use takes a right-hand side that is
    -- already simplified. A use is replaced by a fresh copy of that
    -- right-hand side, and the copy is not simplified again: it can hold
    -- sites that were decided already, and each walk over it would decide
    -- them again.
    spDone :: !(Map Name Expr),
    -- | The names that a walk of simplified code has news about, or
    -- 'Nothing' for a walk of code that is not simplified yet. The code
    -- that mentions none of the names stays as it is. See 'outsideFocus'.
    -- A rewrite that puts simplified code in a new context must add what is
    -- new there, or use 'unfocused'.
    spFocus :: !(Maybe (Set Name)),
    -- | Whether a lifted binding with one use moves to that use before
    -- its body is simplified. A body that a failed early move simplifies
    -- again has no early moves, so that each level of a chain of such
    -- bindings simplifies its body at most two times. See 'simplifyExpr'.
    spEarlyMoves :: !Bool,
    -- | How many value arguments the expression under simplification
    -- receives from every use, when it is a right-hand side in leading
    -- position: the call arity of its binding, less the lambdas passed.
    -- Zero anywhere else. See 'callArityAnalysis'.
    spCredit :: !Int,
    -- | Whether a lambda of the binding has been passed. A lambda with a
    -- credit is entered at most once per call only inside the first
    -- lambda: the work before the first lambda belongs to the closure of
    -- the binding, which every call shares.
    spInside :: !Bool,
    -- | The credit of each local binder of the body under
    -- simplification, by 'callArityAnalysis' of the body as it was when
    -- its simplification began. A binder a copy brings in later is
    -- absent, and gets no credit until the next walk.
    spCredits :: !(Map Name Int),
    -- | Whether the walk simplifies a trial copy that 'pushIntoCase' may
    -- throw away. A trial copy pushes no context of its own. See
    -- 'letOfCase'.
    spSpeculative :: !Bool,
    -- | Whether the walk is in a field of a lifted type of a constructor
    -- application. The flag is lazy, because it needs the type of the
    -- field, and only few calls use it.
    --
    -- A call there is the body of a thunk, and a copy of the callee saves
    -- one call when the thunk runs, if it runs. GHC's inliner finds no
    -- benefit in such a call when no argument is interesting, and keeps
    -- it. A copy there also makes the function around the field larger,
    -- and a combinator such as the @<|>@ of a parser can then grow past
    -- what the inliner copies at its own calls. See 'inlineSite'.
    spLazyField :: Bool,
    -- | The alternatives of the case whose scrutinee the expression under
    -- simplification is the tail of, when there is one: the copy of a
    -- candidate made in the scrutinee of a case keeps them for the sites
    -- in its tails, whose results the case takes apart as well. Nothing
    -- in any other position. See 'resultDiscount'.
    spCaseContext :: !(Maybe [Alt]),
    -- | How many times the size of the expression under simplification
    -- counts in the size of the value around it. The body of a strict
    -- let counts once for each tail leaf of its right-hand side, and an
    -- alternative once for each tail leaf of its scrutinee, unless the
    -- CPS conversion shares them. See 'continuationEnv'. A site charges
    -- its growth this many times. The field is lazy: most sites do not
    -- read it.
    spWeight :: Int,
    -- | What one more tail leaf of the expression under simplification
    -- adds to the size of the value around it: the continuation that the
    -- CPS conversion copies into each leaf. It is zero where the
    -- expression is not in the tail of a strict let right-hand side or a
    -- scrutinee. A copy with several tail leaves at a site charges this
    -- for each leaf more than the call has. The field is lazy, and only a
    -- site whose copy adds tail leaves reads it. See 'contextGrowth'.
    spTailCost :: Int,
    -- | Whether the expression under simplification is in the tail of the
    -- scrutinee of a case. A copy there whose every tail is a known
    -- constructor adds no copy of the alternatives: the case of the case
    -- selects one alternative in each tail.
    spInScrutinee :: !Bool,
    -- | The local functions in 'spInline', each with the free names of
    -- its body. See 'localCandidateEnv'.
    spLocalCandidates :: !(Scoped (Set Name)),
    -- | The results of the comparisons around the expression under
    -- simplification. They decide a later comparison of the same operands
    -- and remove alternatives that a case on a variable cannot select.
    -- See "Aihc.Fc.Facts".
    spFacts :: !Facts,
    -- | Whether a lambda at this position can escape, so that its closure
    -- is allocated and kept. The right-hand side of a recursive binding
    -- is allocated once for the group, and a lambda directly under
    -- another lambda is the next parameter of the same function. Such a
    -- lambda does not read the fields of a known constructor inside it.
    -- See 'readFieldsInside'. 'simplifyExpr' sets it again for every
    -- expression that is not a lambda, a type lambda or a cast.
    spEscapes :: !Bool,
    -- | Whether a site of the walk can copy an offered body that the
    -- program does not declare. See 'OfferLookup'. A trial copy that the
    -- walk can throw away does not.
    spOfferSites :: !Bool,
    -- | The values whose copy the expression under simplification is in.
    -- A site in the copy of a value takes no offered body of that value
    -- again. Thus a cycle of offered values ends.
    spOfferPath :: !(Set Name),
    spFixed :: !SimplFixed
  }

-- | The environment at the start of a walk, with no candidates and no
-- facts about local names.
startSimpl :: TypeEnv -> SimplFixed -> Simpl
startSimpl env fixed =
  Simpl
    { spEnv = env,
      spInline = Map.empty,
      spLocals = emptyScoped,
      spLocalArities = Map.empty,
      spLocalPartials = Map.empty,
      spLocalDictionaries = Map.empty,
      spExcluded = MonoidMap.empty,
      spCse = Map.empty,
      spEvaluated = Set.empty,
      spDone = Map.empty,
      spFocus = Nothing,
      spEarlyMoves = True,
      spCredit = 0,
      spInside = False,
      spCredits = Map.empty,
      spSpeculative = False,
      spLazyField = False,
      spCaseContext = Nothing,
      spWeight = 1,
      spTailCost = 0,
      spInScrutinee = False,
      spLocalCandidates = emptyScoped,
      spFacts = emptyFacts,
      spEscapes = True,
      spOfferSites = False,
      spOfferPath = Set.empty,
      spFixed = fixed
    }

data SimplState = SimplState
  { ssSupply :: !Int,
    -- | The growth the remaining sites may still cause.
    ssAllowance :: !Int,
    ssInlined :: !Int,
    -- | The growth the walk took without a charge to the allowance. The
    -- limit of the value grows by it, so that a later round does not
    -- charge it either.
    ssExempt :: !Int,
    -- | The growth that the remaining sites may still take free of the
    -- allowance. A site that is free of the allowance and does not fit
    -- in it is decided as a measured site. Thus the sites that are free
    -- of the allowance cannot grow a value without a bound.
    ssExemptAllowance :: !Int,
    ssRulesFired :: !Int,
    -- | The number of times that a top-level known value gave its
    -- constructor to a case. The case can then select a method or a
    -- field, and the result can be a new site for the next round.
    ssKnownUsed :: !Int,
    -- | How many copies of its right-hand side each moved binder has
    -- taken so far, over every walk of the body. See 'mkLet'.
    ssCopied :: !(MonoidMap Name (Sum Int)),
    -- | The moved binders whose right-hand side went to a use with its own
    -- binders. A later use of the same right-hand side takes a fresh copy.
    -- See 'takeDone'.
    ssMoved :: !(Set Name),
    -- | How many more rules may fire in this walk. Rules are not checked
    -- for termination, so a bound keeps a looping pair of rules finite.
    ssRuleFuel :: !Int,
    -- | The size of the body of a top-level candidate at the known
    -- arguments of a site, by candidate and arguments. The body of a
    -- top-level candidate is fixed for the walk, so a later site with the
    -- same arguments reads the size instead of a walk over the body. See
    -- 'estimateGrowth'.
    ssResidualSizes :: !(Map (Name, [(Name, Known)]) Int),
    -- | The specialisation of a top-level value at the constant arguments
    -- of a call, when it is no larger than a call. See
    -- 'constantCallPattern'.
    ssCallPatterns :: !(Map (Name, [Either Type (Maybe Expr)]) (Maybe Expr)),
    -- | The decisions of the sites so far, the last one first: the callee
    -- and the reason. The list stays empty without 'spRemarks'.
    ssRemarks :: ![(Name, InlineReason)]
  }

-- | The state of one walk, with the unique supply, the growth allowance,
-- and the growth allowance of the sites that are free of the first one.
initialSimplState :: Int -> Int -> Int -> SimplState
initialSimplState supply allowance exemptAllowance =
  SimplState
    { ssSupply = supply,
      ssAllowance = allowance,
      ssInlined = 0,
      ssExempt = 0,
      ssExemptAllowance = exemptAllowance,
      ssRulesFired = 0,
      ssKnownUsed = 0,
      ssCopied = MonoidMap.empty,
      ssMoved = Set.empty,
      ssRuleFuel = ruleFuel,
      ssResidualSizes = Map.empty,
      ssCallPatterns = Map.empty,
      ssRemarks = []
    }

-- | How many rules may fire in one walk over one body.
ruleFuel :: Int
ruleFuel = 1000

type SimplM = State SimplState

-- | Whether a body has a case on the given name.
scrutinises :: Name -> Expr -> Bool
scrutinises name = go
  where
    go expr =
      case expr of
        ExCase scrutinee _ (NE.toList -> alternatives) ->
          isScrutinee scrutinee || go scrutinee || any (go . altRhs) alternatives
        ExAbsurd {} -> False
        _ -> anySubexpression go expr
    isScrutinee expr =
      case fst (peelCasts expr) of
        ExVar var -> var == name
        _ -> False

-- | 'tailsAreKnown' from the arities alone. A tail is known when it is
-- a literal or a constructor application, whatever its fields: a case
-- on it selects its alternative and binds the fields.
tailsKnownIn :: TypeEnv -> Map Name Int -> Expr -> Bool
tailsKnownIn env arities expr =
  case expr of
    ExCase _ _ (NE.toList -> alternatives) -> all (tailsKnownIn env arities . altRhs) alternatives
    ExLet _ body -> tailsKnownIn env arities body
    ExUnpack _ _ _ body -> tailsKnownIn env arities body
    ExRec _ body -> tailsKnownIn env arities body
    ExCast body _ -> tailsKnownIn env arities body
    ExTyLam _ body -> tailsKnownIn env arities body
    ExLit {} -> True
    _ ->
      isKnownConstructor arities expr
        || case collectSpine expr of
          (ExVar con, _) -> isConstructorName con
          _ -> False

-- | What the environments of the alternatives of one case share. A case
-- computes it one time for all its alternatives with 'altContext'. Each
-- part examines all the alternatives. Thus a computation for each
-- alternative makes the cost of a case increase as the square of the
-- number of its alternatives.
data AltContext = AltContext
  { altOuter :: !Simpl,
    altScrutinee :: !Expr,
    altCaseBinder :: !(Maybe Binder),
    -- | The constructors of the alternatives that are not the default
    -- alternative.
    altMatched :: Set AltCon,
    -- | The alternatives as the facts use them.
    altFacts :: Facts.CaseAlternatives,
    -- | Whether the choice of an alternative can teach a fact.
    altTeaches :: Bool,
    -- | The arguments of the type of the scrutinee.
    altTypeArguments :: Maybe [Type],
    -- | The weights of the code in an alternative. See 'continuationEnv'.
    altContinuation :: Simpl
  }

extendTypeBinder :: Simpl -> Binder -> Simpl
extendTypeBinder env binder = env {spEnv = extendBinder (spEnv env) binder}

-- | Whether the scope knows nothing about a local variable, except that
-- it is evaluated: no known value, no arity, no partial application, no
-- dictionary, no candidate, no simplified right-hand side, no excluded
-- alternative, and no fact.
opaqueVariable :: Simpl -> Name -> Bool
opaqueVariable env var =
  Map.notMember var (scopedEntries (spLocals env))
    && Map.notMember var (spLocalArities env)
    && Map.notMember var (spLocalPartials env)
    && Map.notMember var (spLocalDictionaries env)
    && Map.notMember var (spInline env)
    && Map.notMember var (spDone env)
    && MonoidMap.nullKey (ExVar var) (spExcluded env)
    && not (factsMention var (spFacts env))

-- | A local name that no binder in the program uses.
freshLocal :: Name -> SimplM Name
freshLocal name = state (\st -> (name {nameOrigin = OriginLocal (Unique (ssSupply st))}, st {ssSupply = ssSupply st + 1}))

-- * Fresh names

-- | Give the binders of a let chain and of its body names that no other
-- binder of the program has, and give the chain back in its two parts.
freshenLets :: [Bind] -> Expr -> SimplM ([Bind], Expr)
freshenLets binds inner = peel (length binds) <$> freshenExpr (foldr ExLet inner binds)
  where
    peel :: Int -> Expr -> ([Bind], Expr)
    peel count expr =
      case expr of
        ExLet bind body
          | count > 0 ->
              let (rest, deepest) = peel (count - 1) body
               in (bind : rest, deepest)
        _ -> ([], expr)

-- | Give every binder of an expression a name that no other binder of the
-- program has. The copy can then go into any scope without a clash.
freshenExpr :: Expr -> SimplM Expr
freshenExpr expr = state (\st -> let (result, supply) = freshenExprFrom (ssSupply st) expr in (result, st {ssSupply = supply}))

-- | The right-hand side of a moved binder for one of its uses. See
-- 'spDone'. The first use takes the right-hand side as it is, because the
-- binding goes away and no other copy holds its binders. A later use takes
-- a fresh copy. A copy of each use made every move of the continuation of
-- a bind in a @do@ block copy the rest of the block, so a block of n
-- statements cost n^2.
--
-- A tidied program gives sibling scopes the same names. The use can be
-- under a binder that has the same name as a binder of the right-hand
-- side, such as a parameter of a sibling function. The right-hand side
-- then gets fresh binders also at the first use. Without them, a binder of
-- the copy hides the binder at the use. A beta reduction then puts the
-- arguments of the use under the binder of the copy, and the binder
-- captures a free name of an argument.
takeDone :: Simpl -> Name -> Expr -> SimplM Expr
takeDone env name done = do
  moved <- gets (Set.member name . ssMoved)
  if moved || exprBindsName (`Map.member` teBinders (spEnv env)) done
    then freshenExpr done
    else do
      modify' (\st -> st {ssMoved = Set.insert name (ssMoved st)})
      pure done

-- | Start the walk of the body of a moved binder. No use has taken its
-- right-hand side yet.
startDone :: Name -> SimplM ()
startDone name = modify' (\st -> st {ssMoved = Set.delete name (ssMoved st)})

-- | The end of the walk of the body of a moved binder. The binding goes
-- away when the body does not use it. A binding that stays gets fresh
-- binders when a use took its right-hand side as it is, so that no two
-- binders of the program have the same name.
keepDone :: Bind -> Expr -> SimplM Expr
keepDone (Bind binder rhs) body
  | unused name body = pure body
  | otherwise = do
      moved <- gets (Set.member name . ssMoved)
      rhs' <- if moved then freshenExpr rhs else pure rhs
      pure (ExLet (Bind binder rhs') body)
  where
    name = binderName binder
