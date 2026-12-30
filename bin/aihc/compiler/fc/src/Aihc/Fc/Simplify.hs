{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The System FC simplifier: the local rewrites of one expression.
--
-- The simplifier walks a body once and applies the rewrites that need no
-- copy of a callee, or that the inliner asks for with a copy in hand: a
-- lambda applied to an argument, a let in the head of an application, the
-- case of a known constructor or literal, a case on a comparison with a
-- literal, a comparison that the comparisons around it decide, a strict pure primitive call bound twice, a case whose
-- default alternative is a case on the same value, a case of a case with
-- join points, a match on an unboxed tuple that takes a component apart
-- at once, a cast against its symmetry, a case that only evaluates a
-- value that is already evaluated, and a lazy constructor application of
-- a primitive call that is safe to run early or that the body evaluates
-- first.
--
-- A copy of a candidate at a use site is one of its rewrites. The site
-- is decided before the copy is made, from the body of the candidate and
-- the arguments at the site ('estimateGrowth' and 'decideSite'), and the
-- copy is simplified once where it lands. The 'Simpl' environment
-- carries the candidates and the site policy that the inliner gives it;
-- 'simplifyProgram', the standalone pass, gives it none. The decision
-- about which values are candidates, and the walk over the call graph,
-- belong to "Aihc.Fc.Inline".
--
-- Tidied programs reuse local names across sibling scopes, so every copy
-- that moves into another scope gets binders with uniques above the
-- program's largest, and the pass ends with 'tidyProgram'.
module Aihc.Fc.Simplify
  ( -- * The standalone pass
    SimplifyReport (..),
    simplifyProgram,
    simplifyProgramValues,

    -- * The simplifier
    Simpl (..),
    SimplFixed (..),
    Scoped,
    emptyScoped,
    SimplState (..),
    initialSimplState,
    SimplM,
    Candidate (..),
    CandidateSites (..),
    OfferLookup (..),
    noOffers,
    Guidance (..),
    candidateGuidance,
    forceGuidance,
    refreshGuidance,
    simplifyExpr,
    callPatternBodyLimit,
    callPatternSpec,

    -- * Views of expressions
    isConstructorName,
    isKnownConstructor,
    isKnownValue,
    withoutKnownLoops,
    isConstructorValue,
    isDictionaryValueBody,
    isDictionaryType,
    isCheapValue,
    isInlinable,
    isTrivial,
    functionArity,
    hasLocalCandidate,
    collectSpine,
    castedSpine,
    coercionVariables,
    exprValueNames,
    maxLocalUnique,
    safePrimitiveCall,
    freshenExprFrom,

    -- * Substitution
    substExpr,
    substTypeExpr,

    -- * Call arity
    localCredits,
    topCallAritiesFrom,
    topUses,
    Use,
    ruleValueNames,
    listBuildName,
  )
where

import Aihc.Fc.Demand (Signature (..), Signatures, evaluateSignatures, isStrict, topLevelStrictness)
import Aihc.Fc.Diverge (Diverging, bottomAt, diverges, divergingValues, exprTypeVariables, floatBottoms)
import Aihc.Fc.Equivalence (alphaCorrespondence, alphaEquivalent)
import Aihc.Fc.Facts qualified as Facts
import Aihc.Fc.Facts (Facts, decideComparison, emptyFacts, factsMention, finiteValues, forgetNames, knownValue, learnAlternative, learnBinding, possibleLiteral)
import Aihc.Fc.Fold (foldForeignCall)
import Aihc.Fc.Name
import Aihc.Fc.Normalize (normalizeCaseAlternatives)
import Aihc.Fc.Remark (InlineReason (..))
import Aihc.Fc.Rules (RuleMatch (..), RuleTable, matchRule, ruleTable)
import Aihc.Fc.Size (Known (..), continuationCopies, continuationSize, exprSize, exprSizeAtMost, exprSizeWith, inlineSize, inlineSizeWith, inlineTailLeaves, inlineTailLeavesWith, isLiftedBinder, isLiftedExpr, isLiftedRepresentation, isLiftedType, isStrictBinder, liftedCoercionOperand)
import Aihc.Fc.StrictField (evaluateStrictFieldNames)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.TypeOf (TypeEnv (..), canBeEquality, evaluateTypeEnv, caseResultType, coercionEndpoints, exprType, exprTypeUnreduced, extendBinder, extendBinders, freshTypeVariableName, headCanReduce, lookupHeaderType, reduceType, repOf, substType, substTypes, typeEnvFromProgram, typeHead, typeVariableNames, viewForAll, viewForAllUnreduced, viewFun)
import Aihc.Fc.Views (Arg, castedSpine, collectSpine, constructorSpine, exprMentions, exprMentionsAny, exprValueNames, exprValueNamesIn, exprValuesIn, functionArity, isConstructorName, maxLocalUnique, spineHead)
import Aihc.Fc.Wired (liftedRepName, unboxedTupleArity, wiredGhcTypes)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard, mapAndUnzipM, when, zipWithM)
import Control.Monad.Trans.State.Strict (State, get, gets, modify', put, runState, state)
import Data.Bifunctor (first)
import Data.Either (isLeft, isRight, lefts, rights)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- * The standalone pass

-- | What the standalone simplifying pass did.
data SimplifyReport = SimplifyReport
  { simplifyRulesFired :: !Int
  }
  deriving (Eq, Show)

-- | Walk every value body of a program once with the local rewrites and
-- no top-level candidate to copy. A case on a top-level value that is a
-- known constructor application still selects its alternative. A local
-- function is copied at a reducing site whose growth is within the given
-- site limit (see 'localCandidateEnv'). Zero takes such a site only when
-- the program does not grow.
--
-- This is the pass that runs after the eta expansion that follows the
-- inliner, which wraps a value in a lambda that applies the old body to
-- the new parameter, under the casts of a newtype it unfolded.
simplifyProgram :: PackageId -> Int -> Int -> Program -> (Program, SimplifyReport)
simplifyProgram = simplifyProgramValues (const True)

-- | 'simplifyProgram' for the values that the test selects. The other
-- values keep their bodies, and they still give their facts to the walk.
simplifyProgramValues :: (Name -> Bool) -> PackageId -> Int -> Int -> Program -> (Program, SimplifyReport)
simplifyProgramValues selected primPackage phase siteLimit program =
  let env = typeEnvFromProgram primPackage program
      bodies = Map.fromList [(valName declaration, valBody declaration) | DeclVal declaration <- programDecls program]
      arities = Map.map functionArity bodies
      simpl =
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
            spFixed = SimplFixed {spKnown = withoutKnownLoops (Map.filter isKnownValue bodies), spArity = arities, spSiteLimit = siteLimit, spRequestedSiteLimit = 0, spProjectionSiteLimit = 0, spReducingSiteLimit = 0, spDiscount = 0, spRules = ruleTable phase (programDecls program), spSignatures = topLevelStrictness env (programDecls program), spInTemplate = False, spDiverging = diverging, spBodies = patternBodies, spRuleNames = ruleLhsNames, spListBuild = listBuildName (programDecls program), spRemarks = False, spOffers = noOffers}
          }
      diverging = divergingValues env (Map.toList bodies)
      ruleNames = ruleValueNames (programDecls program)
      ruleLhsNames = Set.unions [exprValueNames (ruleLhs rule) | DeclRule rule <- programDecls program]
      patternBodies =
        Map.fromList
          [ (valName declaration, valBody declaration)
          | DeclVal declaration <- programDecls program,
            callPatternSpec (valInline declaration),
            Set.notMember (valName declaration) ruleNames,
            exprSizeAtMost env callPatternBodyLimit (valBody declaration)
          ]
      escaping = Set.fromList [valName declaration | DeclVal declaration <- programDecls program, valVis declaration == Pub] <> ruleValueNames (programDecls program)
      -- One analysis of each body gives the uses of the top-level values
      -- and the credits of the local binders for a credit of zero. Most
      -- values have that credit.
      analyses = Map.map (first topUsesOf . callArityAnalysis (not . isConstructorName) 0 False) bodies
      callArities = topCallAritiesFrom escaping (map fst (Map.elems analyses))
      simplifyDecl decl =
        case decl of
          DeclVal declaration | selected (valName declaration) ->
            let credit = Map.findWithDefault 0 (valName declaration) callArities
                credits
                  | credit == 0, Just (_, found) <- Map.lookup (valName declaration) analyses = found
                  | otherwise = localCredits credit (valBody declaration)
             in (\body -> DeclVal declaration {valBody = body}) <$> (simplifyExpr (bodyEnv simpl credit credits) (valBody declaration) >>= shareAlternatives env)
          _ -> pure decl
      -- Each declaration gets its own walk, with its own supply from the
      -- same start. A local name only has to be unique in its own
      -- declaration, and the tidy at the end gives each local name the
      -- same number as a walk with one supply for all the declarations.
      supply = maxLocalUnique program + 1
      walk decl =
        let !(decl', final) = runState (simplifyDecl decl) (initialSimplState supply 0 unlimitedExemptAllowance)
         in (decl', ssRulesFired final)
      -- The threads share the facts of the program. They are evaluated
      -- first, so that no two threads evaluate the same fact.
      shared = evaluateTypeEnv env `seq` evaluateSignatures (spSignatures (spFixed simpl)) `seq` callArities `seq` diverging
      walked = shared `seq` parallelMap walk (programDecls program)
      decls = map fst walked
      result = tidyProgram (floatBottoms env diverging program {programDecls = decls})
   in (result, SimplifyReport (sum (map snd walked)))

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

-- | A constructor application under lambdas and casts. A case can select
-- its cheap fields even when other fields are costly. The selection must
-- not copy a costly field or reconstruct a value with an omitted field.
-- See 'knownConstructor'. A newtype dictionary is also known: a cast by
-- its axiom selects its field. See 'knownNewtypeDictionary'.
isKnownValue :: Expr -> Bool
isKnownValue = isDictionaryValueBody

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
            ExVar {} -> False
            ExLit {} -> False
            ExCoercion {} -> False
            ExApp function argument -> go function || go argument
            ExTyApp function _ -> go function
            ExTyLam _ inner -> go inner
            ExLet bind inner -> go (bindRhs bind) || go inner
            ExRec binds inner -> any (go . bindRhs) binds || go inner
            ExCase scrutinee _ alternatives -> go scrutinee || any (go . altRhs) alternatives
            ExAbsurd scrutinee _ -> go scrutinee
            ExCast inner _ -> go inner
            ExPack _ _ payload -> go payload
            ExUnpack _ _ package inner -> go package || go inner
            ExForeignCall _ _ arguments -> any go arguments

-- | A body that is a constructor application under lambdas and casts,
-- with any arguments. A case on a top-level value of this form selects
-- its alternative, and takes the fields that are cheap values. See
-- 'knownConstructor'.
isConstructorValue :: Expr -> Bool
isConstructorValue expr =
  case expr of
    ExTyLam _ body -> isConstructorValue body
    ExLam _ body -> isConstructorValue body
    ExCast body _ -> isConstructorValue body
    _ ->
      case spineHead expr of
        ExVar name -> isConstructorName name
        _ -> False

-- | A body that builds a class dictionary under lambdas and casts: a
-- constructor application, or the cast of a newtype dictionary. The
-- dictionary of a class with one method and no superclass is a newtype,
-- and its value is the method cast with the symmetry of the class axiom.
isDictionaryValueBody :: Expr -> Bool
isDictionaryValueBody expr =
  isConstructorValue expr || newtypeDictionary expr
  where
    newtypeDictionary body =
      case body of
        ExTyLam _ inner -> newtypeDictionary inner
        ExLam _ inner -> newtypeDictionary inner
        ExCast _ (CoSym (CoAxiom axiom _)) -> "$ax$Dict$" `T.isPrefixOf` nameText axiom
        _ -> False

-- | A class dictionary type: an application of a @$Dict$@ constructor.
isDictionaryType :: Type -> Bool
isDictionaryType ty =
  case ty of
    TyApp function _ -> isDictionaryType function
    TyCon tyCon -> "$Dict$" `T.isPrefixOf` nameText tyCon
    _ -> False

-- | A body that can be inlined: a function, which is inlined at a call
-- that gives it an argument, a function under a cast, which is inlined
-- at a call that casts it back, or a trivial value. A constructor
-- application is not inlined as a value: a case on it selects a field
-- through 'knownConstructor' instead, and a copy at any other site only
-- allocates what the shared value already holds.
isInlinable :: Expr -> Bool
isInlinable body = functionArity body > 0 || isTrivial body || isCastedFunction body

-- | An expression that does no work when it is evaluated: a literal, a
-- variable, a lambda, or a constructor or partial application of cheap
-- arguments.
isCheapValue :: Map Name Int -> Expr -> Bool
isCheapValue arities expr =
  case expr of
    ExLit {} -> True
    ExVar {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    -- A primitive without arguments is a constant, such as @nullAddr#@.
    ExForeignCall call _ [] -> foreignCallConvention call == Prim
    ExTyLam _ body -> isCheapValue arities body
    ExCast body _ -> isCheapValue arities body
    ExPack _ _ payload -> isCheapValue arities payload
    ExTyApp body _ -> isCheapValue arities body
    ExApp {} ->
      case collectSpine expr of
        (ExVar name, args)
          | isConstructorName name -> cheapArgs args
          | Just arity <- Map.lookup name arities -> length [() | Right _ <- args] < arity && cheapArgs args
        _ -> False
    _ -> False
  where
    cheapArgs = all (either (const True) (isCheapValue arities))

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

-- | Whether a body has a case on one of its value parameters, or a call
-- of one with a value argument. This is the test of
-- 'parameterScrutinised' and 'parameterCallArities' for all the
-- parameters of 'bodyParameters', in one walk that stops at the first
-- find.
reducesParameter :: Expr -> Bool
reducesParameter body = not (Set.null names) && go body
  where
    names = parameters Set.empty body
    parameters !found expr =
      case expr of
        ExLam binder inner -> parameters (Set.insert (binderName binder) found) inner
        ExTyLam _ inner -> parameters found inner
        _ -> found
    go expr = spine False expr
    -- The walk goes through the casts of an application spine, and knows
    -- whether the head has a value argument.
    spine called expr =
      case expr of
        ExApp function argument -> spine True function || go argument
        ExTyApp function _ -> spine called function
        ExCast inner _ -> spine called inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package inner -> go package || go inner
        ExVar var -> called && Set.member var names
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) || go inner
        ExRec binds inner -> any (go . bindRhs) binds || go inner
        ExCase scrutinee _ alternatives -> isParameter scrutinee || go scrutinee || any (go . altRhs) alternatives
        ExForeignCall _ _ arguments -> any go arguments
        -- 'scrutinises' does not walk this expression.
        ExAbsurd scrutinee _ -> any (\name -> any (>= 1) (callArgumentCounts name scrutinee)) names
        ExLit {} -> False
        ExCoercion {} -> False
    isParameter expr =
      case fst (peelCasts expr) of
        ExVar var -> Set.member var names
        _ -> False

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

parameterGuidance :: Candidate -> Binder -> ParameterGuidance
parameterGuidance candidate binder = guidanceParameters (candidateGuidanceOf candidate) Map.! binderName binder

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

-- | An expression under the lets and recursive groups around it.
underLets :: Expr -> Expr
underLets expr =
  case expr of
    ExLet _ body -> underLets body
    ExRec _ body -> underLets body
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
      | spOfferSites env, OriginTop {} <- nameOrigin name, Set.notMember name (spOfferPath env) -> offerCandidate (spOffers (spFixed env)) name
      | otherwise -> Nothing

-- | The body of a top-level value that is a known constructor
-- application: a known value of the program, or else an offered body.
knownTop :: Simpl -> Name -> Maybe Expr
knownTop env name =
  case Map.lookup name (spKnown (spFixed env)) of
    Just body -> Just body
    Nothing
      | OriginTop {} <- nameOrigin name -> offerKnown (spOffers (spFixed env)) name
      | otherwise -> Nothing

-- | Whether the left-hand side of an active rule names a value.
namedByRule :: Simpl -> Name -> Bool
namedByRule env name =
  Set.member name (spRuleNames (spFixed env)) || offerRuleNames (spOffers (spFixed env)) name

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

-- | The growth allowance of the free sites of a walk that has no bound on
-- them. The standalone walk has no allowance, and only its reducing sites
-- within the site limit grow a body.
unlimitedExemptAllowance :: Int
unlimitedExemptAllowance = maxBound `div` 2

type SimplM = State SimplState

-- | Simplify an expression. A walk of simplified code leaves the code that
-- it has no news about as it is. See 'spFocus'.
simplifyExpr :: Simpl -> Expr -> SimplM Expr
simplifyExpr env expr
  | outsideFocus env expr = pure expr
  | otherwise = simplifyNode env expr

simplifyNode :: Simpl -> Expr -> SimplM Expr
simplifyNode env0 expr =
  case expr of
    -- A local variable without arguments stays, unless it is a candidate
    -- or a moved binder. No rule and no signature has a local head. Many
    -- expressions are such a variable, so they get no new environment.
    ExVar name
      | OriginLocal {} <- nameOrigin name,
        Map.notMember name (spDone env0),
        Map.notMember name (spInline env0) ->
          pure expr
      | otherwise -> simplifyApp env expr []
    ExLit {} -> pure expr
    ExCoercion {} -> pure expr
    ExApp {}
      | Just pushed <- pushHeadCasts expr -> simplifyExpr env pushed
      | Just pushed <- pushHeadCoercion (spEnv env) expr -> simplifyExpr env pushed
      | otherwise -> uncurry (simplifyApp env) (collectSpine expr)
    ExTyApp {} -> uncurry (simplifyApp env) (collectSpine expr)
    ExLam binder body -> do
      let inner = lambdaEnv env binder body
      body' <- simplifyExpr inner body
      -- The binder can have the name of a field of a known constructor
      -- outside the lambda. The environment of the body does not hold such
      -- a constructor.
      if spEscapes env
        then ExLam binder <$> readFieldsInside inner body'
        else pure (ExLam binder body')
    ExTyLam binder body -> ExTyLam binder <$> simplifyExpr (extendTypeBinder env binder) body
    ExLet bind body -> do
      let binder = bindBinder bind
      let strict = isStrictBinder (spEnv env) binder
          rhsContext
            | strict = (rhsEnv env (binderName binder)) {spTailCost = strictRhsTailCost env body}
            | otherwise = rhsEnv env (binderName binder)
          focusedEnv
            | outsideFocus env (bindRhs bind) = env
            | otherwise = focusMore [binderName binder] env
      rhs <- simplifyExpr (localFunctionEnv rhsContext bind body) (bindRhs bind)
      let continue env' rhs'
            | isTrivial rhs' = simplifyExpr (focusOnTrivial binder rhs' body env') (substExpr (Map.singleton (binderName binder) rhs') body)
            -- Normalize safe constructor fields before the body, so that
            -- cases inside local loops can use the known constructor.
            | isLiftedBinder (spEnv env') binder,
              hasLazyPrimitive (spEnv env') rhs' =
                bindLazyPrimitives env' rhs' >>= fields env'
            -- A body that evaluates the binder first gets its fields
            -- first, so that the constructor has trivial fields. See
            -- 'bindForcedFields'.
            | isLiftedBinder (spEnv env') binder,
              hasForcedField (spEnv env') rhs',
              forcedFirst (spEnv env') (binderName binder) body =
                bindForcedFields env' rhs' >>= fields env'
            -- A body that takes the binder apart reads a field through
            -- the known constructor only when the right-hand side is a
            -- constructor and each field is cheap. Thus the lazy lets in
            -- front of the constructor move out, and the fields that do
            -- work get lazy lets. See 'floatConstructorLets' and
            -- 'bindLazyFields'.
            --
            -- The lets then scope over the body. A tidied program keeps
            -- only the binders that nest apart, so a binder of the body
            -- can have the name of a floated binder. After a float, one
            -- chain can thus bind the same name two times. A field that
            -- then moves past the second binder names the wrong value.
            -- Thus the floated lets get fresh binders first, as in
            -- 'floatValueLets'.
            | isLiftedBinder (spEnv env') binder,
              Just (floated, value) <- floatConstructorLets env' rhs',
              takenApart (binderName binder) =
                freshenLets floated value >>= fields env'
            | isLiftedBinder (spEnv env') binder,
              hasLazyWorkField env' rhs',
              takenApart (binderName binder) =
                bindLazyFields env' rhs' >>= fields env'
            -- Only a binder whose every use is a call gets this form. Each
            -- call then becomes a call of the function, and the let goes
            -- away. A let that stays moves its one-use argument back into
            -- the application, which gives the first form again, and the
            -- rounds of the simplifier do not stop.
            | isLiftedBinder (spEnv env') binder,
              isPartialWithWork env' rhs',
              onlyCalled (binderName binder) body = do
                partial <- bindPartialArguments env' rhs'
                maybe (keep env' rhs') (fields env') partial
            | otherwise = keep env' rhs'
          -- The body decides, because a case that already selected its
          -- field is gone, and the fields would otherwise get lets again
          -- in each round. See 'takesApart'.
          takenApart name = takesApart name body
          keep env' rhs'
            | earlyMove env' rhs' = do
                before <- get
                let earlier = MonoidMap.get bound (ssCopied before)
                    moveEnv = bindingEnv env' binder rhs'
                startDone bound
                body' <- simplifyExpr moveEnv {spDone = Map.insert bound rhs' (spDone moveEnv)} body
                copies <- gets (subtract earlier . MonoidMap.get bound . ssCopied)
                if copies <= 1
                  then keepDone (Bind binder rhs') body'
                  else do
                    modify' (const before)
                    late env' {spEarlyMoves = False} rhs'
            | otherwise = late env' rhs'
          late env' rhs' = do
            let bodyContext
                  | strict = continuationEnv env' (inlineTailLeaves (spEnv env') rhs') [body]
                  | otherwise = env'
            body' <- simplifyExpr (localCandidateEnv (bindingEnv bodyContext binder rhs') binder rhs' body) body
            mkLet env' (Bind binder rhs') body'
          -- A lifted lambda whose one use is not under a repeated lambda
          -- moves to that use before the body is simplified, as GHC's
          -- simplifier inlines such a binding before it simplifies the
          -- body. Thus the body is simplified one time. A move after the
          -- simplification of the body, in 'mkLet', simplifies the body
          -- again around the use. In a chain of n such bindings above
          -- their uses, n moves each simplified the expression after the
          -- chain again. The instance of @Read@ that is derived for a type
          -- of n constructors has such a chain.
          --
          -- A function can also move below a repeated lambda when its one
          -- use is a call. The call does the same work there, and 'mkLet'
          -- makes the same move. See 'movableArity'.
          --
          -- Only a function moves early. The body of a constructor or of a
          -- thunk is simplified with the binding in scope, as before: a
          -- case of case can then give the fields of a known constructor
          -- to its join point.
          --
          -- The simplification of the body can copy the use. Then the
          -- body is simplified again, with the binding kept, as 'mkLet'
          -- does after a move with more than one copy.
          earlyMove env' rhs' =
            spEarlyMoves env'
              && not strict
              && isLiftedBinder (spEnv env') binder
              && not (isTrivial rhs')
              && not (ignoresParameter rhs')
              && movesTo env' rhs' (occurrencesUnder True (spCredit env') (spInside env') bound body)
              && not (usedInCoercion (spEnv env') binder body)
              && not (letConstructorField bound body)
          -- A function that ignores its parameter. 'mkLet' gives each of
          -- its calls a literal argument.
          ignoresParameter rhs' =
            case rhs' of
              ExLam parameter inner -> unused (binderName parameter) inner
              _ -> False
          movesTo env' rhs' found =
            case found of
              Occurrences 1 False -> isLambdaHead rhs'
              Occurrences 1 True
                | (arity, cast) <- movableArity (arityInScope env') rhs',
                  arity > 0 ->
                    saturatedCalls bound 1 body == 1
                      && maybe True (\coercion -> castedBackUses (spEnv env') bound coercion body == 1) cast
              _ -> False
          bound = binderName binder
          fields env' (binds, value) = do
            let fieldsEnv = List.foldl' (\scope field -> bindingEnv scope (bindBinder field) (bindRhs field)) env' binds
                keepField field inner
                  | unused (binderName (bindBinder field)) inner = inner
                  | otherwise = ExLet field inner
            result <- continue fieldsEnv value
            pure (foldr keepField result binds)
      -- A strict let evaluates its right-hand side before its body, so the
      -- chain of the right-hand side can move out of the let as it moves
      -- out of a scrutinee. See 'floatChain'. The body is then simplified
      -- once, where the chain knows its scrutinees.
      if isStrictBinder (spEnv env) binder && canFloat env rhs
        then do
          chain <- freshenExpr rhs
          floatChain focusedEnv (exprType (extendBinder (spEnv env) binder) body) chain continue
        else continue focusedEnv rhs
    -- A dictionary that a loop takes apart is taken apart once, in
    -- front of the loop. See 'loopDictionary'.
    ExRec binds _
      | Just (dictionary, con, fieldTypes, hints) <- loopDictionary env binds -> do
          fields <- zipWithM (\ty hint -> (`Binder` ty) <$> freshLocal hint) fieldTypes hints
          simplifyExpr env (ExCase (ExVar dictionary) Nothing (Alt (AltData con) [] fields expr NE.:| []))
    -- A group that returns its only member evaluates that member when
    -- its result is needed. Its independent front chain can move outside.
    ExRec [bind] (ExVar name)
      | name == binderName (bindBinder bind),
        ExCase scrutinee binder (alternative NE.:| []) <- bindRhs bind,
        unused name scrutinee ->
          simplifyExpr env (ExCase scrutinee binder (alternative {altRhs = ExRec [bind {bindRhs = altRhs alternative}] (ExVar name)} NE.:| []))
      | name == binderName (bindBinder bind),
        ExLet front rest <- bindRhs bind,
        unused name (bindRhs front) ->
          simplifyExpr env (ExLet front (ExRec [bind {bindRhs = rest}] (ExVar name)))
    ExRec binds body -> do
      let shadowed = shadowNames (map (binderName . bindBinder) binds) env
          types = extendBinders (spEnv env) (map bindBinder binds)
          inner = shadowed {spEnv = types, spLocalArities = withLocalArities types binds (spLocalArities shadowed)}
      binds' <- mapM (simplifyRecursiveBinding inner) binds
      let focusedInner
            | all (outsideFocus env . bindRhs) binds = inner
            | otherwise = focusMore (map (binderName . bindBinder) binds) inner
      body' <- simplifyExpr focusedInner body
      case binds' of
        [bind] | unused (binderName (bindBinder bind)) (bindRhs bind) -> mkLet env bind body'
        _ -> sinkGroup binds' ExRec body'
    -- A strict let of a partial application of a known function, whose
    -- every use calls it, is a lazy let: the application is a value, so
    -- its evaluation does no work. As a lazy let, its binder is a local
    -- partial application, and each call becomes a call of the function.
    -- See 'bindPartialArguments'. A use that is not a call would get a
    -- thunk of the application in place of the application itself.
    ExCase scrutinee (Just binder) (alternative NE.:| [])
      | altCon alternative == AltDefault,
        null (altBinders alternative),
        null (altTypeBinders alternative),
        isLiftedBinder (spEnv env) binder,
        isPartialApplication env scrutinee,
        onlyCalled (binderName binder) (altRhs alternative) ->
          simplifyExpr env0 (ExLet (Bind binder scrutinee) (altRhs alternative))
    ExCase scrutinee binder alternatives
      | let call = fromMaybe scrutinee (pushHeadCasts scrutinee),
        ExVar name <- spineHead call,
        Just candidate <- candidateAt env name,
        let args = snd (collectSpine call),
        takesArgument env name candidate args ->
          inlineScrutinee (noOneShot env) (spTailCost env) name candidate args binder alternatives
      | otherwise -> do
          scrutinee' <- simplifyExpr (noOneShot env) {spTailCost = scrutineeTailCost env alternatives, spInScrutinee = True} scrutinee
          -- A scrutinee without news stays as it is. The first walk of the
          -- alternatives knew it, so it is no news for them.
          if isJust (spFocus env) && outsideFocus env scrutinee && not (canFloat env scrutinee)
            then simplifyCase env scrutinee binder alternatives
            else simplifyCaseOfChain env scrutinee' binder alternatives
    ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> simplifyExpr (noOneShot env) scrutinee
    ExCast body coercion -> do
      -- The body of a newtype dictionary is its one field, as the field of
      -- a dictionary constructor is. See 'spLazyField'.
      let castEnv = case coercion of
            CoSym (CoAxiom axiom _)
              | "$ax$Dict$" `T.isPrefixOf` nameText axiom -> (noOneShot env) {spLazyField = True}
            _ -> env
      body' <- simplifyExpr castEnv body
      selected <- knownNewtypeDictionary env body' coercion
      case selected of
        Just field -> simplifyExpr env field
        Nothing -> do
          pushed <- castIntoBuild env body' coercion
          maybe (mkCast (spEnv env) body' coercion) pure pushed
    -- The payload has a different type than the package. Thus it does not
    -- get the credit or the case context of the package.
    ExPack package witness payload -> ExPack package witness <$> simplifyExpr (noOneShot env) payload
    -- The package and the body are simplified where they are. No rule of
    -- a let applies: the value binder has a type that only the body can
    -- name, so its right-hand side cannot move.
    ExUnpack typeBinder binder package body -> do
      package' <- simplifyExpr (noOneShot env) package
      let inner = markUnlifted [binder] (extendTypeBinder (shadowNames [binderName typeBinder, binderName binder] env) typeBinder)
      ExUnpack typeBinder binder package' <$> simplifyExpr inner body
    ExForeignCall call types arguments -> do
      arguments' <- mapM (simplifyExpr (noOneShot env)) arguments
      floated <- floatPrimitiveArgument env call types arguments'
      case floated of
        Just result -> pure result
        -- @runRW#@ applies its function to the state token. A function
        -- that does not use the token runs no effect of its own, so the
        -- call is its body.
        Nothing
          | foreignCallConvention call == Prim,
            nameText (foreignCallName call) == "runRW#",
            [ExLam token body] <- arguments',
            unused (binderName token) body ->
              pure body
        Nothing -> do
          let call' = fromMaybe (ExForeignCall call types arguments') (coerceValue (spEnv env) call types arguments' <|> foldForeignCall (spEnv env) call types arguments')
          pure (fromMaybe call' (decidedComparison env call' <|> (ExVar <$> Map.lookup call' (spCse env))))
  where
    -- Only a lambda, or the type lambdas and casts around it, keep the
    -- position that 'spEscapes' gives.
    !env
      | spEscapes env0 || isLambdaHead expr = env0
      | otherwise = env0 {spEscapes = True}

-- | Inside a lazy field, the enclosing constructor is already available.
-- Expose only its trivial, independent fields. Other fields stay opaque,
-- so a selection cannot duplicate a shared computation or unfold a knot.
simplifyRecursiveBinding :: Simpl -> Bind -> SimplM Bind
simplifyRecursiveBinding env bind = do
  rhs <- simplifyExpr (rhsEnv env name) {spEscapes = False} (bindRhs bind)
  case collectSpine rhs of
    (ExVar con, args)
      | isConstructorName con,
        not (unused name rhs),
        Just (fieldTypes, _) <- constructorFields (spEnv env) con (lefts args),
        let values = rights args,
        length values == length fieldTypes,
        let strict = MonoidMap.get con (teConStrictFields (spEnv env)),
        let lazyField index ty = index `IntSet.notMember` strict && isLiftedType (spEnv env) ty,
        and [lazyField index ty || (isTrivial value && unused name value) | (index, ty, value) <- zip3 [0 ..] fieldTypes values] -> do
          let visible value
                | isTrivial value && unused name value = value
                | otherwise = expensiveField
              known = rebuildSpine (ExVar con) (map Left (lefts args) <> map (Right . visible) values)
              inner = (bindingEnv env (bindBinder bind) known) {spEscapes = False}
          fields <- sequence [if lazyField index ty then simplifyExpr inner value else pure value | (index, ty, value) <- zip3 [0 ..] fieldTypes values]
          pure bind {bindRhs = rebuildSpine (ExVar con) (map Left (lefts args) <> map Right fields)}
    _ -> pure bind {bindRhs = rhs}
  where
    name = binderName (bindBinder bind)

-- | The environment of the right-hand side of a let. A lambda whose every
-- use is a call that gives each of its parameters is not a closure: the
-- lowering calls it directly with what it captures, as a join point. Its
-- body does not read the fields of a known constructor from the
-- constructor ('readFieldsInside'). That read makes the constructor live
-- where only its fields were, and a loop then builds it in each iteration.
localFunctionEnv :: Simpl -> Bind -> Expr -> Simpl
localFunctionEnv env bind body
  | spEscapes env,
    parameters@(_ : _) <- valueParameters (bindRhs bind),
    onlyCalledWith (length parameters) name body =
      env {spEscapes = False}
  | otherwise = env
  where
    name = binderName (bindBinder bind)
    valueParameters expr =
      case expr of
        ExLam binder inner -> binder : valueParameters inner
        _ -> []

-- | Whether an expression is a lambda under type lambdas and casts.
isLambdaHead :: Expr -> Bool
isLambdaHead expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isLambdaHead body
    ExCast body _ -> isLambdaHead body
    _ -> False

-- | Read the fields of a known constructor inside a lambda that uses both
-- the constructor and its fields: @λx. f b v@ where @b@ is @K v@ is
-- @λx. case b of K v' -> f b v'@. The closure of the lambda then holds
-- @b@ only, and does not hold each field beside it. The case selects the
-- fields of a value, so it reads them and evaluates nothing.
--
-- Such a lambda comes from a case of a known constructor inside it,
-- which put the field where the code read it from @b@. A chain of
-- continuation closures, such as the reads of the @Get@ monad, each hold
-- every earlier value, so each value held twice doubles every closure.
readFieldsInside :: Simpl -> Expr -> SimplM Expr
readFieldsInside env body0
  | Map.null (scopedEntries (spLocals env)) || null candidates = pure body0
  | otherwise = fst <$> foldM readFields (body0, usedNames body0) (List.sortOn (lexicalNameKey . (\(name, _, _, _) -> name)) candidates)
  where
    -- The known constructors that the body uses and whose fields are
    -- variables. Only these can give a read. The body uses few of the
    -- known constructors in scope, so its walk selects them first. A
    -- read adds only fresh names. Thus, it cannot add a candidate that
    -- the original body did not use.
    candidates =
      [ (name, con, args, fields)
      | (name, application) <- Map.toList (exprValuesIn (scopedEntries (spLocals env)) body0),
        (ExVar con, args) <- [collectSpine application],
        isConstructorName con,
        Just fields@(_ : _) <- [mapM fieldVariable (rights args)],
        name `notElem` fields
      ]
    -- The names that decide a read: each constructor and its fields. The
    -- walks of the body find only these names.
    deciding = Set.fromList (concat [name : fields | (name, _, _, fields) <- candidates])
    usedNames = exprValueNamesIn deciding
    -- The names of the body change only when a read is added, so the set
    -- is computed again only then.
    readFields (body, used) (name, con, args, fields)
      | Set.member name used,
        any (`Set.member` used) fields,
        Just (fieldTypes, conResult) <- constructorFields (spEnv env) con (lefts args),
        length fieldTypes == length fields,
        isLiftedType (spEnv env) conResult = do
          fresh <- mapM freshLocal fields
          binder <- freshLocal name
          let renamed = substExpr (Map.fromList (zip fields (map ExVar fresh))) body
              binders = zipWith Binder fresh fieldTypes
              result = ExCase (ExVar name) (Just (Binder binder conResult)) (Alt (AltData con) [] binders renamed NE.:| [])
          pure (result, usedNames result)
      | otherwise = pure (body, used)
    fieldVariable argument =
      case argument of
        ExVar var -> Just var
        _ -> Nothing

-- | The field types and the result type of a constructor at its type
-- arguments. A constructor with an existential type takes more type
-- arguments than its result type has, and gives nothing: the
-- alternative would have to bind the existential types.
constructorFields :: TypeEnv -> Name -> [Type] -> Maybe ([Type], Type)
constructorFields env con types = do
  conType <- lookupHeaderType env con
  instantiated <- foldM instantiate conType types
  (fieldTypes, result) <- split instantiated
  let (_, resultArgs) = typeSpine (reduceType env result)
  if length resultArgs == length types then Just (fieldTypes, result) else Nothing
  where
    instantiate ty argument = do
      (binder, inner) <- viewForAll env ty
      Just (substType (binderName binder) argument inner)
    split ty =
      case viewFun env ty of
        Just (_, _, argument, result) -> do
          (arguments, final) <- split result
          Just (argument : arguments, final)
        Nothing
          | Just _ <- viewForAll env ty -> Nothing
          | otherwise -> Just ([], ty)

-- | The field types and the result type of a constructor at the
-- arguments of its type constructor. The universal variables of a
-- constructor can come in an order that is not the order of the
-- parameters of its type: @HRefl :: forall k1 (a :: k1) k2 (b :: k2)@
-- builds @(:~~:) k1 k2 a b@. Thus the result type of the constructor maps
-- each argument to its universal variable. Each argument of the result
-- type must be a different universal variable, so that no argument is
-- refined and no type argument is existential.
constructorFieldsAtType :: TypeEnv -> Name -> [Type] -> Maybe ([Type], Type)
constructorFieldsAtType env con typeArgs = do
  conType <- lookupHeaderType env con
  let (foralls, result) = splitForAlls env conType
      (_, resultArgs) = typeSpine (reduceType env result)
      variables = [name | TyVar name <- resultArgs]
  guard (length variables == length resultArgs && length resultArgs == length typeArgs)
  guard (length (List.nub variables) == length variables)
  let values = Map.fromList (zip variables typeArgs)
  conArgs <- mapM ((`Map.lookup` values) . binderName) foralls
  constructorFields env con conArgs

-- | A class dictionary that the right-hand sides of a recursive group
-- take apart, when the dictionary is a local variable from outside the group
-- that the environment does not know and that is not evaluated yet. The result is the variable,
-- its constructor, the field types and the names of the fields of the
-- first such match.
--
-- The value of a dictionary does not change in a loop, so one match in
-- front of the loop gives its fields to every iteration, and the cases
-- in the loop then select them. The match evaluates the dictionary before
-- the loop starts. This is safe because a dictionary is never bottom:
-- the program builds each dictionary from a constructor, as GHC assumes
-- too. A loop that does not use the dictionary on some path then
-- evaluates it once, which is cheap.
loopDictionary :: Simpl -> [Bind] -> Maybe (Name, Name, [Type], [Name])
loopDictionary env binds =
  listToMaybe
    [ (dictionary, con, fieldTypes, map binderName fields)
    | (dictionary, con, fields) <- foldr (matches . bindRhs) [] binds,
      isLocalName dictionary,
      Map.notMember dictionary (scopedEntries (spLocals env)),
      Map.notMember dictionary (spLocalDictionaries env),
      -- The match in front of the loop marks the variable evaluated, also
      -- when the environment cannot record its constructor. The next walk
      -- over the group then does not match it again.
      Set.notMember dictionary (spEvaluated env),
      Just dictionaryType <- [exprType types (ExVar dictionary)],
      (TyCon tyCon, typeArgs) <- [typeSpine (reduceType types dictionaryType)],
      "$Dict$" `T.isPrefixOf` nameText tyCon,
      Map.lookup tyCon (teDataCons types) == Just [con],
      Just (fieldTypes, _) <- [constructorFieldsAtType types con typeArgs],
      length fieldTypes == length fields,
      -- The set of the bound names is a walk of the group. Thus the test
      -- comes last.
      Set.notMember dictionary bound
    ]
  where
    types = spEnv env
    bound = foldMap (boundNames . bindRhs) binds <> Set.fromList (map (binderName . bindBinder) binds)
    -- The matches of a variable with one constructor alternative, in
    -- front of the given ones.
    matches expr found =
      case expr of
        ExCase scrutinee _ (NE.toList -> alternatives) ->
          let inner = matches scrutinee (foldr (matches . altRhs) found alternatives)
           in case (scrutinee, alternatives) of
                (ExVar variable, [Alt (AltData con) [] fields _]) -> (variable, con, fields) : inner
                _ -> inner
        ExLam _ inner -> matches inner found
        ExTyLam _ inner -> matches inner found
        ExLet bind inner -> matches (bindRhs bind) (matches inner found)
        ExRec inner rest -> foldr (matches . bindRhs) (matches rest found) inner
        ExApp function argument -> matches function (matches argument found)
        ExTyApp function _ -> matches function found
        ExCast inner _ -> matches inner found
        ExPack _ _ payload -> matches payload found
        ExUnpack _ _ package inner -> matches package (matches inner found)
        ExForeignCall _ _ arguments -> foldr matches found arguments
        ExAbsurd inner _ -> matches inner found
        _ -> found

-- | Whether a name is bound inside a value. A case on a top-level
-- dictionary is a case on a known value, which selects its fields where
-- it stands.
isLocalName :: Name -> Bool
isLocalName name =
  case nameOrigin name of
    OriginLocal {} -> True
    OriginTop {} -> False

-- | The names that an expression binds anywhere inside it.
boundNames :: Expr -> Set Name
boundNames expr =
  case expr of
    ExLam binder inner -> Set.insert (binderName binder) (boundNames inner)
    ExTyLam binder inner -> Set.insert (binderName binder) (boundNames inner)
    ExLet bind inner -> Set.insert (binderName (bindBinder bind)) (boundNames (bindRhs bind) <> boundNames inner)
    ExRec binds inner -> Set.fromList (map (binderName . bindBinder) binds) <> foldMap (boundNames . bindRhs) binds <> boundNames inner
    ExCase scrutinee binder alternatives ->
      boundNames scrutinee
        <> foldMap (Set.singleton . binderName) binder
        <> foldMap (\alternative -> Set.fromList (map binderName (altTypeBinders alternative <> altBinders alternative)) <> boundNames (altRhs alternative)) alternatives
    ExApp function argument -> boundNames function <> boundNames argument
    ExTyApp function _ -> boundNames function
    ExCast inner _ -> boundNames inner
    ExPack _ _ payload -> boundNames payload
    ExUnpack typeBinder binder package inner ->
      Set.insert (binderName typeBinder) (Set.insert (binderName binder) (boundNames package <> boundNames inner))
    ExForeignCall _ _ arguments -> foldMap boundNames arguments
    ExAbsurd inner _ -> boundNames inner
    _ -> Set.empty

-- | Whether an expression starts a chain: a let, or a case of one
-- alternative. See 'floatChain'.
isChain :: Expr -> Bool
isChain expr =
  case expr of
    ExLet {} -> True
    ExCase _ _ (NE.toList -> [_]) -> True
    _ -> False

-- | Whether 'floatChain' can move the first part of an expression.
canFloat :: Simpl -> Expr -> Bool
canFloat env expr = isChain expr || oneReturns env expr

-- | Whether an expression is a case in which all the alternatives except
-- one raise an exception.
oneReturns :: Simpl -> Expr -> Bool
oneReturns env expr =
  case expr of
    ExCase scrutinee binder (NE.toList -> alternatives@(_ : _ : _)) ->
      case filter (not . raises env (altContext env scrutinee binder alternatives)) alternatives of
        [_] -> True
        _ -> False
    _ -> False

-- | Whether an alternative of a case raises an exception.
raises :: Simpl -> AltContext -> Alt -> Bool
raises env context alternative =
  diverges (spEnv (alternativeEnvIn context alternative)) (spDiverging (spFixed env)) (altRhs alternative)

-- | Move the chain of a simplified scrutinee out of its case:
-- @case (let x = a in case s of K y -> b) of alts@ is
-- @let x = a in case s of K y -> case b of alts@. A strict let in the
-- chain also gives up the chain of its right-hand side:
-- @let v = (case s of K y -> b) in c@ is @case s of K y -> let v = b in c@.
-- The scrutinee is evaluated before the alternatives, so each part of the
-- chain runs at the same point in both forms, and no part is copied.
--
-- The tail of the chain is continued in the environment of the chain.
-- There, a case of the chain gives the fields of its scrutinee to a
-- later case on the same scrutinee, and a tail that is a constructor
-- selects an alternative. The case of a primitive argument that
-- 'floatPrimitiveArgument' moves out ends up here, in the scrutinee of
-- the case or in the strict let around the next read.
--
-- A case of more alternatives is also a part of the chain when all of
-- them except one raise an exception. The code around the chain goes only
-- into the alternative that returns, so it is not copied:
-- @case (case i <# n of 1# -> I# (read a i); _ -> raise# x) of I# y -> b@
-- is @case i <# n of 1# -> case read a i of y -> b; _ -> raise# x@. A
-- checked read of an array and a checked shift have this form. The other
-- alternatives get the type of the result, so the caller gives this type.
-- Without the type, such a case stays in the tail.
--
-- The parts of the chain are simplified already and stay as they are.
-- The caller gives the chain fresh binders, so that they capture no
-- name of the alternatives.
floatChain :: Simpl -> Maybe Type -> Expr -> (Simpl -> Expr -> SimplM Expr) -> SimplM Expr
floatChain = floatChainWith False

-- | 'floatChain' that can stop at a join point. The chain of a scrutinee
-- keeps a let of a join point and the rest of the chain in the tail, so
-- that a case of a case moves into the body of the join point and the
-- calls of the join point stay in tail position. See 'pushSmall'.
floatChainWith :: Bool -> Simpl -> Maybe Type -> Expr -> (Simpl -> Expr -> SimplM Expr) -> SimplM Expr
floatChainWith keepJoins env resultType expr continue =
  case expr of
    ExLet bind inner
      | keepJoins,
        isJust (joinParameters bind inner) ->
          continue env expr
      | isStrictBinder (spEnv env) binder,
        canFloat env (bindRhs bind) ->
          floatChain env resultType (bindRhs bind) $ \env' rhs ->
            ExLet bind {bindRhs = rhs} <$> floatChainWith keepJoins (bindingEnv env' binder rhs) resultType inner continue
      | otherwise ->
          floatChainWith keepJoins (bindingEnv env binder (bindRhs bind)) resultType inner continue >>= mkLet env bind
      where
        binder = bindBinder bind
    ExCase scrutinee binder (NE.toList -> [alternative]) -> do
      rhs <- floatChainWith keepJoins (enclosingEnvIn (altContext env scrutinee binder [alternative]) alternative) resultType (altRhs alternative) continue
      pure (mkCase (spEnv env) scrutinee binder (alternative {altRhs = rhs} NE.:| []))
    ExCase scrutinee binder alternatives
      | Just ty <- resultType,
        oneReturns env expr -> do
          let context = altContext env scrutinee binder (NE.toList alternatives)
              moveInto alternative = do
                let env' = enclosingEnvIn context alternative
                rhs <-
                  if raises env context alternative
                    then pure (bottomAt (spEnv env') (spDiverging (spFixed env)) (altRhs alternative) ty)
                    else floatChainWith keepJoins env' resultType (altRhs alternative) continue
                pure alternative {altRhs = rhs}
          mkCase (spEnv env) scrutinee binder <$> traverse moveInto alternatives
    _ -> continue env expr

-- | Simplify a case with a simplified scrutinee. The chain of the
-- scrutinee moves out of the case first. See 'floatChain'. The value that
-- the alternatives now get is news in a walk of simplified code.
simplifyCaseOfChain :: Simpl -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM Expr
simplifyCaseOfChain env scrutinee binder alternatives
  | canFloat env scrutinee = do
      chain <- freshenExpr scrutinee
      floatChainWith True (focusCase env scrutinee) (caseResultType (spEnv env) binder alternatives) chain (\env' tailExpr -> simplifyCase (focusCase env' tailExpr) tailExpr binder alternatives)
  | otherwise = simplifyCase (focusCase env scrutinee) scrutinee binder alternatives
  where
    focusCase scope result
      | isNothing (spFocus scope) = scope
      | Facts.alternativesTeach result (Facts.caseAlternatives (map altCon (NE.toList alternatives))) = unfocused scope
      -- The fields of the result of a call are as unknown as before. A
      -- scrutinee that is a variable gets a known value.
      | ExVar name <- result = focusMore (name : map binderName (foldr (:) [] binder)) scope
      | otherwise = scope

-- | Get the expression type from the FC type environment.
tailType :: Simpl -> Expr -> Maybe Type
tailType env expr =
  case expr of
    ExAbsurd {} -> known
    ExCase {} -> known
    ExLet binding body -> tailType (extendTypeBinder env (bindBinder binding)) body
    ExUnpack typeBinder binder _ body -> tailType (extendTypeBinder (extendTypeBinder env typeBinder) binder) body
    ExRec bindings body -> tailType env {spEnv = List.foldl' extendBinder (spEnv env) (map bindBinder bindings)} body
    ExCast {} -> known
    ExPack {} -> known
    ExForeignCall {} -> known
    _ -> case spineHead expr of
      ExVar {} -> known
      _ -> Nothing
  where
    known = exprType (spEnv env) expr

-- | Simplify a case whose scrutinee is simplified and whose alternatives
-- are not. A scrutinee that compares a value with a literal turns into a
-- case on the value first, and a scrutinee that is a known constructor or
-- literal selects its alternative.
--
-- The alternatives are simplified once, where they end up: inside the
-- inner case when the scrutinee is a case, or in place otherwise.
simplifyCase :: Simpl -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM Expr
simplifyCase env scrutinee binder originalAlternatives
  -- The alternatives never run after a scrutinee that diverges.
  | diverges (spEnv env) (spDiverging (spFixed env)) scrutinee,
    Just resultType <- caseResultType (spEnv env) binder originalAlternatives =
      pure (bottomAt (spEnv env) (spDiverging (spFixed env)) scrutinee resultType)
  -- A variable whose value the comparisons around the case fix is that
  -- literal: the case selects its alternative.
  | ExVar name <- scrutinee,
    Just value <- knownValue (spFacts env) name,
    Just literal <- List.find (matchesLiteral' value) [lit | Alt (AltLit lit) _ _ _ <- NE.toList originalAlternatives],
    Just ty <- exprType (spEnv env) scrutinee =
      simplifyCase env (ExLit literal ty) binder originalAlternatives
  -- A case that only selects a constructor from a safe comparison, such as
  -- the 'Ordering' that @compare@ builds from the result of @memcmp@, runs
  -- no effect and cannot fail. The lets at the front of its one
  -- alternative that do not use its binder can run before it, at the same
  -- point of every path. The alternative is then smaller, and the case of
  -- the case copies it into each tail, where it selects one branch.
  | Alt AltDefault [] [] rhs NE.:| [] <- originalAlternatives,
    Just named <- binder,
    pureSelection (spEnv env) scrutinee,
    (floated@(_ : _), rest) <- independentLets (binderName named) (exprFreeNames scrutinee) rhs =
      simplifyExpr env (foldr ExLet (ExCase scrutinee binder (Alt AltDefault [] [] rest NE.:| [])) floated)
  | otherwise = simplifyCaseOf env scrutinee binder originalAlternatives
  where
    matchesLiteral' value literal =
      case literal of
        LitInt _ other -> other == value
        LitChar _ other -> toInteger (fromEnum other) == value
        LitAddr {} -> False

simplifyCaseOf :: Simpl -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM Expr
simplifyCaseOf env scrutinee binder originalAlternatives =
  case NE.nonEmpty alternatives of
    Nothing -> pure (rebuildCase (spEnv env) scrutinee binder originalAlternatives [])
    Just remaining
      | [Alt AltDefault [] [] rhs] <- alternatives,
        isEvaluated env scrutinee ->
          simplifyExpr (maybe id (\named -> focusOnTrivial named scrutinee rhs) binder env) (substExpr (foldMap (\named -> Map.singleton (binderName named) scrutinee) binder) rhs)
      -- A case that only evaluates a constructor application or a lambda
      -- evaluates nothing: it is a let of that value.
      | [Alt AltDefault [] [] rhs] <- alternatives,
        isHeadNormal (spEnv env) scrutinee,
        maybe True (isLiftedBinder (spEnv env)) binder ->
          case binder of
            Nothing -> simplifyExpr env rhs
            Just named -> do
              body <- simplifyExpr (focusMore [binderName named] (bindingEnv env named scrutinee)) rhs
              mkLet env (Bind named scrutinee) body
      -- A case that only evaluates a value of a type with one
      -- constructor, whose body takes the value apart, takes it apart
      -- at once. The case in the body then selects the fields.
      | [Alt AltDefault [] [] rhs] <- alternatives,
        Just named <- binder,
        Just (con, fieldTypes, hints) <- forcedConstructor env scrutinee named rhs -> do
          fields <- zipWithM (\ty hint -> (`Binder` ty) <$> freshLocal hint) fieldTypes hints
          simplifyCase env scrutinee binder (Alt (AltData con) [] fields rhs NE.:| [])
      | Just rewritten <- literalEqualityCase (spEnv env) scrutinee binder remaining -> simplifyExpr (unfocused env) rewritten
      | Just rewritten <- threeWayEqualityCase scrutinee binder remaining -> simplifyExpr (unfocused env) rewritten
      | otherwise -> do
          reduced <- caseOfKnownNews env scrutinee binder alternatives
          nested <- maybe (nestedComponentCase env scrutinee binder alternatives) (const (pure Nothing)) reduced
          unboxed <- case (reduced, nested) of
            (Nothing, Nothing) -> unboxedFieldCase env scrutinee binder alternatives
            _ -> pure Nothing
          case (reduced, nested) of
            (Just (result, news), _) -> simplifyExpr (news env) result
            (Nothing, Just (scrutinee', alternative')) -> simplifyCase env scrutinee' Nothing (alternative' NE.:| [])
            (Nothing, Nothing)
              | Just (field, scrutinee', rest) <- unboxed -> do
                  body <- simplifyExpr (unfocused (bindingEnv env field scrutinee')) rest
                  pure (ExLet (Bind field scrutinee') body)
            (Nothing, Nothing) -> do
              pushed <- caseOfCase env scrutinee binder remaining (pure ())
              case pushed of
                Just result -> pure result
                Nothing
                  -- A join point that the chain of the scrutinee kept
                  -- moves out of the scrutinee with the rest of the
                  -- chain. See 'floatChainWith'.
                  | (_ : _, _) <- peelJoinLets scrutinee ->
                      floatChain env Nothing scrutinee $ \env' tailExpr -> do
                        alternatives' <- mapM (simplifyAlt (altContext env' tailExpr binder alternatives)) remaining
                        pure (mkCase (spEnv env') tailExpr binder alternatives')
                  | otherwise -> do
                      alternatives' <- mapM (simplifyAlt (altContext env scrutinee binder alternatives)) remaining
                      implied <- impliedLiteralAlternatives env scrutinee binder alternatives'
                      pure (mkCase (spEnv env) scrutinee binder (fromMaybe alternatives' (NE.nonEmpty (NE.filter ((`notElem` implied) . altCon) alternatives'))))
  where
    alternatives =
      normalizeCaseAlternatives
        (spEnv env)
        binder
        [ alternative
        | alternative <- NE.toList originalAlternatives,
          altCon alternative `Set.notMember` MonoidMap.get scrutinee (spExcluded env),
          possible (altCon alternative)
        ]
    -- The comparisons around the case can rule out an alternative of a
    -- case on a variable. The default alternative is ruled out when the
    -- other alternatives cover every value the variable can have.
    possible con =
      case (scrutinee, con) of
        (ExVar name, AltLit literal) -> possibleLiteral (spFacts env) name literal
        (ExVar name, AltDefault)
          | Just values <- finiteValues (spFacts env) name ->
              not (all (\value -> any (covers value) (NE.toList originalAlternatives)) values)
        _ -> True
    covers value alternative =
      case altCon alternative of
        AltLit (LitInt _ other) -> other == value
        AltLit (LitChar _ other) -> toInteger (fromEnum other) == value
        _ -> False

-- | The literal alternatives of a simplified case on a variable that the
-- default alternative covers: the default alternative, with the literal
-- in place of the variable, simplifies to the same code. Such an
-- alternative tests the variable for nothing:
--
-- > case r of { 0# -> a; _ -> case r <# 0# of { 0# -> a; _ -> b } }
--
-- With @0#@ for @r@, the default alternative is @a@, so the case is its
-- default alternative.
--
-- The check simplifies a copy of the default alternative once for each
-- literal, and throws the copy away. Thus it applies only to a small
-- default alternative, and not inside another such copy.
impliedLiteralAlternatives :: Simpl -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM [AltCon]
impliedLiteralAlternatives env scrutinee binder alternatives
  | not (spSpeculative env),
    ExVar name <- scrutinee,
    [Alt AltDefault [] [] defaultRhs] <- defaults,
    not (null literals),
    length literals <= impliedLiteralLimit,
    exprSizeAtMost (spEnv env) impliedSizeLimit defaultRhs,
    Just scrutineeType <- exprType (spEnv env) scrutinee = do
      before <- get
      implied <- mapM (covered name scrutineeType defaultRhs) literals
      restoreSite before
      pure [AltLit literal | (literal, True) <- zip (map fst literals) implied]
  | otherwise = pure []
  where
    (defaults, others) = List.partition ((== AltDefault) . altCon) (NE.toList alternatives)
    literals = [(literal, rhs) | Alt (AltLit literal) [] [] rhs <- others]
    trialEnv = env {spFocus = Nothing, spSpeculative = True, spInline = Map.empty, spOfferSites = False, spLocalCandidates = emptyScoped}
    covered name scrutineeType defaultRhs (literal, rhs) = do
      let value = ExLit literal scrutineeType
          withValue = substExpr (Map.fromList ((name, value) : [(binderName named, value) | named <- foldr (:) [] binder]))
      copy <- freshenExpr (withValue defaultRhs)
      trial <- simplifyExpr trialEnv copy
      pure (alphaEquivalent trial (withValue rhs))

-- | Share the right-hand side of constructor alternatives that are the
-- same up to the fields that they use. The shared code goes into one
-- default alternative, and a small case on the case binder reads each
-- field that the code uses:
--
-- > case h of { FileHandle _ s -> a[s]; DuplexHandle _ _ s -> a[s] }
--
-- is
--
-- > case h as b of { _ -> let! s = case b of { FileHandle _ s1 -> s1; DuplexHandle _ _ s2 -> s2 }; a[s] }
--
-- The read of a field must not evaluate it, because the original code
-- does not. Thus each field that the code uses must be unlifted, or a
-- strict field, which holds a value that is evaluated already. Each
-- field read costs a test of the constructor, so the code must be large
-- and use at most 'sharedFieldLimit' fields.
--
-- The case must have no default alternative, because the shared code
-- takes its place. The case must have a binder, or a variable as its
-- scrutinee, for the reads.
--
-- A strict let of a case is a case of a case, and the simplifier copies
-- the code after it into each alternative again when the copy is small
-- enough. Thus this rewrite does not run in the walk, but once after it:
-- see 'shareAlternatives'.
shareFieldAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe (NE.NonEmpty Alt))
shareFieldAlternatives types scrutinee binder alternatives
  | any ((== AltDefault) . altCon) alternatives || length alternatives > mergeAlternativeLimit = pure Nothing
  | otherwise =
      case (listToMaybe [group | leader <- NE.toList alternatives, Just group <- [sharedGroup leader]], binder, scrutinee) of
        (Just (leader, members, used), Just named, _) -> Just <$> build (ExVar (binderName named)) leader members used
        (Just (leader, members, used), Nothing, ExVar {}) -> Just <$> build scrutinee leader members used
        _ -> pure Nothing
  where
    build selected leader members used = do
      let group = (leader, Map.fromList [(field, field) | field <- used]) : members
          sharedCons = map (altCon . fst) group
      fieldReads <- mapM (fieldRead selected group) (filter ((`elem` used) . binderName) (altBinders leader))
      let rhs = foldr bindRead (altRhs leader) fieldReads
          others = [alternative | alternative <- NE.toList alternatives, altCon alternative `notElem` sharedCons]
      pure (NE.fromList (others <> [Alt AltDefault [] [] rhs]))
    -- A case on the selected value that reads one field in each
    -- alternative of the group.
    fieldRead selected group fieldBinder = do
      readAlternatives <- mapM (readAlternative (binderName fieldBinder)) group
      pure (fieldBinder, ExCase selected Nothing (NE.fromList readAlternatives))
    readAlternative field (alternative, correspondence) = do
      fresh <- mapM (\named -> (\name -> named {binderName = name}) <$> freshLocal (binderName named)) (altBinders alternative)
      let target = correspondence Map.! field
          renamed = Map.fromList (zip (map binderName (altBinders alternative)) (map binderName fresh))
      pure (Alt (altCon alternative) [] fresh (ExVar (renamed Map.! target)))
    bindRead (fieldBinder, readCase) rest
      | isLiftedType types (binderType fieldBinder) = ExCase readCase (Just fieldBinder) (Alt AltDefault [] [] rest NE.:| [])
      | otherwise = ExLet (Bind fieldBinder readCase) rest
    -- The alternatives that share the code of the leader, each with the
    -- field it uses for each field of the leader, and the fields of the
    -- leader that the code uses.
    sharedGroup leader
      | AltData _ <- altCon leader,
        null (altTypeBinders leader),
        uniformAlternative types leader,
        used@(_ : _) <- usedFields leader,
        length used <= sharedFieldLimit,
        all (shareable leader) used,
        not (exprSizeAtMost types sharedSizeLimit (altRhs leader)),
        members@(_ : _) <- [(other, correspondence) | other <- NE.toList alternatives, altCon other /= altCon leader, Just correspondence <- [matching leader used other]] =
          Just (leader, members, used)
      | otherwise = Nothing
    matching leader used other = do
      AltData _ <- Just (altCon other)
      guard (null (altTypeBinders other) && uniformAlternative types other)
      correspondence <- alphaCorrespondence (Set.fromList (map binderName (altBinders leader))) (Set.fromList (map binderName (altBinders other))) (altRhs leader) (altRhs other)
      guard (Map.keysSet correspondence == Set.fromList used)
      guard (and [shareable other target && fieldType leader field == fieldType other target | (field, target) <- Map.toList correspondence])
      Just correspondence
    usedFields alternative = [binderName named | named <- altBinders alternative, not (unused (binderName named) (altRhs alternative))]
    fieldType alternative field = listToMaybe [binderType named | named <- altBinders alternative, binderName named == field]
    shareable alternative field =
      case (altCon alternative, List.findIndex ((== field) . binderName) (altBinders alternative)) of
        (AltData con, Just position) ->
          maybe False (not . isLiftedType types) (fieldType alternative field)
            || position `IntSet.member` MonoidMap.get con (teConStrictFields types)
        _ -> False

-- | Share the right-hand side of alternatives that are the same up to the
-- fields that they use through a join point: a local function that each
-- alternative calls in tail position with its fields.
--
-- > case h of { FileHandle path _ -> a[path]; DuplexHandle path _ _ -> a[path]; … }
--
-- is
--
-- > let _join = λpath. a[path] in case h of { FileHandle path _ -> _join path; DuplexHandle path _ _ -> _join path; … }
--
-- GRIN compiles a saturated call of a local function as a direct call,
-- and it allocates no closure for a function that only such calls use.
-- This form applies where 'shareFieldAlternatives' does not: next to a
-- default alternative, for literal alternatives, and for lazy fields.
--
-- The join point takes the case binder when the code uses it. A join
-- point that takes nothing else takes the case binder, so that it is a
-- function and not a thunk. A case with no binder then needs a variable
-- as its scrutinee.
joinEqualAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe Expr)
joinEqualAlternatives types scrutinee binder alternatives
  | length alternatives > mergeAlternativeLimit = pure Nothing
  | otherwise =
      case listToMaybe [group | leader <- NE.toList alternatives, Just group <- [joinGroup leader]] of
        Nothing -> pure Nothing
        Just (leader, members, used) -> do
          let fieldBinders = filter ((`elem` used) . binderName) (altBinders leader)
              usesBinder = not (all ((`unused` altRhs leader) . binderName) binder)
              extra = case (binder, scrutinee) of
                (Just named, _)
                  | usesBinder || null fieldBinders -> Just (Just (named, ExVar (binderName named)))
                  | otherwise -> Just Nothing
                (Nothing, ExVar name)
                  | null fieldBinders -> (\ty -> Just (Binder name ty, scrutinee)) <$> exprType types scrutinee
                  | otherwise -> Just Nothing
                _
                  | null fieldBinders -> Nothing
                  | otherwise -> Just Nothing
          case (extra, caseResultType types binder alternatives) of
            (Just extraParameter, Just resultType) -> do
              joinName <- freshLocal (Name "_join" SortValue (OriginLocal (Unique 0)))
              extraBinder <- case extraParameter of
                Just (named, _) | not usesBinder -> (\name -> Just named {binderName = name}) <$> freshLocal (binderName named)
                Just (named, _) -> pure (Just named)
                Nothing -> pure Nothing
              let parameters = fieldBinders <> foldr (:) [] extraBinder
                  extraArgument = foldr ((:) . snd) [] extraParameter
                  typeEnv = List.foldl' extendBinder types parameters
              case foldM (\inner parameter -> arrow typeEnv (binderType parameter) inner) resultType (reverse parameters) of
                Nothing -> pure Nothing
                Just joinType -> do
                  let call arguments = rebuildSpine (ExVar joinName) (map Right (arguments <> extraArgument))
                      calls =
                        Map.fromList
                          ( (altCon leader, call (map (ExVar . binderName) fieldBinders))
                              : [(altCon other, call [ExVar (correspondence Map.! binderName field) | field <- fieldBinders]) | (other, correspondence) <- members]
                          )
                      alternatives' = fmap (\alternative -> maybe alternative (\rhs -> alternative {altRhs = rhs}) (Map.lookup (altCon alternative) calls)) alternatives
                      -- An alternative can give its case binder, a strict
                      -- field or the variable that the case evaluates to a
                      -- strict field. The join point is not in the case, so
                      -- it evaluates such a name itself, see
                      -- 'evaluateStrictFieldNames'.
                      evaluatedNames = map binderName parameters <> [name | ExVar name <- [fst (peelCasts scrutinee)]]
                      !code = altRhs leader
                      joinBody = evaluateStrictFieldNames typeEnv (`elem` evaluatedNames) (foldr ExLam code parameters)
                  pure (Just (ExLet (Bind (Binder joinName joinType) joinBody) (ExCase scrutinee binder alternatives')))
            _ -> pure Nothing
  where
    arrow env argument result = do
      argumentRep <- repOf env argument
      resultRep <- repOf env result
      Just (TyFun argumentRep resultRep argument result)
    joinGroup leader
      | null (altTypeBinders leader),
        uniformAlternative types leader,
        not (exprSizeAtMost types joinSizeLimit (altRhs leader)),
        used <- usedFields leader,
        members@(_ : _) <- [(other, correspondence) | other <- NE.toList alternatives, altCon other /= altCon leader, Just correspondence <- [matching leader used other]] =
          Just (leader, members, used)
      | otherwise = Nothing
    matching leader used other = do
      guard (null (altTypeBinders other) && uniformAlternative types other)
      correspondence <- alphaCorrespondence (Set.fromList (map binderName (altBinders leader))) (Set.fromList (map binderName (altBinders other))) (altRhs leader) (altRhs other)
      guard (Map.keysSet correspondence == Set.fromList used)
      guard (and [fieldType leader field == fieldType other target | (field, target) <- Map.toList correspondence])
      Just correspondence
    usedFields alternative = [binderName named | named <- altBinders alternative, not (unused (binderName named) (altRhs alternative))]
    fieldType alternative field = listToMaybe [binderType named | named <- altBinders alternative, binderName named == field]

-- | The smallest code that 'joinEqualAlternatives' shares.
joinSizeLimit :: Int
joinSizeLimit = 10

-- | Test a run of consecutive integer literals that select the same code
-- with one range test, as GHC does for a dense set of alternatives:
--
-- > case x of { 32# -> a; 9# -> a; 10# -> a; 11# -> a; 12# -> a; 13# -> a; _ -> b }
--
-- is
--
-- > let! v = x; case leWord# (int2Word# (v -# 9#)) 4## of { 1# -> a; _ -> case v of { 32# -> a; _ -> b } }
--
-- The subtraction wraps, so a value below the run gives a large word. A
-- primitive call names its primitive and its type itself, so the rewrite
-- needs no import. The run must have at least 'rangeRunLimit' values.
rangeAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe Expr)
rangeAlternatives types scrutinee binder alternatives
  | [Alt AltDefault [] [] _] <- defaults,
    Just scrutineeType <- maybe (exprType types scrutinee) (Just . binderType) binder,
    Just (TyCon intName) <- Just (reduceType types scrutineeType),
    nameText intName == "Int#",
    Just (rep, run, rhs) <- listToMaybe (mapMaybe longestRun groups),
    -- The program must know the word type that the test uses.
    -- 'passTypeNames' has the names that this pass makes.
    Just _ <- lookupHeaderType types (Name "Word#" SortTypeConstructor (OriginTop (tePrimPackage types) "GHC.Prim")) = do
      valueName <- case (binder, scrutinee) of
        (Just named, _) -> pure (binderName named)
        (Nothing, ExVar name) -> pure name
        _ -> freshLocal (Name "value" SortValue (OriginLocal (Unique 0)))
      let package = tePrimPackage types
          primitive text = Name text SortValue (OriginTop package "GHC.Prim")
          wordType = TyCon (Name "Word#" SortTypeConstructor (OriginTop package "GHC.Prim"))
          wordRep = TyCon (wiredGhcTypes package "WordRep" SortDataConstructor)
          lifted = TyCon (liftedRepName package)
          binary left right result = TyFun left lifted scrutineeType (TyFun right result scrutineeType scrutineeType)
          call text ty = ExForeignCall (ForeignCall (primitive text) Prim [] ty) []
          low = minimum run
          high = maximum run
          value = ExVar valueName
          difference = call "-#" (binary rep rep rep) [value, ExLit (LitInt rep low) scrutineeType]
          asWord = call "int2Word#" (TyFun rep wordRep scrutineeType wordType) [difference]
          test = call "leWord#" (TyFun wordRep lifted wordType (TyFun wordRep rep wordType scrutineeType)) [asWord, ExLit (LitInt wordRep (high - low)) wordType]
          rest = [alternative | alternative <- NE.toList alternatives, altCon alternative `notElem` [AltLit (LitInt rep literal) | literal <- run]]
          inner = ExCase value Nothing (NE.fromList rest)
          ranged = ExCase test Nothing (Alt (AltLit (LitInt rep 1)) [] [] rhs NE.:| [Alt AltDefault [] [] inner])
          valueBinder = Binder valueName scrutineeType
      pure $ Just $ case (binder, scrutinee) of
        (Nothing, ExVar {}) -> ranged
        _ -> ExCase scrutinee (Just valueBinder) (Alt AltDefault [] [] ranged NE.:| [])
  | otherwise = pure Nothing
  where
    (defaults, others) = List.partition ((== AltDefault) . altCon) (NE.toList alternatives)
    literals = [(rep, value, rhs) | Alt (AltLit (LitInt rep value)) [] [] rhs <- others]
    groups =
      List.foldr
        ( \(rep, value, rhs) acc -> case List.break (\(_, _, rhs') -> alphaEquivalent rhs rhs') acc of
            (before, (rep', values, rhs') : after) -> before <> ((rep', value : values, rhs') : after)
            _ -> (rep, [value], rhs) : acc
        )
        []
        literals
    longestRun (rep, values, rhs) =
      let sorted = List.sort values
          runs = List.foldr (\v acc -> case acc of r@(next : _) : more | next == v + 1 -> (v : r) : more; _ -> [v] : acc) [] sorted
          best = List.maximumBy (\a b -> compare (length a) (length b)) runs
       in if null sorted || length best < rangeRunLimit then Nothing else Just (rep, best, rhs)

-- | The fewest consecutive literals that 'rangeAlternatives' tests with
-- one range test.
rangeRunLimit :: Int
rangeRunLimit = 3

-- | Share equal code in the constructor alternatives of each case of a
-- simplified body, after the walk. See 'shareFieldAlternatives'. When the
-- shared code is all that remains of a case on a variable that an outer
-- case evaluated already, the case goes, and the reads take the variable.
shareAlternatives :: TypeEnv -> Expr -> SimplM Expr
shareAlternatives = go Set.empty
  where
    go evaluated env expr =
      case expr of
        ExLam binder body -> ExLam binder <$> go evaluated (extendBinder env binder) body
        ExTyLam binder body -> ExTyLam binder <$> go evaluated (extendBinder env binder) body
        ExLet bind body -> do
          rhs <- go evaluated env (bindRhs bind)
          ExLet bind {bindRhs = rhs} <$> go evaluated (extendBinder env (bindBinder bind)) body
        ExRec binds body -> do
          let inner = List.foldl' extendBinder env (map bindBinder binds)
          binds' <- mapM (\bind -> (\rhs -> bind {bindRhs = rhs}) <$> go evaluated inner (bindRhs bind)) binds
          ExRec binds' <$> go evaluated inner body
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go evaluated env scrutinee
          let caseEnv = List.foldl' extendBinder env (foldr (:) [] binder)
              inside = evaluated <> Set.fromList (map binderName (foldr (:) [] binder)) <> scrutineeName scrutinee'
              alternativeEnv' alternative = List.foldl' extendBinder caseEnv (altTypeBinders alternative <> altBinders alternative)
          alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go inside (alternativeEnv' alternative) (altRhs alternative)) alternatives
          shared <- shareFieldAlternatives caseEnv scrutinee' binder alternatives'
          case shared of
            Nothing -> do
              ranged <- rangeAlternatives env scrutinee' binder alternatives'
              case ranged of
                Just expr' -> pure expr'
                Nothing -> joined env scrutinee' binder alternatives' (8 :: Int)
            Just (Alt AltDefault [] [] rhs NE.:| [])
              | ExVar name <- scrutinee',
                Set.member name evaluated ->
                  pure (substExpr (foldMap (\named -> Map.singleton (binderName named) scrutinee') binder) rhs)
            Just merged -> pure (mkCase env scrutinee' binder merged)
        ExApp function argument -> ExApp <$> go evaluated env function <*> go evaluated env argument
        ExTyApp function ty -> (`ExTyApp` ty) <$> go evaluated env function
        ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go evaluated env scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go evaluated env body
        ExPack package witness payload -> ExPack package witness <$> go evaluated env payload
        ExUnpack typeBinder binder package body -> do
          package' <- go evaluated env package
          ExUnpack typeBinder binder package' <$> go evaluated (extendBinder (extendBinder env typeBinder) binder) body
        ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (go evaluated env) arguments
        ExVar {} -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
    scrutineeName scrutinee =
      case scrutinee of
        ExVar name -> Set.singleton name
        _ -> Set.empty
    -- Give each group of equal alternatives a join point, one group at a
    -- time. The calls are small, so a group shares only once.
    joined env scrutinee binder alternatives fuel = do
      result <- if fuel <= 0 then pure Nothing else joinEqualAlternatives env scrutinee binder alternatives
      case result of
        Just (ExLet bind (ExCase scrutinee' binder' alternatives')) -> ExLet bind <$> joined (extendBinder env (bindBinder bind)) scrutinee' binder' alternatives' (fuel - 1)
        _ -> pure (mkCase env scrutinee binder alternatives)

-- | Whether the right-hand side of an alternative can move to another
-- alternative: a literal or default alternative, or the alternative of a
-- constructor whose result type gives each of its type parameters as a
-- distinct variable. A match on another constructor, such as a GADT
-- constructor, can refine a type that its right-hand side needs.
uniformAlternative :: TypeEnv -> Alt -> Bool
uniformAlternative env alternative =
  case altCon alternative of
    AltData con
      | Just conType <- lookupHeaderType env con ->
          let (foralls, result) = splitForAlls env conType
              (_, resultArgs) = typeSpine (reduceType env result)
              variables = [name | TyVar name <- resultArgs]
           in length variables == length resultArgs
                && length (List.nub variables) == length variables
                && all (`elem` map binderName foralls) variables
      | otherwise -> False
    _ -> True

-- | The most fields that 'shareFieldAlternatives' reads for shared code.
sharedFieldLimit :: Int
sharedFieldLimit = 2

-- | The smallest code that 'shareFieldAlternatives' shares.
sharedSizeLimit :: Int
sharedSizeLimit = 10

-- | The most alternatives that a search for equal alternatives examines.
-- A case with many alternatives is a jump table, and the search compares
-- each pair.
mergeAlternativeLimit :: Int
mergeAlternativeLimit = 32

-- | The most literal alternatives that 'impliedLiteralAlternatives'
-- checks in one case.
impliedLiteralLimit :: Int
impliedLiteralLimit = 4

-- | The largest default alternative that 'impliedLiteralAlternatives'
-- simplifies again.
impliedSizeLimit :: Int
impliedSizeLimit = 60

-- | Whether an expression is a constructor application or a lambda,
-- under casts and type applications. Such an expression is a value, and
-- it is not a variable. A constructor application is a value only when
-- 'constructorArgumentsReady' holds for its arguments. The code generator
-- erases a type lambda, so a type lambda is a value only when its body is
-- a value.
isHeadNormal :: TypeEnv -> Expr -> Bool
isHeadNormal types expr =
  case fst (peelCasts expr) of
    ExLam {} -> True
    ExTyLam _ body -> isHeadNormal types body
    core ->
      case collectSpine core of
        (ExVar name, arguments@(_ : _)) -> isConstructorName name && constructorArgumentsReady types arguments
        _ -> False

-- | Whether building a constructor application evaluates nothing. A
-- constructor builds an unlifted field at once, so a field that is a call,
-- as the field of @I# (listLengthFrom xs 0#)@, runs when the application is
-- built, and the call can fail. Thus each argument of an unlifted type must
-- be an atom. A lifted argument only becomes a thunk. An argument whose type
-- is not known counts as unlifted.
constructorArgumentsReady :: TypeEnv -> [Arg] -> Bool
constructorArgumentsReady types = all ready
  where
    ready argument =
      case argument of
        Left _ -> True
        Right value -> isAtom value || isLiftedExpr types value == Just True
    isAtom value =
      case fst (peelCasts value) of
        ExVar _ -> True
        ExLit {} -> True
        ExCoercion {} -> True
        ExTyApp inner _ -> isAtom inner
        ExPack _ _ payload -> isAtom payload
        _ -> False

-- | The constructor, the field types and the field names of a case that
-- only evaluates its scrutinee, when the body of the case takes the
-- case binder or a variable scrutinee apart. The type of the variable has one
-- constructor, which binds no existential type. Such a case can take
-- the value apart at once: it evaluates the value at the same
-- point, and the case in the body then selects the fields. The names
-- come from the first case in the body that takes the value apart.
forcedConstructor :: Simpl -> Expr -> Binder -> Expr -> Maybe (Name, [Type], [Name])
forcedConstructor env scrutinee named rhs = do
  let names = binderName named : [variable | ExVar variable <- [scrutinee]]
      types = spEnv env
  guard (isLiftedBinder types named)
  (TyCon tyCon, typeArgs) <- Just (typeSpine (reduceType types (binderType named)))
  [con] <- Map.lookup tyCon (teDataCons types)
  guard (Map.lookup con (teConRepresentations types) /= Just UnboxedTupleConstructor)
  (fieldTypes, _) <- constructorFieldsAtType types con typeArgs
  hints <- firstMatch con names rhs
  guard (length hints == length fieldTypes)
  Just (con, fieldTypes, hints)
  where
    -- The binder names of the first case that takes one of the names
    -- apart with the constructor, in the order of a walk of the body.
    firstMatch con names = go
      where
        go expr =
          case expr of
            ExCase inner _ (NE.toList -> alternatives)
              | ExVar var <- fst (peelCasts inner),
                var `elem` names,
                Alt (AltData matched) [] fields _ : _ <- alternatives,
                matched == con ->
                  Just (map binderName fields)
              | otherwise -> go inner <|> List.foldr ((<|>) . go . altRhs) Nothing alternatives
            ExLam _ inner -> go inner
            ExTyLam _ inner -> go inner
            ExLet bind inner -> go (bindRhs bind) <|> go inner
            ExRec binds inner -> List.foldr ((<|>) . go . bindRhs) Nothing binds <|> go inner
            ExApp function argument -> go function <|> go argument
            ExTyApp function _ -> go function
            ExCast inner _ -> go inner
            ExPack _ _ payload -> go payload
            ExUnpack _ _ package inner -> go package <|> go inner
            ExForeignCall _ _ arguments -> List.foldr ((<|>) . go) Nothing arguments
            ExAbsurd inner _ -> go inner
            _ -> Nothing

-- | A strict match of a constructor with one unlifted field, whose
-- scrutinee is a case, a let or a recursive group, and whose every tail
-- is that constructor, as the result of @min 11 n@:
--
-- > let! I# y = case c of { 1# -> I# 11#; _ -> n' };
-- > rest
--
-- where @n'@ is a let of @I# n@. The tails give the field in place of the
-- constructor, so the match takes the field and no tail builds the box:
--
-- > let! y = case c of { 1# -> 11#; _ -> n };
-- > rest
--
-- A case of a case would copy @rest@ into each tail. This rewrite copies
-- nothing. Each tail is the constructor of a trivial field, a local or
-- top-level known constructor of a trivial field, or a tail that does
-- not return. Then the scrutinee only selects a variable or a literal.
-- Any other tail keeps the box, and the rewrite does not apply:
--
-- * A call in a tail would have to be taken apart by a case there, and
--   the smaller scrutinee would make the growing inliner copy the callee
--   at such sites.
-- * A field that computes, such as @x +# 1#@, in a tail of a case makes
--   a strict let of a case whose tails compute. A later walk pushes the body of such a let
--   into each tail, where the case of a case keeps one join point for it.
--
-- A scrutinee with one tail, such as a recursive group around a box of a
-- call, gives any field: the strict let then evaluates the call where the
-- match did.
--
-- The type has one constructor, and the case binder has no use.
--
-- The result is the field binder, the new scrutinee and the body of the
-- alternative, which is not simplified. The body stays after the strict
-- let, so the rewrite does not copy it.
unboxedFieldCase :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Binder, Expr, Expr))
unboxedFieldCase env scrutinee binder alternatives
  | [Alt (AltData con) [] [field] rest] <- alternatives,
    maybe True ((`unused` rest) . binderName) binder,
    not (isLiftedBinder types field),
    isBranching scrutinee,
    Just conType <- lookupHeaderType types con,
    (_, [_], result) <- splitConstructorType types conType,
    Just tyCon <- typeHead (reduceType types result),
    Map.lookup tyCon (teDataCons types) == Just [con],
    tailList <- tails Set.empty scrutinee,
    any (isJust . knownField con) tailList,
    all (\(bound, expr) -> isAbsurd expr || maybe False (\argument -> single tailList || isTrivial argument) (knownField con (bound, expr))) tailList =
      pure (Just (field, rewrite con (binderType field) Set.empty scrutinee, rest))
  | otherwise = pure Nothing
  where
    types = spEnv env
    isAbsurd expr =
      case expr of
        ExAbsurd {} -> True
        _ -> False
    single list =
      case list of
        [_] -> True
        _ -> False
    isBranching expr =
      case expr of
        ExCase {} -> True
        ExLet {} -> True
        ExRec {} -> True
        _ -> False
    -- The tails of an expression, with the names bound around each one.
    tails bound expr =
      case expr of
        ExCase _ caseBinder caseAlternatives ->
          concat
            [ tails (Set.fromList (map binderName (foldr (:) [] caseBinder <> altBinders alternative)) <> bound) (altRhs alternative)
            | alternative <- NE.toList caseAlternatives
            ]
        ExLet bind body -> tails (Set.insert (binderName (bindBinder bind)) bound) body
        ExRec binds body -> tails (Set.fromList (map (binderName . bindBinder) binds) <> bound) body
        _ -> [(bound, expr)]
    -- The field of a tail that is the constructor, when it is known.
    knownField con (bound, expr) =
      case collectSpine expr of
        (ExVar name, args)
          | name == con,
            [argument] <- rights args ->
              Just argument
          | null args,
            Set.notMember name bound,
            Just body <- Map.lookup name (scopedEntries (spLocals env)) <|> knownTop env name,
            (ExVar bodyCon, bodyArgs) <- collectSpine body,
            bodyCon == con,
            [argument] <- rights bodyArgs,
            isCheapValue (spArity (spFixed env)) argument,
            not (exprMentionsAny bound argument) ->
              Just argument
        _ -> Nothing
    rewrite con fieldType bound expr =
      case expr of
        ExAbsurd inside _ -> ExAbsurd inside fieldType
        ExCase inside caseBinder caseAlternatives ->
          ExCase inside caseBinder (fmap (\alternative -> alternative {altRhs = rewrite con fieldType (Set.fromList (map binderName (foldr (:) [] caseBinder <> altBinders alternative)) <> bound) (altRhs alternative)}) caseAlternatives)
        ExLet bind body -> ExLet bind (rewrite con fieldType (Set.insert (binderName (bindBinder bind)) bound) body)
        ExRec binds body -> ExRec binds (rewrite con fieldType (Set.fromList (map (binderName . bindBinder) binds) <> bound) body)
        _ -> fromMaybe expr (knownField con (bound, expr))

-- | A strict match on an unboxed tuple whose alternative first takes a
-- component apart, as the bind of an @IO Int@ action does:
--
-- > let! (# s, v #) = case n of { 1# -> (# s0, I# e1 #); _ -> ... };
-- > let! I# x = v;
-- > rest
--
-- The tails of the scrutinee give the fields of the component in place of
-- the component, so the match takes the fields and no tail builds the box:
--
-- > let! (# s, x #) = case n of { 1# -> (# s0, e1 #); _ -> ... };
-- > rest
--
-- A case of a case would copy @rest@ into each tail, and a join point
-- would still take the box. This rewrite copies nothing: each tail
-- changes in place. A tail that builds the tuple gives the arguments of
-- the constructor, or a case on an evaluated component. Any other tail
-- is taken apart by a case on its tuple and then on its component.
--
-- The match evaluated the component at once, so the tails can evaluate it
-- too. A tail evaluates the arguments of a tuple in an order that is not
-- fixed, so a tail gives the fields in place only when the other
-- components are trivial or the fields are safe to evaluate early. The
-- rewrite applies only when at least one tail builds the constructor, the
-- component has one constructor, and the program has the larger tuple.
-- The two binders of the component, and the binder of the tuple, must
-- have no other use.
nestedComponentCase :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Expr, Alt))
nestedComponentCase env scrutinee binder alternatives
  | [Alt (AltData tupleCon) [] components inner] <- alternatives,
    Map.lookup tupleCon (teConRepresentations types) == Just UnboxedTupleConstructor,
    maybe True ((`unused` inner) . binderName) binder,
    ExCase (ExVar componentName) innerBinder (Alt (AltData con) [] fields@(_ : _) rest NE.:| []) <- inner,
    (before, component : after) <- List.break ((== componentName) . binderName) components,
    maybe True ((`unused` rest) . binderName) innerBinder,
    unused componentName rest,
    isLiftedType types (binderType component),
    Just tyCon <- typeHead (reduceType types (binderType component)),
    Map.lookup tyCon (teDataCons types) == Just [con],
    position <- length before,
    flat <- before <> fields <> after,
    Just reps <- traverse (repOf types . binderType) flat,
    count <- T.pack (show (length flat)),
    -- 'passTypeNames' has the unboxed tuples.
    newCon <- wiredGhcTypes (tePrimPackage types) ("Tuple" <> count <> "#") SortDataConstructor,
    newTyCon <- wiredGhcTypes (tePrimPackage types) ("Tuple" <> count <> "#") SortTypeConstructor,
    isJust (lookupHeaderType types newCon),
    isJust (lookupHeaderType types newTyCon),
    newArguments <- reps <> map binderType flat,
    newType <- List.foldl' TyApp (TyCon newTyCon) newArguments,
    any (constructs tupleCon (length components) con position) (tails scrutinee) = do
      let build = List.foldl' ExApp (List.foldl' ExTyApp (ExVar newCon) newArguments)
          fieldsOf value =
            case collectSpine value of
              (ExVar head', spine) | head' == con, values <- rights spine, length values == length fields -> Just values
              _ -> Nothing
          trivialOthers values = all isTrivial (take position values <> drop (position + 1) values)
          freshBinders = mapM (\named -> (`Binder` binderType named) <$> freshLocal (binderName named))
          -- The tuple again, with the fields of the component in place.
          caseOnComponent value values = do
            binders <- freshBinders fields
            pure (ExCase value Nothing (Alt (AltData con) [] binders (build (take position values <> map (ExVar . binderName) binders <> drop (position + 1) values)) NE.:| []))
          rewrite evaluated expr =
            case expr of
              ExAbsurd inside _ -> pure (ExAbsurd inside newType)
              ExCase inside caseBinder caseAlternatives ->
                ExCase inside caseBinder
                  <$> traverse (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> rewrite (foldr (Set.insert . binderName) evaluated caseBinder) (altRhs alternative)) caseAlternatives
              ExLet bind body -> ExLet bind <$> rewrite evaluated body
              ExRec binds body -> ExRec binds <$> rewrite evaluated body
              _
                | Just values <- tupleValues tupleCon (length components) expr,
                  value <- values !! position ->
                    case (fieldsOf value, value) of
                      (Just arguments, _)
                        | trivialOthers values || and (zipWith safeField fields arguments) ->
                            pure (build (take position values <> arguments <> drop (position + 1) values))
                      (Nothing, ExVar name)
                        | trivialOthers values || Set.member name evaluated || Set.member name (spEvaluated env) ->
                            caseOnComponent value values
                      _ -> generic expr
                | otherwise -> generic expr
          generic expr = do
            binders <- freshBinders components
            body <- caseOnComponent (ExVar (binderName (binders !! position))) (map (ExVar . binderName) binders)
            pure (ExCase expr Nothing (Alt (AltData tupleCon) [] binders body NE.:| []))
      scrutinee' <- rewrite Set.empty scrutinee
      -- A lifted strict field of the component holds an evaluated value,
      -- but a component of the tuple does not show it. The match thus
      -- evaluates each such field that the rest uses, which only tests
      -- the value. A constructor in the rest can then take the field as
      -- a strict field again.
      let strict = MonoidMap.get con (teConStrictFields types)
          strictFields =
            [ binderName field
            | (index, field) <- zip [0 :: Int ..] fields,
              index `IntSet.member` strict,
              isLiftedType types (binderType field),
              not (unused (binderName field) rest)
            ]
          evaluate field inner' = ExCase (ExVar field) Nothing (Alt AltDefault [] [] inner' NE.:| [])
      pure (Just (scrutinee', Alt (AltData newCon) [] flat (foldr evaluate rest strictFields)))
  | otherwise = pure Nothing
  where
    types = spEnv env
    -- The components of a tail that builds the tuple.
    tupleValues tupleCon size expr =
      case collectSpine expr of
        (ExVar head', spine)
          | head' == tupleCon,
            values <- rights spine,
            length values == size ->
              Just values
        _ -> Nothing
    tails expr =
      case expr of
        ExCase _ _ caseAlternatives -> concatMap (tails . altRhs) caseAlternatives
        ExLet _ body -> tails body
        ExRec _ body -> tails body
        _ -> [expr]
    -- Whether a tail builds the tuple with the constructor in the component.
    constructs tupleCon size con position expr =
      case tupleValues tupleCon size expr of
        Just values | (ExVar head', _) <- collectSpine (values !! position) -> head' == con
        _ -> False
    safeField named value = isLiftedType types (binderType named) || isTrivial value || isJust (safePrimitiveCall types value)

-- | Inline a candidate whose call is the scrutinee of a case, and decide
-- the site on the case as a whole. The case of the inlined call takes
-- the alternatives into the body of the callee, where a tail that is a
-- known constructor selects one of them. What the site costs is the
-- difference between that and the case of the call, and a callee whose
-- every tail is a known constructor earns the discount of a call that
-- the case resolves: the case, the boxed result, and the call all go.
--
-- The site is decided from the guidance before the copy is made. The
-- alternatives are simplified once, after the decision, in the position
-- they end up in.
inlineScrutinee :: Simpl -> Int -> Name -> Candidate -> [Arg] -> Maybe Binder -> NE.NonEmpty Alt -> SimplM Expr
inlineScrutinee env caseTail name candidate args binder originalAlternatives = do
  let remaining = fromMaybe originalAlternatives (NE.nonEmpty (normalizeCaseAlternatives (spEnv env) binder (NE.toList originalAlternatives)))
      alternatives = NE.toList remaining
      -- The case is in the position of the site, and the copy is in the
      -- scrutinee of the case. See 'spTailCost'.
      caseEnv = env {spTailCost = caseTail}
      scrutineeEnv = env {spTailCost = scrutineeTailCost caseEnv remaining}
  args' <- mapM (either (pure . Left) (fmap Right . simplifyExpr env)) args
  let original = rebuildSpine (ExVar name) args'
      reduction = siteReduction env candidate args'
      -- A local candidate whose every tail is a known constructor
      -- resolves the case, also when no argument is known: each tail
      -- selects its alternative, and the copy does not allocate the
      -- constructor. Such a candidate must reduce at a site when it also
      -- scrutinises a parameter, and an unknown argument gives no
      -- reduction. Thus the site kept its call. The site is now taken
      -- when the copy is not larger than the call. The combining function
      -- of @Data.IntMap.differenceWith@ is such a candidate after a
      -- specialisation: it always gives @Just@, and the case on its
      -- result selects on @Just@.
      resolvesCase =
        reduction == NoReduction
          && candidateSites candidate == SitesReducing
          && guidanceTailsKnown (candidateGuidanceOf candidate)
          && isJust (tailConstructors env (candidateBody candidate))
      discount = resultDiscount env candidate alternatives
      -- When every tail of the copy is a known constructor, each tail
      -- selects one alternative: the case of the case puts it there, or
      -- a call of its join point when it is large. The tails of the case
      -- are then about those of the copy. Else the size counts every
      -- alternative once for each tail of the copy.
      scrutineeExtra growth leaves
        | guidanceTailsKnown (candidateGuidanceOf candidate) = siteExtra caseEnv growth (leaves - length alternatives)
        | otherwise = siteExtra scrutineeEnv growth (leaves - 1)
  (local, addedLeaves) <- estimateGrowth env name candidate args' reduction
  let growth = local - discount
  verdict <-
    if keepsLoop env name candidate args' reduction
      then pure (Left KeepsLoop)
      else
        if resolvesCase && growth <= 0
          then pure (Right ChargeExempt)
          else decideSite env candidate reduction False growth (scrutineeExtra growth (addedLeaves + 1))
  case verdict of
    Left reason -> do
      remarkSite env name reason
      alternatives' <- mapM (simplifyAlt (altContext caseEnv original binder alternatives)) remaining
      pure (mkCase (spEnv env) original binder alternatives')
    Right charge -> do
      remarkSite env name (Inlined growth (charge == ChargeExempt))
      before <- get
      inlined <- inlineCandidate scrutineeEnv {spCaseContext = Just alternatives} name candidate args'
      paid <- gets (nestedPaid before)
      let callGrowth = inlineSize (spEnv env) inlined - inlineSize (spEnv env) original - callDiscount env candidate args'
          inlinedLeaves = inlineTailLeaves (spEnv env) inlined
      reduced <- caseOfKnown caseEnv inlined binder alternatives
      case reduced of
        -- One alternative replaces the case and the call.
        Just result -> do
          recordSite charge paid (callGrowth - discount) (siteExtra caseEnv (callGrowth - discount) (inlineTailLeaves (spEnv env) result - inlineTailLeaves (spEnv env) (ExCase original binder remaining)))
          simplifyExpr (unfocused caseEnv) result
        Nothing -> do
          pushed <- caseOfCase caseEnv inlined binder remaining (recordSite charge paid callGrowth (scrutineeExtra callGrowth inlinedLeaves))
          case pushed of
            Just result -> pure result
            Nothing -> do
              recordSite charge paid callGrowth (siteExtra scrutineeEnv callGrowth (inlinedLeaves - 1))
              alternatives' <- mapM (simplifyAlt (altContext caseEnv inlined binder alternatives)) remaining
              pure (mkCase (spEnv env) inlined binder alternatives')

-- | What the sites inside a copy took, from the state before the copy:
-- the allowance, the growth that was free of the allowance, and the
-- allowance of the free sites. The site around them puts it back, and
-- charges its own growth in its place: that growth is in its result,
-- and it must not be charged twice.
data Paid = Paid !Int !Int !Int

nestedPaid :: SimplState -> SimplState -> Paid
nestedPaid before after =
  Paid
    (ssAllowance before - ssAllowance after)
    (ssExempt after - ssExempt before)
    (ssExemptAllowance before - ssExemptAllowance after)

-- | How a taken site is charged, once its copy is made.
data Charge
  = -- | The site is free of the allowance: a reducing site within its
    -- limit, or a requested site within the requested site limit. The
    -- allowance that the copies inside it took is given back, and the
    -- limit of the value grows by the growth, so a later round does not
    -- charge it either.
    ChargeExempt
  | -- | The site charges the allowance with its growth, less what the
    -- copies inside it already paid.
    ChargeAllowance
  deriving (Eq, Show)

-- | What a case on the result of a copy saves when every tail of the
-- copy is a known constructor or a literal: the case and its
-- alternatives go, and each tail becomes the alternative it selects,
-- with its fields in place. The call the case resolved earns the
-- function argument discount of the policy as well: the call, the case
-- and the boxed result all go.
--
-- The discount is never less than zero. When the copies of the
-- alternatives in the tails cost more than they save, the case of the
-- case keeps each large alternative in one join point, see 'caseOfCase'.
-- The case of the copy is then not larger than the case of the call. A
-- negative discount charged a copy of the alternative to each tail. In
-- the @text@ package, the leader length of UTF-8 has four tails, and the
-- rest of a loop body after it is large. That site got a growth of
-- about 370 nodes and stayed a call in each loop over a text.
resultDiscount :: Simpl -> Candidate -> [Alt] -> Int
resultDiscount env candidate alternatives =
  case tailConstructors env (candidateBody candidate) of
    Just tails
      | guidanceTailsKnown (candidateGuidanceOf candidate) ->
          max 0 (spDiscount (spFixed env) + caseSize - sum [selectedSize con - size | (con, size) <- tails])
    _ -> 0
  where
    altSizes = [inlineSize (spEnv env) (altRhs alternative) | alternative <- alternatives]
    caseSize = 1 + sum (map (1 +) altSizes)
    selectedSize con =
      case [alternative | alternative <- alternatives, altCon alternative == con] ++ [alternative | alternative <- alternatives, altCon alternative == AltDefault] of
        alternative : _ -> inlineSize (spEnv env) (altRhs alternative)
        [] -> caseSize

-- | The growth a copy of a candidate is expected to cause at a site,
-- from the body and the arguments, without the copy.
--
-- The copy is the body less the lambdas the arguments remove. A case in
-- the body on a parameter that gets a known constructor selects its
-- alternative, so the copy counts that alternative alone, by
-- 'exprSizeWith'. Each argument that is not trivial is bound by a let,
-- except one that the copy consumes: a constructor application given to
-- a parameter the body scrutinises goes with the case that selects on
-- it, and a function given to a parameter the body calls once lands on
-- its arguments, so the let, the lambdas and the call all go. The call
-- the copy replaces comes off, and so does the function argument
-- discount of the policy.
--
-- The estimate is a lower bound on the saving in most cases: a case on
-- a field of a known constructor, or on the result of a consumed
-- function, is not followed.
--
-- The size of the body at the known arguments is kept in the state for a
-- top-level candidate: the body is fixed for the walk, and the sites of
-- one body often give the same arguments to the same callee. A local
-- candidate is measured each time, because its binder types can depend
-- on the scope of the site.
estimateGrowth :: Simpl -> Name -> Candidate -> [Arg] -> Reduction -> SimplM (Int, Int)
estimateGrowth env name candidate args reduction = do
  residual <- residualSize
  let local =
        residual
          - length applied
          + sum (map addition applied)
          -- The head of the call, and the arguments that no lambda takes.
          - 1
          - sum [argumentSize argument | argument <- drop (length applied) (rights args)]
          - callDiscount env candidate args
  pure (local, copyLeaves - 1)
  where
    body = candidateBody candidate
    applied = valueArguments body args
    -- The tail leaves of the copy: those of the body under the lambdas
    -- the arguments remove. A lambda that stays is one leaf.
    copyLeaves
      | guidanceLeaves (candidateGuidanceOf candidate) <= 1 = 1
      | otherwise = inlineTailLeavesWith (spEnv env) known (applyLambdas (length applied) body)
    applyLambdas count expr =
      case expr of
        ExTyLam binder inner -> ExTyLam binder (applyLambdas count inner)
        ExLam _ inner | count > 0 -> applyLambdas (count - 1) inner
        _ -> expr
    -- What 'inlineSize' gives the call for one value argument.
    argumentSize argument = 1 + inlineSize (spEnv env) argument
    known
      | reduction == NoReduction = Map.empty
      | otherwise =
          Map.fromList
            [ (binderName binder, value)
            | (binder, argument) <- applied,
              parameterScrutinised (parameterGuidance candidate binder),
              Just value <- [argumentKnown env argument]
            ]
    residualSize
      | Map.null known = pure (guidanceSize (candidateGuidanceOf candidate))
      | OriginLocal {} <- nameOrigin name = pure (inlineSizeWith (spEnv env) known body)
      | otherwise = do
          sizes <- gets ssResidualSizes
          let key = (name, Map.toList known)
          case Map.lookup key sizes of
            Just size -> pure size
            Nothing -> do
              let size = inlineSizeWith (spEnv env) known body
              modify' (\current -> current {ssResidualSizes = Map.insert key size (ssResidualSizes current)})
              pure size
    -- What the copy has for an argument, less what the call has for it.
    --
    -- The size of an argument that the copy keeps is in both, so it goes
    -- away, and no walk measures it. The continuation of a bind in a @do@
    -- block is such an argument, and it is the rest of the block. A
    -- measure of it at each bind made the time of the block at least
    -- quadratic in its length.
    addition (binder, argument)
      | isTrivial argument = negate (argumentSize argument)
      -- A consumed constructor application: the constructor and its
      -- applications go, and each field that is not trivial is bound by
      -- a let where the alternative uses it.
      | Map.member (binderName binder) known,
        (ExVar con, fields) <- collectSpine (fst (peelCasts argument)),
        isConstructorName con =
          sum [1 + inlineSize (spEnv env) field | Right field <- fields, not (isTrivial field)] - argumentSize argument
      -- A consumed function: no let, and at its one call the lambdas it
      -- lands on go with the call, its head and its arguments. The lets
      -- around a function float out of it, see 'floatValueLets'.
      | (arity, _) <- movableArity (`Map.lookup` spArity (spFixed env)) (underLets argument),
        arity > 0,
        let parameter = parameterGuidance candidate binder,
        parameterUsedOnce parameter,
        calls <- length [() | k <- [1 .. arity], length (filter (>= k) (parameterCallArities parameter)) == 1],
        calls > 0 =
          negate (3 * calls) - 2
      -- The let of the argument is one node, as its application was.
      | otherwise = 0

-- | The constructor or literal an argument is known to be at a site: a
-- constructor application, a literal, or a variable that names a known
-- top-level value or a local binding of a constructor application.
argumentConstructor :: Simpl -> Expr -> Maybe AltCon
argumentConstructor env argument = (\(Known con _) -> con) <$> argumentKnown env argument

-- | What an argument is known to hold at a site, with its fields: see
-- 'argumentConstructor' and 'Known'.
argumentKnown :: Simpl -> Expr -> Maybe Known
argumentKnown env = go (4 :: Int)
  where
    -- A known value is followed into its fields to a fixed depth.
    go depth argument =
      case fst (peelCasts argument) of
        ExVar name
          | isConstructorName name -> Just (Known (AltData name) [])
          | depth > 0, Just body <- knownTop env name, functionArity body == 0, isKnownConstructor (spArity (spFixed env)) body -> go (depth - 1) body
          | depth > 0, Just rhs <- Map.lookup name (scopedEntries (spLocals env)) -> go (depth - 1) rhs
          | otherwise -> Nothing
        core ->
          case collectSpine core of
            (ExVar con, args)
              | isConstructorName con ->
                  Just (Known (AltData con) [if depth > 0 then go (depth - 1) field else Nothing | Right field <- args])
              -- A call of a candidate whose every tail is the same
              -- constructor: a case on the parameter that gets it
              -- selects that alternative once the call is copied, and
              -- the call is copied there, because the case gives its
              -- copy the result discount. See 'resultDiscount'.
              | Just candidate <- candidateAt env con,
                takesArgument env con candidate args,
                Just con' <- resultConstructor env candidate ->
                  Just (Known con' [])
            (ExLit literal _, []) -> Just (Known (AltLit literal) [])
            _ -> Nothing

-- | The constructor that every tail of a candidate gives, when there is
-- one.
resultConstructor :: Simpl -> Candidate -> Maybe AltCon
resultConstructor env candidate
  | guidanceTailsKnown (candidateGuidanceOf candidate),
    Just ((con, _) : rest) <- tailConstructors env (candidateBody candidate),
    all ((== con) . fst) rest =
      Just con
  | otherwise = Nothing

-- | Whether a body has a case on the given name.
scrutinises :: Name -> Expr -> Bool
scrutinises name = go
  where
    go expr =
      case expr of
        ExCase scrutinee _ (NE.toList -> alternatives) ->
          isScrutinee scrutinee || go scrutinee || any (go . altRhs) alternatives
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) || go inner
        ExRec binds inner -> any (go . bindRhs) binds || go inner
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package inner -> go package || go inner
        ExForeignCall _ _ arguments -> any go arguments
        _ -> False
    isScrutinee expr =
      case fst (peelCasts expr) of
        ExVar var -> var == name
        _ -> False

-- | Whether a body has a case on the given name, or gives the name to a
-- top-level function. A field selector such as @actionTable tables@ is a
-- call until the inliner copies it, and the case that it becomes can
-- appear in the last walk of the simplifier.
takesApart :: Name -> Expr -> Bool
takesApart name body = scrutinises name body || go body
  where
    go expr =
      case expr of
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee || any (go . altRhs) alternatives
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) || go inner
        ExRec binds inner -> any (go . bindRhs) binds || go inner
        ExApp {}
          | (ExVar function, args) <- collectSpine expr,
            isTopLevelName function,
            any (either (const False) isName) args ->
              True
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package inner -> go package || go inner
        ExForeignCall _ _ arguments -> any go arguments
        _ -> False
    isName arg =
      case fst (peelCasts arg) of
        ExVar var -> var == name
        _ -> False
    isTopLevelName function =
      case nameOrigin function of
        OriginTop {} -> True
        _ -> False

-- | Whether a name occurs in a lazy position: under a lambda, in the
-- right-hand side of a lazy let or of a recursive group, or in a lifted
-- argument of an application. Lowering makes a thunk of an expression in
-- such a position, unless the expression is a value.
lazyOccurrence :: TypeEnv -> Name -> Expr -> Bool
lazyOccurrence env0 name = go env0 False
  where
    go env lazy expr =
      case expr of
        ExVar var -> lazy && var == name
        ExLam binder inner -> go (extendBinder env binder) True inner
        ExTyLam _ inner -> go env lazy inner
        ExLet bind inner ->
          go env (lazy || isLiftedBinder env (bindBinder bind)) (bindRhs bind)
            || go (extendBinder env (bindBinder bind)) lazy inner
        ExRec binds inner ->
          let env' = extendBinders env (map bindBinder binds)
           in any (go env' True . bindRhs) binds || go env' lazy inner
        ExCase scrutinee binder alternatives ->
          go env lazy scrutinee
            || any (\alternative -> go (extendBinders env (maybe id (:) binder (altBinders alternative))) lazy (altRhs alternative)) alternatives
        ExApp function argument -> go env lazy function || go env (lazy || liftedArgument env argument) argument
        ExTyApp function _ -> go env lazy function
        ExCast inner _ -> go env lazy inner
        ExPack _ _ payload -> go env lazy payload
        ExUnpack typeBinder binder package inner ->
          let typed = extendBinder env typeBinder
           in go env (lazy || isLiftedBinder typed binder) package
                || go (extendBinder typed binder) lazy inner
        ExForeignCall _ _ arguments -> any (go env lazy) arguments
        _ -> False
    -- A variable argument is not a thunk. An argument with no known type
    -- counts as lazy.
    liftedArgument env argument
      | isTrivial argument = False
      | otherwise = fromMaybe True (isLiftedExpr env argument)

-- | The work that an evaluation does, in the order of its strength.
data Work
  = -- | Nothing, an allocation, or safe primitive calls. It can go in
    -- front of each value or after it.
    FreeWork
  | -- | Work without an effect. It can read memory, fail, or not end.
    PureWork
  | -- | Work that can have an effect.
    EffectWork
  deriving (Eq, Ord)

-- | How the evaluation of an expression meets the one use of a name.
data Meeting
  = -- | The expression does not have the name. It does this work.
    Absent !Work
  | -- | The value can move to the use.
    Meets
  | -- | Work in front of the use must stay after the value.
    Blocks

-- | Whether the value of a strict let can move to its one use, which is
-- not in a lazy position. The move puts the value after the work that the
-- body does before the use. A call evaluates its strict arguments from
-- left to right, so an argument in front of the use is such work too.
--
-- The work and the value must not depend on their order. If the value has
-- an effect, the work can only be free work: a read must not see the
-- effect too early, and a failure must not prevent the effect. If the
-- value has no effect, it can still read memory. Then the work must have
-- no effect.
--
-- In @case writeAddr# p x s of s1 -> f (indexAddr# p) s1@, the write
-- cannot move into the call, because the read is in front of it there.
--
-- In @case writeAddr# p x s of s1 -> f p s1@, the write can move into the
-- call only if @f@ takes two arguments. If it takes one, the program
-- evaluates @f p@ before the state token argument, and that can read
-- memory or fail.
--
-- The section "Order of evaluation" of @docs/system-fc.md@ gives the rules.
--
-- The walk goes through each part of the body at most one time.
movesInOrder :: (Name -> Maybe Int) -> TypeEnv -> Name -> Expr -> Expr -> Bool
movesInOrder arities env0 name value body =
  case go env0 body of
    Meets -> True
    _ -> False
  where
    effect = usesStateToken env0 value
    allowed work = work == FreeWork || work == PureWork && not effect
    go env expr =
      case expr of
        ExVar var
          | var == name -> Meets
          | isLiftedExpr env expr == Just False -> Absent FreeWork
          | otherwise -> Absent PureWork
        ExLit {} -> Absent FreeWork
        ExCoercion {} -> Absent FreeWork
        -- A lambda is a value, and the name is not in a lazy position.
        ExLam {} -> Absent FreeWork
        ExCast inner _ -> go env inner
        ExPack _ _ payload -> go env payload
        ExTyApp {} -> application env expr
        ExApp {} -> application env expr
        ExTyLam _ inner -> go env inner
        ExLet (Bind binder rhs) inner
          | isLiftedBinder env binder -> go (extendBinder env binder) inner
          | otherwise -> go env rhs `andThen` go (extendBinder env binder) inner
        ExUnpack typeBinder binder package inner
          | isLiftedBinder typed binder -> go (extendBinder typed binder) inner
          | otherwise -> go env package `andThen` go (extendBinder typed binder) inner
          where
            typed = extendBinder env typeBinder
        ExRec binds inner -> go (extendBinders env (map bindBinder binds)) inner
        ExCase scrutinee binder alternatives ->
          go env scrutinee
            `andThen` branches [go (extendBinders env (maybe id (:) binder (altBinders alternative))) (altRhs alternative) | alternative <- NE.toList alternatives]
        ExForeignCall call _ arguments ->
          inTurn env arguments `andThen'` callWork
          where
            callWork argumentWork
              | argumentWork == FreeWork, safePrimitive env call arguments = FreeWork
              | mentionsStateToken env (foreignCallType call) = EffectWork
              | otherwise = PureWork
        ExAbsurd scrutinee _ -> go env scrutinee
    application env expr =
      case castedSpine expr of
        (function, rights -> arguments)
          | null arguments -> go env function
          | ExVar con <- function, isConstructorName con -> inTurn env arguments
          | otherwise -> calledHead env function `andThen` called env (headArity function) False arguments
    -- A function that takes arguments does no work before it has them. The
    -- program evaluates any other function before the arguments.
    calledHead env function =
      case function of
        ExVar var | var /= name -> Absent FreeWork
        _ -> go env function
    headArity function =
      case function of
        ExVar var -> fromMaybe 0 (arities var)
        _ -> castedFunctionArity function
    -- The rest of the arguments of a call. When the function lacks no
    -- argument, the call so far does work before the next argument runs.
    -- That work can have an effect if the call has a state token.
    called env arity hasState arguments =
      case arguments of
        [] -> Absent callWork
        argument : rest
          | arity > 0 -> next
          | otherwise -> Absent callWork `andThen` next
          where
            next = operand env argument `andThen` called env (arity - 1) (hasState || isStateArgument env argument) rest
      where
        callWork = if hasState then EffectWork else PureWork
    isStateArgument env argument = maybe True (mentionsStateToken env) (exprType env argument)
    -- The work of a call comes after the work of its arguments.
    andThen' meeting callWork =
      case meeting of
        Absent work -> Absent (max work (callWork work))
        _ -> meeting
    inTurn env = foldr (\argument rest -> operand env argument `andThen` rest) (Absent FreeWork)
    -- The call makes a thunk or a value of a lifted argument.
    operand env argument =
      case go env argument of
        Absent _ | isLiftedExpr env argument == Just True -> Absent FreeWork
        meeting -> meeting
    andThen first' next =
      case first' of
        Absent work ->
          case next of
            Absent work' -> Absent (max work work')
            Meets | allowed work -> Meets
            _ -> Blocks
        _ -> first'
    -- An effect stays in front of the selection of an alternative.
    branches meetings =
      case [work | Absent work <- meetings] of
        works
          | length works == length meetings -> Absent (List.foldl' max FreeWork works)
          | effect || or [True | Blocks <- meetings] -> Blocks
          | otherwise -> Meets

-- | Whether an expression names a value whose type mentions a state token,
-- or calls a primitive or a foreign function whose type mentions one. Only
-- such an expression can have an effect. A name with no known type counts
-- as such a value.
usesStateToken :: TypeEnv -> Expr -> Bool
usesStateToken = go
  where
    go env expr =
      case expr of
        ExVar {} -> maybe True (mentionsStateToken env) (exprType env expr)
        ExLit {} -> False
        ExCoercion {} -> False
        ExLam binder inner -> go (extendBinder env binder) inner
        ExTyLam binder inner -> go (extendBinder env binder) inner
        ExLet (Bind binder rhs) inner -> go env rhs || go (extendBinder env binder) inner
        ExRec binds inner ->
          let env' = extendBinders env (map bindBinder binds)
           in any (go env' . bindRhs) binds || go env' inner
        ExCase scrutinee binder alternatives ->
          go env scrutinee
            || any (\alternative -> go (extendBinders env (altTypeBinders alternative <> maybe id (:) binder (altBinders alternative))) (altRhs alternative)) alternatives
        ExApp function argument -> go env function || go env argument
        ExTyApp function _ -> go env function
        ExCast inner _ -> go env inner
        ExPack _ _ payload -> go env payload
        ExUnpack typeBinder binder package inner -> go env package || go (extendBinders env [typeBinder, binder]) inner
        ExForeignCall call _ arguments -> mentionsStateToken env (foreignCallType call) || any (go env) arguments
        ExAbsurd scrutinee _ -> go env scrutinee

-- | Whether a name is a field of a constructor application that a let
-- binds.
letConstructorField :: Name -> Expr -> Bool
letConstructorField name = go
  where
    go expr =
      case expr of
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee || any (go . altRhs) alternatives
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> isField (bindRhs bind) || go (bindRhs bind) || go inner
        ExRec binds inner -> any (\bind -> isField (bindRhs bind) || go (bindRhs bind)) binds || go inner
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package inner -> isField package || go package || go inner
        ExForeignCall _ _ arguments -> any go arguments
        _ -> False
    isField rhs =
      case collectSpine rhs of
        (ExVar con, args) -> isConstructorName con && any (either (const False) isName) args
        _ -> False
    isName (ExVar var) = var == name
    isName _ = False

-- | The constructor and the size of each tail of a body, when every tail
-- is a known constructor or a literal.
tailConstructors :: Simpl -> Expr -> Maybe [(AltCon, Int)]
tailConstructors env = go . underLambdas
  where
    go expr =
      case expr of
        ExCase _ _ (NE.toList -> alternatives) -> concat <$> mapM (go . altRhs) alternatives
        ExLet _ body -> go body
        ExUnpack _ _ _ body -> go body
        ExRec _ body -> go body
        ExCast body _ -> go body
        ExTyLam _ body -> go body
        _ -> (\con -> [(con, exprSize (spEnv env) expr)]) <$> argumentConstructor env expr

-- | Whether a site keeps its call because the callee binds a local loop
-- that the site does not make better. A copy of a loop is a second loop
-- of the same size: the call costs one jump, and the copy does nothing
-- that the call does not do. A site makes the loop better when it gives a
-- known constructor to a parameter that the callee scrutinises, or a
-- function to a parameter that the callee calls: then the copy selects
-- an alternative or makes a direct call in each turn of the loop. A
-- candidate that every site takes, because its copies replace it, is
-- always taken.
--
-- This rule keeps such functions as @Data.Map.fromList@ and the loop of
-- @++@ as calls, where earlier each site had a copy of the loop.
--
-- The rule does not apply to a site of an @INLINE@ value. GHC copies such
-- a site, and the size limits of the policy still bound the copy. The
-- copy is a loop for the arguments of the site. For example, @many@ of
-- @parser-combinators@ at a known parser binds its own loop, where the
-- call made three continuation closures for each item. The copy also
-- shows the result of the loop to the site. For example, a parser takes
-- apart the @Maybe@ of a search for the next visible token at once, and
-- the copy then returns no @Maybe@. A value that the left-hand side of a
-- rewrite rule names keeps its calls, so that the rule still matches
-- them: the rule @iterateFB Cons = iterate@ undoes a fusion that did not
-- happen.
--
-- The rule does not apply inside a template. A loop in a template makes
-- the template large, and the sites of the template then keep it as a
-- call, with the loop in it once. The slow path of @ensureN@ in the
-- @binary@ package is such a loop: with the loop kept out, the template
-- is small, and each of its sixteen calls in a SHA schedule got a copy
-- of the fast path and a second copy of the decoder after it.
keepsLoop :: Simpl -> Name -> Candidate -> [Arg] -> Reduction -> Bool
keepsLoop env name candidate args reduction =
  not (spInTemplate (spFixed env))
    && guidanceLoops (candidateGuidanceOf candidate)
    && candidateSites candidate /= SitesUnconditional
    && reduction == NoReduction
    && not (givesCalledFunction env candidate args)
    && not (candidateRequested candidate && not (namedByRule env name))

-- | Whether a call gives a function to a parameter that the callee
-- calls.
givesCalledFunction :: Simpl -> Candidate -> [Arg] -> Bool
givesCalledFunction env candidate args =
  or
    [ True
    | (binder, argument) <- valueArguments (candidateBody candidate) args,
      -- A let around a function floats out of it, see 'floatValueLets'.
      valueArity (`Map.lookup` spArity (spFixed env)) (underLets argument) > 0,
      any (>= 1) (parameterCallArities (parameterGuidance candidate binder))
    ]

-- | Whether a call gives a projection to a parameter that the callee
-- calls. See 'isProjection'.
--
-- A lazy call of an unknown function is a thunk, and the thunk keeps all
-- arguments of the call alive. A copy with a known projection has the
-- selected argument in place of the thunk. The size of the callee does
-- not show this gain. For example, @unionWithKey@ of the
-- @unordered-containers@ package is a large @INLINE@ function, and
-- @union@ calls it with @const const@. Without a copy, each value of a
-- key that is in both maps was a thunk that kept the discarded value.
givesProjection :: Simpl -> Candidate -> [Arg] -> Bool
givesProjection env candidate args =
  or
    [ True
    | (binder, argument) <- valueArguments (candidateBody candidate) args,
      any (>= 1) (parameterCallArities (parameterGuidance candidate binder)),
      isProjection env argument
    ]

-- | Whether a function does no work and gives one of its arguments, a
-- name, or a literal: @id@, @const@, or a partial application of @const@.
-- The names of the values in between are followed to a fixed depth.
isProjection :: Simpl -> Expr -> Bool
isProjection env = go (4 :: Int)
  where
    go depth expr =
      case fst (peelCasts expr) of
        ExLam _ body -> isTrivial (underLambdas body) || go depth (underLambdas body)
        ExTyLam _ body -> go depth body
        core
          | (ExVar name, args) <- collectSpine core,
            depth > 0,
            all isTrivial (rights args),
            Just body <- maybe (candidateBody <$> candidateAt env name) Just (knownTop env name) ->
              functionArity body > length (rights args) && go (depth - 1) body
        _ -> False

-- | Whether an expression binds a recursive group.
hasRecursiveGroup :: Expr -> Bool
hasRecursiveGroup expr =
  case expr of
    ExRec {} -> True
    ExLet bind body -> hasRecursiveGroup (bindRhs bind) || hasRecursiveGroup body
    ExApp function argument -> hasRecursiveGroup function || hasRecursiveGroup argument
    ExTyApp function _ -> hasRecursiveGroup function
    ExLam _ body -> hasRecursiveGroup body
    ExTyLam _ body -> hasRecursiveGroup body
    ExCase scrutinee _ (NE.toList -> alternatives) -> hasRecursiveGroup scrutinee || any (hasRecursiveGroup . altRhs) alternatives
    ExAbsurd scrutinee _ -> hasRecursiveGroup scrutinee
    ExCast body _ -> hasRecursiveGroup body
    ExPack _ _ payload -> hasRecursiveGroup payload
    ExUnpack _ _ package body -> hasRecursiveGroup package || hasRecursiveGroup body
    ExForeignCall _ _ arguments -> any hasRecursiveGroup arguments
    _ -> False

-- | Decide a site from its expected growth, before any copy is made.
--
-- An unconditional site is taken whatever its growth: the copies replace
-- the value, so the program does not grow. Only what the context adds
-- must fit the allowance, see 'siteExtra'. A reducing site
-- that is not unconditional is taken free of the allowance when its
-- expected growth is within the site limit, or within the reducing site
-- limit for a strong reduction of a requested value. A requested site
-- within the requested site limit is taken free of the allowance: the
-- pragma asks for the copy, and a copy of a few nodes must not starve
-- the other sites of the value. The limit is larger when the site gives a
-- projection to a parameter that the callee calls, see 'givesProjection'.
-- Any other site is taken when its expected growth fits the site limit and
-- the allowance.
--
-- The free sites share their own allowance, see 'ssExemptAllowance'. A
-- free site that does not fit in it is decided like a measured site. A
-- parser of @megaparsec@ is a chain of @INLINE@ binds that each get a
-- known continuation. Each copy was free, and the copies inside each
-- copy were free too. One value of the aihc self-compile, a parser of
-- its lock file, grew by fifty thousand nodes in one pass.
decideSite :: Simpl -> Candidate -> Reduction -> Bool -> Int -> Int -> SimplM (Either InlineReason Charge)
decideSite env candidate reduction projects growth extra = do
  verdict <- localVerdict
  case verdict of
    Right charge | extra > 0 -> do
      allowance <- gets ssAllowance
      let fits
            | charge == ChargeExempt || candidateSites candidate == SitesUnconditional = extra <= allowance
            | otherwise = max 0 growth + extra <= allowance
      pure (if fits then verdict else Left (ContextAboveAllowance growth extra allowance))
    _ -> pure verdict
  where
    localVerdict = do
      exemptAllowance <- gets ssExemptAllowance
      -- A site that does not grow the program always fits.
      let exemptFits = growth <= 0 || growth <= exemptAllowance
      if reduction /= NoReduction
        && candidateSites candidate /= SitesUnconditional
        && growth <= reducingLimit
        && exemptFits
        then pure (Right ChargeExempt)
        else case candidateSites candidate of
          SitesUnconditional -> pure (Right ChargeAllowance)
          SitesRequested
            | growth <= requestedLimit && exemptFits -> pure (Right ChargeExempt)
            | otherwise -> measured
          SitesMeasured -> measured
          SitesReducing
            | reduction == NoReduction -> pure (Left NotReducing)
            | growth <= reducingLimit -> pure (Left (GrowthAboveExemptAllowance growth exemptAllowance))
            | otherwise -> pure (Left (GrowthAboveSiteLimit growth reducingLimit))
    requestedLimit
      | projects = max (spProjectionSiteLimit (spFixed env)) (spRequestedSiteLimit (spFixed env))
      | otherwise = spRequestedSiteLimit (spFixed env)
    reducingLimit
      | reduction == StrongReduction && candidateRequested candidate = spReducingSiteLimit (spFixed env)
      | otherwise = spSiteLimit (spFixed env)
    measured
      | growth <= 0 = pure (Right ChargeAllowance)
      | growth > spSiteLimit (spFixed env) = pure (Left (GrowthAboveSiteLimit growth (spSiteLimit (spFixed env))))
      | otherwise = do
          allowance <- gets ssAllowance
          pure (if growth <= allowance then Right ChargeAllowance else Left (GrowthAboveAllowance growth allowance))

-- | Record the decision of a site for the remarks of the pass. A site
-- that the walk decides again, in a copy that it keeps, is recorded
-- again: the remarks count the decisions.
remarkSite :: Simpl -> Name -> InlineReason -> SimplM ()
remarkSite env name reason
  | spRemarks (spFixed env) = modify' (\st -> st {ssRemarks = (name, reason) : ssRemarks st})
  | otherwise = pure ()

-- | Record a taken site with the growth its copy measured, after the
-- copy is simplified. The growth is what the result adds over the call
-- it replaces, less the discounts of the call; what the sites inside the
-- copy paid is in it, and is not charged twice. The extra growth is what
-- the context adds to the growth (see 'siteExtra'). It always charges
-- the allowance, also at a site that is free of it: the policy that makes
-- a site free looks at the copy, not at the continuation the copy
-- multiplies.
--
-- The growth of the copy contains the growth of the sites inside it. Thus
-- the charges of the sites inside it go back, and the site charges its
-- own growth. A site that is free of the allowance charges its growth to
-- the allowance of the free sites.
recordSite :: Charge -> Paid -> Int -> Int -> SimplM ()
recordSite charge (Paid paid exempted exemptPaid) growth extra =
  case charge of
    ChargeExempt ->
      modify' (\st -> st {ssAllowance = ssAllowance st + paid - extra, ssInlined = ssInlined st + 1, ssExempt = ssExempt st - exempted + max 0 growth, ssExemptAllowance = ssExemptAllowance st + exemptPaid - max 0 growth})
    ChargeAllowance ->
      modify' (\st -> st {ssAllowance = ssAllowance st - (growth + extra - paid), ssInlined = ssInlined st + 1, ssExempt = ssExempt st - exempted, ssExemptAllowance = ssExemptAllowance st + exemptPaid})

-- | How a call reduces its callee. A call reduces its callee when it gives
-- a known constructor to a parameter that the callee scrutinises. The
-- case on the parameter in the copy then selects its alternative, and when
-- the callee returns a constructor, the case of the next call on the
-- result selects its alternative too. A chain of such calls becomes
-- straight-line code with no call, no case, and no constructor in between.
data Reduction
  = NoReduction
  | -- | The argument is a local variable that holds a known constructor,
    -- such as the case binder of an alternative. The copy saves the case
    -- and no allocation.
    WeakReduction
  | -- | The argument is a constructor that the copy removes, a
    -- constructor application or an expression whose every tail is one,
    -- or a variable that names a known top-level value, such as a
    -- dictionary.
    StrongReduction
  deriving (Eq, Ord, Show)

-- | The strongest reduction that a call gives its callee. See 'Reduction'.
--
-- A site of an @INLINE@ value or a local candidate that gives a known
-- function to a parameter that the callee calls also reduces strongly.
-- The copy calls the function directly. The argument closure disappears
-- when the copy uses it once. A parser combinator receives its
-- continuations this way. A known parser at the site is a lambda under
-- its newtype cast.
siteReduction :: Simpl -> Candidate -> [Arg] -> Reduction
siteReduction env candidate args =
  List.foldl'
    max
    NoReduction
    ( [ knownArgument env argument
      | (binder, argument) <- arguments,
        parameterScrutinised (parameterGuidance candidate binder)
      ]
        <> [ StrongReduction
           | candidateRequested candidate || candidateSites candidate == SitesReducing,
             (binder, argument) <- arguments,
             any (>= 1) (parameterCallArities (parameterGuidance candidate binder)),
             knownFunction (underLets (fst (peelCasts argument)))
           ]
    )
  where
    arguments = valueArguments (candidateBody candidate) args
    knownFunction argument =
      case argument of
        ExLam {} -> True
        ExTyLam _ body -> knownFunction (fst (peelCasts body))
        _ -> valueArity (`Map.lookup` spArity (spFixed env)) argument > 0

-- | How an argument is known at a site. See 'Reduction'.
knownArgument :: Simpl -> Expr -> Reduction
knownArgument env argument =
  case fst (peelCasts argument) of
    ExVar name
      | isConstructorName name -> StrongReduction
      | Just body <- knownTop env name, isKnownConstructor (spArity (spFixed env)) body -> StrongReduction
      | Map.member name (scopedEntries (spLocals env)) || MonoidMap.nonNullKey argument (spExcluded env) -> WeakReduction
      | otherwise -> NoReduction
    core
      | tailsAreKnown env core -> StrongReduction
      | Just _ <- argumentKnown env core -> WeakReduction
      | otherwise -> NoReduction

-- | Forget the sites and the allowance a rejected copy took: its result
-- is discarded, so nothing inside it happened. The supply stays, so that
-- no name of the discarded copy is handed out again.
restoreSite :: SimplState -> SimplM ()
restoreSite before =
  modify' (\st -> st {ssAllowance = ssAllowance before, ssInlined = ssInlined before, ssExempt = ssExempt before, ssExemptAllowance = ssExemptAllowance before, ssRemarks = ssRemarks before})

-- | Whether every tail of an expression is a known constructor
-- application or a literal, so that a case on the expression resolves
-- in each of them.
tailsAreKnown :: Simpl -> Expr -> Bool
tailsAreKnown env = tailsKnownIn (spEnv env) (spArity (spFixed env))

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

-- | Whether a call gives a candidate enough arguments to inline.
--
-- A call that gives every parameter reduces to the body. A call that
-- gives fewer reduces to the lambdas that are left, with the arguments
-- bound outside them, so no work moves under a lambda that a partial
-- application shared. What the copy shows is the function value the call
-- built: @(.) f g@ becomes @λx. f (g x)@, and a caller whose result that
-- was is then a function of one more argument to the arity analysis,
-- where before it returned a partial application.
--
-- Such a call is taken only when one of its arguments is interesting: not
-- a variable, or a variable that names a known function. That is GHC's
-- rule for an unsaturated call, and it is what keeps an instance method
-- out of its own dictionary. The method helper is applied to the
-- dictionary parameters alone, @$fEqPair$c== @a $d@, and copying its body
-- into the constructor would make every case on the dictionary reduce to
-- that body, whatever its size. The size rule still decides a site that
-- this rule admits.
--
-- A call is also taken when the copy is no larger than the call, as for
-- @(.) f g@ in the continuation @cok . f@ of a parser. The partial
-- application and the lambda that replaces it hold the same arguments,
-- so the closure does not grow. In the lambda, the body sees the
-- arguments, and a call of a known function there reduces: @f x@ is then
-- not a thunk that each call of the continuation allocates. A value that
-- the left-hand side of a rewrite rule names keeps its partial calls, so
-- that the rule still matches them.
takesArgument :: Simpl -> Name -> Candidate -> [Arg] -> Bool
takesArgument env name candidate args =
  -- A function under a cast is copied only where a use casts it back,
  -- see 'castedFunction': a copy of the value elsewhere is a closure.
  not (isCastedFunction (candidateBody candidate))
    && ( count >= functionArity (candidateBody candidate)
           || (count > 0 && any interesting valueArgs)
           || (count > 0 && copySize <= callSize + 1 && not (namedByRule env name))
       )
  where
    valueArgs = rights args
    count = length valueArgs
    interesting = interestingArgument env
    -- Each argument removes one lambda from the copy. The call has the
    -- head, and one application and one argument for each argument.
    copySize = guidanceSize (candidateGuidanceOf candidate) - count
    callSize = 1 + 2 * count

-- | An argument that tells a copy of the callee something: anything but
-- a local variable, as in GHC's @interestingArg@. A variable that names
-- a known top-level function or constant counts.
interestingArgument :: Simpl -> Expr -> Bool
interestingArgument env argument =
  case argument of
    ExVar name -> Map.member name (spArity (spFixed env))
    ExTyApp body _ -> interestingArgument env body
    ExCast body _ -> interestingArgument env body
    ExPack _ _ payload -> interestingArgument env payload
    _ -> True

-- | A fresh copy of a candidate applied to simplified arguments. The
-- candidate is not inlined into its own copy.
inlineCandidate :: Simpl -> Name -> Candidate -> [Arg] -> SimplM Expr
inlineCandidate env name candidate args = do
  copy <- freshenExpr (candidateBody candidate)
  betaReduce (unfocused env) {spInline = Map.delete name (spInline env), spOfferPath = Set.insert name (spOfferPath env)} copy args

-- | The environment of the body of a binding. A known constructor
-- application is recorded for the case of a known constructor, and a
-- strict pure primitive call for the reuse of its binder.
--
-- One new environment holds every change, in place of one for each step.
bindingEnv :: Simpl -> Binder -> Expr -> Simpl
bindingEnv env0 binder rhs =
  env
    { spEnv = types,
      spEvaluated = evaluated,
      spFacts = facts,
      spLocals = locals,
      spLocalDictionaries = dictionaries,
      spCse = cse,
      spLocalArities = arities,
      spLocalPartials = withLocalPartial types arities (spFixed env) binder rhs (spLocalPartials env)
    }
  where
    name = binderName binder
    env = shadowNames [name] env0
    !types = extendBinder (spEnv env) binder
    arities = withLocalArities types [Bind binder rhs] (spLocalArities env)
    value = isValue env rhs
    evaluated
      -- A binder of an unlifted type holds a value. See 'markUnlifted'.
      | value || not (isLiftedBinder types binder) = Set.insert name (spEvaluated env)
      | otherwise = spEvaluated env
    facts
      | not value, isStrictBinder (spEnv env) binder = learnBinding name rhs (spFacts env)
      | otherwise = spFacts env
    holdsConstructor = isKnownConstructor (spArity (spFixed env)) rhs
    locals
      | holdsConstructor = withLocal name rhs (spLocals env)
      | otherwise = spLocals env
    dictionary
      | not holdsConstructor,
        isDictionaryType (binderType binder),
        (ExVar function, _ : _) <- collectSpine rhs =
          isJust (knownTop env function)
      | otherwise = False
    dictionaries
      | dictionary = Map.insert name rhs (spLocalDictionaries env)
      | otherwise = spLocalDictionaries env
    cse
      | not holdsConstructor,
        not dictionary,
        isStrictBinder (spEnv env) binder,
        isPurePrimitiveCall (spEnv env) rhs || isStateToken rhs,
        Map.notMember rhs (spCse env) =
          Map.insert rhs name (spCse env)
      | otherwise = spCse env

-- | Record a lifted binding of a partial application of a known function
-- to variables and literals:
--
-- > let c = foldlStrictFB k in ... c x rest accumulator ...
--
-- The binding does no work, and a copy of it at a call does none. Thus a
-- call of the binder becomes a call of the function, which the inliner
-- can copy, at each call and not only at one use. The binding stays for
-- the uses that are not calls.
withLocalPartial :: TypeEnv -> Map Name Int -> SimplFixed -> Binder -> Expr -> Map Name Expr -> Map Name Expr
withLocalPartial types arities fixed binder rhs partials
  | isLiftedBinder types binder,
    (ExVar _, arguments) <- collectSpine rhs,
    any isRight arguments,
    all (either (const True) plain) arguments,
    valueArity (arityIn arities fixed) rhs > 0 =
      Map.insert (binderName binder) rhs partials
  | otherwise = partials
  where
    plain argument = case argument of
      ExVar {} -> True
      ExLit {} -> True
      _ -> isLiteralConstructor argument

-- | The arity of a function in scope, a local function first. The union
-- of the two maps would cost a new map for each question.
arityInScope :: Simpl -> Name -> Maybe Int
arityInScope env = arityIn (spLocalArities env) (spFixed env)

arityIn :: Map Name Int -> SimplFixed -> Name -> Maybe Int
arityIn arities fixed name = Map.lookup name arities <|> Map.lookup name (spArity fixed)

-- | Record the arity of each binding of a lifted lambda as a local
-- function. See 'spLocalArities'.
withLocalArities :: TypeEnv -> [Bind] -> Map Name Int -> Map Name Int
withLocalArities types binds arities0 = List.foldl' add arities0 binds
  where
    add arities bind
      | arity > 0, isLiftedBinder types (bindBinder bind) = Map.insert (binderName (bindBinder bind)) arity arities
      | otherwise = arities
      where
        arity = castedFunctionArity (bindRhs bind)

-- | The lambdas of a function, through type lambdas and casts. A
-- function whose result is a newtype of a function, such as a
-- @StateT@ action over @ST@, has the lambdas of that function under a
-- cast. A call of the function with fewer arguments does no work.
castedFunctionArity :: Expr -> Int
castedFunctionArity expr =
  case expr of
    ExLam _ body -> 1 + castedFunctionArity body
    ExTyLam _ body -> castedFunctionArity body
    ExCast body _ -> castedFunctionArity body
    _ -> 0

-- | The environment of the body of a local function binding, with the
-- function as a candidate when a call can reduce it.
--
-- A lifted, non-recursive local lambda that scrutinises or calls a
-- parameter is a candidate with 'SitesReducing'. A known constructor or
-- a known function argument permits a copy within the site limit.
-- A constructor argument selects its case. A function argument exposes
-- its calls, so the copy can remove a continuation closure. A copy of a
-- lambda at a saturated call does no work twice.
--
-- A large join point is not a candidate: a function that the body only
-- calls with all its arguments in tail position. Such a function shares
-- a continuation, as the case of a case makes it, and a copy at each call
-- would copy the continuation again. See 'caseOfCase'.
--
-- A local function whose body is not larger than 'tinyLocalSize' is a
-- candidate at each site, also when no call reduces it. A copy of such a
-- body is about as large as the call. A join point can become this small
-- after it is made: the case of a case shares a large alternative, and a
-- later worker/wrapper split leaves only a call of the worker in it. The
-- lowering then compiles each call of the join point as a call of a
-- separate function, and a loop that goes through the join point does two
-- calls in each iteration.
localCandidateEnv :: Simpl -> Binder -> Expr -> Expr -> Simpl
localCandidateEnv env binder rhs body
  | isLiftedBinder (spEnv env) binder,
    not (isStrictBinder (spEnv env) binder),
    functionArity rhs > 0,
    reducing || tiny,
    not (largeJoinPoint env name rhs body),
    -- The free names of the right-hand side are a set that the
    -- candidate keeps. Thus the test comes last, so that a binding that
    -- is not a candidate does not make the set.
    Set.notMember name mentioned =
      env
        { spInline = Map.insert name (Candidate rhs (if reducing then SitesReducing else SitesUnconditional) False guidance) (spInline env),
          spLocalCandidates = withLocalCandidate (spLocalCandidates env)
        }
  | otherwise = env
  where
    name = binderName binder
    mentioned = exprFreeNames rhs
    withLocalCandidate (Scoped entries users0) =
      Scoped (Map.insert name mentioned entries) (Set.foldl' (\users free -> MonoidMap.adjust (Set.insert name) free users) users0 mentioned)
    -- The guidance walks the whole body for its size. Only a candidate
    -- needs it, so the tests below do not read it.
    guidance = candidateGuidance (spEnv env) (spArity (spFixed env)) rhs
    reducing = reducesParameter rhs
    tiny = exprSizeAtMost (spEnv env) tinyLocalSize (underLambdas rhs)

-- | The largest body of a local function that is a candidate at each site.
-- See 'localCandidateEnv'.
tinyLocalSize :: Int
tinyLocalSize = 6

-- | Whether a let binds a join point whose copies would be large: a
-- function that the body calls more than once, always with all its
-- arguments and in tail position, and whose body is larger than
-- 'joinSmallSize'. A call that gives a known constructor to a parameter
-- that the body scrutinises counts the alternative that its copy keeps,
-- as in 'joinCopyGrowth'. Such a join point is not large when its copies
-- add little, so each call can take a copy that selects its alternative.
largeJoinPoint :: Simpl -> Name -> Expr -> Expr -> Bool
largeJoinPoint env name rhs body =
  case occurrences name body of
    Occurrences uses _ ->
      uses > 1
        && not (exprSizeAtMost (spEnv env) joinSmallSize (lambdaBody rhs))
        -- The test of the tail calls is a cheaper walk than the growth,
        -- which sizes the body again for each call.
        && onlyTailCalls name (functionArity rhs) body
        && joinCopyGrowth env name rhs body > joinCopyLimit
  where
    lambdaBody expr =
      case expr of
        ExLam _ inner -> lambdaBody inner
        ExTyLam _ inner -> lambdaBody inner
        _ -> expr

-- | Whether every occurrence of the name in the expression is a call in a
-- tail of the expression with at least the given number of value
-- arguments. A cast around the call, or around its head, does not change
-- its position: lowering erases it.
onlyTailCalls :: Name -> Int -> Expr -> Bool
onlyTailCalls name arity = go
  where
    go expr =
      case expr of
        ExLet bind body -> unused name (bindRhs bind) && go body
        ExRec binds body -> all (unused name . bindRhs) binds && go body
        ExCase scrutinee _ alternatives -> unused name scrutinee && all (go . altRhs) alternatives
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> unused name package && go body
        _ ->
          case castedSpine expr of
            (ExVar head', args)
              | head' == name -> length (rights args) >= arity && all (either (const True) (unused name)) args
            _ -> unused name expr

-- | The parameters of a let-bound join point: a lambda whose every use in
-- the body is a call in tail position with exactly as many arguments as
-- the lambda has parameters. A case around the body can then move into
-- the lambda, and each call returns what the case returns.
--
-- A call under a cast does not count: the case would take apart a value
-- of the type before the cast.
joinParameters :: Bind -> Expr -> Maybe [Binder]
joinParameters bind body
  | not (null parameters),
    tailCalls body =
      Just parameters
  | otherwise = Nothing
  where
    name = binderName (bindBinder bind)
    parameters = lambdas (bindRhs bind)
    lambdas expr =
      case expr of
        ExLam named inner -> named : lambdas inner
        _ -> []
    tailCalls expr =
      case expr of
        ExLet inner rest -> unused name (bindRhs inner) && tailCalls rest
        ExRec binds rest -> all (unused name . bindRhs) binds && tailCalls rest
        ExCase scrutinee _ alternatives -> unused name scrutinee && all (tailCalls . altRhs) alternatives
        _ ->
          case collectSpine expr of
            (ExVar head', args)
              | head' == name ->
                  all isRight args && length args == length parameters && all (either (const True) (unused name)) args
            _ -> unused name expr

-- | The lets of join points at the head of an expression, and the rest.
peelJoinLets :: Expr -> ([Bind], Expr)
peelJoinLets expr =
  case expr of
    ExLet bind inner
      | isJust (joinParameters bind inner) -> first (bind :) (peelJoinLets inner)
    _ -> ([], expr)

-- | Whether an expression binds a local function with a let that
-- 'localCandidateEnv' can make a candidate: a lambda that scrutinises a
-- parameter.
hasLocalCandidate :: Expr -> Bool
hasLocalCandidate = go
  where
    go expr =
      case expr of
        ExLet bind body -> candidate (bindRhs bind) || go (bindRhs bind) || go body
        ExRec binds body -> any (go . bindRhs) binds || go body
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee || any (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package || go body
        ExForeignCall _ _ arguments -> any go arguments
        _ -> False
    candidate rhs = functionArity rhs > 0 && any (`scrutinises` rhs) (parameterNames rhs)
    parameterNames expr =
      case expr of
        ExLam binder body -> binderName binder : parameterNames body
        ExTyLam _ body -> parameterNames body
        _ -> []

-- | Forget what the environment knows about names that a binder binds
-- again. A tidied program gives sibling scopes the same names, and a
-- transformation that nests one scope in another then shadows a name.
-- The facts about the outer name must not reach the inner binder: an
-- evaluated outer variable does not make the inner one evaluated, and a
-- known value or a shared primitive call of the outer name is not the
-- inner one.
shadowNames :: [Name] -> Simpl -> Simpl
shadowNames names env
  -- Each name in the scope maps, other than 'spDone', is a name in scope,
  -- and the type environment has each name in scope. Thus a binder with
  -- a new name removes nothing. This is the usual case, because the
  -- binders that nest in a tidied program have different names.
  | any (`Map.member` teBinders (spEnv env)) names = removeNames names env
  | any (`Map.member` spDone env) names = env {spDone = List.foldl' (flip Map.delete) (spDone env) names}
  | otherwise = env

-- | 'shadowNames' for a list with a name that is in scope. This is a
-- function of its own, because its strict bindings run before a guard.
-- They must not run for the usual binder, which removes nothing.
removeNames :: [Name] -> Simpl -> Simpl
removeNames allNames env
  -- The maps keep their object when they hold none of the names, and the
  -- environment then keeps its own.
  | sameObject evaluated (spEvaluated env)
      && sameObject locals (scopedEntries (spLocals env))
      && sameObject localArities (spLocalArities env)
      && Map.size partials == Map.size (spLocalPartials env)
      && sameObject dictionaries (spLocalDictionaries env)
      && sameObject done (spDone env)
      && sameObject cse (spCse env)
      && sameObject excluded (spExcluded env)
      && null captured
      && sameObject facts (spFacts env) =
      env
  | otherwise =
      env
        { spEvaluated = evaluated,
          spLocals = (spLocals env) {scopedEntries = locals},
          spLocalArities = localArities,
          spLocalPartials = partials,
          spLocalDictionaries = dictionaries,
          spDone = done,
          spCse = cse,
          spExcluded = excluded,
          spInline = List.foldl' (flip Map.delete) (spInline env) captured,
          spLocalCandidates = (spLocalCandidates env) {scopedEntries = List.foldl' (flip Map.delete) candidates captured},
          spFacts = facts
        }
  where
    -- The names that are in scope. Only these can remove something, except
    -- from 'spDone'. An alternative often binds many names, and few of
    -- them are in scope.
    names = filter (`Map.member` teBinders (spEnv env)) allNames
    !evaluated = List.foldl' (flip Set.delete) (spEvaluated env) names
    -- A known application that mentions one of the names is not the one
    -- under the binder. See 'Scoped'.
    Scoped applications applicationUsers = spLocals env
    !locals
      | Map.null applications = applications
      | otherwise = List.foldl' (flip Map.delete) applications (names <> concatMap (\name -> Set.toList (MonoidMap.get name applicationUsers)) names)
    !localArities = List.foldl' (flip Map.delete) (spLocalArities env) names
    -- A partial application that one of the names binds again, or that
    -- mentions one of them, is not the one in scope.
    !partials =
      if Map.null (spLocalPartials env)
        then spLocalPartials env
        else Map.filterWithKey (\name rhs -> Set.notMember name shadowed && not (exprMentionsAny shadowed rhs)) (spLocalPartials env)
    !dictionaries = List.foldl' (flip Map.delete) (spLocalDictionaries env) names
    !done = List.foldl' (flip Map.delete) (spDone env) allNames
    !cse = if Map.null (spCse env) then spCse env else Map.filter (`Set.notMember` shadowed) (spCse env)
    !excluded = List.foldl' (\current name -> MonoidMap.nullify (ExVar name) current) (spExcluded env) names
    !facts = forgetNames shadowed (spFacts env)
    shadowed = Set.fromList names
    -- A local candidate that one of the names binds again, or whose body
    -- mentions one of them. The users of each name give the candidates
    -- to test: a scan of every candidate in scope for each binder was
    -- quadratic in a chain of local functions.
    Scoped candidates candidateUsers = spLocalCandidates env
    captured
      | Map.null candidates = []
      | otherwise =
          Set.toList . Set.fromList $
            [name | name <- names, Map.member name candidates]
              <> [ candidate
                 | name <- names,
                   candidate <- Set.toList (MonoidMap.get name candidateUsers),
                   Just mentioned <- [Map.lookup candidate candidates],
                   Set.member name mentioned
                 ]

-- | Record that a binder holds a known constructor application. See
-- 'spLocals'.
withLocal :: Name -> Expr -> Scoped Expr -> Scoped Expr
withLocal name application (Scoped locals users0) = Scoped (Map.insert name application locals) (mentions users0 application)
  where
    -- A binder binds a local name only. Thus a top-level name, such as
    -- the constructor, needs no entry. The usual argument is a variable,
    -- and it needs no set of names.
    mention users free
      | isLocalName free = MonoidMap.adjust (Set.insert name) free users
      | otherwise = users
    mentions !users expr =
      case expr of
        ExApp function argument -> mentions (mentions users function) argument
        ExTyApp function _ -> mentions users function
        ExVar free -> mention users free
        _ -> Set.foldl' mention users (exprFreeNames expr)

-- | Record that the binders of an unlifted type hold values: such a value
-- is never a thunk. A case with one default alternative on such a binder
-- then only names it, as on any evaluated variable.
markUnlifted :: [Binder] -> Simpl -> Simpl
markUnlifted binders env =
  case binders of
    [] -> env
    _ ->
      let !types = extendBinders (spEnv env) binders
          names = [binderName binder | binder <- binders, not (isLiftedBinder types binder)]
       in if null names
            then env {spEnv = types}
            else env {spEnv = types, spEvaluated = List.foldl' (flip Set.insert) (spEvaluated env) names}

-- | Whether an expression is a variable, under casts, that holds a value
-- in weak-head normal form.
isEvaluated :: Simpl -> Expr -> Bool
isEvaluated env expr =
  case fst (peelCasts expr) of
    ExVar name -> Set.member name (spEvaluated env)
    _ -> False

-- | Whether an expression is in weak-head normal form: a literal, a
-- lambda, a constructor application, or an evaluated variable.
isValue :: Simpl -> Expr -> Bool
isValue env expr =
  case expr of
    ExLit {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    ExVar name -> isConstructorName name || Set.member name (spEvaluated env)
    ExTyLam _ body -> isValue env body
    ExTyApp body _ -> isValue env body
    ExCast body _ -> isValue env body
    ExPack _ _ payload -> isValue env payload
    ExLet _ body -> isValue env body
    ExUnpack _ _ _ body -> isValue env body
    ExRec _ body -> isValue env body
    ExApp {} ->
      case collectSpine expr of
        (ExVar name, arguments) -> isConstructorName name && constructorArgumentsReady (spEnv env) arguments
        _ -> False
    _ -> False

-- | Simplify an alternative. Inside a constructor alternative, the case
-- binder and a scrutinee variable are known to be that constructor
-- applied to the alternative binders.
simplifyAlt :: AltContext -> Alt -> SimplM Alt
simplifyAlt context alternative = do
  let body =
        case (altScrutinee context, altCaseBinder context, altCon alternative) of
          (ExVar name, Just named, AltDefault) ->
            substExpr (Map.singleton name (ExVar (binderName named))) (altRhs alternative)
          _ -> altRhs alternative
  rhs <- simplifyExpr (alternativeEnvIn context alternative) body
  pure alternative {altRhs = rhs}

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

-- | The shared parts of the environments of the alternatives of a case.
altContext :: Simpl -> Expr -> Maybe Binder -> [Alt] -> AltContext
altContext env scrutinee binder alternatives =
  AltContext
    { altOuter = env,
      altScrutinee = scrutinee,
      altCaseBinder = binder,
      altMatched = Set.fromList [altCon alt | alt <- alternatives, altCon alt /= AltDefault],
      altFacts = facts,
      altTeaches = Facts.alternativesTeach scrutinee facts,
      altTypeArguments = snd . typeSpine . reduceType (spEnv env) <$> (binderType <$> binder <|> tailType env scrutinee),
      altContinuation = continuationEnv env (inlineTailLeaves (spEnv env) scrutinee) (map altRhs alternatives)
    }
  where
    facts = Facts.caseAlternatives (map altCon alternatives)

-- | The environment inside an alternative: its type binders are in scope,
-- and in a constructor alternative the case binder is that constructor
-- applied to the alternative binders. A scrutinee that is a variable
-- under casts is the same application under the symmetric casts, so a
-- later case on that variable, cast the same way, selects its fields.
alternativeEnv :: Simpl -> Expr -> Maybe Binder -> [Alt] -> Alt -> Simpl
alternativeEnv env scrutinee binder alternatives = alternativeEnvIn (altContext env scrutinee binder alternatives)

-- | The environment inside an alternative of a case that now encloses
-- code that it did not enclose before. What the case teaches is news in a
-- walk of simplified code: the value of a scrutinee that is a variable,
-- or the result of a comparison.
enclosingEnvIn :: AltContext -> Alt -> Simpl
enclosingEnvIn context alternative
  | isNothing (spFocus inside) = inside
  | altTeaches context = unfocused inside
  | ExVar name <- fst (peelCasts (altScrutinee context)) = focusMore [name] inside
  | otherwise = inside
  where
    inside = alternativeEnvIn context alternative

-- | 'alternativeEnv' with the shared parts of the case. A walk over all
-- the alternatives of a case uses it, with one 'AltContext'.
alternativeEnvIn :: AltContext -> Alt -> Simpl
alternativeEnvIn context alternative =
  -- One new environment holds every change, in place of one for each
  -- step.
  env
    { spEnv = types,
      spExcluded = exclusions,
      spFacts = facts,
      spLocals = locals,
      spEvaluated = evaluatedFields 0 fields (insertMaybe scrutineeName (insertMaybe (binderName <$> binder) (spEvaluated env))),
      -- The CPS conversion copies a small alternative into each tail leaf
      -- of the scrutinee. See 'continuationEnv'.
      spWeight = spWeight continuation,
      spTailCost = spTailCost continuation
    }
  where
    env0 = altOuter context
    scrutinee = altScrutinee context
    binder = altCaseBinder context
    continuation = altContinuation context
    fields = altBinders alternative
    -- The usual binder has a new name, and 'shadowNames' then changes
    -- nothing. Thus only a binder with a known name makes the list.
    env
      | any rebinds binder || any rebinds (altTypeBinders alternative) || any rebinds fields =
          shadowNames (map binderName (foldr (:) [] binder <> altTypeBinders alternative <> fields)) env0
      | otherwise = env0
    rebinds named = Map.member (binderName named) (teBinders (spEnv env0)) || Map.member (binderName named) (spDone env0)
    !types =
      let bind scope named = Map.insert (binderName named) (binderType named) scope
          !scope' = List.foldl' bind (List.foldl' bind (maybe id (flip bind) binder (teBinders (spEnv env))) (altTypeBinders alternative)) fields
       in (spEnv env) {teBinders = scope'}
    -- The binders of the strict fields and the binders of an unlifted type
    -- hold values. See 'markUnlifted'.
    evaluatedFields :: Int -> [Binder] -> Set Name -> Set Name
    evaluatedFields !position rest !names =
      case rest of
        [] -> names
        field : more
          | position `IntSet.member` strictPositions || not (isLiftedBinder types field) -> evaluatedFields (position + 1) more (Set.insert (binderName field) names)
          | otherwise -> evaluatedFields (position + 1) more names
    insertMaybe name names = maybe names (`Set.insert` names) name
    -- The case binder and the scrutinee variable hold the application.
    locals
      | isNothing binder, isNothing scrutineeName = spLocals env
      | Just application <- known =
          maybe id (\named -> withLocal (binderName named) application) binder
            . maybe id (\name -> withLocal name (List.foldl' (\body co -> ExCast body (coSym co)) application (reverse scrutineeCasts))) scrutineeName
            $ spLocals env
      | otherwise = spLocals env
    -- A fact about the scrutinee holds inside the alternative only when
    -- no binder of the alternative binds a name of the scrutinee again.
    facts
      | not (altTeaches context) = spFacts env
      | rebindsScrutinee = spFacts env
      | otherwise = learnAlternative scrutinee (binderName <$> binder) (altFacts context) (altCon alternative) (spFacts env)
    rebindsScrutinee =
      case scrutinee of
        ExVar name -> any ((name ==) . binderName) binder || any ((name ==) . binderName) fields
        _ -> exprMentionsAny (Set.fromList (map binderName (foldr (:) [] binder <> fields))) scrutinee
    exclusions
      | AltDefault <- altCon alternative,
        Just _ <- scrutineeName =
          let excluded =
                MonoidMap.get scrutinee (spExcluded env)
                  <> altMatched context
           in maybe id (\named -> MonoidMap.set (ExVar (binderName named)) excluded) binder (MonoidMap.set scrutinee excluded (spExcluded env))
      | otherwise = spExcluded env
    known =
      case altCon alternative of
        AltData con -> altTypeArguments context >>= \arguments -> constructorApplication (spEnv env) con arguments alternative
        _ -> Nothing
    (scrutineeCore, scrutineeCasts) = peelCasts scrutinee
    scrutineeName =
      case scrutineeCore of
        ExVar name -> Just name
        _ -> Nothing
    -- The positions of the strict fields of the constructor.
    strictPositions =
      case altCon alternative of
        AltData con -> MonoidMap.get con (teConStrictFields (spEnv env))
        _ -> mempty

-- | Strip the casts on an expression. The coercions come innermost
-- first, in the order the casts apply.
peelCasts :: Expr -> (Expr, [Coercion])
peelCasts expr =
  case expr of
    ExCast body coercion -> let (core, casts) = peelCasts body in (core, casts <> castChain coercion)
    _ -> (expr, [])

-- | The constructor application that an alternative matches: the
-- constructor at the type arguments of the scrutinee, applied to the type binders
-- and the field binders of the alternative. Each type argument of the
-- constructor is either fixed by the scrutinee type or bound by the
-- alternative, or the application is unknown.
constructorApplication :: TypeEnv -> Name -> [Type] -> Alt -> Maybe Expr
constructorApplication env con scrutineeArgs alternative = do
  conType <- lookupHeaderType env con
  let (foralls, resultArgs) = quantified conType
  if sameLength resultArgs scrutineeArgs then Just () else Nothing
  typeArgs <- fill foralls (altTypeBinders alternative) (zip resultArgs scrutineeArgs)
  Just (rebuildSpine (ExVar con) (map Left typeArgs <> map (Right . ExVar . binderName) (altBinders alternative)))
  where
    -- The type binders of the constructor type, and the type arguments of
    -- its result. The result of almost every constructor has a data type
    -- at the head, so the type needs no reduction as a whole.
    quantified ty =
      case ty of
        TyForAll binder body -> let (binders, arguments) = quantified body in (binder : binders, arguments)
        TyFun _ _ _ body -> quantified body
        _
          | headCanReduce env ty -> let (binders, result) = splitForAlls env ty in (binders, snd (typeSpine (reduceType env result)))
          | otherwise -> ([], snd (typeSpine ty))
    sameLength left right =
      case (left, right) of
        (_ : left', _ : right') -> sameLength left' right'
        ([], []) -> True
        _ -> False
    -- The type at the last argument that is the variable. An argument
    -- that is not a variable can reduce to one.
    fixedType name = List.foldl' (\found (argument, ty) -> if isVariable name argument then Just ty else found) Nothing
    isVariable name argument =
      case argument of
        TyVar variable -> variable == name
        _ | TyVar variable <- reduceType env argument -> variable == name
        _ -> False
    fill foralls existentials fixed =
      case foralls of
        [] -> if null existentials then Just [] else Nothing
        binder : rest
          | Just ty <- fixedType (binderName binder) fixed -> (ty :) <$> fill rest existentials fixed
          | existential : more <- existentials -> (TyVar (binderName existential) :) <$> fill rest more fixed
          | otherwise -> Nothing

extendTypeBinder :: Simpl -> Binder -> Simpl
extendTypeBinder env binder = env {spEnv = extendBinder (spEnv env) binder}

-- | Simplify an application spine. The head and the arguments are
-- simplified first. A head that names a candidate is replaced by a copy of
-- its body when the size rule accepts the reduced result.
-- | The environment under a lambda: the result receives one argument
-- fewer, and the first lambda of the binding has been passed.
--
-- The binder of the lambda is in scope. One new environment holds every
-- change, in place of one for each step.
lambdaEnv :: Simpl -> Binder -> Expr -> Simpl
lambdaEnv env0 binder body =
  env
    { spEnv = types,
      -- The binder of an unlifted type holds a value. See 'markUnlifted'.
      spEvaluated = if isLiftedBinder types binder then spEvaluated env else Set.insert (binderName binder) (spEvaluated env),
      spCredit = max 0 (spCredit env - 1),
      spInside = True,
      spCaseContext = Nothing,
      spLazyField = False,
      spTailCost = 0,
      spInScrutinee = False,
      spEscapes = not (isLambdaHead body)
    }
  where
    env = shadowNames [binderName binder] env0
    !types = extendBinder (spEnv env) binder

-- | The largest weight or tail cost that a context records. The CPS size
-- of a chain of strict lets grows as a product, and the bound keeps the
-- products of the context in range. A site in such a context does not
-- fit any allowance.
costBound :: Int
costBound = 2 ^ (30 :: Int)

-- | A cost of the context multiplied by a count of tail leaves, within
-- 'costBound'.
scaleCost :: Int -> Int -> Int
scaleCost cost count = min costBound (min costBound cost * min costBound count)

-- | The tail cost of the right-hand side of a strict let: what one more
-- tail leaf of the right-hand side adds. The CPS conversion copies a
-- small body into each leaf, with the cost of each tail leaf of the body
-- in the context of the let. It shares a large body in a join point, and
-- a new leaf then adds a join call. See 'continuationSize'. The body is
-- measured as it stands before its simplification.
strictRhsTailCost :: Simpl -> Expr -> Int
strictRhsTailCost env body = continuationTailCost env [body] (inlineSize (spEnv env) body) (inlineTailLeaves (spEnv env) body)

-- | The tail cost of the scrutinee of a case: what one more tail leaf of
-- the scrutinee adds, as for 'strictRhsTailCost', with the alternatives
-- as the continuation. The alternatives are measured as they stand
-- before their simplification.
scrutineeTailCost :: Simpl -> NE.NonEmpty Alt -> Int
scrutineeTailCost env alternatives =
  continuationTailCost env (map altRhs (NE.toList alternatives)) (sum [1 + altSize alternative | alternative <- NE.toList alternatives]) (max 1 (sum (map altLeaves (NE.toList alternatives))))
  where
    altEnv alternative = List.foldl' extendBinder (spEnv env) (altTypeBinders alternative)
    altSize alternative = inlineSize (altEnv alternative) (altRhs alternative)
    altLeaves alternative = inlineTailLeaves (altEnv alternative) (altRhs alternative)

-- | What a second tail leaf in front of a continuation adds, from the
-- size and the tail leaves of the continuation. See 'strictRhsTailCost'.
continuationTailCost :: Simpl -> [Expr] -> Int -> Int -> Int
continuationTailCost env continuation size leaves
  | continuationCopies 2 continuation == 1 = scaleCost (spWeight env) (continuationSize 2 continuation size - size)
  | otherwise = min costBound (scaleCost (spWeight env) size + scaleCost (spTailCost env) leaves)

-- | The environment of a continuation after the given number of tail
-- leaves: the body of a strict let, or an alternative of a case. The
-- continuation counts once for each leaf, unless the CPS conversion
-- shares it. See 'continuationCopies'.
continuationEnv :: Simpl -> Int -> [Expr] -> Simpl
continuationEnv env leaves continuation =
  env {spWeight = scaleCost (spWeight env) copies, spTailCost = scaleCost (spTailCost env) copies}
  where
    copies = continuationCopies leaves continuation

-- | The growth of a site in the value around it, from its local growth
-- and the change in the number of tail leaves at the site: the local
-- growth counts once for each time the context counts the site, and
-- each new tail leaf gets a copy of the continuation. See 'spWeight' and
-- 'spTailCost'. A site that adds no tail leaf and has a weight of one
-- reads neither cost.
contextGrowth :: Simpl -> Int -> Int -> Int
contextGrowth env growth addedLeaves =
  weighted + leafCost
  where
    weighted
      | growth > 0 = scaleCost (spWeight env) growth
      | otherwise = growth
    leafCost
      | addedLeaves > 0 = scaleCost (spTailCost env) addedLeaves
      | otherwise = 0

-- | What the context of a site adds to its local growth. See
-- 'contextGrowth'. It is never less than zero.
siteExtra :: Simpl -> Int -> Int -> Int
siteExtra env growth addedLeaves = contextGrowth env growth addedLeaves - growth

-- | The environment of a part that is not in leading position, such as
-- the head or an argument of an application: no lambda in it is known to
-- be entered once.
noOneShot :: Simpl -> Simpl
noOneShot env
  | spCredit env == 0 && not (spInside env) && isNothing (spCaseContext env) = env {spTailCost = 0, spInScrutinee = False}
  | otherwise = env {spCredit = 0, spInside = False, spCaseContext = Nothing, spTailCost = 0, spInScrutinee = False}

-- | The environment of the right-hand side of a local binder: its
-- credit from the analysis of the body, when it has one.
rhsEnv :: Simpl -> Name -> Simpl
rhsEnv env name = env {spCredit = Map.findWithDefault 0 name (spCredits env), spInside = False, spCaseContext = Nothing, spTailCost = 0, spInScrutinee = False}

-- | The environment of a top-level body with the given credit. The
-- credits of its local binders come from 'localCredits'.
bodyEnv :: Simpl -> Int -> Map Name Int -> Simpl
bodyEnv env credit credits = env {spCredit = credit, spInside = False, spCredits = credits, spCaseContext = Nothing, spWeight = 1, spTailCost = 0, spInScrutinee = False}

-- | Simplify an application. The head and the arguments are not in
-- leading position, but what the application becomes is: a copy of the
-- callee that lands here keeps the credit of the position.
simplifyApp :: Simpl -> Expr -> [Arg] -> SimplM Expr
simplifyApp env headExpr args =
  case headExpr of
    -- A call of a diverging value with more arguments than the value takes
    -- before it diverges never uses the other arguments. The call with
    -- only the first arguments stands for it. See 'bottomAt'. An argument
    -- that stays can be the only use of a top-level value, and the code
    -- after a call that does not return goes away only after the last
    -- removal of unused values.
    ExVar name
      | Just arity <- Map.lookup name (spDiverging (spFixed env)),
        length (rights args) > arity,
        let whole = rebuildSpine headExpr args,
        Just ty <- exprType (spEnv env) whole,
        let cut = bottomAt (spEnv env) (spDiverging (spFixed env)) whole ty,
        cut /= whole ->
          simplifyExpr env cut
    -- A binder whose right-hand side is already simplified takes a copy
    -- of it as it is. Only arguments that the use adds give the copy new
    -- facts, so only then is its application rebuilt, with the arguments
    -- of the copy and the new ones together.
    ExVar name
      | Just done <- Map.lookup name (spDone env) -> do
          modify' (\st -> st {ssCopied = MonoidMap.adjust (+ 1) name (ssCopied st)})
          copy <- takeDone env name done
          if null args
            then pure copy
            else do
              args' <- simplifyArgs (noOneShot env) args
              let (doneHead, doneArgs) = collectSpine copy
              rebuildApp env doneHead (doneArgs ++ args')
      -- A call of a local partial application is a call of its function.
      | any isRight args,
        Just partial <- Map.lookup name (spLocalPartials env) -> do
          args' <- simplifyArgs (noOneShot env) args
          let (partialHead, partialArgs) = collectSpine partial
          rebuildApp env partialHead (partialArgs ++ args')
    _ -> do
      headExpr' <- case headExpr of
        ExVar {} -> pure headExpr
        _ -> simplifyExpr (noOneShot env) headExpr
      args' <- case headExpr of
        ExVar name | isConstructorName name -> mapM (either (pure . Left) (fmap Right . simplifyField)) args
        _ -> simplifyArgs (noOneShot env) args
      rebuildApp env headExpr' args'
  where
    -- A field of an unlifted type is not a thunk: the construction
    -- evaluates it. A copy there can remove a box, as the 'Integer' in
    -- @W8# (.. (integerToInt# (toInteger x)))@.
    simplifyField field =
      simplifyExpr (noOneShot env) {spLazyField = isLiftedExpr (spEnv env) field /= Just False} field

-- | Apply a simplified expression to simplified arguments. Only a variable
-- in the head goes through 'simplifyApp', which knows what the scope
-- tells about it. A walk of any other head would simplify it again.
applySimplified :: Simpl -> Expr -> [Arg] -> SimplM Expr
applySimplified env expr args =
  case collectSpine expr of
    (ExVar {}, _) -> simplifyApp env expr args
    (headExpr, headArgs) -> rebuildApp env headExpr (headArgs <> args)

simplifyArgs :: Simpl -> [Arg] -> SimplM [Arg]
simplifyArgs env = mapM (either (pure . Left) (fmap Right . simplifyExpr env))

-- | Rebuild an application whose head and arguments are simplified.
rebuildApp :: Simpl -> Expr -> [Arg] -> SimplM Expr
rebuildApp env headExpr' args' = do
  floated <- floatStrictArgument env headExpr' args'
  case floated of
    Just result -> pure result
    Nothing -> rebuildCall env headExpr' args'

-- | Rebuild an application whose head and arguments are simplified, and
-- whose arguments give no chain to 'floatStrictArgument'.
rebuildCall :: Simpl -> Expr -> [Arg] -> SimplM Expr
rebuildCall env headExpr' args' = do
  fired <- fireRule env headExpr' args'
  specialised <- constantCallPattern env headExpr' args'
  case headExpr' of
    _ | Just rewritten <- fired -> simplifyExpr (unfocused env) rewritten
    _ | Just reduced <- specialised -> pure reduced
    ExVar name
      | Just candidate <- candidateAt env name,
        takesArgument env name candidate args' ->
          inlineSite env name candidate (rebuildSpine headExpr' args') args'
    -- A local partial application under casts is the application of its
    -- function, as at a call of the binder itself. See 'withLocalPartial'.
    ExCast {}
      | any isRight args',
        Just partial <- localPartialHead env headExpr' -> do
          copy <- freshenExpr partial
          simplifyExpr (unfocused env) (rebuildSpine copy args')
    -- A candidate whose body is a function under a cast, such as an @IO@
    -- action, is called under the symmetric cast:
    -- @(stdoutHandle ▷ co) s@. The two casts cancel, and the function
    -- under the cast is the candidate at this site.
    ExCast castHead coercion
      | not (null args'),
        (ExVar name, prefixArgs) <- collectSpine castHead,
        Just candidate <- candidateAt env name,
        Just function <- castedFunction (spEnv env) prefixArgs coercion (candidateBody candidate),
        let candidate' = candidate {candidateBody = function, candidateGuidanceOf = candidateGuidance (spEnv env) (spArity (spFixed env)) function},
        let combinedArgs = filter isRight prefixArgs <> args',
        takesArgument env name candidate' combinedArgs ->
          inlineSite env name candidate' (rebuildSpine headExpr' args') combinedArgs
    ExLam {}
      | not (null args') ->
          betaReduce (simplifiedHead env) headExpr' args'
    ExTyLam {} | not (null args') -> betaReduce (simplifiedHead env) headExpr' args'
    -- A let, a case or a recursive group in the head of an application
    -- takes the arguments into its body: @(let x = e in λy. b) a@ is
    -- @let x = e in b[y := a]@. An argument that is not trivial is bound
    -- once in front of the head first, so that the arguments that move are
    -- variables. See 'bindHeadArguments'.
    -- An argument with an effect cannot get a binder in front of the head.
    -- It moves into a lazy let and into a case of one alternative,
    -- such as the match of a strict field. The lowered code evaluates the
    -- head of an application before its arguments, so the scrutinee still
    -- goes first, and each argument still runs once.
    ExLet bind body
      | any (effectfulArgument env) args',
        not (isStrictBinder (spEnv env) (bindBinder bind)),
        all (either (const True) (unused (binderName (bindBinder bind)))) args' -> do
          inner <- applySimplified env body args'
          mkLet env bind inner
    ExCase scrutinee binder alternatives
      | any (effectfulArgument env) args',
        [alternative] <- NE.toList alternatives,
        let bound = foldMap (pure . binderName) binder <> map binderName (altBinders alternative),
        all (either (const True) (\argument -> all (`unused` argument) bound)) args' -> do
          rhs <- applySimplified (alternativeEnv env scrutinee binder [alternative] alternative) (altRhs alternative) args'
          pure (mkCase (spEnv env) scrutinee binder (alternative {altRhs = rhs} NE.:| []))
    -- A case of several alternatives in the head takes a small effectful
    -- argument into each alternative. The scrutinee still goes first, and
    -- only one alternative runs, so the effect still runs once. The fused
    -- loop of an @ST@ action has this form after its @>>@ is inlined:
    -- @(case x ==# n of { 1# -> done; _ -> go (x +# 1#) }) (write s)@.
    -- In each alternative the call of the loop then takes the state token
    -- and needs no closure.
    ExCase scrutinee binder alternatives
      | any (effectfulArgument env) args',
        all (either (const True) (\argument -> copiable env argument || smallEffect env argument)) args',
        let bound = foldMap (pure . binderName) binder <> concatMap (map binderName . altBinders) (NE.toList alternatives),
        all (either (const True) (\argument -> all (`unused` argument) bound)) args',
        (length alternatives - 1) * sum [exprSize (spEnv env) argument | Right argument <- args'] <= effectCopyLimit -> do
          let caseContext = altContext env scrutinee binder (NE.toList alternatives)
          alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> applySimplified (alternativeEnvIn caseContext alternative) (altRhs alternative) args') alternatives
          pure (mkCase (spEnv env) scrutinee binder alternatives')
    ExLet {}
      | not (null args'),
        not (all (either (const True) (copiable env)) args') ->
          bindHeadArguments env headExpr' args'
    ExCase {}
      | not (null args'),
        not (all (either (const True) (copiable env)) args') ->
          bindHeadArguments env headExpr' args'
    -- A recursive group in the head takes each argument into its body
    -- once, so no argument is copied, and the argument needs no binder.
    -- An argument with an effect, such as the state token of an @ST@
    -- loop, moves too: the group only allocates its bindings, and that
    -- order cannot be seen. A local loop then gets all its arguments in
    -- the body, and lowering lifts it to a function with direct calls.
    ExRec binds body
      | any (effectfulArgument env) args',
        all (either (const True) (\argument -> all ((`unused` argument) . binderName . bindBinder) binds)) args' -> do
          inner <- applySimplified env body args'
          pure (ExRec binds inner)
    ExRec {}
      | not (null args'),
        not (all (either (const True) (copiable env)) args') ->
          bindHeadArguments env headExpr' args'
    -- A let in the head of an application is a let around the
    -- application: the binding is evaluated as often as before, and the
    -- arguments move under it once each. Rebuilding the let with 'mkLet'
    -- gives the binding a fresh chance to move to its use, because the
    -- application may have taken it out of a lambda.
    ExLet bind body
      | not (null args') ->
          if all (either (const True) (unused (binderName (bindBinder bind)))) args'
            then do
              inner <- applySimplified env body args'
              mkLet env bind inner
            else do
              fresh <- freshenExpr headExpr'
              rebuildCall env fresh args'
    ExCase scrutinee binder alternatives
      | not (null args') -> do
          -- The arguments are trivial, so a copy in each alternative costs
          -- no work. The alternative binders are distinct from every name
          -- in scope, so the copies capture nothing.
          let caseContext = altContext env scrutinee binder (NE.toList alternatives)
          alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> applySimplified (alternativeEnvIn caseContext alternative) (altRhs alternative) args') alternatives
          pure (mkCase (spEnv env) scrutinee binder alternatives')
    ExRec binds body
      | not (null args') ->
          if all (either (const True) (\argument -> all ((`unused` argument) . binderName . bindBinder) binds)) args'
            then do
              inner <- applySimplified env body args'
              pure (ExRec binds inner)
            else do
              fresh <- freshenExpr headExpr'
              rebuildCall env fresh args'
    -- A cast on a case, a let or a recursive group in the head of an
    -- application moves into the branches, and the application follows
    -- it there. The lowered code erases the cast, and a call in a branch
    -- then gives the arguments of the application in one call: an @IO@
    -- loop whose recursive call is a case alternative gets the state
    -- token this way.
    ExCast inner coercion
      | not (null args'),
        Just pushed <- castIntoBranches (spEnv env) inner coercion -> do
          pushed' <- pushed
          rebuildApp env pushed' args'
    _ -> rebuildOther env headExpr' args'

-- | A primitive call with an effect whose arguments are all copiable,
-- such as the write of a state token. A copy of it in each alternative of
-- a case is a few nodes. See 'rebuildCall'.
smallEffect :: Simpl -> Expr -> Bool
smallEffect env argument =
  case argument of
    ExForeignCall call _ arguments -> foreignCallConvention call == Prim && all (copiable env) arguments
    _ -> False

-- | The most nodes that the copies of the arguments of an application may
-- add when the application moves into the alternatives of a case. See
-- 'rebuildCall'.
effectCopyLimit :: Int
effectCopyLimit = 32

-- | An argument that is not trivial, has an unlifted type, and is not a
-- primitive call without an effect, such as the state token that an
-- effect gives. 'bindHeadArguments' cannot bind such an argument.
effectfulArgument :: Simpl -> Arg -> Bool
effectfulArgument env arg =
  case arg of
    Right value ->
      not (copiable env value)
        && isLiftedExpr (spEnv env) value == Just False
        && isNothing (safePrimitiveCall (spEnv env) value)
    Left _ -> False

-- | Rebuild an application whose head no rewrite takes: speculate its
-- cheap cases, and bind its lazy primitive arguments.
rebuildOther :: Simpl -> Expr -> [Arg] -> SimplM Expr
rebuildOther env headExpr' args0 = do
  (wrappers, args') <- bindCheapCaseArguments env headExpr' args0
  speculated <- speculateArguments env headExpr' args'
  inner <- case speculated of
    Just result -> pure result
    Nothing -> bindApplication env headExpr' args'
  -- The state would hold a thunk of the result, and each use evaluates it.
  pure $! foldr ($) inner wrappers

-- | Decide a site of a candidate, and put a copy in place when the site
-- is taken. The original is the application as it stands.
inlineSite :: Simpl -> Name -> Candidate -> Expr -> [Arg] -> SimplM Expr
inlineSite env name candidate original args' = do
  let reduction = siteReduction env candidate args'
      -- A site in the tail of a copy made in the scrutinee of a
      -- case: that case takes the result of this copy apart too.
      discount = maybe 0 (resultDiscount env candidate) (spCaseContext env)
  verdict <-
    if keepsLoop env name candidate args' reduction
      then pure (Left KeepsLoop)
      else
        if boringLazyField env candidate reduction args'
          then pure (Left BoringLazyField)
          else do
            (local, addedLeaves) <- estimateGrowth env name candidate args' reduction
            let growth = local - discount
            fmap (\charge -> (charge, growth)) <$> decideSite env candidate reduction (givesProjection env candidate args') growth (siteExtra env growth (leavesAt addedLeaves))
  case verdict of
    Left reason -> do
      remarkSite env name reason
      pure original
    Right (charge, expected) -> do
      remarkSite env name (Inlined expected (charge == ChargeExempt))
      before <- get
      result <- inlineCandidate env name candidate args'
      paid <- gets (nestedPaid before)
      let growth = inlineSize (spEnv env) result - inlineSize (spEnv env) original - callDiscount env candidate args' - discount
      recordSite charge paid growth (siteExtra env growth (leavesAt (inlineTailLeaves (spEnv env) result - inlineTailLeaves (spEnv env) original)))
      pure result
  where
    -- See 'spInScrutinee'.
    leavesAt added
      | spInScrutinee env && guidanceTailsKnown (candidateGuidanceOf candidate) = 0
      | otherwise = added

-- | Whether a site is a call in a field of a constructor application that
-- a copy does not help, as in GHC, where such a context is boring: the
-- call reduces nothing, no argument is interesting, and the callee does
-- not return a constructor, which would make the field a value instead
-- of a thunk. A wrapper of the worker/wrapper split is @INLINE@, but GHC
-- does not copy one in a boring context either. See 'spLazyField'.
boringLazyField :: Simpl -> Candidate -> Reduction -> [Arg] -> Bool
boringLazyField env candidate reduction args =
  reduction == NoReduction
    && candidateSites candidate `elem` [SitesMeasured, SitesRequested]
    && not (any (interestingArgument env) (rights args))
    && not (isConstructorValue (candidateBody candidate))
    -- A copy of an alias is a variable, as the site is. The site is
    -- then the same value in a field and in the case that evaluates it
    -- for a strict field, which takes a copy. A copy of a projection such
    -- as @const@ is one of its arguments, so the field holds no thunk.
    && not (isTrivial (underLambdas (candidateBody candidate)))
    -- The type of the field decides this flag. Thus it is the last test.
    && spLazyField env

-- | The function under the cast of a body, at the given arguments,
-- when the given coercion undoes that cast. A body such as
-- @Λa. (λs. e) ▷ sym co@ is a function that wears a cast, and a use
-- @(f \@t ▷ co[t]) s@ calls the function itself. Value arguments before
-- the cast retain their lambdas. The site uses both argument lists, so
-- its decision includes the continuations after the cast.
castedFunction :: TypeEnv -> [Arg] -> Coercion -> Expr -> Maybe Expr
castedFunction env args coercion body =
  case (body, args) of
    (ExTyLam binder inner, Left ty : rest) -> castedFunction env rest coercion (substTypeExpr (Map.singleton (binderName binder) ty) inner)
    (ExLam binder inner, Right _ : rest) -> ExLam binder <$> castedFunction env rest coercion inner
    (ExCast function bodyCoercion, [])
      | cancelsCoercion env bodyCoercion coercion,
        functionArity function > 0 ->
          Just function
    _ -> Nothing

-- | Whether a body is a function under a cast, under its type lambdas.
-- See 'castedFunction'.
isCastedFunction :: Expr -> Bool
isCastedFunction body =
  case body of
    ExTyLam _ inner -> isCastedFunction inner
    ExCast function _ -> functionArity function > 0
    _ -> False

-- | Bind each argument of an application that is not trivial by a let in
-- front of the head, and rebuild the application with the binders.
-- 'rebuildCall' then takes the variables into the body of a let, a case
-- or a recursive group in the head, where a lambda receives them.
--
-- A lifted argument is a thunk in both forms. An unlifted argument is
-- evaluated before the call; a strict let evaluates it before the head,
-- which is the same when the argument is a primitive call that cannot
-- fail and has no effect. Any other unlifted argument keeps the
-- application as it is.
bindHeadArguments :: Simpl -> Expr -> [Arg] -> SimplM Expr
bindHeadArguments env headExpr args = do
  bound <- mapM bindArgument args
  case sequence bound of
    Nothing -> rebuildOther env headExpr args
    Just pairs -> do
      let binds = concatMap fst pairs
          inner = List.foldl' (\scope bind -> bindingEnv scope (bindBinder bind) (bindRhs bind)) env binds
      body <- rebuildCall inner headExpr (map snd pairs)
      moveArguments env binds body
  where
    bindArgument arg =
      case arg of
        Right value
          | not (copiable env value),
            Just ty <- exprType (spEnv env) value ->
              if isLiftedType (spEnv env) ty || isJust (safePrimitiveCall (spEnv env) value)
                then do
                  name <- freshLocal (Name "argument" SortValue (OriginLocal (Unique 0)))
                  pure (Just ([Bind (Binder name ty) value], Right (ExVar name)))
                else pure Nothing
          | not (copiable env value) -> pure Nothing
        _ -> pure (Just ([], arg))

-- | Build the lets of the arguments that 'bindHeadArguments' bound, around
-- the rebuilt call.
--
-- The let rule moves a lifted argument with one use to that use, and
-- simplifies the body again around it. A let for each argument then
-- simplifies the body again for each argument, and the later walks also
-- go through the arguments that the earlier moves put in the body. The
-- arguments of a call of @>>@ in a @do@ block are a statement and the rest
-- of the block. The move of the statement simplified the rest of the block
-- again, so a block of n statements was simplified n times. Thus all the
-- arguments that move go to their uses in one walk of the body, before
-- the body holds any of them. A walk that copies an argument is undone,
-- and the let rule then builds each let, as before.
moveArguments :: Simpl -> [Bind] -> Expr -> SimplM Expr
moveArguments env binds body
  | length moving < 2 = letRule
  | otherwise = do
      before <- get
      mapM_ startDone movingNames
      let kept = [bind | bind <- binds, binderName (bindBinder bind) `notElem` movingNames]
          keptEnv = List.foldl' (\scope bind -> bindingEnv scope (bindBinder bind) (bindRhs bind)) env kept
          doneEnv = keptEnv {spFocus = Just (Set.fromList movingNames), spDone = List.foldl' (\done bind -> Map.insert (binderName (bindBinder bind)) (bindRhs bind) done) (spDone keptEnv) moving}
      body' <- simplifyExpr doneEnv body
      copied <- gets ssCopied
      let copies name = MonoidMap.get name copied - MonoidMap.get name (ssCopied before)
      if all ((<= 1) . copies) movingNames
        then foldM (flip finish) body' (reverse binds)
        else do
          modify' (const before)
          letRule
  where
    letRule = foldM (flip (mkLet env)) body (reverse binds)
    moving = filter movable binds
    movingNames = map (binderName . bindBinder) moving
    movable bind =
      isLiftedBinder (spEnv env) (bindBinder bind)
        && not (isStrictBinder (spEnv env) (bindBinder bind))
        && oneUse (occurrencesUnder True (spCredit env) (spInside env) name body)
        && not (usedInCoercion (spEnv env) (bindBinder bind) body)
        && not (letConstructorField name body)
      where
        name = binderName (bindBinder bind)
    oneUse found =
      case found of
        Occurrences 1 False -> True
        _ -> False
    -- A moved argument whose binder has no use left goes away. Any other
    -- let goes to the let rule. A moved right-hand side gets fresh binders
    -- first, because its use took it as it is.
    finish bind inner
      | name `notElem` movingNames = mkLet env bind inner
      | unused name inner = pure inner
      | otherwise = do
          moved <- gets (Set.member name . ssMoved)
          rhs <- if moved then freshenExpr (bindRhs bind) else pure (bindRhs bind)
          modify' (\st -> st {ssMoved = Set.delete name (ssMoved st)})
          mkLet env bind {bindRhs = rhs} inner
      where
        name = binderName (bindBinder bind)

-- | Move the chain of an argument that the call evaluates out of the
-- call: @f (let! K x = s; e)@ is @let! K x = s; f e@. This is the strict
-- argument context of GHC's simplifier. A rule for @f@ then sees the
-- tail of the chain, which is often the application that the rule names:
-- @integerToInt# (let! W64# v = z; wordToInteger (..))@ is
-- @let! W64# v = z; integerToInt# (wordToInteger (..))@.
--
-- The call evaluates an argument before its result is known when the
-- argument is unlifted, when the demand signature of the head calls
-- the parameter strict and the call is saturated, or when the head is a
-- constructor and the argument goes to a strict field. A strict field
-- must get a value, and a chain is not a value. Then the chain runs in
-- both forms whenever the call runs: a strict callee that does not
-- terminate first evaluates the argument, and the argument does not
-- terminate either. A chain is a let or a case of one alternative, so
-- no part of the call is copied.
--
-- A case of more alternatives moves out too when all of them except one
-- raise an exception. The call goes only into the alternative that
-- returns: @f (case b of 1# -> raise# x; _ -> e)@ is
-- @case b of 1# -> raise# x; _ -> f e@. A checked shift has this form.
--
-- Every argument that the call evaluates before the moved one is
-- trivial or a value, so that the evaluations keep their order. A lazy argument
-- before it is a thunk and evaluates nothing. The moved chain gets fresh
-- binders, so that they capture no name of the other arguments. The
-- tail continues in the environment of the chain, where a case of the
-- chain gives its fields to a case in the tail. See 'floatChain'.
floatStrictArgument :: Simpl -> Expr -> [Arg] -> SimplM (Maybe Expr)
floatStrictArgument env headExpr args =
  case headExpr of
    ExVar name
      | any (either (const False) canMove) args,
        Just headType <- exprTypeUnreduced (spEnv env) headExpr,
        Just evaluated <- evaluatedArguments name headType,
        (before, (_, Right argument) : after) <- break (\(strict, arg) -> either (const False) canMove arg && strict) (zip evaluated args),
        all (\(strict, arg) -> either (const True) (\value -> isTrivial value || isValue env value) arg || not strict) before -> do
          chain <- freshenExpr argument
          let call env' tailExpr = rebuildApp env' headExpr (map snd before <> (Right tailExpr : map snd after))
          Just <$> floatChain env (exprType (spEnv env) (rebuildSpine headExpr args)) chain call
    _ -> pure Nothing
  where
    canMove argument = canFloat env argument
    -- Whether the call evaluates each argument. A type argument
    -- evaluates nothing.
    evaluatedArguments name headType = do
      types <- argumentTypes headType args
      let values = length (rights args)
          demands = case Map.lookup name (spSignatures (spFixed env)) of
            Just (Signature signature)
              | values >= length signature -> map isStrict signature <> repeat False
            _ -> repeat False
          go remaining argumentDemands =
            case remaining of
              [] -> []
              Nothing : rest -> False : go rest argumentDemands
              Just ty : rest ->
                let (demand, more) = fromMaybe (False, []) (List.uncons argumentDemands)
                 in (demand || isUnliftedArgument (spEnv env) ty) : go rest more
          -- A constructor evaluates the argument of each lifted strict
          -- field when it builds the value.
          strictFields = MonoidMap.get name (teConStrictFields (spEnv env))
          fields = [position `IntSet.member` strictFields | position <- [0 :: Int ..]]
          withFields remaining positions =
            case (remaining, positions) of
              ((Nothing, strict) : rest, _) -> strict : withFields rest positions
              ((Just _, strict) : rest, field : more) -> (strict || field) : withFields rest more
              _ -> []
      pure (withFields (zip types (go types demands)) fields)
    -- The type of each value argument, and 'Nothing' for a type argument.
    -- Only the representations of these types are read.
    argumentTypes ty remaining =
      case remaining of
        [] -> Just []
        Left argument : rest -> do
          (binder, inner) <- viewForAllUnreduced (spEnv env) ty
          (Nothing :) <$> argumentTypes (substType (binderName binder) argument inner) rest
        Right _ : rest -> do
          (_, _, argument, result) <- viewFun (spEnv env) ty
          (Just argument :) <$> argumentTypes result rest

-- | Whether an argument type has a known representation that is not
-- lifted. A representation variable can stand for a lifted one.
isUnliftedArgument :: TypeEnv -> Type -> Bool
isUnliftedArgument env ty =
  case reduceType env <$> repOf env ty of
    Just (TyVar _) -> False
    Just _ -> not (isLiftedType env ty)
    Nothing -> False

-- | A cast of a case, a let or a recursive group as the same expression
-- with the cast on each branch. The result type of the case becomes the
-- right endpoint of the coercion. A cast under the cast composes with it.
castIntoBranches :: TypeEnv -> Expr -> Coercion -> Maybe (SimplM Expr)
castIntoBranches env inner coercion =
  case inner of
    ExCase scrutinee binder alternatives -> do
      _ <- coercionEndpoints env coercion
      pure (ExCase scrutinee binder <$> mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> mkCast env (altRhs alternative) coercion) alternatives)
    ExLet bind body -> Just (ExLet bind <$> mkCast env body coercion)
    ExRec binds body -> Just (ExRec binds <$> mkCast env body coercion)
    ExCast deeper outer -> castIntoBranches env deeper (CoTrans outer coercion)
    _ -> Nothing

-- | Whether an argument can stand in several alternatives at no cost: a
-- trivial expression that is not a binder whose one use takes a copy of
-- its right-hand side, because each occurrence of such a binder becomes
-- a copy of that right-hand side, or the state token.
copiable :: Simpl -> Expr -> Bool
copiable env argument =
  (isTrivial argument && not (exprMentions (`Map.member` spDone env) argument))
    -- Every call of @realWorld#@ gives the same token, so a copy costs
    -- nothing.
    || isStateToken argument

-- | An application whose head is not copied. A safe primitive call in a
-- lazy constructor argument stays where it is: the GRIN lowering runs it
-- when it builds the constructor, so the constructor is a value and not a
-- thunk, and the call needs no strict let in front of the application.
bindApplication :: Simpl -> Expr -> [Arg] -> SimplM Expr
bindApplication env headExpr args =
  pure $! rebuildSpine headExpr (map (fmap (primitiveConstructor env)) args)

-- | Move out of the arguments of an application each case that cannot
-- fail and does not evaluate anything: a case on an evaluated variable
-- with one alternative, whose constructor is the only constructor of its
-- type. In a lazy argument, such a case is a thunk that only takes a value
-- apart. Around the application, it runs once, and the argument that is
-- left is often a constructor with a primitive call, which
-- 'bindLazyPrimitives' then binds by a strict let.
--
-- The case moves into a larger scope, so its binders are fresh.
--
-- The head is not a constructor: a constructor application is a value,
-- and a case around it is not. A binding of the application may already
-- count as evaluated, and a strict field may take it as it is, so the
-- case stays inside the lazy field there.
speculateArguments :: Simpl -> Expr -> [Arg] -> SimplM (Maybe Expr)
speculateArguments env headExpr args
  | ExVar name <- headExpr,
    not (isConstructorName name),
    any (either (const False) speculable) args = do
      (wrappers, args') <- mapAndUnzipM speculate (zip [0 :: Int ..] args)
      inner <- bindApplication env headExpr args'
      pure (Just (foldr ($) inner (concat wrappers)))
  | otherwise = pure Nothing
  where
    speculable argument =
      case argument of
        ExCase scrutinee binder (NE.toList -> [Alt (AltData con) [] _ _]) ->
          isEvaluated env scrutinee && ((binderType <$> binder <|> tailType env scrutinee) >>= onlyConstructor) == Just con
        _ -> False
    onlyConstructor ty = do
      tyCon <- typeHead (reduceType (spEnv env) ty)
      [con] <- Map.lookup tyCon (teDataCons (spEnv env))
      pure con
    -- The case moves around the application, so its binders get fresh
    -- names, unless no other part of the call mentions one of them. A copy
    -- of the whole argument made each bind of a @do@ block copy the rest
    -- of the block.
    --
    -- A tidied program gives sibling scopes the same names, so the cases
    -- of two arguments can bind the same name. Each case is closed in its
    -- own argument, but the move opens both, and the inner case would then
    -- capture the name in the other argument. Thus a case also gets fresh
    -- names when an earlier case that moves binds one of its names.
    speculate (index, argument)
      | Right value <- argument,
        speculable value = do
          fresh <- if capturesNothing index value then pure value else freshenExpr value
          pure $ case fresh of
            ExCase scrutinee binder (NE.toList -> [alternative]) ->
              ([\inner -> ExCase scrutinee binder (alternative {altRhs = inner} NE.:| [])], Right (altRhs alternative))
            _ -> ([], argument)
      | otherwise = pure ([], argument)
    capturesNothing index value =
      case value of
        ExCase _ _ (NE.toList -> [alternative]) ->
          null (altTypeBinders alternative)
            && all (\bound -> not (exprMentionsFree bound headExpr) && not (any (mentionsIn bound) (others index)) && bound `notElem` earlierNames index) (caseNames value)
        _ -> False
    -- The names that the moved cases of the earlier arguments bind.
    earlierNames index = concat [caseNames value | Right value <- take index args, speculable value]
    caseNames value =
      case value of
        ExCase _ binder (NE.toList -> [alternative]) -> map binderName (foldMap pure binder <> altBinders alternative)
        _ -> []
    others index = [arg | (other, arg) <- zip [0 ..] args, other /= index]
    mentionsIn name arg = either (const False) (exprMentionsFree name) arg

-- | Evaluate the cheap cases among the lazy arguments of a call before
-- the call. See 'cheapCase'. In a lazy argument, such a case is a
-- thunk. The thunk holds every free variable of the case, and it is
-- often larger than the value that the case gives. Evaluated before the
-- call, the case allocates only the value of its alternative, and the
-- argument is a variable. The walk also goes into the lazy constructor
-- arguments, because a constructor application is a value that the call
-- gets as it is, and a lazy field of it is a thunk too.
--
-- A constructor head keeps its arguments: a constructor application is a
-- value, and a case around it is not. The let or the call that holds the
-- application binds its cases.
--
-- An unboxed tuple is not a value of its own: the tuple gives its fields
-- to the case or the caller that takes it apart. A lazy field of the
-- tuple is a thunk. Thus the cheap cases among its fields run before the
-- tuple.
--
-- A case that only selects a literal or a constructor without fields
-- runs before an unboxed tuple too, because its thunk costs more than its
-- work. See 'selectionCase'. It also runs before a saturated call of a
-- local function, such as a loop that call patterns specialised. Before
-- the call of a top-level function, such a case stays lazy: a case
-- around a call such as @return@ of a state monad hides the lambda of
-- the call from eta expansion, and the program then allocates more.
bindCheapCaseArguments :: Simpl -> Expr -> [Arg] -> SimplM ([Expr -> Expr], [Arg])
bindCheapCaseArguments env headExpr args
  | ExVar name <- headExpr,
    isConstructorName name,
    Map.lookup name (teConRepresentations (spEnv env)) == Just UnboxedTupleConstructor,
    any (either (const False) tupleField) args = do
      bound <- mapM tupleArgument args
      pure (concatMap fst bound, map snd bound)
  | ExVar name <- headExpr,
    isConstructorName name =
      pure ([], args)
  | ExVar name <- headExpr,
    Just arity <- Map.lookup name (spLocalArities env),
    length (rights args) >= arity,
    any (either (const False) tupleField) args = do
      bound <- mapM tupleArgument args
      pure (concatMap fst bound, map snd bound)
  | any (either (const False) (hasCheapCase env)) args = do
      bound <- mapM argument args
      pure (concatMap fst bound, map snd bound)
  | otherwise = pure ([], args)
  where
    argument arg =
      case arg of
        Left _ -> pure ([], arg)
        Right value -> fmap Right <$> bindCheapCases env value
    tupleField value = selectionCase env value || hasCheapCase env value
    tupleArgument arg =
      case arg of
        Right value
          | selectionCase env value,
            Just ty <- exprType (spEnv env) value -> do
              scrutinee <- evaluateCheapCase env value
              name <- freshLocal (Name "speculated" SortValue (OriginLocal (Unique 0)))
              pure ([\inner -> ExCase scrutinee (Just (Binder name ty)) (Alt AltDefault [] [] inner NE.:| [])], Right (ExVar name))
        _ -> argument arg

-- | A case of a lifted type whose alternatives give only literals and
-- constructors without fields, such as a comparison that gives a 'Bool'.
-- The case is cheap (see 'cheapValueWords') and allocates nothing, and it
-- does not select a variable.
selectionCase :: Simpl -> Expr -> Bool
selectionCase env expr =
  case expr of
    ExCase {} ->
      cheapValueWords env expr == Just 0
        && all constantLeaf (caseLeaves expr)
        && isLiftedExpr (spEnv env) expr == Just True
    _ -> False
  where
    caseLeaves value =
      case value of
        ExCase _ _ alternatives -> concatMap (caseLeaves . altRhs) (NE.toList alternatives)
        ExLet _ body -> caseLeaves body
        ExCast body _ -> caseLeaves body
        ExPack _ _ payload -> caseLeaves payload
        _ -> [value]
    constantLeaf leaf =
      case leaf of
        ExLit {} -> True
        ExVar name -> isConstructorName name
        _ -> False

-- | Whether an expression is a cheap case, or a constructor application
-- with a cheap case among its arguments or the arguments of its
-- constructor arguments.
hasCheapCase :: Simpl -> Expr -> Bool
hasCheapCase env expr
  | isJust (cheapCase env expr) = True
  | (ExVar con, args) <- collectSpine expr,
    isConstructorName con =
      any (hasCheapCase env) (rights args)
  | otherwise = False

-- | Bind the cheap cases of a lazy value by strict cases around it. A
-- cheap case is bound itself. In a constructor application, the cheap
-- cases among its arguments are bound. Each alternative of a bound case
-- binds the cases of its own value in the same way, because the bound
-- case evaluates the alternative and the lazy fields of its value are
-- thunks otherwise.
bindCheapCases :: Simpl -> Expr -> SimplM ([Expr -> Expr], Expr)
bindCheapCases env expr
  | Just _ <- cheapCase env expr,
    Just ty <- exprType (spEnv env) expr = do
      scrutinee <- evaluateCheapCase env expr
      name <- freshLocal (Name "speculated" SortValue (OriginLocal (Unique 0)))
      pure ([\inner -> ExCase scrutinee (Just (Binder name ty)) (Alt AltDefault [] [] inner NE.:| [])], ExVar name)
  | (ExVar con, args) <- collectSpine expr,
    isConstructorName con,
    any (either (const False) (hasCheapCase env)) args = do
      bound <- mapM argument args
      pure (concatMap fst bound, rebuildSpine (ExVar con) (map snd bound))
  | otherwise = pure ([], expr)
  where
    argument arg =
      case arg of
        Left _ -> pure ([], arg)
        Right value -> fmap Right <$> bindCheapCases env value

-- | A cheap case as the scrutinee of the case that evaluates it: the
-- values of its alternatives bind their own cheap cases.
evaluateCheapCase :: Simpl -> Expr -> SimplM Expr
evaluateCheapCase env expr =
  case expr of
    ExCase scrutinee binder alternatives ->
      ExCase scrutinee binder <$> mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> evaluateCheapCase env (altRhs alternative)) alternatives
    ExLet bind body -> ExLet bind <$> evaluateCheapCase env body
    ExCast body coercion -> (`ExCast` coercion) <$> evaluateCheapCase env body
    ExPack package witness payload -> ExPack package witness <$> evaluateCheapCase env payload
    _ -> do
      (wrappers, value) <- bindCheapCases env expr
      pure (foldr ($) value wrappers)

-- | The words that a cheap case allocates on its costliest path, if the
-- expression is one. A cheap case selects on an unlifted operand that
-- cannot fail, and each alternative gives a value: an evaluated variable,
-- a literal, a constructor application of trivial arguments or of such
-- values, or another cheap case. An alternative can bind safe primitive
-- calls by strict lets first.
--
-- Such a case cannot fail and does little work, so it can run before
-- the point where the program evaluates it. It runs when the program
-- does not evaluate it at all, too, so its allocation must not exceed the
-- thunk that it replaces: a header word, an update word and a word for
-- each free variable.
--
-- A case that allocates nothing only selects a variable, as @min x y@
-- does. It stays lazy. A strict callee that is inlined later evaluates
-- it anyway, and a strict case in its place before that changed which
-- sites the inliner took: @compareBytes@ was no longer inlined at its
-- calls on literal strings in @aihc-cpp@.
cheapCase :: Simpl -> Expr -> Maybe Int
cheapCase env expr = do
  ExCase {} <- pure expr
  words' <- cheapValueWords env expr
  guard (words' > 0 && words' <= 2 + Set.size (exprValueNames expr))
  pure words'

cheapValueWords :: Simpl -> Expr -> Maybe Int
cheapValueWords env expr =
  case expr of
    ExLit {} -> Just 0
    ExCast body _ -> cheapValueWords env body
    ExPack _ _ payload -> cheapValueWords env payload
    ExVar name
      | isConstructorName name || Set.member name (spEvaluated env) -> Just 0
      | otherwise -> Nothing
    ExCase scrutinee binder alternatives
      | unliftedOperand scrutinee,
        not (any (isLiftedBinder (spEnv env)) binder),
        all (null . altBinders) alternatives ->
          maximum <$> mapM (cheapValueWords env . altRhs) (NE.toList alternatives)
    ExLet (Bind binder rhs) body
      | isStrictBinder (spEnv env) binder,
        isJust (safePrimitiveCall (spEnv env) rhs) ->
          cheapValueWords env {spEnv = extendBinder (spEnv env) binder} body
    _
      | (ExVar con, args) <- collectSpine expr,
        isConstructorName con -> do
          fields <- mapM field (rights args)
          pure (1 + length fields + sum fields)
      | otherwise -> Nothing
  where
    field value
      | isTrivial value = Just 0
      | otherwise = cheapValueWords env value
    unliftedOperand operand
      | isTrivial operand = isLiftedExpr (spEnv env) operand == Just False
      | otherwise = isJust (safePrimitiveCall (spEnv env) operand)

-- | The library 'build' of the program: the value @build@ of
-- @GHC.Internal.Base@ or @GHC.Base@ whose body is
-- @Λa. λg. g \@[a] (:) []@. A module name alone does not establish
-- the semantics, thus the body must have this form.
listBuildName :: [Decl] -> Maybe Name
listBuildName decls =
  listToMaybe
    [ valName value
    | DeclVal value <- decls,
      nameText (valName value) == "build",
      OriginTop _ moduleName <- [nameOrigin (valName value)],
      moduleName `elem` ["GHC.Base", "GHC.Internal.Base"],
      ExTyLam element (ExLam generate built) <- [valBody value],
      (ExVar applied, [Left (TyApp (TyCon _) (TyVar listElement)), Right (ExTyApp (ExVar cons) (TyVar consElement)), Right (ExTyApp (ExVar nil) (TyVar nilElement))]) <- [collectSpine built],
      applied == binderName generate,
      all (== binderName element) [listElement, consElement, nilElement],
      nameText cons == ":",
      nameText nil == "[]",
      isConstructorName cons,
      isConstructorName nil
    ]

-- | Move a cast of a list into the 'build' that makes the list:
--
-- > build \@a g ▷ [co]   ==>   build \@b (Λr. λk n. g \@r (λx. k (x ▷ co)) n)
--
-- where @co : a ~ b@. The two lists have the same elements, thus the
-- rewrite is an equality. The cast hides the 'build' from the rules: a
-- newtype that derives a class from the class of its field gives casts
-- such as @range \@Name = range \@Int ▷ [co]@, and then
-- @foldr k z (build g ▷ [co])@ does not match the @fold/build@ rule.
-- GHC matches a rule through casts. Here the cast goes into the producer.
castIntoBuild :: Simpl -> Expr -> Coercion -> SimplM (Maybe Expr)
castIntoBuild env body coercion =
  case (spListBuild (spFixed env), collectSpine body, elementCoercion coercion) of
    (Just build, (ExVar applied, [Left from, Right generate]), Just element)
      | applied == build,
        Just (_, target) <- coercionEndpoints types coercion,
        TyApp _ to <- reduceType types target,
        Just generateType <- exprType types generate,
        Just (result, inner) <- viewForAll types generateType,
        Just (_, _, stepType, restType) <- viewFun types inner,
        Just (elementRep, accumulatorRep, _, accumulatorType) <- viewFun types stepType,
        Just (_, _, nilType, _) <- viewFun types restType -> do
          result' <- freshLocal (binderName result)
          step <- freshLocal (Name "k" SortValue (OriginLocal (Unique 0)))
          nil <- freshLocal (Name "n" SortValue (OriginLocal (Unique 0)))
          item <- freshLocal (Name "x" SortValue (OriginLocal (Unique 0)))
          let rename = substType (binderName result) (TyVar result')
              stepBinder = Binder step (TyFun elementRep accumulatorRep to (rename accumulatorType))
              nilBinder = Binder nil (rename nilType)
              itemBinder = Binder item from
              cast = mkCastExpr (ExVar item) element
              producer =
                ExTyLam
                  (Binder result' (binderType result))
                  ( ExLam stepBinder $
                      ExLam nilBinder $
                        ExApp (ExApp (ExTyApp generate (TyVar result')) (ExLam itemBinder (ExApp (ExVar step) cast))) (ExVar nil)
                  )
          pure (Just (ExApp (ExTyApp (ExVar build) to) producer))
    _ -> pure Nothing
  where
    types = spEnv env
    -- The coercion of the elements, from a coercion of lists.
    elementCoercion current =
      case current of
        CoTyConApp _ [element] -> Just element
        CoSym inner -> CoSym <$> elementCoercion inner
        _ -> Nothing
    mkCastExpr expr element =
      case element of
        CoRefl _ -> expr
        _ -> ExCast expr element

-- | Fire the first active rule that matches an application, if any. The
-- right-hand side is copied with fresh binders, instantiated by the
-- match, and applied to the arguments the left-hand side did not name.
-- Rules are tried before the head is inlined, as in GHC, so that a rule
-- written for a function sees its calls.
--
-- The inliner binds the arguments of a copy to lets, so an argument that
-- a rule wants to see as an application often arrives under lets:
-- @foldr k z (let x = e in build g)@ does not match @foldr k z (build g)@.
-- When no rule matches the arguments as they are, the lazy lets at the
-- front of each value argument come off, and the rules are tried again.
-- A rule that then matches fires, and the lets go around the result, as
-- in GHC's Note [Matching lets]. The lets get fresh binders first, so
-- that they capture no name of another argument. A lazy let only
-- allocates, so the move changes no evaluation. A strict let stays.
fireRule :: Simpl -> Expr -> [Arg] -> SimplM (Maybe Expr)
fireRule env headExpr args =
  case headExpr of
    ExVar name
      | rules@(_ : _) <- rulesAt name -> do
          fuel <- gets ssRuleFuel
          let firstMatch current = listToMaybe [(rule, match) | fuel > 0, rule <- rules, Just match <- [matchRule (spEnv env) rule current]]
          case firstMatch args of
            Just (rule, match) -> Just <$> fire rule match
            Nothing
              | fuel > 0,
                any (either (const False) (not . null . fst . frontLets)) args -> do
                  peeled <- traverse peelArgument args
                  let floated = concatMap fst peeled
                  case firstMatch (map snd peeled) of
                    Just (rule, match) -> Just . (\result -> foldr ExLet result floated) <$> fire rule match
                    Nothing -> pure Nothing
              | otherwise -> pure Nothing
    _ -> pure Nothing
  where
    -- The rules of the program for a head, or else the offered rules. A
    -- graft gives all the rules of a head together.
    rulesAt name =
      case Map.lookup name (spRules (spFixed env)) of
        Just rules -> rules
        Nothing
          | OriginTop {} <- nameOrigin name -> offerRules (spOffers (spFixed env)) name
          | otherwise -> []
    fire rule match = do
      rhs <- freshenExpr (ruleRhs rule)
      modify' (\st -> st {ssRulesFired = ssRulesFired st + 1, ssRuleFuel = ssRuleFuel st - 1})
      let instantiated = substExpr (matchValues match) (substTypeExpr (matchTypes match) rhs)
      pure (rebuildSpine instantiated (matchSurplus match))
    frontLets expr =
      case expr of
        ExLet bind body
          | isLiftedBinder (spEnv env) (bindBinder bind) ->
              let (binds, inner) = frontLets body in (bind : binds, inner)
        _ -> ([], expr)
    peelArgument arg =
      case arg of
        Right expr
          | (binds@(_ : _), inner) <- frontLets expr -> do
              (binds', inner') <- freshenLets binds inner
              pure (binds', Right inner')
        _ -> pure ([], arg)

-- | The discount a call site takes off the growth of inlining, one for
-- each value argument that names a function and that the callee applies.
--
-- Inlining such an argument turns the unknown call in the body of the
-- callee into a direct call of the value the argument names, and drops
-- the closure the unknown call needed. Neither saving is a node of the
-- result, so the size alone never accepts a wrapper whose whole purpose
-- is to call its argument: @bindIO@, @thenIO@, @withForeignPtr@ and the
-- rest stay at a small positive growth for ever.
--
-- An argument that the callee scrutinises earns no discount here. The
-- case of a known constructor reduces while the copy is simplified, so
-- that saving is already a smaller result.
callDiscount :: Simpl -> Candidate -> [Arg] -> Int
callDiscount env candidate args =
  spDiscount (spFixed env)
    * length
      [ ()
      | (binder, argument) <- valueArguments (candidateBody candidate) args,
        valueArity (`Map.lookup` spArity (spFixed env)) argument > 0,
        any (>= 1) (parameterCallArities (parameterGuidance candidate binder))
      ]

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

-- | Pair the value binders of a lambda chain with the value arguments a
-- call gives them.
valueArguments :: Expr -> [Arg] -> [(Binder, Expr)]
valueArguments body args =
  case (body, args) of
    (ExTyLam _ inner, Left _ : rest) -> valueArguments inner rest
    (ExLam binder inner, Right argument : rest) -> (binder, argument) : valueArguments inner rest
    _ -> []

-- | Apply a lambda chain to simplified arguments. A trivial argument
-- replaces its parameter. Another argument is bound by a let, which the
-- let rule then simplifies.
--
-- The focus of the environment tells whether the lambda is simplified
-- already. 'rebuildCall' gets such a head, and the only news for its body
-- is what the arguments bring. The copy of a candidate has no focus.
betaReduce :: Simpl -> Expr -> [Arg] -> SimplM Expr
betaReduce env expr args =
  case (expr, args) of
    -- A type variable in the place of a type variable is no news.
    (ExTyLam binder body, Left ty : rest) ->
      let inner = case ty of
            TyVar variable | not (exprBindsName (== variable) body) -> env
            _ -> unfocused env
       in betaReduce inner (substTypeExpr (Map.singleton (binderName binder) ty) body) rest
    (ExLam binder body, [Right argument@(ExVar var)])
      | isJust (spFocus env),
        Map.member var (scopedEntries (spLocals env)),
        Just (substitution, news, inner) <- selectKnownFields env (binderName binder) argument body -> do
          -- The name of an argument can also be the name of a binder in
          -- the body, when the head comes from a scope beside the call.
          let captures = exprBindsName (`Set.member` foldMap exprValueNames substitution) inner
          inner' <- if captures then freshenExpr inner else pure inner
          simplifyExpr (focusMore (Set.toList news) env) (substExpr substitution inner')
    (ExLam binder body, Right argument : rest)
      | isTrivial argument -> betaReduce (focusOnTrivial binder argument body env) (substExpr (Map.singleton (binderName binder) argument) body) rest
      | binderName binder `nameTextIs` "eta" -> do
          -- An eta binder names a lambda that eta expansion made. A let
          -- is not such a lambda, so the binding gets the argument name.
          name <- freshLocal (binderName binder) {nameText = "argument"}
          let binder' = binder {binderName = name}
          betaReduce env (ExLam binder' (substExpr (Map.singleton (binderName binder) (ExVar name)) body)) (Right argument : rest)
      | otherwise -> do
          body' <- betaReduce (focusMore [binderName binder] (bindingEnv env binder argument)) body rest
          mkLet env (Bind binder argument) body'
    -- The arguments are simplified already, so only the head is
    -- simplified. A walk of the whole application simplified the arguments
    -- again. The body of a method such as @>>@ takes only the dictionary,
    -- and its other arguments are a statement and the rest of a @do@
    -- block. The walk then simplified the rest of the block again at each
    -- statement. Only a let, a case or a recursive group in the head takes
    -- this path. Any other head goes through 'simplifyExpr', which knows
    -- the special variables and the casts in the head. The environment is
    -- that of 'simplifyExpr' for an application.
    _
      | not (null args),
        bindingHead expr -> do
          let appEnv = env {spEscapes = True}
          expr' <- simplifyExpr (noOneShot appEnv) expr
          rebuildApp appEnv expr' args
      -- The body of an alias is a call of another function. The method
      -- @>>=@ of @IO@ is such an alias of @bindIO@. Its arguments are
      -- simplified already too, and only the arguments that the body of
      -- the alias gives are simplified.
      | not (null args),
        (ExVar name, headArgs) <- collectSpine expr,
        plainFunction name -> do
          let appEnv = env {spEscapes = True}
          headArgs' <- simplifyArgs (noOneShot appEnv) headArgs
          rebuildApp appEnv (ExVar name) (headArgs' <> args)
      | null args -> simplifyExpr env expr
      | otherwise -> simplifyExpr (unfocused env) (rebuildSpine expr args)
  where
    bindingHead current =
      case current of
        ExLet {} -> True
        ExCase {} -> True
        ExRec {} -> True
        _ -> False
    -- A top-level function that 'simplifyApp' handles in no special way.
    plainFunction name =
      case nameOrigin name of
        OriginLocal {} -> False
        _ -> not (isConstructorName name) && Map.notMember name (spDiverging (spFixed env))

-- | Whether 'constantCallPattern' may specialise a value with a pragma.
-- A value that a pragma asks to keep, or to copy only in some phases,
-- keeps its calls, so that a rule or a later phase still sees them.
callPatternSpec :: InlineSpec -> Bool
callPatternSpec spec =
  case spec of
    InlineDefault -> True
    InlineWhenUseful AlwaysActive -> True
    _ -> False

-- | The largest top-level body that 'constantCallPattern' specialises.
callPatternBodyLimit :: Int
callPatternBodyLimit = 4000

-- | Specialise a saturated call of a top-level value at its constant
-- arguments: type arguments without type variables, and constructors
-- without fields, also under casts without variables. The body of the value is simplified once with these
-- arguments in place of its parameters, and the result is taken only
-- when it is not larger than the call. The result is a lambda of the other
-- parameters, and the call gives them their arguments.
--
-- A recursive value is never inlined, but such a call can make it small.
-- The hints of megaparsec merge with
-- @union hs Tip@, and the body of @union@ then reduces to
-- @case hs of {Bin .. -> hs; Tip -> Tip}@, which is @hs@. The lazy argument
-- that held the call is then a variable, and no thunk is built.
--
-- Each value and pattern is simplified once in a walk, and the walk inside
-- the specialisation does not specialise again.
constantCallPattern :: Simpl -> Expr -> [Arg] -> SimplM (Maybe Expr)
constantCallPattern env headExpr' args' =
  case headExpr' of
    ExVar name
      | Just body <- Map.lookup name (spBodies (spFixed env)),
        Just constants <- traverse constantArgument args',
        any isConstantValue constants,
        typeLambdaCount body == length (lefts args'),
        functionArity body == length (rights args') -> do
          let key = (name, constants)
          cached <- gets (Map.lookup key . ssCallPatterns)
          residual <- case cached of
            Just known -> pure known
            Nothing -> do
              known <- specialise body constants
              modify' (\st -> st {ssCallPatterns = Map.insert key known (ssCallPatterns st)})
              pure known
          case residual of
            Nothing -> pure Nothing
            Just lambdas -> do
              copy <- freshenExpr lambdas
              Just <$> betaReduce env {spFocus = Just Set.empty} copy [Right argument | (Right Nothing, Right argument) <- zip constants args']
    _ -> pure Nothing
  where
    constantArgument arg =
      case arg of
        Left ty
          | null (typeVariableNames ty) -> Just (Left ty)
          | otherwise -> Nothing
        Right argument
          | (ExVar con, spine) <- collectSpine (fst (peelCasts argument)),
            isConstructorName con,
            null (rights spine),
            Set.null (exprTypeVariables argument),
            all (null . coercionVariables) (snd (peelCasts argument)) ->
              Just (Right (Just (retypeConstant argument)))
          | otherwise -> Just (Right Nothing)
    -- A constructor without fields under a cast to its own type
    -- constructor is the same constructor at the type arguments of the
    -- cast, as a newtype round trip at an equal type argument gives. The
    -- case of a known constructor then sees it.
    retypeConstant argument =
      case argument of
        ExCast inner coercion
          | (ExVar con, spine) <- collectSpine inner,
            Just (from, to) <- coercionEndpoints (spEnv env) coercion,
            (TyCon fromHead, _) <- typeSpine (reduceType (spEnv env) from),
            (TyCon toHead, toArguments) <- typeSpine (reduceType (spEnv env) to),
            fromHead == toHead,
            length toArguments == length (lefts spine),
            all (null . typeVariableNames) toArguments ->
              List.foldl' ExTyApp (ExVar con) toArguments
        _ -> argument
    isConstantValue = either (const False) isJust
    typeLambdaCount body =
      case body of
        ExTyLam _ inner -> 1 + typeLambdaCount inner
        _ -> 0 :: Int
    callSize = 1 + 2 * length (rights args')
    -- The body with the constants in place of their parameters, simplified
    -- as a top-level body, under the lambdas of the other parameters.
    specialise body constants = do
      copy <- freshenExpr body
      let instantiated = instantiateConstants copy constants
          inner =
            env
              { spInline = Map.empty,
                spOfferSites = False,
                spLocals = emptyScoped,
                spLocalArities = Map.empty,
                spLocalPartials = Map.empty,
                spLocalDictionaries = Map.empty,
                spExcluded = MonoidMap.empty,
                spCse = Map.empty,
                spEvaluated = Set.empty,
                spDone = Map.empty,
                spCredit = 0,
                spInside = False,
                spCredits = Map.empty,
                spCaseContext = Nothing,
                spWeight = 1,
                spTailCost = 0,
                spInScrutinee = False,
                spLocalCandidates = emptyScoped,
                spFacts = emptyFacts,
                spEscapes = True,
                spFixed = (spFixed env) {spBodies = Map.empty}
              }
      before <- get
      simplified <- simplifyExpr (unfocused inner) instantiated
      if exprSize (spEnv env) (dropLambdas simplified) <= callSize
        then pure (Just simplified)
        else do
          -- Keep the unique supply, and drop the rest of the walk.
          supply <- gets ssSupply
          put before {ssSupply = supply}
          pure Nothing
    instantiateConstants expr constants =
      case (expr, constants) of
        (ExTyLam binder inner, Left ty : rest) -> instantiateConstants (substTypeExpr (Map.singleton (binderName binder) ty) inner) rest
        (ExLam binder inner, Right (Just argument) : rest) -> instantiateConstants (substExpr (Map.singleton (binderName binder) argument) inner) rest
        (ExLam binder inner, Right Nothing : rest) -> ExLam binder (instantiateConstants inner rest)
        _ -> expr
    dropLambdas expr =
      case expr of
        ExLam _ inner -> dropLambdas inner
        _ -> expr

-- | Whether a name has the text.
nameTextIs :: Name -> Text -> Bool
nameTextIs name text = nameText name == text

-- | Build a cast on a simplified body.
--
-- A reflexive coercion casts nothing. A cast of a cast by the symmetric
-- coercion is the body: the two coercions compose to a reflexive one. A
-- cast of a let is a cast of its body, which brings the two casts of a
-- newtype wrapper together once the binding of the wrapper stands between
-- them.
--
-- A cast of a cast is one cast by the composed coercion. The composition
-- removes each coercion that stands next to its symmetry, and each
-- reflexive coercion. When nothing is left, the two casts are the body.
mkCast :: TypeEnv -> Expr -> Coercion -> SimplM Expr
mkCast env body coercion
  | isReflexiveCoercion coercion = pure body
  | otherwise =
      case body of
        ExCast inner innerCoercion -> pure (castByChain inner (reduceCasts env (castChain innerCoercion <> castChain coercion)))
        ExLet bind inner -> ExLet bind <$> mkCast env inner coercion
        -- A strict let is a case with one alternative. The cast goes to
        -- its body as it goes to the body of a lazy let.
        ExCase scrutinee binder (alternative NE.:| []) -> do
          rhs <- mkCast env (altRhs alternative) coercion
          pure (ExCase scrutinee binder (alternative {altRhs = rhs} NE.:| []))
        _ -> pure (castByChain body (reduceCasts env [coercion]))

-- | Cast an expression by the composition of a chain of coercions, the
-- first coercion first.
castByChain :: Expr -> [Coercion] -> Expr
castByChain body chain =
  case chain of
    [] -> body
    _ -> ExCast body (foldr1 CoTrans chain)

-- | The coercions that a coercion composes, the first coercion first. The
-- symmetry of a composition is the composition of the symmetries in the
-- opposite order.
castChain :: Coercion -> [Coercion]
castChain coercion =
  case coercion of
    CoTrans left right -> castChain left <> castChain right
    CoSym (CoTrans left right) -> castChain (CoSym right) <> castChain (CoSym left)
    CoSym (CoSym inner) -> castChain inner
    _ -> [coercion]

-- | Whether a coercion relates a type to the same type, from its form
-- alone: reflexivity, and each form whose parts are all reflexive.
isReflexiveCoercion :: Coercion -> Bool
isReflexiveCoercion coercion =
  case coercion of
    CoRefl _ -> True
    CoSym inner -> isReflexiveCoercion inner
    CoTrans left right -> isReflexiveCoercion left && isReflexiveCoercion right
    CoApp function argument -> isReflexiveCoercion function && isReflexiveCoercion argument
    CoFun argument result -> isReflexiveCoercion argument && isReflexiveCoercion result
    CoForAll _ body -> isReflexiveCoercion body
    CoNth _ inner -> isReflexiveCoercion inner
    CoLeft inner -> isReflexiveCoercion inner
    CoRight inner -> isReflexiveCoercion inner
    CoKind inner -> isReflexiveCoercion inner
    CoTyConApp _ arguments -> all isReflexiveCoercion arguments
    CoVar _ -> False
    CoAxiom _ _ -> False

-- | Whether a cast by one coercion undoes a cast by the other.
cancelsCoercion :: TypeEnv -> Coercion -> Coercion -> Bool
cancelsCoercion env left right = null (reduceCasts env (castChain left <> castChain right))

-- | Whether the name occurs nowhere in the expression: 'occurrences'
-- counts none. The walk stops at the first occurrence.
unused :: Name -> Expr -> Bool
unused name = not . occurs
  where
    occurs expr =
      case expr of
        ExVar var -> var == name
        ExLit {} -> False
        ExApp function argument -> occurs function || occurs argument
        ExTyApp function _ -> occurs function
        ExLam _ body -> occurs body
        ExTyLam _ body -> occurs body
        ExLet bind body -> occurs (bindRhs bind) || occurs body
        ExRec binds body -> any (occurs . bindRhs) binds || occurs body
        ExCase scrutinee _ alternatives -> occurs scrutinee || any (occurs . altRhs) alternatives
        ExAbsurd scrutinee _ -> occurs scrutinee
        ExCast body coercion -> occurs body || coercionMentions name coercion
        ExPack _ _ payload -> occurs payload
        ExUnpack _ _ package body -> occurs package || occurs body
        ExCoercion coercion -> coercionMentions name coercion
        ExForeignCall _ _ arguments -> any occurs arguments

-- | Whether the binder occurs in a coercion of the expression.
--
-- A coercion variable has an equality type. Nearly all binders have
-- another type, and the function then does not walk the expression.
usedInCoercion :: TypeEnv -> Binder -> Expr -> Bool
usedInCoercion env binder scope = canBeEquality env (binderType binder) && go scope
  where
    name = binderName binder
    go expr =
      case expr of
        ExVar {} -> False
        ExLit {} -> False
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) || go body
        ExRec binds body -> any (go . bindRhs) binds || go body
        ExCase scrutinee _ alternatives -> go scrutinee || any (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body coercion -> go body || coercionMentions name coercion
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package || go body
        ExCoercion coercion -> coercionMentions name coercion
        ExForeignCall _ _ arguments -> any go arguments

-- | Whether a substitution can put the expression in a coercion: a
-- variable or a coercion.
coercionValue :: Expr -> Bool
coercionValue expr =
  case expr of
    ExVar {} -> True
    ExCoercion {} -> True
    _ -> False

-- | How many more value arguments a value takes before it does work.
--
-- A lambda takes the arguments it binds. A partial application of a known
-- function takes the arguments it still lacks, and its arguments must be
-- trivial, because moving the application under a lambda would otherwise
-- build its thunks once for each call.
--
-- A cast looks through to a partial application but not to a lambda. A
-- saturated call of a known function allocates nothing whatever casts
-- stand between the two, while a lambda that a cast keeps from its
-- arguments still needs its closure.
valueArity :: (Name -> Maybe Int) -> Expr -> Int
valueArity arities expr =
  case expr of
    ExLam _ body -> 1 + valueArity arities body
    ExTyLam _ body -> valueArity arities body
    _ ->
      case castedSpine expr of
        (ExVar name, args)
          | not (isConstructorName name),
            Just arity <- arities name,
            given <- length [() | Right _ <- args],
            given < arity,
            all (either (const True) isAtomArgument) args ->
              arity - given
        _ -> 0

-- | How many more value arguments the right-hand side of a binding takes
-- before it does work, for the move of the binding to its one call.
--
-- This is 'valueArity', but it also looks through a cast to a lambda.
-- The move is permitted only when the call casts the name back, see
-- 'castedBackUses'. Then 'mkCast' cancels the two casts at the call, and
-- the lambda lands on its arguments.
movableArity :: (Name -> Maybe Int) -> Expr -> (Int, Maybe Coercion)
movableArity arities expr =
  case expr of
    ExCast inner coercion
      | arity <- valueArity arities inner,
        arity > 0 ->
          (arity, Just coercion)
    _ -> (valueArity arities expr, Nothing)

-- | How many occurrences of the name stand directly under a cast that
-- undoes a cast by the coercion.
castedBackUses :: TypeEnv -> Name -> Coercion -> Expr -> Int
castedBackUses env name coercion = go
  where
    go expr =
      case expr of
        ExCast (ExVar var) outer
          | var == name,
            cancelsCoercion env coercion outer ->
              1
        ExVar {} -> 0
        ExLit {} -> 0
        ExCoercion {} -> 0
        ExApp function argument -> go function + go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) + go body
        ExRec binds body -> sum (map (go . bindRhs) binds) + go body
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee + sum (map (go . altRhs) alternatives)
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package + go body
        ExForeignCall _ _ arguments -> sum (map go arguments)

-- | The lifted lets around a right-hand side whose innermost body is a
-- value that 'movableArity' accepts.
--
-- @let x = let c = e in \y -> b@ becomes @let c = e in let x = \y -> b@.
-- The binding of @c@ is lazy, so it allocates a thunk in both forms, and
-- @x@ becomes a function instead of a thunk that returns one. A strict
-- binding does work when it is evaluated, so it does not float out.
floatValueLets :: Simpl -> Expr -> Maybe ([Bind], Expr)
floatValueLets env expr =
  case peelLiftedLets expr of
    (binds@(_ : _), inner)
      | fst (movableArity (`Map.lookup` spArity (spFixed env)) inner) > 0 -> Just (binds, inner)
    _ -> Nothing
  where
    peelLiftedLets e =
      case e of
        ExLet bind body
          | isLiftedBinder (spEnv env) (bindBinder bind) ->
              let (binds, inner) = peelLiftedLets body in (bind : binds, inner)
        _ -> ([], e)

-- | Whether the name occurs in the expression, and each occurrence is
-- the head of a call with at least one value argument.
--
-- One walk answers the question, and it stops at the first occurrence
-- that is not such a call. An occurrence in a coercion is not a call.
onlyCalled :: Name -> Expr -> Bool
onlyCalled = onlyCalledWith 1

-- | 'onlyCalled', where each call has at least the given number of value
-- arguments. The number is not zero.
onlyCalledWith :: Int -> Name -> Expr -> Bool
onlyCalledWith arity name expr = go NoCall expr == SomeCalls
  where
    go :: CallUses -> Expr -> CallUses
    go uses current = spine uses 0 current
    spine :: CallUses -> Int -> Expr -> CallUses
    spine uses !values current
      | uses == OtherUse = OtherUse
      | otherwise =
          case current of
            ExApp function argument -> spine (go uses argument) (values + 1) function
            ExTyApp function _ -> spine uses values function
            ExCast body coercion -> spine (inCoercion uses coercion) values body
            -- A package is not a function. A name under it is not the
            -- head of a call.
            ExPack _ _ payload -> go uses payload
            ExUnpack _ _ package body -> go (go uses package) body
            ExVar var
              | var /= name -> uses
              | values >= arity -> SomeCalls
              | otherwise -> OtherUse
            ExCoercion coercion -> inCoercion uses coercion
            ExLit {} -> uses
            ExLam _ body -> go uses body
            ExTyLam _ body -> go uses body
            ExLet bind body -> go (go uses (bindRhs bind)) body
            ExRec binds body -> go (List.foldl' (\found bind -> go found (bindRhs bind)) uses binds) body
            ExCase scrutinee _ alternatives -> List.foldl' (\found alternative -> go found (altRhs alternative)) (go uses scrutinee) (NE.toList alternatives)
            ExForeignCall _ _ arguments -> List.foldl' go uses arguments
            ExAbsurd scrutinee _ -> go uses scrutinee
    inCoercion uses coercion
      | coercionMentions name coercion = OtherUse
      | otherwise = uses

-- | The uses of a name that 'onlyCalled' has found so far.
data CallUses
  = -- | No use.
    NoCall
  | -- | Only calls with enough value arguments.
    SomeCalls
  | -- | A use that is not such a call.
    OtherUse
  deriving (Eq)

-- | How many occurrences of the name stand in the head of an application
-- that gives it at least the given number of value arguments.
saturatedCalls :: Name -> Int -> Expr -> Int
saturatedCalls name arity = go 0
  where
    -- The walk adds to one count, and walks an application spine through
    -- its casts without a list of its arguments. It counts the value
    -- arguments of the spine on the way to the head.
    go :: Int -> Expr -> Int
    go !count expr = spine count 0 expr
    spine :: Int -> Int -> Expr -> Int
    spine !count !values expr =
      case expr of
        ExApp function argument -> spine (go count argument) (values + 1) function
        ExTyApp function _ -> spine count values function
        ExCast body _ -> spine count values body
        -- A package is not a function. A name under it is not the head
        -- of a call.
        ExPack _ _ payload -> go count payload
        ExUnpack _ _ package body -> go (go count package) body
        ExVar var
          | var == name && values >= arity -> count + 1
          | otherwise -> count
        ExLit {} -> count
        ExCoercion {} -> count
        ExLam _ body -> go count body
        ExTyLam _ body -> go count body
        ExLet bind body -> go (go count (bindRhs bind)) body
        ExRec binds body -> go (List.foldl' (\current bind -> go current (bindRhs bind)) count binds) body
        ExCase scrutinee _ (NE.toList -> alternatives) -> List.foldl' (\current alternative -> go current (altRhs alternative)) (go count scrutinee) alternatives
        ExForeignCall _ _ arguments -> List.foldl' go count arguments
        ExAbsurd scrutinee _ -> go count scrutinee

-- | Fold calls exposed by substitution without another function inliner
-- walk. Keep the strict operands of lazy constructor arguments bound.
foldSubstitutedPrimitives :: Simpl -> Expr -> SimplM Expr
foldSubstitutedPrimitives env expression = case expression of
  ExApp {} -> application
  ExTyApp {} -> application
  ExLam binder body -> ExLam binder <$> inner [binder] body
  ExTyLam binder body -> ExTyLam binder <$> inner [binder] body
  ExLet binding body -> do
    rhs <- go (bindRhs binding)
    body' <- inner [bindBinder binding] body
    pure (ExLet binding {bindRhs = rhs} body')
  ExRec bindings body -> do
    let binders = map bindBinder bindings
    bindings' <- mapM (\binding -> (\rhs -> binding {bindRhs = rhs}) <$> inner binders (bindRhs binding)) bindings
    ExRec bindings' <$> inner binders body
  ExCase scrutinee binder alternatives -> do
    scrutinee' <- go scrutinee
    alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> inner (foldr (:) [] binder <> altTypeBinders alternative <> altBinders alternative) (altRhs alternative)) alternatives
    pure (ExCase scrutinee' binder alternatives')
  ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go scrutinee
  ExCast body proof -> (`ExCast` proof) <$> go body
  ExPack package witness payload -> ExPack package witness <$> go payload
  ExUnpack typeBinder binder package body -> do
    package' <- go package
    ExUnpack typeBinder binder package' <$> inner [typeBinder, binder] body
  ExForeignCall call types arguments -> do
    arguments' <- mapM go arguments
    pure (fromMaybe (ExForeignCall call types arguments') (foldForeignCall (spEnv env) call types arguments'))
  _ -> pure expression
  where
    go = foldSubstitutedPrimitives env
    inner binders = foldSubstitutedPrimitives env {spEnv = foldl extendBinder (spEnv env) binders}
    application = do
      let (headExpr, arguments) = collectSpine expression
      headExpr' <- go headExpr
      arguments' <- mapM (either (pure . Left) (fmap Right . go)) arguments
      bindApplication env headExpr' arguments'

-- | Build a let from a simplified right-hand side and a simplified body.
-- A lifted binding with no use is removed. An unused strict binding is
-- removed when its right-hand side is a cheap value.
-- A lifted binding with one use outside a lambda moves to that use.
-- An unlifted binding with one use moves when substitution reduces code size.
-- A lifted function can also move to a single call with a value argument.
-- A body that returns only its binder reduces to the right-hand side.
mkLet :: Simpl -> Bind -> Expr -> SimplM Expr
mkLet env bind body
  -- The body never runs after a strict right-hand side that diverges.
  | not lifted,
    diverges (spEnv env) (spDiverging (spFixed env)) rhs,
    Just bodyType <- exprType (extendBinder (spEnv env) binder) body =
      pure (bottomAt (spEnv env) (spDiverging (spFixed env)) rhs bodyType)
  -- A coercion can hold only a variable or a coercion. A use of the name in
  -- a coercion cannot take another right-hand side, so the binding stays.
  -- A merge of alternatives binds a coercion to a case on the scrutinee.
  | not (coercionValue rhs),
    usedInCoercion (spEnv env) binder body =
      pure (ExLet bind body)
  | isTrivial rhs = simplifyExpr (focusOnTrivial binder rhs body env {spFocus = Just Set.empty}) (substExpr (Map.singleton name rhs) body)
  -- A let whose body is its own binder is its right-hand side. This is
  -- also correct for a strict binding, because the right-hand side is
  -- evaluated at the same point in both forms.
  | ExVar var <- body, var == name = pure rhs
  -- A local function that ignores its parameter, and whose every use is
  -- a call, takes a literal in place of the argument. The join point of
  -- a pattern match failure takes the scrutinee, which is often a
  -- variable that the failure code no longer uses. Such an argument
  -- counts as a use of the variable, and it keeps a value with one call
  -- from its call. The parameter keeps its place, so the function stays
  -- a function and does not become a thunk.
  | lifted,
    ExLam parameter inner <- rhs,
    isLiftedBinder (spEnv env) parameter,
    TyFun _ resultRep _ resultType <- binderType binder,
    unused (binderName parameter) inner,
    -- The program must know the literal type and its representation.
    Just _ <- lookupHeaderType (spEnv env) intTypeName,
    Just _ <- lookupHeaderType (spEnv env) intRepName,
    Just body' <- literalArguments name dummy body =
      mkLet
        env
        (Bind binder {binderType = TyFun intRep resultRep intType resultType} (ExLam parameter {binderType = intType} inner))
        body'
  -- A safe primitive call cannot fail and has no effect, so an unused
  -- one goes away too.
  | Occurrences 0 _ <- uses, lifted || isCheapValue (spArity (spFixed env)) rhs || isJust (safePrimitiveCall (spEnv env) rhs) = pure body
  -- The right-hand side is simplified already, so it moves as it is: the
  -- walk simplifies only the body around the use. A chain of calls whose
  -- sites the policy rejects, @f (g (f (g x)))@, otherwise has each
  -- argument simplified again in the copy of each call around it, and
  -- every inner site is decided again at every level. A use that the
  -- walk does not reach keeps the binding.
  --
  -- The walk can copy the one occurrence: beta reduction puts a trivial
  -- argument at every use of its parameter, and a pushed case puts its
  -- arguments in every alternative. Each copy of the occurrence would
  -- take a copy of the right-hand side. The copies are counted, and a
  -- walk that made more than one is done again with the binding kept.
  --
  -- Only the copies of this walk count. The body was simplified before,
  -- and a binding that it keeps is moved again in each walk around it,
  -- so the total from earlier walks is no measure of this one. A count
  -- from them made every such move look like two copies, and each kept
  -- binding then doubled the walks of the bindings inside it: a @do@
  -- block of twenty statements took 2^20 walks.
  -- A strict binding whose one use is the scrutinee of the case that
  -- follows it is that case on the right-hand side. Apply the literal
  -- comparison rewrite before the general unlifted substitution.
  | not lifted,
    Occurrences 1 False <- uses,
    ExCase (ExVar scrutinee) caseBinder alternatives <- body,
    scrutinee == name,
    Just rewritten <- literalEqualityCase (spEnv env) rhs caseBinder alternatives =
      pure rewritten
  -- Substitute an unlifted value without another function inliner walk.
  -- Fold primitive calls exposed at its use and retain constructor form.
  --
  -- A value whose one use is a field of a let-bound constructor stays
  -- where it is. With a variable field, the lazy let binds a value. With
  -- the work in the field, the lazy let binds a thunk, and the code that
  -- follows gives that thunk to a strict field without an evaluation.
  --
  -- A value that is not a safe primitive call, such as a read of memory,
  -- stays where it is when its use is in a lazy position. In a lazy
  -- position, the value becomes a thunk. A lazy constructor argument
  -- that holds the value is then a thunk too, and not a constructor.
  --
  -- Such a value also stays where it is when its move changes the order
  -- of a read and an effect. See 'movesInOrder'.
  | not lifted,
    Occurrences 1 _ <- uses,
    not (letConstructorField name body),
    isJust (safePrimitiveCall (spEnv env) rhs)
      || not (lazyOccurrence (spEnv env) name body) && movesInOrder (arityInScope env) (spEnv env) name rhs body = do
      before <- get
      copy <- freshenExpr rhs
      result <- foldSubstitutedPrimitives env (substExpr (Map.singleton name copy) body)
      if exprSize (spEnv env) result < exprSize (spEnv env) (ExLet bind body)
        then pure result
        else modify' (const before) >> pure (ExLet bind body)
  -- A thunk whose one use is a field of a let-bound constructor stays
  -- where it is. The thunk is allocated in both forms. A variable field
  -- lets a case of the constructor read the field, and 'bindLazyFields'
  -- would only bind the field again in the next round.
  --
  -- The body is simplified already, and nothing moves into it, so no
  -- walk follows. A constructor with n such fields has n lets in a row.
  -- A walk for each let made 2^n walks of the innermost body.
  | lifted,
    Occurrences 1 False <- uses,
    letConstructorField name body =
      pure (ExLet bind body)
  | lifted,
    Occurrences 1 False <- uses = do
      before <- get
      let earlier = MonoidMap.get name (ssCopied before)
      startDone name
      body' <- moveToUse env {spDone = Map.insert name rhs (spDone env), spFocus = Just (Set.singleton name)} body
      copies <- gets (subtract earlier . MonoidMap.get name . ssCopied)
      if copies <= 1
        then keepDone bind body'
        else do
          modify' (const before)
          body'' <- simplifyExpr (unfocused env) body
          pure (ExLet bind body'')
  -- A value whose one use is a call also moves to its use, even from
  -- under a lambda. A lambda that lands on its arguments and a partial
  -- application that its use completes both allocate nothing where they
  -- land, and the call runs the body exactly where it ran it before. A
  -- call that gives fewer arguments than the arity is a partial
  -- application at the use. That application allocates a closure for
  -- each run of the lambda around it, and the reduced value allocates
  -- one closure in its place. The one use is the call, because the whole
  -- body holds one occurrence and the call accounts for it.
  --
  -- A lambda under a cast moves only when the call casts it back, so
  -- that the two casts cancel and the lambda lands on its arguments.
  --
  -- The right-hand side is simplified already, so the call takes it as
  -- it is, through 'spDone'. Only the body is simplified again. The
  -- continuation of a bind in a @do@ block is such a value, and it holds
  -- the rest of the block. A walk of a substituted copy simplified the
  -- rest of the block again at each bind. A use that the walk does not
  -- reach keeps the binding.
  | lifted,
    Occurrences 1 True <- uses,
    (arity, cast) <- movableArity (arityInScope env) rhs,
    arity > 0,
    saturatedCalls name 1 body == 1,
    maybe True (\coercion -> castedBackUses (spEnv env) name coercion body == 1) cast = do
      startDone name
      body' <- simplifyExpr env {spDone = Map.insert name rhs (spDone env), spFocus = Just (Set.singleton name)} body
      keepDone bind body'
  -- A shared case can reduce at each use under a case on the same variable.
  -- Keep the original binding if the copies exceed the growth allowance.
  | lifted,
    not (spSpeculative env),
    ExCase scrutinee _ _ <- rhs,
    ExVar {} <- scrutinee,
    ExCase outer _ _ <- body,
    scrutinee == outer,
    separateUses body = do
      before <- get
      copy <- freshenExpr rhs
      result <- simplifyExpr env {spSpeculative = True, spFocus = Nothing} (substExpr (Map.singleton name copy) body)
      accepted <- acceptGrowth env (exprSize (spEnv env) result - exprSize (spEnv env) (ExLet bind body))
      if accepted
        then pure result
        else do
          restoreSite before
          sinkGroup [bind] (flip (foldr ExLet)) body
  -- Lifted lets around a value float out of the right-hand side. The
  -- binding is then a value, which gets a new chance to move to its use.
  --
  -- The floated binders were beside the body, and a tidied program keeps
  -- only the binders that nest apart: a binder of the body can have the
  -- name of a floated one. Once the floated lets scope over the body, and
  -- once the value moves under such a binder, that name is captured. The
  -- floated lets are copied with fresh binders first, so that the body
  -- captures nothing.
  | lifted,
    Just (floated, value) <- floatValueLets env rhs = do
      (floated', value') <- freshenLets floated value
      inner <- mkLet env (Bind binder value') body
      pure (foldr ExLet inner floated')
  -- A lazy cheap case runs before the body, and so do the cheap cases
  -- in the fields of a lazy constructor application. See
  -- 'bindCheapCases'.
  | lifted,
    hasCheapCase env rhs = do
      (wrappers, rhs') <- bindCheapCases env rhs
      pure (foldr ($) (ExLet (Bind binder rhs') body) wrappers)
  -- A lazy constructor application runs its safe primitive calls first,
  -- so that lowering stores the value instead of a thunk.
  | lifted,
    hasLazyPrimitive (spEnv env) rhs = do
      (binds, rhs') <- bindLazyPrimitives env rhs
      pure (foldr ExLet (ExLet (Bind binder rhs') body) binds)
  -- A constructor of trivial arguments only allocates, so it moves to its
  -- uses: past the lets after it, and into the alternatives of a case
  -- that use it, when an alternative does not use it. Each path still
  -- allocates it at most once, and a path that does not use it allocates
  -- nothing. A worker builds its unboxed parameters again this way, and
  -- often only one branch needs the box. It also moves into the join
  -- points that use it, so that a join point does not take the box as an
  -- argument that each call allocates. A path that uses it and then calls
  -- such a join point allocates it two times.
  | lifted,
    isConstructorOfTrivials rhs =
      pure (fst (sinkGroupWith EveryAlternativeAndJoin (exprValueNames rhs) [bind] (ExLet bind) body))
  -- A small case that a second evaluation costs less than a thunk moves
  -- into each use, also into the join points that use it. See
  -- 'repeatableValue'. The guards of @scanLineDepthOnly@ in @aihc-cpp@
  -- read the next byte in a lazy let, and the guards after the first
  -- become join points. Each byte allocated a thunk for the read.
  | lifted,
    not (spSpeculative env),
    ExCase {} <- rhs,
    repeatableValue env rhs,
    snd (sinkGroupWith EveryUseAndJoin (exprFreeNames rhs) [bind] (ExLet bind) body) = do
      before <- get
      copy <- freshenExpr rhs
      let copiedBind = bind {bindRhs = copy}
          moved = fst (sinkGroupWith EveryUseAndJoin (exprValueNames copy) [copiedBind] (ExLet copiedBind) body)
      result <- simplifyExpr env {spSpeculative = True, spFocus = Nothing} moved
      if exprSize (spEnv env) result - exprSize (spEnv env) (ExLet bind body) <= repeatableGrowth
        then pure result
        else do
          restoreSite before
          sinkGroup [bind] (flip (foldr ExLet)) body
  -- A shared case can move into separate branches that need its result.
  -- Each path evaluates it at most once. Simplification can then remove
  -- the thunk and its result box. The growth budget limits code copies.
  | lifted,
    not (spSpeculative env),
    ExCase {} <- rhs,
    snd (sinkGroupWith EveryAlternative (exprFreeNames rhs) [bind] (ExLet bind) body) = do
      before <- get
      copy <- freshenExpr rhs
      let copiedBind = bind {bindRhs = copy}
          moved = fst (sinkGroupWith EveryAlternative (exprValueNames copy) [copiedBind] (ExLet copiedBind) body)
      result <- simplifyExpr env {spSpeculative = True, spFocus = Nothing} moved
      accepted <- acceptGrowth env (exprSize (spEnv env) result - exprSize (spEnv env) (ExLet bind body))
      if accepted
        then pure result
        else do
          restoreSite before
          sinkGroup [bind] (flip (foldr ExLet)) body
  -- A call of trivial arguments moves into each alternative that uses
  -- it, as a constructor does, and also when every alternative uses it.
  -- Each path still evaluates it at most once, and its copies are small.
  -- An alternative that uses it as its result then calls it directly,
  -- without a thunk. The recursive call of a loop that filters a list or
  -- searches it is such a call: it is the result where the loop skips an
  -- element, and only the lazy tail of a cons where it keeps one.
  | lifted,
    isCallOfTrivials rhs =
      pure (fst (sinkGroupWith EveryUse (exprValueNames rhs) [bind] (ExLet bind) body))
  -- Any other lifted binding moves into the one alternative that uses
  -- it. A path that does not use it then allocates nothing for it.
  | lifted = sinkGroup [bind] (flip (foldr ExLet)) body
  | otherwise = letOfCase env bind body
  where
    rhs = bindRhs bind
    binder = bindBinder bind
    name = binderName binder
    lifted = isLiftedBinder (spEnv env) binder
    separateUses expr
      | unused name expr = True
      | Occurrences 1 False <- occurrences name expr = True
      | ExCase scrutinee _ (NE.toList -> alternatives) <- expr =
          unused name scrutinee && all (separateUses . altRhs) alternatives
      | otherwise = False
    uses = occurrencesUnder True (spCredit env) (spInside env) name body
    -- The walk that moves the right-hand side to its one use. A lazy let
    -- in front of the use that does not use the binder is simplified
    -- already. Thus only the expression after such lets is simplified
    -- again. That can change the uses of the binder of a passed let: a
    -- call of it can take a copy, and a rule can remove a use. Such a
    -- let, and each passed let around it, is built again from the new
    -- body. A passed let whose binder has the same number of uses as
    -- before stays as it is.
    --
    -- A walk that simplified each passed let again built it again, with
    -- the walks of its body that this function does. A chain of n lets
    -- with one use each, above m lets that stay, built m lets n times.
    -- The instance of @Read@ that is derived for a type of 700
    -- constructors has such a chain, and its module took 10 minutes.
    moveToUse scope0 expr0 = do
      let (passed, scope, rest) = passLets scope0 [] expr0
      rest' <- simplifyExpr scope rest
      let passedNames = Set.fromList [binderName (bindBinder inner) | (_, inner) <- passed]
          before = useCounts passedNames rest
          after = useCounts passedNames rest'
          sameUses inner = MonoidMap.get (binderName (bindBinder inner)) before == MonoidMap.get (binderName (bindBinder inner)) after
          -- The passed lets from the last one to the first one.
          rebuild (inner', changed) (letScope, inner)
            | not changed && sameUses inner = pure (ExLet inner inner', False)
            | otherwise = (,True) <$> mkLet letScope inner inner'
      if Set.null passedNames
        then pure rest'
        else fst <$> foldM rebuild (rest', False) passed
    -- The lets that the move passes, each with the environment around
    -- it, from the last one to the first one. Then the environment of the
    -- expression after them, and that expression.
    passLets scope passed expr =
      case expr of
        ExLet inner rest
          | passedName /= name,
            isLiftedBinder (spEnv scope) passedBinder,
            not (isStrictBinder (spEnv scope) passedBinder),
            not (exprMentionsAny (Set.singleton name) passedRhs) ->
              passLets (localCandidateEnv (bindingEnv scope passedBinder passedRhs) passedBinder passedRhs rest) ((scope, inner) : passed) rest
          where
            passedBinder = bindBinder inner
            passedName = binderName passedBinder
            passedRhs = bindRhs inner
        _ -> (passed, scope, expr)
    package = tePrimPackage (spEnv env)
    -- 'passTypeNames' has these two names.
    intTypeName = Name "Int#" SortTypeConstructor (OriginTop package "GHC.Prim")
    intRepName = wiredGhcTypes package "IntRep" SortDataConstructor
    intType = TyCon intTypeName
    intRep = TyCon intRepName
    dummy = ExLit (LitInt intRep 0) intType

-- | The number of uses of each of the given names in an expression. As
-- 'exprMentionsAny' does, the walk reads names only, and a binder hides
-- no name.
useCounts :: Set Name -> Expr -> MonoidMap Name (Sum Int)
useCounts names
  | Set.null names = const MonoidMap.empty
  | otherwise = go MonoidMap.empty
  where
    go !counts expr =
      case expr of
        ExVar name
          | Set.member name names -> MonoidMap.adjust (+ 1) name counts
          | otherwise -> counts
        ExLit {} -> counts
        ExCoercion {} -> counts
        ExApp function argument -> go (go counts function) argument
        ExTyApp function _ -> go counts function
        ExLam _ body -> go counts body
        ExTyLam _ body -> go counts body
        ExLet bind body -> go (go counts (bindRhs bind)) body
        ExRec binds body -> go (List.foldl' (\current bind -> go current (bindRhs bind)) counts binds) body
        ExCase scrutinee _ alternatives -> List.foldl' (\current alternative -> go current (altRhs alternative)) (go counts scrutinee) (NE.toList alternatives)
        ExAbsurd scrutinee _ -> go counts scrutinee
        ExCast body _ -> go counts body
        ExPack _ _ payload -> go counts payload
        ExUnpack _ _ package body -> go (go counts package) body
        ExForeignCall _ _ arguments -> List.foldl' go counts arguments

-- | Replace the first argument of each call of a local function with a
-- literal. The result is 'Nothing' when a use of the function is not
-- such a call, or when every call already gives the literal.
literalArguments :: Name -> Expr -> Expr -> Maybe Expr
literalArguments name literal body
  | calls > 0 && calls == total && changed > 0 = Just rewritten
  | otherwise = Nothing
  where
    Occurrences total _ = occurrences name body
    (rewritten, (calls, changed)) = go body
    go expr =
      case expr of
        ExApp (ExVar var) argument
          | var == name ->
              let counts = snd (go argument)
               in (ExApp (ExVar var) literal, add (1, if argument == literal then 0 else 1) (first0 counts))
        ExVar {} -> (expr, (0, 0))
        ExLit {} -> (expr, (0, 0))
        ExCoercion {} -> (expr, (0, 0))
        ExApp function argument -> pair ExApp (go function) (go argument)
        ExTyApp function ty -> single (`ExTyApp` ty) (go function)
        ExCast inner coercion -> single (`ExCast` coercion) (go inner)
        ExPack package witness payload -> single (ExPack package witness) (go payload)
        ExAbsurd inner ty -> single (`ExAbsurd` ty) (go inner)
        ExForeignCall call types arguments ->
          let results = map go arguments
           in (ExForeignCall call types (map fst results), List.foldl' add (0, 0) (map snd results))
        ExLam binder inner
          | binderName binder == name -> (expr, (0, 0))
          | otherwise -> single (ExLam binder) (go inner)
        ExTyLam binder inner -> single (ExTyLam binder) (go inner)
        ExLet bind inner
          | binderName (bindBinder bind) == name -> single (\rhs -> ExLet bind {bindRhs = rhs} inner) (go (bindRhs bind))
          | otherwise -> pair (\rhs inner' -> ExLet bind {bindRhs = rhs} inner') (go (bindRhs bind)) (go inner)
        ExUnpack typeBinder binder package inner
          | binderName binder == name -> single (\package' -> ExUnpack typeBinder binder package' inner) (go package)
          | otherwise -> pair (ExUnpack typeBinder binder) (go package) (go inner)
        ExRec binds inner
          | any ((== name) . binderName . bindBinder) binds -> (expr, (0, 0))
          | otherwise ->
              let results = map (go . bindRhs) binds
                  (inner', counts) = go inner
               in (ExRec (zipWith (\bind (rhs, _) -> bind {bindRhs = rhs}) binds results) inner', List.foldl' add counts (map snd results))
        ExCase scrutinee caseBinder alternatives ->
          let (scrutinee', counts) = go scrutinee
              results =
                fmap
                  ( \alternative ->
                      if any ((== name) . binderName) (foldr (:) [] caseBinder <> altBinders alternative)
                        then (alternative, (0, 0))
                        else let (rhs, c) = go (altRhs alternative) in (alternative {altRhs = rhs}, c)
                  )
                  alternatives
           in (ExCase scrutinee' caseBinder (fmap fst results), List.foldl' add counts (map snd (NE.toList results)))
    -- A call inside the argument of a call is not rewritten again, but
    -- its occurrence counts as a use that is not a call.
    first0 (_, c) = (0, c)
    add (a, b) (c, d) = (a + c, b + d) :: (Int, Int)
    single f (x, c) = (f x, c)
    pair f (x, c1) (y, c2) = (f x y, add c1 c2)

-- | A saturated constructor application whose arguments are trivial.
isConstructorOfTrivials :: Expr -> Bool
isConstructorOfTrivials expr =
  case constructorSpine expr of
    Just (_, args@(_ : _)) -> all (either (const True) isTrivial) args
    _ -> False

-- | A saturated or partial call of a variable that is not a constructor,
-- with trivial arguments and at least one value argument.
isCallOfTrivials :: Expr -> Bool
isCallOfTrivials expr =
  case collectSpine expr of
    (ExVar name, args) -> not (isConstructorName name) && any isRight args && all (either (const True) isTrivial) args
    _ -> False

-- | Which alternatives of a case a moved group may enter.
data SinkMode
  = -- | Each alternative that uses the group gets a copy, when a path
    -- through the case does not use it. Each path still allocates it
    -- at most once. A nontrivial copy must pass the growth budget.
    EveryAlternative
  | -- | The group enters a case only when exactly one alternative uses
    -- it. The move copies nothing, so it suits a function or a thunk of
    -- any size.
    OneAlternative
  | -- | Each alternative that uses the group gets a copy, also when every
    -- path uses it. This suits a small group that a use in an
    -- alternative can then remove.
    EveryUse
  | -- | As 'EveryAlternative', and the body of each join point that uses
    -- the group gets a copy too. A path that uses the group and then calls
    -- such a join point allocates two copies. Thus this suits only a
    -- constructor of trivial arguments, which only allocates.
    EveryAlternativeAndJoin
  | -- | Each alternative that uses the group gets a copy, and so does the
    -- body of each join point that uses it. A path that uses the group
    -- and then calls such a join point evaluates two copies. Thus this
    -- suits only a group that 'repeatableValue' accepts.
    EveryUseAndJoin
  deriving (Eq)

-- | Move a let or a recursive group into the one alternative of a case
-- that uses it, as 'sinkGroupWith' describes in the 'OneAlternative'
-- mode. The group stays where it was when it enters no case, since a
-- move past lets alone gains nothing.
--
-- The right-hand sides get fresh binders before the move. A loop body
-- often binds the same names as the code around it, and a tidied program
-- has no binder that hides another. The move would put such a binder
-- under its namesake, and the walks that follow, such as the common
-- subexpression map, then see the wrong value for the name. The capture
-- check with every name of the right-hand sides then passes, because
-- only their free names can be the same as a binder they move under.
--
-- A local loop is often used in one branch of its function only. The
-- copy loop of @snappy-hs@ defines two loops above its guards, and its
-- most frequent branch, a short copy, uses neither. Above the guards,
-- each call allocated a closure for each loop.
sinkGroup :: [Bind] -> ([Bind] -> Expr -> Expr) -> Expr -> SimplM Expr
sinkGroup binds wrap body
  | snd (sinkGroupWith OneAlternative (foldMap (exprFreeNames . bindRhs) binds) binds (wrap binds) body) = do
      fresh <- mapM (\bind -> (\rhs -> bind {bindRhs = rhs}) <$> freshenExpr (bindRhs bind)) binds
      pure (fst (sinkGroupWith OneAlternative (foldMap (exprValueNames . bindRhs) fresh) fresh (wrap fresh) body))
  | otherwise = pure (wrap binds body)

-- | Move a let or a recursive group to its uses, as 'mkLet' describes.
-- The group passes a let or a recursive group whose right-hand sides do
-- not use it, and enters the alternatives of a case that use it, as the
-- mode permits, when the scrutinee does not use it. It stops at anything
-- else, and where a binder would hide one of its own binders or one of
-- the given names of its right-hand sides. A body that does not use the
-- group drops it. The move never enters a lambda, so the group is
-- evaluated at most as often as before.
--
-- The result tells whether the group entered a case or went away.
sinkGroupWith :: SinkMode -> Set Name -> [Bind] -> (Expr -> Expr) -> Expr -> (Expr, Bool)
sinkGroupWith mode rhsNames binds wrap = moved . sink
  where
    names = Set.fromList (map (binderName . bindBinder) binds)
    uses = exprMentionsAny names
    safeBinder binder = Set.notMember (binderName binder) names && Set.notMember (binderName binder) rhsNames
    -- The moved expression, and whether the group entered a case or went
    -- away. An expression that does not use the group drops it.
    moved found
      | sinkUses found = sinkMoved found
      | otherwise = (sinkExpr found, True)
    -- What the move finds in an expression. Each field is read only when
    -- the move needs it, and the fields of a part come from the fields of
    -- its parts. Thus the walk reads each part of the expression one
    -- time.
    --
    -- A walk that tested each alternative of a case for a use, and then
    -- tested the parts of the alternative again, read an expression one
    -- time for each case around it. A group that moved through n nested
    -- cases read the code after them n times.
    sink expr =
      case expr of
        -- A let or a recursive group that the move passes does not use
        -- the group in its right-hand sides, so the body after it uses
        -- the group too.
        ExLet inner rest
          | not rhsUses -> pass (safeBinder (bindBinder inner)) (ExLet inner) expr after
          | mode `elem` [EveryUseAndJoin, EveryAlternativeAndJoin],
            safeBinder (bindBinder inner),
            Just parameters <- joinParameters inner rest,
            all safeBinder parameters ->
              Sink expr (rhsUses || sinkUses after) False (ExLet inner {bindRhs = intoJoin (bindRhs inner)} (fst (moved after)), True)
          | otherwise -> Sink expr (rhsUses || sinkUses after) False (wrap expr, False)
          where
            rhsUses = uses (bindRhs inner)
            after = sink rest
        ExRec inners rest
          | not rhsUses -> pass (all (safeBinder . bindBinder) inners) (ExRec inners) expr after
          | otherwise -> Sink expr (rhsUses || sinkUses after) False (wrap expr, False)
          where
            rhsUses = any (uses . bindRhs) inners
            after = sink rest
        ExCase scrutinee binder alternatives ->
          let scrutineeUses = uses scrutinee
              found = fmap (sink . altRhs) alternatives
              -- Whether the group can enter the case.
              movable =
                not scrutineeUses
                  && ( case mode of
                         EveryAlternative -> any avoids found
                         OneAlternative -> exactlyOne sinkUses (NE.toList found)
                         EveryUse -> True
                         EveryUseAndJoin -> True
                         EveryAlternativeAndJoin -> any avoids found
                     )
                  && all safeBinder binder
                  && all (all safeBinder . altBinders) alternatives
              entered = ExCase scrutinee binder (NE.zipWith (\alternative part -> alternative {altRhs = fst (moved part)}) alternatives found)
           in Sink expr (scrutineeUses || any sinkUses found) movable (if movable then (entered, True) else (wrap expr, False))
        _ -> Sink expr (uses expr) False (wrap expr, False)
    -- A let or a recursive group that does not use the group. The group
    -- passes it when its binders are safe.
    --
    -- The test of the binders needs the names of the right-hand sides of
    -- the group, and those names need a walk. Most groups enter no case,
    -- and the test then comes too late to be necessary. Thus each result
    -- reads the test last. The test of the binders of a case is the last
    -- one for the same reason.
    pass safe rebuild expr after =
      Sink
        expr
        (sinkUses after)
        (sinkAvoids after && safe)
        ( if safe then rebuild (fst (sinkMoved after)) else wrap expr,
          snd (sinkMoved after) && safe
        )
    -- Whether a path through the expression does not use the group.
    avoids found = not (sinkUses found) || sinkAvoids found
    -- The body of a join point gets the group, under its parameters.
    intoJoin expr =
      case expr of
        ExLam parameter inner -> ExLam parameter (intoJoin inner)
        _ -> fst (moved (sink expr))

-- | Whether one element of a list passes the test, and no other. The
-- test stops at the second element that passes.
exactlyOne :: (a -> Bool) -> [a] -> Bool
exactlyOne test elements =
  case dropWhile (not . test) elements of
    [] -> False
    _ : rest -> not (any test rest)

-- | What 'sinkGroupWith' finds in an expression.
data Sink = Sink
  { -- | The expression itself.
    sinkExpr :: Expr,
    -- | Whether the expression uses the group.
    sinkUses :: Bool,
    -- | For an expression that uses the group: whether a path through it
    -- does not use the group.
    sinkAvoids :: Bool,
    -- | For an expression that uses the group: the expression with the
    -- group moved into it, and whether the group entered a case.
    sinkMoved :: (Expr, Bool)
  }

-- | Whether a lazy value is so cheap that two evaluations of it cost less
-- than a thunk: a small case on a primitive operand whose alternatives
-- bind primitive results, read memory, and give a literal, a variable, a
-- constructor of primitive arguments, or a call of a function that never
-- returns. It allocates nothing but its result and calls nothing that
-- returns. A field of the constructor can be a safe primitive call, as
-- in @W32# (and# x mask)@. The encoder of @JuicyPixels@ masks its bit
-- data in such a let, and every guard uses it. Each call allocated a
-- thunk and a box for the mask.
--
-- A read of memory with the token @realWorld#@ is the form of
-- @accursedUnutterablePerformIO@, which reads memory that does not change.
-- A copy of the read at each use gives the same value. Any other call
-- with a state token can have an effect, so the value is not accepted.
repeatableValue :: Simpl -> Expr -> Bool
repeatableValue env expr = exprSizeAtMost (spEnv env) repeatableSize expr && go (spEnv env) expr
  where
    go typeEnv value =
      case value of
        ExLit {} -> True
        ExVar {} -> True
        ExCast inner _ -> go typeEnv inner
        ExPack _ _ payload -> go typeEnv payload
        ExCase scrutinee binder alternatives ->
          primitive scrutinee
            && not (any (isLiftedBinder typeEnv) binder)
            && all (\alternative -> go (extendBinders typeEnv (altBinders alternative)) (altRhs alternative)) alternatives
        ExLet (Bind binder rhs) inner ->
          not (isLiftedBinder typeEnv binder) && primitive rhs && go (extendBinder typeEnv binder) inner
        ExUnpack typeBinder binder package inner ->
          let typed = extendBinder typeEnv typeBinder
           in not (isLiftedBinder typed binder) && primitive package && go (extendBinder typed binder) inner
        _
          | (ExVar head', args) <- collectSpine value,
            isConstructorName head' ->
              all (either (const True) primitive) args
          | (ExVar _, args) <- collectSpine value,
            all (either (const True) isTrivial) args ->
              diverges typeEnv (spDiverging (spFixed env)) value
          | otherwise -> False
    primitive value =
      isTrivial value
        || case value of
          ExForeignCall call _ arguments ->
            foreignCallConvention call == Prim
              && repeatablePrimitive (nameText (foreignCallName call)) arguments
              && all primitive arguments
          _ -> False

-- | The largest value that 'repeatableValue' accepts.
repeatableSize :: Int
repeatableSize = 24

-- | The largest growth of the program that the copies of one repeatable
-- value can give. The rule does not use the growth budget, because the
-- copies replace a thunk on each path that runs them. The value is small,
-- so this limit permits about five uses.
repeatableGrowth :: Int
repeatableGrowth = 160

-- | Whether a primitive call gives the same result at each evaluation and
-- has no effect: a safe primitive, the state token @realWorld#@, a
-- @touch#@, or a read of memory at an address with the token
-- @realWorld#@.
repeatablePrimitive :: Text -> [Expr] -> Bool
repeatablePrimitive name arguments =
  isSafePrimitive name
    || name == "realWorld#"
    || name == "touch#"
    || ("read" `T.isPrefixOf` name && "OffAddr#" `T.isSuffixOf` name && any isRealWorld arguments)
  where
    isRealWorld argument =
      case argument of
        ExForeignCall call _ [] -> nameText (foreignCallName call) == "realWorld#"
        _ -> False

-- | Accept a growth of the program: always when nothing grows, and in
-- budget mode while the allowance and the site limit permit it.
acceptGrowth :: Simpl -> Int -> SimplM Bool
acceptGrowth env growth
  | growth <= 0 = pure True
  | otherwise = do
      allowance <- gets ssAllowance
      if growth <= allowance && growth <= spSiteLimit (spFixed env)
        then do
          modify' (\st -> st {ssAllowance = ssAllowance st - growth})
          pure True
        else pure False

-- | A case of a case with the outer alternatives moved into the inner
-- one, before the result is simplified or accepted.
--
-- The outer alternatives are not copied into the inner alternatives as
-- they are. Each one first becomes a join point, a name for its
-- right-hand side abstracted over its binders, so that the context that
-- is copied is a case whose alternatives are calls. A copy at a known
-- inner tail then selects a call, at the cost of nothing. The size of
-- the result is measured on this form, and the join points are put back
-- in their uses only when the result is taken. The right-hand sides are
-- then simplified once, in the position they end up in, instead of once
-- per inner tail.
data Pushed = Pushed
  { -- | The inner case with the small context in its alternatives.
    pushedSmall :: !Expr,
    -- | The case of the small context on the original scrutinee.
    pushedFallback :: !Expr,
    -- | The join points, each abstracted over the binders of its
    -- alternative.
    pushedJoins :: !(Map Name Expr),
    -- | The number of inner tails that select an outer alternative.
    pushedSelected :: !Int
  }

-- | Move a case into the tails of its scrutinee, a case, with join
-- points. 'Nothing' when the scrutinee has no case in its tail or the
-- rules below reject the push. The action runs when the result is
-- taken, before the join points are simplified.
--
-- A join point that the inner tails use once, or whose copies are small,
-- is put in its uses. Any other join point can stay: it becomes a
-- let-bound function around the result, and each use is a saturated call
-- of it in a tail. Thus a large continuation is not copied into each
-- inner tail. The calls of such a function are in tail position and the
-- function does not escape, so GRIN lowering compiles each call to a
-- direct call with no closure on the heap.
--
-- The forms are tried in this sequence:
--
-- 1. The shared form, in which the large join points stay and the join
--    points that give a known result are copied ('keptJoins'). It must
--    select at least one outer alternative in a way that removes work,
--    and it must not be larger than the case of a case.
--
-- 2. The copied form, in which every join point is put in its uses, when
--    the size rule accepts the copies. A push that selects nothing only
--    moves the case into the tails, so it copies no large join point:
--    the case of a case shares its alternatives as it is.
--
-- 3. The shared form in which the join points that give a known result
--    stay too.
--
-- A join point that binds nothing must still be a function: a lazy let
-- would make a thunk that each run of the code allocates. Such a join
-- point takes the case binder. When the case has none, the shared form
-- is made again with a fresh case binder.
caseOfCase :: Simpl -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM () -> SimplM (Maybe Expr)
caseOfCase env scrutinee binder alternatives onTaken = do
  pushed <- caseOfCaseRaw env scrutinee binder alternatives
  case pushed of
    Nothing -> pure Nothing
    Just found -> do
      let copied = planJoins env found
      shared <- sharedForm True copied
      case shared of
        Just (pushed', typed) -> Just <$> takePushed pushed' typed
        Nothing -> do
          -- A push that selects nothing only moves the case into the
          -- tails. It copies no large join point: the case of a case
          -- shares its alternatives as it is.
          accepted <-
            if pushedSelected found > 0 || Map.null (keptJoins False copied)
              then acceptGrowth env (plannedGrowth Map.empty copied)
              else pure False
          if accepted
            then Just <$> takePushed found Map.empty
            else do
              -- The copies are too large. The join points that give a
              -- known result stay as well: the case of a case would
              -- build that result too.
              lastResort <- sharedForm False copied
              traverse (uncurry takePushed) lastResort
  where
    -- The push with the join points that stay, and the type of each one,
    -- when it does not grow.
    sharedForm copyKnown plan
      | Map.null kept = pure Nothing
      | isNothing binder,
        any ((== 0) . functionArity) (Map.elems kept),
        Just scrutineeType <- exprType (spEnv env) scrutinee = do
          name <- freshLocal (Name "_scrut" SortValue (OriginLocal (Unique 0)))
          repushed <- caseOfCaseRaw env scrutinee (Just (Binder name scrutineeType)) alternatives
          pure (repushed >>= \again -> let plan' = planJoins env again in typedJoins (keptJoins copyKnown plan') plan')
      | otherwise = pure (typedJoins kept plan)
      where
        kept = keptJoins copyKnown plan
    typedJoins kept plan
      | not (Map.null typed),
        pushedSelected (planPushed plan) > 0,
        plannedGrowth typed plan <= 0 =
          Just (planPushed plan, typed)
      | otherwise = Nothing
      where
        -- A join point that binds nothing, or whose type is not known, is
        -- copied after all.
        typed = Map.mapMaybe (\rhs -> if functionArity rhs > 0 then exprType (spEnv env) rhs else Nothing) kept
    takePushed pushed typed = do
      onTaken
      let kept = Map.intersection (pushedJoins pushed) typed
          mentioned = foldMap exprFreeNames (Map.elems kept)
          free name = Set.notMember name mentioned
      expanded <- expandJoins env (Map.difference (pushedJoins pushed) typed) (pushedSmall pushed)
      placeJoins free env (List.sortOn (lexicalNameKey . fst) (Map.toList typed)) kept expanded
    -- The join points stay after the chain of the result: the lets and
    -- the cases of one alternative that run before the first branch. The
    -- body of a join point then sees what the chain knows, such as the
    -- fields of a value that the chain takes apart. A join point does not
    -- move under a binder of the chain that has the name of one of its
    -- free variables.
    placeJoins free env' typed kept expr =
      case expr of
        ExLet bind body
          | not (null typed),
            free (binderName (bindBinder bind)),
            not (any ((`exprMentionsFree` bindRhs bind) . fst) typed) ->
              ExLet bind <$> placeJoins free (bindingEnv env' (bindBinder bind) (bindRhs bind)) typed kept body
        ExCase inner caseBinder (alternative NE.:| [])
          | not (null typed),
            all (free . binderName) (foldr (:) [] caseBinder <> altBinders alternative),
            null (altTypeBinders alternative) -> do
              rhs <- placeJoins free (enclosingEnvIn (altContext env' inner caseBinder [alternative]) alternative) typed kept (altRhs alternative)
              pure (ExCase inner caseBinder (alternative {altRhs = rhs} NE.:| []))
        _ -> do
          binds <- mapM (\(name, ty) -> Bind (Binder name ty) <$> simplifyJoin env' (kept Map.! name)) typed
          pure (foldr ExLet expr binds)
    -- The body of a join point is in the position of the case, so it is
    -- simplified with the credit of that position.
    --
    -- In the alternative, the case binder and the binders of strict
    -- fields held values, and the body can give one of them to a strict
    -- field. A parameter is not known to hold a value, so the body
    -- evaluates such a parameter first. The parameter gets a value, and
    -- this evaluation only reads its tag.
    simplifyJoin env' rhs = do
      let (parameters, body) = lambdaParameters rhs
          parameterEnv = markUnlifted parameters (shadowNames (map binderName parameters) env')
      body' <- simplifyExpr parameterEnv body
      let strict = strictFieldVariables (spEnv env) body'
      evaluated <- foldM (evaluateParameter strict) body' (reverse parameters)
      pure (foldr ExLam evaluated parameters)
    lambdaParameters expr =
      case expr of
        ExLam named body -> first (named :) (lambdaParameters body)
        _ -> ([], expr)
    evaluateParameter strict body parameter
      | Set.member (binderName parameter) strict,
        isLiftedBinder (spEnv env) parameter = do
          name <- freshLocal (binderName parameter)
          let value = Binder name (binderType parameter)
              body' = substExpr (Map.singleton (binderName parameter) (ExVar name)) body
          pure (ExCase (ExVar (binderName parameter)) (Just value) (Alt AltDefault [] [] body' NE.:| []))
      | otherwise = pure body

-- | The variables that an expression gives directly to a lifted strict
-- field of a constructor application.
strictFieldVariables :: TypeEnv -> Expr -> Set Name
strictFieldVariables env = go
  where
    go expr =
      case expr of
        ExApp {} ->
          let (function, args) = collectSpine expr
              values = rights args
              direct =
                case function of
                  ExVar con ->
                    let strict = MonoidMap.get con (teConStrictFields env)
                     in Set.fromList
                          [ name
                          | (position, value) <- zip [0 ..] values,
                            position `IntSet.member` strict,
                            ExVar name <- [peelCast value]
                          ]
                  _ -> Set.empty
           in direct <> go function <> foldMap go values
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) <> go body
        ExRec binds body -> foldMap (go . bindRhs) binds <> go body
        ExCase scrutinee _ alternatives -> go scrutinee <> foldMap (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package <> go body
        ExForeignCall _ _ arguments -> foldMap go arguments
        _ -> Set.empty
    peelCast value =
      case value of
        ExCast inner _ -> peelCast inner
        ExPack _ _ payload -> peelCast payload
        _ -> value

-- | A pushed case with the facts that decide its join points. The forms of
-- 'caseOfCase' ask for the same facts, and each fact walks the pushed
-- case or a join point. Thus the plan keeps each fact, and each fact is
-- computed when the first form needs it.
data JoinPlan = JoinPlan
  { planPushed :: !Pushed,
    -- | The growth of the small forms, without the copies of the join
    -- points. See 'smallGrowth'.
    planSmallGrowth :: Int,
    planFacts :: !(Map Name JoinFacts)
  }

-- | The facts of one join point of a pushed case.
data JoinFacts = JoinFacts
  { joinRhs :: !Expr,
    -- | The number of its uses in the inner tails.
    joinUses :: !Int,
    -- | What its copies add. See 'joinCopyGrowth'.
    joinGrowth :: Int,
    -- | Whether its copies are cheap: the inner tails use it at most
    -- once, its body is not larger than 'joinSmallSize', or its copies
    -- add at most 'joinCopyLimit'.
    joinCheap :: Bool,
    -- | Whether its body gives a known result. See 'knownResult'.
    joinKnown :: Bool
  }

-- | The plan of the join points of a pushed case.
planJoins :: Simpl -> Pushed -> JoinPlan
planJoins env pushed =
  JoinPlan
    { planPushed = pushed,
      planSmallGrowth = smallGrowth env pushed,
      planFacts = LazyMap.mapWithKey facts (pushedJoins pushed)
    }
  where
    -- One walk counts the uses of all the join points. A case with many
    -- alternatives has as many join points.
    counts = useCounts (Map.keysSet (pushedJoins pushed)) (pushedSmall pushed)
    facts name rhs =
      let Sum uses = MonoidMap.get name counts
          body = joinBody rhs
          growth = joinCopyGrowth env name rhs (pushedSmall pushed)
       in JoinFacts
            { joinRhs = rhs,
              joinUses = uses,
              joinGrowth = growth,
              joinCheap = uses <= 1 || expandedSize env body <= joinSmallSize || growth <= joinCopyLimit,
              joinKnown = knownResult env body
            }
    joinBody expr =
      case expr of
        ExLam _ body -> joinBody body
        _ -> expr

-- | The growth of a pushed case against the case of a case, with the small
-- context in both. It is the larger one of two measures.
--
-- 'exprSize' counts the alternatives of the case of a case once for each
-- tail. 'inlineSize' counts them as the lowered code has them, which
-- shares large ones. With 'exprSize' only, a push seemed to save the
-- shared code, and the saving paid for the copies of a join point that
-- gives a known result. In a chain of calls of @$$@ of the package
-- pretty, each call then almost doubled the code of the calls before it.
-- The function @cgen@ of the package sbv has such a chain, and its module
-- became 200 times larger.
--
-- A growth of at most 'joinCopyLimit' nodes in the lowered code is free,
-- as the copies of a small join point are.
smallGrowth :: Simpl -> Pushed -> Int
smallGrowth env pushed = max (growthOf exprSize) (if lowered <= joinCopyLimit then min 0 lowered else lowered)
  where
    lowered = growthOf inlineSize
    growthOf measure = expandedSizeWith measure env (pushedSmall pushed) - expandedSizeWith measure env (pushedFallback pushed)

-- | The join points of a pushed case that stay. The other ones are copied
-- into their uses. A join point stays when its copies are not cheap. A
-- small body, such as a boxed result, is copied: a copy costs little, and
-- a case around a call can select its constructor. With the flag, a join
-- point that gives a known result is copied too ('knownResult').
keptJoins :: Bool -> JoinPlan -> Map Name Expr
keptJoins copyKnown plan = Map.mapMaybe (\facts -> if joinCheap facts || (copyKnown && joinKnown facts) then Nothing else Just (joinRhs facts)) (planFacts plan)

-- | Whether every tail of the body of a join point builds a known heap
-- constructor or a literal. A context around a call cannot take such a
-- result apart, but it can take apart each copy. Such a join point is
-- copied, as the case of a case copied every join point before. An
-- unboxed tuple, the result of an @IO@ action, is not a heap object, and
-- its join point can stay.
knownResult :: Simpl -> Expr -> Bool
knownResult env body = tailsKnownIn types (spArity (spFixed env)) body && not (any unboxed (tails body))
  where
    types = spEnv env
    tails expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (tails . altRhs) alternatives
        ExLet _ inner -> tails inner
        ExRec _ inner -> tails inner
        ExCast inner _ -> tails inner
        ExUnpack _ _ _ inner -> tails inner
        ExTyLam _ inner -> tails inner
        _ -> [expr]
    unboxed expr =
      case collectSpine expr of
        (ExVar con, _) -> maybe False (/= HeapConstructor) (Map.lookup con (teConRepresentations types))
        _ -> False

-- | The largest body of a join point that is always copied.
joinSmallSize :: Int
joinSmallSize = 10

-- | The largest growth that the copies of one join point may add. A
-- larger join point stays a function.
joinCopyLimit :: Int
joinCopyLimit = 20

-- | The growth of taking a pushed case: the small forms compared, plus
-- the copies of a join point that the inner tails use more than once,
-- minus one that they do not use at all. The given join points are not
-- copied. Each of them stays once, as it was in the alternative.
plannedGrowth :: Map Name kept -> JoinPlan -> Int
plannedGrowth kept plan =
  planSmallGrowth plan
    + sum [joinGrowth facts | (name, facts) <- Map.toList (planFacts plan), Map.notMember name kept, joinUses facts /= 1]

-- | What the copies of a join point at its calls add over the one body it
-- has in the case of a case. A call that gives a known constructor to a
-- parameter that the body scrutinises takes a copy in which that case
-- selects its alternative, so the copy counts that alternative alone, as
-- 'estimateGrowth' counts the copy of a candidate. The 'Ordering' of a
-- comparison is such an argument: @case (case c of {0# -> EQ; ...}) of
-- y {_ -> ...case y of {EQ -> a; _ -> b}}@ has a join point that each
-- tail calls with a constructor, and each copy keeps one alternative.
--
-- When an occurrence of the join point is not a call with its arguments,
-- each use counts the whole body.
joinCopyGrowth :: Simpl -> Name -> Expr -> Expr -> Int
joinCopyGrowth env name rhs expr
  | length calls == uses = sum (map callSize calls) - size
  | otherwise = (uses - 1) * size
  where
    size = expandedSize env rhs
    uses = case occurrences name expr of Occurrences count _ -> count
    parameters = lambdaBinders rhs
    body = lambdaInner rhs
    lambdaInner e =
      case e of
        ExLam _ inner -> lambdaInner inner
        _ -> e
    calls = joinCalls name (length parameters) expr
    knownOf arguments = Map.fromList [(binderName binder, value) | (binder, argument) <- zip parameters arguments, Just value <- [argumentKnown env argument]]
    -- Calls that know the same arguments give copies of the same size.
    -- Thus each different set of known arguments sizes the body once.
    knownSizes = Map.fromSet (exprSizeWith (spEnv env) `flip` body) (Set.fromList (filter (not . Map.null) (map knownOf calls)))
    callSize arguments =
      let known = knownOf arguments
       in if Map.null known then size else knownSizes Map.! known
    lambdaBinders e =
      case e of
        ExLam binder inner -> binder : lambdaBinders inner
        _ -> []

-- | The value arguments of each call of a name that gives it the given
-- number of them.
joinCalls :: Name -> Int -> Expr -> [[Expr]]
joinCalls name arity = go
  where
    go expr =
      case collectSpine expr of
        (ExVar var, args)
          | var == name,
            values <- rights args,
            length values == arity ->
              values : concatMap go values
        (function, args) -> bare function <> concatMap go (rights args)
    bare expr =
      case expr of
        ExLam _ inner -> go inner
        ExTyLam _ inner -> go inner
        ExLet bind inner -> go (bindRhs bind) <> go inner
        ExRec binds inner -> concatMap (go . bindRhs) binds <> go inner
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee <> concatMap (go . altRhs) alternatives
        ExForeignCall _ _ args -> concatMap go args
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast inner _ -> go inner
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package inner -> go package <> go inner
        _ -> []

-- | Select the fields of a known constructor in the simplified body of a
-- lambda that gets it as its argument. The body starts with a case on the
-- parameter, and possibly with more cases on the fields. The result is the
-- substitution for the parameter and the binders of these cases, the
-- variables that are news for the rest of the body, and that rest.
--
-- The first walk of the body knew the fields that these cases bind. Thus
-- the constructor is no news for the rest. A variable is news when the
-- scope knows more about it than the case told, or when the body mentions
-- it already, so that two names become one.
--
-- The bind of a newtype over a class dictionary, such as @Q@, gives the
-- rest of a @do@ block a dictionary that the code around it took apart.
selectKnownFields :: Simpl -> Name -> Expr -> Expr -> Maybe (Map Name Expr, Set Name, Expr)
selectKnownFields env parameter argument0 body0 =
  case go (Map.singleton parameter argument0) (exprValueNames argument0) Map.empty [] body0 of
    (_, _, selected, _, _) | Map.null selected -> Nothing
    (substitution, news, selected, positions, rest) ->
      let mentioned = exprValueNamesIn (foldMap exprValueNames substitution) rest
          used = exprValueNamesIn (Set.fromList (map fst positions)) rest
          counts = Map.fromListWith (+) [(value, 1 :: Int) | (field, value) <- positions, Set.member field used]
          -- Two fields with the same variable become one name. A field can
          -- also have the constructor that the cases took from another
          -- name. The first walk did not know that they are equal.
          joined = Map.keysSet (Map.filter (> 1) counts)
          again = Set.fromList [value | (field, value) <- positions, Set.member field used, Just names <- [Map.lookup value selected], Set.notMember field names]
       in Just (substitution, news <> mentioned <> joined <> again, rest)
  where
    -- 'selected' has the constructors that the cases took apart, with the
    -- names that the cases used for them. 'positions' has the fields.
    go substitution news selected positions expr =
      case expr of
        ExCase (ExVar scrutinee) caseBinder (Alt (AltData con) [] fields rhs NE.:| [])
          | Just argument@(ExVar var) <- Map.lookup scrutinee substitution,
            Just application <- Map.lookup var (scopedEntries (spLocals env)),
            (ExVar known, args) <- collectSpine application,
            known == con,
            length (rights args) == length fields,
            Just values <- mapM variable (rights args) ->
              let strict = MonoidMap.get con (teConStrictFields (spEnv env))
                  learned (index, field, value) =
                    not (opaqueVariable env value)
                      || (Set.member value (spEvaluated env) && index `IntSet.notMember` strict && isLiftedBinder (spEnv env) field)
                  more = Set.fromList [value | position@(_, _, value) <- zip3 [0 :: Int ..] fields values, learned position]
                  bound = Map.fromList ([(binderName named, argument) | Just named <- [caseBinder]] <> zip (map binderName fields) (map ExVar values))
               in go
                    (Map.union bound substitution)
                    (Set.delete var (news <> more))
                    (Map.insertWith Set.union var (Set.singleton scrutinee) selected)
                    (zip (map binderName fields) values <> positions)
                    rhs
        _ -> (substitution, news, selected, positions, expr)
    -- 'expensiveField' is not a variable of the program. A case that
    -- would select it stays.
    variable value =
      case value of
        ExVar name | value /= expensiveField -> Just name
        _ -> Nothing

-- | Whether a walk of simplified code has no news about an expression.
outsideFocus :: Simpl -> Expr -> Bool
outsideFocus env expr =
  case spFocus env of
    Nothing -> False
    Just names
      -- A let that binds a new name is itself news. A case of a known
      -- constructor makes one for each field, and the walk drops it when
      -- the body does not use the field.
      | ExLet bind _ <- expr, Set.member (binderName (bindBinder bind)) names -> False
      | otherwise -> not (exprMentionsAny names expr)

-- | The walk of the body of a lambda that is simplified already, when the
-- lambda gets its arguments. The only news is what the arguments bring.
--
-- The head was simplified with no credit and no case context, see
-- 'noOneShot'. A call with one of them, or in a scrutinee, can do more
-- than the first walk did, so it walks the whole body.
simplifiedHead :: Simpl -> Simpl
simplifiedHead env
  | spCredit env /= 0 || isJust (spCaseContext env) || spInScrutinee env = unfocused env
  | otherwise = env {spFocus = Just Set.empty}

-- | The walk of code that is not simplified yet.
unfocused :: Simpl -> Simpl
unfocused env
  | isNothing (spFocus env) = env
  | otherwise = env {spFocus = Nothing}

-- | The walk of simplified code has news about more names.
focusMore :: [Name] -> Simpl -> Simpl
focusMore names env =
  case spFocus env of
    Just focus | any (`Set.notMember` focus) names -> env {spFocus = Just (List.foldl' (flip Set.insert) focus names)}
    _ -> env

-- | The walk of simplified code in which a trivial expression takes the
-- place of a name.
--
-- A variable that the scope knows nothing about is news when the body
-- mentions it already: the two names become one. In
-- @case v of {I# x -> case b of {I# y -> e}}@, @v@ in the place of @b@
-- makes the inner case a second case of the same variable.
focusOnTrivial :: Binder -> Expr -> Expr -> Simpl -> Simpl
focusOnTrivial binder value = focusOnTrivials [Bind binder value]

-- | 'focusOnTrivial' for bindings that one substitution replaces. Two
-- binders that get the same variable also become one name.
focusOnTrivials :: [Bind] -> Expr -> Simpl -> Simpl
focusOnTrivials binds body env
  | isNothing (spFocus env) = env
  | length variables /= length used = unfocused env
  | otherwise = focusMore (Set.toList (Set.filter news (Map.keysSet counts))) env
  where
    binders = exprValueNamesIn (Set.fromList (map (binderName . bindBinder) binds)) body
    used = [bind | bind <- binds, Set.member (binderName (bindBinder bind)) binders]
    variables = [(var, bindBinder bind) | bind <- used, ExVar var@(nameOrigin -> OriginLocal {}) <- [bindRhs bind]]
    counts = Map.fromListWith (+) [(var, 1 :: Int) | (var, _) <- variables]
    mentioned = exprValueNamesIn (Map.keysSet counts) body
    learned = Set.fromList [var | (var, binder) <- variables, Set.member var (spEvaluated env), isLiftedBinder (spEnv env) binder]
    news var =
      not (opaqueVariable env var)
        || Set.member var learned
        || Set.member var mentioned
        || Map.findWithDefault 0 var counts > 1

-- | The size of an expression with what it becomes: a binder whose one
-- use takes a copy of its right-hand side is that right-hand side at
-- each occurrence. A copy that counts such a binder as one node would
-- otherwise look free and bring the whole right-hand side with it.
expandedSize :: Simpl -> Expr -> Int
expandedSize = expandedSizeWith exprSize

-- | 'expandedSize' with the given measure of the size.
expandedSizeWith :: (TypeEnv -> Expr -> Int) -> Simpl -> Expr -> Int
expandedSizeWith measure env expr
  | Map.null (spDone env) = measure (spEnv env) expr
  | otherwise = measure (spEnv env) expr + go 0 expr
  where
    -- Share each size across uses, but do not evaluate unused bodies.
    sizes = LazyMap.map (measure (spEnv env)) (spDone env)
    weight name = Map.findWithDefault 0 name sizes
    -- Count all expression and coercion uses, as 'occurrences' does.
    -- One scan replaces a separate scan for each name in 'spDone'.
    go !size body =
      case body of
        ExVar name -> size + weight name
        ExLit {} -> size
        ExApp function argument -> go (go size function) argument
        ExTyApp function _ -> go size function
        ExLam _ inner -> go size inner
        ExTyLam _ inner -> go size inner
        ExLet bind inner -> go (go size (bindRhs bind)) inner
        ExRec binds inner -> go (List.foldl' (\total bind -> go total (bindRhs bind)) size binds) inner
        ExCase scrutinee _ alternatives -> List.foldl' (\total alternative -> go total (altRhs alternative)) (go size scrutinee) alternatives
        ExAbsurd scrutinee _ -> go size scrutinee
        ExCast inner coercion -> coercionSize (go size inner) coercion
        ExPack _ _ payload -> go size payload
        ExUnpack _ _ package inner -> go (go size package) inner
        ExCoercion coercion -> coercionSize size coercion
        ExForeignCall _ _ arguments -> List.foldl' go size arguments
    coercionSize size coercion = List.foldl' (\total name -> total + weight name) size (coercionVariables coercion)

-- | Put the join points of a pushed case in their uses, and simplify
-- each right-hand side there, once. The walk follows the tails of the
-- pushed expression, where the calls are, and touches nothing else: the
-- rest was simplified before the push.
expandJoins :: Simpl -> Map Name Expr -> Expr -> SimplM Expr
expandJoins env joins = go env
  where
    go env' expr =
      case expr of
        ExLet bind body
          | isTrivial (bindRhs bind) -> go env' (substExpr (Map.singleton (binderName (bindBinder bind)) (bindRhs bind)) body)
          -- A join point of the scrutinee took the small case into its
          -- body, so its tails call the join points too.
          | exprHasFreeName (`Map.member` joins) (bindRhs bind) -> do
              rhs <- lambdaBody env' (bindRhs bind)
              ExLet bind {bindRhs = rhs} <$> go (bindingEnv env' (bindBinder bind) rhs) body
          | otherwise -> ExLet bind <$> go (bindingEnv env' (bindBinder bind) (bindRhs bind)) body
        -- A recursive join point of the scrutinee took the small case
        -- into its tails too.
        ExRec binds body -> do
          binds' <- mapM (\bind -> if exprHasFreeName (`Map.member` joins) (bindRhs bind) then (\rhs -> bind {bindRhs = rhs}) <$> lambdaBody env' (bindRhs bind) else pure bind) binds
          ExRec binds' <$> go env' body
        ExCase scrutinee binder alternatives -> do
          -- A small alternative that takes a binder apart before its
          -- call selects the fields when the binder is known. See
          -- 'caseOfCaseRaw'.
          known <- caseOfKnown env' scrutinee binder (NE.toList alternatives)
          case known of
            Just selected -> go env' selected
            Nothing -> do
              let caseContext = altContext env' scrutinee binder (NE.toList alternatives)
              alternatives' <-
                mapM
                  (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (alternativeEnvIn caseContext alternative) (altRhs alternative))
                  alternatives
              pure (mkCase (spEnv env') scrutinee binder alternatives')
        _ ->
          case collectSpine expr of
            (ExVar name, _) | Map.member name joins -> simplifyExpr (unfocused env') (substExpr joins expr)
            _ -> pure expr
    lambdaBody env' expr =
      case expr of
        ExLam named inner -> ExLam named <$> lambdaBody (markUnlifted [named] (shadowNames [binderName named] env')) inner
        _ -> go env' expr

-- | 'Nothing' when the scrutinee has no case in its tail.
caseOfCaseRaw :: Simpl -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> SimplM (Maybe Pushed)
caseOfCaseRaw env scrutinee binder alternatives
  | not (hasCaseTail scrutinee || (hasRecursiveJoinTail scrutinee && all closed alternatives)) = pure Nothing
  | otherwise = do
      -- The tails of a recursive join point are under its lambdas, where
      -- a call of a join point outside it would capture the join point
      -- as a value. A join point without parameters is then a thunk. The
      -- alternatives are copied into those tails instead.
      joined <- if hasCaseTail scrutinee then mapM joinPoint alternatives else pure (fmap (Nothing,) alternatives)
      let joins = Map.fromList [(name, rhs) | (Just (name, rhs), _) <- NE.toList joined]
          small = fmap snd joined
          -- The types of the join points, so that the type of a join
          -- point of the scrutinee that takes the small case is known.
          typedEnv = List.foldl' extendTypeBinder env [Binder name ty | (name, rhs) <- Map.toList joins, Just ty <- [exprType (spEnv env) rhs]]
          resultType = exprType (spEnv env) (ExCase scrutinee binder alternatives)
      (pushed, selected) <- pushSmall typedEnv binder small resultType scrutinee
      -- A recursive join point takes the case only where a tail selects
      -- an alternative with a gain. Otherwise the case only moves into
      -- the loop, and the code after the loop is then code of the loop.
      pure $
        if hasCaseTail scrutinee || selected > 0
          then Just (Pushed pushed (ExCase scrutinee binder small) joins selected)
          else Nothing
  where
    -- An alternative that names no local value but its own binders. A
    -- copy of it in the tails of a recursive join point brings no work
    -- that the loop does not change, which full laziness would float out
    -- of the loop as a thunk.
    closed alternative =
      let bound = Set.fromList (map binderName (altBinders alternative <> foldr (:) [] binder))
       in not (exprHasFreeName (\name -> Set.notMember name bound && isLocalName name) (altRhs alternative))
    -- The case binder is a parameter of every join point: each copy of
    -- the small case binds it under a fresh name, and the call passes
    -- that name.
    --
    -- The join point takes fresh binders when one of its binders has the
    -- name of a binder in scope or of a binder of the scrutinee. Without
    -- such a name, it stays as it is, because a copy of the rest of a
    -- block at each case costs much. Its body is simplified where
    -- the call lands, inside an alternative of the scrutinee, and a
    -- binder of that alternative may carry the same name as the case
    -- binder or an alternative binder: the two were siblings in the
    -- tidied program. The environment is keyed by name and assumes that
    -- no binder shadows another, so a parameter under the old name would
    -- take the value that the inner binder holds.
    --
    -- A join point that does not use the case binder does not take it,
    -- unless the alternative binds nothing else: a join point that the
    -- simplifier keeps must be a function, so that its body is not a
    -- thunk that each run of the code allocates.
    --
    -- An alternative that first takes one of its binders apart, as the
    -- bind of a pair in a @do@ block does, gives the fields to the join
    -- point in place of the binder. The small alternative takes the
    -- binder apart before the call. A tail that builds the constructor
    -- then selects the fields, and the call allocates nothing.
    -- An alternative can give its case binder or a strict field to a
    -- strict field. The join point evaluates such a parameter, see
    -- 'evaluateStrictFieldNames'.
    joinFunction binders rhs =
      evaluateStrictFieldNames (extendBinders (spEnv env) binders) (`elem` map binderName binders) (foldr ExLam rhs binders)
    -- Without a conflict, the parameters have the names of the binders of
    -- the alternative that calls the join point. The two are siblings, so
    -- this is safe. Two paths can later move the join point into the
    -- alternative. A move through 'spDone' goes through 'takeDone', which
    -- finds the equal names and makes fresh binders. 'expandJoins' puts the
    -- function in the place of its name, and beta reduction removes the
    -- parameters. The call gives the binders of the alternative in the order
    -- of the parameters, or parts of the scrutinee, which the test below
    -- compares.
    freshJoin function
      | exprBindsName (\name -> Map.member name (teBinders (spEnv env)) || Set.member name scrutineeBinders) function = freshenExpr function
      | otherwise = pure function
    scrutineeBinders = exprBinderNames scrutinee
    joinPoint alternative
      | isTrivial (altRhs alternative) || not (null (altTypeBinders alternative)) = pure (Nothing, alternative)
      | otherwise = do
          name <- freshLocal (Name "_join" SortValue (OriginLocal (Unique 0)))
          let caseBinder =
                [ named
                | Just named <- [binder],
                  null (altBinders alternative) || not (unused (binderName named) (altRhs alternative))
                ]
          case takenApart alternative of
            Just (before, field, con, fields, after, rest) -> do
              fresh <- mapM (\named -> (`Binder` binderType named) <$> freshLocal (binderName named)) fields
              let binders = caseBinder <> before <> fields <> after
                  arguments = caseBinder <> before <> fresh <> after
                  call = rebuildSpine (ExVar name) (map (Right . ExVar . binderName) arguments)
                  match = ExCase (ExVar (binderName field)) Nothing (Alt (AltData con) [] fresh call NE.:| [])
              body <- freshJoin (joinFunction binders rest)
              pure (Just (name, body), alternative {altRhs = match})
            Nothing -> do
              let binders = caseBinder <> altBinders alternative
                  call = rebuildSpine (ExVar name) (map (Right . ExVar . binderName) binders)
              body <- freshJoin (joinFunction binders (altRhs alternative))
              pure (Just (name, body), alternative {altRhs = call})
    -- The binder that the right-hand side of an alternative takes apart
    -- first, with the binders before and after it, the constructor, its
    -- fields, and the rest of the right-hand side. The binder and the
    -- inner case binder have no other use.
    takenApart alternative =
      case altRhs alternative of
        ExCase (ExVar taken) innerBinder (Alt (AltData con) [] fields rest NE.:| [])
          | isNothing innerBinder,
            (before, field : after) <- List.break ((== taken) . binderName) (altBinders alternative),
            unused taken rest ->
              Just (before, field, con, fields, after, rest)
        _ -> Nothing

-- | Whether the tail of an expression, under lets, is a call of a local
-- recursive function that only calls itself in its tails. See
-- 'recursiveJoinParameters'.
hasRecursiveJoinTail :: Expr -> Bool
hasRecursiveJoinTail expr =
  case expr of
    ExRec [bind] body -> isJust (recursiveJoinParameters bind body) || hasRecursiveJoinTail body
    ExRec _ body -> hasRecursiveJoinTail body
    ExLet _ body -> hasRecursiveJoinTail body
    _ -> False

-- | The parameters of a recursive join point: a local recursive function
-- of lambdas that its own body and the body of its group only call in
-- their tails, with all the arguments of its lambdas. The function
-- returns what each call returns, so a case of a call takes its
-- alternatives into the tails of the function that do not call it:
--
-- > case (rec go = λx. case x of { [] → Nothing; y : ys → if p y then Just y else go ys }) in go xs of alts
--
-- becomes a loop whose tails select an alternative of the case, and the
-- loop builds no 'Just'.
recursiveJoinParameters :: Bind -> Expr -> Maybe [Binder]
recursiveJoinParameters bind body = do
  parameters <- joinParameters bind body
  let inner = foldr (const lambdaBody) (bindRhs bind) parameters
      lambdaBody expr = case expr of
        ExLam _ rest -> rest
        _ -> expr
  _ <- joinParameters bind inner
  pure parameters

-- | Whether a case is in the tail of an expression, under lets and casts.
hasCaseTail :: Expr -> Bool
hasCaseTail expr =
  case expr of
    ExCase {} -> True
    ExLet _ body -> hasCaseTail body
    ExRec _ body -> hasCaseTail body
    ExCast inner _ -> hasCaseTail inner
    _ -> False

-- | Push a small case, whose alternatives call join points, into the
-- tails of a simplified expression. A tail that is a case takes the
-- small case into its own alternatives, a let keeps the small case
-- under it, a known constructor or literal selects an alternative, and
-- any other tail is scrutinised by a copy of the small case. Nothing
-- that was simplified is simplified again.
pushSmall :: Simpl -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Type -> Expr -> SimplM (Expr, Int)
pushSmall env binder small resultType = go [] Set.empty env
  where
    go casts joins env' expr =
      case expr of
        -- The small case moves into the tails of a recursive join point,
        -- and its calls of itself stay as they are. The function then
        -- returns the result of the case. See 'recursiveJoinParameters'.
        ExRec [bind] body
          | null casts,
            Just parameters <- recursiveJoinParameters bind body,
            Just result <- resultType,
            Just rep <- repOf (spEnv env') result,
            Just ty <- retypeLambdas (length parameters) rep result (binderType (bindBinder bind)) -> do
              let named = (bindBinder bind) {binderType = ty}
                  joins' = Set.insert (binderName named) joins
                  groupEnv = extendTypeBinder (shadowNames [binderName named] env') named
                  parameterEnv = markUnlifted parameters (shadowNames (map binderName parameters) groupEnv)
              (loopBody, selectedInLoop) <- go casts joins' parameterEnv (lambdaResult (length parameters) (bindRhs bind))
              (body', selectedInBody) <- go casts joins' groupEnv body
              pure (ExRec [Bind named (foldr ExLam loopBody parameters)] body', selectedInLoop + selectedInBody)
        -- The small case moves into the body of a join point of the
        -- scrutinee, and the calls of the join point stay as they are.
        -- The calls stay in tail position, and a tail of the join point
        -- that builds a known constructor selects an alternative.
        ExLet bind body
          | Just parameters <- joinParameters bind body -> do
              let named = bindBinder bind
                  parameterEnv = markUnlifted parameters (shadowNames (map binderName parameters) env')
              (joinBody, selectedInJoin) <- go casts joins parameterEnv (lambdaResult (length parameters) (bindRhs bind))
              let rhs = foldr ExLam joinBody parameters
              case exprType (spEnv env') rhs of
                Just ty -> do
                  let named' = named {binderType = ty}
                  (body', selectedInBody) <- go casts (Set.insert (binderName named) joins) (bindingEnv env' named' rhs) body
                  pure (ExLet (Bind named' rhs) body', selectedInJoin + selectedInBody)
                Nothing -> first (ExLet bind) <$> go casts joins (bindingEnv env' named (bindRhs bind)) body
        ExLet bind body -> first (ExLet bind) <$> go casts joins (bindingEnv env' (bindBinder bind) (bindRhs bind)) body
        ExRec binds body -> first (ExRec binds) <$> go casts joins env' body
        ExCase scrutinee innerBinder alternatives -> do
          let caseContext = altContext env' scrutinee innerBinder (NE.toList alternatives)
          alternatives' <-
            mapM
              (\alternative -> first (\rhs -> alternative {altRhs = rhs}) <$> go casts joins (alternativeEnvIn caseContext alternative) (altRhs alternative))
              alternatives
          pure (mkCase (spEnv env') scrutinee innerBinder (fmap fst alternatives'), sum (fmap snd alternatives'))
        -- A cast of a case moves into the tails of the case, where it
        -- meets the small case. The join points of the scrutinee are
        -- not called under the cast, see 'joinParameters'.
        ExCast inner coercion
          | hasCaseTail inner -> go (coercion : casts) Set.empty env' inner
        _
          | (ExVar head', _) <- castedSpine expr,
            Set.member head' joins ->
              pure (expr, 0)
          | otherwise -> do
              casted <- foldM (mkCast (spEnv env')) expr casts
              copy <- freshenExpr (ExCase casted binder small)
              case copy of
                ExCase leaf binder' (NE.toList -> small') -> do
                  selected <- caseOfKnown env' leaf binder' small'
                  case selected of
                    Just rhs -> do
                      rhs' <- selectFields env' rhs
                      pure (rhs', if gains small' leaf rhs rhs' then 1 else 0)
                    Nothing -> pure (copy, 0)
                _ -> pure (copy, 0)
    -- Whether a selection removes work: a test between alternatives, the
    -- allocation of the selected constructor, or the allocation that the
    -- call no longer takes apart. A match on an unboxed tuple of one
    -- alternative costs nothing, and its selection gains nothing.
    gains small' leaf rhs rhs' =
      length small' > 1
        || heapConstructor leaf
        || exprSize (spEnv env) rhs' < exprSize (spEnv env) rhs
    heapConstructor leaf =
      case collectSpine leaf of
        (ExVar con, _) -> isConstructorName con && Map.notMember con (teConRepresentations (spEnv env))
        _ -> False
    lambdaResult count expr =
      case expr of
        ExLam _ inner | count > 0 -> lambdaResult (count - 1) inner
        _ -> expr
    -- A selected alternative that takes a known constructor apart before
    -- its call gives the fields to the call. See 'caseOfCaseRaw'.
    --
    -- The selection binds the fields of the selected constructor with
    -- lets, and a lazy let that the call no longer uses goes.
    selectFields env' expr =
      case expr of
        ExLet bind inner -> do
          inner' <- selectFields (bindingEnv env' (bindBinder bind) (bindRhs bind)) inner
          pure $
            if unused (binderName (bindBinder bind)) inner' && (isLiftedBinder (spEnv env') (bindBinder bind) || isTrivial (bindRhs bind))
              then inner'
              else ExLet bind inner'
        ExCase scrutinee innerBinder (NE.toList -> [alternative@(Alt AltData {} [] _ _)]) ->
          fromMaybe expr <$> caseOfKnown env' scrutinee innerBinder [alternative]
        _ -> pure expr

-- | A function type with the result after a number of arrows replaced by
-- a type of a representation.
retypeLambdas :: Int -> Type -> Type -> Type -> Maybe Type
retypeLambdas count rep result ty =
  case ty of
    TyFun argumentRep resultRep argument inner
      | count == 1 -> Just (TyFun argumentRep rep argument result)
      | count > 1 -> TyFun argumentRep resultRep argument <$> retypeLambdas (count - 1) rep result inner
    _ -> Nothing

-- | A local name that no binder in the program uses.
freshLocal :: Name -> SimplM Name
freshLocal name = state (\st -> (name {nameOrigin = OriginLocal (Unique (ssSupply st))}, st {ssSupply = ssSupply st + 1}))

-- | Move a strict let whose right-hand side is a case into the
-- alternatives of that case.
--
-- The push simplifies a copy of the body in each alternative before the
-- size rule decides it. Inside such a trial copy, a strict let of a case
-- stays as it is. Otherwise each nested let would try its own push in
-- each copy of the one around it, and a chain of n such lets, the @do@
-- block of an @IO@ action, would be walked 2^n times. A let that a trial
-- copy keeps is pushed by a later walk, if the push still pays.
letOfCase :: Simpl -> Bind -> Expr -> SimplM Expr
letOfCase env bind body
  | spSpeculative env = pure fallback
  | otherwise = pushIntoCase env (bindRhs bind) (\inner -> ExLet bind {bindRhs = inner} body) fallback
  where
    fallback = ExLet bind body

-- | Push a context around a case into the alternatives of that case. The
-- context is copied into each alternative, where an inner result that is
-- a known constructor or literal selects the path through the context.
-- The result stands when the size rule accepts it. Let bindings around
-- the inner case move out first.
--
-- The growth is measured as the lowered code has it ('inlineSize'). The
-- CPS conversion shares a large context of a case in a join point. Thus
-- each copy of a large context is new code, and the push must pay for
-- it. 'exprSize' already counts the context once for each alternative,
-- so a push of a large context grew nothing by that measure. In the
-- register allocator of aihc, a do block made three bit sets, and each
-- one took a case from @max@. The rest of the block was copied into
-- each alternative of each case, and the function became eighteen times
-- larger. A rejected push gives back what the sites in its copies took.
pushIntoCase :: Simpl -> Expr -> (Expr -> Expr) -> Expr -> SimplM Expr
pushIntoCase env scrutinee context fallback = do
  before <- get
  pushed <- pushIntoCaseRaw env scrutinee context
  case pushed of
    Nothing -> pure fallback
    Just result -> do
      let growth = inlineSize (spEnv env) result - inlineSize (spEnv env) fallback
      accepted <- acceptGrowth env growth
      if accepted
        then pure result
        else fallback <$ restoreSite before

-- | 'pushIntoCase' before the size rule: 'Nothing' when the scrutinee is
-- not a case under its let bindings.
pushIntoCaseRaw :: Simpl -> Expr -> (Expr -> Expr) -> SimplM (Maybe Expr)
pushIntoCaseRaw env scrutinee context =
  case core of
    ExCase inner innerBinder innerAlternatives -> do
      innerAlternatives' <- mapM (push (altContext floatedEnv inner innerBinder (NE.toList innerAlternatives))) innerAlternatives
      pure (Just (foldr ExLet (mkCase (spEnv env) inner innerBinder innerAlternatives') floated))
    _ -> pure Nothing
  where
    (floated, core) = peelLets scrutinee
    -- The floated bindings scope over the pushed copies, so the copies
    -- see them like the body of the let did.
    floatedEnv = List.foldl' (\acc bind -> bindingEnv acc (bindBinder bind) (bindRhs bind)) env floated
    push shared alternative = do
      copy <- freshenExpr (context (altRhs alternative))
      rhs <- simplifyExpr ((alternativeEnvIn shared alternative) {spSpeculative = True, spFocus = Nothing}) copy
      pure alternative {altRhs = rhs}
    peelLets expr =
      case expr of
        ExLet bind inner -> let (binds, deepest) = peelLets inner in (bind : binds, deepest)
        _ -> ([], expr)

-- | Select the alternative of a case whose scrutinee is a known
-- constructor application. The fields bind the alternative binders, and
-- the scrutinee binds the case binder when the alternative uses it.
caseOfKnown :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe Expr)
caseOfKnown env scrutinee binder alternatives = fmap fst <$> caseOfKnownNews env scrutinee binder alternatives

-- | 'caseOfKnown' with the news that the result has for a walk of
-- simplified code.
caseOfKnownNews :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Expr, Simpl -> Simpl))
caseOfKnownNews env scrutinee binder alternatives
  | ExLit literal _ <- scrutinee =
      pure $ do
        alternative <-
          List.find (matchesLiteral literal . altCon) alternatives
            <|> List.find ((== AltDefault) . altCon) alternatives
        Just (substExpr (foldMap (\named -> Map.singleton (binderName named) scrutinee) binder) (altRhs alternative), newBinders binder alternatives)
  | otherwise = caseOfKnownConstructor env scrutinee binder alternatives

-- | A let for a binder of a case is news.
newBinders :: Maybe Binder -> [Alt] -> Simpl -> Simpl
newBinders binder alternatives = focusMore (map binderName (foldr (:) [] binder <> concatMap altBinders alternatives))

caseOfKnownConstructor :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Expr, Simpl -> Simpl))
caseOfKnownConstructor env scrutinee binder alternatives = do
  known <- knownConstructor env scrutinee
  -- The case built the application, and building it evaluates each
  -- unlifted field that is not an atom, such as the call in @I#
  -- (listLengthFrom xs 0#)@. A default alternative drops the fields, so
  -- such a field keeps a strict let of its own. A field whose type is not
  -- known keeps the case.
  evaluations <- case known of
    Just (_, _, _, fields) -> mapM evaluatedField fields
    Nothing -> pure []
  pure $ do
    (binds, con, types, fields) <- known
    alternative <- List.find ((== AltData con) . altCon) alternatives <|> List.find ((== AltDefault) . altCon) alternatives
    -- A top-level value can hold a field that is not a cheap value. A
    -- copy of such a field would do its work again, so the alternative
    -- must not use it, and the case binder takes the value itself.
    let shared = sharedValue scrutinee || localDictionary
        -- A local dictionary binding is shared like a top-level value.
        localDictionary =
          case scrutinee of
            ExVar name -> Map.member name (spLocalDictionaries env)
            _ -> False
        usesExpensiveField =
          or
            [ not (unused (binderName field) (altRhs alternative))
            | (field, value) <- zip (altBinders alternative) fields,
              value == expensiveField
            ]
    guard (not usesExpensiveField)
    -- A function call does not share a top-level constant. If the case
    -- uses its whole result, reconstruction needs every original field.
    guard (shared || expensiveField `notElem` fields || all (\named -> unused (binderName named) (altRhs alternative)) binder)
    let rhs = altRhs alternative
        -- The case evaluated the scrutinee, so the binder held a value.
        -- A scrutinee that is a value binds the binder as it is. A call
        -- of a local alias of the constructor is not a value: a let of
        -- it would be a thunk, so the binder gets the constructor
        -- application that the unfolding found. A cast on the scrutinee
        -- changes the type of that application, so the case stays.
        application = List.foldl' ExApp (List.foldl' ExTyApp (ExVar con) types)
        caseBinderBind copies fieldValues = case binder of
          Nothing -> Just []
          Just named
            | Occurrences 0 _ <- occurrences (binderName named) rhs -> Just []
            | not (isLiftedBinder (spEnv env) named) -> Nothing
            | shared || (copies && isValue env scrutinee) -> Just [Bind named scrutinee]
            | null (snd (peelCasts scrutinee)) -> Just [Bind named (application fieldValues)]
            | otherwise -> Nothing
    case altCon alternative of
      AltDefault -> do
        evaluated <- sequence evaluations
        let fieldLets = [Bind named field | (Just named, field) <- zip evaluated fields]
            fieldValues = zipWith (\named field -> maybe field (ExVar . binderName) named) evaluated fields
        caseBinds <- caseBinderBind True fieldValues
        Just (foldr ExLet rhs (binds <> fieldLets <> caseBinds), newBinders binder alternatives)
      _ -> do
        existentials <- existentialTypes (spEnv env) con types
        if length existentials /= length (altTypeBinders alternative) || length fields /= length (altBinders alternative)
          then Nothing
          else do
            let typeSubst = Map.fromList (zip (map binderName (altTypeBinders alternative)) existentials)
                -- The type of a field binder can name an existential type
                -- binder of the alternative, which the case no longer binds.
                fieldBinders = map (\field -> field {binderType = substTypes typeSubst (binderType field)}) (altBinders alternative)
                fieldBinds = zipWith Bind fieldBinders fields
                body = substTypeExpr typeSubst rhs
            if shared || all (isCheapValue (spArity (spFixed env))) fields
              then do
                caseBinds <- caseBinderBind True fields
                -- The trivial values replace their binders in one walk. A
                -- let for each of them gave one walk of the alternative
                -- for each field, and a dictionary has many fields.
                let fieldLets = caseBinds <> fieldBinds
                    values = Map.fromList [(binderName (bindBinder bind), bindRhs bind) | bind <- fieldLets]
                if all (isTrivial . bindRhs) fieldLets
                  then Just (foldr ExLet (substExpr values body) binds, focusOnTrivials fieldLets body)
                  else Just (foldr ExLet body (binds <> fieldLets), newBinders binder alternatives)
              else do
                -- A field that is not a cheap value is work, such as a
                -- call. A copy of it in the case binder and a copy in the
                -- field binder would do the work two times. Thus the case
                -- binder is the constructor applied to the field binders.
                caseBinds <- caseBinderBind False (map (ExVar . binderName) fieldBinders)
                Just (foldr ExLet body (binds <> fieldBinds <> caseBinds), newBinders binder alternatives)
  where
    -- 'Nothing' when the type of a field that needs a let is not known.
    -- Otherwise the binder of the let, or 'Nothing' inside for a field
    -- that building the application does not evaluate.
    evaluatedField field
      | constructorArgumentsReady (spEnv env) [Right field] = pure (Just Nothing)
      | Just ty <- exprType (spEnv env) field = do
          name <- freshLocal (Name "field" SortValue (OriginLocal (Unique 0)))
          pure (Just (Just (Binder name ty)))
      | otherwise = pure Nothing

-- | Whether a scrutinee names a top-level value, under casts and type
-- arguments. Each use of such a value shares its fields.
sharedValue :: Expr -> Bool
sharedValue expr =
  case collectSpine (fst (peelCasts expr)) of
    (ExVar name, args) -> all (either (const True) (const False)) args && not (isConstructorName name) && isTopName name
    _ -> False
  where
    isTopName name =
      case nameOrigin name of
        OriginTop {} -> True
        OriginLocal {} -> False

-- | View a simplified expression as a constructor application. A variable
-- that a known value or a known local binds is unfolded first. The
-- bindings that the unfolding needs come back with the application.
--
-- The casts on the expression and the casts on the unfolded body form
-- one stack, which is reduced before any cast is pushed: a cast by a
-- coercion and a cast by its symmetry cancel, wherever a variable stood
-- between them. A newtype constant is a constructor application under
-- the symmetric axiom, and its use under the axiom is then the bare
-- application.
knownConstructor :: Simpl -> Expr -> SimplM (Maybe ([Bind], Name, [Type], [Expr]))
knownConstructor env expr = do
  known <-
    case collectSpine core of
      (ExVar name, args)
        | isConstructorName name -> pure (Just ([], name, lefts args, rights args, []))
        | Just body <- Map.lookup name (scopedEntries (spLocals env)) -> unfold body args
        | Just body <- knownTop env name -> unfoldShared body args >>= countKnown
        | null args,
          Just rhs <- Map.lookup name (spLocalDictionaries env),
          (ExVar function, callArgs) <- collectSpine rhs,
          Just body <- knownTop env function ->
            unfoldShared body callArgs >>= countKnown
      _ -> pure Nothing
  pure $ do
    (binds, con, types, fields, innerCasts) <- known
    foldM (flip (pushCast (spEnv env))) (binds, con, types, fields) (reduceCasts (spEnv env) (innerCasts <> casts))
  where
    (core, casts) = peelCasts expr
    countKnown found = do
      when (isJust found) (modify' (\st -> st {ssKnownUsed = ssKnownUsed st + 1}))
      pure found
    unfold body args = do
      copy <- freshenExpr body
      pure (peel [] copy args)
    -- A top-level value shares its fields that are not cheap. Each such
    -- field becomes 'expensiveField' before the copy, so the copy does
    -- not hold the field, and no alternative takes it.
    --
    --
    -- A call that gives a value argument shares nothing: each evaluation
    -- of the call builds every field again. A dictionary function, such as
    -- the instance of 'Monad' for 'ReaderT r m', is such a call, and its
    -- fields are mostly method workers applied to the dictionaries. The
    -- copy of a call thus also takes a field that is a call of a top-level
    -- function with cheap arguments. The case then builds the field that
    -- it selects once, as the call built it.
    unfoldShared body args
      | isKnownConstructor (spArity (spFixed env)) body = unfold body args
      | otherwise =
          case cheapFieldsOnly (any isRight args) (spEnv env) body of
            Just cheap -> unfold cheap args
            Nothing -> pure Nothing
    cheapFieldsOnly call scope body =
      case body of
        ExTyLam binder inner -> ExTyLam binder <$> cheapFieldsOnly call (extendBinder scope binder) inner
        ExLam binder inner -> ExLam binder <$> cheapFieldsOnly call (extendBinder scope binder) inner
        ExCast inner coercion -> (`ExCast` coercion) <$> cheapFieldsOnly call scope inner
        _ -> do
          let (headExpr, conArgs) = collectSpine body
              field value
                | isSelectingValue (spArity (spFixed env)) value = Just value
                | call, isTopLevelCall value = Just value
                | otherwise = do
                    ty <- exprType scope value
                    -- An unlifted field must run before the constructor
                    -- returns, even when the alternative does not use it.
                    guard (isLiftedType scope ty)
                    Just expensiveField
          rebuildSpine headExpr <$> traverse (traverse field) conArgs
    peel binds body args =
      case (body, args) of
        (ExTyLam binder inner, Left ty : rest) -> peel binds (substTypeExpr (Map.singleton (binderName binder) ty) inner) rest
        (ExLam binder inner, Right argument : rest)
          | isTrivial argument -> peel binds (substExpr (Map.singleton (binderName binder) argument) inner) rest
          | otherwise -> peel (Bind binder argument : binds) inner rest
        (ExLam {}, []) -> Nothing
        (ExTyLam {}, []) -> Nothing
        (ExCast inner coercion, []) -> do
          (binds', con, types, fields, innerCasts) <- peel binds inner []
          Just (binds', con, types, fields, innerCasts <> [coercion])
        _ ->
          case collectSpine body of
            (ExVar con, conArgs)
              | isConstructorName con,
                null args ->
                  Just (reverse binds, con, lefts conArgs, rights conArgs, [])
            _ -> Nothing

-- | The field of a known newtype dictionary under the cast by the axiom of
-- its class. This is 'knownConstructor' for the dictionary of a class with
-- one method and no superclass. The dictionary is a known value, a local
-- dictionary of a known call, or a call of a known dictionary function.
-- Its body casts the field with the symmetry of the axiom, and the two
-- casts cancel. The copy takes the field only when the field is cheap, so
-- the selection does no work again.
knownNewtypeDictionary :: Simpl -> Expr -> Coercion -> SimplM (Maybe Expr)
knownNewtypeDictionary env expr coercion =
  case castChain coercion of
    CoAxiom axiom _ : _
      | "$ax$Dict$" `T.isPrefixOf` nameText axiom,
        (ExVar name, args) <- collectSpine expr ->
          case known name args of
            Just (body, callArgs) -> do
              copy <- freshenExpr body
              case peel [] copy callArgs of
                Just (binds, dictionary)
                  | cheap (any isRight callArgs) dictionary -> do
                      modify' (\st -> st {ssKnownUsed = ssKnownUsed st + 1})
                      pure (Just (foldr ExLet (ExCast dictionary coercion) binds))
                _ -> pure Nothing
            Nothing -> pure Nothing
    _ -> pure Nothing
  where
    known name args
      | Just body <- Map.lookup name (scopedEntries (spLocals env)) = Just (body, args)
      | Just body <- knownTop env name = Just (body, args)
      | null args,
        Just rhs <- Map.lookup name (spLocalDictionaries env),
        (ExVar function, callArgs) <- collectSpine rhs,
        Just body <- knownTop env function =
          Just (body, callArgs)
      | otherwise = Nothing
    -- The copy keeps the cast of the body, and the cast of the selection
    -- cancels it.
    peel binds body args =
      case (body, args) of
        (ExTyLam binder inner, Left ty : rest) -> peel binds (substTypeExpr (Map.singleton (binderName binder) ty) inner) rest
        (ExLam binder inner, Right argument : rest)
          | isTrivial argument -> peel binds (substExpr (Map.singleton (binderName binder) argument) inner) rest
          | otherwise -> peel (Bind binder argument : binds) inner rest
        (ExCast _ (CoSym (CoAxiom axiom _)), [])
          | "$ax$Dict$" `T.isPrefixOf` nameText axiom -> Just (reverse binds, body)
        _ -> Nothing
    cheap call (ExCast field _) =
      isCheapValue (spArity (spFixed env)) field || (call && isTopLevelCall field)
    cheap _ _ = False

-- | A call of a top-level function whose arguments are cheap values, such
-- as a method worker applied to a dictionary.
--
-- An argument can also select a field of an atom. A dictionary function
-- gives its superclass field the superclass of its argument in this form:
-- the instance of 'Monad' for @StateT s m@ builds its 'Applicative' field
-- from the 'Functor' that it selects out of the 'Monad' of @m@.
isTopLevelCall :: Expr -> Bool
isTopLevelCall expr =
  case collectSpine expr of
    (ExVar name, args@(_ : _)) ->
      not (isConstructorName name)
        && isTopLevelName name
        && all (either (const True) isFieldSelection) args
    _ -> False
  where
    isTopLevelName name =
      case nameOrigin name of
        OriginTop {} -> True
        _ -> False

-- | An atom, or a field of an atom that one-alternative cases select.
-- A copy of it does no work again: each case only reads a field of a
-- value that an update shares.
isFieldSelection :: Expr -> Bool
isFieldSelection expr =
  case expr of
    ExCase scrutinee Nothing (Alt (AltData _) [] _ rhs NE.:| []) -> isFieldSelection scrutinee && isFieldSelection rhs
    _ -> isTrivial expr

-- | A cheap value, under type abstractions and lets that select fields
-- of atoms. A method of a dictionary function can take this form: the
-- instance of 'Applicative' for @ReaderT r m@ selects 'pure' of @m@ and
-- then gives a lambda. A copy of the value repeats only the selections.
isSelectingValue :: Map Name Int -> Expr -> Bool
isSelectingValue arities expr =
  case expr of
    ExTyLam _ body -> isSelectingValue arities body
    ExLet (Bind _ rhs) body -> isFieldSelection rhs && isSelectingValue arities body
    _ -> isCheapValue arities expr

-- | The field that 'knownConstructor' gives in place of a field of a
-- top-level value that is not a cheap value. An alternative that uses it
-- is not selected, and a binding of it has no use.
expensiveField :: Expr
expensiveField = ExVar (Name "$expensive" SortValue (OriginLocal (Unique (-1))))

-- | Reduce a stack of casts, innermost first: a reflexive coercion casts
-- nothing, and a coercion next to its symmetry cancels it.
--
-- An axiom also cancels its symmetry at type arguments that are the same
-- types only after the reduction of type families. A cast to an @ST@ action
-- at @PrimState (ST s)@ and a cast back at @s@ are such a pair, and the
-- lambda between them must land on its argument.
reduceCasts :: TypeEnv -> [Coercion] -> [Coercion]
reduceCasts env = reverse . List.foldl' step [] . concatMap castChain
  where
    step stack coercion
      | isReflexiveCoercion coercion = stack
      | otherwise =
          case stack of
            top : rest
              | cancels top coercion -> rest
              | Just (axiom, lifted) <- throughDictionaryAxiom top coercion -> step (step rest axiom) lifted
            _ -> coercion : stack
    -- A coercion between two newtype dictionaries, then the axiom of the
    -- class, is the axiom at the left types, then the type of the method
    -- lifted over the argument coercions. The axiom can then cancel the
    -- cast that built the dictionary. A dictionary that a newtype derives
    -- is such a cast, and the selection of its method then gives the
    -- method of the representation type under a cast.
    throughDictionaryAxiom (CoTyConApp tyCon arguments) (CoAxiom name _)
      | "$ax$Dict$" `T.isPrefixOf` nameText name = do
          declaration <- Map.lookup name (teAxioms env)
          let binders = axiomBinders declaration
          (TyCon lhsHead, lhsArgs) <- Just (typeSpine (axiomLeft declaration))
          guard (lhsHead == tyCon)
          guard (lhsArgs == map (TyVar . binderName) binders)
          guard (length binders == length arguments)
          leftTypes <- mapM (fmap fst . coercionEndpoints env) arguments
          lifted <- liftCoercion env (Map.fromList (zip (map binderName binders) arguments)) (axiomRight declaration)
          Just (CoAxiom name leftTypes, lifted)
    throughDictionaryAxiom _ _ = Nothing
    cancels left right = left == CoSym right || right == CoSym left || axiomPair left right || axiomPair right left
    axiomPair left right =
      case (left, right) of
        (CoSym (CoAxiom name types), CoAxiom name' types') ->
          name == name' && length types == length types' && and (zipWith (sameType env) types types')
        _ -> False

-- | Push a cast on a constructor application into the application.
--
-- A coercion between two applications of one type constructor carries a
-- coercion for each of its arguments, so the same constructor stands at
-- the right-hand arguments once each field carries the coercion that the
-- argument coercions lift its type to. The rule needs the constructor to
-- be a plain one of that type constructor: a constructor with an
-- existential or a refined result type keeps its cast.
pushCast :: TypeEnv -> Coercion -> ([Bind], Name, [Type], [Expr]) -> Maybe ([Bind], Name, [Type], [Expr])
pushCast env coercion (binds, con, types, fields) = do
  (tyCon, argumentCoercions) <- case coercion of
    CoTyConApp name arguments -> Just (name, arguments)
    _ -> Nothing
  conType <- lookupHeaderType env con
  let (binders, fieldTypes, result) = splitConstructorType env conType
      (resultHead, resultArgs) = typeSpine (reduceType env result)
  guard (resultHead == TyCon tyCon)
  guard (resultArgs == map (TyVar . binderName) binders)
  guard (length binders == length types)
  guard (length binders == length argumentCoercions)
  guard (length fieldTypes == length fields)
  types' <- mapM (fmap snd . coercionEndpoints env) argumentCoercions
  let subst = Map.fromList (zip (map binderName binders) argumentCoercions)
  fieldCoercions <- mapM (liftCoercion env subst) fieldTypes
  Just (binds, con, types', zipWith cast fields fieldCoercions)
  where
    cast field _ | field == expensiveField = expensiveField
    cast field fieldCoercion =
      case fieldCoercion of
        CoRefl _ -> field
        _ -> ExCast field fieldCoercion

-- | The coercion that a substitution of coercions for type variables
-- lifts a type to. A type that the substitution does not touch lifts to
-- reflexivity.
--
-- A shape that has no coercion form has no lifting, and neither has one
-- that would put a representational coercion where the form takes a
-- nominal one. An application is such a form, so a class whose fields
-- are not all function types keeps its cast until the lint reads the
-- roles of a type constructor instead of asking every argument of a
-- 'CoTyConApp' to be nominal.
--
-- The application of a type constructor lifts as a whole. A kind argument
-- can change, as in the lifting of @P \@k f@ to @P \@Type Maybe@. The two
-- sides of the partial application @P \@k@ then have different kinds, and
-- 'CoApp' does not accept them.
liftCoercion :: TypeEnv -> Map Name Coercion -> Type -> Maybe Coercion
liftCoercion env subst ty
  | Set.disjoint (typeVariables ty) (Map.keysSet subst) = Just (CoRefl ty)
  | otherwise =
      case ty of
        TyVar name -> Map.lookup name subst
        TyApp {}
          | (TyCon name, arguments) <- typeSpine ty -> do
              arguments' <- mapM (liftCoercion env subst) arguments
              guard (all (isNominalCoercion env) arguments')
              Just (CoTyConApp name arguments')
        TyApp function argument -> do
          function' <- liftCoercion env subst function
          argument' <- liftCoercion env subst argument
          if isNominalCoercion env function' && isNominalCoercion env argument'
            then Just (CoApp function' argument')
            else Nothing
        TyFun rep1 rep2 argument result
          | Set.disjoint (typeVariables rep1 <> typeVariables rep2) (Map.keysSet subst) ->
              CoFun <$> liftCoercion env subst argument <*> liftCoercion env subst result
        _ -> Nothing

-- | Whether a coercion proves a nominal equality: the forms that take a
-- nominal argument accept only such a coercion.
isNominalCoercion :: TypeEnv -> Coercion -> Bool
isNominalCoercion env coercion =
  case coercion of
    CoVar _ -> True
    CoRefl _ -> True
    CoSym inner -> isNominalCoercion env inner
    CoTrans left right -> isNominalCoercion env left && isNominalCoercion env right
    CoApp function argument -> isNominalCoercion env function && isNominalCoercion env argument
    CoNth _ inner -> isNominalCoercion env inner
    CoLeft inner -> isNominalCoercion env inner
    CoRight inner -> isNominalCoercion env inner
    CoKind inner -> isNominalCoercion env inner
    CoFun domain range -> isNominalCoercion env domain && isNominalCoercion env range
    CoForAll _ body -> isNominalCoercion env body
    CoTyConApp _ arguments -> all (isNominalCoercion env) arguments
    CoAxiom name _ ->
      case Map.lookup name (teAxioms env) of
        Just declaration -> axiomRole declaration == Nominal
        Nothing -> False

-- | The universal binders, the field types, and the result type of the
-- header type of a constructor.
splitConstructorType :: TypeEnv -> Type -> ([Binder], [Type], Type)
splitConstructorType env ty =
  case ty of
    TyForAll binder body ->
      let (binders, fields, result) = splitConstructorType env body
       in (binder : binders, fields, result)
    TyFun _ _ argument body ->
      let (binders, fields, result) = splitConstructorType env body
       in (binders, argument : fields, result)
    _ ->
      let reduced = reduceType env ty
       in if reduced == ty then ([], [], ty) else splitConstructorType env reduced

-- | The head of a type application and its arguments, outermost last.
typeSpine :: Type -> (Type, [Type])
typeSpine ty =
  case ty of
    TyApp function argument -> let (headType, args) = typeSpine function in (headType, args <> [argument])
    _ -> (ty, [])

-- | The types of the existential binders of a constructor application: the
-- type arguments that the result type of the constructor does not fix.
existentialTypes :: TypeEnv -> Name -> [Type] -> Maybe [Type]
existentialTypes env con types = do
  conType <- lookupHeaderType env con
  let (foralls, result) = splitForAlls env conType
      free = typeVariables result
  if length foralls /= length types
    then Nothing
    else Just [ty | (binder, ty) <- zip foralls types, binderName binder `Set.notMember` free]

splitForAlls :: TypeEnv -> Type -> ([Binder], Type)
splitForAlls env ty =
  case ty of
    TyForAll binder body ->
      let (binders, result) = splitForAlls env body
       in (binder : binders, result)
    TyFun _ _ _ body -> splitForAlls env body
    _ ->
      let reduced = reduceType env ty
       in if reduced == ty then ([], ty) else splitForAlls env reduced

typeVariables :: Type -> Set Name
typeVariables ty =
  case ty of
    TyVar name -> Set.singleton name
    TyCon {} -> Set.empty
    TyLit {} -> Set.empty
    TyApp function argument -> typeVariables function <> typeVariables argument
    TyFun r1 r2 argument result -> Set.unions (map typeVariables [r1, r2, argument, result])
    TyForAll binder body -> Set.delete (binderName binder) (typeVariables body) <> typeVariables (binderType binder)
    TyExists binder body -> Set.delete (binderName binder) (typeVariables body) <> typeVariables (binderType binder)
    TyEq left right -> typeVariables left <> typeVariables right

-- | An expression that costs nothing to copy.
isTrivial :: Expr -> Bool
isTrivial expr =
  case expr of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExTyApp body _ -> isTrivial body
    -- A type abstraction runs no code: an instance method that names a
    -- function at its own types, @Λa Λb. bindIO @a @b@, is an alias of
    -- that function.
    ExTyLam _ body -> isTrivial body
    ExCast body _ -> isTrivial body
    ExPack _ _ payload -> isTrivial payload
    -- A coercion between two lifted types is the same pointer, as a cast
    -- is. Thus @sentinel = unsafeCoerce# ref@ is an alias of @ref@, and
    -- @reallyUnsafePtrEquality#@ can see a thunk for it.
    ExForeignCall {} -> maybe False isTrivial (liftedCoercionOperand expr)
    _ -> False

-- | Push a cast on the head of an application spine into the arguments
-- the spine gives it:
--
-- @(f ▷ fun-co g h) x@ becomes @(f (x ▷ sym g)) ▷ h@.
--
-- The two are the same program, because a cast is erased in the lowered
-- code. What the rewrite changes is what the call site sees: a method of
-- a newtype-derived instance reaches its use under one cast for each
-- newtype between the two types, and every such use hides a plain call
-- of a small known function behind a head that is not a variable.
-- 'simplifyApp' inlines only a variable head, so without this rewrite
-- none of those calls is ever a candidate.
--
-- Only a value argument moves. A coercion between two quantified types
-- has no form in 'Coercion', so a type application keeps its cast.
--
-- 'Nothing' means no cast moved, so the caller does not walk the spine
-- again.
pushHeadCasts :: Expr -> Maybe Expr
pushHeadCasts expr =
  case spineHead expr of
    ExCast body coercion -> push body coercion (snd (collectSpine expr))
    _ -> Nothing
  where
    -- Move one value argument under the cast, and then as many more as
    -- the coercion that is left allows.
    push body coercion args =
      case (funCoercion coercion, args) of
        (Just (argCo, resultCo), Right argument : rest) ->
          let applied = ExApp body (mkCoercionCast argument (coSym argCo))
           in Just (fromMaybe (rebuildSpine (mkCoercionCast applied resultCo) rest) (push applied resultCo rest))
        -- A composed coercion whose last part is a function coercion
        -- moves the argument under that part, and the earlier parts stay
        -- on the head.
        (Nothing, Right _ : _)
          | chain@(_ : _ : _) <- castChain coercion,
            Just _ <- funCoercion (last chain) ->
              push (castByChain body (init chain)) (last chain) args
        _ -> Nothing

-- | Push an @unsafeCoerce#@ between two function types on the head of an
-- application spine into the argument and the result:
--
-- @(unsafeCoerce# f) x@ becomes @unsafeCoerce# (f (unsafeCoerce# x))@.
--
-- The @primitive@ package runs an @IO@ action as an @ST@ action in this
-- form: @unsafePrimToPrim@ coerces the function of the action from
-- @State# RealWorld@ to @State# s@. After the rewrite, a lambda under
-- the coercion lands on its argument, so the action runs inline and its
-- result tuple is not built.
--
-- An @unsafeCoerce#@ to a lifted type evaluates its argument. The
-- rewrite thus coerces the argument only when it is unlifted. A lifted
-- argument must have the same type on the two sides.
pushHeadCoercion :: TypeEnv -> Expr -> Maybe Expr
pushHeadCoercion env expr = do
  ExForeignCall {} <- Just (spineHead expr)
  (ExForeignCall call [sourceRep, targetRep, source, target] [function], Right argument : rest) <- Just (collectSpine expr)
  guard (isUnsafeCoerce call && sameType env sourceRep targetRep)
  (sourceArgumentRep, sourceResultRep, sourceArgument, sourceResult) <- viewFun env source
  (targetArgumentRep, targetResultRep, targetArgument, targetResult) <- viewFun env target
  guard (sameType env sourceArgumentRep targetArgumentRep && sameType env sourceResultRep targetResultRep)
  argument' <- coerceUnlifted env call sourceArgumentRep sourceArgument targetArgument argument
  let result = ExApp function argument'
      coerced
        | sameType env sourceResult targetResult = result
        | otherwise = ExForeignCall call [sourceResultRep, targetResultRep, sourceResult, targetResult] [result]
  Just (rebuildSpine coerced rest)

-- | Rewrite an @unsafeCoerce#@ by the value that it coerces. A coercion
-- to the same type is its argument. A coercion of an unboxed tuple
-- between two tuple types of the same representations is the tuple of
-- the coerced fields, so that a case on the tuple selects its fields.
-- Each lifted field must have the same type on the two sides, because a
-- coercion of a lifted field would evaluate it.
coerceValue :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
coerceValue env call types arguments = do
  guard (isUnsafeCoerce call)
  [sourceRep, targetRep, source, target] <- Just types
  [value] <- Just arguments
  guard (sameType env sourceRep targetRep)
  if sameType env source target
    then Just value
    else do
      (ExVar con, args) <- Just (collectSpine value)
      (_, arity) <- unboxedTupleArity con
      (TyCon sourceCon, sourceArgs) <- Just (typeSpine (reduceType env source))
      (TyCon targetCon, targetArgs) <- Just (typeSpine (reduceType env target))
      guard (fmap snd (unboxedTupleArity sourceCon) == Just arity && fmap snd (unboxedTupleArity targetCon) == Just arity)
      guard (length sourceArgs == 2 * arity && length targetArgs == 2 * arity)
      guard (length args == 3 * arity && all isLeft (take (2 * arity) args))
      let reps = take arity sourceArgs
          fields = rights (drop (2 * arity) args)
      guard (length fields == arity && and (zipWith (sameType env) reps (take arity targetArgs)))
      fields' <- sequence (List.zipWith4 (coerceUnlifted env call) reps (drop arity targetArgs) (drop arity sourceArgs) fields)
      Just (rebuildSpine (ExVar con) (map Left targetArgs <> map Right fields'))

-- | Coerce an expression of a representation from one type to another.
-- The same type needs no coercion. 'Nothing' means that the
-- representation is lifted, where a coercion would evaluate the
-- expression.
coerceUnlifted :: TypeEnv -> ForeignCall -> Type -> Type -> Type -> Expr -> Maybe Expr
coerceUnlifted env call rep target source expr
  | sameType env source target = Just expr
  | isLiftedRepresentation env rep = Nothing
  | otherwise = Just (ExForeignCall call [rep, rep, source, target] [expr])

isUnsafeCoerce :: ForeignCall -> Bool
isUnsafeCoerce call = foreignCallConvention call == Prim && nameText (foreignCallName call) == "unsafeCoerce#"

-- | Whether two types are the same after the reduction of synonyms and
-- type families.
sameType :: TypeEnv -> Type -> Type -> Bool
sameType env left right = left == right || reduceType env left == reduceType env right

-- | View a coercion between two function types as the coercion of its
-- argument and the coercion of its result. A symmetric coercion of a
-- function coercion is the two symmetric coercions.
funCoercion :: Coercion -> Maybe (Coercion, Coercion)
funCoercion coercion =
  case coercion of
    CoFun argCo resultCo -> Just (argCo, resultCo)
    CoSym (CoFun argCo resultCo) -> Just (coSym argCo, coSym resultCo)
    CoTrans left right -> do
      (leftArg, leftResult) <- funCoercion left
      (rightArg, rightResult) <- funCoercion right
      Just (CoTrans leftArg rightArg, CoTrans leftResult rightResult)
    CoSym (CoTrans left right) -> funCoercion (CoTrans (coSym right) (coSym left))
    _ -> Nothing

-- | The symmetric coercion. Two symmetries cancel, and reflexivity is its
-- own symmetry. The symmetry of a composition is the composition of the
-- symmetries in the opposite order.
coSym :: Coercion -> Coercion
coSym coercion =
  case coercion of
    CoSym inner -> inner
    CoRefl ty -> CoRefl ty
    CoTrans left right -> CoTrans (coSym right) (coSym left)
    _ -> CoSym coercion

-- | Cast an unsimplified expression. A reflexive coercion casts nothing.
mkCoercionCast :: Expr -> Coercion -> Expr
mkCoercionCast body coercion
  | isReflexiveCoercion coercion = body
  | otherwise = ExCast body coercion

rebuildSpine :: Expr -> [Arg] -> Expr
rebuildSpine = List.foldl' apply
  where
    apply function arg =
      case arg of
        Left ty -> ExTyApp function ty
        Right argument -> ExApp function argument

-- * Cases on primitive values

-- | Build a case from simplified parts. Merge a default alternative that
-- tests the outer case binder or repeats a safe scrutinee.
-- A variable or a pure primitive call with trivial arguments gives the same value again.
-- The case binder holds the evaluated value even when the scrutinee is a call.
-- Remove inner alternatives that the outer case already covers.
mkCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> Expr
mkCase env scrutinee binder originalAlternatives
  | rebuildsScrutinee env scrutinee binder alternatives = scrutinee
  -- The merge of equal alternatives can leave a three-way comparison that
  -- only tells equal from not equal. See 'threeWayEqualityCase'.
  | Just remaining <- NE.nonEmpty alternatives,
    Just (ExCase equality equalityBinder equalityAlternatives) <- threeWayEqualityCase scrutinee binder remaining =
      fromMaybe
        (ExCase equality equalityBinder equalityAlternatives)
        (literalEqualityCase env equality equalityBinder equalityAlternatives)
  | otherwise = mkCaseAlternatives env scrutinee binder originalAlternatives alternatives
  where
    alternatives = mergeEqualAlternatives env (normalizeCaseAlternatives env binder (NE.toList originalAlternatives))

-- | Whether each alternative of a case gives back the value that it
-- matched: the case binder, or the constructor of the alternative applied
-- to the fields that it binds. Such a case is its scrutinee, for example
-- @case z of {False -> False; True -> True}@. Both are undefined when the
-- scrutinee is, and both are the same value otherwise.
--
-- The type arguments of a rebuilt constructor must be the type arguments
-- of the scrutinee type, because a constructor with a phantom parameter
-- can change the type. The arguments of an unboxed sum follow from the
-- payload types of all its alternatives. An alternative that binds an
-- existential type keeps the case.
--
-- The payload of an alternative of an unboxed sum can be an unboxed
-- tuple. An alternative that takes the tuple apart and builds it again
-- gives back the payload. The empty unboxed tuple is the only value of its
-- type.
rebuildsScrutinee :: TypeEnv -> Expr -> Maybe Binder -> [Alt] -> Bool
rebuildsScrutinee env scrutinee binder alternatives =
  not (null alternatives) && all rebuilds alternatives
  where
    returnsBinder rhs = case (rhs, binder) of
      (ExVar returned, Just named) -> returned == binderName named
      _ -> False
    scrutineeArguments =
      snd . typeSpine . reduceType env
        <$> case (binder, scrutinee) of
          (Just named, _) -> Just (binderType named)
          (Nothing, ExVar name) -> Map.lookup name (teBinders env)
          _ -> Nothing
    rebuilds alternative
      | returnsBinder (altRhs alternative) = null (altTypeBinders alternative)
      | otherwise =
          case altCon alternative of
            AltData con
              | null (altTypeBinders alternative),
                (ExVar rebuilt, spine) <- collectSpine (altRhs alternative),
                rebuilt == con,
                rights spine == map (ExVar . binderName) (altBinders alternative) ->
                  null (lefts spine) || (map (reduceType env) <$> scrutineeArguments) == Just (map (reduceType env) (lefts spine)) || coversSum con
              | [payload] <- altBinders alternative,
                coversSum con ->
                  rebuildsPayload con payload (altRhs alternative)
            _ -> False
    -- Whether the alternatives are all the constructors of an unboxed sum.
    coversSum con =
      case Map.lookup con (teConRepresentations env) of
        Just (UnboxedSumConstructor _ arity) -> length alternatives == arity
        _ -> False
    rebuildsPayload con payload rhs =
      case rhs of
        ExCase (ExVar taken) Nothing (Alt (AltData tupleCon) [] fields inner NE.:| [])
          | taken == binderName payload,
            Just value <- payloadOf con inner,
            (ExVar rebuilt, spine) <- collectSpine value ->
              rebuilt == tupleCon && rights spine == map (ExVar . binderName) fields
        _
          | Just (ExVar value) <- payloadOf con rhs ->
              value == binderName payload || (isEmptyTuple value && maybe False isEmptyTuple (typeHead (reduceType env (binderType payload))))
        _ -> False
    -- The constructor and the type of the empty unboxed tuple.
    isEmptyTuple name = name == wiredGhcTypes (tePrimPackage env) "Tuple0#" (nameSort name)
    payloadOf con expr =
      case collectSpine expr of
        (ExVar rebuilt, spine) | rebuilt == con, [value] <- rights spine -> Just value
        _ -> Nothing

-- | 'mkCase' for a case that is not its scrutinee.
mkCaseAlternatives :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> [Alt] -> Expr
mkCaseAlternatives env scrutinee binder originalAlternatives alternatives =
  case List.partition ((== AltDefault) . altCon) alternatives of
    -- See 'rebuildCase'.
    ([Alt AltDefault [] [] rhs], [])
      | all ((`unused` rhs) . binderName) binder,
        discardableScrutinee env scrutinee ->
          rhs
    -- A case that returns its own binder is its scrutinee: both are
    -- undefined when the scrutinee is, and both are its value otherwise. A
    -- call in the scrutinee then stays a tail call.
    ([Alt AltDefault [] [] (ExVar returned)], [])
      | Just named <- binder,
        returned == binderName named ->
          scrutinee
    -- A match on an unboxed tuple that builds the same tuple again from
    -- its binders is its scrutinee too. The type arguments of an unboxed
    -- tuple follow from the types of its components, so the two tuples
    -- have the same type.
    ([], [Alt (AltData con) [] binders@(_ : _) rhs])
      | Map.lookup con (teConRepresentations env) == Just UnboxedTupleConstructor,
        (ExVar rebuilt, spine) <- collectSpine rhs,
        rebuilt == con,
        rights spine == map (ExVar . binderName) binders ->
          scrutinee
    -- An unlifted let evaluates its right-hand side at the same point.
    -- Keep a case when the runtime representation is not known.
    ([Alt AltDefault [] [] rhs], [])
      | Just named <- binder,
        Just representation <- reduceType env <$> repOf env (binderType named),
        Just constructor <- typeHead representation,
        nameSort constructor == SortDataConstructor,
        Set.null (typeVariables representation),
        isStrictBinder env named ->
          ExLet (Bind named scrutinee) rhs
    ([defaultAlt], others)
      | ExCase inner innerBinder (NE.toList -> innerAlternatives) <- altRhs defaultAlt,
        Just inner == (ExVar . binderName <$> binder)
          || (inner == scrutinee && (isTrivial scrutinee || isPurePrimitiveCall env scrutinee)) ->
          let renamed = substExpr (foldMap (\named -> Map.singleton (binderName named) (maybe scrutinee (ExVar . binderName) binder)) innerBinder)
              covered = Set.fromList (map altCon others)
              continued =
                [ alternative {altRhs = renamed (altRhs alternative)}
                | alternative <- innerAlternatives,
                  altCon alternative `Set.notMember` covered
                ]
              (innerDefaults, innerOthers) = List.partition ((== AltDefault) . altCon) continued
           in rebuildCase env scrutinee binder originalAlternatives (normalizeCaseAlternatives env binder (others <> innerOthers <> innerDefaults))
    _ -> rebuildCase env scrutinee binder originalAlternatives alternatives

-- | Recover a result type only when no alternative remains.
-- If recovery fails, preserve the original case for the lint pass.
--
-- Alternatives with the same right-hand side become one default
-- alternative (see 'mergeEqualAlternatives'). When only a default
-- alternative remains, its right-hand side does not use the case binder,
-- and the scrutinee is an unlifted value that cannot fail and has no
-- effect, the case is its right-hand side.
rebuildCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> [Alt] -> Expr
rebuildCase env scrutinee binder originalAlternatives unmerged =
  case NE.nonEmpty alternatives of
    Just (Alt AltDefault [] [] rhs NE.:| [])
      | all ((`unused` rhs) . binderName) binder,
        discardableScrutinee env scrutinee ->
          rhs
    Just remaining -> ExCase scrutinee binder remaining
    Nothing ->
      case caseResultType env binder originalAlternatives of
        Just resultType -> ExAbsurd scrutinee resultType
        Nothing -> ExCase scrutinee binder originalAlternatives
  where
    alternatives = mergeEqualAlternatives env unmerged

-- | Whether a scrutinee can go away when no alternative uses its value: an
-- unlifted variable or literal, or a primitive call that is safe to run
-- early, so that it cannot fail and has no effect. A lifted variable can
-- be a thunk that does not terminate, so it stays.
discardableScrutinee :: TypeEnv -> Expr -> Bool
discardableScrutinee env scrutinee =
  case scrutinee of
    ExLit {} -> True
    ExVar {} -> isLiftedExpr env scrutinee == Just False
    _ -> isJust (safePrimitiveCall env scrutinee)

-- | Merge the alternatives of a case that have the same right-hand side,
-- up to the names of its binders, into one default alternative. An
-- alternative can merge only when its right-hand side uses none of its
-- own binders, because a default alternative binds no field. The
-- right-hand side can still use the case binder.
--
-- When the case has a default alternative, each alternative with the same
-- right-hand side as the default goes away: the default selects the same
-- code for it. When the case has no default alternative, the largest
-- group of two or more equal alternatives becomes the default:
--
-- > case x of { 0# -> a; _ -> a }               ==>  case x of { _ -> a }
-- > case i of { IP m -> a; IN m -> a; IS v -> b }  ==>  case i of { IS v -> b; _ -> a }
mergeEqualAlternatives :: TypeEnv -> [Alt] -> [Alt]
mergeEqualAlternatives env alternatives =
  case List.partition ((== AltDefault) . altCon) alternatives of
    _ | [_] <- alternatives -> alternatives
    ([defaultAlt], others)
      | any (sameAs (altRhs defaultAlt)) others ->
          filter (not . sameAs (altRhs defaultAlt)) others <> [defaultAlt]
    ([], _)
      | length alternatives <= mergeAlternativeLimit,
        group@(leader : _ : _) <- largestGroup ->
          [alternative | alternative <- alternatives, altCon alternative `notElem` map altCon group]
            <> [Alt AltDefault [] [] (altRhs leader)]
      -- A case with many alternatives, such as a derived method of an
      -- enumeration, groups the right-hand sides that are equal as
      -- expressions. A map finds the groups without a comparison of each
      -- pair.
      | length alternatives > mergeAlternativeLimit,
        group@(leader : _ : _) <- largestEqualGroup ->
          let merged = Set.fromList (map altCon group)
           in [alternative | alternative <- alternatives, altCon alternative `Set.notMember` merged]
                <> [Alt AltDefault [] [] (altRhs leader)]
    _ -> alternatives
  where
    mergeable alternative =
      null (altTypeBinders alternative)
        && uniformAlternative env alternative
        && all ((`unused` altRhs alternative) . binderName) (altBinders alternative)
    -- The test of the right-hand side is cheaper, so it comes first.
    sameAs rhs alternative = alphaEquivalent (altRhs alternative) rhs && mergeable alternative
    -- The groups of equal mergeable alternatives, in the order of their
    -- first members. An alternative that is equal to no other cannot be in
    -- a group of two, so the walks of 'mergeable' skip it.
    largestGroup =
      List.foldl'
        (\best group -> if length group > length best then group else best)
        []
        (map snd (List.sortOn fst mergeableGroups))
    mergeableGroups =
      [ (firstIndex, map snd members)
      | equal@(_ : _ : _) <- groups (zip [0 :: Int ..] alternatives),
        members@((firstIndex, _) : _) <- [filter (mergeable . snd) equal]
      ]
    largestEqualGroup =
      List.foldl'
        (\best group -> if length group > length best then group else best)
        []
        [ map snd (List.sortOn fst members)
        | members@(_ : _ : _) <-
            Map.elems
              ( Map.fromListWith
                  (<>)
                  [(altRhs alternative, [(index, alternative)]) | (index, alternative) <- zip [0 :: Int ..] alternatives, mergeable alternative]
              )
        ]
    groups candidates =
      case candidates of
        [] -> []
        leader : rest ->
          let (same, different) = List.partition (alphaEquivalent (altRhs (snd leader)) . altRhs . snd) rest
           in (leader : same) : groups different

-- | Rewrite a case on a comparison of a value with a literal into a case
-- on the value: @case x ==# 3# of { 1# -> a; _ -> b }@ is
-- @case x of { 3# -> a; _ -> b }@. The case binder of the comparison
-- stands for the literal each alternative selects. The value is then the
-- scrutinee of a case that a later case on the same value merges into.
literalEqualityCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Expr
literalEqualityCase env scrutinee binder alternatives = do
  (call, arguments) <- case scrutinee of
    ExForeignCall call [] arguments | foreignCallConvention call == Prim -> Just (call, arguments)
    _ -> Nothing
  negated <- List.lookup (nameText (foreignCallName call)) literalEqualities
  (argumentTypes, resultType') <- foreignSignature env (foreignCallType call)
  resultRep <- reduceType env <$> repOf env resultType'
  (compared, comparedType, literal) <-
    case (arguments, argumentTypes) of
      ([ExLit literal _, other], [_, ty]) -> Just (other, ty, literal)
      ([other, ExLit literal _], [ty, _]) -> Just (other, ty, literal)
      _ -> Nothing
  let select value = do
        alternative <-
          List.find (matchesLiteral (LitInt resultRep value) . altCon) alternatives
            <|> List.find ((== AltDefault) . altCon) alternatives
        Just (substExpr (foldMap (\named -> Map.singleton (binderName named) (ExLit (LitInt resultRep value) resultType')) binder) (altRhs alternative))
  hit <- select (if negated then 0 else 1)
  miss <- select (if negated then 1 else 0)
  Just
    ( mkCase
        env
        compared
        ((\named -> named {binderType = comparedType}) <$> binder)
        (Alt (AltLit literal) [] [] hit NE.:| [Alt AltDefault [] [] miss])
    )

-- | The primitive comparisons of a value with a literal, and whether each
-- gives one when the two differ.
literalEqualities :: [(Text, Bool)]
literalEqualities =
  [ ("==#", False),
    ("/=#", True),
    ("eqChar#", False),
    ("neChar#", True),
    ("eqWord#", False),
    ("neWord#", True)
  ]

-- | A comparison call whose result the comparisons around it decide, as
-- that result. See "Aihc.Fc.Facts".
decidedComparison :: Simpl -> Expr -> Maybe Expr
decidedComparison env expr =
  case expr of
    ExForeignCall call _ _ -> do
      value <- decideComparison (spFacts env) expr
      (_, resultType) <- foreignSignature (spEnv env) (foreignCallType call)
      resultRep <- reduceType (spEnv env) <$> repOf (spEnv env) resultType
      Just (ExLit (LitInt resultRep value) resultType)
    _ -> Nothing

matchesLiteral :: Literal -> AltCon -> Bool
matchesLiteral literal con =
  case (con, literal) of
    (AltLit (LitInt _ left), LitInt _ right) -> left == right
    (AltLit (LitChar _ left), LitChar _ right) -> left == right
    (AltLit (LitAddr _ left), LitAddr _ right) -> left == right
    _ -> False

-- | Move a let, or a case of one alternative, out of an argument of a
-- primitive call: @f# a (case s of K x -> e)@ is
-- @case s of K x -> f# a e@. The call evaluates an unlifted argument
-- before it runs, so the let or the case runs at the same point in both
-- forms when every argument before it is trivial. The move repeats on
-- the lets and cases inside the moved one.
--
-- In the alternative, a later case on the same scrutinee selects its
-- fields. The read of a word from a byte string, such as @word32be@,
-- reads each byte in an argument of a primitive call. After the move, it
-- evaluates the string once instead of once for each byte.
--
-- A case of more alternatives stays where it is, because the call would
-- be copied into each alternative. The moved expression gets fresh
-- binders, so that they capture no name of the other arguments.
floatPrimitiveArgument :: Simpl -> ForeignCall -> [Type] -> [Expr] -> SimplM (Maybe Expr)
floatPrimitiveArgument env call types arguments
  | foreignCallConvention call /= Prim = pure Nothing
  | otherwise =
      case (primitiveSignature (spEnv env) call types, span isTrivial arguments) of
        (Just (argumentTypes, _), (before, argument : after))
          | length argumentTypes == length arguments,
            isUnliftedArgument (spEnv env) (argumentTypes !! length before),
            movable argument -> do
              argument' <- freshenExpr argument
              pure (Just (float before after argument'))
        _ -> pure Nothing
  where
    movable expr =
      case expr of
        ExCase _ _ (NE.toList -> [_]) -> True
        ExLet {} -> True
        _ -> False
    float before after expr =
      case expr of
        ExCase scrutinee binder (NE.toList -> [alternative]) ->
          ExCase scrutinee binder (alternative {altRhs = float before after (altRhs alternative)} NE.:| [])
        ExLet bind body -> ExLet bind (float before after body)
        -- A coercion of a tuple reaches the tuple at the tail, see
        -- 'coerceValue'.
        _ ->
          let arguments' = before <> (expr : after)
           in fromMaybe (ExForeignCall call types arguments') (coerceValue (spEnv env) call types arguments')

-- | The argument types and the result type of a primitive call at its
-- type arguments.
primitiveSignature :: TypeEnv -> ForeignCall -> [Type] -> Maybe ([Type], Type)
primitiveSignature env call types = foldM instantiate (foreignCallType call) types >>= foreignSignature env
  where
    instantiate ty argument = do
      (binder, body) <- viewForAll env ty
      Just (substType (binderName binder) argument body)

-- | The argument types and the result type of a foreign type without
-- binders.
foreignSignature :: TypeEnv -> Type -> Maybe ([Type], Type)
foreignSignature env ty =
  case viewFun env ty of
    Just (_, _, argument, result) -> do
      (arguments, final) <- foreignSignature env result
      Just (argument : arguments, final)
    Nothing
      | Just _ <- viewForAll env ty -> Nothing
      | otherwise -> Just ([], ty)

-- | A primitive call that a binder may stand for at every later use: its
-- arguments are trivial, so it reads only values, and its type mentions
-- no state token, so it neither performs an effect nor depends on one.
isPurePrimitiveCall :: TypeEnv -> Expr -> Bool
isPurePrimitiveCall env expr =
  case expr of
    ExForeignCall call types arguments ->
      foreignCallConvention call == Prim
        && null types
        && all isTrivial arguments
        && case foreignSignature env (foreignCallType call) of
          Just (argumentTypes, resultType) -> not (any (mentionsState env) (resultType : argumentTypes))
          Nothing -> False
    _ -> False

-- | The call that makes the state token. Every call gives the same token
-- of no width, so a binder of one call stands for every later call.
isStateToken :: Expr -> Bool
isStateToken expr =
  case expr of
    ExForeignCall call [] [] -> foreignCallConvention call == Prim && nameText (foreignCallName call) == "realWorld#"
    _ -> False

-- | Whether a type mentions a state token or a mutable or address type.
mentionsState :: TypeEnv -> Type -> Bool
mentionsState env ty =
  case typeSpine (reduceType env ty) of
    (TyCon name, args) -> nameText name `elem` ["State#", "MutVar#", "MVar#", "TVar#", "MutableArray#", "MutableByteArray#", "SmallMutableArray#", "MutableArrayArray#", "Weak#", "StablePtr#", "StableName#", "ThreadId#", "BCO", "Addr#"] || any (mentionsState env) args
    (_, args) -> any (mentionsState env) args

-- * Primitive calls in lazy constructor applications

-- | Bind the safe primitive calls in a constructor application to strict
-- lets outside it. The application is in a lazy position, and lowering
-- makes a thunk of a constructor application that has an unlifted operand
-- that is not a value. With the calls bound, it stores the value. The
-- walk goes into the lifted constructor applications among the arguments,
-- which are lazy too, and into nothing else, so every free variable of a
-- call is in scope outside the application.
--
-- A safe call cannot fail and does little work, so it can run when the
-- application is made instead of when it is evaluated.
bindLazyPrimitives :: Simpl -> Expr -> SimplM ([Bind], Expr)
bindLazyPrimitives env expr
  | hasLazyPrimitive (spEnv env) expr,
    (ExVar con, args) <- collectSpine expr = do
      bound <- mapM argument args
      pure (concatMap fst bound, rebuildSpine (ExVar con) (map snd bound))
  | otherwise = pure ([], expr)
  where
    argument arg =
      case arg of
        Left ty -> pure ([], Left ty)
        Right value
          | Just ty <- safePrimitiveCall (spEnv env) value -> do
              name <- freshLocal (Name "argument" SortValue (OriginLocal (Unique 0)))
              pure ([Bind (Binder name ty) value], Right (ExVar name))
          | otherwise -> fmap Right <$> bindLazyPrimitives env value

-- | The head of a call with the local partial application in it in place
-- of its binder: the binder under casts, applications and type
-- applications.
localPartialHead :: Simpl -> Expr -> Maybe Expr
localPartialHead env expr =
  case expr of
    ExVar name -> Map.lookup name (spLocalPartials env)
    ExCast inner coercion -> (`ExCast` coercion) <$> localPartialHead env inner
    ExApp function argument -> (`ExApp` argument) <$> localPartialHead env function
    ExTyApp function ty -> (`ExTyApp` ty) <$> localPartialHead env function
    _ -> Nothing

-- | Whether an expression is a call of a known function with fewer value
-- arguments than its arity.
isPartialApplication :: Simpl -> Expr -> Bool
isPartialApplication env expr =
  case collectSpine expr of
    (ExVar function, args)
      | not (isConstructorName function),
        Just arity <- arityInScope env function,
        given <- length (rights args),
        given > 0 ->
          given < arity
    _ -> False

-- | Whether an expression is a partial application of a known function
-- that has lets around it or an argument that is not trivial. See
-- 'bindPartialArguments'.
isPartialWithWork :: Simpl -> Expr -> Bool
isPartialWithWork env expr =
  case collectSpine (afterLets expr) of
    (ExVar function, args)
      | not (isConstructorName function),
        Just arity <- arityInScope env function,
        given <- length (rights args),
        given > 0,
        given < arity ->
          hasLets || not (all isAtomArgument (rights args))
    _ -> False
  where
    hasLets = case expr of
      ExLet {} -> True
      _ -> False
    afterLets current =
      case current of
        ExLet _ inner -> afterLets inner
        _ -> current

-- | A trivial argument, or a constructor applied to literals. The lifting
-- of constants makes such a constructor a top-level value, so a copy of
-- it at each call allocates nothing, and a call that takes it apart sees
-- the constructor: call-pattern specialisation keys a copy of a loop on it.
isAtomArgument :: Expr -> Bool
isAtomArgument expr = isTrivial expr || isLiteralConstructor expr

-- | A constructor applied to type arguments and to literals only.
isLiteralConstructor :: Expr -> Bool
isLiteralConstructor expr =
  case constructorSpine expr of
    Just (_, args) -> all (either (const True) isLiteral) args
    Nothing -> False
  where
    isLiteral value =
      case value of
        ExLit {} -> True
        _ -> False

-- | Bind the arguments of a partial application of a known function by
-- lets in front of it, and move the lets around it to the front. Each
-- argument of the application is then an atom, see 'isAtomArgument', and
-- 'withLocalPartial' records it: each call of its binder is a call of the
-- function. The inliner binds the lazy argument of @>>@ in this form:
-- @let k = go (I32# (acc .|. bits)) n in case chain of ...@, where @k@ is
-- an action of a @StateT@ over @ST@ that each branch runs.
--
-- A lazy argument gets a lazy let, which builds the thunk that the
-- partial application built. The let of the partial application is lazy
-- too, so the program computes an unlifted argument when it evaluates the
-- binder. An effect can run before that point, or the program can have no
-- such point. A strict let in front runs at once. Thus only a primitive
-- call that is safe to run early can have one, see 'safePrimitiveCall'. A
-- read of memory can not: in @poke p x >> f (indexCharOffAddr# p 0#)@, it
-- must see the write. The same rule holds for the strict lets around the
-- application.
-- 'Nothing' means an argument has no type, or an argument or a let is an
-- unlifted value of another form.
bindPartialArguments :: Simpl -> Expr -> SimplM (Maybe ([Bind], Expr))
bindPartialArguments env expr0 = do
  expr <- freshenExpr expr0
  let (lets, inner) = splitLets expr
      (headExpr, args) = collectSpine inner
  bound <- mapM argument args
  pure $ do
    guard (all movable lets)
    pieces <- sequence bound
    Just (lets <> concatMap fst pieces, rebuildSpine headExpr (map snd pieces))
  where
    splitLets current =
      case current of
        ExLet bind inner -> let (lets, rest) = splitLets inner in (bind : lets, rest)
        _ -> ([], current)
    movable (Bind binder value) =
      isLiftedBinder (spEnv env) binder || isTrivial value || isJust (safePrimitiveCall (spEnv env) value)
    argument arg =
      case arg of
        Left ty -> pure (Just ([], Left ty))
        Right value
          | isAtomArgument value -> pure (Just ([], Right value))
          | Just ty <- exprType (spEnv env) value,
            isLiftedType (spEnv env) ty || isJust (safePrimitiveCall (spEnv env) value) -> do
              name <- freshLocal (Name "argument" SortValue (OriginLocal (Unique 0)))
              pure (Just ([Bind (Binder name ty) value], Right (ExVar name)))
          | otherwise -> pure Nothing

-- | An argument that is a case that only binds the value of a safe
-- primitive call for a constructor, as the constructor with the call as
-- its argument. A copy of the wrapper of a function with a constructed
-- result gives such a case, @case x +# y of r -> I# r@. In an argument,
-- the case is a thunk, where @I# (x +# y)@ is a constructor whose
-- primitive call 'bindLazyPrimitives' binds in front of the application.
-- A safe primitive cannot fail, so the call can move into the
-- constructor.
primitiveConstructor :: Simpl -> Expr -> Expr
primitiveConstructor env expr =
  case expr of
    ExCase scrutinee (Just binder) (NE.toList -> [Alt AltDefault [] [] rhs])
      | isStrictBinder (spEnv env) binder,
        isJust (safePrimitiveCall (spEnv env) scrutinee),
        (ExVar con, args) <- collectSpine rhs,
        isConstructorName con,
        [()] <- [() | Right (ExVar argument) <- args, argument == binderName binder],
        Occurrences 1 False <- occurrences (binderName binder) rhs ->
          substExpr (Map.singleton (binderName binder) scrutinee) rhs
    _ -> expr

-- | Whether a constructor application has a safe primitive call among its
-- arguments or among the arguments of its constructor arguments.
hasLazyPrimitive :: TypeEnv -> Expr -> Bool
hasLazyPrimitive env expr =
  case constructorSpine expr of
    Just (_, args) -> any (\value -> isJust (safePrimitiveCall env value) || hasLazyPrimitive env value) (rights args)
    Nothing -> False

-- | Whether a constructor application has an unlifted field that is not
-- trivial and that 'bindForcedFields' can bind.
hasForcedField :: TypeEnv -> Expr -> Bool
hasForcedField env expr =
  case constructorSpine expr of
    Just (_, args) -> any (isJust . forcedField env) (rights args)
    Nothing -> False

-- | The type of a constructor field that can run where its constructor is
-- made, when the program evaluates the constructor before any effect.
forcedField :: TypeEnv -> Expr -> Maybe Type
forcedField env field
  | isTrivial field = Nothing
  | otherwise = unliftedValue Forced env field

-- | Bind the unlifted fields of a lazy constructor application that are
-- not trivial to strict lets in front of it. Lowering makes a thunk of a
-- constructor with such a field, and the program then evaluates the
-- thunk and allocates the box. With the fields bound, the constructor has
-- trivial fields, and a case on it selects its alternative.
--
-- A field can be a read of memory or a division, which must not run on a
-- path that does not evaluate the constructor. The caller makes sure
-- with 'forcedFirst' that every path evaluates it before any effect.
bindForcedFields :: Simpl -> Expr -> SimplM ([Bind], Expr)
bindForcedFields env expr =
  case collectSpine expr of
    (headExpr, args) -> do
      bound <- mapM field args
      pure (concatMap fst bound, rebuildSpine headExpr (map snd bound))
  where
    field arg =
      case arg of
        Right value
          | Just ty <- forcedField (spEnv env) value -> do
              name <- freshLocal (Name "field" SortValue (OriginLocal (Unique 0)))
              pure ([Bind (Binder name ty) value], Right (ExVar name))
        _ -> pure ([], arg)

-- | The lazy lets in front of a constructor application in the
-- right-hand side of a lazy let, and the constructor application:
--
-- > let tables = let items = genItems g in Tables items (genGoto g items)
--
-- The lets can move in front of the binding. Lowering allocates the
-- constructor of a lazy let as a value, after the thunks of these lets,
-- so the move changes no allocation. A strict let evaluates its
-- right-hand side, so it does not move, and the chain stops at it.
floatConstructorLets :: Simpl -> Expr -> Maybe ([Bind], Expr)
floatConstructorLets env = go []
  where
    go binds expr =
      case expr of
        ExLet bind inner
          | isLiftedBinder (spEnv env) (bindBinder bind) -> go (bind : binds) inner
        _
          | not (null binds),
            (ExVar con, _) <- collectSpine expr,
            isConstructorName con ->
              Just (reverse binds, expr)
          | otherwise -> Nothing

-- | Whether a constructor application has a lifted field that does work
-- when it is evaluated. See 'bindLazyFields'.
hasLazyWorkField :: Simpl -> Expr -> Bool
hasLazyWorkField env expr =
  case constructorSpine expr of
    Just (_, args) -> any (lazyWorkField env) (rights args)
    Nothing -> False

-- | A field that is a lifted expression and not cheap: an application, a
-- case, a let, or a value with fields that are not trivial. A known
-- constructor must have cheap fields. A let around a constructor is a
-- value, but it is not cheap. A strict field always holds a value, so
-- such a field is lazy.
lazyWorkField :: Simpl -> Expr -> Bool
lazyWorkField env field =
  not (isCheapValue (spArity (spFixed env)) field)
    && isLiftedExpr (spEnv env) field == Just True

-- | Bind the lifted fields of a lazy constructor application that do work
-- to lazy lets in front of it:
--
-- > let tables = Tables items (genGotoTable g items) actions
--
-- becomes
--
-- > let field = genGotoTable g items
-- > let tables = Tables items field actions
--
-- The constructor allocated a thunk for each such field, and each let
-- allocates the same thunk. With trivial fields, the binding is a known
-- constructor, and a case on the binder selects the field variable. A
-- thunk that selects one field thus holds that field and not the whole
-- value. In the example, a thunk of @lr0items tables@ would otherwise
-- keep every table alive.
bindLazyFields :: Simpl -> Expr -> SimplM ([Bind], Expr)
bindLazyFields env expr =
  case collectSpine expr of
    (headExpr, args) -> do
      bound <- mapM field args
      pure (concatMap fst bound, rebuildSpine headExpr (map snd bound))
  where
    field arg =
      case arg of
        Right value
          | lazyWorkField env value,
            Just ty <- exprType (spEnv env) value -> do
              name <- freshLocal (Name "field" SortValue (OriginLocal (Unique 0)))
              pure ([Bind (Binder name ty) value], Right (ExVar name))
        _ -> pure ([], arg)

-- | Whether an expression evaluates a name on every path before any
-- effect, and before anything that can fail. The path can go through
-- lazy lets, strict lets of safe primitive calls, and cases on safe
-- primitive calls. It ends at a case on the name.
forcedFirst :: TypeEnv -> Name -> Expr -> Bool
forcedFirst env0 name = go env0
  where
    go env expr =
      case expr of
        ExLet (Bind binder rhs) rest ->
          binderName binder /= name
            && unused name rhs
            && (isLiftedBinder env binder || isTrivial rhs || isJust (safePrimitiveCall env rhs))
            && go (extendBinder env binder) rest
        ExCase scrutinee binder alternatives
          | (ExVar var, _) <- peelCasts scrutinee, var == name -> True
          | otherwise ->
              safeScrutinee env scrutinee
                && unused name scrutinee
                && all ((/= name) . binderName) binder
                && all (\alternative -> all ((/= name) . binderName) (altBinders alternative) && go env (altRhs alternative)) alternatives
        _ -> False
    -- A let binder in front of the scrutinee is in the type environment
    -- of the walk, so a scrutinee that names it has a known type.
    safeScrutinee env scrutinee
      | isTrivial scrutinee = isLiftedExpr env scrutinee == Just False
      | otherwise = isJust (safePrimitiveCall env scrutinee)

-- | The unlifted result type of a primitive call that is safe to run
-- early: a call of an arithmetic, comparison, bit or conversion primitive
-- on trivial arguments or on such calls. It has no effect, it reads no
-- memory, and it cannot fail. A division can fail, so it is not safe.
--
-- A case whose scrutinee is such a call or an unlifted trivial value, and
-- whose alternatives are literals or the default with such calls or
-- trivial values on the right, is safe too. It only selects one of its
-- alternatives, as @x < 0@ does in an arithmetic shift of @snappy-hs@.
safePrimitiveCall :: TypeEnv -> Expr -> Maybe Type
safePrimitiveCall = unliftedValue Speculative

-- | Where an unlifted value runs, as 'unliftedValue' examines it.
data Evaluation
  = -- | Before the point where the program evaluates it, or at a point
    -- where the program does not evaluate it at all.
    Speculative
  | -- | Before the point where the program evaluates it, with no effect
    -- between the two points. A read of memory or a division can run
    -- there, because the program runs it after that point on every path.
    Forced
  deriving (Eq)

-- | The unlifted result type of a primitive call, or of a case that
-- selects such a call, that can run at an earlier point as the
-- 'Evaluation' says. A call that uses a state token is never such a call.
unliftedValue :: Evaluation -> TypeEnv -> Expr -> Maybe Type
unliftedValue evaluation env expr =
  case expr of
    ExForeignCall call [] arguments
      | foreignCallConvention call == Prim,
        evaluation == Forced || isSafePrimitive (nameText (foreignCallName call)) || isSafeDivision (nameText (foreignCallName call)) arguments,
        all operand arguments,
        Just (argumentTypes, resultType) <- foreignSignature env (foreignCallType call),
        nameText (foreignCallName call) `elem` safeAddressPrimitives || not (any mentionsEffect (resultType : argumentTypes)) ->
          primitiveResult resultType
    ExCase scrutinee binder alternatives
      | unliftedOperand scrutinee,
        not (any (isLiftedBinder env) binder),
        all selection alternatives,
        Just resultType <- caseResultType env binder alternatives ->
          primitiveResult resultType
    _ -> Nothing
  where
    operand argument = isTrivial argument || isJust (unliftedValue evaluation env argument)
    unliftedOperand argument
      | isTrivial argument = isLiftedExpr env argument == Just False
      | otherwise = isJust (unliftedValue evaluation env argument)
    selection alternative =
      case alternative of
        Alt (AltData _) _ _ _ -> False
        Alt _ [] [] rhs -> operand rhs
        _ -> False
    mentionsEffect ty =
      case evaluation of
        Speculative -> mentionsState env ty
        Forced -> mentionsStateToken env ty
    -- One primitive value: not a tuple, and not a heap object.
    primitiveResult resultType
      | Just (TyCon _) <- reduceType env <$> repOf env resultType,
        not (isLiftedType env resultType) =
          Just resultType
      | otherwise = Nothing

-- | Whether a primitive call is safe to run early when its arguments are.
-- See 'safePrimitiveCall', which also examines the arguments.
safePrimitive :: TypeEnv -> ForeignCall -> [Expr] -> Bool
safePrimitive env call arguments =
  foreignCallConvention call == Prim
    && (isSafePrimitive name || isSafeDivision name arguments)
    && (name `elem` safeAddressPrimitives || not (mentionsStateType (foreignCallType call)))
  where
    name = nameText (foreignCallName call)
    mentionsStateType ty =
      case foreignSignature env ty of
        Just (argumentTypes, resultType) -> any (mentionsState env) (resultType : argumentTypes)
        Nothing -> True

-- | Whether a type mentions a state token.
mentionsStateToken :: TypeEnv -> Type -> Bool
mentionsStateToken env ty =
  case typeSpine (reduceType env ty) of
    (TyCon name, args) -> nameText name == "State#" || any (mentionsStateToken env) args
    (TyFun _ _ argument result, args) -> any (mentionsStateToken env) (argument : result : args)
    (TyForAll _ body, args) -> any (mentionsStateToken env) (body : args)
    (TyExists _ body, args) -> any (mentionsStateToken env) (body : args)
    (_, args) -> any (mentionsStateToken env) args

-- | The primitives that cannot fail and read no memory. The arithmetic
-- and the comparisons of addresses read no memory either.
isSafePrimitive :: Text -> Bool
isSafePrimitive name =
  name `elem` safeAddressPrimitives
    || not (any (`T.isInfixOf` name) ["quot", "rem", "div", "mod", "index", "read", "write", "Addr", "Array"])
      && ( T.all (`elem` ("+-*=/<>#" :: String)) name
             || any (`T.isPrefixOf` name) safePrefixes
             || "To" `T.isInfixOf` name
         )
  where
    safePrefixes =
      [ "plus",
        "minus",
        -- The narrow subtractions, such as @subWord32#@ and @subInt8#@,
        -- wrap around and cannot fail.
        "sub",
        "times",
        "negate",
        "eq",
        "ne",
        "lt",
        "le",
        "gt",
        "ge",
        "and",
        "or",
        "xor",
        "not",
        "narrow",
        "unchecked",
        "int2",
        "word2",
        "float2",
        "double2",
        "chr#",
        "ord#",
        "compare"
      ]

-- | The primitives on addresses that only compute with the address. They
-- read no memory, so they are safe to run early, though an address can
-- point to memory that changes.
safeAddressPrimitives :: [Text]
safeAddressPrimitives =
  ["plusAddr#", "minusAddr#", "eqAddr#", "neAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#"]

-- | Whether a call is a division by a literal that cannot fail: a
-- quotient or a remainder of a machine integer by a literal that is not
-- zero. The quotient of the smallest @Int#@ by minus one overflows, so a
-- divisor of minus one is not safe.
isSafeDivision :: Text -> [Expr] -> Bool
isSafeDivision name arguments =
  case arguments of
    [_, ExLit (LitInt _ divisor) _]
      | name `elem` ["quotInt#", "remInt#", "divInt#"] -> divisor /= 0 && divisor /= -1
      | name `elem` ["quotWord#", "remWord#"] -> divisor /= 0
    _ -> False

-- * Occurrences

-- | How often a name occurs, and whether an occurrence sits under a lambda
-- or inside a recursive binding.
data Occurrences = Occurrences !Int !Bool

instance Semigroup Occurrences where
  Occurrences count1 repeated1 <> Occurrences count2 repeated2 =
    Occurrences (count1 + count2) (repeated1 || repeated2)

instance Monoid Occurrences where
  mempty = Occurrences 0 False

occurrences :: Name -> Expr -> Occurrences
occurrences = occurrencesUnder False 0 False

-- | The occurrences of a name in an expression whose result receives the
-- given number of arguments from every use, where the first lambda of
-- its binding has been passed when the flag says so. A leading lambda
-- inside the first one that still has a credit is entered at most once
-- per call, so a use under it is not repeated. The leading lambdas are
-- the ones on the path through type lambdas, casts, the body of a let or
-- a recursive group, and the alternatives of a case.
-- Stop at two uses when only zero and one can change the decision.
occurrencesUnder :: Bool -> Int -> Bool -> Name -> Expr -> Occurrences
occurrencesUnder bounded credit0 inside0 name expr0 =
  case go credit0 inside0 False expr0 0 False of
    Found count repeated -> Occurrences count repeated
  where
    -- The walk threads the count and the flag as two values, so a step
    -- allocates nothing. Each list of parts gets its own loop, so no step
    -- builds a closure.
    go :: Int -> Bool -> Bool -> Expr -> Int -> Bool -> Found
    go !credit !inside !repeated expr !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | otherwise = case expr of
          ExVar var -> if var == name then Found (count + 1) (seenRepeated || repeated) else Found count seenRepeated
          ExLit {} -> Found count seenRepeated
          ExApp function argument ->
            case go 0 False repeated function count seenRepeated of
              Found count' seen' -> go 0 False repeated argument count' seen'
          ExTyApp function _ -> go 0 False repeated function count seenRepeated
          ExLam _ body -> go (max 0 (credit - 1)) True (repeated || not (inside && credit > 0)) body count seenRepeated
          ExTyLam _ body -> go credit inside repeated body count seenRepeated
          ExLet bind body ->
            case go 0 False repeated (bindRhs bind) count seenRepeated of
              Found count' seen' -> go credit inside repeated body count' seen'
          ExRec binds body ->
            case binders binds count seenRepeated of
              Found count' seen' -> go credit inside repeated body count' seen'
          ExCase scrutinee _ alternatives ->
            case go 0 False repeated scrutinee count seenRepeated of
              Found count' seen' -> branches credit inside repeated (NE.toList alternatives) count' seen'
          ExAbsurd scrutinee _ -> go 0 False repeated scrutinee count seenRepeated
          ExCast body coercion ->
            case go credit inside repeated body count seenRepeated of
              Found count' seen' -> coercionUses repeated (coercionVariables coercion) count' seen'
          ExPack _ _ payload -> go credit inside repeated payload count seenRepeated
          ExUnpack _ _ package body ->
            case go 0 False repeated package count seenRepeated of
              Found count' seen' -> go credit inside repeated body count' seen'
          ExCoercion coercion -> coercionUses repeated (coercionVariables coercion) count seenRepeated
          ExForeignCall _ _ arguments -> parts repeated arguments count seenRepeated
    binders :: [Bind] -> Int -> Bool -> Found
    binders binds !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | bind : rest <- binds =
          case go 0 False True (bindRhs bind) count seenRepeated of
            Found count' seen' -> binders rest count' seen'
      | otherwise = Found count seenRepeated
    branches :: Int -> Bool -> Bool -> [Alt] -> Int -> Bool -> Found
    branches !credit inside repeated alternatives !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | alternative : rest <- alternatives =
          case go credit inside repeated (altRhs alternative) count seenRepeated of
            Found count' seen' -> branches credit inside repeated rest count' seen'
      | otherwise = Found count seenRepeated
    parts :: Bool -> [Expr] -> Int -> Bool -> Found
    parts repeated arguments !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | argument : rest <- arguments =
          case go 0 False repeated argument count seenRepeated of
            Found count' seen' -> parts repeated rest count' seen'
      | otherwise = Found count seenRepeated
    coercionUses :: Bool -> [Name] -> Int -> Bool -> Found
    coercionUses repeated variables !count !seenRepeated
      | bounded && count >= 2 = Found count seenRepeated
      | var : rest <- variables =
          if var == name
            then coercionUses repeated rest (count + 1) (seenRepeated || repeated)
            else coercionUses repeated rest count seenRepeated
      | otherwise = Found count seenRepeated

-- | The result of a walk of 'occurrencesUnder': the count and whether an
-- occurrence is under a repeated lambda.
data Found = Found !Int !Bool

-- * Call arity

-- | How an expression uses a name: the fewest value arguments any use
-- gives it, the number of its occurrences, and the largest number of
-- repeated lambdas above an occurrence. 'callArityAnalysis' reads the
-- last two at the binder of the name; a caller reads the arguments.
data Use = Use !Int !Int !Int

instance Semigroup Use where
  Use args1 count1 deepest1 <> Use args2 count2 deepest2 = Use (min args1 args2) (count1 + count2) (max deepest1 deepest2)

-- | The call arity of every name an expression uses, and the credit of
-- every binder the expression binds, when the result of the expression
-- itself receives the given number of arguments from every use, and the
-- first lambda of its binding has been passed when the flag says so.
-- One walk over the expression gives both.
--
-- The call arity of a name is the fewest value arguments that any use
-- gives it. A use that is not a call, such as the name passed as an
-- argument or returned, shares its closures and gives zero. A closure
-- built by one of the first that many lambdas of a name, after its
-- first lambda, is a partial application that no use shares, so that
-- lambda is entered at most once per call. The arity lets a binding
-- with one use under such a lambda move there, and lets a cast in the
-- head of an application reach the calls under it. This is Breitner's
-- call arity.
--
-- The credit of a let-bound function is the arity of its uses, which
-- its tails pass on to the calls in them: @let y = λz. go x in y a@
-- calls @go@ with two arguments. A let-bound thunk gets the credit only
-- when it is used once and not under a repeated lambda, because its
-- value is a closure that every use shares. The functions of a
-- recursive group get their credits by a fixpoint from the uses in the
-- body and in the group, from the body down; a thunk in a group gets
-- none.
--
-- The analysis keeps the uses of the names that the test accepts. The
-- test must accept each local name, because the credits read the uses of
-- the let binders.
callArityAnalysis :: (Name -> Bool) -> Int -> Bool -> Expr -> (Map Name Use, Map Name Int)
callArityAnalysis wanted credit0 inside0 expr0 =
  let Acc uses credits = go credit0 inside0 0 expr0 (Acc Map.empty Map.empty)
   in (uses, credits)
  where
    -- The walk threads one accumulator of the uses and one of the
    -- credits through the expression, and adds each occurrence to it as
    -- it finds it. An occurrence records the number of repeated lambdas
    -- above it. A consumer at a depth then sees the occurrence as
    -- repeated when a repeated lambda stands between them. This gives
    -- the same answers as a map over the uses of each lambda body.
    go !credit !inside !depth expr acc@(Acc uses credits) =
      case expr of
        ExVar name
          | wanted name -> Acc (addUse name (Use credit 1 depth) uses) credits
          | otherwise -> acc
        ExLit {} -> acc
        ExCoercion coercion -> coercionUses depth coercion acc
        ExApp function argument -> go 0 False depth argument (go (credit + 1) inside depth function acc)
        ExTyApp function _ -> go credit inside depth function acc
        ExLam _ body
          | inside && credit > 0 -> go (credit - 1) True depth body acc
          | otherwise -> go (max 0 (credit - 1)) True (depth + 1) body acc
        ExTyLam _ body -> go credit inside depth body acc
        ExLet bind body ->
          let name = binderName (bindBinder bind)
              -- An earlier binder of the same name keeps its credit.
              present = Map.member name credits
              keep rhsCredit rhsCredits = if present then rhsCredits else Map.insert name rhsCredit rhsCredits
           in case Map.lookup name uses of
                -- The name is free around the let, so the uses of the body
                -- are kept apart from the uses in hand.
                Just _ ->
                  let Acc inBody bodyCredits = go credit inside depth body (Acc Map.empty Map.empty)
                      rhsCredit = letCredit depth (isFunctionRhs (bindRhs bind)) (Map.lookup name inBody)
                      Acc inRhs rhsCredits = go rhsCredit False depth (bindRhs bind) (Acc Map.empty Map.empty)
                   in Acc
                        (Map.unionWith (<>) (Map.unionWith (<>) uses (Map.delete name inBody)) inRhs)
                        (Map.union credits (Map.insert name rhsCredit (Map.union bodyCredits rhsCredits)))
                Nothing ->
                  let Acc inBody bodyCredits = go credit inside depth body acc
                      rhsCredit = letCredit depth (isFunctionRhs (bindRhs bind)) (Map.lookup name inBody)
                      Acc inRhs rhsCredits = go rhsCredit False depth (bindRhs bind) (Acc (Map.delete name inBody) bodyCredits)
                   in Acc inRhs (keep rhsCredit rhsCredits)
        ExRec binds body ->
          let names = map (binderName . bindBinder) binds
              Acc inBody bodyCredits = go credit inside depth body (Acc Map.empty Map.empty)
              functions = Set.fromList [name | (name, bind) <- zip names binds, isFunctionRhs (bindRhs bind)]
              initial = Map.fromSet (\name -> maybe 0 useArgs (Map.lookup name inBody)) functions
              (groupCredits, Acc inGroup innerCredits) = settle initial
           in Acc
                (Map.unionWith (<>) uses (Map.withoutKeys (Map.unionWith (<>) inBody inGroup) (Set.fromList names)))
                (Map.union credits (Map.unions [groupCredits, bodyCredits, innerCredits]))
          where
            -- The group lowers each credit until the uses in the group
            -- agree with it. A credit only goes down, so this ends. Every
            -- occurrence in the group is repeated: the group runs its
            -- right-hand sides once per call of a member.
            settle current =
              let analysed = List.foldl' (\acc' bind -> go (Map.findWithDefault 0 (binderName (bindBinder bind)) current) False (depth + 1) (bindRhs bind) acc') (Acc Map.empty Map.empty) binds
                  Acc inGroup _ = analysed
                  next = Map.mapWithKey (\name assumed -> maybe assumed (min assumed . useArgs) (Map.lookup name inGroup)) current
               in if next == current then (current, analysed) else settle next
        ExCase scrutinee _ (NE.toList -> alternatives) -> List.foldl' (\current alternative -> go credit inside depth (altRhs alternative) current) (go 0 False depth scrutinee acc) alternatives
        ExAbsurd scrutinee _ -> go 0 False depth scrutinee acc
        ExCast body coercion -> coercionUses depth coercion (go credit inside depth body acc)
        ExPack _ _ payload -> go credit inside depth payload acc
        -- The uses and the credits are those of a let of the value binder.
        ExUnpack _ binder package body -> go credit inside depth (ExLet (Bind binder package) body) acc
        ExForeignCall _ _ arguments -> List.foldl' (flip (go 0 False depth)) acc arguments
    addUse = Map.insertWith (<>)
    coercionUses depth coercion (Acc uses credits) =
      Acc (List.foldl' (\current name -> addUse name (Use 0 1 depth) current) uses (coercionVariables coercion)) credits
    useArgs (Use args _ _) = args
    letCredit depth function use =
      case use of
        Nothing -> 0
        Just (Use args count deepest)
          | function -> args
          | count == 1, deepest <= depth -> args
          | otherwise -> 0

-- | The credits of the local binders of a body with the given credit.
localCredits :: Int -> Expr -> Map Name Int
localCredits credit body = snd (callArityAnalysis isLocalName credit False body)

-- | The accumulator of 'callArityAnalysis': the uses and the credits
-- found so far.
data Acc = Acc !(Map Name Use) !(Map Name Int)

-- | Whether a right-hand side is a function: a lambda under type
-- lambdas and casts, so that each call runs it afresh.
isFunctionRhs :: Expr -> Bool
isFunctionRhs expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isFunctionRhs body
    ExCast body _ -> isFunctionRhs body
    ExPack _ _ payload -> isFunctionRhs payload
    _ -> False

-- | The uses of the top-level values in one body. A caller that keeps
-- the bodies across rounds keeps these too, and computes them again only
-- for a body that changed.
topUses :: Expr -> Map Name Use
topUses body = topUsesOf (fst (callArityAnalysis (not . isConstructorName) 0 False body))

-- | The uses of the top-level values, from the uses of all the names.
topUsesOf :: Map Name Use -> Map Name Use
topUsesOf = Map.filterWithKey (\name _ -> isTop name)
  where
    isTop candidate =
      case nameOrigin candidate of
        OriginTop {} -> True
        OriginLocal {} -> False

-- | The call arity of every top-level value, from the 'topUses' of each
-- body, except the escaping ones, which another scope can use in any way:
-- the exported values of a module and the values a rewrite rule names.
topCallAritiesFrom :: Set Name -> [Map Name Use] -> Map Name Int
topCallAritiesFrom escaping uses =
  Map.map (\(Use args _ _) -> args) (List.foldl' (Map.unionWith (<>)) Map.empty uses) `Map.withoutKeys` escaping

-- | The values that the rewrite rules of a program name.
ruleValueNames :: [Decl] -> Set Name
ruleValueNames decls = Set.unions [exprValueNames (ruleLhs rule) <> exprValueNames (ruleRhs rule) | DeclRule rule <- decls]

-- | Whether the variables of a coercion include the name. The walk makes
-- no list of the variables.
coercionMentions :: Name -> Coercion -> Bool
coercionMentions name = go
  where
    go coercion =
      case coercion of
        CoVar var -> var == name
        CoRefl {} -> False
        CoSym inner -> go inner
        CoTrans left right -> go left || go right
        CoApp left right -> go left || go right
        CoFun left right -> go left || go right
        CoForAll _ body -> go body
        CoNth _ inner -> go inner
        CoLeft inner -> go inner
        CoRight inner -> go inner
        CoKind inner -> go inner
        CoTyConApp _ inners -> any go inners
        CoAxiom {} -> False

coercionVariables :: Coercion -> [Name]
coercionVariables coercion =
  case coercion of
    CoVar name -> [name]
    CoRefl {} -> []
    CoSym inner -> coercionVariables inner
    CoTrans left right -> coercionVariables left <> coercionVariables right
    CoApp left right -> coercionVariables left <> coercionVariables right
    CoFun left right -> coercionVariables left <> coercionVariables right
    CoForAll _ body -> coercionVariables body
    CoNth _ inner -> coercionVariables inner
    CoLeft inner -> coercionVariables inner
    CoRight inner -> coercionVariables inner
    CoKind inner -> coercionVariables inner
    CoTyConApp _ inners -> concatMap coercionVariables inners
    CoAxiom {} -> []

-- * Substitution

-- | Replace names by expressions. The binders of the target are distinct
-- from every free name of a replacement, so no occurrence is captured.
-- | Replace the free occurrences of names. A binder that binds one of the
-- names again hides it: the occurrences under that binder are its own.
-- The replacements are closed over the names they mention, as the caller
-- gives them, so no binder of the expression captures a replacement.
substExpr :: Map Name Expr -> Expr -> Expr
substExpr = go
  where
    -- A part without an occurrence of a name stays the same object, so
    -- the result shares every part of the input that does not change.
    go subst expr
      | Map.null subst = expr
      | otherwise =
          case expr of
            ExVar name -> Map.findWithDefault expr name subst
            ExLit {} -> expr
            ExApp function argument ->
              let !function' = go subst function
                  !argument' = go subst argument
               in if sameObject function function' && sameObject argument argument' then expr else ExApp function' argument'
            ExTyApp function ty ->
              let !function' = go subst function
               in if sameObject function function' then expr else ExTyApp function' ty
            ExLam binder body ->
              let !body' = go (hide [binder] subst) body
               in if sameObject body body' then expr else ExLam binder body'
            ExTyLam binder body ->
              let !body' = go (hide [binder] subst) body
               in if sameObject body body' then expr else ExTyLam binder body'
            ExLet bind body ->
              let !rhs' = go subst (bindRhs bind)
                  !body' = go (hide [bindBinder bind] subst) body
               in if sameObject (bindRhs bind) rhs' && sameObject body body' then expr else ExLet bind {bindRhs = rhs'} body'
            ExRec binds body ->
              let inner = hide (map bindBinder binds) subst
                  !binds' = sameList (\bind -> let !rhs' = go inner (bindRhs bind) in if sameObject (bindRhs bind) rhs' then bind else bind {bindRhs = rhs'}) binds
                  !body' = go inner body
               in if sameObject binds binds' && sameObject body body' then expr else ExRec binds' body'
            ExCase scrutinee binder alternatives ->
              let caseSubst = hide (foldr (:) [] binder) subst
                  !scrutinee' = go subst scrutinee
                  !alternatives' = sameNonEmpty (\alternative -> let !rhs' = go (hide (altTypeBinders alternative <> altBinders alternative) caseSubst) (altRhs alternative) in if sameObject (altRhs alternative) rhs' then alternative else alternative {altRhs = rhs'}) alternatives
               in if sameObject scrutinee scrutinee' && sameObject alternatives alternatives' then expr else ExCase scrutinee' binder alternatives'
            ExAbsurd scrutinee resultType ->
              let !scrutinee' = go subst scrutinee
               in if sameObject scrutinee scrutinee' then expr else ExAbsurd scrutinee' resultType
            ExCast body coercion ->
              let !body' = go subst body
                  !coercion' = substCoercion subst coercion
               in if sameObject body body' && sameObject coercion coercion' then expr else ExCast body' coercion'
            ExPack package witness payload ->
              let !payload' = go subst payload
               in if sameObject payload payload' then expr else ExPack package witness payload'
            ExUnpack typeBinder binder package body ->
              let !package' = go subst package
                  !body' = go (hide [typeBinder, binder] subst) body
               in if sameObject package package' && sameObject body body' then expr else ExUnpack typeBinder binder package' body'
            ExCoercion coercion ->
              let !coercion' = substCoercion subst coercion
               in if sameObject coercion coercion' then expr else ExCoercion coercion'
            ExForeignCall call types arguments ->
              let !arguments' = sameList (go subst) arguments
               in if sameObject arguments arguments' then expr else ExForeignCall call types arguments'
    hide binders subst = List.foldl' (flip (Map.delete . binderName)) subst binders
    substCoercion subst coercion =
      case coercion of
        CoVar name ->
          case Map.lookup name subst of
            Just (ExCoercion replacement) -> replacement
            Just (ExVar replacement) -> CoVar replacement
            _ -> coercion
        CoRefl {} -> coercion
        CoSym inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoSym inner'
        CoTrans left right ->
          let !left' = substCoercion subst left
              !right' = substCoercion subst right
           in if sameObject left left' && sameObject right right' then coercion else CoTrans left' right'
        CoApp left right ->
          let !left' = substCoercion subst left
              !right' = substCoercion subst right
           in if sameObject left left' && sameObject right right' then coercion else CoApp left' right'
        CoFun left right ->
          let !left' = substCoercion subst left
              !right' = substCoercion subst right
           in if sameObject left left' && sameObject right right' then coercion else CoFun left' right'
        CoForAll binder body ->
          let !body' = substCoercion (hide [binder] subst) body
           in if sameObject body body' then coercion else CoForAll binder body'
        CoNth index inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoNth index inner'
        CoLeft inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoLeft inner'
        CoRight inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoRight inner'
        CoKind inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoKind inner'
        CoTyConApp name inners ->
          let !inners' = sameList (substCoercion subst) inners
           in if sameObject inners inners' then coercion else CoTyConApp name inners'
        CoAxiom {} -> coercion

-- | Map a function over a list, and keep the list itself when the
-- function keeps every element. The function must give the same object
-- for an element that does not change.
sameList :: (a -> a) -> [a] -> [a]
sameList f = go
  where
    go list =
      case list of
        [] -> list
        x : rest ->
          let !x' = f x
              !rest' = go rest
           in if sameObject x x' && sameObject rest rest' then list else x' : rest'

-- | 'sameList' for a non-empty list.
sameNonEmpty :: (a -> a) -> NE.NonEmpty a -> NE.NonEmpty a
sameNonEmpty f list@(x NE.:| rest) =
  let !x' = f x
      !rest' = sameList f rest
   in if sameObject x x' && sameObject rest rest' then list else x' NE.:| rest'

-- | Replace type variables in every type of an expression. A type binder
-- hides its own name under it. A type binder whose name a replacement
-- mentions gets a fresh name first, so that the replacement keeps its
-- meaning under the binder. The bodies of two modules can bind the same
-- names, so a body that a call of another module's value instantiates
-- needs this.
substTypeExpr :: Map Name Type -> Expr -> Expr
substTypeExpr = go
  where
    go subst expr
      | Map.null subst = expr
      | otherwise =
          case expr of
            ExVar {} -> expr
            ExLit literal ty -> ExLit (onLiteral subst literal) (substTypes subst ty)
            ExApp function argument -> ExApp (go subst function) (go subst argument)
            ExTyApp function ty -> ExTyApp (go subst function) (substTypes subst ty)
            ExLam binder body -> ExLam (onBinder subst binder) (go subst body)
            ExTyLam binder body ->
              let (binder', rename, inner) = bindTypeVariable subst (Set.toList (exprTypeVariables body)) binder
               in ExTyLam binder' (go inner (go rename body))
            ExLet bind body -> ExLet (onBind subst bind) (go subst body)
            ExRec binds body -> ExRec (map (onBind subst) binds) (go subst body)
            ExAbsurd scrutinee resultType -> ExAbsurd (go subst scrutinee) (substTypes subst resultType)
            ExCase scrutinee binder alternatives ->
              ExCase (go subst scrutinee) (onBinder subst <$> binder) (fmap (onAlt subst) alternatives)
            ExCast body coercion -> ExCast (go subst body) (substCoercionTypes subst coercion)
            ExPack package witness payload -> ExPack (substTypes subst package) (substTypes subst witness) (go subst payload)
            ExUnpack typeBinder binder package body ->
              let used = typeVariableNames (binderType binder) <> Set.toList (exprTypeVariables body)
                  (typeBinder', rename, inner) = bindTypeVariable subst used typeBinder
               in ExUnpack typeBinder' (onBinder inner (onBinder rename binder)) (go subst package) (go inner (go rename body))
            ExCoercion coercion -> ExCoercion (substCoercionTypes subst coercion)
            ExForeignCall call types arguments -> ExForeignCall call (map (substTypes subst) types) (map (go subst) arguments)
    onBinder subst binder = binder {binderType = substTypes subst (binderType binder)}
    onBind subst bind = Bind (onBinder subst (bindBinder bind)) (go subst (bindRhs bind))
    onAlt subst alternative =
      let used = concatMap (typeVariableNames . binderType) (altBinders alternative) <> Set.toList (exprTypeVariables (altRhs alternative))
          (typeBinders, rename, inner) = bindTypeVariables subst used (altTypeBinders alternative)
       in alternative
            { altCon = onAltCon subst (altCon alternative),
              altTypeBinders = typeBinders,
              altBinders = map (onBinder inner . onBinder rename) (altBinders alternative),
              altRhs = go inner (go rename (altRhs alternative))
            }
    -- The binder with the substitution applied to its kind, the renaming
    -- of the binder when a replacement mentions its name, and the
    -- substitution under the binder. The used names are forced only when
    -- a fresh name is needed.
    bindTypeVariable subst used binder =
      let name = binderName binder
          inner = Map.delete name subst
          free = concatMap typeVariableNames (Map.elems inner)
          binder' = onBinder subst binder
       in if name `elem` free
            then
              let fresh = freshTypeVariableName name (Map.keys inner <> free <> used)
               in (binder' {binderName = fresh}, Map.singleton name (TyVar fresh), inner)
            else (binder', Map.empty, inner)
    bindTypeVariables subst used = foldr step ([], Map.empty, subst)
      where
        step binder (done, rename, inner) =
          let (binder', rename', inner') = bindTypeVariable inner used (onBinder rename binder)
           in (binder' : done, Map.union rename' rename, inner')
    onAltCon subst con =
      case con of
        AltLit literal -> AltLit (onLiteral subst literal)
        _ -> con
    onLiteral subst literal =
      case literal of
        LitInt ty value -> LitInt (substTypes subst ty) value
        LitChar ty value -> LitChar (substTypes subst ty) value
        LitAddr ty value -> LitAddr (substTypes subst ty) value

-- | Replace type variables in every type of a coercion. A quantifier of the
-- coercion hides the substitution of its own variable.
substCoercionTypes :: Map Name Type -> Coercion -> Coercion
substCoercionTypes subst coercion =
  case coercion of
    CoVar {} -> coercion
    CoRefl ty -> CoRefl (onType ty)
    CoSym inner -> CoSym (again inner)
    CoTrans left right -> CoTrans (again left) (again right)
    CoApp left right -> CoApp (again left) (again right)
    CoFun left right -> CoFun (again left) (again right)
    CoForAll binder body ->
      CoForAll binder {binderType = onType (binderType binder)} (substCoercionTypes (Map.delete (binderName binder) subst) body)
    CoNth index inner -> CoNth index (again inner)
    CoLeft inner -> CoLeft (again inner)
    CoRight inner -> CoRight (again inner)
    CoKind inner -> CoKind (again inner)
    CoTyConApp name inners -> CoTyConApp name (map again inners)
    CoAxiom name types -> CoAxiom name (map onType types)
  where
    onType = substTypes subst
    again = substCoercionTypes subst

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

-- | A copy of an expression with fresh binders, from the given unique
-- on, and the next free unique.
freshenExprFrom :: Int -> Expr -> (Expr, Int)
freshenExprFrom supply expr =
  case renameExpr Map.empty supply expr of
    Renamed result next -> (result, next)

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

-- | Whether an expression has a binder with a name that the test accepts.
exprBindsName :: (Name -> Bool) -> Expr -> Bool
exprBindsName test = go
  where
    named = test . binderName
    go expr =
      case expr of
        ExVar {} -> False
        ExLit {} -> False
        ExCoercion {} -> False
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam binder body -> named binder || go body
        ExTyLam binder body -> named binder || go body
        ExLet bind body -> named (bindBinder bind) || go (bindRhs bind) || go body
        ExRec binds body -> any (\bind -> named (bindBinder bind) || go (bindRhs bind)) binds || go body
        ExCase scrutinee binder alternatives -> go scrutinee || any named binder || any alternative alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack typeBinder binder package body -> named typeBinder || named binder || go package || go body
        ExForeignCall _ _ arguments -> any go arguments
    alternative alt = any named (altTypeBinders alt) || any named (altBinders alt) || go (altRhs alt)

-- | The names of all binders of an expression.
exprBinderNames :: Expr -> Set Name
exprBinderNames = go Set.empty
  where
    named names binder = Set.insert (binderName binder) names
    go names expr =
      case expr of
        ExVar {} -> names
        ExLit {} -> names
        ExCoercion {} -> names
        ExApp function argument -> go (go names function) argument
        ExTyApp function _ -> go names function
        ExLam binder body -> go (named names binder) body
        ExTyLam binder body -> go (named names binder) body
        ExLet bind body -> go (goBind names bind) body
        ExRec binds body -> go (List.foldl' goBind names binds) body
        ExCase scrutinee binder alternatives -> List.foldl' alternative (List.foldl' named (go names scrutinee) binder) alternatives
        ExAbsurd scrutinee _ -> go names scrutinee
        ExCast body _ -> go names body
        ExPack _ _ payload -> go names payload
        ExUnpack typeBinder binder package body -> go (go (named (named names typeBinder) binder) package) body
        ExForeignCall _ _ arguments -> List.foldl' go names arguments
    goBind names bind = go (named names (bindBinder bind)) (bindRhs bind)
    alternative names alt = go (List.foldl' named (List.foldl' named names (altTypeBinders alt)) (altBinders alt)) (altRhs alt)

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

-- | A renamed part, and the next free unique. The rename threads the
-- supply as a value, so a step builds no closure.
data Renamed a = Renamed !a !Int

-- | A renamed binder, the names under it, and the next free unique.
data RenamedBinder = RenamedBinder !Binder !(Map Name Name) !Int

-- | Renamed binders, the names under them, and the next free unique.
data RenamedBinders = RenamedBinders [Binder] !(Map Name Name) !Int

-- | Rename the parts of a list from left to right.
renameEach :: (Int -> a -> Renamed a) -> Int -> [a] -> Renamed [a]
renameEach rename = go
  where
    go !supply parts =
      case parts of
        [] -> Renamed [] supply
        part : rest ->
          case rename supply part of
            Renamed part' supply' ->
              case go supply' rest of
                Renamed rest' supply'' -> Renamed (part' : rest') supply''

renameBinder :: Map Name Name -> Int -> Binder -> RenamedBinder
renameBinder renaming supply0 binder =
  case renameType renaming supply0 (binderType binder) of
    Renamed ty supply ->
      let name = binderName binder
          fresh = name {nameOrigin = OriginLocal (Unique supply)}
       in RenamedBinder binder {binderName = fresh, binderType = ty} (Map.insert name fresh renaming) (supply + 1)

renameBinders :: Map Name Name -> Int -> [Binder] -> RenamedBinders
renameBinders renaming supply binders =
  case binders of
    [] -> RenamedBinders [] renaming supply
    binder : rest ->
      case renameBinder renaming supply binder of
        RenamedBinder binder' inner supply' ->
          case renameBinders inner supply' rest of
            RenamedBinders rest' final supply'' -> RenamedBinders (binder' : rest') final supply''

renameUse :: Map Name Name -> Name -> Name
renameUse renaming name = Map.findWithDefault name name renaming

-- | Rename a type. A type that the rename does not change keeps its
-- object. Nearly all types in a copy are such types.
renameType :: Map Name Name -> Int -> Type -> Renamed Type
renameType renaming supply0 ty0
  | keepsType renaming ty0 = Renamed ty0 supply0
  | otherwise = go renaming supply0 ty0
  where
    go names supply ty =
      case ty of
        TyVar name -> Renamed (TyVar (renameUse names name)) supply
        TyCon {} -> Renamed ty supply
        TyLit {} -> Renamed ty supply
        TyApp function argument -> two names TyApp supply function argument
        TyFun r1 r2 argument result ->
          case go names supply r1 of
            Renamed r1' supply1 ->
              case go names supply1 r2 of
                Renamed r2' supply2 -> two names (TyFun r1' r2') supply2 argument result
        TyForAll binder body -> quantified names TyForAll supply binder body
        TyExists binder body -> quantified names TyExists supply binder body
        TyEq left right -> two names TyEq supply left right
    -- A forall type or an existential type. The first argument after the
    -- names makes the type again.
    quantified names quantifier supply binder body =
      case renameBinder names supply binder of
        RenamedBinder binder' inner supply1 ->
          case go inner supply1 body of
            Renamed body' supply2 -> Renamed (quantifier binder' body') supply2
    two names build supply left right =
      case go names supply left of
        Renamed left' supply1 ->
          case go names supply1 right of
            Renamed right' supply2 -> Renamed (build left' right') supply2

-- | Whether a rename does not change a type: the type has no binder, and
-- no variable that the rename replaces.
keepsType :: Map Name Name -> Type -> Bool
keepsType renaming = go
  where
    go ty =
      case ty of
        TyVar name -> Map.notMember name renaming
        TyCon {} -> True
        TyLit {} -> True
        TyApp function argument -> go function && go argument
        TyFun r1 r2 argument result -> go r1 && go r2 && go argument && go result
        TyForAll {} -> False
        TyExists {} -> False
        TyEq left right -> go left && go right

renameCoercion :: Map Name Name -> Int -> Coercion -> Renamed Coercion
renameCoercion renaming supply0 coercion =
  case coercion of
    CoVar name -> Renamed (CoVar (renameUse renaming name)) supply0
    CoRefl ty ->
      case renameType renaming supply0 ty of
        Renamed ty' supply -> Renamed (CoRefl ty') supply
    CoSym inner -> one CoSym inner
    CoTrans left right -> two CoTrans left right
    CoApp left right -> two CoApp left right
    CoFun left right -> two CoFun left right
    CoForAll binder body ->
      case renameBinder renaming supply0 binder of
        RenamedBinder binder' inner supply1 ->
          case renameCoercion inner supply1 body of
            Renamed body' supply2 -> Renamed (CoForAll binder' body') supply2
    CoNth index inner -> one (CoNth index) inner
    CoLeft inner -> one CoLeft inner
    CoRight inner -> one CoRight inner
    CoKind inner -> one CoKind inner
    CoTyConApp name inners ->
      case renameEach (renameCoercion renaming) supply0 inners of
        Renamed inners' supply -> Renamed (CoTyConApp name inners') supply
    CoAxiom name types ->
      case renameEach (renameType renaming) supply0 types of
        Renamed types' supply -> Renamed (CoAxiom name types') supply
  where
    one build inner =
      case renameCoercion renaming supply0 inner of
        Renamed inner' supply -> Renamed (build inner') supply
    two build left right =
      case renameCoercion renaming supply0 left of
        Renamed left' supply1 ->
          case renameCoercion renaming supply1 right of
            Renamed right' supply2 -> Renamed (build left' right') supply2

renameLiteral :: Map Name Name -> Int -> Literal -> Renamed Literal
renameLiteral renaming supply0 literal =
  case literal of
    LitInt ty value -> typed (`LitInt` value) ty
    LitChar ty value -> typed (`LitChar` value) ty
    LitAddr ty value -> typed (`LitAddr` value) ty
  where
    typed build ty =
      case renameType renaming supply0 ty of
        Renamed ty' supply -> Renamed (build ty') supply

-- | A copy of an expression with fresh binders, from the given unique on.
renameExpr :: Map Name Name -> Int -> Expr -> Renamed Expr
renameExpr renaming supply0 expr =
  case expr of
    ExVar name -> Renamed (ExVar (renameUse renaming name)) supply0
    ExLit literal ty ->
      case renameLiteral renaming supply0 literal of
        Renamed literal' supply1 ->
          case renameType renaming supply1 ty of
            Renamed ty' supply2 -> Renamed (ExLit literal' ty') supply2
    ExApp function argument ->
      case renameExpr renaming supply0 function of
        Renamed function' supply1 ->
          case renameExpr renaming supply1 argument of
            Renamed argument' supply2 -> Renamed (ExApp function' argument') supply2
    ExTyApp function ty ->
      case renameExpr renaming supply0 function of
        Renamed function' supply1 ->
          case renameType renaming supply1 ty of
            Renamed ty' supply2 -> Renamed (ExTyApp function' ty') supply2
    ExLam binder body ->
      case renameBinder renaming supply0 binder of
        RenamedBinder binder' inner supply1 ->
          case renameExpr inner supply1 body of
            Renamed body' supply2 -> Renamed (ExLam binder' body') supply2
    ExTyLam binder body ->
      case renameBinder renaming supply0 binder of
        RenamedBinder binder' inner supply1 ->
          case renameExpr inner supply1 body of
            Renamed body' supply2 -> Renamed (ExTyLam binder' body') supply2
    ExLet bind body ->
      case renameExpr renaming supply0 (bindRhs bind) of
        Renamed rhs supply1 ->
          case renameBinder renaming supply1 (bindBinder bind) of
            RenamedBinder binder' inner supply2 ->
              case renameExpr inner supply2 body of
                Renamed body' supply3 -> Renamed (ExLet (Bind binder' rhs) body') supply3
    ExRec binds body ->
      case renameBinders renaming supply0 (map bindBinder binds) of
        RenamedBinders binders inner supply1 ->
          case renameEach (renameExpr inner) supply1 (map bindRhs binds) of
            Renamed rhss supply2 ->
              case renameExpr inner supply2 body of
                Renamed body' supply3 -> Renamed (ExRec (zipWith Bind binders rhss) body') supply3
    ExCase scrutinee binder (alternative NE.:| rest) ->
      case renameExpr renaming supply0 scrutinee of
        Renamed scrutinee' supply1 ->
          let alternatives binder' inner supply2 =
                case renameAlt inner supply2 alternative of
                  Renamed alternative' supply3 ->
                    case renameEach (renameAlt inner) supply3 rest of
                      Renamed rest' supply4 -> Renamed (ExCase scrutinee' binder' (alternative' NE.:| rest')) supply4
           in case binder of
                Nothing -> alternatives Nothing renaming supply1
                Just named ->
                  case renameBinder renaming supply1 named of
                    RenamedBinder named' inner supply2 -> alternatives (Just named') inner supply2
    ExAbsurd scrutinee resultType ->
      case renameExpr renaming supply0 scrutinee of
        Renamed scrutinee' supply1 ->
          case renameType renaming supply1 resultType of
            Renamed resultType' supply2 -> Renamed (ExAbsurd scrutinee' resultType') supply2
    ExCast body coercion ->
      case renameExpr renaming supply0 body of
        Renamed body' supply1 ->
          case renameCoercion renaming supply1 coercion of
            Renamed coercion' supply2 -> Renamed (ExCast body' coercion') supply2
    ExPack package witness payload ->
      case renameType renaming supply0 package of
        Renamed package' supply1 ->
          case renameType renaming supply1 witness of
            Renamed witness' supply2 ->
              case renameExpr renaming supply2 payload of
                Renamed payload' supply3 -> Renamed (ExPack package' witness' payload') supply3
    ExUnpack typeBinder binder package body ->
      case renameExpr renaming supply0 package of
        Renamed package' supply1 ->
          case renameBinder renaming supply1 typeBinder of
            RenamedBinder typeBinder' typed supply2 ->
              case renameBinder typed supply2 binder of
                RenamedBinder binder' inner supply3 ->
                  case renameExpr inner supply3 body of
                    Renamed body' supply4 -> Renamed (ExUnpack typeBinder' binder' package' body') supply4
    ExCoercion coercion ->
      case renameCoercion renaming supply0 coercion of
        Renamed coercion' supply -> Renamed (ExCoercion coercion') supply
    ExForeignCall call types arguments ->
      -- The foreign type is closed. Its binders take fresh names so that
      -- no binder of the declaration repeats.
      case renameType Map.empty supply0 (foreignCallType call) of
        Renamed foreignType supply1 ->
          case renameEach (renameType renaming) supply1 types of
            Renamed types' supply2 ->
              case renameEach (renameExpr renaming) supply2 arguments of
                Renamed arguments' supply3 -> Renamed (ExForeignCall call {foreignCallType = foreignType} types' arguments') supply3

renameAlt :: Map Name Name -> Int -> Alt -> Renamed Alt
renameAlt renaming supply0 alternative =
  case renamedCon of
    Renamed con supply1 ->
      case renameBinders renaming supply1 (altTypeBinders alternative) of
        RenamedBinders typeBinders typeRenaming supply2 ->
          case renameBinders typeRenaming supply2 (altBinders alternative) of
            RenamedBinders binders rhsRenaming supply3 ->
              case renameExpr rhsRenaming supply3 (altRhs alternative) of
                Renamed rhs supply4 -> Renamed (Alt con typeBinders binders rhs) supply4
  where
    renamedCon =
      case altCon alternative of
        AltLit literal ->
          case renameLiteral renaming supply0 literal of
            Renamed literal' supply -> Renamed (AltLit literal') supply
        other -> Renamed other supply0

-- | Whether an expression only selects a value by safe tests: a case on a
-- trivial unlifted value or on a safe primitive call, with literal and
-- default alternatives, whose tails are constructor applications of
-- trivial arguments, literals, or such cases again. It runs no effect,
-- reads no memory and cannot fail.
pureSelection :: TypeEnv -> Expr -> Bool
pureSelection env expr =
  case expr of
    ExCase scrutinee caseBinder alternatives ->
      safeScrutinee scrutinee
        && not (any (isLiftedBinder env) caseBinder)
        && all selection alternatives
    _ -> False
  where
    safeScrutinee scrutinee
      | isTrivial scrutinee = isLiftedExpr env scrutinee == Just False
      | otherwise = isJust (safePrimitiveCall env scrutinee)
    selection alternative =
      case alternative of
        Alt (AltData _) _ _ _ -> False
        Alt _ [] [] rhs -> tailValue rhs
        _ -> False
    tailValue rhs =
      case rhs of
        ExLit {} -> True
        ExCase {} -> pureSelection env rhs
        _ ->
          case collectSpine rhs of
            (ExVar con, args) -> isConstructorName con && all (either (const True) isTrivial) args
            _ -> False

-- | The lets at the front of an expression that do not use the given
-- name, and the rest. A case that only evaluates that name, which already
-- holds a value, is passed over and dropped. A let stops the walk when its
-- binder is one of the given names that must stay free.
independentLets :: Name -> Set Name -> Expr -> ([Bind], Expr)
independentLets name outside expr =
  case expr of
    ExCase (ExVar var) Nothing (Alt AltDefault [] [] rest NE.:| [])
      | var == name -> independentLets name outside rest
    ExLet bind rest
      | not (exprMentionsFree name (bindRhs bind)),
        Set.notMember (binderName (bindBinder bind)) outside,
        binderName (bindBinder bind) /= name ->
          first (bind :) (independentLets name outside rest)
    _ -> ([], expr)

-- | A case on a three-way comparison that only tells equal from not equal
-- is a case on the equality: @case compareInt# a b of { 0# -> x; _ -> y }@
-- is @case a ==# b of { 1# -> x; _ -> y }@. The equality with a literal
-- then becomes a case on the other operand ('literalEqualityCase'). The
-- equality of 'ByteString' compares the result of @memcmp@ with 'EQ' this
-- way, after the case of the case selects each tail.
threeWayEqualityCase :: Expr -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Expr
threeWayEqualityCase scrutinee binder alternatives
  | ExForeignCall call [] arguments@[_, _] <- scrutinee,
    foreignCallConvention call == Prim,
    nameText (foreignCallName call) == "compareInt#",
    Nothing <- binder,
    [Alt (AltLit (LitInt rep 0)) [] [] equal, Alt AltDefault [] [] different] <- NE.toList alternatives =
      Just
        ( ExCase
            (ExForeignCall call {foreignCallName = (foreignCallName call) {nameText = "==#"}} [] arguments)
            Nothing
            (Alt (AltLit (LitInt rep 1)) [] [] equal NE.:| [Alt AltDefault [] [] different])
        )
  | otherwise = Nothing
