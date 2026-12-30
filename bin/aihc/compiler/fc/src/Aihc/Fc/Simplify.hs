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
    isKnownConstructor,
    isKnownValue,
    withoutKnownLoops,
    isConstructorValue,
    isDictionaryValueBody,
    isDictionaryType,
    isCheapValue,
    isInlinable,
    isTrivial,
    hasLocalCandidate,
    safePrimitiveCall,

    -- * Values of a program
    listBuildName,
  )
where

import Aihc.Fc.CallArity (callArityAnalysis, localCredits, topCallAritiesFrom, topUsesOf)
import Aihc.Fc.Demand (Signature (..), evaluateSignatures, isStrict, topLevelStrictness)
import Aihc.Fc.Diverge (bottomAt, diverges, divergingValues, exprTypeVariables, floatBottoms)
import Aihc.Fc.Equivalence (alphaEquivalent)
import Aihc.Fc.Facts qualified as Facts
import Aihc.Fc.Facts (emptyFacts, finiteValues, knownValue, possibleLiteral)
import Aihc.Fc.Fold (foldForeignCall)
import Aihc.Fc.Name
import Aihc.Fc.Normalize (normalizeCaseAlternatives)
import Aihc.Fc.Remark (InlineReason (..))
import Aihc.Fc.Rules (ruleTable)
import Aihc.Fc.Simplify.Occurrence (Occurrences (..), exprBindsName, occurrences, occurrencesUnder, onlyCalled, saturatedCalls, unused, useCounts, usedInCoercion)
import Aihc.Fc.Simplify.View (independentLets, isCallOfTrivials, isCheapValue, isConstructorOfTrivials, isConstructorValue, isDictionaryType, isHeadNormal, isInlinable, isLambdaHead, isTrivial, lazyOccurrence, peelCasts, rebuildSpine, typeSpine)
import Aihc.Fc.Simplify.Primitive (nameTextIs, pureSelection, safePrimitiveCall)
import Aihc.Fc.Simplify.Env (AltContext (..), Candidate (..), CandidateSites (..), Guidance (..), OfferLookup (..), Scoped (..), Simpl (..), SimplFixed (..), SimplM, SimplState (..), candidateAt, candidateGuidance, extendTypeBinder, forceGuidance, freshLocal, freshenExpr, freshenLets, initialSimplState, isKnownConstructor, keepDone, noOffers, refreshGuidance, startDone, takeDone, withoutKnownLoops)
import Aihc.Fc.Simplify.Cast (castIntoBranches, castedBackUses, castedFunction, coerceValue, coercionValue, expensiveField, mkCast, pushHeadCasts, pushHeadCoercion)
import Aihc.Fc.Simplify.Arity (arityInScope, bindPartialArguments, isPartialApplication, isPartialWithWork, localPartialHead, movableArity, withLocalArities)
import Aihc.Fc.Simplify.Known (Reduction (..), tailConstructors, takesArgument)
import Aihc.Fc.Simplify.Scope (altContext, alternativeEnvIn, bindingEnv, bodyEnv, continuationEnv, enclosingEnvIn, focusMore, focusOnTrivial, hasLocalCandidate, isEvaluated, isValue, lambdaEnv, localCandidateEnv, localFunctionEnv, markUnlifted, noOneShot, rhsEnv, scrutineeTailCost, shadowNames, siteExtra, strictRhsTailCost, unfocused)
import Aihc.Fc.Simplify.Site (Charge (..), acceptGrowth, boringLazyField, callDiscount, decideSite, estimateGrowth, fireRule, givesProjection, keepsLoop, nestedPaid, recordSite, remarkSite, repeatableGrowth, restoreSite, resultDiscount, siteReduction, takesApart)
import Aihc.Fc.Simplify.KnownCase (caseOfKnown, caseOfKnownNews, constructorFields, forcedConstructor, knownNewtypeDictionary, loopDictionary, outsideFocus, readFieldsInside, selectKnownFields, simplifiedHead)
import Aihc.Fc.Simplify.Alternatives (decidedComparison, impliedLiteralLimit, impliedSizeLimit, literalArguments, literalEqualityCase, mkCase, nestedComponentCase, rebuildCase, shareAlternatives, threeWayEqualityCase, unboxedFieldCase)
import Aihc.Fc.Simplify.Join (JoinPlan (..), Pushed (..), canFloat, caseOfCaseRaw, joinParameters, keptJoins, oneReturns, peelJoinLets, planJoins, plannedGrowth, raises)
import Aihc.Fc.Simplify.Argument (bindCheapCases, bindForcedFields, bindLazyFields, bindLazyPrimitives, castIntoBuild, copiable, effectCopyLimit, effectfulArgument, floatConstructorLets, floatPrimitiveArgument, foldSubstitutedPrimitives, forcedFirst, hasCheapCase, hasForcedField, hasLazyPrimitive, hasLazyWorkField, isUnliftedArgument, rebuildOther, smallEffect, strictFieldVariables)
import Aihc.Fc.Simplify.Let (SinkMode (..), floatValueLets, letConstructorField, movesInOrder, repeatableValue, sinkGroup, sinkGroupWith)
import Aihc.Fc.Size (exprSize, exprSizeAtMost, inlineSize, inlineTailLeaves, isLiftedBinder, isLiftedExpr, isLiftedType, isStrictBinder)
import Aihc.Fc.Subst (substExpr, substTypeExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.TypeOf (TypeEnv (..), caseResultType, coercionEndpoints, evaluateTypeEnv, exprType, exprTypeUnreduced, extendBinder, extendBinders, lookupHeaderType, reduceType, substType, typeEnvFromProgram, typeVariableNames, viewForAllUnreduced, viewFun)
import Aihc.Fc.Views (Arg, coercionVariables, collectSpine, exprMentionsAny, exprValueNames, functionArity, isConstructorName, maxLocalUnique, ruleValueNames, spineHead)
import Aihc.Fc.Wired (wiredGhcTypes)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Parallel (parallelMap)
import Control.Applicative ((<|>))
import Control.Monad (foldM, zipWithM)
import Control.Monad.Trans.State.Strict (get, gets, modify', put, runState)
import Data.Bifunctor (first)
import Data.Either (isRight, lefts, rights)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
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

-- | A constructor application under lambdas and casts. A case can select
-- its cheap fields even when other fields are costly. The selection must
-- not copy a costly field or reconstruct a value with an omitted field.
-- See 'knownConstructor'. A newtype dictionary is also known: a cast by
-- its axiom selects its field. See 'knownNewtypeDictionary'.
isKnownValue :: Expr -> Bool
isKnownValue = isDictionaryValueBody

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

emptyScoped :: Scoped value
emptyScoped = Scoped Map.empty MonoidMap.empty

-- | The growth allowance of the free sites of a walk that has no bound on
-- them. The standalone walk has no allowance, and only its reducing sites
-- within the site limit grow a body.
unlimitedExemptAllowance :: Int
unlimitedExemptAllowance = maxBound `div` 2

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
      | isLocalName name,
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

-- | A fresh copy of a candidate applied to simplified arguments. The
-- candidate is not inlined into its own copy.
inlineCandidate :: Simpl -> Name -> Candidate -> [Arg] -> SimplM Expr
inlineCandidate env name candidate args = do
  copy <- freshenExpr (candidateBody candidate)
  betaReduce (unfocused env) {spInline = Map.delete name (spInline env), spOfferPath = Set.insert name (spOfferPath env)} copy args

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

-- | The environment inside an alternative: its type binders are in scope,
-- and in a constructor alternative the case binder is that constructor
-- applied to the alternative binders. A scrutinee that is a variable
-- under casts is the same application under the symmetric casts, so a
-- later case on that variable, cast the same way, selects its fields.
alternativeEnv :: Simpl -> Expr -> Maybe Binder -> [Alt] -> Alt -> Simpl
alternativeEnv env scrutinee binder alternatives = alternativeEnvIn (altContext env scrutinee binder alternatives)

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
    plainFunction name = isTopName name && not (isConstructorName name) && Map.notMember name (spDiverging (spFixed env))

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
