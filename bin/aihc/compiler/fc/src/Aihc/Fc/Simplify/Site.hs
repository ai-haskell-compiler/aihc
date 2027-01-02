-- | The decision to copy a candidate at a call.
module Aihc.Fc.Simplify.Site
  ( nestedPaid,
    Charge (..),
    resultDiscount,
    estimateGrowth,
    takesApart,
    keepsLoop,
    givesProjection,
    decideSite,
    remarkSite,
    recordSite,
    siteReduction,
    restoreSite,
    boringLazyField,
    fireRule,
    callDiscount,
    repeatableGrowth,
    acceptGrowth,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Remark (InlineReason (..))
import Aihc.Fc.Rules (RuleMatch (..), matchRule)
import Aihc.Fc.Simplify.View (isConstructorValue, isTrivial, peelCasts, rebuildSpine)
import Aihc.Fc.Simplify.Env (Candidate (..), CandidateSites (..), Guidance (..), OfferLookup (..), ParameterGuidance (..), Simpl (..), SimplFixed (..), SimplM, SimplState (..), candidateAt, freshenExpr, freshenLets, knownTop, scrutinises, underLambdas)
import Aihc.Fc.Simplify.Arity (arityInScope, movableArity, valueArity)
import Aihc.Fc.Simplify.Known (Reduction (..), argumentKnown, interestingArgument, knownArgument, namedByRule, tailConstructors)
import Aihc.Fc.Size (inlineSize, inlineSizeWith, inlineTailLeavesWith, isLiftedBinder)
import Aihc.Fc.Subst (substExpr, substTypeExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression)
import Aihc.Fc.Views (Arg, collectSpine, functionArity, isConstructorName)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Either (rights)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)

parameterGuidance :: Candidate -> Binder -> ParameterGuidance
parameterGuidance candidate binder = guidanceParameters (candidateGuidanceOf candidate) Map.! binderName binder

-- | An expression under the lets and recursive groups around it.
underLets :: Expr -> Expr
underLets expr =
  case expr of
    ExLet _ body -> underLets body
    ExRec _ body -> underLets body
    _ -> expr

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
      | isLocalName name = pure (inlineSizeWith (spEnv env) known body)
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

-- | Whether a body has a case on the given name, or gives the name to a
-- top-level function. A field selector such as @actionTable tables@ is a
-- call until the inliner copies it, and the case that it becomes can
-- appear in the last walk of the simplifier.
takesApart :: Name -> Expr -> Bool
takesApart name body = scrutinises name body || go body
  where
    go expr =
      case expr of
        ExApp {}
          | (ExVar function, args) <- collectSpine expr,
            isTopName function,
            any (either (const False) isName) args ->
              True
        ExAbsurd {} -> False
        _ -> anySubexpression go expr
    isName arg =
      case fst (peelCasts arg) of
        ExVar var -> var == name
        _ -> False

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
-- calls. The function can be a local one.
givesCalledFunction :: Simpl -> Candidate -> [Arg] -> Bool
givesCalledFunction env candidate args =
  or
    [ True
    | (binder, argument) <- valueArguments (candidateBody candidate) args,
      -- A let around a function floats out of it, see 'floatValueLets'.
      valueArity (arityInScope env) (underLets argument) > 0,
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

-- | Forget the sites and the allowance a rejected copy took: its result
-- is discarded, so nothing inside it happened. The supply stays, so that
-- no name of the discarded copy is handed out again.
restoreSite :: SimplState -> SimplM ()
restoreSite before =
  modify' (\st -> st {ssAllowance = ssAllowance before, ssInlined = ssInlined before, ssExempt = ssExempt before, ssExemptAllowance = ssExemptAllowance before, ssRemarks = ssRemarks before})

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
          | isTopName name -> offerRules (spOffers (spFixed env)) name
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

-- | Pair the value binders of a lambda chain with the value arguments a
-- call gives them.
valueArguments :: Expr -> [Arg] -> [(Binder, Expr)]
valueArguments body args =
  case (body, args) of
    (ExTyLam _ inner, Left _ : rest) -> valueArguments inner rest
    (ExLam binder inner, Right argument : rest) -> (binder, argument) : valueArguments inner rest
    _ -> []

-- | The largest growth of the program that the copies of one repeatable
-- value can give. The rule does not use the growth budget, because the
-- copies replace a thunk on each path that runs them. The value is small,
-- so this limit permits about five uses.
repeatableGrowth :: Int
repeatableGrowth = 160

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
