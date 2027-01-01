{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

-- | The case of a case, and its join points.
module Aihc.Fc.Simplify.Join
  ( canFloat,
    oneReturns,
    raises,
    joinParameters,
    peelJoinLets,
    Pushed (..),
    JoinPlan (..),
    planJoins,
    keptJoins,
    plannedGrowth,
    caseOfCaseRaw,
  )
where

import Aihc.Fc.Diverge (diverges)
import Aihc.Fc.Name
import Aihc.Fc.Simplify.Occurrence (exprBinderNames, exprBindsName, unused, useCounts)
import Aihc.Fc.Simplify.View (isTrivial, rebuildSpine)
import Aihc.Fc.Simplify.Env (AltContext (..), Simpl (..), SimplFixed (..), SimplM, extendTypeBinder, freshLocal, freshenExpr, tailsKnownIn)
import Aihc.Fc.Simplify.Cast (mkCast)
import Aihc.Fc.Simplify.JoinSize (expandedSize, expandedSizeWith, joinCopyGrowth, joinCopyLimit, joinSmallSize)
import Aihc.Fc.Simplify.Scope (altContext, alternativeEnvIn, bindingEnv, markUnlifted, shadowNames)
import Aihc.Fc.Simplify.KnownCase (caseOfKnown)
import Aihc.Fc.Simplify.Alternatives (mkCase)
import Aihc.Fc.Size (exprSize, inlineSize, isLiftedBinder)
import Aihc.Fc.StrictField (evaluateStrictFieldNames)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, extendBinders, repOf, retypeResult)
import Aihc.Fc.Views (castedSpine, collectSpine, isConstructorName)
import Aihc.Tc.Types (Unique (..))
import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Monoid (Sum (..))
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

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

-- | The growth of taking a pushed case: the small forms compared, plus
-- the copies of a join point that the inner tails use more than once,
-- minus one that they do not use at all. The given join points are not
-- copied. Each of them stays once, as it was in the alternative.
plannedGrowth :: Map Name kept -> JoinPlan -> Int
plannedGrowth kept plan =
  planSmallGrowth plan
    + sum [joinGrowth facts | (name, facts) <- Map.toList (planFacts plan), Map.notMember name kept, joinUses facts /= 1]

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
            Just ty <- retypeResult (length parameters) rep result (binderType (bindBinder bind)) -> do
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
