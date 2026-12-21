{-# LANGUAGE OverloadedStrings #-}

-- | Solve constraints that are valid only inside a constructor pattern branch.
module Aihc.Tc.Generate.PatternBranch
  ( solvePatternBranch,
    patternSkolemSubstitution,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Constraint
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generalize (escapedSkolems)
import Aihc.Tc.Generate.Pattern (PatternCheck (..))
import Aihc.Tc.Monad
import Aihc.Tc.QuickLook (metaVariables)
import Aihc.Tc.Solve (SolveResult (..), solveWithImpls)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (get, put)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T

solvePatternBranch :: Maybe SourceSpan -> PatternCheck -> TcType -> WantedConstraints -> TcM WantedConstraints
solvePatternBranch sourceSpan patternCheck branchResultType bodyWanteds
  | null (pcGivenCts patternCheck) && null (pcSkolems patternCheck) =
      pure (pcWantedCts patternCheck <> bodyWanteds)
  | otherwise = do
      let givens = pcGivenCts patternCheck
          givesEquality = any (isEqPred . ctPred) givens
      -- The result type of the branch can hold meta variables of the
      -- enclosing scope. As in GHC, a branch that gives an equality does
      -- not fix them: another branch does. In @Out (case isI rep of Some
      -- Refl -> succAll xs; None -> xs)@, the second branch fixes the
      -- element type of the list at @a@, and the given @a ~ I@ of the
      -- first branch proves that its result has that type. In @let m =
      -- case t of Empty -> Empty; _ -> PlusZero s t@, where the uses of
      -- @m@ came first (see 'Aihc.Tc.Generate.Bind.inferLocalDeclGroup'),
      -- the second branch fixes the index of the type of @m@ at @x@ in
      -- the same way. Thus such an equality leaves the branch with the
      -- givens.
      branchResultMetas <- metaVariables <$> zonkType branchResultType
      binderMetas <- localBinderMetas
      termMetas <- localTermMetas
      let resultMetas = branchResultMetas
          outerMetas = resultMetas <> binderMetas
          leavingMetas = outerMetas <> termMetas
      (leaving, staying) <-
        if givesEquality && not (null leavingMetas)
          then partitionLeaving resultMetas binderMetas termMetas (wcSimple bodyWanteds)
          else pure ([], wcSimple bodyWanteds)
      -- The caller checks the branch at a level of its own (see
      -- 'pushTcLevel'), and the implication has that level.
      level <- getTcLevel
      let implication =
            Implication
              { implLevel = level,
                implSkolems = pcSkolems patternCheck,
                implGivens = givens,
                implWanted = pcWantedCts patternCheck <> bodyWanteds {wcSimple = staying},
                implStatus = Unsolved,
                implSpan = sourceSpan
              }
          -- A wanted that leaves keeps the skolems of the branch. The
          -- enclosing scope must not give them to a meta variable.
          withGivens ct =
            ct
              { ctBranchGivens = givens <> ctBranchGivens ct,
                ctBranchSkolems = skolems <> ctBranchSkolems ct,
                ctBranchOuterMetas = outerMetas <> ctBranchOuterMetas ct
              }
      when givesEquality noteGivenBranch
      before <- lift get
      result <- solveWithImpls [] [implication]
      escaping <- escapingSkolems skolems branchResultType
      repaired <-
        if null escaping
          then pure Nothing
          else retryWithoutEscape before givens implication
      let final = fromMaybe result repaired
      rejectEscapingPatternType sourceSpan skolems branchResultType
      -- The wanteds that wait on the enclosing scope continue outward. A
      -- deferred equality that the solve tried again and that is still
      -- stuck is in the residual, not in the inert set.
      pure (simpleWanteds (map withGivens leaving <> srResidual final <> inertDicts (srInerts final)))
  where
    skolems = pcSkolems patternCheck
    -- The meta variables of the monomorphic local binders in scope. As in
    -- GHC, a branch that gives an equality does not fix them. In
    -- @getVal (ArrTM idx elt) | BVTM <- idx, BVTM <- elt = fromMaybe
    -- byIndex (evalBV idx elt) | otherwise = byIndex where byIndex = GA
    -- (getVal elt)@, the first guard would fix the type of @byIndex@ to
    -- @GA ('BVT w) ('BVT v)@ with its skolems. The second guard fixes it
    -- to @GA i b@, and the givens of the first guard then prove its use.
    localBinderMetas = do
      types <- monoLocalBinderTypes >>= mapM zonkType
      pure (nub (concatMap metaVariables types))
    -- The meta variables of the binders of an enclosing lambda or case
    -- alternative. As in GHC, a branch that gives an equality does not fix
    -- them. In @(\x -> case x of Disproved contra -> Disproved (\case
    -- Refl -> contra Refl)) d@, the type of @contra@ is unknown in the
    -- branch of @Refl@. The application gives it later, and the given of
    -- @Refl@ then proves the use of @contra@. If the branch fixed the type
    -- of @contra@, the given could not prove it.
    localTermMetas = do
      types <- localMonoTermTypes >>= mapM zonkType
      pure (nub (concatMap metaVariables types))
    -- The equalities that mention a meta variable of the result type and
    -- no skolem of the branch, and the equalities that mention a meta
    -- variable of a monomorphic local binder. The second kind can also
    -- mention a skolem: the enclosing scope then solves it, and the skolem
    -- must not leave through the meta variable (see 'ctBranchSkolems').
    --
    -- An equality that mentions a meta variable of an enclosing lambda or
    -- case binder leaves only if no wanted of the branch links it to a
    -- skolem of the branch. In @(\k -> case g of G v -> k v) ignore@, the
    -- wanted @k0 ~ (t0 -> r0)@ has no skolem, but @t0 ~ b@ links it to the
    -- skolem @b@. The equality stays, and the branch reports the escape of
    -- @b@.
    partitionLeaving resultMetas binderMetas termMetas wanteds = do
      tagged <- mapM (\ct -> (ct,) <$> zonkPred (ctPred ct)) wanteds
      let predicates = map snd tagged
          linked = skolemLinkedMetas predicates
          leaves predicate = case predicate of
            EqPred left right ->
              let metas = metaVariables left <> metaVariables right
                  mentionsSkolem = any (\skolem -> typeMentionsTyVar skolem left || typeMentionsTyVar skolem right) skolems
               in any (`elem` binderMetas) metas
                    || (any (`elem` resultMetas) metas && not mentionsSkolem)
                    || ( any (`elem` termMetas) metas
                           && not mentionsSkolem
                           && not (any (`Set.member` linked) metas)
                       )
            _ -> False
      pure ([ct | (ct, predicate) <- tagged, leaves predicate], [ct | (ct, predicate) <- tagged, not (leaves predicate)])
    isEqPred predicate = case predicate of
      EqPred {} -> True
      _ -> False
    -- The meta variables that the wanteds link to a skolem of the branch:
    -- the meta variables of a wanted that mentions such a skolem, and then
    -- each meta variable of a wanted that mentions a linked one.
    skolemLinkedMetas predicates =
      let parts predicate = case predicate of
            EqPred left right -> [left, right]
            ClassPred _ arguments -> arguments
            _ -> []
          metasOf predicate = Set.fromList (concatMap metaVariables (parts predicate))
          mentionsSkolem predicate = any (\ty -> any (`typeMentionsTyVar` ty) skolems) (parts predicate)
          start = Set.unions [metasOf predicate | predicate <- predicates, mentionsSkolem predicate]
          grow linked =
            let next = Set.unions (linked : [metas | predicate <- predicates, let metas = metasOf predicate, not (Set.disjoint metas linked)])
             in if Set.size next == Set.size linked then linked else grow next
       in grow start

    -- The solver can give a meta variable of the enclosing scope a type
    -- that holds a skolem of the branch. The givens can make that skolem
    -- equal to a type of the enclosing scope. In @\(x :> xs) -> (xs, x)@
    -- against @HList as@ with the given @as ~ (a ': as')@, the match gives
    -- @as ~ (a1 ': as1)@, thus @as1 ~ as'@ and @a1 ~ a@. The result type
    -- @(HList as1, a1)@ is then also @(HList as', a)@, which does not
    -- escape. GHC does not unify the meta variable in the branch. This
    -- solver does, thus it solves the branch again after it gives the
    -- result type the type that does not escape.
    retryWithoutEscape before givens implication = do
      failed <- lift get
      -- A wanted that left an inner branch keeps the givens of that
      -- branch. They can also make a skolem of this branch equal to a type
      -- of the enclosing scope. In @\(Some (Val tp v)) -> case eqTy tp
      -- headTp of Just Refl -> pure v@, the inner given @x1 ~ x@ gives the
      -- result type @x@ in place of the skolem @x1@ of the lambda pattern.
      substitution <- skolemSubstitution skolems (givens <> concatMap ctBranchGivens (wcSimple (implWanted implication)))
      escapingType <- zonkType branchResultType
      let target = applySubst substitution escapingType
          -- The first solve can make fresh meta variables, for example
          -- when it instantiates an instance, and the zonked result type
          -- can hold them. The state before the solve has no kind and no
          -- solution for such a variable, thus the target must not hold
          -- one. Its unique is at or above the boundary of that state.
          boundary = Unique (tcsNextUnique before)
          newMeta = any (>= boundary) (metaVariables target)
      if Map.null substitution || newMeta || any (`typeMentionsTyVar` target) skolems
        then pure Nothing
        else do
          -- The restored state keeps the unique supply of the failed
          -- state. Thus a fresh unique never repeats a unique that the
          -- first solve gave out.
          lift (put before {tcsNextUnique = tcsNextUnique failed})
          unified <- unifyTypes branchResultType target
          case unified of
            Left _ -> Nothing <$ lift (put failed)
            Right () -> do
              result <- solveWithImpls [] [implication]
              stillEscaping <- escapingSkolems skolems branchResultType
              if null stillEscaping
                then pure (Just result)
                else Nothing <$ lift (put failed)

-- | Each skolem of a pattern that the givens make equal to a type with no
-- skolem of the pattern. The type comes from the enclosing scope, so a
-- binder of the pattern can have it.
patternSkolemSubstitution :: PatternCheck -> TcM (Map.Map Unique TcType)
patternSkolemSubstitution patternCheck =
  skolemSubstitution (pcSkolems patternCheck) (pcGivenCts patternCheck)

-- | Each branch skolem that an equality makes equal to a type with no
-- branch skolem, as @as1 := as'@.
skolemSubstitution :: [TyVarId] -> [Ct] -> TcM (Map.Map Unique TcType)
skolemSubstitution skolems givens = do
  outer <- getGivenPredicates
  equalities <- givenEqualities (outer <> map ctPred givens)
  pure
    ( Map.fromList
        ( reverse
            [ (tvUnique skolem, other)
            | (left, right) <- equalities,
              (TcTyVar skolem, other) <- [(left, right), (right, left)],
              any (sameTyVar skolem) skolems,
              not (any (`typeMentionsTyVar` other) skolems)
            ]
        )
    )

-- | The atomic equalities that the given equalities imply. Two givens
-- with a common side make their other sides equal, thus the givens
-- @as ~ (a ': as')@ and @as ~ (a1 ': as1)@ imply @a ~ a1@ and @as' ~ as1@.
givenEqualities :: [Pred] -> TcM [(TcType, TcType)]
givenEqualities predicates = do
  zonked <- mapM zonkPred predicates
  initial <- concat <$> mapM atomic [(left, right) | EqPred left right <- zonked]
  close (3 :: Int) (nub initial)
  where
    close 0 equalities = pure equalities
    close rounds equalities = do
      let joined =
            [ pair
            | (index, (left, right)) <- indexed,
              (index', (left', right')) <- indexed,
              index < index',
              pair <-
                [(right, right') | left == left']
                  <> [(right, left') | left == right']
                  <> [(left, right') | right == left']
                  <> [(left, left') | right == right']
            ]
          indexed = zip [0 :: Int ..] equalities
      derived <- concat <$> mapM atomic joined
      let new = nub [pair | pair@(left, right) <- derived, left /= right, pair `notElem` equalities, (right, left) `notElem` equalities]
      if null new || length equalities > 200
        then pure equalities
        else close (rounds - 1) (equalities <> new)
    atomic (left, right)
      | left == right = pure []
      | otherwise = do
          children <- decomposeNominalEquality left right
          case children of
            Just pairs -> concat <$> mapM atomic pairs
            Nothing -> pure [(left, right)]

escapingSkolems :: [TyVarId] -> TcType -> TcM [TyVarId]
escapingSkolems skolems outerType = do
  zonked <- zonkType outerType
  pure (filter (`typeMentionsTyVar` zonked) skolems)

-- | Reject a skolem of the branch that leaves the branch. It can leave
-- through the result type of the branch, and through each meta variable
-- of the enclosing scope that the branch fixed: in @\k -> case b of MkBox
-- v -> k v@, the branch gives the lambda binder @k@ the type @a -> r@ with
-- the existential @a@. The branch has a deeper level than such a meta
-- variable, thus 'writeMetaTv' records the escape of @a@.
rejectEscapingPatternType :: Maybe SourceSpan -> [TyVarId] -> TcType -> TcM ()
rejectEscapingPatternType sourceSpan skolems outerType = do
  zonkedOuterType <- zonkType outerType
  escapedThroughMetas <- escapedSkolems skolems
  let escaping = filter (\skolem -> typeMentionsTyVar skolem zonkedOuterType || skolem `elem` escapedThroughMetas) skolems
  unless (null escaping) $
    emitError
      sourceSpan
      ( OtherError
          ( "existential type variable escapes its pattern-match branch: "
              <> T.unpack (T.intercalate ", " (map tvName escaping))
          )
      )
