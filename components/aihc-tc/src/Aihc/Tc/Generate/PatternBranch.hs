-- | Solve constraints that are valid only inside a constructor pattern branch.
module Aihc.Tc.Generate.PatternBranch
  ( solvePatternBranch,
    patternSkolemSubstitution,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Constraint
import Aihc.Tc.Generate.Pattern (PatternCheck (..), patternWanteds)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred)
import Control.Monad (when)
import Data.List (nub)
import Data.Map.Strict qualified as Map

-- | The implication of a constructor pattern branch. The givens of the
-- pattern hold for the wanteds of the pattern and of the body, and the
-- existential type variables of the pattern are its skolems. The solver
-- solves the implication with the enclosing constraints (see
-- 'Aihc.Tc.Solve.solveImplication').
solvePatternBranch :: Maybe SourceSpan -> PatternCheck -> WantedConstraints -> TcM WantedConstraints
solvePatternBranch sourceSpan patternCheck bodyWanteds
  | null (pcGivenCts patternCheck) && null (pcSkolems patternCheck) =
      pure (patternWanteds patternCheck <> bodyWanteds)
  | otherwise = do
      let givens = pcGivenCts patternCheck
      when (any (isEqPred . ctPred) givens) noteGivenBranch
      level <- getTcLevel
      pure
        WantedConstraints
          { wcSimple = pcScrutineeCts patternCheck,
            wcImplications =
              [ Implication
                  { implLevel = level,
                    implSkolems = pcSkolems patternCheck,
                    implGivens = givens,
                    implWanted = pcWantedCts patternCheck <> bodyWanteds,
                    implStatus = Unsolved,
                    implSpan = sourceSpan
                  }
              ]
          }
  where
    isEqPred predicate = case predicate of
      EqPred {} -> True
      _ -> False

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
