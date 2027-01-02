-- | The use of a given equality as a substitution.
module Aihc.Tc.Solve.Congruence.Substitution
  ( applyGivenSubst,
    applyGivenSubstKeeping,
    PreparedGiven,
    preparedSource,
    prepareGivenSubst,
    applyPreparedSubst,
  )
where

import Aihc.Tc.Solve.Congruence.Type (requiredVariables)
import Aihc.Tc.Solve.Family (plainApplication)
import Aihc.Tc.Types
import Data.IntSet qualified as IntSet

-- | Apply a list of given equalities as a substitution to a type.
-- Each given @(lhs, rhs)@ rewrites occurrences of @lhs@ with @rhs@.
applyGivenSubst :: [(TcType, TcType)] -> TcType -> TcType
applyGivenSubst = applyGivenSubstKeeping []

-- | 'applyGivenSubst' that does not change the given types, at any position.
--
-- A type that no given rewrites stays the same object. The caller then
-- compares the type before and after with one comparison of two pointers.
applyGivenSubstKeeping :: [TcType] -> [(TcType, TcType)] -> TcType -> TcType
applyGivenSubstKeeping kept givens =
  case givens of
    [] -> id
    [given] -> applyGiven kept given
    _ -> applyPreparedKeeping kept (prepareGivenSubst givens)

-- | A given with the variables that a type must mention before the given can
-- rewrite it, and the variables that the given can put into the type. The
-- test of the variables is cheap, and the rewrite examines each part of the
-- type. In @matrixMatrix@ of @lapack@, more than a hundred givens rewrite
-- each other, and almost all of them fail this test.
data PreparedGiven = PreparedGiven !IntSet.IntSet IntSet.IntSet !(TcType, TcType)

preparedSource :: PreparedGiven -> TcType
preparedSource (PreparedGiven _ _ (source, _)) = source

prepareGivenSubst :: [(TcType, TcType)] -> [PreparedGiven]
prepareGivenSubst givens =
  [PreparedGiven (requiredVariables source) (typesMentionedUniques [result]) given | given@(source, result) <- givens]

-- | 'applyGivenSubst' with prepared givens.
applyPreparedSubst :: [PreparedGiven] -> TcType -> TcType
applyPreparedSubst = applyPreparedKeeping []

applyPreparedKeeping :: [TcType] -> [PreparedGiven] -> TcType -> TcType
applyPreparedKeeping _ [] = id
applyPreparedKeeping kept givens = \ty -> fst (foldr step (ty, typesMentionedUniques [ty]) givens)
  where
    -- The set can keep a variable that the type no longer mentions. Then a
    -- given only gets a rewrite that changes nothing.
    step (PreparedGiven required added given) state@(ty, mentioned)
      | IntSet.isSubsetOf required mentioned =
          let !ty' = applyGiven kept given ty
           in if sameObject ty ty' then state else (ty', IntSet.union mentioned added)
      | otherwise = state

applyGiven :: [TcType] -> (TcType, TcType) -> TcType -> TcType
applyGiven kept = applyOne
  where
    applyOne (lhs, rhs) t
      | equalType t lhs = rhs
      | any (equalType t) kept = t
      -- An over-applied family application is one application with more
      -- arguments than the left side. The given @Response m ~ Identity@
      -- makes @Response m a@ equal to @Identity a@, as in GHC.
      | TcTyConApp tc kindArgs args <- t,
        TcTyConApp lhsTc lhsKindArgs lhsArgs@(_ : _) <- lhs,
        tc == lhsTc,
        kindArgs == lhsKindArgs,
        length lhsArgs < length args,
        equalType (TcTyConApp tc kindArgs (take (length lhsArgs) args)) lhs =
          foldl mkAppTy rhs (map (applyOne (lhs, rhs)) (drop (length lhsArgs) args))
      | otherwise =
          case t of
            TcKindedTyCon {} -> t
            TcTyConApp tc kindArgs args ->
              let !kindArgs' = mapSame (applyOne (lhs, rhs)) kindArgs
                  !args' = mapSame (applyOne (lhs, rhs)) args
               in if sameObject kindArgs kindArgs' && sameObject args args' then t else TcTyConApp tc kindArgs' args'
            TcFunTy a b ->
              let !a' = applyOne (lhs, rhs) a
                  !b' = applyOne (lhs, rhs) b
               in if sameObject a a' && sameObject b b' then t else TcFunTy a' b'
            TcAppTy f a ->
              let !f' = applyOne (lhs, rhs) f
                  !a' = applyOne (lhs, rhs) a
               in if sameObject f f' && sameObject a a' && plainApplication f then t else mkAppTy f' a'
            TcForAllTy tv body ->
              let !body' = applyOne (lhs, rhs) body
               in if sameObject body body' then t else TcForAllTy tv body'
            TcQualTy predicates body ->
              TcQualTy (map (applyOnePred (lhs, rhs)) predicates) (applyOne (lhs, rhs) body)
            _ -> t
    applyOnePred equality = mapPredTypes (applyOne equality)
