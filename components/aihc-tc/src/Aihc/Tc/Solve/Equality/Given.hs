-- | Equalities that a given equality proves.
module Aihc.Tc.Solve.Equality.Given
  ( solveGivenEquality,
  )
where

import Aihc.Tc.Constraint
import Aihc.Tc.Evidence
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (allGivenEqualities, proveFromEqualities)
import Aihc.Tc.Solve.Equality.Kind (alignProvedKinds)
import Aihc.Tc.Solve.Family (reduceTypeFamilies)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (unless)

-- | Preserve a proof from the current signature or pattern scope.
solveGivenEquality :: [Pred] -> Ct -> TcM Bool
solveGivenEquality givens ct = case ctPred ct of
  EqPred left right -> do
    left' <- zonkType left
    right' <- zonkType right
    -- A given can name a family application that the wanted has reduced:
    -- the given @AllB c b ~ GAll 0 c (GAllRepB b)@ against the wanted
    -- @AllB c b ~ GAll 0 c (TagSelf0' ...)@. Compare both in the reduced
    -- form. Each proof still names its given as written, and the System FC
    -- lint compares the types up to the same reductions.
    --
    -- Two equal types need no given. This is the frequent case, and the
    -- given equalities need no computation then. With no given, only
    -- reflexivity proves the wanted.
    result <-
      if sameType left' right'
        then pure (Just (Refl (reflexiveWitness left' right'), left', right'))
        else
          if null givens
            then do
              reducedLeft <- reduceTypeFamilies left'
              reducedRight <- reduceTypeFamilies right'
              pure $
                if sameType reducedLeft reducedRight
                  then Just (Refl (reflexiveWitness reducedLeft reducedRight), reducedLeft, reducedRight)
                  else Nothing
            else do
              equalities <- mapM zonkPred givens >>= allGivenEqualities
              asWritten <- proveFromEqualities equalities left' right'
              case asWritten of
                Just proof -> pure (Just (proof, left', right'))
                Nothing -> do
                  reduced <- traverse (\(givenLeft, givenRight, proof) -> (,,proof) <$> reduceTypeFamilies givenLeft <*> reduceTypeFamilies givenRight) equalities
                  reducedLeft <- reduceTypeFamilies left'
                  reducedRight <- reduceTypeFamilies right'
                  fmap (,reducedLeft,reducedRight) <$> proveFromEqualities reduced reducedLeft reducedRight
    case result of
      Just (proof, provedLeft, provedRight) -> do
        alignProvedKinds left' right'
        -- A reduction can give a fresh kind meta-variable for a result
        -- kind of the family (see 'reduceTypeFamilies'). The proof
        -- compares the reduced sides up to their kinds, so align them too:
        -- @Same NP@ reduces to @NP \@k@, and the proof of @NP \@k ~ NP
        -- \@k1@ must make @k@ be @k1@.
        unless (sameObject left' provedLeft && sameObject right' provedRight) $
          alignProvedKinds provedLeft provedRight
        bindEvidence (ctEvVar ct) (EvCoercion proof)
        pure True
      Nothing -> pure False
  _ -> pure False
