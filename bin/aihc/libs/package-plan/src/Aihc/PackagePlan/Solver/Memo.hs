-- | The results of the inputs that the solver keeps.
module Aihc.PackagePlan.Solver.Memo
  ( Memo (..),
    memoCandidatesOf,
    memoDescriptionOf,
  )
where

import Aihc.Cabal (Package)
import Aihc.Hackage.Package (PackageName, Version)
import Aihc.PackagePlan.Solver.Types (Candidate (..), CandidateSource (..), SolverConfig (..), SolverInputs (..), isUnsupported)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, gets, modify')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The candidates and cabal files already fetched.
data Memo = Memo
  { memoCandidates :: !(Map PackageName [Candidate]),
    memoDescriptions :: !(Map (PackageName, Version, Maybe Int, CandidateSource) (Int, Package))
  }

memoCandidatesOf :: (Monad m) => SolverInputs m -> SolverConfig -> PackageName -> StateT Memo m [Candidate]
memoCandidatesOf inputs config name = do
  known <- gets (Map.lookup name . memoCandidates)
  case known of
    Just candidates -> pure candidates
    Nothing -> do
      candidates <-
        if isUnsupported config name
          then pure []
          else lift (inputsCandidates inputs name (Map.lookup name (configPreferences config)))
      modify' (\memo -> memo {memoCandidates = Map.insert name candidates (memoCandidates memo)})
      pure candidates

memoDescriptionOf :: (Monad m) => SolverInputs m -> Candidate -> StateT Memo m (Int, Package)
memoDescriptionOf inputs candidate = do
  let key = (candidateName candidate, candidateVersion candidate, candidateRevision candidate, candidateSource candidate)
  known <- gets (Map.lookup key . memoDescriptions)
  case known of
    Just described -> pure described
    Nothing -> do
      described <- lift (inputsDescription inputs candidate)
      modify' (\memo -> memo {memoDescriptions = Map.insert key described (memoDescriptions memo)})
      pure described
