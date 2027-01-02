-- | Scheme instantiation.
--
-- Instantiation replaces the quantified type variables in a 'TypeScheme'
-- with fresh meta-variables, and emits wanted constraints for the scheme's
-- predicates.
module Aihc.Tc.Instantiate
  ( Instantiation (..),
    instantiate,
    instantiateWithArgs,
    instantiateResolvedMethod,
  )
where

import Aihc.Resolve (Resolved (..))
import Aihc.Tc.Constraint
import Aihc.Tc.Monad
import Aihc.Tc.Syntax (SourceSpan)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

data Instantiation = Instantiation
  { instType :: !TcType,
    instTypeArgs :: ![TcType],
    -- | The arguments of the specified binders only: what visible type
    -- applications instantiate, in order.
    instSpecifiedArgs :: ![TcType],
    instPreds :: ![Pred],
    -- | The depth of each predicate (see 'schemePredDepths').
    instPredDepths :: ![Int]
  }
  deriving (Eq, Show)

-- | Instantiate a type scheme.
--
-- Returns the instantiated monotype and the wanted predicates
-- (constraints that must be satisfied at the use site).
instantiate :: TypeScheme -> TcM (TcType, [Pred])
instantiate scheme = do
  inst <- instantiateWithArgs scheme
  pure (instType inst, instPreds inst)

instantiateWithArgs :: TypeScheme -> TcM Instantiation
-- This scheme has nothing to instantiate.
instantiateWithArgs (Scheme [] [] [] body) = pure (Instantiation body [] [] [] [])
instantiateWithArgs scheme@(Scheme inferred specified preds body) = do
  let tvs = inferred <> specified
  -- Allocate in binder order so later binder kinds can refer to earlier
  -- instantiations (for example @b :: TYPE r@).
  (subst, reversedArgs) <- foldM extendSubst (Map.empty, []) tvs
  let body' = applySubst subst body
      preds' = map (applySubstPred subst) preds
      typeArgs = reverse reversedArgs
  pure
    Instantiation
      { instType = body',
        instTypeArgs = typeArgs,
        instSpecifiedArgs = drop (length inferred) typeArgs,
        instPreds = preds',
        instPredDepths = schemePredDepths scheme
      }
  where
    extendSubst (subst, arguments) tv = do
      meta <- freshMetaTvOfKind (applySubst subst (tvKind tv))
      let !extended = Map.insert (tvUnique tv) meta subst
      pure (extended, meta : arguments)

-- | Instantiate the resolved method of a syntax form or of a pattern, such
-- as @enumFrom@ or @==@. The result has the type, the type arguments, and
-- the wanted constraints.
instantiateResolvedMethod :: Maybe SourceSpan -> Text -> Resolved -> TcM (TcType, [TcType], [Ct])
instantiateResolvedMethod sp methodName resolution = do
  mBinder <- lookupResolvedTerm methodName (resolutionTarget resolution)
  case mBinder of
    Just (TcIdBinder scheme _) -> do
      inst <- instantiateWithArgs scheme
      cts <- mapM (newWanted (OccurrenceOf methodName) sp) (instPreds inst)
      pure (instType inst, instTypeArgs inst, cts)
    Just (TcMonoIdBinder ty) -> pure (ty, [], [])
    Nothing ->
      abortTc ("resolved " <> T.unpack methodName <> " is missing from the type environment: " <> show (resolutionTarget resolution))
