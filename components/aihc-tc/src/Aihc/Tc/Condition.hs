-- | Checks over the items of a list that stop as early as possible.
module Aihc.Tc.Condition
  ( allM,
    anyM,
  )
where

-- | Whether the check gives 'True' for each item. The first 'False' stops
-- the walk.
allM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
allM check = foldr (\item rest -> check item >>= \holds -> if holds then rest else pure False) (pure True)

-- | Whether the check gives 'True' for an item. The first 'True' stops the
-- walk.
anyM :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
anyM check = foldr (\item rest -> check item >>= \holds -> if holds then pure True else rest) (pure False)
