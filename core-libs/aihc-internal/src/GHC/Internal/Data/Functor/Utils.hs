{-# LANGUAGE TupleSections #-}

-- | The state applicatives that pass a state from left to right and from
-- right to left. 'Data.Traversable.mapAccumL' and
-- 'Data.Bitraversable.bimapAccumL' use them.
module GHC.Internal.Data.Functor.Utils
  ( StateL (..),
    StateR (..),
  )
where

import GHC.Internal.Base (Applicative (..), Functor (..))

-- | A state transformer that runs its effects from left to right.
newtype StateL s a = StateL {runStateL :: s -> (s, a)}

instance Functor (StateL s) where
  fmap f (StateL action) = StateL (\s -> let ~(next, value) = action s in (next, f value))

instance Applicative (StateL s) where
  pure value = StateL (,value)
  StateL function <*> StateL argument =
    StateL
      ( \s ->
          let ~(next, f) = function s
              ~(final, value) = argument next
           in (final, f value)
      )

-- | A state transformer that runs its effects from right to left.
newtype StateR s a = StateR {runStateR :: s -> (s, a)}

instance Functor (StateR s) where
  fmap f (StateR action) = StateR (\s -> let ~(next, value) = action s in (next, f value))

instance Applicative (StateR s) where
  pure value = StateR (,value)
  StateR function <*> StateR argument =
    StateR
      ( \s ->
          let ~(next, value) = argument s
              ~(final, f) = function next
           in (final, f value)
      )
