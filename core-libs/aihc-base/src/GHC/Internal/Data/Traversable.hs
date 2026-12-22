{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnboxedTuples #-}

-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.Traversable
  ( Traversable (..),
  )
where

import GHC.Internal.Base (Applicative (..), Functor (..), List (..), Maybe (..))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Semigroup.Internal (Dual (..), Product (..), Sum (..))
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.ST (ST (..))
import GHC.Internal.Traversable (Traversable (..))
import GHC.Tuple (Solo (..))
import Data.Proxy (Proxy (..))

instance Traversable Solo where
  traverse f (MkSolo value) = fmap MkSolo (f value)

instance Traversable Proxy where
  traverse _ _ = pure Proxy

instance Traversable ((,) a) where
  traverse f (first, second) = fmap (first,) (f second)

instance Traversable List where
  traverse = listTraverse

-- | The traversal of a list. The loop is local and the traversal is
-- INLINE, so a call with a known applicative functor gets its own copy of
-- the loop, and the methods of the functor are known in it.
listTraverse :: (Applicative f) => (a -> f b) -> [a] -> f [b]
listTraverse f values = loop values
  where
    loop [] = pure []
    loop (value : rest) = fmap (:) (f value) <*> loop rest
{-# INLINE [1] listTraverse #-}

-- The state traversal preserves all effects before it returns the lazy fold.
listTraverseST :: (a -> ST s b) -> [a] -> ST s [b]
listTraverseST = listFoldTraverseST (:) []
{-# INLINE [0] listTraverseST #-}

listFoldTraverseST :: (b -> c -> c) -> c -> (a -> ST s b) -> [a] -> ST s c
listFoldTraverseST combine initial action values = ST (loop values)
  where
    loop [] state = (# state, initial #)
    loop (value : rest) state =
      case action value of
        ST step -> case step state of
          (# next, item #) -> case loop rest next of
            (# final, items #) -> (# final, combine item items #)
{-# INLINE listFoldTraverseST #-}

{-# RULES
"listTraverse/ST" [~1] forall (action :: a -> ST s b) values.
  listTraverse action values =
    listTraverseST action values
"foldr/listTraverseST" forall combine initial (action :: a -> ST s b) values.
  fmap (foldr combine initial) (listTraverseST action values) =
    listFoldTraverseST combine initial action values
  #-}

instance Traversable Dual where
  traverse f (Dual value) = fmap Dual (f value)

instance Traversable Sum where
  traverse f (Sum value) = fmap Sum (f value)

instance Traversable Product where
  traverse f (Product value) = fmap Product (f value)

instance Traversable Maybe where
  traverse _ Nothing = pure Nothing
  traverse f (Just value) = fmap Just (f value)

instance Traversable (Either e) where
  traverse _ (Left value) = pure (Left value)
  traverse f (Right value) = fmap Right (f value)
