{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Weak pointers.
module GHC.Internal.Weak
  ( Weak (..),
    mkWeak,
    deRefWeak,
    finalize,
  )
where

import GHC.Internal.IO (IO (..))
import GHC.Internal.Base (Maybe (..), ($))
import GHC.Internal.IO (IO (..))
import GHC.Prim

-- | A weak pointer to a value. The pointer does not keep the value alive.
data Weak a = Weak (Weak# a)

-- | Make a weak pointer from a key to a value.
-- The optional action is the finalizer.
mkWeak :: k -> v -> Maybe (IO ()) -> IO (Weak v)
mkWeak key value finalizer = IO $ \state ->
  case finalizer of
    Nothing -> case mkWeakNoFinalizer# key value state of
      (# next, weak #) -> (# next, Weak weak #)
    Just (IO action) -> case mkWeak# key value action state of
      (# next, weak #) -> (# next, Weak weak #)

-- | Get the value of a weak pointer.
-- If the weak pointer is dead, the result is 'Nothing'.
deRefWeak :: Weak a -> IO (Maybe a)
deRefWeak (Weak weak) = IO $ \state ->
  case deRefWeak# weak state of
    (# next, flag, value #) -> case flag of
      0# -> (# next, Nothing #)
      _ -> (# next, Just value #)

-- | Run the finalizer of a weak pointer now.
-- If the weak pointer is dead or has no finalizer, do nothing.
finalize :: Weak a -> IO ()
finalize (Weak weak) = IO $ \state ->
  case finalizeWeak# weak state of
    (# next, flag, action #) -> case flag of
      0# -> (# next, () #)
      _ -> action next
