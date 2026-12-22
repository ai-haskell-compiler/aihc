-- | Weak pointers.
module System.Mem.Weak
  ( Weak,
    mkWeak,
    deRefWeak,
    finalize,
    mkWeakPtr,
    addFinalizer,
    mkWeakPair,
  )
where

import GHC.Internal.Base (Maybe (..), Monad (..))
import GHC.Internal.IO (IO (..))
import GHC.Weak (Weak, deRefWeak, finalize, mkWeak)

-- | Make a weak pointer in which the key is also the value.
-- The optional action is the finalizer.
mkWeakPtr :: k -> Maybe (IO ()) -> IO (Weak k)
mkWeakPtr key = mkWeak key key

-- | Make a weak pointer in which the value is the pair of the key and the value.
-- The optional action is the finalizer.
mkWeakPair :: k -> v -> Maybe (IO ()) -> IO (Weak (k, v))
mkWeakPair key value = mkWeak key (key, value)

-- | Attach a finalizer to a key. The runtime does not run a finalizer
-- when the key becomes unreachable.
addFinalizer :: key -> IO () -> IO ()
addFinalizer key finalizer = do
  _ <- mkWeakPtr key (Just finalizer)
  return ()
