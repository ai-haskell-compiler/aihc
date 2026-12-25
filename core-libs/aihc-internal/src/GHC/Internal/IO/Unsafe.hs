{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Unsafe operations that run an 'IO' action inside pure code.
module GHC.Internal.IO.Unsafe
  ( unsafePerformIO,
    unsafeDupablePerformIO,
    unsafeInterleaveIO,
    unsafeDupableInterleaveIO,
  )
where

import GHC.Prim (noDuplicate#, realWorld#)
import GHC.Prim.IO (IO (..))

-- | An action that must not run twice claims the evaluations of its thread
-- first. Another thread that evaluates the same thunk then waits for this
-- one, as in GHC. The module has no composition operator, so the lambdas
-- stay.
unsafePerformIO :: IO a -> a
unsafePerformIO (IO action) =
  unsafeDupablePerformIO (IO (\state -> action (noDuplicate# state)))

-- | Run an 'IO' action in pure code.
-- Unlike 'unsafePerformIO', it does not stop other threads from running
-- the same action at the same time.
unsafeDupablePerformIO :: IO a -> a
unsafeDupablePerformIO (IO action) =
  case action realWorld# of
    (# _, result #) -> result

-- | Return an 'IO' action that delays the given action.
-- The given action runs when the program first needs its result.
unsafeInterleaveIO :: IO a -> IO a
unsafeInterleaveIO (IO action) =
  unsafeDupableInterleaveIO (IO (\state -> action (noDuplicate# state)))

-- | Return an 'IO' action that delays the given action.
-- The given action runs when the program first needs its result.
unsafeDupableInterleaveIO :: IO a -> IO a
unsafeDupableInterleaveIO action =
  IO (\state -> (# state, unsafePerformIO action #))
