{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Prim.IO
  ( IO (..),
    MaskingState (..),
    stToIO,
    ST (..),
  )
where

import GHC.Prim (RealWorld, State#)
import GHC.Types (IO (..))

-- | A state thread. It is a function from a state token to a new state token and a result.
newtype ST s a = ST (State# s -> (# State# s, a #))

-- | Run a state thread in the IO monad on the real world.
stToIO :: ST RealWorld a -> IO a
stToIO (ST action) = IO action

-- | State of asynchronous exception masking.
data MaskingState
  = -- | Asynchronous exceptions are not masked.
    Unmasked
  | -- | Asynchronous exceptions are masked. A blocking operation can still receive one.
    MaskedInterruptible
  | -- | Asynchronous exceptions are masked. A blocking operation cannot receive one.
    MaskedUninterruptible
