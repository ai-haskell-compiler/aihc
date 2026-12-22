-- | Monads that can fail. This module re-exports 'MonadFail'.
module Control.Monad.Fail
  ( MonadFail (..),
  )
where

import GHC.Internal.Control.Monad.Fail (MonadFail (..))
