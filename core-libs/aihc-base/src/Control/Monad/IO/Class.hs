-- | The class of monads that can run 'IO' actions.
module Control.Monad.IO.Class
  ( MonadIO (..),
  )
where

import Prelude (IO, Monad)

-- | Monads that can run 'IO' actions.
class (Monad m) => MonadIO m where
  -- | Lift an 'IO' action into the monad.
  liftIO :: IO a -> m a

instance MonadIO IO where
  liftIO = idIO

idIO :: IO a -> IO a
idIO action = action
