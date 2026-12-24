-- | A limit on the time that an action can take.
--
-- As in GHC, 'timeout' forks a watchdog thread. When the limit passes, the
-- watchdog raises 'Timeout' in the thread that runs the action. The action
-- must reach a safepoint to take the exception: a heap check, an
-- evaluation, or a wait. A loop that does not allocate does not stop.
module System.Timeout
  ( Timeout,
    timeout,
  )
where

import Control.Concurrent (forkIOWithUnmask, killThread, myThreadId, threadDelay, throwTo)
import Control.Exception (Exception (..), asyncExceptionFromException, asyncExceptionToException, bracket, handleJust, uninterruptibleMask_)
import Data.Unique (Unique, newUnique)
import GHC.IO (IO)
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), ($), (.))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (otherwise)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Show (Show (..), showString)

-- | The exception that the watchdog of 'timeout' raises. Each call of
-- 'timeout' has its own value, so nested calls do not catch the exception
-- of another call. It is an asynchronous exception, as in GHC. Thus an
-- action that catches only its own errors does not catch it.
newtype Timeout = Timeout Unique
  deriving (Eq)

instance Exception Timeout where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

instance Show Timeout where
  showsPrec _ _ = showString "<<timeout>>"

-- | Run an action under a time limit that is given in microseconds. The
-- result is 'Nothing' when the limit passes before the action ends.
--
-- A negative limit means no limit. A zero limit gives 'Nothing' and does not
-- run the action.
timeout :: Int -> IO a -> IO (Maybe a)
timeout microseconds action
  | microseconds < 0 = fmap Just action
  | microseconds == 0 = pure Nothing
  | otherwise = do
      current <- myThreadId
      exception <- fmap Timeout newUnique
      handleJust
        (\raised -> if raised == exception then Just () else Nothing)
        (\_ -> pure Nothing)
        ( bracket
            (forkIOWithUnmask $ \unmask -> unmask $ threadDelay microseconds >> throwTo current exception)
            (uninterruptibleMask_ . killThread)
            (\_ -> fmap Just action)
        )
