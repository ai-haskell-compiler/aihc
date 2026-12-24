{-# LANGUAGE ExistentialQuantification #-}

-- | Exception types and operations to throw, catch, and handle them.
module GHC.Internal.Control.Exception
  ( AllocationLimitExceeded (..),
    ArithException (..),
    ArrayException (..),
    AssertionFailed (..),
    AsyncException (..),
    BlockedIndefinitelyOnMVar (..),
    BlockedIndefinitelyOnSTM (..),
    CompactionFailed (..),
    Deadlock (..),
    ErrorCall (..),
    Exception (..),
    IOException,
    MaskingState (..),
    NestedAtomically (..),
    NoMethodError (..),
    NonTermination (..),
    PatternMatchFail (..),
    RecConError (..),
    RecSelError (..),
    RecUpdError (..),
    SomeAsyncException (..),
    SomeException (..),
    TypeError (..),
    assert,
    asyncExceptionFromException,
    asyncExceptionToException,
    bracket,
    bracket_,
    bracketOnError,
    catch,
    catchJust,
    evaluate,
    finally,
    getMaskingState,
    handle,
    handleJust,
    ioError,
    mapException,
    mask,
    mask_,
    onException,
    throw,
    throwIO,
    throwTo,
    try,
    tryJust,
    uninterruptibleMask,
    uninterruptibleMask_,
    ExceptionWithContext (..),
    NoBacktrace (..),
    WhileHandling (..),
    someExceptionContext,
    addExceptionContext,
    annotateIO,
    catchNoPropagate,
    rethrowIO,
    tryWithContext,
    allowInterrupt,
    interruptible,
    Handler (..),
    catches,
  )
where

import GHC.Internal.Control.Exception.Base
import GHC.Internal.IO (interruptible)
import GHC.Internal.Base (Applicative (..), Functor (..), (.))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), (.))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Exception.Type (ExceptionWithContext (..), NoBacktrace (..), WhileHandling (..), addExceptionContext, someExceptionContext)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (ioError)
import GHC.Internal.IO.Throw (annotateIO, catchNoPropagate, rethrowIO)
import GHC.Prim.IO (IO)

-- | Run the action. If it raises an exception, give the exception with its
-- context.
tryWithContext :: (Exception e) => IO a -> IO (Either (ExceptionWithContext e) a)
tryWithContext action = catchNoPropagate (fmap Right action) (pure . Left)

-- | The runtime has no asynchronous exceptions to deliver.
allowInterrupt :: IO ()
allowInterrupt = interruptible (pure ())

-- | A handler for one type of exception. See 'catches'.
data Handler a = forall e. (Exception e) => Handler (e -> IO a)

instance Functor Handler where
  fmap function (Handler handler) = Handler (fmap function . handler)

-- | Run the action. If it raises an exception, run the first handler that
-- accepts the type of that exception. If no handler accepts it, raise the
-- exception again.
catches :: IO a -> [Handler a] -> IO a
catches action handlers = action `catchNoPropagate` catchesHandler handlers

-- | As in GHC 9.12, an exception that no handler accepts continues upward
-- with its context, and an exception that a handler raises gets the caught
-- exception in a 'WhileHandling' annotation.
catchesHandler :: [Handler a] -> ExceptionWithContext SomeException -> IO a
catchesHandler handlers caught@(ExceptionWithContext _ exception) = foldr tryHandler (rethrowIO caught) handlers
  where
    tryHandler (Handler handler) rest =
      case fromException exception of
        Just selected -> annotateIO (WhileHandling (toException caught)) (handler selected)
        Nothing -> rest
