{-# LANGUAGE ExistentialQuantification #-}

module Control.Exception
  ( module Control.Exception.Base,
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
    Handler (..),
    catches,
  )
where

import Control.Exception.Base hiding (FixIOException (..))
import GHC.IO (catchException)
import GHC.Internal.Base (Applicative (..), Functor (..), (.))
import GHC.Internal.Exception.Context (ExceptionAnnotation)
import GHC.Internal.Exception.Type (ExceptionWithContext (..), NoBacktrace (..), WhileHandling (..), addExceptionContext, someExceptionContext)
import GHC.Prim.IO (IO)
import Prelude (Either (..), foldr, maybe)

-- | Preserve the supplied context. This runtime does not add backtraces.
rethrowIO :: (Exception e) => ExceptionWithContext e -> IO a
rethrowIO = throwIO

-- | Run the action. If it raises an exception, add the annotation to the
-- context of the exception and raise the exception again.
annotateIO :: (ExceptionAnnotation e) => e -> IO a -> IO a
annotateIO annotation action =
  catchException action (\exception -> throwIO (addExceptionContext annotation exception))

-- | Supply the context without an annotation for the active handler.
catchNoPropagate :: (Exception e) => IO a -> (ExceptionWithContext e -> IO a) -> IO a
catchNoPropagate = catchException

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
catches action handlers = action `catch` catchesHandler handlers

catchesHandler :: [Handler a] -> SomeException -> IO a
catchesHandler handlers exception = foldr tryHandler (throwIO exception) handlers
  where
    tryHandler (Handler handler) rest = maybe rest handler (fromException exception)
