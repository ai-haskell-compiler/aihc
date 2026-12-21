{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The raise and catch operations of "GHC.IO" and "Control.Exception"
-- that handle the exception context, as in GHC 9.12. This module is
-- hidden, because GHC's "GHC.IO" does not export all of them.
module GHC.Internal.IO.Throw
  ( throwIO,
    rethrowIO,
    annotateIO,
    catchException,
    catchNoPropagate,
  )
where

import GHC.Internal.Exception.Backtrace (withBacktrace)
import GHC.Internal.Exception.Type (Exception (..))
import GHC.Internal.Base (Maybe (..))
import GHC.Internal.Exception.Context (ExceptionAnnotation)
import GHC.Internal.Exception.Type (ExceptionWithContext, NoBacktrace (..), WhileHandling (..), addExceptionContext)
import GHC.Prim (RealWorld, State#, catch#, raiseIO#)
import GHC.Prim.IO (IO (..))
import GHC.Internal.Stack.Types (HasCallStack, freezeCallStack)

-- | Raise an exception in the @IO@ thread. 'raiseIO#' takes the state
-- token, so each effect before the raise stays before it. As in GHC 9.12,
-- the exception gets the frozen call stack in its context when
-- 'backtraceDesired' is 'True'.
throwIO :: (HasCallStack, Exception e) => e -> IO a
throwIO exception = IO (raiseIO# (withBacktrace (freezeCallStack ?callStack) exception))

-- | Raise the exception again with its context and without a new backtrace.
rethrowIO :: (Exception e) => ExceptionWithContext e -> IO a
rethrowIO exception = throwIO (NoBacktrace exception)

-- | Run the action. If it raises an exception, add the annotation to the
-- context of the exception and raise the exception again.
annotateIO :: (ExceptionAnnotation a) => a -> IO b -> IO b
annotateIO annotation (IO action) = IO (catch# action handler)
  where
    handler exception = raiseIO# (addExceptionContext annotation exception)

-- | Catch the exceptions of one type. Other exceptions continue upward.
-- As in GHC 9.12, an exception that the handler raises gets the caught
-- exception in a 'WhileHandling' annotation.
catchException :: (Exception e) => IO a -> (e -> IO a) -> IO a
catchException (IO action) handler =
  IO (catch# action handler')
  where
    handler' exception =
      case fromException exception of
        Just selected -> unIOAction (annotateIO (WhileHandling exception) (handler selected))
        Nothing -> raiseIO# exception

-- | Catch the exceptions of one type, and give the handler the context of
-- the exception. The handler does not add a 'WhileHandling' annotation.
catchNoPropagate :: (Exception e) => IO a -> (ExceptionWithContext e -> IO a) -> IO a
catchNoPropagate (IO action) handler =
  IO (catch# action handler')
  where
    handler' exception =
      case fromException exception of
        Just selected -> unIOAction (handler selected)
        Nothing -> raiseIO# exception

unIOAction :: IO a -> State# RealWorld -> (# State# RealWorld, a #)
unIOAction (IO action) = action
