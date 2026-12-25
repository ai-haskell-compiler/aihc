{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- GHC declares ErrorCall with data, and its evaluation behavior must agree.

-- | The 'Exception' class, 'ErrorCall', and the functions that raise exceptions.
module GHC.Internal.Exception
  ( Exception (..),
    SomeException (..),
    ArithException (..),
    ErrorCall (.., ErrorCallWithLocation),
    divZeroException,
    overflowException,
    ratioZeroDenomException,
    underflowException,
    errorCallException,
    errorCallWithCallStackException,
    throw,
    CallStack,
    getCallStack,
    prettyCallStack,
    prettyCallStackLines,
    SrcLoc (..),
    prettySrcLoc,
  )
where

import GHC.Internal.Exception.Type
  ( ArithException (..),
    Exception (..),
    SomeException (..),
    divZeroException,
    overflowException,
    ratioZeroDenomException,
    underflowException,
  )
import GHC.Internal.Base (String, otherwise, (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Exception.Backtrace (Backtraces (..), withBacktrace)
import GHC.Internal.Exception.Type (addExceptionContext)
import GHC.Internal.Stack (prettyCallStack, prettyCallStackLines, prettySrcLoc)
import GHC.Prim (raise#)
import GHC.Prim.Show (Show (..), ShowS)
import GHC.Internal.Stack.Types (CallStack, HasCallStack, SrcLoc (..), freezeCallStack, getCallStack)
import GHC.Types (List (..), Ordering (..), RuntimeRep, TYPE)

-- | Raise an exception in pure code. As in GHC 9.12, the exception gets
-- the call stack in its context when 'backtraceDesired' is 'True'. As in
-- GHC, the result can have each runtime representation, for example the
-- unboxed tuple of @f :: T -> (# a #)@.
throw :: forall (r :: RuntimeRep) (a :: TYPE r) e. (HasCallStack, Exception e) => e -> a
throw exception = raise# (toExceptionWithBacktrace exception)

-- | GHC 9.12 gives 'throw' a call stack that is not frozen. Thus, the
-- backtrace of 'throw' also shows the calls of these two functions. aihc
-- has the same two functions, so that the backtrace has the same frames.
-- In GHC, the two functions are in @IO@. Here they are pure, because the
-- call stack is the only backtrace that aihc collects.
toExceptionWithBacktrace :: (HasCallStack, Exception e) => e -> SomeException
toExceptionWithBacktrace exception
  | backtraceDesired exception = addExceptionContext collectExceptionAnnotation (toException exception)
  | otherwise = toException exception

collectExceptionAnnotation :: (HasCallStack) => Backtraces
collectExceptionAnnotation = Backtraces ?callStack

-- | The exception that 'GHC.Err.error' raises, as in GHC 9.12. The call
-- stack of the call site is not part of the value. 'error' puts it into the
-- exception context, where the top handler shows it.
data ErrorCall = ErrorCall String

instance Eq ErrorCall where
  ErrorCall left == ErrorCall right = left == right

-- | The order of the messages. The 'Ord' instance of lists is in the
-- "Prelude", which sits above this module.
instance Ord ErrorCall where
  compare (ErrorCall left) (ErrorCall right) = compareString left right

compareString :: String -> String -> Ordering
compareString [] [] = EQ
compareString [] _ = LT
compareString _ [] = GT
compareString (left : lefts) (right : rights) =
  case compare left right of
    EQ -> compareString lefts rights
    other -> other

-- | The old constructor with a location, as in GHC 9.12. A match gives an
-- error for the location, and a construction ignores the location.
pattern ErrorCallWithLocation :: String -> String -> ErrorCall
pattern ErrorCallWithLocation message location <- (errorCallWithLocationView -> (message, location))
  where
    ErrorCallWithLocation message _ = ErrorCall message

{-# COMPLETE ErrorCallWithLocation #-}

errorCallWithLocationView :: ErrorCall -> (String, String)
errorCallWithLocationView (ErrorCall message) =
  ( message,
    errorWithoutContext "ErrorCallWithLocation has been deprecated in favour of ErrorCall (which does not have a location). Backtraces are now handled by the backtrace exception mechanisms exclusively."
  )

-- | Raise an 'ErrorCall' without a call stack. "GHC.Err" sits above this
-- module.
errorWithoutContext :: String -> a
errorWithoutContext message = raise# (toException (ErrorCall message))

instance Show ErrorCall where
  showsPrec _ (ErrorCall message) = showString message

instance Exception ErrorCall

-- | The exception of an 'GHC.Err.errorWithoutStackTrace' call.
errorCallException :: String -> SomeException
errorCallException message = toException (ErrorCall message)

-- | The exception of an 'GHC.Err.error' call. The call stack of the call site
-- is in the exception context.
errorCallWithCallStackException :: String -> CallStack -> SomeException
errorCallWithCallStackException message stack =
  withBacktrace (freezeCallStack stack) (ErrorCall message)

-- | 'GHC.Show.showString'. That module sits above this one, because it uses
-- 'GHC.Err.error'.
showString :: String -> ShowS
showString value suffix = value ++ suffix
