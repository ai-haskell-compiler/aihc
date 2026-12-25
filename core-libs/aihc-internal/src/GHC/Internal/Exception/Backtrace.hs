-- | The backtrace annotation of an exception, as in GHC 9.12. This module
-- is hidden, because its names are not those of GHC.
module GHC.Internal.Exception.Backtrace
  ( Backtraces (..),
    displayBacktraces,
    withBacktrace,
  )
where

import GHC.Internal.Base (String, otherwise, (++))
import GHC.Internal.Exception.Context (ExceptionAnnotation (..))
import GHC.Internal.Exception.Type (Exception (..), SomeException, addExceptionContext)
import GHC.Internal.Stack (prettyCallStackLines)
import GHC.Internal.Stack.Types (CallStack)
import GHC.Types (List (..))

-- | The backtraces in the context of an exception, as in GHC 9.12. aihc
-- collects only the 'HasCallStack' backtrace.
newtype Backtraces = Backtraces CallStack

instance ExceptionAnnotation Backtraces where
  displayExceptionAnnotation = displayBacktraces

-- | The text of the backtraces. As in GHC, each line of the text ends with
-- a newline.
displayBacktraces :: Backtraces -> String
displayBacktraces (Backtraces stack) =
  case prettyCallStackLines stack of
    _ : frames -> unlines ("HasCallStack backtrace:" : frames)
    [] -> unlines ["HasCallStack backtrace:"]

unlines :: [String] -> String
unlines [] = []
unlines (line : rest) = line ++ ('\n' : unlines rest)

-- | Convert the exception, and add the call stack to its context when
-- 'backtraceDesired' is 'True'. The call stack must be frozen. This is the
-- work of @toExceptionWithBacktrace@ under @withFrozenCallStack@ in GHC
-- 9.12. 'GHC.IO.throwIO' and 'GHC.Err.error' use it.
withBacktrace :: (Exception e) => CallStack -> e -> SomeException
withBacktrace stack exception
  | backtraceDesired exception = addExceptionContext (Backtraces stack) (toException exception)
  | otherwise = toException exception
