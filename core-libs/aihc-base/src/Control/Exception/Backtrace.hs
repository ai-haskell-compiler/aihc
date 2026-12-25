-- | Control of the backtrace mechanisms of exceptions.
--
-- As in GHC 9.12, only the 'HasCallStackBacktrace' mechanism is enabled.
-- aihc has no other mechanism, and it cannot change the enabled set.
-- Thus, a request to enable or disable a mechanism does nothing.
module Control.Exception.Backtrace
  ( BacktraceMechanism (..),
    getBacktraceMechanismState,
    setBacktraceMechanismState,
    Backtraces,
    displayBacktraces,
    collectBacktraces,
  )
where

import GHC.Internal.Base (Monad (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Exception.Backtrace (Backtraces (..), displayBacktraces)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Stack (callStack)
import GHC.Internal.Stack.Types (HasCallStack)

-- | A mechanism that collects a backtrace when an exception is thrown.
data BacktraceMechanism
  = -- | The cost-centre stack of the profiler.
    CostCentreBacktrace
  | -- | The 'GHC.Stack.HasCallStack' call stack.
    HasCallStackBacktrace
  | -- | The native execution stack.
    ExecutionBacktrace
  | -- | The info table provenance entries.
    IPEBacktrace

-- | Return whether a backtrace mechanism is enabled.
-- On aihc, only 'HasCallStackBacktrace' is enabled.
getBacktraceMechanismState :: BacktraceMechanism -> IO Bool
getBacktraceMechanismState HasCallStackBacktrace = return True
getBacktraceMechanismState _ = return False

-- | Enable or disable a backtrace mechanism.
-- On aihc, this operation does nothing.
setBacktraceMechanismState :: BacktraceMechanism -> Bool -> IO ()
setBacktraceMechanismState _ _ = return ()

-- | Collect the backtraces of the enabled mechanisms at this point.
collectBacktraces :: (HasCallStack) => IO Backtraces
collectBacktraces = return (Backtraces callStack)
