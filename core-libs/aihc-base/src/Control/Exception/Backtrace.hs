-- | Control of the backtrace mechanisms of exceptions.
--
-- The aihc runtime does not collect backtraces yet.
-- Thus, no mechanism is enabled, and a request to enable one does nothing.
module Control.Exception.Backtrace
  ( BacktraceMechanism (..),
    getBacktraceMechanismState,
    setBacktraceMechanismState,
  )
where

import Prelude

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
-- On aihc, the value is always 'False'.
getBacktraceMechanismState :: BacktraceMechanism -> IO Bool
getBacktraceMechanismState _ = return False

-- | Enable or disable a backtrace mechanism.
-- On aihc, this operation does nothing.
setBacktraceMechanismState :: BacktraceMechanism -> Bool -> IO ()
setBacktraceMechanismState _ _ = return ()
