{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | The IO exception types. The IO error type lives in
-- "GHC.Internal.IO.Types".
module GHC.Internal.IO.Exception
  ( BlockedIndefinitelyOnMVar (..),
    blockedIndefinitelyOnMVar,
    BlockedIndefinitelyOnSTM (..),
    blockedIndefinitelyOnSTM,
    Deadlock (..),
    FixIOException (..),
    AllocationLimitExceeded (..),
    allocationLimitExceeded,
    AssertionFailed (..),
    CompactionFailed (..),
    SomeAsyncException (..),
    asyncExceptionToException,
    asyncExceptionFromException,
    AsyncException (..),
    stackOverflow,
    heapOverflow,
    ArrayException (..),
    IOException (..),
    IOError,
    IOErrorType (..),
    ioException,
    ioError,
    userError,
    unsupportedOperation,
    ExitCode (..),
  )
where

import Data.Typeable.Internal (cast)
import GHC.Internal.Base (Alternative (..), MonadPlus, String, (.))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Exception.Type (Exception (..), SomeException)
import GHC.Internal.IO.Throw (catchException)
import GHC.Internal.Int (Int)
import GHC.Types (IO)
import GHC.Internal.IO.Types
  ( IOErrorType (..),
    IOException (..),
    ioError,
    ioException,
    unsupportedOperation,
    userError,
  )
import GHC.Internal.Read (Read)
import GHC.Internal.Show (Show (..), showString)
import GHC.Prim.Exception (CompactionFailed (..))

-- | The type of an IO error.
-- This is another name for 'IOException'.
type IOError = IOException

-- | The process exit status shared with "System.Exit".
data ExitCode
  -- | The program ends with success.
  = ExitSuccess
  -- | The program ends with failure. The number is the exit status.
  | ExitFailure Int
  deriving stock (Eq, Ord, Read, Show)

instance Exception ExitCode where
  displayException = show

-- | The exception for a thread that blocks on an 'MVar' operation and can never continue.
data BlockedIndefinitelyOnMVar = BlockedIndefinitelyOnMVar

instance Exception BlockedIndefinitelyOnMVar

instance Show BlockedIndefinitelyOnMVar where
  showsPrec _ BlockedIndefinitelyOnMVar = showString "thread blocked indefinitely in an MVar operation"

-- | 'BlockedIndefinitelyOnMVar' as a 'SomeException'.
blockedIndefinitelyOnMVar :: SomeException
blockedIndefinitelyOnMVar = toException BlockedIndefinitelyOnMVar

-- | The exception for a thread that blocks in an STM transaction and can never continue.
data BlockedIndefinitelyOnSTM = BlockedIndefinitelyOnSTM

instance Exception BlockedIndefinitelyOnSTM

instance Show BlockedIndefinitelyOnSTM where
  showsPrec _ BlockedIndefinitelyOnSTM = showString "thread blocked indefinitely in an STM transaction"

-- | 'BlockedIndefinitelyOnSTM' as a 'SomeException'.
blockedIndefinitelyOnSTM :: SomeException
blockedIndefinitelyOnSTM = toException BlockedIndefinitelyOnSTM

-- | The exception that stands for a deadlock between threads.
data Deadlock = Deadlock

instance Exception Deadlock

instance Show Deadlock where
  showsPrec _ Deadlock = showString "<<deadlock>>"

-- | The exception that 'System.IO.fixIO' throws when the function reads its
-- argument before the function gives its result.
data FixIOException = FixIOException

instance Exception FixIOException

instance Show FixIOException where
  showsPrec _ FixIOException = showString "cyclic evaluation in fixIO"

-- | The asynchronous exception for a thread that goes over its allocation limit.
data AllocationLimitExceeded = AllocationLimitExceeded

instance Exception AllocationLimitExceeded where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

instance Show AllocationLimitExceeded where
  showsPrec _ AllocationLimitExceeded = showString "allocation limit exceeded"

-- | 'AllocationLimitExceeded' as a 'SomeException'.
allocationLimitExceeded :: SomeException
allocationLimitExceeded = toException AllocationLimitExceeded

-- | The exception for a failed assertion.
-- The text is the message.
newtype AssertionFailed = AssertionFailed String

instance Exception AssertionFailed

instance Show AssertionFailed where
  showsPrec _ (AssertionFailed message) = showString message

-- | The parent of every asynchronous exception.
data SomeAsyncException = forall e. (Exception e) => SomeAsyncException e

instance Show SomeAsyncException where
  showsPrec _ (SomeAsyncException exception) = showString (displayException exception)

instance Exception SomeAsyncException

-- | Wrap the exception in 'SomeAsyncException' and convert it to 'SomeException'.
-- Use it as 'toException' for an asynchronous exception type.
asyncExceptionToException :: (Exception e) => e -> SomeException
asyncExceptionToException = toException . SomeAsyncException

-- | Get an exception of type @e@ from a 'SomeException' that holds a 'SomeAsyncException'.
-- Return 'Nothing' if the value does not hold one or if the type is different.
asyncExceptionFromException :: (Exception e) => SomeException -> Maybe e
asyncExceptionFromException exception =
  case fromException exception of
    Nothing -> Nothing
    Just wrapped ->
      case wrapped of
        SomeAsyncException inner -> cast inner

-- | An asynchronous exception that the runtime or another thread can raise.
data AsyncException
  -- | The stack of the thread is too large.
  = StackOverflow
  -- | The heap is too large.
  | HeapOverflow
  -- | Another thread asks this thread to stop.
  | ThreadKilled
  -- | The user interrupts the program.
  | UserInterrupt

asyncExceptionTag :: AsyncException -> Int
asyncExceptionTag StackOverflow = 0
asyncExceptionTag HeapOverflow = 1
asyncExceptionTag ThreadKilled = 2
asyncExceptionTag UserInterrupt = 3

instance Eq AsyncException where
  left == right = asyncExceptionTag left == asyncExceptionTag right

instance Ord AsyncException where
  compare left right = compare (asyncExceptionTag left) (asyncExceptionTag right)

instance Exception AsyncException where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

instance Show AsyncException where
  showsPrec _ StackOverflow = showString "stack overflow"
  showsPrec _ HeapOverflow = showString "heap overflow"
  showsPrec _ ThreadKilled = showString "thread killed"
  showsPrec _ UserInterrupt = showString "user interrupt"

-- | 'StackOverflow' as a 'SomeException'.
stackOverflow :: SomeException
stackOverflow = toException StackOverflow

-- | 'HeapOverflow' as a 'SomeException'.
heapOverflow :: SomeException
heapOverflow = toException HeapOverflow

-- | An exception for an array operation.
-- The text of each constructor is a message.
data ArrayException
  -- | An index is outside the bounds of the array.
  = IndexOutOfBounds String
  -- | The array element at the index has no value.
  | UndefinedElement String

instance Eq ArrayException where
  IndexOutOfBounds left == IndexOutOfBounds right = left == right
  UndefinedElement left == UndefinedElement right = left == right
  _ == _ = False

instance Exception ArrayException

instance Show ArrayException where
  showsPrec _ (IndexOutOfBounds message) =
    showString "array index out of range" . describe message
  showsPrec _ (UndefinedElement message) =
    showString "undefined array element" . describe message

describe :: String -> String -> String
describe [] = showString ""
describe message = showString ": " . showString message

-- | Match GHC: 'empty' throws a user error and '<|>' catches only an 'IOError'.
instance Alternative IO where
  empty = ioError (userError "mzero")
  first <|> second = first `catchException` \(_ :: IOError) -> second

instance MonadPlus IO
