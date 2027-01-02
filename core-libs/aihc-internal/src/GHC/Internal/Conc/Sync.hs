{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Green threads, software transactional memory, and runtime settings.
module GHC.Internal.Conc.Sync
  ( ThreadId (..),
    forkIO,
    fromThreadId,
    killThread,
    labelThread,
    listThreads,
    myThreadId,
    showThreadId,
    threadLabel,
    throwTo,
    yield,
    ThreadStatus (..),
    BlockReason (..),
    threadStatus,
    STM (..),
    TVar (..),
    atomically,
    retry,
    orElse,
    throwSTM,
    catchSTM,
    newTVar,
    newTVarIO,
    readTVar,
    readTVarIO,
    writeTVar,
    unsafeIOToSTM,
    getNumCapabilities,
    setNumCapabilities,
    threadCapability,
    getNumProcessors,
    numCapabilities,
    par,
    pseq,
    withMVar,
    modifyMVar_,
    setAllocationCounter,
    getAllocationCounter,
    enableAllocationLimit,
    disableAllocationLimit,
    setUncaughtExceptionHandler,
    getUncaughtExceptionHandler,
    reportError,
    sharedCAF,
    mkWeakThreadId,
  )
where

import Aihc.Prim.IO (stmWait#)
import GHC.Internal.Base (Alternative (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), String, ($), (.))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Control.Concurrent.MVar (modifyMVar_, withMVar)
import GHC.Internal.Control.Monad (MonadPlus (..), ap, liftM2)
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Err (error)
import GHC.Internal.Exception (Exception (..), SomeException)
import GHC.Internal.Foreign.Ptr (Ptr, castPtr)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO (IO (..), catch, mask)
import GHC.Internal.IO.Exception (AsyncException (ThreadKilled), BlockedIndefinitelyOnMVar (..), BlockedIndefinitelyOnSTM (..))
import GHC.Internal.IO.Handle.Text (hPutStrLn)
import GHC.Internal.IO.StdHandles (stderr)
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Int (Int64)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Show (Show (..), showString)
import GHC.Internal.Stable (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import GHC.Internal.Word (Word64 (..))
import GHC.Internal.Weak (Weak (..))
import GHC.Prim
import GHC.Prim (seq)
import GHC.Types (Int (I#))

infixr 0 `par`, `pseq`

-- | Make a spark for the first argument and give the second argument. Another
-- capability can evaluate the spark when it has no other work.
--
-- The compiler knows no effect of the primitive, thus it does not evaluate
-- the second argument before the call.
par :: a -> b -> b
par value result = case aihcSpark# value realWorld# of
  _ -> result

-- | Evaluate the first argument before the second argument.
--
-- The compiler can change the order of a 'seq' when the second argument is
-- strict in the first. It does not change the order of 'seq#'.
pseq :: a -> b -> b
pseq value result = case seq# value realWorld# of
  (# _, _ #) -> result

-- | An opaque green-thread identifier.
data ThreadId = ThreadId ThreadId#

-- | The number of a green thread.
--
-- The runtime gives a different number to each green thread. The numbers start
-- at one, and the main thread has the number one. The runtime does not give the
-- number of a thread to another thread later. The number is not related to an
-- operating-system thread.
fromThreadId :: ThreadId -> Word64
fromThreadId (ThreadId threadId) = W64# (aihcThreadIdNumber# threadId)

-- | Read the number of a green thread.
--
-- GHC uses a foreign call to its runtime for this operation. The aihc foreign
-- interface accepts only C types, and a thread is a runtime object. Thus aihc
-- uses a primitive, and GHC.Prim does not export it.
foreign import prim aihcThreadIdNumber# :: ThreadId# -> Word64#

instance Eq ThreadId where
  left == right = fromThreadId left == fromThreadId right

instance Ord ThreadId where
  compare left right = compare (fromThreadId left) (fromThreadId right)

instance Show ThreadId where
  showsPrec precedence threadId =
    showString "ThreadId " . showsPrec precedence (fromThreadId threadId)

-- | Show a green-thread identifier.
showThreadId :: ThreadId -> String
showThreadId = show

-- | The identifier of the green thread that runs this action.
myThreadId :: IO ThreadId
myThreadId =
  IO
    ( \state ->
        case myThreadId# state of
          (# nextState, threadId #) -> (# nextState, ThreadId threadId #)
    )

-- | Schedule an action on a new green thread. As in GHC, an exception that
-- the action does not catch ends only the new thread, and the uncaught
-- exception handler reports it.
forkIO :: IO () -> IO ThreadId
forkIO action = forkIOWithoutHandler (action `catch` childHandler)

-- | Report an exception that ends a forked thread. As in GHC, the handler
-- reports nothing for a thread that was killed or blocked forever. If the
-- report raises an exception, the handler reports that exception.
childHandler :: SomeException -> IO ()
childHandler exception = catch (reportChildException exception) childHandler

reportChildException :: SomeException -> IO ()
reportChildException exception
  | Just ThreadKilled <- fromException exception = return ()
  | Just BlockedIndefinitelyOnMVar <- fromException exception = return ()
  | Just BlockedIndefinitelyOnSTM <- fromException exception = return ()
  | otherwise = reportError exception

-- | Give the exception to the uncaught exception handler.
reportError :: SomeException -> IO ()
reportError exception = do
  handler <- getUncaughtExceptionHandler
  handler exception

-- | The handler of the exceptions that a thread does not catch. At the
-- start of the program, the top handler sets the GHC report format. This
-- initial value only writes the message to the standard error.
uncaughtExceptionHandler :: IORef (SomeException -> IO ())
uncaughtExceptionHandler = unsafePerformIO (newIORef writeException)
{-# NOINLINE uncaughtExceptionHandler #-}

writeException :: SomeException -> IO ()
writeException exception = hPutStrLn stderr (displayException exception)

-- | Set the handler of the exceptions that a thread does not catch.
setUncaughtExceptionHandler :: (SomeException -> IO ()) -> IO ()
setUncaughtExceptionHandler = writeIORef uncaughtExceptionHandler

-- | Get the handler of the exceptions that a thread does not catch.
getUncaughtExceptionHandler :: IO (SomeException -> IO ())
getUncaughtExceptionHandler = readIORef uncaughtExceptionHandler

forkIOWithoutHandler :: IO () -> IO ThreadId
forkIOWithoutHandler (IO action) =
  IO
    ( \state ->
        -- Explicit GRIN apply does not enter operands, and unpacking the IO
        -- newtype alone does not enter its state transformer.
        seq
          action
          ( case fork# action state of
              (# nextState, threadId #) -> (# nextState, ThreadId threadId #)
          )
    )

-- | Raise an exception in a thread. As in GHC, the call returns when the
-- target takes the exception. A target that is masked takes it when it
-- unmasks, or when it waits while it is masked interruptibly.
throwTo :: (Exception e) => ThreadId -> e -> IO ()
throwTo (ThreadId target) exception =
  IO (\state -> case killThread# target (toException exception) state of next -> (# next, () #))

-- | Give a label to a green thread.
--
-- GHC keeps the label in its runtime for debug tools and 'threadLabel'.
-- The aihc runtime has no storage for thread labels. Thus this operation
-- does nothing, and 'threadLabel' does not find the label.
labelThread :: ThreadId -> String -> IO ()
labelThread _ _ = return ()

-- | Read the label of a green thread.
--
-- The aihc runtime has no storage for thread labels, and 'labelThread'
-- does nothing. Thus each thread has no label, and the result is always
-- 'Nothing'. GHC gives the same result for a thread without a label.
threadLabel :: ThreadId -> IO (Maybe String)
threadLabel _ = return Nothing

-- | List the threads that are alive.
--
-- GHC reads all threads from its runtime. The aihc runtime has no operation
-- that lists its threads. Thus the result contains only the calling thread.
-- GHC also gives only a snapshot for debug tools.
listThreads :: IO [ThreadId]
listThreads = fmap (: []) myThreadId

-- | The reason that a thread cannot run.
data BlockReason
  = -- | The thread waits on an MVar.
    BlockedOnMVar
  | -- | The thread waits for a different thread to evaluate a thunk.
    BlockedOnBlackHole
  | -- | The thread waits until a different thread takes its exception.
    BlockedOnException
  | -- | The thread waits for a change of a transaction variable.
    BlockedOnSTM
  | -- | The thread waits for a foreign call.
    BlockedOnForeignCall
  | -- | The thread waits for a different event, for example IO or a timer.
    BlockedOnOther
  deriving (Eq, Ord, Show)

-- | The state of a thread.
data ThreadStatus
  = -- | The thread runs or can run.
    ThreadRunning
  | -- | The thread ended.
    ThreadFinished
  | -- | The thread waits.
    ThreadBlocked BlockReason
  | -- | The thread ended with an exception that it did not catch.
    ThreadDied
  deriving (Eq, Ord, Show)

-- | Read the state of a thread. The result is a snapshot, because the
-- thread can change its state at the same time.
--
-- 'forkIO' catches each exception of the new thread, thus the thread ends
-- with 'ThreadFinished', as in GHC. The aihc runtime does not record a
-- different end, thus the result is never 'ThreadDied'.
threadStatus :: ThreadId -> IO ThreadStatus
threadStatus (ThreadId threadId) =
  IO
    ( \state ->
        case aihcThreadStatus# threadId state of
          (# nextState, code #) -> (# nextState, decodeThreadStatus (I# code) #)
    )

-- | Decode the AIHC_BLOCKED_ values of the runtime.
decodeThreadStatus :: Int -> ThreadStatus
decodeThreadStatus code =
  case code of
    0 -> ThreadRunning
    1 -> ThreadBlocked BlockedOnMVar
    2 -> ThreadBlocked BlockedOnBlackHole
    4 -> ThreadBlocked BlockedOnSTM
    5 -> ThreadBlocked BlockedOnException
    6 -> ThreadFinished
    _ -> ThreadBlocked BlockedOnOther

-- | Read the state of a thread from the runtime.
--
-- GHC has the primitive threadStatus#, which gives three values. The aihc
-- runtime gives only one value, thus aihc uses a different primitive.
foreign import prim aihcThreadStatus# :: ThreadId# -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | Raise 'ThreadKilled' in a thread.
killThread :: ThreadId -> IO ()
killThread thread = throwTo thread ThreadKilled

-- | Cooperatively yield to the next runnable green thread.
yield :: IO ()
yield =
  IO
    ( \state ->
        case yield# state of
          nextState -> (# nextState, () #)
    )

-- | An action in a transaction. Run it with 'atomically'.
newtype STM a = STM (State# RealWorld -> (# State# RealWorld, a #))

-- | A transaction variable. Only a transaction can read or write it,
-- except for 'newTVarIO' and 'readTVarIO'.
data TVar a = TVar (TVar# RealWorld a)

instance Eq (TVar a) where
  TVar left == TVar right = case sameTVar# left right of
    0# -> False
    _ -> True

instance Functor STM where
  fmap function (STM action) = STM $ \state ->
    case action state of
      (# next, value #) -> (# next, function value #)

instance Applicative STM where
  pure value = STM (# ,value #)
  (<*>) = ap

instance Monad STM where
  STM action >>= next = STM $ \state ->
    case action state of
      (# nextState, value #) -> case next value of
        STM continuation -> continuation nextState

instance Alternative STM where
  empty = retry
  (<|>) = orElse

instance MonadPlus STM where
  mzero = retry
  mplus = orElse

instance (Semigroup a) => Semigroup (STM a) where
  (<>) = liftM2 (<>)

instance (Monoid a) => Monoid (STM a) where
  mempty = pure mempty

-- | Retry has a private exception type. catchSTM must let it pass.
data Retry = Retry

instance Show Retry where
  show Retry = "STM retry"

instance Exception Retry

-- | A transaction whose reads no longer hold runs again. Conflict has a
-- private exception type too, and catchSTM must let it pass.
data Conflict = Conflict

instance Show Conflict where
  show Conflict = "STM conflict"

instance Exception Conflict

-- | Run an 'IO' action in a transaction. The transaction does not undo its effects.
unsafeIOToSTM :: IO a -> STM a
unsafeIOToSTM (IO action) = STM action

stmToIO :: STM a -> IO a
stmToIO (STM action) = IO action

-- | A failed action drops all writes since this savepoint. A failure or a
-- commit whose reads no longer hold raises Conflict.
--
-- The begin, the handler, and the commit run masked, so an asynchronous
-- exception cannot leave a transaction open. The action runs with the
-- masking state of the caller.
transaction :: IO a -> IO a
transaction action = mask $ \restore -> do
  IO (\state -> case stmBegin# state of next -> (# next, () #))
  result <- catchPrimitive (restore action) abort
  committed <-
    IO
      ( \state -> case stmCommit# state of
          (# next, flag #) -> (# next, case flag of 0# -> False; _ -> True #)
      )
  if committed then return result else raisePrimitive (toException Conflict)
  where
    abort :: SomeException -> IO a
    abort exception = do
      valid <-
        IO
          ( \state -> case stmAbort# state of
              (# next, flag #) -> (# next, case flag of 0# -> False; _ -> True #)
          )
      if valid then raisePrimitive exception else raisePrimitive (toException Conflict)

-- | Run a transaction as one step.
-- If the reads of the transaction no longer hold at the end, the transaction
-- runs again. If the transaction calls 'retry', this function waits for
-- a change and then runs it again. If no change can come, it raises
-- 'BlockedIndefinitelyOnSTM'. A call inside a transaction raises an error.
atomically :: STM a -> IO a
atomically action = do
  active <-
    IO
      ( \state -> case stmActive# state of
          (# next, flag #) -> (# next, case flag of 0# -> False; _ -> True #)
      )
  if active
    then error "atomically: nested transaction"
    else catchPrimitive (catchPrimitive (transaction (stmToIO action)) conflict) blocked
  where
    conflict Conflict = atomically action
    blocked Retry = do
      changed <-
        IO
          ( \state -> case stmWait# state of
              (# next, flag #) -> (# next, case flag of 0# -> False; _ -> True #)
          )
      if changed then atomically action else raisePrimitive (toException BlockedIndefinitelyOnSTM)

-- | Give up the transaction and wait until a variable that it read changes.
-- 'orElse' can catch this.
retry :: STM a
retry = unsafeIOToSTM (raisePrimitive (toException Retry))

-- | Run the first transaction. If it calls 'retry', drop its writes
-- and run the second transaction.
orElse :: STM a -> STM a -> STM a
orElse first second =
  unsafeIOToSTM
    $ catchPrimitive (transaction (stmToIO first)) (\Retry -> stmToIO second)

-- | As in GHC 9.12, the exception gets no backtrace.
throwSTM :: (Exception e) => e -> STM a
throwSTM exception = unsafeIOToSTM (raisePrimitive (toException exception))

-- | Run a transaction and handle the exceptions of one type.
-- If the handler runs, the writes of the transaction are dropped.
-- The handler does not catch 'retry'.
catchSTM :: (Exception e) => STM a -> (e -> STM a) -> STM a
catchSTM action handler =
  unsafeIOToSTM
    $ catchPrimitive (transaction (stmToIO action)) select
  where
    select exception = case fromException exception of
      Just Retry -> raisePrimitive exception
      Nothing -> case fromException exception of
        Just Conflict -> raisePrimitive exception
        Nothing -> case fromException exception of
          Just selected -> stmToIO (handler selected)
          Nothing -> raisePrimitive exception

-- | Catch the exceptions of one type, as the STM primitives of GHC do. The
-- handler adds no annotation, and other exceptions continue upward with
-- their context.
catchPrimitive :: (Exception e) => IO a -> (e -> IO a) -> IO a
catchPrimitive (IO action) handler = IO (catch# action handler')
  where
    handler' exception =
      case fromException exception of
        Just selected -> case handler selected of IO run -> run
        Nothing -> raiseIO# exception

-- | Raise the exception with its context and without a new backtrace, as
-- the STM primitives of GHC do.
raisePrimitive :: SomeException -> IO a
raisePrimitive exception = IO (raiseIO# exception)

-- | Make a transaction variable with an initial value.
newTVar :: a -> STM (TVar a)
newTVar value = unsafeIOToSTM (newTVarIO value)

-- | Make a transaction variable with an initial value, outside a transaction.
newTVarIO :: a -> IO (TVar a)
newTVarIO value = IO $ \state ->
  case newTVar# value state of
    (# next, variable #) -> (# next, TVar variable #)

-- | Read the value of a transaction variable.
readTVar :: TVar a -> STM a
readTVar (TVar variable) = STM (readTVar# variable)

-- | Read the value of a transaction variable, outside a transaction.
readTVarIO :: TVar a -> IO a
readTVarIO (TVar variable) = IO (readTVarIO# variable)

-- | Write a value to a transaction variable.
writeTVar :: TVar a -> a -> STM ()
writeTVar (TVar variable) value = STM $ \state ->
  case writeTVar# variable value state of
    next -> (# next, () #)

-- | The number of Haskell threads that can run at the same time. The RTS
-- option @-N@ sets this number. The default is one.
getNumCapabilities :: IO Int
getNumCapabilities = capabilityCount

-- | Set the number of capabilities. The runtime cannot change the number of
-- capabilities after it starts. Thus this function does nothing.
setNumCapabilities :: Int -> IO ()
setNumCapabilities _ = return ()

-- | Give the capability of a thread, and whether the thread stays on that
-- capability. The runtime does not tell the capability of a thread, thus
-- this gives capability 0. The runtime can move each thread to a different
-- capability, thus no thread stays on its capability.
threadCapability :: ThreadId -> IO (Int, Bool)
threadCapability _ = return (0, False)

foreign import ccall unsafe "aihc_capability_count"
  capabilityCount :: IO Int

-- | The number of processors of the machine.
getNumProcessors :: IO Int
getNumProcessors = processorCount

foreign import ccall unsafe "aihc_processor_count"
  processorCount :: IO Int

-- | The number of capabilities when the program starts. See
-- 'getNumCapabilities'.
numCapabilities :: Int
numCapabilities = unsafePerformIO getNumCapabilities
{-# NOINLINE numCapabilities #-}

-- | Set the allocation counter of the current thread.
-- On aihc, this operation does nothing.
setAllocationCounter :: Int64 -> IO ()
setAllocationCounter _ = return ()

-- | Return the allocation counter of the current thread.
-- On aihc, the value is always 0.
getAllocationCounter :: IO Int64
getAllocationCounter = return 0

-- | Enable the allocation limit of the current thread.
-- On aihc, this operation does nothing.
enableAllocationLimit :: IO ()
enableAllocationLimit = return ()

-- | Disable the allocation limit of the current thread.
-- On aihc, this operation does nothing.
disableAllocationLimit :: IO ()
disableAllocationLimit = return ()

-- | Share one value between all copies of a library in a process.
--
-- The action is a C function that keeps one pointer for the process. If it has
-- no pointer, it stores its argument and gives it back. If it has a pointer,
-- it gives that pointer. Thus, each copy of the library gets the first value.
sharedCAF :: a -> (Ptr a -> IO (Ptr a)) -> IO a
sharedCAF value getOrSet =
  mask $ \_ -> do
    own <- newStablePtr value
    let ownPointer = castPtr (castStablePtrToPtr own)
    shared <- getOrSet ownPointer
    if shared == ownPointer
      then return value
      else do
        freeStablePtr own
        deRefStablePtr (castPtrToStablePtr (castPtr shared))

-- | Make a weak pointer to a thread.
mkWeakThreadId :: ThreadId -> IO (Weak ThreadId)
mkWeakThreadId thread@(ThreadId rawThread) =
  IO
    ( \state ->
        case mkWeakNoFinalizer# rawThread thread state of
          (# nextState, weak #) -> (# nextState, Weak weak #)
    )
