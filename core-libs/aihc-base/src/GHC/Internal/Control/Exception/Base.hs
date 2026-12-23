{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}

-- The export list bundles the ErrorCall pattern with its type. The GHC
-- parser needs PatternSynonyms for that export form.

-- | The basic exception types and the operations to throw, catch, and clean up after them.
module GHC.Internal.Control.Exception.Base
  ( Exception (..),
    SomeException (..),
    ArithException (..),
    ErrorCall (.., ErrorCall),
    IOException,
    ioError,
    ArrayException (..),
    AssertionFailed (..),
    AsyncException (..),
    SomeAsyncException (..),
    asyncExceptionToException,
    asyncExceptionFromException,
    BlockedIndefinitelyOnMVar (..),
    BlockedIndefinitelyOnSTM (..),
    Deadlock (..),
    FixIOException (..),
    AllocationLimitExceeded (..),
    NestedAtomically (..),
    NoMethodError (..),
    NonTermination (..),
    PatternMatchFail (..),
    RecConError (..),
    RecSelError (..),
    RecUpdError (..),
    TypeError (..),
    CompactionFailed (..),
    catch,
    catchJust,
    evaluate,
    handle,
    handleJust,
    throw,
    throwIO,
    throwTo,
    try,
    tryJust,
    mapException,
    onException,
    finally,
    bracket,
    bracket_,
    bracketOnError,
    assert,
    mask,
    mask_,
    uninterruptibleMask,
    uninterruptibleMask_,
    MaskingState (..),
    getMaskingState,
    noMethodBindingError,
    patError,
    recConError,
    recSelError,
  )
where

import GHC.CString (unpackCStringUtf8#)
import GHC.Internal.Conc.Sync (throwTo)
import GHC.Internal.Exception (ArithException (..), ErrorCall (..), Exception (..), SomeException (..), throw)
import GHC.Internal.IO (MaskingState (..), bracket, catch, evaluate, finally, getMaskingState, mask, mask_, onException, throwIO, uninterruptibleMask, uninterruptibleMask_)
import GHC.Internal.IO.Exception
  ( AllocationLimitExceeded (..),
    ArrayException (..),
    AssertionFailed (..),
    AsyncException (..),
    BlockedIndefinitelyOnMVar (..),
    BlockedIndefinitelyOnSTM (..),
    CompactionFailed (..),
    Deadlock (..),
    FixIOException (..),
    IOException,
    SomeAsyncException (..),
    asyncExceptionFromException,
    asyncExceptionToException,
    ioError,
  )
import GHC.Internal.IO.Unsafe (unsafePerformIO)
import GHC.Internal.Base (Applicative (..), Maybe (..), Monad (..), String, const, (++), (.))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Exception.Type (ExceptionWithContext (..), WhileHandling (..))
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (ioError)
import GHC.Internal.IO.Throw (annotateIO, catchNoPropagate, rethrowIO)
import GHC.Internal.List (break)
import GHC.Internal.Show (Show (..), showString)
import GHC.Prim (Addr#)
import GHC.Internal.Show (Show (..), showString)
import GHC.Internal.Stack.Types (HasCallStack)

-- | Check an assertion, as GHC does without @-fignore-asserts@. When the
-- condition is 'False', the function throws 'AssertionFailed' with the
-- message of GHC 9.12, and the backtrace of the exception names the call
-- site of 'assert'. GHC replaces each use of @assert@ with @assertError@ and keeps
-- the name @assert@ in the call stack. Here the call stack of 'assert'
-- itself gives the same frame. As GHC does with @-fignore-asserts@, the
-- desugarer removes each use of 'assert' in a module that ignores
-- assertions. Each level that optimizes ignores them, unless the module
-- gives @-fno-ignore-asserts@.
assert :: (HasCallStack) => Bool -> a -> a
assert condition value
  | condition = value
  | otherwise = throw (AssertionFailed "Assertion failed")

-- | Run the action. If it raises an exception of type @e@, run the handler.
-- It is 'catch' with its arguments in the other order.
handle :: (Exception e) => (e -> IO a) -> IO a -> IO a
handle handler action = catch action handler

-- | Run the action. If it raises an exception of type @e@, apply the predicate.
-- If the result is 'Just', run the handler on its value.
-- If the result is 'Nothing', the exception continues upward.
catchJust :: (Exception e) => (e -> Maybe b) -> IO a -> (b -> IO a) -> IO a
catchJust predicate action handler =
  catchNoPropagate action (selectJust predicate handler)

-- | As in GHC 9.12, an exception that the predicate rejects continues
-- upward with its context. An exception that the handler raises gets the
-- caught exception in a 'WhileHandling' annotation.
selectJust :: (Exception e) => (e -> Maybe b) -> (b -> IO a) -> ExceptionWithContext e -> IO a
selectJust predicate handler caught@(ExceptionWithContext _ exception) =
  case predicate exception of
    Just value -> annotateIO (WhileHandling (toException caught)) (handler value)
    Nothing -> rethrowIO caught

-- | It is 'catchJust' with its arguments in the other order.
handleJust :: (Exception e) => (e -> Maybe b) -> (b -> IO a) -> IO a -> IO a
handleJust predicate handler action = catchJust predicate action handler

-- | Run the action. If it raises an exception of type @e@, return it in 'Left'.
-- Otherwise return the result in 'Right'.
try :: (Exception e) => IO a -> IO (Either e a)
try action =
  catch
    (action >>= \value -> pure (Right value))
    (pure . Left)

-- | Run the action. If it raises an exception of type @e@, apply the predicate.
-- If the result is @Just b@, return @Left b@.
-- If the result is 'Nothing', the exception continues upward.
-- If the action succeeds, return its result in 'Right'.
tryJust :: (Exception e) => (e -> Maybe b) -> IO a -> IO (Either b a)
tryJust predicate action =
  catchJust
    predicate
    (action >>= \value -> pure (Right value))
    (pure . Left)

-- | Map one exception that a lazy value throws to another exception.
mapException :: (Exception e1, Exception e2) => (e1 -> e2) -> a -> a
mapException f value = unsafePerformIO (catch (evaluate value) (throwIO . f))

-- | Run the first action, then the third action, then the second action.
-- It is 'bracket' where the actions do not use the resource.
-- The second action also runs if the third action raises an exception.
bracket_ :: IO a -> IO b -> IO c -> IO c
bracket_ before after use = bracket before (const after) (const use)

-- | Acquire a resource and use it.
-- The release action runs only if the use action raises an exception.
-- Then the exception continues upward.
bracketOnError :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracketOnError acquire release use = do
  resource <- acquire
  use resource `onException` release resource

-- | A pattern match failed. The text gives the source location.
newtype PatternMatchFail = PatternMatchFail String

instance Show PatternMatchFail where
  showsPrec _ (PatternMatchFail message) = showString message

instance Exception PatternMatchFail

-- | A record selector got a constructor that does not have the field.
newtype RecSelError = RecSelError String

instance Show RecSelError where
  showsPrec _ (RecSelError message) = showString message

instance Exception RecSelError

-- | A record construction did not give a value to a strict field.
newtype RecConError = RecConError String

instance Show RecConError where
  showsPrec _ (RecConError message) = showString message

instance Exception RecConError

-- | A record update got a constructor that does not have the field.
newtype RecUpdError = RecUpdError String

instance Show RecUpdError where
  showsPrec _ (RecUpdError message) = showString message

instance Exception RecUpdError

-- | A class method has no definition and no default.
newtype NoMethodError = NoMethodError String

instance Show NoMethodError where
  showsPrec _ (NoMethodError message) = showString message

instance Exception NoMethodError

-- | The compiler calls this function for a class method that an instance
-- does not define and that the class gives no default for. The argument is
-- a UTF-8 string with the location of the instance, a @|@, and the name of
-- the method. As in GHC, the function throws 'NoMethodError'.
noMethodBindingError :: Addr# -> a
noMethodBindingError coded =
  throw (NoMethodError (untangle (unpackCStringUtf8# coded) "No instance nor default method for class operation"))

-- | The compiler calls this function when no equation or alternative of a
-- match fits the value. The argument is a UTF-8 string with the location of
-- the match, a @|@, and the kind of the match. As in GHC, the function
-- throws 'PatternMatchFail'.
patError :: Addr# -> a
patError coded =
  throw (PatternMatchFail (untangle (unpackCStringUtf8# coded) "Non-exhaustive patterns in"))

-- | The compiler calls this function when the program uses a field that a
-- record construction leaves out. The argument is a UTF-8 string with the
-- location of the construction, a @|@, and the name of the field. As in
-- GHC, the function throws 'RecConError'.
recConError :: Addr# -> a
recConError coded =
  throw (RecConError (untangle (unpackCStringUtf8# coded) "Missing field in record construction"))

-- | The compiler calls this function when a record selector gets a
-- constructor that does not have the field. The argument is a UTF-8 string
-- with the name of the field. As in GHC, the function throws 'RecSelError'.
recSelError :: Addr# -> a
recSelError coded =
  throw (RecSelError ("No match in record selector " ++ unpackCStringUtf8# coded))

-- | Make the message of a run-time error from a location, a @|@, details,
-- and the text of the error, as GHC does.
untangle :: String -> String -> String
untangle coded message = location ++ ": " ++ message ++ details ++ "\n"
  where
    (location, rest) = break (== '|') coded
    details = case rest of
      '|' : detail -> ' ' : detail
      _ -> ""

-- | A deferred type error.
newtype TypeError = TypeError String

instance Show TypeError where
  showsPrec _ (TypeError message) = showString message

instance Exception TypeError

-- | The program cannot terminate.
data NonTermination = NonTermination

instance Show NonTermination where
  showsPrec _ NonTermination = showString "<<loop>>"

instance Exception NonTermination

-- | A call of @atomically@ is inside a different call of @atomically@.
data NestedAtomically = NestedAtomically

instance Show NestedAtomically where
  showsPrec _ NestedAtomically = showString "Control.Concurrent.STM.atomically was nested"

instance Exception NestedAtomically
