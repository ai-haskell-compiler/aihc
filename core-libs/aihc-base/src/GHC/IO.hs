{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

-- The argument of mask has a rank-2 type, so const would need an
-- impredicative instantiation. GHC's base uses the lambda too.

-- | The 'IO' monad and the exception operations that the rest of @base@
-- builds on. The mask operations are those of GHC. See "Asynchronous
-- exceptions" in docs/exceptions.md.
module GHC.IO
  ( module GHC.Prim.IO,
    unIO,
    ioToST,
    unsafeIOToST,
    unsafeSTToIO,
    FilePath,
    unsafePerformIO,
    unsafeDupablePerformIO,
    unsafeInterleaveIO,
    unsafeDupableInterleaveIO,
    noDuplicate,
    catch,
    catchException,
    catchAny,
    throwIO,
    mask,
    mask_,
    uninterruptibleMask,
    uninterruptibleMask_,
    getMaskingState,
    unsafeUnmask,
    interruptible,
    onException,
    bracket,
    finally,
    evaluate,
  )
where

import GHC.Exception.Type (Exception (..), SomeException (..))
import GHC.IO.Unsafe (unsafeDupableInterleaveIO, unsafeDupablePerformIO, unsafeInterleaveIO, unsafePerformIO)
import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.Exception.Type (ExceptionWithContext, WhileHandling (..))
import GHC.Internal.IO.Throw (annotateIO, catchException, catchNoPropagate, rethrowIO, throwIO)
import GHC.Prim (RealWorld, State#, catch#, getMaskingState#, maskAsyncExceptions#, maskUninterruptible#, noDuplicate#, seq, unmaskAsyncExceptions#)
import Aihc.Prim.Ops (unsafeCoerce#)
-- GHC.IO of GHC does not export ST. The qualified import keeps ST out of
-- the re-export of GHC.Prim.IO.
import GHC.Prim.IO hiding (ST (..))
import GHC.Prim.IO qualified as PrimIO (ST (..))

-- | The name of a file, as a string.
type FilePath = String

-- | Take the state function out of an 'IO' action.
unIO :: IO a -> State# RealWorld -> (# State# RealWorld, a #)
unIO (IO action) = action

-- | Convert an 'IO' action to an 'ST' action in the 'RealWorld' state.
ioToST :: IO a -> PrimIO.ST RealWorld a
ioToST (IO action) = PrimIO.ST action

-- The two conversions coerce the state tokens and not the state function.
-- When one conversion is inside the other, the two coercions of a token
-- then meet after inlining, and the simplifier removes the pair.
-- | Convert an 'IO' action to an 'ST' action in any state.
-- This is not safe. The action can have effects that the state does not show.
unsafeIOToST :: IO a -> PrimIO.ST s a
unsafeIOToST (IO action) =
  PrimIO.ST
    ( \state -> case action (unsafeCoerce# state) of
        (# next, value #) -> (# unsafeCoerce# next, value #)
    )

-- | Convert an 'ST' action in any state to an 'IO' action.
-- This is not safe. Use it only if the action does not depend on the state.
unsafeSTToIO :: PrimIO.ST s a -> IO a
unsafeSTToIO (PrimIO.ST action) =
  IO
    ( \state -> case action (unsafeCoerce# state) of
        (# next, value #) -> (# unsafeCoerce# next, value #)
    )

-- | Claim the evaluations of the thread, and give up an evaluation that
-- another thread does already. See 'noDuplicate#'.
noDuplicate :: IO ()
noDuplicate = IO (\state -> (# noDuplicate# state, () #))

-- | Run the action. If it raises an exception of type @e@, run the handler.
-- An exception of a different type continues upward.
catch :: (Exception e) => IO a -> (e -> IO a) -> IO a
catch = catchException

-- | Catch every exception.
catchAny :: IO a -> (forall e. (Exception e) => e -> IO a) -> IO a
catchAny (IO action) handler =
  IO (catch# action handler')
  where
    handler' caught@(SomeException exception) = unIO (annotateIO (WhileHandling caught) (handler exception))

block :: IO a -> IO a
block (IO action) = IO (maskAsyncExceptions# action)

blockUninterruptible :: IO a -> IO a
blockUninterruptible (IO action) = IO (maskUninterruptible# action)

unblock :: IO a -> IO a
unblock = unsafeUnmask

-- | Run the action with asynchronous exceptions masked. The action gets a
-- function that restores the masking state of the caller.
mask :: ((forall a. IO a -> IO a) -> IO b) -> IO b
mask io = do
  state <- getMaskingState
  case state of
    Unmasked -> block (io unblock)
    MaskedInterruptible -> io block
    MaskedUninterruptible -> io blockUninterruptible

-- | Run the action with asynchronous exceptions masked.
-- It is like 'mask', but the action does not get a restore function.
mask_ :: IO a -> IO a
mask_ io = mask (\_ -> io)

-- | Run the action with asynchronous exceptions masked.
-- A blocking operation in the action cannot receive an exception.
-- The action gets a function that restores the masking state of the caller.
uninterruptibleMask :: ((forall a. IO a -> IO a) -> IO b) -> IO b
uninterruptibleMask io = do
  state <- getMaskingState
  case state of
    Unmasked -> blockUninterruptible (io unblock)
    MaskedInterruptible -> blockUninterruptible (io block)
    MaskedUninterruptible -> io blockUninterruptible

-- | Run the action with asynchronous exceptions masked and not interruptible.
-- It is like 'uninterruptibleMask', but the action does not get a restore function.
uninterruptibleMask_ :: IO a -> IO a
uninterruptibleMask_ io = uninterruptibleMask (\_ -> io)

-- | Return the masking state of the current thread.
getMaskingState :: IO MaskingState
getMaskingState =
  IO
    ( \state -> case getMaskingState# state of
        (# next, 0# #) -> (# next, Unmasked #)
        (# next, 1# #) -> (# next, MaskedUninterruptible #)
        (# next, _ #) -> (# next, MaskedInterruptible #)
    )

-- | Run the action unmasked. A queued asynchronous exception is raised at
-- once.
unsafeUnmask :: IO a -> IO a
unsafeUnmask (IO action) = IO (unmaskAsyncExceptions# action)

-- | Let an interruptibly masked thread take a queued exception while the
-- action runs.
interruptible :: IO a -> IO a
interruptible act = do
  state <- getMaskingState
  case state of
    Unmasked -> act
    MaskedInterruptible -> unsafeUnmask act
    MaskedUninterruptible -> act

-- | Run the second action when the first action raises an exception.
onException :: IO a -> IO b -> IO a
onException action cleanup =
  catchNoPropagate action (\exception -> cleanup >> rethrowIO (exception :: ExceptionWithContext SomeException))

-- | Acquire a resource, use it, and release it. An asynchronous exception
-- cannot come between the acquisition and the use, or between the use and
-- the release.
bracket :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracket acquire release use =
  mask
    ( \restore -> do
        resource <- acquire
        result <- restore (use resource) `onException` release resource
        _ <- release resource
        return result
    )

-- | Run the first action, then run the second action.
-- The second action also runs if the first action raises an exception.
-- In that case the exception continues upward after the second action.
finally :: IO a -> IO b -> IO a
finally action cleanup =
  mask
    ( \restore -> do
        result <- restore action `onException` cleanup
        _ <- cleanup
        return result
    )

-- | Evaluate the value to weak head normal form when the action runs.
-- Return the value.
evaluate :: a -> IO a
evaluate value =
  IO
    ( \state ->
        seq value (# state, value #)
    )
