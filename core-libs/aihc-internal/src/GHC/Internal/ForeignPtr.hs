{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Foreign pointers: pointers with finalizers and with memory that the garbage collector owns.
module GHC.Internal.ForeignPtr
  ( ForeignPtr (..),
    ForeignPtrContents (..),
    Finalizers (..),
    FinalizerPtr,
    FinalizerEnvPtr,
    newForeignPtr_,
    newConcForeignPtr,
    mallocForeignPtr,
    mallocPlainForeignPtr,
    mallocForeignPtrBytes,
    mallocPlainForeignPtrBytes,
    mallocForeignPtrAlignedBytes,
    mallocPlainForeignPtrAlignedBytes,
    addForeignPtrFinalizer,
    addForeignPtrFinalizerEnv,
    addForeignPtrConcFinalizer,
    finalizeForeignPtr,
    touchForeignPtr,
    unsafeForeignPtrToPtr,
    withForeignPtr,
    unsafeWithForeignPtr,
    castForeignPtr,
    plusForeignPtr,
  )
where

import GHC.Internal.Base (Monad (..), foldr)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Err (error, undefined)
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.IO (IO (..), unIO)
import GHC.Internal.IORef (IORef (..), atomicModifyIORef', atomicSwapIORef, newIORef)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Ptr (FunPtr, Ptr (..))
import GHC.Internal.STRef (STRef (..))
import GHC.Internal.Show (Show (..))
import GHC.Prim (Addr#, MutableByteArray#, RealWorld, keepAlive#, mkWeak#, mutableByteArrayContents#, newAlignedPinnedByteArray#, newPinnedByteArray#, plusAddr#, touch#)
import GHC.Types (Bool (..), Type)

sequence_ :: [IO ()] -> IO ()
sequence_ = foldr (>>) (return ())

-- | Monokinded, like 'Foreign.Ptr.Ptr': see the note there.
data ForeignPtr (a :: Type) = ForeignPtr Addr# ForeignPtrContents

-- | The finalizers of a foreign pointer.
data Finalizers
  = -- | The foreign pointer has no finalizer.
    NoFinalizers
  | -- | The foreign pointer has these Haskell finalizers.
    HaskellFinalizers [IO ()]

-- | The data that a foreign pointer holds with its address.
data ForeignPtrContents
  = -- | A pointer to an address that the caller gave, with a list of finalizers.
    PlainForeignPtr (IORef Finalizers)
  | -- | A pointer that has no finalizers and cannot get any.
    FinalPtr
  | -- | A pointer to a pinned byte array, with a list of finalizers.
    MallocPtr (MutableByteArray# RealWorld) (IORef Finalizers)
  | -- | A pointer to a pinned byte array, with no finalizers.
    PlainPtr (MutableByteArray# RealWorld)

-- | A foreign function that takes a pointer and frees the data that it names.
type FinalizerPtr a = FunPtr (Ptr a -> IO ())

-- | A foreign function that takes an environment pointer and a pointer.
type FinalizerEnvPtr env a = FunPtr (Ptr env -> Ptr a -> IO ())

-- | Foreign pointers compare by the address they wrap, ignoring the
-- finalizer bookkeeping that rides along with it.
instance Eq (ForeignPtr a) where
  left == right = unsafeForeignPtrToPtr left == unsafeForeignPtrToPtr right

-- | Foreign pointers compare by the address that they wrap.
instance Ord (ForeignPtr a) where
  compare left right = compare (unsafeForeignPtrToPtr left) (unsafeForeignPtrToPtr right)

-- | Like GHC, show a foreign pointer as the address it wraps.
instance Show (ForeignPtr a) where
  showsPrec precedence pointer = showsPrec precedence (unsafeForeignPtrToPtr pointer)

-- | Get the address of a foreign pointer.
-- Use 'touchForeignPtr' after the last use of the address.
unsafeForeignPtrToPtr :: ForeignPtr a -> Ptr a
unsafeForeignPtrToPtr (ForeignPtr address _) = Ptr address

-- | Change the type of a foreign pointer.
-- The address and the finalizers do not change.
castForeignPtr :: ForeignPtr a -> ForeignPtr b
castForeignPtr (ForeignPtr address contents) = ForeignPtr address contents

-- | Move a foreign pointer by a number of bytes.
-- The result has the same finalizers.
plusForeignPtr :: ForeignPtr a -> Int -> ForeignPtr b
plusForeignPtr (ForeignPtr address contents) (I# offset) = ForeignPtr (plusAddr# address offset) contents

-- | Keep the backing allocation alive until this point.
touchForeignPtr :: ForeignPtr a -> IO ()
touchForeignPtr (ForeignPtr _ contents) = touchContents contents

touchContents :: ForeignPtrContents -> IO ()
touchContents contents =
  IO
    ( \state ->
        case touch# contents state of
          nextState -> (# nextState, () #)
    )

-- | Run an action with the address of a foreign pointer.
-- Keep the foreign pointer alive until the action ends.
withForeignPtr :: ForeignPtr a -> (Ptr a -> IO b) -> IO b
withForeignPtr pointer@(ForeignPtr _ contents) action =
  IO (\state -> keepAlive# contents state (unIO (action (unsafeForeignPtrToPtr pointer))))

-- | Run an action with the address of a foreign pointer.
-- As in GHC, the foreign pointer can die too soon if the action never
-- returns. Use 'withForeignPtr' for such an action.
unsafeWithForeignPtr :: ForeignPtr a -> (Ptr a -> IO b) -> IO b
unsafeWithForeignPtr pointer action = do
  result <- action (unsafeForeignPtrToPtr pointer)
  touchForeignPtr pointer
  return result

-- | Make a foreign pointer from a pointer.
-- The foreign pointer has no finalizers.
newForeignPtr_ :: Ptr a -> IO (ForeignPtr a)
newForeignPtr_ (Ptr address) = do
  finalizers <- newIORef NoFinalizers
  return (ForeignPtr address (PlainForeignPtr finalizers))

-- | Make a foreign pointer from a pointer.
-- The finalizer is a Haskell action.
newConcForeignPtr :: Ptr a -> IO () -> IO (ForeignPtr a)
newConcForeignPtr pointer finalizer = do
  foreignPointer <- newForeignPtr_ pointer
  addForeignPtrConcFinalizer foreignPointer finalizer
  return foreignPointer

-- | Allocate memory for one value and return a foreign pointer to it.
-- The garbage collector frees the memory.
mallocForeignPtr :: (Storable a) => IO (ForeignPtr a)
mallocForeignPtr = mallocForeignPtrOf undefined

-- | Allocate memory for one value of the type of the argument.
-- The function does not read the argument.
mallocForeignPtrOf :: (Storable a) => a -> IO (ForeignPtr a)
mallocForeignPtrOf placeholder = mallocForeignPtrBytes (sizeOf placeholder)

-- | Allocate memory for one value and return a foreign pointer to it.
-- The foreign pointer cannot have finalizers.
mallocPlainForeignPtr :: (Storable a) => IO (ForeignPtr a)
mallocPlainForeignPtr = mallocPlainForeignPtrOf undefined

-- | Allocate memory for one value of the type of the argument.
-- The function does not read the argument.
mallocPlainForeignPtrOf :: (Storable a) => a -> IO (ForeignPtr a)
mallocPlainForeignPtrOf placeholder = mallocPlainForeignPtrBytes (sizeOf placeholder)

-- | Allocate the given number of bytes and return a foreign pointer to them.
-- The garbage collector frees the memory.
mallocForeignPtrBytes :: Int -> IO (ForeignPtr a)
mallocForeignPtrBytes (I# size) = do
  finalizers <- newIORef NoFinalizers
  IO
    ( \state ->
        case newPinnedByteArray# size state of
          (# allocatedState, buffer #) ->
            (# allocatedState, ForeignPtr (mutableByteArrayContents# buffer) (MallocPtr buffer finalizers) #)
    )

-- | Allocate the given number of bytes and return a foreign pointer to them.
-- The foreign pointer cannot have finalizers.
mallocPlainForeignPtrBytes :: Int -> IO (ForeignPtr a)
mallocPlainForeignPtrBytes (I# size) =
  IO
    ( \state ->
        case newPinnedByteArray# size state of
          (# allocatedState, buffer #) ->
            (# allocatedState, ForeignPtr (mutableByteArrayContents# buffer) (PlainPtr buffer) #)
    )

-- | Allocate the given number of bytes with the given alignment.
-- Return a foreign pointer to them.
-- The first argument is the size and the second argument is the alignment.
mallocForeignPtrAlignedBytes :: Int -> Int -> IO (ForeignPtr a)
mallocForeignPtrAlignedBytes (I# size) (I# align) = do
  finalizers <- newIORef NoFinalizers
  IO
    ( \state ->
        case newAlignedPinnedByteArray# size align state of
          (# allocatedState, buffer #) ->
            (# allocatedState, ForeignPtr (mutableByteArrayContents# buffer) (MallocPtr buffer finalizers) #)
    )

-- | Allocate the given number of bytes with the given alignment.
-- Return a foreign pointer to them.
-- The foreign pointer cannot have finalizers.
mallocPlainForeignPtrAlignedBytes :: Int -> Int -> IO (ForeignPtr a)
mallocPlainForeignPtrAlignedBytes (I# size) (I# align) =
  IO
    ( \state ->
        case newAlignedPinnedByteArray# size align state of
          (# allocatedState, buffer #) ->
            (# allocatedState, ForeignPtr (mutableByteArrayContents# buffer) (PlainPtr buffer) #)
    )

-- A foreign finalizer must not call back into Haskell, as in GHC. Thus the
-- call can be unsafe. A safe call gives the capability to another thread for
-- each finalizer, and a program can then make pointers faster than the
-- finalizer thread frees them.
foreign import ccall unsafe "dynamic" callFinalizer :: FunPtr (Ptr a -> IO ()) -> Ptr a -> IO ()

-- | Add a foreign finalizer. It runs with the Haskell finalizers of the
-- pointer, in the same order. See 'addForeignPtrConcFinalizer'. In GHC, the
-- foreign finalizers also run when the program ends. Here, they do not.
addForeignPtrFinalizer :: FinalizerPtr a -> ForeignPtr a -> IO ()
addForeignPtrFinalizer finalizer pointer =
  addForeignPtrConcFinalizer pointer (callFinalizer finalizer (unsafeForeignPtrToPtr pointer))

foreign import ccall unsafe "dynamic" callFinalizerEnv :: FunPtr (Ptr env -> Ptr a -> IO ()) -> Ptr env -> Ptr a -> IO ()

-- | Add a foreign finalizer that also gets the environment pointer. See
-- 'addForeignPtrFinalizer'.
addForeignPtrFinalizerEnv :: FinalizerEnvPtr env a -> Ptr env -> ForeignPtr a -> IO ()
addForeignPtrFinalizerEnv finalizer environment pointer =
  addForeignPtrConcFinalizer pointer (callFinalizerEnv finalizer environment (unsafeForeignPtrToPtr pointer))

-- | Add a Haskell action as a finalizer to a foreign pointer. The finalizers
-- run after the pointer dies, or when 'finalizeForeignPtr' says so. The last
-- finalizer that was added runs first.
-- This function reports an error for a pointer that cannot have finalizers.
--
-- The first finalizer also makes a weak object. Its key is the mutable
-- variable with the finalizers. The key is not the 'ForeignPtr' box, because
-- the optimizer can remove or copy a box. A pointer without a finalizer has
-- no weak object.
addForeignPtrConcFinalizer :: ForeignPtr a -> IO () -> IO ()
addForeignPtrConcFinalizer (ForeignPtr _ contents) finalizer =
  case finalizerReference contents of
    Nothing -> error "GHC.ForeignPtr.addForeignPtrConcFinalizer: plain pointers cannot have finalizers"
    Just reference@(IORef (STRef variable)) -> do
      first <- atomicModifyIORef' reference (insertFinalizer finalizer)
      case first of
        False -> return ()
        True ->
          IO
            ( \state ->
                case mkWeak# variable () (unIO (runFinalizers reference >> touchContents contents)) state of
                  (# nextState, _ #) -> (# nextState, () #)
            )

-- | Add a finalizer, and tell if it is the first one.
insertFinalizer :: IO () -> Finalizers -> (Finalizers, Bool)
insertFinalizer finalizer NoFinalizers = (HaskellFinalizers [finalizer], True)
insertFinalizer finalizer (HaskellFinalizers finalizers) = (HaskellFinalizers (finalizer : finalizers), False)

finalizerReference :: ForeignPtrContents -> Maybe (IORef Finalizers)
finalizerReference (PlainForeignPtr reference) = Just reference
finalizerReference (MallocPtr _ reference) = Just reference
finalizerReference FinalPtr = Nothing
finalizerReference (PlainPtr _) = Nothing

-- | Take the finalizers and run them. The swap is atomic, so each finalizer
-- runs one time, also when two threads finalize the pointer.
runFinalizers :: IORef Finalizers -> IO ()
runFinalizers reference = do
  finalizers <- atomicSwapIORef reference NoFinalizers
  case finalizers of
    NoFinalizers -> return ()
    HaskellFinalizers actions -> sequence_ actions

-- | Run the registered finalizers now and remove them.
finalizeForeignPtr :: ForeignPtr a -> IO ()
finalizeForeignPtr (ForeignPtr _ contents) =
  case finalizerReference contents of
    Nothing -> return ()
    Just reference -> runFinalizers reference
