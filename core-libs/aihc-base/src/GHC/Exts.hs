{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Exts
  ( WithDict (withDict),
    module GHC.Prim,
    module GHC.ArrayArray,
    compactAdd#,
    compactAddWithSharing#,
    atomicModifyMutVar#,
    addCFinalizerToWeak#,
    dataToTag#,
    IsList (..),
    Item,
    IsString (..),
    Char (..),
    Int8 (..),
    Int16 (..),
    Int32 (..),
    Int64 (..),
    FunPtr (..),
    Constraint,
    Any,
    coerce,
    considerAccessible,
    lazy,
    inline,
    noinline,
    SpecConstrAnnotation (..),
    the,
    sortWith,
    groupWith,
    oneShot,
    runRW#,
    build,
    augment,
    shiftL#,
    shiftRL#,
    iShiftL#,
    iShiftRA#,
    iShiftRL#,
    Addr#,
    ByteArray#,
    copyAddrToByteArray#,
    Int#,
    MutableByteArray#,
    RealWorld,
    StablePtr#,
    Word#,
    RuntimeRep (..),
    VecCount (..),
    VecElem (..),
    Levity (..),
    Multiplicity (..),
    TYPE,
    UnliftedType,
    LiftedRep,
    UnliftedRep,
    ZeroBitRep,
    ZeroBitType,
    Down (..),
    Ptr (..),
    Int (..),
    Float (..),
    Double (..),
    Word (..),
    Word8 (..),
    Word16 (..),
    Word32 (..),
    Word64 (..),
    isTrue#,
    and#,
    getSizeofMutableByteArray#,
    indexAddrArray#,
    indexDoubleArray#,
    indexFloatArray#,
    indexInt8Array#,
    indexInt16Array#,
    indexInt32Array#,
    indexInt64Array#,
    indexIntArray#,
    indexStablePtrArray#,
    indexWideCharArray#,
    indexWord8Array#,
    indexWord16Array#,
    indexWord32Array#,
    indexWord64Array#,
    indexWordArray#,
    int2Word#,
    neWord#,
    newByteArray#,
    nullAddr#,
    or#,
    readAddrArray#,
    readDoubleArray#,
    readFloatArray#,
    readInt8Array#,
    readInt16Array#,
    readInt32Array#,
    readInt64Array#,
    readIntArray#,
    readStablePtrArray#,
    readWideCharArray#,
    readWord8Array#,
    readWord16Array#,
    readWord32Array#,
    readWord64Array#,
    readWordArray#,
    sameMutableByteArray#,
    setByteArray#,
    sizeofByteArray#,
    uncheckedIShiftL#,
    uncheckedIShiftRA#,
    uncheckedIShiftRL#,
    uncheckedShiftL#,
    unsafeCoerce#,
    unsafeFreezeByteArray#,
    word2Int#,
    word8ToWord#,
    writeAddrArray#,
    writeDoubleArray#,
    writeFloatArray#,
    writeInt8Array#,
    writeInt16Array#,
    writeInt32Array#,
    writeInt64Array#,
    writeIntArray#,
    writeStablePtrArray#,
    writeWideCharArray#,
    writeWord8Array#,
    writeWord16Array#,
    writeWord32Array#,
    writeWord64Array#,
    writeWordArray#,
    xor#,
    unpackCString#,
    unpackAppendCString#,
    unpackFoldrCString#,
    unpackCStringUtf8#,
    unpackAppendCStringUtf8#,
    unpackFoldrCStringUtf8#,
    unpackNBytes#,
    cstringLength#,
  )
where

import Data.Coerce (coerce)
import Data.List (groupBy, sortBy)
import Data.Ord (Down (..), comparing)
import Data.String (IsString (..))
import GHC.ArrayArray
import GHC.CString (cstringLength#, unpackAppendCString#, unpackAppendCStringUtf8#, unpackCString#, unpackCStringUtf8#, unpackFoldrCString#, unpackFoldrCStringUtf8#, unpackNBytes#)
import GHC.Exception.Type (Exception (toException))
import GHC.IO.Exception (CompactionFailed (..))
import GHC.Int (Int16 (..), Int32 (..), Int64 (..), Int8 (..))
import GHC.Internal.Base (augment, build, iShiftL#, iShiftRA#, iShiftRL#, shiftL#, shiftRL#)
import GHC.Internal.Char (Char (..))
import GHC.IsList (IsList (..))
import GHC.Magic (inline, lazy, noinline, oneShot)
import GHC.Magic.Dict (WithDict (withDict))
import GHC.Prim hiding (aihcAddWeakFinalizer#, aihcCompactAdd#, aihcCompactAddWithSharing#)
import GHC.Prim qualified as Prim (aihcAddWeakFinalizer#, aihcCompactAdd#, aihcCompactAddWithSharing#)
import GHC.Ptr (FunPtr (..), Ptr (..))
import GHC.Types (Any, Bool (..), Constraint, Double (..), Float (..), IO (..), Int (..), Levity (..), LiftedRep, Multiplicity (..), RuntimeRep (..), TYPE, UnliftedRep, UnliftedType, VecCount (..), VecElem (..), isTrue#)
import GHC.Word (Word (..), Word16 (..), Word32 (..), Word64 (..), Word8 (..))
import Prelude (Eq (..), Ord, all, errorWithoutStackTrace, otherwise)

compactAdd# :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, a #)
compactAdd# = Prim.aihcCompactAdd# compactFailure

compactAddWithSharing# :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, a #)
compactAddWithSharing# = Prim.aihcCompactAddWithSharing# compactFailure

compactFailure :: Any
compactFailure = unsafeCoerce# (toException (CompactionFailed "The compact region requires immutable data."))

-- | An annotation for the SpecConstr optimization of GHC. aihc has no
-- SpecConstr pass, so the annotation has no effect.
data SpecConstrAnnotation = NoSpecConstr | ForceSpecConstr
  deriving (Eq)

-- | 'True', written so that the pattern-match checker cannot tell.
--
-- GHC uses it to mark a branch that the checker would otherwise call
-- unreachable. Nothing here checks pattern matches, so it is an ordinary
-- 'True' that the optimiser is not told about.
considerAccessible :: Bool
considerAccessible = True

-- | Return the element of a list in which all elements are equal.
-- Call 'errorWithoutStackTrace' when the list is empty or two elements differ.
the :: (Eq a) => [a] -> a
the (first : rest)
  | all (first ==) rest = first
  | otherwise = errorWithoutStackTrace "GHC.Exts.the: non-identical list"
the [] = errorWithoutStackTrace "GHC.Exts.the: empty list"

-- | Sort a list by the results of a function on its elements.
-- The sort is stable.
sortWith :: (Ord b) => (a -> b) -> [a] -> [a]
sortWith key = sortBy (comparing key)

-- | Sort a list by the results of a function on its elements.
-- Then, put adjacent elements with equal results into the same group.
groupWith :: (Ord b) => (a -> b) -> [a] -> [[a]]
groupWith key values = groupBy (\left right -> key left == key right) (sortWith key values)

-- | Replace the contents of a mutable variable with the first component of
-- what the function gives, and return the second. GHC compiles this to an
-- RTS call that installs two selector thunks; the definition here builds the
-- same two thunks with @let@, which is why the pair is never forced. The
-- variable never yields between the read and the write, so a single-threaded
-- run cannot observe the intermediate state.
--
-- The type is GHC\'s: the pair the function gives is not visible in it, so
-- the coercion below is where the pair comes back.
atomicModifyMutVar# :: MutVar# d a -> (a -> b) -> State# d -> (# State# d, c #)
atomicModifyMutVar# reference modify state =
  case readMutVar# reference state of
    (# readState, current #) ->
      let pair = unsafeCoerce# (modify current)
          replacement = case pair of (next, _) -> next
          extra = case pair of (_, second) -> second
       in case writeMutVar# reference replacement readState of
            writtenState -> (# writtenState, extra #)

-- | Attach a C function to a weak pointer as a finalizer.
-- The arguments are the function, its argument, a flag, the environment, and
-- the weak pointer. When the flag is @1#@, the function gets the environment
-- and then the argument. When the flag is @0#@, it gets only the argument.
-- The result is @1#@ on success and @0#@ when the weak pointer is dead.
-- 'finalizeWeak#' calls the function. The collector does not call it.
addCFinalizerToWeak# :: forall {l :: Levity} (b :: TYPE ('BoxedRep l)). Addr# -> Addr# -> Int# -> Addr# -> Weak# b -> State# RealWorld -> (# State# RealWorld, Int# #)
addCFinalizerToWeak# function argument withEnvironment environment weak =
  Prim.aihcAddWeakFinalizer# weak finalize
  where
    finalize state = case withEnvironment of
      0# -> runForeignFinalizer (callCFinalizer (FunPtr function) (Ptr argument)) state
      _ -> runForeignFinalizer (callCFinalizerEnvironment (FunPtr function) (Ptr environment) (Ptr argument)) state

runForeignFinalizer :: IO () -> State# RealWorld -> State# RealWorld
runForeignFinalizer (IO action) state = case action state of
  (# next, _ #) -> next

foreign import ccall "dynamic" callCFinalizer :: FunPtr (Ptr () -> IO ()) -> Ptr () -> IO ()

foreign import ccall "dynamic" callCFinalizerEnvironment :: FunPtr (Ptr () -> Ptr () -> IO ()) -> Ptr () -> Ptr () -> IO ()

-- | Return the constructor index after the value is evaluated.
dataToTag# :: forall a. a -> Int#
dataToTag# = dataToTagLarge#
{-# INLINE dataToTag# #-}

-- | The runtime representation of a value that has no bits, for example
-- @(# #)@.
--
-- GHC defines this synonym in "GHC.Types". The aihc type checker cannot
-- check the promoted '[]' in the module that declares 'List', thus the
-- synonym is here.
type ZeroBitRep = 'TupleRep '[]

-- | The kind of a type whose values have no bits.
type ZeroBitType = TYPE ZeroBitRep
