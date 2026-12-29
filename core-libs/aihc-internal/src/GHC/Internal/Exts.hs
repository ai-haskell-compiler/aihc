{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Internal.Exts
  ( WithDict (withDict),
    module GHC.Prim,
    module GHC.Internal.ArrayArray,
    atomicModifyMutVar#,
    addCFinalizerToWeak#,
    traceEvent#,
    traceMarker#,
    traceBinaryEvent#,
    dataToTag#,
    reallyUnsafePtrEquality,
    unsafePtrEquality#,
    eqStableName#,
    sameArray#,
    sameSmallArray#,
    sameByteArray#,
    IsList (..),
    IsString (..),
    Char (..),
    FunPtr (..),
    Coercible,
    Constraint,
    type (~~),
    Any,
    considerAccessible,
    lazy,
    inline,
    noinline,
    SpecConstrAnnotation (..),
    SPEC (..),
    the,
    sortWith,
    groupWith,
    oneShot,
    build,
    augment,
    shiftL#,
    shiftRL#,
    iShiftL#,
    iShiftRA#,
    iShiftRL#,
    RuntimeRep (..),
    VecCount (..),
    VecElem (..),
    Levity (..),
    Multiplicity (..),
    FUN,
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
    isTrue#,
    unpackCString#,
    unpackAppendCString#,
    unpackFoldrCString#,
    unpackCStringUtf8#,
    unpackNBytes#,
    maxTupleSize,
  )
where

import GHC.CString (cstringLength#, unpackAppendCString#, unpackCString#, unpackCStringUtf8#, unpackFoldrCString#, unpackNBytes#)
import GHC.Internal.ArrayArray
import GHC.Internal.Base (augment, build, dataToTag#, iShiftL#, iShiftRA#, iShiftRL#, shiftL#, shiftRL#)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Data.List (groupBy, sortBy)
import GHC.Internal.Data.Ord (Down (..), comparing)
import GHC.Internal.Data.String (IsString (..))
import GHC.Internal.Int (Int64 (..))
import GHC.Internal.IsList (IsList (..))
import GHC.Magic (inline, lazy, noinline, oneShot)
import GHC.Magic.Dict (WithDict (withDict))
import GHC.Prim (coerce)
-- GHC.Exts of GHC does not export these names. Most of them are
-- primitive operations of aihc only.
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.Data.Foldable (all)
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Float (Double, Float)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Ptr (FunPtr (..), Ptr (..))
import GHC.Internal.Word (Word (..))
import GHC.Prim (seq)
import GHC.Prim qualified as Prim (aihcAddWeakFinalizer#)
import GHC.Prim hiding (aihcAddWeakFinalizer#, aihcClosureFieldIsPointer#, aihcClosurePointer#, aihcClosureShape#, aihcClosureWord#, aihcDataField#, aihcInfoSource#, compareInt#, dataToTagLarge#, dataToTagSmall#, divInt#, newDelayTVar#, stmAbort#, stmActive#, stmBegin#, stmCommit#)
import GHC.Prim.PtrEq (eqStableName#, reallyUnsafePtrEquality, sameArray#, sameByteArray#, sameSmallArray#, unsafePtrEquality#)
import GHC.Types (Any, Bool (..), FUN, Coercible, Constraint, Double (..), Float (..), IO (..), Int (..), Levity (..), LiftedRep, Multiplicity (..), RuntimeRep (..), SPEC (..), TYPE, UnliftedRep, UnliftedType, VecCount (..), VecElem (..), isTrue#, type (~~))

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

-- | The largest arity of a tuple. As in GHC, this is 64.
maxTupleSize :: Int
maxTupleSize = 64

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
-- The type is GHC's: the pair the function gives is not visible in it, so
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
-- 'finalizeWeak#' calls the function. After the key dies, the finalizer
-- thread calls it.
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

-- | Write the NUL-terminated UTF-8 message to the eventlog as a user event.
-- The eventlog records user events when the program runs with @+RTS -l@.
traceEvent# :: Addr# -> State# d -> State# d
traceEvent# message = runTrace (eventlogUserMessage (Ptr message) (cstringInt64 message))

-- | Write the NUL-terminated UTF-8 marker to the eventlog.
traceMarker# :: Addr# -> State# d -> State# d
traceMarker# marker = runTrace (eventlogUserMarker (Ptr marker) (cstringInt64 marker))

-- | Write the bytes to the eventlog as a binary user event. The arguments
-- are the address of the bytes and the number of bytes.
traceBinaryEvent# :: Addr# -> Int# -> State# d -> State# d
traceBinaryEvent# bytes count = runTrace (eventlogUserBinary (Ptr bytes) (I64# (intToInt64# count)))

cstringInt64 :: Addr# -> Int64
cstringInt64 text = I64# (intToInt64# (cstringLength# text))

-- An eventlog write has no effect on the Haskell state. Thus, it can run
-- in any state thread.
runTrace :: IO () -> State# d -> State# d
runTrace (IO action) state = case action (unsafeCoerce# state) of
  (# next, _ #) -> unsafeCoerce# next

foreign import ccall unsafe "aihc_eventlog_user_message"
  eventlogUserMessage :: Ptr a -> Int64 -> IO ()

foreign import ccall unsafe "aihc_eventlog_user_marker"
  eventlogUserMarker :: Ptr a -> Int64 -> IO ()

foreign import ccall unsafe "aihc_eventlog_user_binary"
  eventlogUserBinary :: Ptr a -> Int64 -> IO ()

-- | The runtime representation of a value that has no bits, for example
-- @(# #)@.
--
-- GHC defines this synonym in "GHC.Types". The aihc type checker cannot
-- check the promoted '[]' in the module that declares 'List', thus the
-- synonym is here.
type ZeroBitRep = 'TupleRep '[]

-- | The kind of a type whose values have no bits.
type ZeroBitType = TYPE ZeroBitRep
