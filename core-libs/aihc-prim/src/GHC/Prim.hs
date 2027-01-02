{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Prim
  ( (+#),
    (-#),
    (*#),
    (<#),
    (==#),
    addIntC#,
    addWordC#,
    and#,
    andI#,
    andWord8#,
    andWord16#,
    andWord32#,
    eqInt8#,
    neInt8#,
    ltInt8#,
    leInt8#,
    gtInt8#,
    geInt8#,
    eqInt16#,
    neInt16#,
    ltInt16#,
    leInt16#,
    gtInt16#,
    geInt16#,
    eqInt32#,
    neInt32#,
    ltInt32#,
    leInt32#,
    gtInt32#,
    geInt32#,
    neWord8#,
    ltWord8#,
    leWord8#,
    gtWord8#,
    geWord8#,
    eqWord16#,
    neWord16#,
    ltWord16#,
    leWord16#,
    gtWord16#,
    geWord16#,
    eqWord32#,
    neWord32#,
    ltWord32#,
    leWord32#,
    gtWord32#,
    geWord32#,
    and64#,
    or64#,
    xor64#,
    not64#,
    plusWord64#,
    subWord64#,
    timesWord64#,
    plusInt64#,
    subInt64#,
    timesInt64#,
    quotInt64#,
    remInt64#,
    negateInt64#,
    uncheckedIShiftL64#,
    uncheckedIShiftRA64#,
    uncheckedIShiftRL64#,
    quotWord64#,
    remWord64#,
    eqInt64#,
    neInt64#,
    ltInt64#,
    leInt64#,
    gtInt64#,
    geInt64#,
    bitReverse64#,
    indexWord8ArrayAsInt64#,
    readWord8ArrayAsInt64#,
    writeWord8ArrayAsInt64#,
    indexWord8OffAddrAsInt64#,
    readWord8OffAddrAsInt64#,
    writeWord8OffAddrAsInt64#,
    notWord8#,
    notWord16#,
    notWord32#,
    uncheckedShiftLWord8#,
    uncheckedShiftRLWord8#,
    Addr#,
    Array#,
    ByteArray#,
    byteArrayContents#,
    catch#,
    control0#,
    casMutVar#,
    Char#,
    compareInt#,
    divInt#,
    copyByteArray#,
    copyAddrToByteArray#,
    Double#,
    Float#,
    fork#,
    forkOn#,
    getSizeofMutableByteArray#,
    indexArray#,
    indexWord8OffAddr#,
    indexCharOffAddr#,
    indexInt8OffAddr#,
    readInt8OffAddr#,
    writeInt8OffAddr#,
    indexInt16OffAddr#,
    readInt16OffAddr#,
    writeInt16OffAddr#,
    indexInt32OffAddr#,
    readInt32OffAddr#,
    writeInt32OffAddr#,
    indexInt64OffAddr#,
    readInt64OffAddr#,
    writeInt64OffAddr#,
    indexIntOffAddr#,
    readIntOffAddr#,
    writeIntOffAddr#,
    indexWordOffAddr#,
    readWordOffAddr#,
    writeWordOffAddr#,
    indexAddrOffAddr#,
    readAddrOffAddr#,
    writeAddrOffAddr#,
    indexFloatOffAddr#,
    readFloatOffAddr#,
    writeFloatOffAddr#,
    indexDoubleOffAddr#,
    readDoubleOffAddr#,
    writeDoubleOffAddr#,
    indexWideCharOffAddr#,
    readWideCharOffAddr#,
    writeWideCharOffAddr#,
    indexStablePtrOffAddr#,
    readStablePtrOffAddr#,
    writeStablePtrOffAddr#,
    readCharArray#,
    writeCharArray#,
    sizeofMutableByteArray#,
    copyMutableByteArrayNonOverlapping#,
    indexWord32OffAddr#,
    indexWord64OffAddr#,
    indexWordArray#,
    sizeofArray#,
    sizeofMutableArray#,
    SmallArray#,
    SmallMutableArray#,
    copyArray#,
    copyMutableArray#,
    cloneArray#,
    cloneMutableArray#,
    freezeArray#,
    thawArray#,
    newSmallArray#,
    indexSmallArray#,
    readSmallArray#,
    writeSmallArray#,
    casSmallArray#,
    unsafeFreezeSmallArray#,
    unsafeThawSmallArray#,
    sameSmallMutableArray#,
    sizeofSmallArray#,
    sizeofSmallMutableArray#,
    getSizeofSmallMutableArray#,
    copySmallArray#,
    copySmallMutableArray#,
    cloneSmallArray#,
    cloneSmallMutableArray#,
    freezeSmallArray#,
    thawSmallArray#,
    shrinkSmallMutableArray#,
    resizeSmallMutableArray#,
    sameMVar#,
    isEmptyMVar#,
    tryTakeMVar#,
    tryPutMVar#,
    tryReadMVar#,
    fetchAddWordAddr#,
    fetchAddIntArray#,
    fetchSubIntArray#,
    fetchAndIntArray#,
    fetchNandIntArray#,
    fetchOrIntArray#,
    fetchXorIntArray#,
    casIntArray#,
    atomicReadIntArray#,
    atomicWriteIntArray#,
    int2Word#,
    Int#,
    Int8#,
    Int16#,
    Int32#,
    Int64#,
    chr#,
    eqChar#,
    neChar#,
    ltChar#,
    leChar#,
    gtChar#,
    geChar#,
    isByteArrayPinned#,
    isMutableByteArrayPinned#,
    MVar#,
    MutableArray#,
    MutableByteArray#,
    mutableByteArrayContents#,
    Compact#,
    compactNew#,
    compactContains#,
    compactContainsAny#,
    compactResize#,
    compactSize#,
    compactGetFirstBlock#,
    compactGetNextBlock#,
    compactAllocateBlock#,
    compactFixupPointers#,
    anyToAddr#,
    aihcDataField#,
    aihcInfoSource#,
    aihcClosureShape#,
    aihcClosureFieldIsPointer#,
    aihcClosurePointer#,
    aihcClosureWord#,
    addrToAny#,
    compactAdd#,
    compactAddWithSharing#,
    MutVar#,
    TVar#,
    Weak#,
    mkWeak#,
    mkWeakNoFinalizer#,
    deRefWeak#,
    finalizeWeak#,
    aihcAddWeakFinalizer#,
    coerce,
    newTVar#,
    readTVar#,
    readTVarIO#,
    writeTVar#,
    sameTVar#,
    stmBegin#,
    stmCommit#,
    stmAbort#,
    stmActive#,
    myThreadId#,
    killThread#,
    maskAsyncExceptions#,
    maskUninterruptible#,
    unmaskAsyncExceptions#,
    getMaskingState#,
    newDelayTVar#,
    newAlignedPinnedByteArray#,
    newArray#,
    newByteArray#,
    newMVar#,
    newPromptTag#,
    prompt#,
    PromptTag#,
    newMutVar#,
    newPinnedByteArray#,
    noDuplicate#,
    not#,
    notI#,
    ord#,
    or#,
    orI#,
    orWord8#,
    orWord16#,
    orWord32#,
    plusWord#,
    popCnt#,
    bitReverse#,
    pdep#,
    pext#,
    quotRemWord#,
    quotRemWord2#,
    quotWord#,
    quotInt#,
    quotRemInt#,
    remInt#,
    negateInt#,
    raise#,
    raiseIO#,
    reallyUnsafePtrEquality#,
    Proxy#,
    proxy#,
    runRW#,
    keepAlive#,
    seq#,
    spark#,
    aihcSpark#,
    readWordArray#,
    realWorld#,
    readMVar#,
    readArray#,
    readMutVar#,
    resizeMutableByteArray#,
    seq,
    sameMutVar#,
    sameMutableArray#,
    shrinkMutableByteArray#,
    sizeofByteArray#,
    subIntC#,
    subWordC#,
    tagToEnum#,
    dataToTagSmall#,
    dataToTagLarge#,
    State#,
    StableName#,
    StablePtr#,
    takeMVar#,
    ThreadId#,
    RealWorld,
    TYPE,
    unsafeFreezeByteArray#,
    unsafeFreezeArray#,
    unsafeThawByteArray#,
    unsafeThawArray#,
    makeStableName#,
    stableNameToInt#,
    putMVar#,
    uncheckedShiftL#,
    uncheckedShiftRL#,
    uncheckedShiftLWord16#,
    uncheckedShiftRLWord16#,
    uncheckedShiftLWord32#,
    uncheckedShiftRLWord32#,
    uncheckedShiftL64#,
    uncheckedShiftRL64#,
    unsafeCoerce#,
    word2Int#,
    word8ToWord#,
    word32ToWord#,
    word64ToWord#,
    writeWordArray#,
    writeArray#,
    casArray#,
    writeMutVar#,
    Word#,
    Word8#,
    Word16#,
    Word32#,
    Word64#,
    xor#,
    xorI#,
    xorWord8#,
    xorWord16#,
    xorWord32#,
    nullAddr#,
    plusAddr#,
    minusAddr#,
    remAddr#,
    eqAddr#,
    neAddr#,
    ltAddr#,
    leAddr#,
    gtAddr#,
    geAddr#,
    addr2Int#,
    int2Addr#,
    indexWord16OffAddr#,
    indexWord8OffAddrAsWord16#,
    indexWord8OffAddrAsWord32#,
    indexWord8OffAddrAsWord64#,
    indexWord8OffAddrAsFloat#,
    indexWord8OffAddrAsDouble#,
    readWord8OffAddr#,
    readWord16OffAddr#,
    readWord32OffAddr#,
    readWord64OffAddr#,
    readWord8OffAddrAsWord16#,
    readWord8OffAddrAsWord32#,
    readWord8OffAddrAsWord64#,
    readWord8OffAddrAsFloat#,
    readWord8OffAddrAsDouble#,
    writeWord8OffAddr#,
    writeWord16OffAddr#,
    writeWord32OffAddr#,
    writeWord64OffAddr#,
    writeWord8OffAddrAsWord16#,
    writeWord8OffAddrAsWord32#,
    writeWord8OffAddrAsWord64#,
    writeWord8OffAddrAsFloat#,
    writeWord8OffAddrAsDouble#,
    cstringLength#,
    compareByteArrays#,
    copyMutableByteArray#,
    copyByteArrayToAddr#,
    copyMutableByteArrayToAddr#,
    wordToWord8#,
    wordToWord16#,
    wordToWord32#,
    wordToWord64#,
    word16ToWord#,
    eqWord8#,
    eqWord64#,
    neWord64#,
    ltWord64#,
    leWord64#,
    gtWord64#,
    geWord64#,
    (>#),
    (>=#),
    (<=#),
    (/=#),
    touch#,
    sameMutableByteArray#,
    setByteArray#,
    indexAddrArray#,
    indexDoubleArray#,
    indexFloatArray#,
    indexInt8Array#,
    indexInt16Array#,
    indexInt32Array#,
    indexInt64Array#,
    indexIntArray#,
    indexStablePtrArray#,
    indexCharArray#,
    indexWideCharArray#,
    indexWord8Array#,
    indexWord16Array#,
    indexWord32Array#,
    indexWord64Array#,
    indexWord8ArrayAsWord16#,
    indexWord8ArrayAsWord32#,
    indexWord8ArrayAsWord64#,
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
    readWord8ArrayAsWord16#,
    readWord8ArrayAsWord32#,
    readWord8ArrayAsWord64#,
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
    writeWord8ArrayAsWord16#,
    writeWord8ArrayAsWord32#,
    writeWord8ArrayAsWord64#,
    indexWord8ArrayAsChar#,
    readWord8ArrayAsChar#,
    writeWord8ArrayAsChar#,
    indexWord8ArrayAsWideChar#,
    readWord8ArrayAsWideChar#,
    writeWord8ArrayAsWideChar#,
    indexWord8ArrayAsInt#,
    readWord8ArrayAsInt#,
    writeWord8ArrayAsInt#,
    indexWord8ArrayAsWord#,
    readWord8ArrayAsWord#,
    writeWord8ArrayAsWord#,
    indexWord8ArrayAsInt16#,
    readWord8ArrayAsInt16#,
    writeWord8ArrayAsInt16#,
    indexWord8ArrayAsInt32#,
    readWord8ArrayAsInt32#,
    writeWord8ArrayAsInt32#,
    indexWord8ArrayAsFloat#,
    readWord8ArrayAsFloat#,
    writeWord8ArrayAsFloat#,
    indexWord8ArrayAsDouble#,
    readWord8ArrayAsDouble#,
    writeWord8ArrayAsDouble#,
    indexWord8ArrayAsAddr#,
    readWord8ArrayAsAddr#,
    writeWord8ArrayAsAddr#,
    indexWord8ArrayAsStablePtr#,
    readWord8ArrayAsStablePtr#,
    writeWord8ArrayAsStablePtr#,
    indexWord8OffAddrAsChar#,
    readWord8OffAddrAsChar#,
    writeWord8OffAddrAsChar#,
    indexWord8OffAddrAsWideChar#,
    readWord8OffAddrAsWideChar#,
    writeWord8OffAddrAsWideChar#,
    indexWord8OffAddrAsInt#,
    readWord8OffAddrAsInt#,
    writeWord8OffAddrAsInt#,
    indexWord8OffAddrAsWord#,
    readWord8OffAddrAsWord#,
    writeWord8OffAddrAsWord#,
    indexWord8OffAddrAsInt16#,
    readWord8OffAddrAsInt16#,
    writeWord8OffAddrAsInt16#,
    indexWord8OffAddrAsInt32#,
    readWord8OffAddrAsInt32#,
    writeWord8OffAddrAsInt32#,
    indexWord8OffAddrAsAddr#,
    readWord8OffAddrAsAddr#,
    writeWord8OffAddrAsAddr#,
    indexWord8OffAddrAsStablePtr#,
    readWord8OffAddrAsStablePtr#,
    writeWord8OffAddrAsStablePtr#,
    uncheckedIShiftL#,
    uncheckedIShiftRA#,
    uncheckedIShiftRL#,
    clz#,
    intToInt8#,
    int8ToInt#,
    intToInt16#,
    int16ToInt#,
    narrow16Int#,
    intToInt32#,
    int32ToInt#,
    narrow32Int#,
    intToInt64#,
    int64ToInt#,
    plusWord8#,
    subWord8#,
    timesWord8#,
    plusWord16#,
    subWord16#,
    timesWord16#,
    plusWord32#,
    subWord32#,
    timesWord32#,
    plusInt8#,
    subInt8#,
    timesInt8#,
    plusInt16#,
    subInt16#,
    timesInt16#,
    plusInt32#,
    subInt32#,
    timesInt32#,
    word8ToInt8#,
    int8ToWord8#,
    word16ToInt16#,
    int16ToWord16#,
    word32ToInt32#,
    int32ToWord32#,
    word64ToInt64#,
    int64ToWord64#,
    plusWord2#,
    popCnt8#,
    popCnt16#,
    popCnt32#,
    popCnt64#,
    clz8#,
    clz16#,
    clz32#,
    clz64#,
    ctz8#,
    ctz16#,
    ctz32#,
    ctz64#,
    plusFloat#,
    minusFloat#,
    timesFloat#,
    sqrtFloat#,
    fmaddFloat#,
    fmsubFloat#,
    fnmaddFloat#,
    fnmsubFloat#,
    expFloat#,
    logFloat#,
    sinFloat#,
    cosFloat#,
    tanFloat#,
    asinFloat#,
    acosFloat#,
    atanFloat#,
    sinhFloat#,
    coshFloat#,
    tanhFloat#,
    asinhFloat#,
    expm1Float#,
    log1pFloat#,
    acoshFloat#,
    atanhFloat#,
    divideFloat#,
    powerFloat#,
    negateFloat#,
    fabsFloat#,
    int2Float#,
    float2Int#,
    gtFloat#,
    geFloat#,
    ltFloat#,
    leFloat#,
    eqFloat#,
    neFloat#,
    (+##),
    (-##),
    (*##),
    sqrtDouble#,
    fmaddDouble#,
    fmsubDouble#,
    fnmaddDouble#,
    fnmsubDouble#,
    expDouble#,
    logDouble#,
    sinDouble#,
    cosDouble#,
    tanDouble#,
    asinDouble#,
    acosDouble#,
    atanDouble#,
    sinhDouble#,
    coshDouble#,
    tanhDouble#,
    asinhDouble#,
    expm1Double#,
    log1pDouble#,
    acoshDouble#,
    atanhDouble#,
    (/##),
    (**##),
    negateDouble#,
    fabsDouble#,
    int2Double#,
    double2Int#,
    (>##),
    (>=##),
    (<##),
    (<=##),
    (==##),
    (/=##),
    ctz#,
    eqWord#,
    geWord#,
    gtWord#,
    leWord#,
    ltWord#,
    minusWord#,
    neWord#,
    remWord#,
    timesWord#,
    timesWord2#,
    timesInt2#,
    mulIntMayOflo#,
    byteSwap#,
    byteSwap16#,
    byteSwap32#,
    byteSwap64#,
    double2Float#,
    float2Double#,
    castFloatToWord32#,
    castWord32ToFloat#,
    castDoubleToWord64#,
    castWord64ToDouble#,
    yield#,
  )
where

import GHC.Prim.Exception (compactionFailed)
import GHC.Types (Any, Coercible, Levity (..), RuntimeRep (..), TYPE, Type, UnliftedType)

type Int# :: TYPE 'IntRep
data Int#

type Int8# :: TYPE 'Int8Rep
data Int8#

type Int16# :: TYPE 'Int16Rep
data Int16#

type Int32# :: TYPE 'Int32Rep
data Int32#

type Int64# :: TYPE 'Int64Rep
data Int64#

type Word# :: TYPE 'WordRep
data Word#

type Word8# :: TYPE 'Word8Rep
data Word8#

type Word16# :: TYPE 'Word16Rep
data Word16#

type Word32# :: TYPE 'Word32Rep
data Word32#

type Word64# :: TYPE 'Word64Rep
data Word64#

type Char# :: TYPE 'WordRep
data Char#

type Float# :: TYPE 'FloatRep
data Float#

type Double# :: TYPE 'DoubleRep
data Double#

type State# :: Type -> TYPE ('TupleRep '[])
data State# s

type role State# nominal

type Addr# :: TYPE 'AddrRep
data Addr#

type Array# :: forall (l :: Levity). TYPE ('BoxedRep l) -> UnliftedType
data Array# a

type role Array# representational

type Compact# :: UnliftedType
data Compact#

type ByteArray# :: UnliftedType
data ByteArray#

type MutableArray# :: forall (l :: Levity). Type -> TYPE ('BoxedRep l) -> UnliftedType
data MutableArray# d a

type role MutableArray# nominal representational

type SmallArray# :: forall (l :: Levity). TYPE ('BoxedRep l) -> UnliftedType
data SmallArray# a

type role SmallArray# representational

type SmallMutableArray# :: forall (l :: Levity). Type -> TYPE ('BoxedRep l) -> UnliftedType
data SmallMutableArray# d a

type role SmallMutableArray# nominal representational

type MutableByteArray# :: Type -> UnliftedType
data MutableByteArray# d

type role MutableByteArray# nominal

type MVar# :: forall (l :: Levity). Type -> TYPE ('BoxedRep l) -> UnliftedType
data MVar# d a

type role MVar# nominal representational

type MutVar# :: forall (l :: Levity). Type -> TYPE ('BoxedRep l) -> UnliftedType
data MutVar# d a

type role MutVar# nominal representational

type TVar# :: Type -> Type -> UnliftedType
data TVar# d a

type role TVar# nominal representational

type ThreadId# :: UnliftedType
data ThreadId#

type StableName# :: forall (l :: Levity). TYPE ('BoxedRep l) -> UnliftedType
data StableName# a

type PromptTag# :: Type -> UnliftedType
data PromptTag# a

type role PromptTag# representational

-- | The part of a continuation that 'control0#' captured: the frames between
-- the call and the prompt it aborted to. Only 'aihcResume#' consumes it, so
-- the type is private to this module.
type AihcContinuation# :: UnliftedType
data AihcContinuation#

type StablePtr# :: Type -> TYPE 'AddrRep
data StablePtr# a

type role StablePtr# representational

type RealWorld :: Type
data RealWorld

type Proxy# :: forall k. k -> TYPE ('TupleRep '[])
data Proxy# (a :: k)

foreign import prim proxy# :: forall {k} (a :: k). Proxy# a

foreign import prim reallyUnsafePtrEquality# :: forall {l :: Levity} {k :: Levity} (a :: TYPE ('BoxedRep l)) (b :: TYPE ('BoxedRep k)). a -> b -> Int#

foreign import prim raise# :: forall (r :: RuntimeRep) a (b :: TYPE r). a -> b

-- | Raise an exception at a precise point in the @IO@ state thread. The
-- state token keeps the raise from floating out of the @IO@ action that
-- wrote it, which is what separates a precise exception from 'raise#'.
foreign import prim
  raiseIO# ::
    forall (r :: RuntimeRep) a (b :: TYPE r).
    a ->
    State# RealWorld ->
    (# State# RealWorld, b #)

foreign import prim unsafeCoerce# :: forall (q :: RuntimeRep) (r :: RuntimeRep) (a :: TYPE q) (b :: TYPE r). a -> b

-- | Change the type of a value with the same representation. The value can
-- have any runtime representation, as in GHC. No function can bind such a
-- value. Thus the desugarer changes each use to an @unsafeCoerce#@ at the
-- representation of the use, and this body does not run.
coerce :: forall {r :: RuntimeRep} (a :: TYPE r) (b :: TYPE r). (Coercible a b) => a -> b
coerce = unsafeCoerce# liftedCoerce

liftedCoerce :: Any -> Any
liftedCoerce value = value

-- | Evaluate the first argument to weak head normal form, and then return the
-- second argument. If the first argument is bottom, the result is bottom.
foreign import prim seq :: forall (r :: RuntimeRep) a (b :: TYPE r). a -> b -> b

-- | Build the constructor of an enumeration type from its tag. The result
-- type must be an enumeration type constructor, and the tag must be in
-- range; the compiler turns a use into a case over the tag.
foreign import prim tagToEnum# :: forall a. Int# -> a

-- | Give the zero-based index of the constructor of a value in its data
-- declaration. The compiler evaluates the argument first, and then reads
-- the index from the info table of the value. The two names have the same
-- behavior: GHC selects one of them from the number of constructors.
foreign import prim dataToTagSmall# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). a -> Int#

-- | See 'dataToTagSmall#'.
foreign import prim dataToTagLarge# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). a -> Int#

-- | Give the field of a value at a zero-based position in its constructor.
-- The compiler evaluates the first argument first. All the fields of the
-- constructor must be boxed, and the constructor must have no constraints.
-- The position must be the one of a field, and the result type must be the
-- type of that field. The tables of "GHC.Prim.Deriving" use it.
foreign import prim aihcDataField# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) b. a -> Int# -> (# b #)

infixr 0 `seq`

foreign import prim realWorld# :: State# RealWorld

-- | Apply a state transformer to the real world token. The result can have
-- any runtime representation.
foreign import prim runRW# :: forall (r :: RuntimeRep) (o :: TYPE r). (State# RealWorld -> o) -> o

-- | Run the continuation while the first argument stays reachable. The
-- collector uses explicit root lists, so keeping the value alive costs no
-- code and this is the continuation applied to the state token.
foreign import prim keepAlive# :: forall (q :: RuntimeRep) (a :: TYPE q) (r :: RuntimeRep) (o :: TYPE r). a -> State# RealWorld -> (State# RealWorld -> o) -> o

-- | Force the first argument, sequenced against the state token.
foreign import prim seq# :: forall a d. a -> State# d -> (# State# d, a #)

-- | Make a spark: a thunk that another capability can evaluate when it has
-- no other work. The result is the same value.
spark# :: a -> State# d -> (# State# d, a #)
spark# value state = case aihcSpark# value state of
  next -> (# next, value #)

-- | Put a value into the spark pool of this capability. The call evaluates
-- nothing. With one capability it does nothing.
foreign import prim aihcSpark# :: a -> State# d -> State# d

foreign import prim noDuplicate# :: State# d -> State# d

foreign import prim compactNew# :: Word# -> State# RealWorld -> (# State# RealWorld, Compact# #)

foreign import prim compactContains# :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim compactContainsAny# :: a -> State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim compactResize# :: Compact# -> Word# -> State# RealWorld -> State# RealWorld

foreign import prim compactSize# :: Compact# -> State# RealWorld -> (# State# RealWorld, Word# #)

-- | Get the first block image. Keep the region alive while you use the address.
-- Do not write to exported blocks.
foreign import prim compactGetFirstBlock# :: Compact# -> State# RealWorld -> (# State# RealWorld, Addr#, Word# #)

foreign import prim compactGetNextBlock# :: Compact# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr#, Word# #)

-- | Allocate space for one block image. The garbage collector cannot see it.
foreign import prim compactAllocateBlock# :: Word# -> Addr# -> State# RealWorld -> (# State# RealWorld, Addr# #)

-- | Import trusted block images from the same executable.
-- A null result address reports an invalid image.
-- Raw address fields keep their original values.
foreign import prim compactFixupPointers# :: Addr# -> Addr# -> State# RealWorld -> (# State# RealWorld, Compact#, Addr# #)

-- | Get the address of an evaluated value. The address does not keep it alive.
-- Use the address only while the value stays there.
foreign import prim anyToAddr# :: a -> State# RealWorld -> (# State# RealWorld, Addr# #)

foreign import prim addrToAny# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Addr# -> (# a #)

foreign import prim aihcCompactCanCopy# :: Any -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | The entry of the info table map for the info table of a value, after
-- its indirections, or the null address. The entry is in static memory, so
-- the address stays valid. The value is not evaluated.
foreign import prim aihcInfoSource# :: a -> State# RealWorld -> (# State# RealWorld, Addr# #)

-- | The GHC closure type number of a heap object in the low eight bits, and
-- the number of its fields, elements, or bytes in the other bits. The object
-- is not evaluated. "GHC.Exts.Heap" uses this operation and the next three.
foreign import prim aihcClosureShape# :: Any -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | Whether a field of a constructor, a function, or a thunk is a pointer.
foreign import prim aihcClosureFieldIsPointer# :: Any -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | The pointer in a field. The result is the object itself if the field is
-- not a pointer, for example after another thread claimed a thunk.
foreign import prim aihcClosurePointer# :: Any -> Int# -> State# RealWorld -> (# State# RealWorld, Any #)

-- | The word in a field that is not a pointer, or a word of a byte
-- array. The bytes after the end of a byte array are zero.
foreign import prim aihcClosureWord# :: Any -> Int# -> State# RealWorld -> (# State# RealWorld, Word# #)

foreign import prim aihcCompactNextPointer# :: Any -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim aihcCompactGetPointer# :: Any -> Int# -> State# RealWorld -> (# State# RealWorld, Any #)

foreign import prim aihcCompactSetPointer# :: Any -> Int# -> Any -> State# RealWorld -> State# RealWorld

foreign import prim aihcCompactClone# :: Compact# -> Any -> State# RealWorld -> (# State# RealWorld, Any #)

-- | Index the copies by stable name. The low bits select the branches.
-- Keep each source live until the copy completes.
data CompactCopies
  = CompactNoSharing
  | CompactEmpty
  | CompactCopies !Int# CompactEntries
  | CompactBranch CompactCopies CompactCopies

data CompactEntries
  = CompactEnd
  | CompactEntry (StableName# Any) Any Any CompactEntries

foreign import prim eqStableName# :: forall {l :: Levity} {k :: Levity} (a :: TYPE ('BoxedRep l)) (b :: TYPE ('BoxedRep k)). StableName# a -> StableName# b -> Int#

compactLookup :: StableName# Any -> Int# -> Int# -> CompactCopies -> CompactEntries
compactLookup name key shift copies = case copies of
  CompactCopies old entries -> case key ==# old of
    1# -> compactLookupEntry name entries
    _ -> CompactEnd
  CompactBranch left right -> case andI# (uncheckedIShiftRL# key shift) 1# of
    0# -> compactLookup name key (shift +# 1#) left
    _ -> compactLookup name key (shift +# 1#) right
  _ -> CompactEnd

compactLookupEntry :: StableName# Any -> CompactEntries -> CompactEntries
compactLookupEntry name entries = case entries of
  CompactEntry old _ _ rest -> case eqStableName# name old of
    1# -> entries
    _ -> compactLookupEntry name rest
  CompactEnd -> CompactEnd

compactInsert :: StableName# Any -> Int# -> Any -> Any -> Int# -> CompactCopies -> CompactCopies
compactInsert name key source copy shift copies =
  let branch left right = case andI# (uncheckedIShiftRL# key shift) 1# of
        0# -> CompactBranch (compactInsert name key source copy (shift +# 1#) left) right
        _ -> CompactBranch left (compactInsert name key source copy (shift +# 1#) right)
   in case copies of
        CompactEmpty -> CompactCopies key (CompactEntry name source copy CompactEnd)
        CompactNoSharing -> CompactNoSharing
        CompactBranch left right -> branch left right
        CompactCopies old entries -> case key ==# old of
          1# -> CompactCopies key (CompactEntry name source copy entries)
          _ -> case andI# (uncheckedIShiftRL# old shift) 1# of
            0# -> branch copies CompactEmpty
            _ -> branch CompactEmpty copies

compactAdd# :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, a #)
compactAdd# = compactAddWith CompactNoSharing

compactAddWithSharing# :: Compact# -> a -> State# RealWorld -> (# State# RealWorld, a #)
compactAddWithSharing# = compactAddWith CompactEmpty

-- | The copy raises 'compactionFailed' for an object that it cannot copy.
-- "GHC.Prim.Exception" defines it, and that module imports this module.
compactAddWith :: CompactCopies -> Compact# -> a -> State# RealWorld -> (# State# RealWorld, a #)
compactAddWith initial region value state =
  case compactCopyValue compactionFailed region initial (unsafeCoerce# value) state of
    (# next, _, copy #) -> (# next, unsafeCoerce# copy #)

compactCopyValue :: Any -> Compact# -> CompactCopies -> Any -> State# RealWorld -> (# State# RealWorld, CompactCopies, Any #)
compactCopyValue failure region copies value state =
  case seq# value state of
    (# entered, source #) -> case compactContains# region source entered of
      (# next, 1# #) -> (# next, copies, source #)
      (# next, _ #) -> case aihcCompactCanCopy# source next of
        (# checked, allowed #) -> case allowed of
          0# -> case raiseIO# failure checked of
            (# failed, result #) -> (# failed, copies, result #)
          _ -> case copies of
            CompactNoSharing -> case aihcCompactClone# region source checked of
              (# cloned, copy #) -> compactCopyFields failure region copies source copy 0# cloned
            _ -> case makeStableName# source checked of
              (# named, name #) -> case stableNameToInt# name of
                key -> case compactLookup name key 0# copies of
                  CompactEntry _ _ copy _ -> (# named, copies, copy #)
                  _ -> case aihcCompactClone# region source named of
                    (# cloned, copy #) ->
                      compactCopyFields failure region (compactInsert name key source copy 0# copies) source copy 0# cloned

compactCopyFields :: Any -> Compact# -> CompactCopies -> Any -> Any -> Int# -> State# RealWorld -> (# State# RealWorld, CompactCopies, Any #)
compactCopyFields failure region copies source copy start state =
  case aihcCompactNextPointer# source start state of
    (# next, field #) -> case field <# 0# of
      1# -> (# next, copies, copy #)
      _ -> case aihcCompactGetPointer# source field next of
        (# readState, child #) -> case compactCopyValue failure region copies child readState of
          (# copied, updated, childCopy #) -> case aihcCompactSetPointer# copy field childCopy copied of
            written -> compactCopyFields failure region updated source copy (field +# 1#) written

foreign import prim makeStableName# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). a -> State# RealWorld -> (# State# RealWorld, StableName# a #)

foreign import prim stableNameToInt# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). StableName# a -> Int#

foreign import prim compareInt# :: Int# -> Int# -> Int#

foreign import prim divInt# :: Int# -> Int# -> Int#

foreign import prim quotInt# :: Int# -> Int# -> Int#

foreign import prim remInt# :: Int# -> Int# -> Int#

-- | The quotient and the remainder of a division that rounds toward zero.
quotRemInt# :: Int# -> Int# -> (# Int#, Int# #)
quotRemInt# left right = (# quotInt# left right, remInt# left right #)

foreign import prim negateInt# :: Int# -> Int#

infixl 6 +#, -#

infixl 7 *#

infix 4 <#, <=#, >#, >=#, ==#, /=#

foreign import prim (+#) :: Int# -> Int# -> Int#

foreign import prim (-#) :: Int# -> Int# -> Int#

foreign import prim (*#) :: Int# -> Int# -> Int#

foreign import prim (<#) :: Int# -> Int# -> Int#

foreign import prim (==#) :: Int# -> Int# -> Int#

foreign import prim ord# :: Char# -> Int#

foreign import prim chr# :: Int# -> Char#

foreign import prim eqChar# :: Char# -> Char# -> Int#

foreign import prim neChar# :: Char# -> Char# -> Int#

foreign import prim ltChar# :: Char# -> Char# -> Int#

foreign import prim leChar# :: Char# -> Char# -> Int#

foreign import prim gtChar# :: Char# -> Char# -> Int#

foreign import prim geChar# :: Char# -> Char# -> Int#

foreign import prim addIntC# :: Int# -> Int# -> (# Int#, Int# #)

foreign import prim subIntC# :: Int# -> Int# -> (# Int#, Int# #)

foreign import prim plusWord# :: Word# -> Word# -> Word#

foreign import prim minusWord# :: Word# -> Word# -> Word#

foreign import prim timesWord# :: Word# -> Word# -> Word#

foreign import prim addWordC# :: Word# -> Word# -> (# Word#, Int# #)

foreign import prim subWordC# :: Word# -> Word# -> (# Word#, Int# #)

foreign import prim timesWord2# :: Word# -> Word# -> (# Word#, Word# #)

foreign import prim timesInt2# :: Int# -> Int# -> (# Int#, Int#, Int# #)

-- | Give 1 when the signed product does not fit in one word, else 0.
-- GHC permits a nonzero result on a product that fits. This result is exact.
mulIntMayOflo# :: Int# -> Int# -> Int#
mulIntMayOflo# left right = case timesInt2# left right of
  (# needed, _, _ #) -> needed

foreign import prim byteSwap# :: Word# -> Word#

foreign import prim byteSwap16# :: Word# -> Word#

foreign import prim byteSwap32# :: Word# -> Word#

foreign import prim byteSwap64# :: Word64# -> Word64#

foreign import prim double2Float# :: Double# -> Float#

foreign import prim float2Double# :: Float# -> Double#

foreign import prim castFloatToWord32# :: Float# -> Word32#

foreign import prim castWord32ToFloat# :: Word32# -> Float#

foreign import prim castDoubleToWord64# :: Double# -> Word64#

foreign import prim castWord64ToDouble# :: Word64# -> Double#

foreign import prim quotWord# :: Word# -> Word# -> Word#

foreign import prim remWord# :: Word# -> Word# -> Word#

foreign import prim quotRemWord# :: Word# -> Word# -> (# Word#, Word# #)

foreign import prim quotRemWord2# :: Word# -> Word# -> Word# -> (# Word#, Word# #)

foreign import prim and# :: Word# -> Word# -> Word#

foreign import prim andWord8# :: Word8# -> Word8# -> Word8#

foreign import prim andWord16# :: Word16# -> Word16# -> Word16#

foreign import prim andWord32# :: Word32# -> Word32# -> Word32#

foreign import prim or# :: Word# -> Word# -> Word#

foreign import prim orWord8# :: Word8# -> Word8# -> Word8#

foreign import prim orWord16# :: Word16# -> Word16# -> Word16#

foreign import prim orWord32# :: Word32# -> Word32# -> Word32#

foreign import prim xor# :: Word# -> Word# -> Word#

foreign import prim xorWord8# :: Word8# -> Word8# -> Word8#

foreign import prim xorWord16# :: Word16# -> Word16# -> Word16#

foreign import prim xorWord32# :: Word32# -> Word32# -> Word32#

foreign import prim not# :: Word# -> Word#

foreign import prim notI# :: Int# -> Int#

foreign import prim andI# :: Int# -> Int# -> Int#

foreign import prim orI# :: Int# -> Int# -> Int#

foreign import prim xorI# :: Int# -> Int# -> Int#

foreign import prim uncheckedShiftL# :: Word# -> Int# -> Word#

foreign import prim uncheckedShiftRL# :: Word# -> Int# -> Word#

foreign import prim uncheckedShiftLWord16# :: Word16# -> Int# -> Word16#

foreign import prim uncheckedShiftRLWord16# :: Word16# -> Int# -> Word16#

foreign import prim uncheckedShiftLWord32# :: Word32# -> Int# -> Word32#

foreign import prim uncheckedShiftRLWord32# :: Word32# -> Int# -> Word32#

foreign import prim uncheckedShiftL64# :: Word64# -> Int# -> Word64#

foreign import prim uncheckedShiftRL64# :: Word64# -> Int# -> Word64#

foreign import prim int2Word# :: Int# -> Word#

foreign import prim word2Int# :: Word# -> Int#

foreign import prim word8ToWord# :: Word8# -> Word#

foreign import prim word32ToWord# :: Word32# -> Word#

foreign import prim word64ToWord# :: Word64# -> Word#

foreign import prim eqWord# :: Word# -> Word# -> Int#

foreign import prim neWord# :: Word# -> Word# -> Int#

foreign import prim ltWord# :: Word# -> Word# -> Int#

foreign import prim leWord# :: Word# -> Word# -> Int#

foreign import prim gtWord# :: Word# -> Word# -> Int#

foreign import prim geWord# :: Word# -> Word# -> Int#

foreign import prim clz# :: Word# -> Word#

-- Sized integer conversions and floating point arithmetic.

foreign import prim intToInt8# :: Int# -> Int8#

foreign import prim int8ToInt# :: Int8# -> Int#

foreign import prim intToInt16# :: Int# -> Int16#

foreign import prim int16ToInt# :: Int16# -> Int#

-- | Convert the low 16 bits to a signed machine integer.
narrow16Int# :: Int# -> Int#
narrow16Int# value = int16ToInt# (intToInt16# value)

foreign import prim intToInt32# :: Int# -> Int32#

foreign import prim int32ToInt# :: Int32# -> Int#

-- | Convert the low 32 bits to a signed machine integer.
narrow32Int# :: Int# -> Int#
narrow32Int# value = int32ToInt# (intToInt32# value)

foreign import prim intToInt64# :: Int# -> Int64#

foreign import prim int64ToInt# :: Int64# -> Int#

foreign import prim plusWord8# :: Word8# -> Word8# -> Word8#

foreign import prim subWord8# :: Word8# -> Word8# -> Word8#

foreign import prim timesWord8# :: Word8# -> Word8# -> Word8#

foreign import prim plusWord16# :: Word16# -> Word16# -> Word16#

foreign import prim subWord16# :: Word16# -> Word16# -> Word16#

foreign import prim timesWord16# :: Word16# -> Word16# -> Word16#

foreign import prim plusWord32# :: Word32# -> Word32# -> Word32#

foreign import prim subWord32# :: Word32# -> Word32# -> Word32#

foreign import prim timesWord32# :: Word32# -> Word32# -> Word32#

foreign import prim plusInt8# :: Int8# -> Int8# -> Int8#

foreign import prim subInt8# :: Int8# -> Int8# -> Int8#

foreign import prim timesInt8# :: Int8# -> Int8# -> Int8#

foreign import prim plusInt16# :: Int16# -> Int16# -> Int16#

foreign import prim subInt16# :: Int16# -> Int16# -> Int16#

foreign import prim timesInt16# :: Int16# -> Int16# -> Int16#

foreign import prim plusInt32# :: Int32# -> Int32# -> Int32#

foreign import prim subInt32# :: Int32# -> Int32# -> Int32#

foreign import prim timesInt32# :: Int32# -> Int32# -> Int32#

foreign import prim word8ToInt8# :: Word8# -> Int8#

foreign import prim int8ToWord8# :: Int8# -> Word8#

foreign import prim word16ToInt16# :: Word16# -> Int16#

foreign import prim int16ToWord16# :: Int16# -> Word16#

foreign import prim word32ToInt32# :: Word32# -> Int32#

foreign import prim int32ToWord32# :: Int32# -> Word32#

foreign import prim word64ToInt64# :: Word64# -> Int64#

foreign import prim int64ToWord64# :: Int64# -> Word64#

foreign import prim plusWord2# :: Word# -> Word# -> (# Word#, Word# #)

foreign import prim popCnt8# :: Word# -> Word#

foreign import prim popCnt16# :: Word# -> Word#

foreign import prim popCnt32# :: Word# -> Word#

foreign import prim popCnt64# :: Word64# -> Word#

foreign import prim clz8# :: Word# -> Word#

foreign import prim clz16# :: Word# -> Word#

foreign import prim clz32# :: Word# -> Word#

foreign import prim clz64# :: Word64# -> Word#

foreign import prim ctz8# :: Word# -> Word#

foreign import prim ctz16# :: Word# -> Word#

foreign import prim ctz32# :: Word# -> Word#

foreign import prim ctz64# :: Word64# -> Word#

foreign import prim plusFloat# :: Float# -> Float# -> Float#

foreign import prim minusFloat# :: Float# -> Float# -> Float#

foreign import prim timesFloat# :: Float# -> Float# -> Float#

foreign import prim sqrtFloat# :: Float# -> Float#

-- | @fmaddFloat# x y z@ is @x * y + z@ with one rounding.
foreign import prim fmaddFloat# :: Float# -> Float# -> Float# -> Float#

-- | @fmsubFloat# x y z@ is @x * y - z@ with one rounding.
foreign import prim fmsubFloat# :: Float# -> Float# -> Float# -> Float#

-- | @fnmaddFloat# x y z@ is @- x * y + z@ with one rounding.
foreign import prim fnmaddFloat# :: Float# -> Float# -> Float# -> Float#

-- | @fnmsubFloat# x y z@ is @- x * y - z@ with one rounding.
foreign import prim fnmsubFloat# :: Float# -> Float# -> Float# -> Float#

foreign import prim expFloat# :: Float# -> Float#

foreign import prim logFloat# :: Float# -> Float#

foreign import prim sinFloat# :: Float# -> Float#

foreign import prim cosFloat# :: Float# -> Float#

foreign import prim tanFloat# :: Float# -> Float#

foreign import prim asinFloat# :: Float# -> Float#

foreign import prim acosFloat# :: Float# -> Float#

foreign import prim atanFloat# :: Float# -> Float#

foreign import prim sinhFloat# :: Float# -> Float#

foreign import prim coshFloat# :: Float# -> Float#

foreign import prim tanhFloat# :: Float# -> Float#

foreign import prim asinhFloat# :: Float# -> Float#

foreign import prim expm1Float# :: Float# -> Float#

foreign import prim log1pFloat# :: Float# -> Float#

foreign import prim acoshFloat# :: Float# -> Float#

foreign import prim atanhFloat# :: Float# -> Float#

foreign import prim divideFloat# :: Float# -> Float# -> Float#

foreign import prim powerFloat# :: Float# -> Float# -> Float#

foreign import prim negateFloat# :: Float# -> Float#

foreign import prim fabsFloat# :: Float# -> Float#

foreign import prim int2Float# :: Int# -> Float#

foreign import prim float2Int# :: Float# -> Int#

foreign import prim gtFloat# :: Float# -> Float# -> Int#

foreign import prim geFloat# :: Float# -> Float# -> Int#

foreign import prim ltFloat# :: Float# -> Float# -> Int#

foreign import prim leFloat# :: Float# -> Float# -> Int#

foreign import prim eqFloat# :: Float# -> Float# -> Int#

foreign import prim neFloat# :: Float# -> Float# -> Int#

foreign import prim (+##) :: Double# -> Double# -> Double#

foreign import prim (-##) :: Double# -> Double# -> Double#

foreign import prim (*##) :: Double# -> Double# -> Double#

foreign import prim negateDouble# :: Double# -> Double#

foreign import prim fabsDouble# :: Double# -> Double#

foreign import prim int2Double# :: Int# -> Double#

foreign import prim double2Int# :: Double# -> Int#

foreign import prim (>##) :: Double# -> Double# -> Int#

foreign import prim (>=##) :: Double# -> Double# -> Int#

foreign import prim (<##) :: Double# -> Double# -> Int#

foreign import prim (<=##) :: Double# -> Double# -> Int#

foreign import prim (==##) :: Double# -> Double# -> Int#

foreign import prim (/=##) :: Double# -> Double# -> Int#

foreign import prim sqrtDouble# :: Double# -> Double#

-- | @fmaddDouble# x y z@ is @x * y + z@ with one rounding.
foreign import prim fmaddDouble# :: Double# -> Double# -> Double# -> Double#

-- | @fmsubDouble# x y z@ is @x * y - z@ with one rounding.
foreign import prim fmsubDouble# :: Double# -> Double# -> Double# -> Double#

-- | @fnmaddDouble# x y z@ is @- x * y + z@ with one rounding.
foreign import prim fnmaddDouble# :: Double# -> Double# -> Double# -> Double#

-- | @fnmsubDouble# x y z@ is @- x * y - z@ with one rounding.
foreign import prim fnmsubDouble# :: Double# -> Double# -> Double# -> Double#

foreign import prim expDouble# :: Double# -> Double#

foreign import prim logDouble# :: Double# -> Double#

foreign import prim sinDouble# :: Double# -> Double#

foreign import prim cosDouble# :: Double# -> Double#

foreign import prim tanDouble# :: Double# -> Double#

foreign import prim asinDouble# :: Double# -> Double#

foreign import prim acosDouble# :: Double# -> Double#

foreign import prim atanDouble# :: Double# -> Double#

foreign import prim sinhDouble# :: Double# -> Double#

foreign import prim coshDouble# :: Double# -> Double#

foreign import prim tanhDouble# :: Double# -> Double#

foreign import prim asinhDouble# :: Double# -> Double#

foreign import prim expm1Double# :: Double# -> Double#

foreign import prim log1pDouble# :: Double# -> Double#

foreign import prim acoshDouble# :: Double# -> Double#

foreign import prim atanhDouble# :: Double# -> Double#

foreign import prim (/##) :: Double# -> Double# -> Double#

foreign import prim (**##) :: Double# -> Double# -> Double#

foreign import prim ctz# :: Word# -> Word#

foreign import prim popCnt# :: Word# -> Word#

foreign import prim bitReverse# :: Word# -> Word#

foreign import prim pdep# :: Word# -> Word# -> Word#

foreign import prim pext# :: Word# -> Word# -> Word#

foreign import prim newMutVar# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. a -> State# d -> (# State# d, MutVar# d a #)

foreign import prim newMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). State# d -> (# State# d, MVar# d a #)

foreign import prim readMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> State# d -> (# State# d, a #)

foreign import prim takeMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> State# d -> (# State# d, a #)

foreign import prim putMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> a -> State# d -> State# d

foreign import prim sameMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> MVar# d a -> Int#

foreign import prim isEmptyMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> State# d -> (# State# d, Int# #)

-- | Take the contents when the variable is full. The flag is @0#@ when the
-- variable was empty, and the value field is then undefined.
foreign import prim tryTakeMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> State# d -> (# State# d, Int#, a #)

-- | Fill the variable when it is empty. The flag is @1#@ on success.
foreign import prim tryPutMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> a -> State# d -> (# State# d, Int# #)

-- | Read the contents without taking them. The flag is @0#@ when the variable
-- was empty, and the value field is then undefined.
foreign import prim tryReadMVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MVar# d a -> State# d -> (# State# d, Int#, a #)

foreign import prim readMutVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MutVar# d a -> State# d -> (# State# d, a #)

foreign import prim writeMutVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MutVar# d a -> a -> State# d -> State# d

-- | Replace a mutable variable when its current value is pointer-identical to
-- the expected value. The flag is @0#@ when the swap succeeds and @1#@ when it
-- fails; the final field is the value left in the mutable variable.
foreign import prim casMutVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MutVar# d a -> a -> a -> State# d -> (# State# d, Int#, a #)

foreign import prim sameMutVar# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). MutVar# d a -> MutVar# d a -> Int#

foreign import prim newArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. Int# -> a -> State# d -> (# State# d, MutableArray# d a #)

foreign import prim indexArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Array# a -> Int# -> (# a #)

foreign import prim readArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int# -> State# d -> (# State# d, a #)

foreign import prim writeArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int# -> a -> State# d -> State# d

foreign import prim casArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int# -> a -> a -> State# d -> (# State# d, Int#, a #)

foreign import prim unsafeFreezeArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> State# d -> (# State# d, Array# a #)

foreign import prim unsafeThawArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. Array# a -> State# d -> (# State# d, MutableArray# d a #)

foreign import prim sameMutableArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> MutableArray# d a -> Int#

foreign import prim copyArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. Array# a -> Int# -> MutableArray# d a -> Int# -> Int# -> State# d -> State# d

foreign import prim copyMutableArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int# -> MutableArray# d a -> Int# -> Int# -> State# d -> State# d

foreign import prim cloneArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Array# a -> Int# -> Int# -> Array# a

foreign import prim cloneMutableArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int# -> Int# -> State# d -> (# State# d, MutableArray# d a #)

foreign import prim freezeArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int# -> Int# -> State# d -> (# State# d, Array# a #)

foreign import prim thawArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. Array# a -> Int# -> Int# -> State# d -> (# State# d, MutableArray# d a #)

-- | The small-array family shares the boxed-array representation. GHC keeps
-- the two apart because a large 'MutableArray#' carries a card table for the
-- generational write barrier; the aihc collector has no write barrier, so
-- every small-array primitive below is the boxed-array primitive of the same
-- name under a distinct type.
foreign import prim newSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. Int# -> a -> State# d -> (# State# d, SmallMutableArray# d a #)

foreign import prim indexSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). SmallArray# a -> Int# -> (# a #)

foreign import prim readSmallArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> State# d -> (# State# d, a #)

foreign import prim writeSmallArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> a -> State# d -> State# d

foreign import prim casSmallArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> a -> a -> State# d -> (# State# d, Int#, a #)

foreign import prim unsafeFreezeSmallArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> State# d -> (# State# d, SmallArray# a #)

foreign import prim unsafeThawSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. SmallArray# a -> State# d -> (# State# d, SmallMutableArray# d a #)

foreign import prim sameSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> SmallMutableArray# d a -> Int#

foreign import prim sizeofSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). SmallArray# a -> Int#

foreign import prim sizeofSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int#

foreign import prim getSizeofSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> State# d -> (# State# d, Int# #)

foreign import prim copySmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. SmallArray# a -> Int# -> SmallMutableArray# d a -> Int# -> Int# -> State# d -> State# d

foreign import prim copySmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> SmallMutableArray# d a -> Int# -> Int# -> State# d -> State# d

foreign import prim cloneSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). SmallArray# a -> Int# -> Int# -> SmallArray# a

foreign import prim cloneSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> Int# -> State# d -> (# State# d, SmallMutableArray# d a #)

foreign import prim freezeSmallArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> Int# -> State# d -> (# State# d, SmallArray# a #)

foreign import prim thawSmallArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. SmallArray# a -> Int# -> Int# -> State# d -> (# State# d, SmallMutableArray# d a #)

foreign import prim shrinkSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> State# d -> State# d

foreign import prim resizeSmallMutableArray# :: forall {l :: Levity} d (a :: TYPE ('BoxedRep l)). SmallMutableArray# d a -> Int# -> a -> State# d -> (# State# d, SmallMutableArray# d a #)

foreign import prim sameMutableByteArray# :: MutableByteArray# d -> MutableByteArray# d -> Int#

foreign import prim newByteArray# :: Int# -> State# d -> (# State# d, MutableByteArray# d #)

foreign import prim newPinnedByteArray# :: Int# -> State# d -> (# State# d, MutableByteArray# d #)

foreign import prim newAlignedPinnedByteArray# :: Int# -> Int# -> State# d -> (# State# d, MutableByteArray# d #)

foreign import prim isMutableByteArrayPinned# :: MutableByteArray# d -> Int#

foreign import prim isByteArrayPinned# :: ByteArray# -> Int#

foreign import prim byteArrayContents# :: ByteArray# -> Addr#

foreign import prim mutableByteArrayContents# :: MutableByteArray# d -> Addr#

foreign import prim shrinkMutableByteArray# :: MutableByteArray# d -> Int# -> State# d -> State# d

-- | Change the size of a byte array. As in GHC, a size that is not more than
-- the current size shrinks the array in place and gives the same array. Some
-- packages use the original array after a shrink, for example base16. A
-- larger size copies the array into a new array.
resizeMutableByteArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, MutableByteArray# d #)
resizeMutableByteArray# array size state = case getSizeofMutableByteArray# array state of
  (# state1, current #) -> case size <=# current of
    0# -> aihcResizeMutableByteArrayCopy# array size state1
    _ -> (# shrinkMutableByteArray# array size state1, array #)

foreign import prim "resizeMutableByteArray#" aihcResizeMutableByteArrayCopy# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, MutableByteArray# d #)

foreign import prim unsafeFreezeByteArray# :: MutableByteArray# d -> State# d -> (# State# d, ByteArray# #)

foreign import prim unsafeThawByteArray# :: ByteArray# -> State# d -> (# State# d, MutableByteArray# d #)

foreign import prim sizeofByteArray# :: ByteArray# -> Int#

foreign import prim getSizeofMutableByteArray# :: MutableByteArray# d -> State# d -> (# State# d, Int# #)

foreign import prim copyAddrToByteArray# :: Addr# -> MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim indexInt8OffAddr# :: Addr# -> Int# -> Int8#

foreign import prim readInt8OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Int8# #)

foreign import prim writeInt8OffAddr# :: Addr# -> Int# -> Int8# -> State# d -> State# d

foreign import prim indexInt16OffAddr# :: Addr# -> Int# -> Int16#

foreign import prim readInt16OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Int16# #)

foreign import prim writeInt16OffAddr# :: Addr# -> Int# -> Int16# -> State# d -> State# d

foreign import prim indexInt32OffAddr# :: Addr# -> Int# -> Int32#

foreign import prim readInt32OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Int32# #)

foreign import prim writeInt32OffAddr# :: Addr# -> Int# -> Int32# -> State# d -> State# d

foreign import prim indexInt64OffAddr# :: Addr# -> Int# -> Int64#

foreign import prim readInt64OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Int64# #)

foreign import prim writeInt64OffAddr# :: Addr# -> Int# -> Int64# -> State# d -> State# d

foreign import prim indexIntOffAddr# :: Addr# -> Int# -> Int#

foreign import prim readIntOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim writeIntOffAddr# :: Addr# -> Int# -> Int# -> State# d -> State# d

foreign import prim indexWordOffAddr# :: Addr# -> Int# -> Word#

foreign import prim readWordOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Word# #)

foreign import prim writeWordOffAddr# :: Addr# -> Int# -> Word# -> State# d -> State# d

foreign import prim indexAddrOffAddr# :: Addr# -> Int# -> Addr#

foreign import prim readAddrOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Addr# #)

foreign import prim writeAddrOffAddr# :: Addr# -> Int# -> Addr# -> State# d -> State# d

foreign import prim indexFloatOffAddr# :: Addr# -> Int# -> Float#

foreign import prim readFloatOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Float# #)

foreign import prim writeFloatOffAddr# :: Addr# -> Int# -> Float# -> State# d -> State# d

foreign import prim indexDoubleOffAddr# :: Addr# -> Int# -> Double#

foreign import prim readDoubleOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Double# #)

foreign import prim writeDoubleOffAddr# :: Addr# -> Int# -> Double# -> State# d -> State# d

foreign import prim indexWideCharOffAddr# :: Addr# -> Int# -> Char#

foreign import prim readWideCharOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim writeWideCharOffAddr# :: Addr# -> Int# -> Char# -> State# d -> State# d

foreign import prim indexStablePtrOffAddr# :: Addr# -> Int# -> StablePtr# a

foreign import prim readStablePtrOffAddr# :: Addr# -> Int# -> State# d -> (# State# d, StablePtr# a #)

foreign import prim writeStablePtrOffAddr# :: Addr# -> Int# -> StablePtr# a -> State# d -> State# d

foreign import prim readCharArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim writeCharArray# :: MutableByteArray# d -> Int# -> Char# -> State# d -> State# d

foreign import prim sizeofMutableByteArray# :: MutableByteArray# d -> Int#

foreign import prim copyMutableByteArrayNonOverlapping# :: MutableByteArray# d -> Int# -> MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim indexWord8OffAddr# :: Addr# -> Int# -> Word8#

-- | Read one unsigned byte as a character at the byte offset.
indexCharOffAddr# :: Addr# -> Int# -> Char#
indexCharOffAddr# address offset = chr# (word2Int# (word8ToWord# (indexWord8OffAddr# address offset)))

foreign import prim indexWord32OffAddr# :: Addr# -> Int# -> Word32#

foreign import prim indexWord64OffAddr# :: Addr# -> Int# -> Word64#

foreign import prim sizeofArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Array# a -> Int#

foreign import prim sizeofMutableArray# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) d. MutableArray# d a -> Int#

foreign import prim fetchAddWordAddr# :: Addr# -> Word# -> State# d -> (# State# d, Word# #)

foreign import prim fetchAddIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim fetchSubIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim fetchAndIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim fetchNandIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim fetchOrIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim fetchXorIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim casIntArray# :: MutableByteArray# d -> Int# -> Int# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim atomicReadIntArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim atomicWriteIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim indexWordArray# :: ByteArray# -> Int# -> Word#

foreign import prim readWordArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word# #)

foreign import prim writeWordArray# :: MutableByteArray# d -> Int# -> Word# -> State# d -> State# d

foreign import prim copyByteArray# :: ByteArray# -> Int# -> MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim nullAddr# :: Addr#

foreign import prim plusAddr# :: Addr# -> Int# -> Addr#

foreign import prim minusAddr# :: Addr# -> Addr# -> Int#

foreign import prim remAddr# :: Addr# -> Int# -> Int#

foreign import prim eqAddr# :: Addr# -> Addr# -> Int#

foreign import prim neAddr# :: Addr# -> Addr# -> Int#

foreign import prim ltAddr# :: Addr# -> Addr# -> Int#

foreign import prim leAddr# :: Addr# -> Addr# -> Int#

foreign import prim gtAddr# :: Addr# -> Addr# -> Int#

foreign import prim geAddr# :: Addr# -> Addr# -> Int#

foreign import prim addr2Int# :: Addr# -> Int#

foreign import prim int2Addr# :: Int# -> Addr#

foreign import prim indexWord16OffAddr# :: Addr# -> Int# -> Word16#

foreign import prim indexWord8OffAddrAsWord16# :: Addr# -> Int# -> Word16#

foreign import prim indexWord8OffAddrAsWord32# :: Addr# -> Int# -> Word32#

foreign import prim indexWord8OffAddrAsWord64# :: Addr# -> Int# -> Word64#

foreign import prim indexWord8OffAddrAsFloat# :: Addr# -> Int# -> Float#

foreign import prim indexWord8OffAddrAsDouble# :: Addr# -> Int# -> Double#

foreign import prim readWord8OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Word8# #)

foreign import prim readWord16OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Word16# #)

foreign import prim readWord32OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Word32# #)

foreign import prim readWord64OffAddr# :: Addr# -> Int# -> State# d -> (# State# d, Word64# #)

foreign import prim readWord8OffAddrAsWord16# :: Addr# -> Int# -> State# d -> (# State# d, Word16# #)

foreign import prim readWord8OffAddrAsWord32# :: Addr# -> Int# -> State# d -> (# State# d, Word32# #)

foreign import prim readWord8OffAddrAsWord64# :: Addr# -> Int# -> State# d -> (# State# d, Word64# #)

foreign import prim readWord8OffAddrAsFloat# :: Addr# -> Int# -> State# d -> (# State# d, Float# #)

foreign import prim readWord8OffAddrAsDouble# :: Addr# -> Int# -> State# d -> (# State# d, Double# #)

foreign import prim writeWord8OffAddr# :: Addr# -> Int# -> Word8# -> State# d -> State# d

foreign import prim writeWord16OffAddr# :: Addr# -> Int# -> Word16# -> State# d -> State# d

foreign import prim writeWord32OffAddr# :: Addr# -> Int# -> Word32# -> State# d -> State# d

foreign import prim writeWord64OffAddr# :: Addr# -> Int# -> Word64# -> State# d -> State# d

foreign import prim writeWord8OffAddrAsWord16# :: Addr# -> Int# -> Word16# -> State# d -> State# d

foreign import prim writeWord8OffAddrAsWord32# :: Addr# -> Int# -> Word32# -> State# d -> State# d

foreign import prim writeWord8OffAddrAsWord64# :: Addr# -> Int# -> Word64# -> State# d -> State# d

foreign import prim writeWord8OffAddrAsFloat# :: Addr# -> Int# -> Float# -> State# d -> State# d

foreign import prim writeWord8OffAddrAsDouble# :: Addr# -> Int# -> Double# -> State# d -> State# d

foreign import prim cstringLength# :: Addr# -> Int#

foreign import prim compareByteArrays# :: ByteArray# -> Int# -> ByteArray# -> Int# -> Int# -> Int#

foreign import prim copyMutableByteArray# :: MutableByteArray# d -> Int# -> MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim copyByteArrayToAddr# :: ByteArray# -> Int# -> Addr# -> Int# -> State# d -> State# d

foreign import prim copyMutableByteArrayToAddr# :: MutableByteArray# d -> Int# -> Addr# -> Int# -> State# d -> State# d

foreign import prim wordToWord8# :: Word# -> Word8#

foreign import prim wordToWord16# :: Word# -> Word16#

foreign import prim wordToWord32# :: Word# -> Word32#

foreign import prim wordToWord64# :: Word# -> Word64#

foreign import prim word16ToWord# :: Word16# -> Word#

foreign import prim eqWord8# :: Word8# -> Word8# -> Int#

foreign import prim eqInt8# :: Int8# -> Int8# -> Int#

foreign import prim neInt8# :: Int8# -> Int8# -> Int#

foreign import prim ltInt8# :: Int8# -> Int8# -> Int#

foreign import prim leInt8# :: Int8# -> Int8# -> Int#

foreign import prim gtInt8# :: Int8# -> Int8# -> Int#

foreign import prim geInt8# :: Int8# -> Int8# -> Int#

foreign import prim eqInt16# :: Int16# -> Int16# -> Int#

foreign import prim neInt16# :: Int16# -> Int16# -> Int#

foreign import prim ltInt16# :: Int16# -> Int16# -> Int#

foreign import prim leInt16# :: Int16# -> Int16# -> Int#

foreign import prim gtInt16# :: Int16# -> Int16# -> Int#

foreign import prim geInt16# :: Int16# -> Int16# -> Int#

foreign import prim eqInt32# :: Int32# -> Int32# -> Int#

foreign import prim neInt32# :: Int32# -> Int32# -> Int#

foreign import prim ltInt32# :: Int32# -> Int32# -> Int#

foreign import prim leInt32# :: Int32# -> Int32# -> Int#

foreign import prim gtInt32# :: Int32# -> Int32# -> Int#

foreign import prim geInt32# :: Int32# -> Int32# -> Int#

foreign import prim neWord8# :: Word8# -> Word8# -> Int#

foreign import prim ltWord8# :: Word8# -> Word8# -> Int#

foreign import prim leWord8# :: Word8# -> Word8# -> Int#

foreign import prim gtWord8# :: Word8# -> Word8# -> Int#

foreign import prim geWord8# :: Word8# -> Word8# -> Int#

foreign import prim eqWord16# :: Word16# -> Word16# -> Int#

foreign import prim neWord16# :: Word16# -> Word16# -> Int#

foreign import prim ltWord16# :: Word16# -> Word16# -> Int#

foreign import prim leWord16# :: Word16# -> Word16# -> Int#

foreign import prim gtWord16# :: Word16# -> Word16# -> Int#

foreign import prim geWord16# :: Word16# -> Word16# -> Int#

foreign import prim eqWord32# :: Word32# -> Word32# -> Int#

foreign import prim neWord32# :: Word32# -> Word32# -> Int#

foreign import prim ltWord32# :: Word32# -> Word32# -> Int#

foreign import prim leWord32# :: Word32# -> Word32# -> Int#

foreign import prim gtWord32# :: Word32# -> Word32# -> Int#

foreign import prim geWord32# :: Word32# -> Word32# -> Int#

foreign import prim and64# :: Word64# -> Word64# -> Word64#

foreign import prim or64# :: Word64# -> Word64# -> Word64#

foreign import prim xor64# :: Word64# -> Word64# -> Word64#

foreign import prim not64# :: Word64# -> Word64#

foreign import prim plusWord64# :: Word64# -> Word64# -> Word64#

foreign import prim subWord64# :: Word64# -> Word64# -> Word64#

foreign import prim timesWord64# :: Word64# -> Word64# -> Word64#

foreign import prim plusInt64# :: Int64# -> Int64# -> Int64#

foreign import prim subInt64# :: Int64# -> Int64# -> Int64#

foreign import prim timesInt64# :: Int64# -> Int64# -> Int64#

foreign import prim quotInt64# :: Int64# -> Int64# -> Int64#

foreign import prim remInt64# :: Int64# -> Int64# -> Int64#

foreign import prim negateInt64# :: Int64# -> Int64#

foreign import prim uncheckedIShiftL64# :: Int64# -> Int# -> Int64#

foreign import prim uncheckedIShiftRA64# :: Int64# -> Int# -> Int64#

foreign import prim uncheckedIShiftRL64# :: Int64# -> Int# -> Int64#

foreign import prim quotWord64# :: Word64# -> Word64# -> Word64#

foreign import prim remWord64# :: Word64# -> Word64# -> Word64#

foreign import prim eqInt64# :: Int64# -> Int64# -> Int#

foreign import prim neInt64# :: Int64# -> Int64# -> Int#

foreign import prim ltInt64# :: Int64# -> Int64# -> Int#

foreign import prim leInt64# :: Int64# -> Int64# -> Int#

foreign import prim gtInt64# :: Int64# -> Int64# -> Int#

foreign import prim geInt64# :: Int64# -> Int64# -> Int#

foreign import prim bitReverse64# :: Word64# -> Word64#

foreign import prim indexWord8ArrayAsInt64# :: ByteArray# -> Int# -> Int64#

foreign import prim readWord8ArrayAsInt64# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int64# #)

foreign import prim writeWord8ArrayAsInt64# :: MutableByteArray# d -> Int# -> Int64# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsInt64# :: Addr# -> Int# -> Int64#

foreign import prim readWord8OffAddrAsInt64# :: Addr# -> Int# -> State# d -> (# State# d, Int64# #)

foreign import prim writeWord8OffAddrAsInt64# :: Addr# -> Int# -> Int64# -> State# d -> State# d

foreign import prim notWord8# :: Word8# -> Word8#

foreign import prim notWord16# :: Word16# -> Word16#

foreign import prim notWord32# :: Word32# -> Word32#

foreign import prim uncheckedShiftLWord8# :: Word8# -> Int# -> Word8#

foreign import prim uncheckedShiftRLWord8# :: Word8# -> Int# -> Word8#

foreign import prim eqWord64# :: Word64# -> Word64# -> Int#

foreign import prim neWord64# :: Word64# -> Word64# -> Int#

foreign import prim ltWord64# :: Word64# -> Word64# -> Int#

foreign import prim leWord64# :: Word64# -> Word64# -> Int#

foreign import prim gtWord64# :: Word64# -> Word64# -> Int#

foreign import prim geWord64# :: Word64# -> Word64# -> Int#

foreign import prim (>#) :: Int# -> Int# -> Int#

foreign import prim (>=#) :: Int# -> Int# -> Int#

foreign import prim (<=#) :: Int# -> Int# -> Int#

foreign import prim (/=#) :: Int# -> Int# -> Int#

-- | Keep a value alive until this point. The runtime does not move or free
-- byte arrays that are still referenced, so the primitive has no effect.
-- The value can have any runtime representation, as in GHC.
foreign import prim touch# :: forall (r :: RuntimeRep) (a :: TYPE r) d. a -> State# d -> State# d

foreign import prim setByteArray# :: MutableByteArray# d -> Int# -> Int# -> Int# -> State# d -> State# d

foreign import prim indexAddrArray# :: ByteArray# -> Int# -> Addr#

foreign import prim indexDoubleArray# :: ByteArray# -> Int# -> Double#

foreign import prim indexFloatArray# :: ByteArray# -> Int# -> Float#

foreign import prim indexInt8Array# :: ByteArray# -> Int# -> Int8#

foreign import prim indexInt16Array# :: ByteArray# -> Int# -> Int16#

foreign import prim indexInt32Array# :: ByteArray# -> Int# -> Int32#

foreign import prim indexInt64Array# :: ByteArray# -> Int# -> Int64#

foreign import prim indexIntArray# :: ByteArray# -> Int# -> Int#

foreign import prim indexStablePtrArray# :: ByteArray# -> Int# -> StablePtr# a

foreign import prim indexCharArray# :: ByteArray# -> Int# -> Char#

foreign import prim indexWideCharArray# :: ByteArray# -> Int# -> Char#

foreign import prim indexWord8Array# :: ByteArray# -> Int# -> Word8#

foreign import prim indexWord16Array# :: ByteArray# -> Int# -> Word16#

foreign import prim indexWord32Array# :: ByteArray# -> Int# -> Word32#

foreign import prim indexWord64Array# :: ByteArray# -> Int# -> Word64#

foreign import prim indexWord8ArrayAsWord16# :: ByteArray# -> Int# -> Word16#

foreign import prim indexWord8ArrayAsWord32# :: ByteArray# -> Int# -> Word32#

foreign import prim indexWord8ArrayAsWord64# :: ByteArray# -> Int# -> Word64#

foreign import prim readWord8ArrayAsWord16# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word16# #)

foreign import prim readWord8ArrayAsWord32# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word32# #)

foreign import prim readWord8ArrayAsWord64# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word64# #)

foreign import prim writeWord8ArrayAsWord16# :: MutableByteArray# d -> Int# -> Word16# -> State# d -> State# d

foreign import prim writeWord8ArrayAsWord32# :: MutableByteArray# d -> Int# -> Word32# -> State# d -> State# d

foreign import prim writeWord8ArrayAsWord64# :: MutableByteArray# d -> Int# -> Word64# -> State# d -> State# d

foreign import prim readAddrArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Addr# #)

foreign import prim readDoubleArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Double# #)

foreign import prim readFloatArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Float# #)

foreign import prim readInt8Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int8# #)

foreign import prim readInt16Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int16# #)

foreign import prim readInt32Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int32# #)

foreign import prim readInt64Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int64# #)

foreign import prim readIntArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim readStablePtrArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, StablePtr# a #)

foreign import prim readWideCharArray# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim readWord8Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word8# #)

foreign import prim readWord16Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word16# #)

foreign import prim readWord32Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word32# #)

foreign import prim readWord64Array# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word64# #)

foreign import prim writeAddrArray# :: MutableByteArray# d -> Int# -> Addr# -> State# d -> State# d

foreign import prim writeDoubleArray# :: MutableByteArray# d -> Int# -> Double# -> State# d -> State# d

foreign import prim writeFloatArray# :: MutableByteArray# d -> Int# -> Float# -> State# d -> State# d

foreign import prim writeInt8Array# :: MutableByteArray# d -> Int# -> Int8# -> State# d -> State# d

foreign import prim writeInt16Array# :: MutableByteArray# d -> Int# -> Int16# -> State# d -> State# d

foreign import prim writeInt32Array# :: MutableByteArray# d -> Int# -> Int32# -> State# d -> State# d

foreign import prim writeInt64Array# :: MutableByteArray# d -> Int# -> Int64# -> State# d -> State# d

foreign import prim writeIntArray# :: MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim writeStablePtrArray# :: MutableByteArray# d -> Int# -> StablePtr# a -> State# d -> State# d

foreign import prim writeWideCharArray# :: MutableByteArray# d -> Int# -> Char# -> State# d -> State# d

foreign import prim writeWord8Array# :: MutableByteArray# d -> Int# -> Word8# -> State# d -> State# d

foreign import prim writeWord16Array# :: MutableByteArray# d -> Int# -> Word16# -> State# d -> State# d

foreign import prim writeWord32Array# :: MutableByteArray# d -> Int# -> Word32# -> State# d -> State# d

foreign import prim writeWord64Array# :: MutableByteArray# d -> Int# -> Word64# -> State# d -> State# d

foreign import prim uncheckedIShiftL# :: Int# -> Int# -> Int#

foreign import prim uncheckedIShiftRA# :: Int# -> Int# -> Int#

foreign import prim uncheckedIShiftRL# :: Int# -> Int# -> Int#

foreign import prim
  fork# ::
    (State# RealWorld -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, ThreadId# #)

-- | CPU affinity is not supported. The child thread starts as with 'fork#'
-- and the capability number has no effect.
forkOn# ::
  Int# ->
  (State# RealWorld -> (# State# RealWorld, a #)) ->
  State# RealWorld ->
  (# State# RealWorld, ThreadId# #)
forkOn# _ = fork#

foreign import prim yield# :: State# RealWorld -> State# RealWorld

-- | The identifier of the green thread that runs the call.
foreign import prim
  myThreadId# ::
    State# RealWorld ->
    (# State# RealWorld, ThreadId# #)

foreign import prim
  catch# ::
    (State# RealWorld -> (# State# RealWorld, a #)) ->
    (b -> State# RealWorld -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, a #)

-- | Raise an asynchronous exception in a thread. The call returns when the
-- target takes the exception, or at once when the target has ended. See
-- "Asynchronous exceptions" in docs/exceptions.md.
foreign import prim killThread# :: ThreadId# -> a -> State# RealWorld -> State# RealWorld

-- | Run the action masked interruptibly. The previous state holds again
-- when the action returns or raises.
foreign import prim
  maskAsyncExceptions# ::
    (State# RealWorld -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, a #)

-- | Run the action masked uninterruptibly.
foreign import prim
  maskUninterruptible# ::
    (State# RealWorld -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, a #)

-- | Run the action unmasked. A queued exception is raised at once.
foreign import prim
  unmaskAsyncExceptions# ::
    (State# RealWorld -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, a #)

-- | The masking state: 0 unmasked, 1 masked uninterruptibly, and 2 masked
-- interruptibly.
foreign import prim getMaskingState# :: State# RealWorld -> (# State# RealWorld, Int# #)

-- | A fresh prompt tag. Tags compare by identity.
foreign import prim newPromptTag# :: State# RealWorld -> (# State# RealWorld, PromptTag# a #)

-- | Run the action under a prompt frame carrying the tag. When the action
-- returns normally the frame forwards the result, so a prompt that no
-- 'control0#' aborts to is a no-op.
foreign import prim
  prompt# ::
    PromptTag# a ->
    (State# RealWorld -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, a #)

-- | Capture the continuation up to the nearest prompt frame with the tag,
-- pop it together with the prompt frame, and run the function with the
-- captured part in the context of the prompt. The function receives the
-- state token the caller held, so it has exactly one application stage and
-- the runtime applies it to the captured part alone.
foreign import prim
  aihcControl0# ::
    PromptTag# a ->
    (AihcContinuation# -> (# State# RealWorld, a #)) ->
    State# RealWorld ->
    (# State# RealWorld, b #)

-- | Push a copy of the captured frames onto the current continuation and run
-- the action under them. The action must be in weak head normal form: the
-- runtime applies it without evaluating it first.
foreign import prim
  aihcResume# ::
    AihcContinuation# ->
    (State# RealWorld -> (# State# RealWorld, b #)) ->
    State# RealWorld ->
    (# State# RealWorld, a #)

-- | GHC's @control0#@. The captured continuation excludes the prompt frame,
-- and applying it does not install one, so it obeys
--
-- > prompt# tag (control0# tag f >>= k)  ==  f (\m -> m >>= k)
--
-- and a continuation may be applied any number of times. Capture fails
-- when no prompt with the tag is in the current state thread, or when a
-- thunk under evaluation lies between the call and the prompt.
--
-- GHC types the result @b@ representation-polymorphically. This definition
-- is ordinary Haskell rather than a primitive, and GRIN needs a fixed
-- representation for the result of a definition, so @b@ is lifted here.
control0# ::
  PromptTag# a ->
  (((State# RealWorld -> (# State# RealWorld, b #)) -> State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)) ->
  State# RealWorld ->
  (# State# RealWorld, b #)
control0# tag f s =
  aihcControl0# tag (\k -> f (resume k) s) s
  where
    -- The runtime applies the action without evaluating it, so it is
    -- evaluated here; seq# hands back the evaluated value itself.
    resume k m s' =
      case seq# m s' of
        (# s'', evaluated #) -> aihcResume# k evaluated s''

foreign import prim newTVar# :: a -> State# d -> (# State# d, TVar# d a #)

foreign import prim readTVar# :: TVar# d a -> State# d -> (# State# d, a #)

foreign import prim readTVarIO# :: TVar# d a -> State# d -> (# State# d, a #)

foreign import prim writeTVar# :: TVar# d a -> a -> State# d -> State# d

foreign import prim sameTVar# :: TVar# d a -> TVar# d a -> Int#

-- | Begin a transaction or a nested savepoint of the current thread. A
-- commit gives one when it applied the writes and zero when a read no
-- longer holds. An abort gives one when every read still holds.
foreign import prim stmBegin# :: State# RealWorld -> State# RealWorld

foreign import prim stmCommit# :: State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim stmAbort# :: State# RealWorld -> (# State# RealWorld, Int# #)

foreign import prim stmActive# :: State# RealWorld -> (# State# RealWorld, Int# #)

-- | A weak pointer. The collector does not keep its key alive. While the key
-- is alive, the weak pointer keeps its value and its finalizers alive. When
-- the collector finds that the key is dead, it makes the weak pointer dead,
-- and the runtime starts a thread that runs the finalizers. See
-- docs/aihc-manual/src/developers/weak-pointers.md.
type Weak# :: forall (l :: Levity). TYPE ('BoxedRep l) -> UnliftedType
data Weak# a

type role Weak# representational

-- | The run-time object of a 'Weak#'. The value has the type 'Any', thus a
-- lifted value and an unlifted value use the same object. The functions
-- below change the type between 'Weak#' and this object with
-- 'unsafeCoerce#'.
type WeakCell# :: UnliftedType
type WeakCell# = Weak# Any

type WeakUnit :: Type
data WeakUnit = WeakUnit

-- | The Haskell finalizer of a weak pointer. The runtime keeps it in the
-- weak object and does not read it.
type WeakFinalizer :: Type
data WeakFinalizer
  = WeakFinalizer (State# RealWorld -> (# State# RealWorld, Any #))
  | NoWeakFinalizer

-- | Make a weak object from the key, the value, the Haskell finalizer, the
-- foreign finalizers, and a flag. The flag is @1#@ when a finalizer exists.
foreign import prim aihcWeakNew# :: Any -> Any -> WeakFinalizer -> (State# RealWorld -> State# RealWorld) -> Int# -> State# RealWorld -> (# State# RealWorld, WeakCell# #)

-- | The state of a weak object: @0#@ when it is live, @1#@ when the
-- collector found its key dead and its finalizers did not run yet, and
-- @2#@ when it is finalized.
foreign import prim aihcWeakState# :: WeakCell# -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | A field of a weak object that is not finalized: @0#@ is the value, @1#@
-- is the Haskell finalizer, and @2#@ is the foreign finalizers. Read the
-- value before the state, and use it only when the state is @0#@. A kill
-- clears the value after it changes the state.
foreign import prim aihcWeakRead# :: WeakCell# -> Int# -> State# RealWorld -> (# State# RealWorld, Any #)

-- | Make a weak object finalized. The argument is the foreign finalizers
-- that the caller read, as 'aihcWeakRead#' gave them. A coercion to a
-- function type can make a new closure, thus the argument has type 'Any'. The result is the state before the call, or @3#@
-- when another thread changed the foreign finalizers. Then the kill does
-- nothing, and the caller reads the finalizers again.
foreign import prim aihcWeakKill# :: WeakCell# -> Any -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | Replace the foreign finalizers of a live weak object. The first
-- argument is the foreign finalizers that the caller read, as
-- 'aihcWeakRead#' gave them, and the second argument is the replacement. The result is @1#@ on success and @0#@ when the weak
-- object is not live. It is @3#@ when another thread changed the foreign
-- finalizers. Then the caller reads them again.
foreign import prim aihcWeakSetForeignFinalizers# :: WeakCell# -> Any -> (State# RealWorld -> State# RealWorld) -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | Give the finalizer action to the runtime. The runtime keeps only the
-- action of the first call.
foreign import prim aihcWeakSetDispatch# :: (State# RealWorld -> (# State# RealWorld, WeakUnit #)) -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | The number of dead weak objects that wait for their finalizers. When the
-- number is zero, the finalizer thread that calls this function stops.
foreign import prim aihcWeakPending# :: State# RealWorld -> (# State# RealWorld, Int# #)

-- | Take one dead weak object from the runtime. Call it only after
-- 'aihcWeakPending#' gave a number that is not zero.
foreign import prim aihcWeakTake# :: State# RealWorld -> (# State# RealWorld, WeakCell# #)

mkWeak# :: forall {l :: Levity} {m :: Levity} (k :: TYPE ('BoxedRep l)) (a :: TYPE ('BoxedRep m)) b. k -> a -> (State# RealWorld -> (# State# RealWorld, b #)) -> State# RealWorld -> (# State# RealWorld, Weak# a #)
mkWeak# = unsafeCoerce# mkWeakCell

mkWeakCell :: Any -> Any -> (State# RealWorld -> (# State# RealWorld, Any #)) -> State# RealWorld -> (# State# RealWorld, WeakCell# #)
mkWeakCell key value finalizer state = case registerFinalizerBatch state of
  registered -> aihcWeakNew# key value (WeakFinalizer finalizer) noForeignFinalizers 1# registered

mkWeakNoFinalizer# :: forall {l :: Levity} {m :: Levity} (k :: TYPE ('BoxedRep l)) (a :: TYPE ('BoxedRep m)). k -> a -> State# RealWorld -> (# State# RealWorld, Weak# a #)
mkWeakNoFinalizer# = unsafeCoerce# mkWeakNoFinalizerCell

mkWeakNoFinalizerCell :: Any -> Any -> State# RealWorld -> (# State# RealWorld, WeakCell# #)
mkWeakNoFinalizerCell key value = aihcWeakNew# key value NoWeakFinalizer noForeignFinalizers 0#

noForeignFinalizers :: State# RealWorld -> State# RealWorld
noForeignFinalizers state = state

-- | Give 'runFinalizerBatch' to the runtime. The runtime applies the action
-- and does not evaluate it, thus the action is evaluated first.
registerFinalizerBatch :: State# RealWorld -> State# RealWorld
registerFinalizerBatch state = case seq# runFinalizerBatch state of
  (# evaluatedState, evaluated #) -> case aihcWeakSetDispatch# evaluated evaluatedState of
    (# next, _ #) -> next

-- | The action of each finalizer thread that the runtime starts. It takes
-- the dead weak objects one at a time and runs their finalizers. An
-- exception in one finalizer does not stop the other finalizers. When a
-- foreign finalizer raises an exception, the Haskell finalizer of its weak
-- object does not run.
runFinalizerBatch :: State# RealWorld -> (# State# RealWorld, WeakUnit #)
runFinalizerBatch state = case aihcWeakPending# state of
  (# next, count #) -> case count of
    0# -> (# next, WeakUnit #)
    _ -> case aihcWeakTake# next of
      (# taken, weak #) -> case catch# (runWeakFinalizers weak) ignoreFinalizerException taken of
        (# done, _ #) -> runFinalizerBatch done

runWeakFinalizers :: WeakCell# -> State# RealWorld -> (# State# RealWorld, Any #)
runWeakFinalizers weak state = case finalizeWeakCell weak state of
  (# finalized, flag, action #) -> case flag of
    0# -> (# finalized, unsafeCoerce# WeakUnit #)
    _ -> action finalized

ignoreFinalizerException :: Any -> State# RealWorld -> (# State# RealWorld, Any #)
ignoreFinalizerException _ state = (# state, unsafeCoerce# WeakUnit #)

deRefWeak# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Weak# a -> State# RealWorld -> (# State# RealWorld, Int#, a #)
deRefWeak# = unsafeCoerce# deRefWeakCell

deRefWeakCell :: WeakCell# -> State# RealWorld -> (# State# RealWorld, Int#, Any #)
deRefWeakCell weak state = case aihcWeakRead# weak 0# state of
  (# read, value #) -> case aihcWeakState# weak read of
    (# next, current #) -> case current of
      0# -> (# next, 1#, value #)
      _ -> (# next, 0#, unsafeCoerce# WeakUnit #)

-- | Make the weak pointer dead and run its foreign finalizers. The flag is
-- @1#@ when the result is the Haskell finalizer. The caller must run it.
finalizeWeak# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)) b. Weak# a -> State# RealWorld -> (# State# RealWorld, Int#, State# RealWorld -> (# State# RealWorld, b #) #)
finalizeWeak# = unsafeCoerce# finalizeWeakCell

-- The fields are read before the kill, because the kill clears them. When
-- two threads finalize one weak object at the same time, only the thread
-- whose kill finds the object not finalized runs the finalizers. When
-- another thread adds a foreign finalizer before the kill, the kill does
-- nothing, and the fields are read again.
finalizeWeakCell :: WeakCell# -> State# RealWorld -> (# State# RealWorld, Int#, State# RealWorld -> (# State# RealWorld, Any #) #)
finalizeWeakCell weak state = case aihcWeakState# weak state of
  (# next, current #) -> case current of
    2# -> (# next, 0#, noHaskellFinalizer #)
    _ -> case aihcWeakRead# weak 1# next of
      (# readFinalizer, finalizer #) -> case aihcWeakRead# weak 2# readFinalizer of
        (# readForeign, foreignFinalizers #) -> case aihcWeakKill# weak foreignFinalizers readForeign of
          (# killed, previous #) -> case previous of
            2# -> (# killed, 0#, noHaskellFinalizer #)
            3# -> finalizeWeakCell weak killed
            _ -> case (unsafeCoerce# foreignFinalizers :: State# RealWorld -> State# RealWorld) killed of
              finalized -> case (unsafeCoerce# finalizer :: WeakFinalizer) of
                WeakFinalizer action -> (# finalized, 1#, action #)
                NoWeakFinalizer -> (# finalized, 0#, noHaskellFinalizer #)

noHaskellFinalizer :: State# RealWorld -> (# State# RealWorld, Any #)
noHaskellFinalizer state = (# state, unsafeCoerce# WeakUnit #)

-- | Add an action that 'finalizeWeak#' runs before it returns.
-- @GHC.Exts.addCFinalizerToWeak#@ uses it to add a foreign finalizer.
-- The last action that you add runs first, as in GHC.
-- The flag is @1#@ on success and @0#@ when the weak pointer is dead.
aihcAddWeakFinalizer# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). Weak# a -> (State# RealWorld -> State# RealWorld) -> State# RealWorld -> (# State# RealWorld, Int# #)
aihcAddWeakFinalizer# = unsafeCoerce# addWeakCellFinalizer

addWeakCellFinalizer :: WeakCell# -> (State# RealWorld -> State# RealWorld) -> State# RealWorld -> (# State# RealWorld, Int# #)
addWeakCellFinalizer weak action state = case registerFinalizerBatch state of
  registered -> addWeakCellFinalizerLoop weak action registered

addWeakCellFinalizerLoop :: WeakCell# -> (State# RealWorld -> State# RealWorld) -> State# RealWorld -> (# State# RealWorld, Int# #)
addWeakCellFinalizerLoop weak action state = case aihcWeakState# weak state of
  (# next, current #) -> case current of
    0# -> case aihcWeakRead# weak 2# next of
      (# read, foreignFinalizers #) ->
        let previous = unsafeCoerce# foreignFinalizers :: State# RealWorld -> State# RealWorld
            runAll current' = previous (action current')
         in case aihcWeakSetForeignFinalizers# weak foreignFinalizers runAll read of
              (# changed, result #) -> case result of
                3# -> addWeakCellFinalizerLoop weak action changed
                _ -> (# changed, result #)
    _ -> (# next, 0# #)

foreign import prim newDelayTVar# :: Int# -> a -> a -> State# RealWorld -> (# State# RealWorld, TVar# RealWorld a #)

foreign import prim indexWord8ArrayAsChar# :: ByteArray# -> Int# -> Char#

foreign import prim readWord8ArrayAsChar# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim writeWord8ArrayAsChar# :: MutableByteArray# d -> Int# -> Char# -> State# d -> State# d

foreign import prim indexWord8ArrayAsWideChar# :: ByteArray# -> Int# -> Char#

foreign import prim readWord8ArrayAsWideChar# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim writeWord8ArrayAsWideChar# :: MutableByteArray# d -> Int# -> Char# -> State# d -> State# d

foreign import prim indexWord8ArrayAsInt# :: ByteArray# -> Int# -> Int#

foreign import prim readWord8ArrayAsInt# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim writeWord8ArrayAsInt# :: MutableByteArray# d -> Int# -> Int# -> State# d -> State# d

foreign import prim indexWord8ArrayAsWord# :: ByteArray# -> Int# -> Word#

foreign import prim readWord8ArrayAsWord# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Word# #)

foreign import prim writeWord8ArrayAsWord# :: MutableByteArray# d -> Int# -> Word# -> State# d -> State# d

foreign import prim indexWord8ArrayAsInt16# :: ByteArray# -> Int# -> Int16#

foreign import prim readWord8ArrayAsInt16# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int16# #)

foreign import prim writeWord8ArrayAsInt16# :: MutableByteArray# d -> Int# -> Int16# -> State# d -> State# d

foreign import prim indexWord8ArrayAsInt32# :: ByteArray# -> Int# -> Int32#

foreign import prim readWord8ArrayAsInt32# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Int32# #)

foreign import prim writeWord8ArrayAsInt32# :: MutableByteArray# d -> Int# -> Int32# -> State# d -> State# d

foreign import prim indexWord8ArrayAsFloat# :: ByteArray# -> Int# -> Float#

foreign import prim readWord8ArrayAsFloat# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Float# #)

foreign import prim writeWord8ArrayAsFloat# :: MutableByteArray# d -> Int# -> Float# -> State# d -> State# d

foreign import prim indexWord8ArrayAsDouble# :: ByteArray# -> Int# -> Double#

foreign import prim readWord8ArrayAsDouble# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Double# #)

foreign import prim writeWord8ArrayAsDouble# :: MutableByteArray# d -> Int# -> Double# -> State# d -> State# d

foreign import prim indexWord8ArrayAsAddr# :: ByteArray# -> Int# -> Addr#

foreign import prim readWord8ArrayAsAddr# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, Addr# #)

foreign import prim writeWord8ArrayAsAddr# :: MutableByteArray# d -> Int# -> Addr# -> State# d -> State# d

foreign import prim indexWord8ArrayAsStablePtr# :: ByteArray# -> Int# -> StablePtr# a

foreign import prim readWord8ArrayAsStablePtr# :: MutableByteArray# d -> Int# -> State# d -> (# State# d, StablePtr# a #)

foreign import prim writeWord8ArrayAsStablePtr# :: MutableByteArray# d -> Int# -> StablePtr# a -> State# d -> State# d

foreign import prim indexWord8OffAddrAsChar# :: Addr# -> Int# -> Char#

foreign import prim readWord8OffAddrAsChar# :: Addr# -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim writeWord8OffAddrAsChar# :: Addr# -> Int# -> Char# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsWideChar# :: Addr# -> Int# -> Char#

foreign import prim readWord8OffAddrAsWideChar# :: Addr# -> Int# -> State# d -> (# State# d, Char# #)

foreign import prim writeWord8OffAddrAsWideChar# :: Addr# -> Int# -> Char# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsInt# :: Addr# -> Int# -> Int#

foreign import prim readWord8OffAddrAsInt# :: Addr# -> Int# -> State# d -> (# State# d, Int# #)

foreign import prim writeWord8OffAddrAsInt# :: Addr# -> Int# -> Int# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsWord# :: Addr# -> Int# -> Word#

foreign import prim readWord8OffAddrAsWord# :: Addr# -> Int# -> State# d -> (# State# d, Word# #)

foreign import prim writeWord8OffAddrAsWord# :: Addr# -> Int# -> Word# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsInt16# :: Addr# -> Int# -> Int16#

foreign import prim readWord8OffAddrAsInt16# :: Addr# -> Int# -> State# d -> (# State# d, Int16# #)

foreign import prim writeWord8OffAddrAsInt16# :: Addr# -> Int# -> Int16# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsInt32# :: Addr# -> Int# -> Int32#

foreign import prim readWord8OffAddrAsInt32# :: Addr# -> Int# -> State# d -> (# State# d, Int32# #)

foreign import prim writeWord8OffAddrAsInt32# :: Addr# -> Int# -> Int32# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsAddr# :: Addr# -> Int# -> Addr#

foreign import prim readWord8OffAddrAsAddr# :: Addr# -> Int# -> State# d -> (# State# d, Addr# #)

foreign import prim writeWord8OffAddrAsAddr# :: Addr# -> Int# -> Addr# -> State# d -> State# d

foreign import prim indexWord8OffAddrAsStablePtr# :: Addr# -> Int# -> StablePtr# a

foreign import prim readWord8OffAddrAsStablePtr# :: Addr# -> Int# -> State# d -> (# State# d, StablePtr# a #)

foreign import prim writeWord8OffAddrAsStablePtr# :: Addr# -> Int# -> StablePtr# a -> State# d -> State# d
