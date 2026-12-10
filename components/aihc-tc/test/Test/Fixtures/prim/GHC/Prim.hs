{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Prim
  ( (+#),
    (-#),
    (*#),
    (<#),
    (==#),
    Addr#,
    ByteArray#,
    Char#,
    Double#,
    Float#,
    Int#,
    Int8#,
    Int32#,
    Int64#,
    eqChar#,
    ltChar#,
    MutableByteArray#,
    MutVar#,
    Proxy#,
    proxy#,
    seq,
    dataToTagLarge#,
    State#,
    RealWorld,
    TYPE,
    unsafeCoerce#,
    Word#,
    Word8#,
    Word32#,
    plusAddr#,
    eqAddr#,
    ltAddr#,
    ltFloat#,
    eqFloat#,
    (<##),
    (==##),
    eqWord#,
    ltWord#
  )
where

import GHC.Types (Levity (..), RuntimeRep (..), TYPE, Type, UnliftedType)

type Int# :: TYPE 'IntRep
data Int#

type Int8# :: TYPE 'Int8Rep
data Int8#

type Int32# :: TYPE 'Int32Rep
data Int32#

type Int64# :: TYPE 'Int64Rep
data Int64#

type Word# :: TYPE 'WordRep
data Word#

type Word8# :: TYPE 'Word8Rep
data Word8#

type Word32# :: TYPE 'Word32Rep
data Word32#

type Char# :: TYPE 'WordRep
data Char#

type Float# :: TYPE 'FloatRep
data Float#

type Double# :: TYPE 'DoubleRep
data Double#

type State# :: Type -> TYPE ('TupleRep '[])
data State# s

type Addr# :: TYPE 'AddrRep
data Addr#

type ByteArray# :: UnliftedType
data ByteArray#

type MutableByteArray# :: Type -> UnliftedType
data MutableByteArray# d

type MutVar# :: forall (l :: Levity). Type -> TYPE ('BoxedRep l) -> UnliftedType
data MutVar# d a

type RealWorld :: Type
data RealWorld

type Proxy# :: forall k. k -> TYPE ('TupleRep '[])
data Proxy# (a :: k)

foreign import prim proxy# :: forall {k} (a :: k). Proxy# a

foreign import prim unsafeCoerce# :: forall (q :: RuntimeRep) (r :: RuntimeRep) (a :: TYPE q) (b :: TYPE r). a -> b

foreign import prim seq :: forall (r :: RuntimeRep) a (b :: TYPE r). a -> b -> b

-- | Give the zero-based index of the constructor of a value in its data
-- type.
foreign import prim dataToTagLarge# :: forall {l :: Levity} (a :: TYPE ('BoxedRep l)). a -> Int#

infixr 0 `seq`

infixl 6 +#, -#

infixl 7 *#

infix 4 <#, ==#

foreign import prim (+#) :: Int# -> Int# -> Int#

foreign import prim (-#) :: Int# -> Int# -> Int#

foreign import prim (*#) :: Int# -> Int# -> Int#

foreign import prim (<#) :: Int# -> Int# -> Int#

foreign import prim (==#) :: Int# -> Int# -> Int#

foreign import prim eqChar# :: Char# -> Char# -> Int#

foreign import prim ltChar# :: Char# -> Char# -> Int#

foreign import prim eqWord# :: Word# -> Word# -> Int#

foreign import prim ltWord# :: Word# -> Word# -> Int#

foreign import prim ltFloat# :: Float# -> Float# -> Int#

foreign import prim eqFloat# :: Float# -> Float# -> Int#

foreign import prim (<##) :: Double# -> Double# -> Int#

foreign import prim (==##) :: Double# -> Double# -> Int#

foreign import prim plusAddr# :: Addr# -> Int# -> Addr#

foreign import prim eqAddr# :: Addr# -> Addr# -> Int#

foreign import prim ltAddr# :: Addr# -> Addr# -> Int#
