{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Types
  ( List (..),
    Int (..),
    Word (..),
    IO (..),
    Char (..),
    Float (..),
    Double (..),
    Bool (..),
    Ordering (..),
    Constraint,
    Symbol,
    Any,
    Coercible,
    type (~),
    type (~~),
    TYPE,
    Type,
    UnliftedType,
    LiftedRep,
    UnliftedRep,
    Levity (..),
    Multiplicity (..),
    RuntimeRep (..),
    VecCount (..),
    VecElem (..),
    Module (..),
    TrName (..),
    Sum2# (..),
    Sum3# (..),
    Tuple0# (..),
    Unit#,
    Solo#,
    Tuple1# (..),
    Tuple2# (..),
    Tuple3# (..)
  )
where

import GHC.Prim (Addr#, Char#, Double#, Float#, Int#, RealWorld, State#, Word#)

data List a = [] | a : [a]

infixr 5 :

data Int = I# Int#

data Word = W# Word#

newtype IO a = IO (State# RealWorld -> (# State# RealWorld, a #))

data Char = C# Char#

data Float = F# Float#

data Double = D# Double#

data Bool = False | True

data Ordering = LT | EQ | GT

type Constraint :: Type
data Constraint

-- | The kind of a type-level string literal, such as @"abc"@. It has no
-- values: it exists only as a kind, as it does in GHC.
type Symbol :: Type
data Symbol

-- | A type of each kind that has no values. The type checker uses it for
-- a type variable that nothing determines, as GHC does. The family has no
-- equations, so an application of it never reduces.
type Any :: forall k. k
type family Any where

-- | The compiler proves that both types have the same representation.
-- The class is kind-polymorphic, as in GHC: @Coercible f g@ can relate two
-- types of kind @Type -> Type@.
type Coercible :: forall k. k -> k -> Constraint
class Coercible (a :: k) (b :: k)

-- | The compiler supplies nominal equality evidence for this class.
type (~) :: forall k. k -> k -> Constraint

class (a :: k) ~ (b :: k)

type (~~) :: forall k1 k2. k1 -> k2 -> Constraint

class (a :: k1) ~~ (b :: k2)

infix 4 ~

data TYPE (rep :: RuntimeRep)

type Type :: Type
type Type = TYPE LiftedRep

type UnliftedType = TYPE UnliftedRep

type LiftedRep :: RuntimeRep
type LiftedRep = 'BoxedRep 'Lifted

type UnliftedRep :: RuntimeRep
type UnliftedRep = 'BoxedRep 'Unlifted

data RuntimeRep
  = VecRep VecCount VecElem
  | TupleRep [RuntimeRep]
  | SumRep [RuntimeRep]
  | BoxedRep Levity
  | IntRep
  | Int8Rep
  | Int16Rep
  | Int32Rep
  | Int64Rep
  | WordRep
  | Word8Rep
  | Word16Rep
  | Word32Rep
  | Word64Rep
  | AddrRep
  | FloatRep
  | DoubleRep

data Levity = Lifted | Unlifted

-- | The multiplicity of a function arrow. aihc does not check linear types, but
-- a type can name a multiplicity.
data Multiplicity = One | Many

data VecCount = Vec2 | Vec4 | Vec8 | Vec16 | Vec32 | Vec64

data VecElem
  = Int8ElemRep
  | Int16ElemRep
  | Int32ElemRep
  | Int64ElemRep
  | Word8ElemRep
  | Word16ElemRep
  | Word32ElemRep
  | Word64ElemRep
  | FloatElemRep
  | DoubleElemRep

-- | The package and the module that a type constructor was declared in.
data Module = Module TrName TrName

-- | A name in the type representation machinery. A static name comes from a
-- string literal in the compiled program; a dynamic one is built at run time.
data TrName
  = TrNameS Addr#
  | TrNameD [Char]

type Tuple0# :: TYPE ('TupleRep '[])
data Tuple0# = (# #)

type Tuple1# :: TYPE r1 -> TYPE ('TupleRep '[r1])
data Tuple1# (a1 :: TYPE r1) = (# a1 #)

-- | GHC gives the unboxed 0-tuple and 1-tuple types these names.
type Unit# = Tuple0#

type Solo# = Tuple1#

type Tuple2# :: TYPE r1 -> TYPE r2 -> TYPE ('TupleRep '[r1, r2])
data Tuple2# (a1 :: TYPE r1) (a2 :: TYPE r2) = (# a1, a2 #)

type Tuple3# :: TYPE r1 -> TYPE r2 -> TYPE r3 -> TYPE ('TupleRep '[r1, r2, r3])
data Tuple3# (a1 :: TYPE r1) (a2 :: TYPE r2) (a3 :: TYPE r3) = (# a1, a2, a3 #)

type Sum2# :: TYPE r1 -> TYPE r2 -> TYPE ('SumRep '[r1, r2])
data Sum2# (a1 :: TYPE r1) (a2 :: TYPE r2) = (# a1 |  #) | (#  | a2 #)

type Sum3# :: TYPE r1 -> TYPE r2 -> TYPE r3 -> TYPE ('SumRep '[r1, r2, r3])
data Sum3# (a1 :: TYPE r1) (a2 :: TYPE r2) (a3 :: TYPE r3) = (# a1 |  |  #) | (#  | a2 |  #) | (#  |  | a3 #)
