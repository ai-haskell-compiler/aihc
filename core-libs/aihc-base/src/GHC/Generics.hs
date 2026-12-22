{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Representations of datatypes as sums of products, and the classes that
-- convert a value to and from its representation.
--
-- The vocabulary mirrors GHC's @GHC.Generics@. As in GHC, the
-- representation types are poly-kinded in their last parameter.
module GHC.Generics
  ( -- * Generic representation types
    V1,
    U1 (..),
    Par1 (..),
    Rec1 (..),
    K1 (..),
    M1 (..),
    (:+:) (..),
    (:*:) (..),
    (:.:) (..),

    -- ** Unboxed representation types
    URec (..),
    UAddr,
    UChar,
    UDouble,
    UFloat,
    UInt,
    UWord,

    -- ** Synonyms for convenience
    Rec0,
    R,
    D1,
    C1,
    S1,
    D,
    C,
    S,

    -- * Meta-information
    Datatype (..),
    Constructor (..),
    Selector (..),
    Fixity (..),
    FixityI (..),
    Associativity (..),
    prec,
    SourceUnpackedness (..),
    SourceStrictness (..),
    DecidedStrictness (..),
    Meta (..),

    -- * Generic type classes
    Generic (..),
    Generic1 (..),

    -- * Generic wrapper
    Generically (..),
    Generically1 (..),
  )
where

import Control.Applicative (Alternative (..), Const (..), WrappedMonad (..), ZipList (..))
import Data.Complex (Complex (..))
import Data.Functor.Classes (Eq1 (..), Ord1 (..))
import Data.Functor.Compose (Compose (..))
import Data.Functor.Identity (Identity (..))
import Data.Functor.Product qualified as Functor
import Data.Functor.Sum qualified as Functor
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Monoid qualified as Monoid
import Data.Ord (Down (..))
import Data.Proxy (Proxy (..))
import Data.Semigroup (Arg (..))
import Data.Semigroup qualified as Semigroup
import Data.Tuple (Solo (..))
import Data.Version (Version (..))
import Data.Void (Void)
import GHC.Float (Double, Float)
import GHC.IO.Exception (ExitCode (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), String, flip, (<$>))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Show (Show (..))
import GHC.Internal.Word (Word (..))
import GHC.Prim (Addr#, Char#, Double#, Float#, Int#, Word#)
import GHC.Ptr (Ptr)
import GHC.TypeLits (KnownNat, KnownSymbol, Nat, Symbol, natVal, symbolVal)

-- * Representation types

-- | Void: used for datatypes without constructors.
data V1 (p :: k)

-- | Unit: used for constructors without arguments.
data U1 (p :: k) = U1

-- | Used for marking occurrences of the parameter.
newtype Par1 (p :: Type) = Par1 {unPar1 :: p}

-- | Recursive calls of kind @Type -> Type@ (or kind @k -> Type@).
newtype Rec1 (f :: k -> Type) (p :: k) = Rec1 {unRec1 :: f p}

-- | Constants, additional parameters and recursion of kind @Type@.
newtype K1 (i :: Type) (c :: Type) (p :: k) = K1 {unK1 :: c}

-- | Meta-information (constructor names, etc.).
newtype M1 (i :: Type) (c :: Meta) (f :: k -> Type) (p :: k) = M1 {unM1 :: f p}

infixr 5 :+:

-- | Sums: encode choice between constructors.
data (:+:) (f :: k -> Type) (g :: k -> Type) (p :: k) = L1 (f p) | R1 (g p)

infixr 6 :*:

-- | Products: encode multiple arguments to constructors.
data (:*:) (f :: k -> Type) (g :: k -> Type) (p :: k) = f p :*: g p

infixr 7 :.:

-- | Composition of functors.
newtype (:.:) (f :: k2 -> Type) (g :: k1 -> k2) (p :: k1) = Comp1 {unComp1 :: f (g p)}

-- | Constants of unlifted kinds.
data family URec (a :: Type) (p :: k)

data instance URec (Ptr ()) p = UAddr {uAddr# :: Addr#}

data instance URec Char p = UChar {uChar# :: Char#}

data instance URec Double p = UDouble {uDouble# :: Double#}

data instance URec Float p = UFloat {uFloat# :: Float#}

data instance URec Int p = UInt {uInt# :: Int#}

data instance URec Word p = UWord {uWord# :: Word#}

-- | Type synonym for @'URec' 'Addr#'@.
type UAddr = URec (Ptr ())

-- | Type synonym for @'URec' 'Char#'@.
type UChar = URec Char

-- | Type synonym for @'URec' 'Double#'@.
type UDouble = URec Double

-- | Type synonym for @'URec' 'Float#'@.
type UFloat = URec Float

-- | Type synonym for @'URec' 'Int#'@.
type UInt = URec Int

-- | Type synonym for @'URec' 'Word#'@.
type UWord = URec Word

-- | Tag for @K1@: recursion (of kind @Type@).
data R

-- | Tag for @M1@: datatype.
data D

-- | Tag for @M1@: constructor.
data C

-- | Tag for @M1@: record selector.
data S

-- | Type synonym for encoding recursion (of kind @Type@).
type Rec0 = K1 R

-- | Type synonym for encoding meta-information for datatypes.
type D1 = M1 D

-- | Type synonym for encoding meta-information for constructors.
type C1 = M1 C

-- | Type synonym for encoding meta-information for record selectors.
type S1 = M1 S

-- * Meta-information

-- | Datatype to represent the fixity of a constructor. An infix declaration
-- directly corresponds to an application of 'Infix'.
data Fixity
  = Prefix
  | Infix Associativity Int
  deriving (Eq, Show, Ord, Read)

-- | This variant of 'Fixity' appears at the type level.
data FixityI
  = PrefixI
  | InfixI Associativity Nat

-- | Datatype to represent the associativity of a constructor.
data Associativity
  = LeftAssociative
  | RightAssociative
  | NotAssociative
  deriving (Eq, Show, Ord, Read)

-- | Get the precedence of a fixity value.
prec :: Fixity -> Int
prec Prefix = 10
prec (Infix _ n) = n

-- | The unpackedness of a field as the user wrote it.
data SourceUnpackedness
  = NoSourceUnpackedness
  | SourceNoUnpack
  | SourceUnpack
  deriving (Eq, Show, Ord, Read)

-- | The strictness of a field as the user wrote it.
data SourceStrictness
  = NoSourceStrictness
  | SourceLazy
  | SourceStrict
  deriving (Eq, Show, Ord, Read)

-- | The strictness that the compiler inferred for a field.
data DecidedStrictness
  = DecidedLazy
  | DecidedStrict
  | DecidedUnpack
  deriving (Eq, Show, Ord, Read)

-- | Datatype to represent metadata associated with a datatype
-- (@MetaData@), constructor (@MetaCons@), or field selector (@MetaSel@).
--
-- * In @MetaData n m p nt@, @n@ is the datatype's name, @m@ is the module
--   in which the datatype is defined, @p@ is the package in which the
--   datatype is defined, and @nt@ is @'True@ if the datatype is a
--   @newtype@.
--
-- * In @MetaCons n f s@, @n@ is the constructor's name, @f@ is its fixity,
--   and @s@ is @'True@ if the constructor contains record selectors.
--
-- * In @MetaSel mn su ss ds@, if the field uses record syntax, then @mn@ is
--   'Just' the record name. Otherwise, @mn@ is 'Nothing'. @su@ and @ss@ are
--   the field's unpackedness and strictness annotations, and @ds@ is the
--   strictness that the compiler infers for the field.
data Meta
  = MetaData Symbol Symbol Symbol Bool
  | MetaCons Symbol FixityI Bool
  | MetaSel (Maybe Symbol) SourceUnpackedness SourceStrictness DecidedStrictness

-- | Class for datatypes that represent datatypes.
class Datatype (d :: Meta) where
  -- | The name of the datatype (unqualified).
  datatypeName :: t d (f :: k -> Type) (a :: k) -> String

  -- | The fully-qualified name of the module where the type is declared.
  moduleName :: t d (f :: k -> Type) (a :: k) -> String

  -- | The package name of the module where the type is declared.
  packageName :: t d (f :: k -> Type) (a :: k) -> String

  -- | Marks if the datatype is actually a newtype.
  isNewtype :: t d (f :: k -> Type) (a :: k) -> Bool
  isNewtype _ = False

instance (KnownSymbol n, KnownSymbol m, KnownSymbol p, KnownBool nt) => Datatype ('MetaData n m p nt) where
  datatypeName _ = symbolVal (Proxy :: Proxy n)
  moduleName _ = symbolVal (Proxy :: Proxy m)
  packageName _ = symbolVal (Proxy :: Proxy p)
  isNewtype _ = boolVal (Proxy :: Proxy nt)

-- | Class for datatypes that represent data constructors.
class Constructor (c :: Meta) where
  -- | The name of the constructor.
  conName :: t c (f :: k -> Type) (a :: k) -> String

  -- | The fixity of the constructor.
  conFixity :: t c (f :: k -> Type) (a :: k) -> Fixity
  conFixity _ = Prefix

  -- | Marks if this constructor is a record.
  conIsRecord :: t c (f :: k -> Type) (a :: k) -> Bool
  conIsRecord _ = False

instance (KnownSymbol n, KnownFixityI f, KnownBool r) => Constructor ('MetaCons n f r) where
  conName _ = symbolVal (Proxy :: Proxy n)
  conFixity _ = fixityVal (Proxy :: Proxy f)
  conIsRecord _ = boolVal (Proxy :: Proxy r)

-- | Class for datatypes that represent records.
class Selector (s :: Meta) where
  -- | The name of the selector. It is empty for a field without a name.
  selName :: t s (f :: k -> Type) (a :: k) -> String

  -- | The unpackedness annotation of a field, as the user wrote it.
  selSourceUnpackedness :: t s (f :: k -> Type) (a :: k) -> SourceUnpackedness

  -- | The strictness annotation of a field, as the user wrote it.
  selSourceStrictness :: t s (f :: k -> Type) (a :: k) -> SourceStrictness

  -- | The strictness that the compiler inferred for a field.
  selDecidedStrictness :: t s (f :: k -> Type) (a :: k) -> DecidedStrictness

instance
  (KnownMaybeSymbol mn, KnownSourceUnpackedness su, KnownSourceStrictness ss, KnownDecidedStrictness ds) =>
  Selector ('MetaSel mn su ss ds)
  where
  selName _ = maybeSymbolVal (Proxy :: Proxy mn)
  selSourceUnpackedness _ = sourceUnpackednessVal (Proxy :: Proxy su)
  selSourceStrictness _ = sourceStrictnessVal (Proxy :: Proxy ss)
  selDecidedStrictness _ = decidedStrictnessVal (Proxy :: Proxy ds)

-- * Values of the promoted metadata

--
-- GHC reads a promoted metadata argument back as a value through its
-- internal singleton classes. The classes below do the same for each kind
-- that the metadata uses, one class for each kind.

-- | A promoted 'Bool' whose value is known.
class KnownBool (b :: Bool) where
  boolVal :: Proxy b -> Bool

instance KnownBool 'False where
  boolVal _ = False

instance KnownBool 'True where
  boolVal _ = True

-- | A promoted @'Maybe' 'Symbol'@ whose value is known. 'Nothing' reads
-- back as the empty string, as 'selName' needs.
class KnownMaybeSymbol (m :: Maybe Symbol) where
  maybeSymbolVal :: Proxy m -> String

instance KnownMaybeSymbol 'Nothing where
  maybeSymbolVal _ = ""

instance (KnownSymbol s) => KnownMaybeSymbol ('Just s) where
  maybeSymbolVal _ = symbolVal (Proxy :: Proxy s)

-- | A promoted 'FixityI' whose value is known.
class KnownFixityI (f :: FixityI) where
  fixityVal :: Proxy f -> Fixity

instance KnownFixityI 'PrefixI where
  fixityVal _ = Prefix

instance (KnownAssociativity a, KnownNat n) => KnownFixityI ('InfixI a n) where
  fixityVal _ = Infix (associativityVal (Proxy :: Proxy a)) (fromInteger (natVal (Proxy :: Proxy n)))

-- | A promoted 'Associativity' whose value is known.
class KnownAssociativity (a :: Associativity) where
  associativityVal :: Proxy a -> Associativity

instance KnownAssociativity 'LeftAssociative where
  associativityVal _ = LeftAssociative

instance KnownAssociativity 'RightAssociative where
  associativityVal _ = RightAssociative

instance KnownAssociativity 'NotAssociative where
  associativityVal _ = NotAssociative

-- | A promoted 'SourceUnpackedness' whose value is known.
class KnownSourceUnpackedness (u :: SourceUnpackedness) where
  sourceUnpackednessVal :: Proxy u -> SourceUnpackedness

instance KnownSourceUnpackedness 'NoSourceUnpackedness where
  sourceUnpackednessVal _ = NoSourceUnpackedness

instance KnownSourceUnpackedness 'SourceNoUnpack where
  sourceUnpackednessVal _ = SourceNoUnpack

instance KnownSourceUnpackedness 'SourceUnpack where
  sourceUnpackednessVal _ = SourceUnpack

-- | A promoted 'SourceStrictness' whose value is known.
class KnownSourceStrictness (s :: SourceStrictness) where
  sourceStrictnessVal :: Proxy s -> SourceStrictness

instance KnownSourceStrictness 'NoSourceStrictness where
  sourceStrictnessVal _ = NoSourceStrictness

instance KnownSourceStrictness 'SourceLazy where
  sourceStrictnessVal _ = SourceLazy

instance KnownSourceStrictness 'SourceStrict where
  sourceStrictnessVal _ = SourceStrict

-- | A promoted 'DecidedStrictness' whose value is known.
class KnownDecidedStrictness (d :: DecidedStrictness) where
  decidedStrictnessVal :: Proxy d -> DecidedStrictness

instance KnownDecidedStrictness 'DecidedLazy where
  decidedStrictnessVal _ = DecidedLazy

instance KnownDecidedStrictness 'DecidedStrict where
  decidedStrictnessVal _ = DecidedStrict

instance KnownDecidedStrictness 'DecidedUnpack where
  decidedStrictnessVal _ = DecidedUnpack

-- * Generic type classes

-- | Representable types of kind @Type@.
class Generic a where
  -- | Generic representation type.
  type Rep a :: Type -> Type

  -- | Convert from the datatype to its representation.
  from :: a -> Rep a x

  -- | Convert from the representation to the datatype.
  to :: Rep a x -> a

-- | Representable types of kind @k -> Type@.
class Generic1 (f :: k -> Type) where
  -- | Generic representation type.
  type Rep1 f :: k -> Type

  -- | Convert from the datatype to its representation.
  from1 :: f a -> Rep1 f a

  -- | Convert from the representation to the datatype.
  to1 :: Rep1 f a -> f a

-- * Generic wrappers

-- | A datatype whose instances are defined generically, through the
-- 'Generic' representation. Use it with @DerivingVia@.
newtype Generically a = Generically a

-- | A type whose instances are defined generically, through the
-- 'Generic1' representation. Use it with @DerivingVia@.
newtype Generically1 (f :: Type -> Type) (a :: Type) = Generically1 (f a)

instance (Generic a, Semigroup (Rep a ())) => Semigroup (Generically a) where
  Generically left <> Generically right =
    Generically (to (from left <> from right :: Rep a ()))

instance (Generic a, Monoid (Rep a ())) => Monoid (Generically a) where
  mempty = Generically (to (mempty :: Rep a ()))

instance (Generic1 f, Functor (Rep1 f)) => Functor (Generically1 f) where
  fmap f (Generically1 values) = Generically1 (to1 (fmap f (from1 values)))

instance (Generic1 f, Eq (Rep1 f a)) => Eq (Generically1 f a) where
  Generically1 left == Generically1 right = from1 left == from1 right

instance (Generic1 f, Ord (Rep1 f a)) => Ord (Generically1 f a) where
  compare (Generically1 left) (Generically1 right) = compare (from1 left) (from1 right)

instance (Generic1 f, Eq1 (Rep1 f)) => Eq1 (Generically1 f) where
  liftEq eq (Generically1 left) (Generically1 right) = liftEq eq (from1 left) (from1 right)

instance (Generic1 f, Ord1 (Rep1 f)) => Ord1 (Generically1 f) where
  liftCompare comp (Generically1 left) (Generically1 right) = liftCompare comp (from1 left) (from1 right)

-- * Generic instances for the types of the Haskell report

--
-- The representations are written out the way stock deriving generates
-- them, so that a hand-written instance here and a derived one elsewhere
-- agree. Three abbreviations stand for the metadata that these datatypes
-- share: a datatype that is not a newtype, a prefix constructor without
-- record syntax, and a field without a name or a strictness annotation.
-- The names are the ones that GHC gives, so that a program that shows them
-- prints the same text.

type MetaD (n :: Symbol) (m :: Symbol) (p :: Symbol) = ('MetaData n m p 'False :: Meta)

type MetaC (n :: Symbol) = ('MetaCons n 'PrefixI 'False :: Meta)

type MetaS = ('MetaSel 'Nothing 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta)

instance Generic Void where
  type Rep Void = D1 (MetaD "Void" "GHC.Internal.Base" "ghc-internal") V1
  from x = case x of {}
  to r = case unM1 r of {}

instance Generic () where
  type Rep () = D1 (MetaD "Unit" "GHC.Tuple" "ghc-prim") (C1 (MetaC "()") U1)
  from () = M1 (M1 U1)
  to _ = ()

instance Generic Bool where
  type Rep Bool = D1 (MetaD "Bool" "GHC.Types" "ghc-prim") (C1 (MetaC "False") U1 :+: C1 (MetaC "True") U1)
  from False = M1 (L1 (M1 U1))
  from True = M1 (R1 (M1 U1))
  to r = case unM1 r of
    L1 _ -> False
    R1 _ -> True

instance Generic Ordering where
  type Rep Ordering = D1 (MetaD "Ordering" "GHC.Types" "ghc-prim") (C1 (MetaC "LT") U1 :+: (C1 (MetaC "EQ") U1 :+: C1 (MetaC "GT") U1))
  from LT = M1 (L1 (M1 U1))
  from EQ = M1 (R1 (L1 (M1 U1)))
  from GT = M1 (R1 (R1 (M1 U1)))
  to r = case unM1 r of
    L1 _ -> LT
    R1 rest -> case rest of
      L1 _ -> EQ
      R1 _ -> GT

instance Generic (Maybe a) where
  type Rep (Maybe a) = D1 (MetaD "Maybe" "GHC.Internal.Maybe" "ghc-internal") (C1 (MetaC "Nothing") U1 :+: C1 (MetaC "Just") (S1 MetaS (Rec0 a)))
  from Nothing = M1 (L1 (M1 U1))
  from (Just a) = M1 (R1 (M1 (M1 (K1 a))))
  to r = case unM1 r of
    L1 _ -> Nothing
    R1 just -> Just (unK1 (unM1 (unM1 just)))

instance Generic (Either a b) where
  type Rep (Either a b) = D1 (MetaD "Either" "GHC.Internal.Data.Either" "ghc-internal") (C1 (MetaC "Left") (S1 MetaS (Rec0 a)) :+: C1 (MetaC "Right") (S1 MetaS (Rec0 b)))
  from (Left a) = M1 (L1 (M1 (M1 (K1 a))))
  from (Right b) = M1 (R1 (M1 (M1 (K1 b))))
  to r = case unM1 r of
    L1 left -> Left (unK1 (unM1 (unM1 left)))
    R1 right -> Right (unK1 (unM1 (unM1 right)))

instance Generic [a] where
  type
    Rep [a] =
      D1
        (MetaD "List" "GHC.Types" "ghc-prim")
        ( C1 (MetaC "[]") U1
            :+: C1 ('MetaCons ":" ('InfixI 'RightAssociative 5) 'False :: Meta) (S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 [a]))
        )
  from [] = M1 (L1 (M1 U1))
  from (a : as) = M1 (R1 (M1 (M1 (K1 a) :*: M1 (K1 as))))
  to r = case unM1 r of
    L1 _ -> []
    R1 cons -> case unM1 cons of
      a :*: as -> unK1 (unM1 a) : unK1 (unM1 as)

instance Generic (a, b) where
  type Rep (a, b) = D1 (MetaD "Tuple2" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,)") (S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)))
  from (a, b) = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  to r = case unM1 (unM1 r) of
    a :*: b -> (unK1 (unM1 a), unK1 (unM1 b))

instance Generic (a, b, c) where
  type Rep (a, b, c) = D1 (MetaD "Tuple3" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,)") (S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))))
  from (a, b, c) = M1 (M1 (M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))))
  to r = case unM1 (unM1 r) of
    a :*: (b :*: c) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c))

instance Generic (a, b, c, d) where
  type Rep (a, b, c, d) = D1 (MetaD "Tuple4" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,)") ((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: S1 MetaS (Rec0 d))))
  from (a, b, c, d) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))))
  to r = case unM1 (unM1 r) of
    (a :*: b) :*: (c :*: d) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d))

instance Generic (a, b, c, d, e) where
  type Rep (a, b, c, d, e) = D1 (MetaD "Tuple5" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,)") ((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: (S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)))))
  from (a, b, c, d, e) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))))
  to r = case unM1 (unM1 r) of
    (a :*: b) :*: (c :*: (d :*: e)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e))

instance Generic (a, b, c, d, e, f) where
  type Rep (a, b, c, d, e, f) = D1 (MetaD "Tuple6" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,)") ((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: (S1 MetaS (Rec0 d) :*: (S1 MetaS (Rec0 e) :*: S1 MetaS (Rec0 f)))))
  from (a, b, c, d, e, f) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))))
  to r = case unM1 (unM1 r) of
    (a :*: (b :*: c)) :*: (d :*: (e :*: f)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f))

instance Generic (a, b, c, d, e, f, g) where
  type Rep (a, b, c, d, e, f, g) = D1 (MetaD "Tuple7" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,)") ((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: ((S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)) :*: (S1 MetaS (Rec0 f) :*: S1 MetaS (Rec0 g)))))
  from (a, b, c, d, e, f, g) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))))
  to r = case unM1 (unM1 r) of
    (a :*: (b :*: c)) :*: ((d :*: e) :*: (f :*: g)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g))

instance Generic (a, b, c, d, e, f, g, h) where
  type Rep (a, b, c, d, e, f, g, h) = D1 (MetaD "Tuple8" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,)") (((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: S1 MetaS (Rec0 d))) :*: ((S1 MetaS (Rec0 e) :*: S1 MetaS (Rec0 f)) :*: (S1 MetaS (Rec0 g) :*: S1 MetaS (Rec0 h)))))
  from (a, b, c, d, e, f, g, h) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: M1 (K1 h)))))
  to r = case unM1 (unM1 r) of
    ((a :*: b) :*: (c :*: d)) :*: ((e :*: f) :*: (g :*: h)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h))

instance Generic (a, b, c, d, e, f, g, h, i) where
  type Rep (a, b, c, d, e, f, g, h, i) = D1 (MetaD "Tuple9" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: S1 MetaS (Rec0 d))) :*: ((S1 MetaS (Rec0 e) :*: S1 MetaS (Rec0 f)) :*: (S1 MetaS (Rec0 g) :*: (S1 MetaS (Rec0 h) :*: S1 MetaS (Rec0 i))))))
  from (a, b, c, d, e, f, g, h, i) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (K1 d))) :*: ((M1 (K1 e) :*: M1 (K1 f)) :*: (M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))))))
  to r = case unM1 (unM1 r) of
    ((a :*: b) :*: (c :*: d)) :*: ((e :*: f) :*: (g :*: (h :*: i))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i))

instance Generic (a, b, c, d, e, f, g, h, i, j) where
  type Rep (a, b, c, d, e, f, g, h, i, j) = D1 (MetaD "Tuple10" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: (S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)))) :*: ((S1 MetaS (Rec0 f) :*: S1 MetaS (Rec0 g)) :*: (S1 MetaS (Rec0 h) :*: (S1 MetaS (Rec0 i) :*: S1 MetaS (Rec0 j))))))
  from (a, b, c, d, e, f, g, h, i, j) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: M1 (K1 g)) :*: (M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))))))
  to r = case unM1 (unM1 r) of
    ((a :*: b) :*: (c :*: (d :*: e))) :*: ((f :*: g) :*: (h :*: (i :*: j))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i), unK1 (unM1 j))

instance Generic (a, b, c, d, e, f, g, h, i, j, k) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k) = D1 (MetaD "Tuple11" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: (S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)))) :*: ((S1 MetaS (Rec0 f) :*: (S1 MetaS (Rec0 g) :*: S1 MetaS (Rec0 h))) :*: (S1 MetaS (Rec0 i) :*: (S1 MetaS (Rec0 j) :*: S1 MetaS (Rec0 k))))))
  from (a, b, c, d, e, f, g, h, i, j, k) = M1 (M1 (((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (K1 e)))) :*: ((M1 (K1 f) :*: (M1 (K1 g) :*: M1 (K1 h))) :*: (M1 (K1 i) :*: (M1 (K1 j) :*: M1 (K1 k))))))
  to r = case unM1 (unM1 r) of
    ((a :*: b) :*: (c :*: (d :*: e))) :*: ((f :*: (g :*: h)) :*: (i :*: (j :*: k))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i), unK1 (unM1 j), unK1 (unM1 k))

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l) = D1 (MetaD "Tuple12" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: (S1 MetaS (Rec0 d) :*: (S1 MetaS (Rec0 e) :*: S1 MetaS (Rec0 f)))) :*: ((S1 MetaS (Rec0 g) :*: (S1 MetaS (Rec0 h) :*: S1 MetaS (Rec0 i))) :*: (S1 MetaS (Rec0 j) :*: (S1 MetaS (Rec0 k) :*: S1 MetaS (Rec0 l))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: (M1 (K1 j) :*: (M1 (K1 k) :*: M1 (K1 l))))))
  to r = case unM1 (unM1 r) of
    ((a :*: (b :*: c)) :*: (d :*: (e :*: f))) :*: ((g :*: (h :*: i)) :*: (j :*: (k :*: l))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i), unK1 (unM1 j), unK1 (unM1 k), unK1 (unM1 l))

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l, m) = D1 (MetaD "Tuple13" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: (S1 MetaS (Rec0 d) :*: (S1 MetaS (Rec0 e) :*: S1 MetaS (Rec0 f)))) :*: ((S1 MetaS (Rec0 g) :*: (S1 MetaS (Rec0 h) :*: S1 MetaS (Rec0 i))) :*: ((S1 MetaS (Rec0 j) :*: S1 MetaS (Rec0 k)) :*: (S1 MetaS (Rec0 l) :*: S1 MetaS (Rec0 m))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l, m) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (K1 f)))) :*: ((M1 (K1 g) :*: (M1 (K1 h) :*: M1 (K1 i))) :*: ((M1 (K1 j) :*: M1 (K1 k)) :*: (M1 (K1 l) :*: M1 (K1 m))))))
  to r = case unM1 (unM1 r) of
    ((a :*: (b :*: c)) :*: (d :*: (e :*: f))) :*: ((g :*: (h :*: i)) :*: ((j :*: k) :*: (l :*: m))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i), unK1 (unM1 j), unK1 (unM1 k), unK1 (unM1 l), unK1 (unM1 m))

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l, m, n) = D1 (MetaD "Tuple14" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: ((S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)) :*: (S1 MetaS (Rec0 f) :*: S1 MetaS (Rec0 g)))) :*: ((S1 MetaS (Rec0 h) :*: (S1 MetaS (Rec0 i) :*: S1 MetaS (Rec0 j))) :*: ((S1 MetaS (Rec0 k) :*: S1 MetaS (Rec0 l)) :*: (S1 MetaS (Rec0 m) :*: S1 MetaS (Rec0 n))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l, m, n) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: ((M1 (K1 h) :*: (M1 (K1 i) :*: M1 (K1 j))) :*: ((M1 (K1 k) :*: M1 (K1 l)) :*: (M1 (K1 m) :*: M1 (K1 n))))))
  to r = case unM1 (unM1 r) of
    ((a :*: (b :*: c)) :*: ((d :*: e) :*: (f :*: g))) :*: ((h :*: (i :*: j)) :*: ((k :*: l) :*: (m :*: n))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i), unK1 (unM1 j), unK1 (unM1 k), unK1 (unM1 l), unK1 (unM1 m), unK1 (unM1 n))

instance Generic (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  type Rep (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) = D1 (MetaD "Tuple15" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,,,,,,,,,)") (((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: ((S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)) :*: (S1 MetaS (Rec0 f) :*: S1 MetaS (Rec0 g)))) :*: (((S1 MetaS (Rec0 h) :*: S1 MetaS (Rec0 i)) :*: (S1 MetaS (Rec0 j) :*: S1 MetaS (Rec0 k))) :*: ((S1 MetaS (Rec0 l) :*: S1 MetaS (Rec0 m)) :*: (S1 MetaS (Rec0 n) :*: S1 MetaS (Rec0 o))))))
  from (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) = M1 (M1 (((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (K1 g)))) :*: (((M1 (K1 h) :*: M1 (K1 i)) :*: (M1 (K1 j) :*: M1 (K1 k))) :*: ((M1 (K1 l) :*: M1 (K1 m)) :*: (M1 (K1 n) :*: M1 (K1 o))))))
  to r = case unM1 (unM1 r) of
    ((a :*: (b :*: c)) :*: ((d :*: e) :*: (f :*: g))) :*: (((h :*: i) :*: (j :*: k)) :*: ((l :*: m) :*: (n :*: o))) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unK1 (unM1 g), unK1 (unM1 h), unK1 (unM1 i), unK1 (unM1 j), unK1 (unM1 k), unK1 (unM1 l), unK1 (unM1 m), unK1 (unM1 n), unK1 (unM1 o))

instance Generic (NonEmpty a) where
  type
    Rep (NonEmpty a) =
      D1
        (MetaD "NonEmpty" "GHC.Internal.Base" "ghc-internal")
        (C1 ('MetaCons ":|" ('InfixI 'RightAssociative 5) 'False :: Meta) (S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 [a])))
  from (a :| as) = M1 (M1 (M1 (K1 a) :*: M1 (K1 as)))
  to r = case unM1 (unM1 r) of
    a :*: as -> unK1 (unM1 a) :| unK1 (unM1 as)

instance Generic (Identity a) where
  type
    Rep (Identity a) =
      D1
        ('MetaData "Identity" "GHC.Internal.Data.Functor.Identity" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Identity" 'PrefixI 'True :: Meta) (S1 ('MetaSel ('Just "runIdentity") 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec0 a)))
  from (Identity a) = M1 (M1 (M1 (K1 a)))
  to r = Identity (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Solo a) where
  type Rep (Solo a) = D1 (MetaD "Solo" "GHC.Tuple" "ghc-prim") (C1 (MetaC "MkSolo") (S1 MetaS (Rec0 a)))
  from (MkSolo a) = M1 (M1 (M1 (K1 a)))
  to r = MkSolo (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Arg a b) where
  type Rep (Arg a b) = D1 (MetaD "Arg" "Data.Semigroup" "base") (C1 (MetaC "Arg") (S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)))
  from (Arg a b) = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  to r = case unM1 (unM1 r) of
    a :*: b -> Arg (unK1 (unM1 a)) (unK1 (unM1 b))

instance Generic (Semigroup.Min a) where
  type
    Rep (Semigroup.Min a) =
      D1
        ('MetaData "Min" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Min" 'PrefixI 'True :: Meta) (S1 (MetaField "getMin") (Rec0 a)))
  from (Semigroup.Min x) = M1 (M1 (M1 (K1 x)))
  to r = Semigroup.Min (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Semigroup.Max a) where
  type
    Rep (Semigroup.Max a) =
      D1
        ('MetaData "Max" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Max" 'PrefixI 'True :: Meta) (S1 (MetaField "getMax") (Rec0 a)))
  from (Semigroup.Max x) = M1 (M1 (M1 (K1 x)))
  to r = Semigroup.Max (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Semigroup.First a) where
  type
    Rep (Semigroup.First a) =
      D1
        ('MetaData "First" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "First" 'PrefixI 'True :: Meta) (S1 (MetaField "getFirst") (Rec0 a)))
  from (Semigroup.First x) = M1 (M1 (M1 (K1 x)))
  to r = Semigroup.First (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Semigroup.Last a) where
  type
    Rep (Semigroup.Last a) =
      D1
        ('MetaData "Last" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Last" 'PrefixI 'True :: Meta) (S1 (MetaField "getLast") (Rec0 a)))
  from (Semigroup.Last x) = M1 (M1 (M1 (K1 x)))
  to r = Semigroup.Last (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Semigroup.WrappedMonoid m) where
  type
    Rep (Semigroup.WrappedMonoid m) =
      D1
        ('MetaData "WrappedMonoid" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "WrapMonoid" 'PrefixI 'True :: Meta) (S1 (MetaField "unwrapMonoid") (Rec0 m)))
  from (Semigroup.WrapMonoid x) = M1 (M1 (M1 (K1 x)))
  to r = Semigroup.WrapMonoid (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.First a) where
  type
    Rep (Monoid.First a) =
      D1
        ('MetaData "First" "GHC.Internal.Data.Monoid" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "First" 'PrefixI 'True :: Meta) (S1 (MetaField "getFirst") (Rec0 (Maybe a))))
  from (Monoid.First x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.First (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Last a) where
  type
    Rep (Monoid.Last a) =
      D1
        ('MetaData "Last" "GHC.Internal.Data.Monoid" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Last" 'PrefixI 'True :: Meta) (S1 (MetaField "getLast") (Rec0 (Maybe a))))
  from (Monoid.Last x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Last (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Dual a) where
  type
    Rep (Monoid.Dual a) =
      D1
        ('MetaData "Dual" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Dual" 'PrefixI 'True :: Meta) (S1 (MetaField "getDual") (Rec0 a)))
  from (Monoid.Dual x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Dual (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Sum a) where
  type
    Rep (Monoid.Sum a) =
      D1
        ('MetaData "Sum" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Sum" 'PrefixI 'True :: Meta) (S1 (MetaField "getSum") (Rec0 a)))
  from (Monoid.Sum x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Sum (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Product a) where
  type
    Rep (Monoid.Product a) =
      D1
        ('MetaData "Product" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Product" 'PrefixI 'True :: Meta) (S1 (MetaField "getProduct") (Rec0 a)))
  from (Monoid.Product x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Product (unK1 (unM1 (unM1 (unM1 r))))

instance Generic Monoid.All where
  type
    Rep Monoid.All =
      D1
        ('MetaData "All" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "All" 'PrefixI 'True :: Meta) (S1 (MetaField "getAll") (Rec0 Bool)))
  from (Monoid.All x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.All (unK1 (unM1 (unM1 (unM1 r))))

instance Generic Monoid.Any where
  type
    Rep Monoid.Any =
      D1
        ('MetaData "Any" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Any" 'PrefixI 'True :: Meta) (S1 (MetaField "getAny") (Rec0 Bool)))
  from (Monoid.Any x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Any (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Const a b) where
  type
    Rep (Const a b) =
      D1
        ('MetaData "Const" "GHC.Internal.Data.Functor.Const" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Const" 'PrefixI 'True :: Meta) (S1 (MetaField "getConst") (Rec0 a)))
  from (Const x) = M1 (M1 (M1 (K1 x)))
  to r = Const (unK1 (unM1 (unM1 (unM1 r))))

-- * Generic1 instances

--
-- The representations are the ones that stock deriving of @Generic1@
-- gives: the last parameter is 'Par1', and a field that applies a type to
-- the last parameter is 'Rec1'.

instance Generic1 Maybe where
  type Rep1 Maybe = D1 (MetaD "Maybe" "GHC.Internal.Maybe" "ghc-internal") (C1 (MetaC "Nothing") U1 :+: C1 (MetaC "Just") (S1 MetaS Par1))
  from1 Nothing = M1 (L1 (M1 U1))
  from1 (Just a) = M1 (R1 (M1 (M1 (Par1 a))))
  to1 r = case unM1 r of
    L1 _ -> Nothing
    R1 just -> Just (unPar1 (unM1 (unM1 just)))

instance Generic1 (Either a) where
  type Rep1 (Either a) = D1 (MetaD "Either" "GHC.Internal.Data.Either" "ghc-internal") (C1 (MetaC "Left") (S1 MetaS (Rec0 a)) :+: C1 (MetaC "Right") (S1 MetaS Par1))
  from1 (Left a) = M1 (L1 (M1 (M1 (K1 a))))
  from1 (Right b) = M1 (R1 (M1 (M1 (Par1 b))))
  to1 r = case unM1 r of
    L1 left -> Left (unK1 (unM1 (unM1 left)))
    R1 right -> Right (unPar1 (unM1 (unM1 right)))

instance Generic1 [] where
  type
    Rep1 [] =
      D1
        (MetaD "List" "GHC.Types" "ghc-prim")
        ( C1 (MetaC "[]") U1
            :+: C1 ('MetaCons ":" ('InfixI 'RightAssociative 5) 'False :: Meta) (S1 MetaS Par1 :*: S1 MetaS (Rec1 []))
        )
  from1 [] = M1 (L1 (M1 U1))
  from1 (a : as) = M1 (R1 (M1 (M1 (Par1 a) :*: M1 (Rec1 as))))
  to1 r = case unM1 r of
    L1 _ -> []
    R1 cons -> case unM1 cons of
      a :*: as -> unPar1 (unM1 a) : unRec1 (unM1 as)

instance Generic1 NonEmpty where
  type
    Rep1 NonEmpty =
      D1
        (MetaD "NonEmpty" "GHC.Internal.Base" "ghc-internal")
        (C1 ('MetaCons ":|" ('InfixI 'RightAssociative 5) 'False :: Meta) (S1 MetaS Par1 :*: S1 MetaS (Rec1 [])))
  from1 (a :| as) = M1 (M1 (M1 (Par1 a) :*: M1 (Rec1 as)))
  to1 r = case unM1 (unM1 r) of
    a :*: as -> unPar1 (unM1 a) :| unRec1 (unM1 as)

instance Generic1 (Const a :: k -> Type) where
  type
    Rep1 (Const a) =
      D1
        ('MetaData "Const" "GHC.Internal.Data.Functor.Const" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Const" 'PrefixI 'True :: Meta) (S1 (MetaField "getConst") (Rec0 a)))
  from1 (Const x) = M1 (M1 (M1 (K1 x)))
  to1 r = Const (unK1 (unM1 (unM1 (unM1 r))))

instance Generic1 Identity where
  type
    Rep1 Identity =
      D1
        ('MetaData "Identity" "GHC.Internal.Data.Functor.Identity" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Identity" 'PrefixI 'True :: Meta) (S1 (MetaField "runIdentity") Par1))
  from1 (Identity a) = M1 (M1 (M1 (Par1 a)))
  to1 r = Identity (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 ((,) a) where
  type Rep1 ((,) a) = D1 (MetaD "Tuple2" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,)") (S1 MetaS (Rec0 a) :*: S1 MetaS Par1))
  from1 (a, b) = M1 (M1 (M1 (K1 a) :*: M1 (Par1 b)))
  to1 r = case unM1 (unM1 r) of
    a :*: b -> (unK1 (unM1 a), unPar1 (unM1 b))

instance Generic1 ((,,) a b) where
  type Rep1 ((,,) a b) = D1 (MetaD "Tuple3" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,)") (S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS Par1)))
  from1 (a, b, c) = M1 (M1 (M1 (K1 a) :*: (M1 (K1 b) :*: M1 (Par1 c))))
  to1 r = case unM1 (unM1 r) of
    a :*: (b :*: c) -> (unK1 (unM1 a), unK1 (unM1 b), unPar1 (unM1 c))

instance Generic1 ((,,,) a b c) where
  type Rep1 ((,,,) a b c) = D1 (MetaD "Tuple4" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,)") ((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: S1 MetaS Par1)))
  from1 (a, b, c, d) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: M1 (Par1 d))))
  to1 r = case unM1 (unM1 r) of
    (a :*: b) :*: (c :*: d) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unPar1 (unM1 d))

instance Generic1 ((,,,,) a b c d) where
  type Rep1 ((,,,,) a b c d) = D1 (MetaD "Tuple5" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,)") ((S1 MetaS (Rec0 a) :*: S1 MetaS (Rec0 b)) :*: (S1 MetaS (Rec0 c) :*: (S1 MetaS (Rec0 d) :*: S1 MetaS Par1))))
  from1 (a, b, c, d, e) = M1 (M1 ((M1 (K1 a) :*: M1 (K1 b)) :*: (M1 (K1 c) :*: (M1 (K1 d) :*: M1 (Par1 e)))))
  to1 r = case unM1 (unM1 r) of
    (a :*: b) :*: (c :*: (d :*: e)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unPar1 (unM1 e))

instance Generic1 ((,,,,,) a b c d e) where
  type Rep1 ((,,,,,) a b c d e) = D1 (MetaD "Tuple6" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,)") ((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: (S1 MetaS (Rec0 d) :*: (S1 MetaS (Rec0 e) :*: S1 MetaS Par1))))
  from1 (a, b, c, d, e, f) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: (M1 (K1 d) :*: (M1 (K1 e) :*: M1 (Par1 f)))))
  to1 r = case unM1 (unM1 r) of
    (a :*: (b :*: c)) :*: (d :*: (e :*: f)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unPar1 (unM1 f))

instance Generic1 ((,,,,,,) a b c d e f) where
  type Rep1 ((,,,,,,) a b c d e f) = D1 (MetaD "Tuple7" "GHC.Tuple" "ghc-prim") (C1 (MetaC "(,,,,,,)") ((S1 MetaS (Rec0 a) :*: (S1 MetaS (Rec0 b) :*: S1 MetaS (Rec0 c))) :*: ((S1 MetaS (Rec0 d) :*: S1 MetaS (Rec0 e)) :*: (S1 MetaS (Rec0 f) :*: S1 MetaS Par1))))
  from1 (a, b, c, d, e, f, g) = M1 (M1 ((M1 (K1 a) :*: (M1 (K1 b) :*: M1 (K1 c))) :*: ((M1 (K1 d) :*: M1 (K1 e)) :*: (M1 (K1 f) :*: M1 (Par1 g)))))
  to1 r = case unM1 (unM1 r) of
    (a :*: (b :*: c)) :*: ((d :*: e) :*: (f :*: g)) -> (unK1 (unM1 a), unK1 (unM1 b), unK1 (unM1 c), unK1 (unM1 d), unK1 (unM1 e), unK1 (unM1 f), unPar1 (unM1 g))

instance Generic1 Semigroup.Min where
  type
    Rep1 Semigroup.Min =
      D1
        ('MetaData "Min" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Min" 'PrefixI 'True :: Meta) (S1 (MetaField "getMin") Par1))
  from1 (Semigroup.Min x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Semigroup.Min (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Semigroup.Max where
  type
    Rep1 Semigroup.Max =
      D1
        ('MetaData "Max" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Max" 'PrefixI 'True :: Meta) (S1 (MetaField "getMax") Par1))
  from1 (Semigroup.Max x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Semigroup.Max (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Semigroup.First where
  type
    Rep1 Semigroup.First =
      D1
        ('MetaData "First" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "First" 'PrefixI 'True :: Meta) (S1 (MetaField "getFirst") Par1))
  from1 (Semigroup.First x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Semigroup.First (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Semigroup.Last where
  type
    Rep1 Semigroup.Last =
      D1
        ('MetaData "Last" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "Last" 'PrefixI 'True :: Meta) (S1 (MetaField "getLast") Par1))
  from1 (Semigroup.Last x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Semigroup.Last (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Semigroup.WrappedMonoid where
  type
    Rep1 Semigroup.WrappedMonoid =
      D1
        ('MetaData "WrappedMonoid" "Data.Semigroup" "base" 'True :: Meta)
        (C1 ('MetaCons "WrapMonoid" 'PrefixI 'True :: Meta) (S1 (MetaField "unwrapMonoid") Par1))
  from1 (Semigroup.WrapMonoid x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Semigroup.WrapMonoid (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Monoid.Dual where
  type
    Rep1 Monoid.Dual =
      D1
        ('MetaData "Dual" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Dual" 'PrefixI 'True :: Meta) (S1 (MetaField "getDual") Par1))
  from1 (Monoid.Dual x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Monoid.Dual (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Monoid.Sum where
  type
    Rep1 Monoid.Sum =
      D1
        ('MetaData "Sum" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Sum" 'PrefixI 'True :: Meta) (S1 (MetaField "getSum") Par1))
  from1 (Monoid.Sum x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Monoid.Sum (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Monoid.Product where
  type
    Rep1 Monoid.Product =
      D1
        ('MetaData "Product" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Product" 'PrefixI 'True :: Meta) (S1 (MetaField "getProduct") Par1))
  from1 (Monoid.Product x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Monoid.Product (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic1 Monoid.First where
  type
    Rep1 Monoid.First =
      D1
        ('MetaData "First" "GHC.Internal.Data.Monoid" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "First" 'PrefixI 'True :: Meta) (S1 (MetaField "getFirst") (Rec1 Maybe)))
  from1 (Monoid.First x) = M1 (M1 (M1 (Rec1 x)))
  to1 r = Monoid.First (unRec1 (unM1 (unM1 (unM1 r))))

instance Generic1 Monoid.Last where
  type
    Rep1 Monoid.Last =
      D1
        ('MetaData "Last" "GHC.Internal.Data.Monoid" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Last" 'PrefixI 'True :: Meta) (S1 (MetaField "getLast") (Rec1 Maybe)))
  from1 (Monoid.Last x) = M1 (M1 (M1 (Rec1 x)))
  to1 r = Monoid.Last (unRec1 (unM1 (unM1 (unM1 r))))

instance Generic (Down a) where
  type
    Rep (Down a) =
      D1
        ('MetaData "Down" "GHC.Internal.Data.Ord" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Down" 'PrefixI 'True :: Meta) (S1 (MetaField "getDown") (Rec0 a)))
  from (Down x) = M1 (M1 (M1 (K1 x)))
  to r = Down (unK1 (unM1 (unM1 (unM1 r))))

instance Generic1 Down where
  type
    Rep1 Down =
      D1
        ('MetaData "Down" "GHC.Internal.Data.Ord" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Down" 'PrefixI 'True :: Meta) (S1 (MetaField "getDown") Par1))
  from1 (Down x) = M1 (M1 (M1 (Par1 x)))
  to1 r = Down (unPar1 (unM1 (unM1 (unM1 r))))

instance Generic (ZipList a) where
  type
    Rep (ZipList a) =
      D1
        ('MetaData "ZipList" "GHC.Internal.Functor.ZipList" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "ZipList" 'PrefixI 'True :: Meta) (S1 (MetaField "getZipList") (Rec0 [a])))
  from (ZipList x) = M1 (M1 (M1 (K1 x)))
  to r = ZipList (unK1 (unM1 (unM1 (unM1 r))))

instance Generic1 ZipList where
  type
    Rep1 ZipList =
      D1
        ('MetaData "ZipList" "GHC.Internal.Functor.ZipList" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "ZipList" 'PrefixI 'True :: Meta) (S1 (MetaField "getZipList") (Rec1 [])))
  from1 (ZipList x) = M1 (M1 (M1 (Rec1 x)))
  to1 r = ZipList (unRec1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Alt f a) where
  type
    Rep (Monoid.Alt f a) =
      D1
        ('MetaData "Alt" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Alt" 'PrefixI 'True :: Meta) (S1 (MetaField "getAlt") (Rec0 (f a))))
  from (Monoid.Alt x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Alt (unK1 (unM1 (unM1 (unM1 r))))

instance Generic1 (Monoid.Alt f) where
  type
    Rep1 (Monoid.Alt f) =
      D1
        ('MetaData "Alt" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Alt" 'PrefixI 'True :: Meta) (S1 (MetaField "getAlt") (Rec1 f)))
  from1 (Monoid.Alt x) = M1 (M1 (M1 (Rec1 x)))
  to1 r = Monoid.Alt (unRec1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Ap f a) where
  type
    Rep (Monoid.Ap f a) =
      D1
        ('MetaData "Ap" "GHC.Internal.Data.Monoid" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Ap" 'PrefixI 'True :: Meta) (S1 (MetaField "getAp") (Rec0 (f a))))
  from (Monoid.Ap x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Ap (unK1 (unM1 (unM1 (unM1 r))))

instance Generic1 (Monoid.Ap f) where
  type
    Rep1 (Monoid.Ap f) =
      D1
        ('MetaData "Ap" "GHC.Internal.Data.Monoid" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Ap" 'PrefixI 'True :: Meta) (S1 (MetaField "getAp") (Rec1 f)))
  from1 (Monoid.Ap x) = M1 (M1 (M1 (Rec1 x)))
  to1 r = Monoid.Ap (unRec1 (unM1 (unM1 (unM1 r))))

instance Generic (Monoid.Endo a) where
  type
    Rep (Monoid.Endo a) =
      D1
        ('MetaData "Endo" "GHC.Internal.Data.Semigroup.Internal" "ghc-internal" 'True :: Meta)
        (C1 ('MetaCons "Endo" 'PrefixI 'True :: Meta) (S1 (MetaField "appEndo") (Rec0 (a -> a))))
  from (Monoid.Endo x) = M1 (M1 (M1 (K1 x)))
  to r = Monoid.Endo (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (WrappedMonad m a) where
  type
    Rep (WrappedMonad m a) =
      D1
        ('MetaData "WrappedMonad" "Control.Applicative" "base" 'True :: Meta)
        (C1 ('MetaCons "WrapMonad" 'PrefixI 'True :: Meta) (S1 (MetaField "unwrapMonad") (Rec0 (m a))))
  from (WrapMonad x) = M1 (M1 (M1 (K1 x)))
  to r = WrapMonad (unK1 (unM1 (unM1 (unM1 r))))

instance Generic1 (WrappedMonad m) where
  type
    Rep1 (WrappedMonad m) =
      D1
        ('MetaData "WrappedMonad" "Control.Applicative" "base" 'True :: Meta)
        (C1 ('MetaCons "WrapMonad" 'PrefixI 'True :: Meta) (S1 (MetaField "unwrapMonad") (Rec1 m)))
  from1 (WrapMonad x) = M1 (M1 (M1 (Rec1 x)))
  to1 r = WrapMonad (unRec1 (unM1 (unM1 (unM1 r))))

instance Generic1 (Arg a) where
  type Rep1 (Arg a) = D1 (MetaD "Arg" "Data.Semigroup" "base") (C1 (MetaC "Arg") (S1 MetaS (Rec0 a) :*: S1 MetaS Par1))
  from1 (Arg a b) = M1 (M1 (M1 (K1 a) :*: M1 (Par1 b)))
  to1 r = case unM1 (unM1 r) of
    a :*: b -> Arg (unK1 (unM1 a)) (unPar1 (unM1 b))

instance Generic (Proxy t) where
  type Rep (Proxy t) = D1 (MetaD "Proxy" "GHC.Internal.Data.Proxy" "ghc-internal") (C1 (MetaC "Proxy") U1)
  from Proxy = M1 (M1 U1)
  to _ = Proxy

instance Generic1 Proxy where
  type Rep1 Proxy = D1 (MetaD "Proxy" "GHC.Internal.Data.Proxy" "ghc-internal") (C1 (MetaC "Proxy") U1)
  from1 Proxy = M1 (M1 U1)
  to1 _ = Proxy

-- | The fields of 'Complex' are strict.
type MetaStrict = ('MetaSel 'Nothing 'NoSourceUnpackedness 'SourceStrict 'DecidedStrict :: Meta)

type MetaComplex = ('MetaCons ":+" ('InfixI 'NotAssociative 6) 'False :: Meta)

instance Generic (Complex a) where
  type Rep (Complex a) = D1 (MetaD "Complex" "Data.Complex" "base") (C1 MetaComplex (S1 MetaStrict (Rec0 a) :*: S1 MetaStrict (Rec0 a)))
  from (a :+ b) = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  to r = case unM1 (unM1 r) of
    a :*: b -> unK1 (unM1 a) :+ unK1 (unM1 b)

instance Generic1 Complex where
  type Rep1 Complex = D1 (MetaD "Complex" "Data.Complex" "base") (C1 MetaComplex (S1 MetaStrict Par1 :*: S1 MetaStrict Par1))
  from1 (a :+ b) = M1 (M1 (M1 (Par1 a) :*: M1 (Par1 b)))
  to1 r = case unM1 (unM1 r) of
    a :*: b -> unPar1 (unM1 a) :+ unPar1 (unM1 b)

instance Generic (Functor.Sum f g a) where
  type Rep (Functor.Sum f g a) = D1 (MetaD "Sum" "Data.Functor.Sum" "base") (C1 (MetaC "InL") (S1 MetaS (Rec0 (f a))) :+: C1 (MetaC "InR") (S1 MetaS (Rec0 (g a))))
  from (Functor.InL x) = M1 (L1 (M1 (M1 (K1 x))))
  from (Functor.InR x) = M1 (R1 (M1 (M1 (K1 x))))
  to r = case unM1 r of
    L1 left -> Functor.InL (unK1 (unM1 (unM1 left)))
    R1 right -> Functor.InR (unK1 (unM1 (unM1 right)))

instance Generic1 (Functor.Sum f g) where
  type Rep1 (Functor.Sum f g) = D1 (MetaD "Sum" "Data.Functor.Sum" "base") (C1 (MetaC "InL") (S1 MetaS (Rec1 f)) :+: C1 (MetaC "InR") (S1 MetaS (Rec1 g)))
  from1 (Functor.InL x) = M1 (L1 (M1 (M1 (Rec1 x))))
  from1 (Functor.InR x) = M1 (R1 (M1 (M1 (Rec1 x))))
  to1 r = case unM1 r of
    L1 left -> Functor.InL (unRec1 (unM1 (unM1 left)))
    R1 right -> Functor.InR (unRec1 (unM1 (unM1 right)))

instance Generic (Functor.Product f g a) where
  type Rep (Functor.Product f g a) = D1 (MetaD "Product" "Data.Functor.Product" "base") (C1 (MetaC "Pair") (S1 MetaS (Rec0 (f a)) :*: S1 MetaS (Rec0 (g a))))
  from (Functor.Pair x y) = M1 (M1 (M1 (K1 x) :*: M1 (K1 y)))
  to r = case unM1 (unM1 r) of
    x :*: y -> Functor.Pair (unK1 (unM1 x)) (unK1 (unM1 y))

instance Generic1 (Functor.Product f g) where
  type Rep1 (Functor.Product f g) = D1 (MetaD "Product" "Data.Functor.Product" "base") (C1 (MetaC "Pair") (S1 MetaS (Rec1 f) :*: S1 MetaS (Rec1 g)))
  from1 (Functor.Pair x y) = M1 (M1 (M1 (Rec1 x) :*: M1 (Rec1 y)))
  to1 r = case unM1 (unM1 r) of
    x :*: y -> Functor.Pair (unRec1 (unM1 x)) (unRec1 (unM1 y))

instance Generic (Compose f g a) where
  type
    Rep (Compose f g a) =
      D1
        ('MetaData "Compose" "Data.Functor.Compose" "base" 'True :: Meta)
        (C1 ('MetaCons "Compose" 'PrefixI 'True :: Meta) (S1 (MetaField "getCompose") (Rec0 (f (g a)))))
  from (Compose x) = M1 (M1 (M1 (K1 x)))
  to r = Compose (unK1 (unM1 (unM1 (unM1 r))))

-- | As in GHC, the outer functor has the kind @Type -> Type@, because the
-- representation maps 'Rec1' over it.
instance (Functor f) => Generic1 (Compose (f :: Type -> Type) g) where
  type
    Rep1 (Compose f g) =
      D1
        ('MetaData "Compose" "Data.Functor.Compose" "base" 'True :: Meta)
        (C1 ('MetaCons "Compose" 'PrefixI 'True :: Meta) (S1 (MetaField "getCompose") (f :.: Rec1 g)))
  from1 (Compose x) = M1 (M1 (M1 (Comp1 (fmap Rec1 x))))
  to1 r = Compose (fmap unRec1 (unComp1 (unM1 (unM1 (unM1 r)))))

instance Generic ExitCode where
  type Rep ExitCode = D1 (MetaD "ExitCode" "GHC.Internal.IO.Exception" "ghc-internal") (C1 (MetaC "ExitSuccess") U1 :+: C1 (MetaC "ExitFailure") (S1 MetaS (Rec0 Int)))
  from ExitSuccess = M1 (L1 (M1 U1))
  from (ExitFailure code) = M1 (R1 (M1 (M1 (K1 code))))
  to r = case unM1 r of
    L1 _ -> ExitSuccess
    R1 failure -> ExitFailure (unK1 (unM1 (unM1 failure)))

instance Generic Version where
  type
    Rep Version =
      D1
        (MetaD "Version" "GHC.Internal.Data.Version" "ghc-internal")
        ( C1
            ('MetaCons "Version" 'PrefixI 'True :: Meta)
            (S1 (MetaField "versionBranch") (Rec0 [Int]) :*: S1 (MetaField "versionTags") (Rec0 [String]))
        )
  from (Version branch tags) = M1 (M1 (M1 (K1 branch) :*: M1 (K1 tags)))
  to r = case unM1 (unM1 r) of
    branch :*: tags -> Version (unK1 (unM1 branch)) (unK1 (unM1 tags))

instance Generic Associativity where
  type Rep Associativity = D1 (MetaGenerics "Associativity" 'False) (C1 (MetaC "LeftAssociative") U1 :+: (C1 (MetaC "RightAssociative") U1 :+: C1 (MetaC "NotAssociative") U1))
  from LeftAssociative = M1 (L1 (M1 U1))
  from RightAssociative = M1 (R1 (L1 (M1 U1)))
  from NotAssociative = M1 (R1 (R1 (M1 U1)))
  to r = case unM1 r of
    L1 _ -> LeftAssociative
    R1 rest -> case rest of
      L1 _ -> RightAssociative
      R1 _ -> NotAssociative

instance Generic SourceUnpackedness where
  type Rep SourceUnpackedness = D1 (MetaGenerics "SourceUnpackedness" 'False) (C1 (MetaC "NoSourceUnpackedness") U1 :+: (C1 (MetaC "SourceNoUnpack") U1 :+: C1 (MetaC "SourceUnpack") U1))
  from NoSourceUnpackedness = M1 (L1 (M1 U1))
  from SourceNoUnpack = M1 (R1 (L1 (M1 U1)))
  from SourceUnpack = M1 (R1 (R1 (M1 U1)))
  to r = case unM1 r of
    L1 _ -> NoSourceUnpackedness
    R1 rest -> case rest of
      L1 _ -> SourceNoUnpack
      R1 _ -> SourceUnpack

instance Generic SourceStrictness where
  type Rep SourceStrictness = D1 (MetaGenerics "SourceStrictness" 'False) (C1 (MetaC "NoSourceStrictness") U1 :+: (C1 (MetaC "SourceLazy") U1 :+: C1 (MetaC "SourceStrict") U1))
  from NoSourceStrictness = M1 (L1 (M1 U1))
  from SourceLazy = M1 (R1 (L1 (M1 U1)))
  from SourceStrict = M1 (R1 (R1 (M1 U1)))
  to r = case unM1 r of
    L1 _ -> NoSourceStrictness
    R1 rest -> case rest of
      L1 _ -> SourceLazy
      R1 _ -> SourceStrict

instance Generic DecidedStrictness where
  type Rep DecidedStrictness = D1 (MetaGenerics "DecidedStrictness" 'False) (C1 (MetaC "DecidedLazy") U1 :+: (C1 (MetaC "DecidedStrict") U1 :+: C1 (MetaC "DecidedUnpack") U1))
  from DecidedLazy = M1 (L1 (M1 U1))
  from DecidedStrict = M1 (R1 (L1 (M1 U1)))
  from DecidedUnpack = M1 (R1 (R1 (M1 U1)))
  to r = case unM1 r of
    L1 _ -> DecidedLazy
    R1 rest -> case rest of
      L1 _ -> DecidedStrict
      R1 _ -> DecidedUnpack

instance Generic Fixity where
  type Rep Fixity = D1 (MetaGenerics "Fixity" 'False) (C1 (MetaC "Prefix") U1 :+: C1 (MetaC "Infix") (S1 MetaS (Rec0 Associativity) :*: S1 MetaS (Rec0 Int)))
  from Prefix = M1 (L1 (M1 U1))
  from (Infix associativity precedence) = M1 (R1 (M1 (M1 (K1 associativity) :*: M1 (K1 precedence))))
  to r = case unM1 r of
    L1 _ -> Prefix
    R1 infixed -> case unM1 infixed of
      associativity :*: precedence -> Infix (unK1 (unM1 associativity)) (unK1 (unM1 precedence))

-- * Generic instances for the representation types

--
-- GHC derives these instances, so a generic function can also work on a
-- representation (for example on @Rec1 h e@).

type MetaGenerics (n :: Symbol) (newtype_ :: Bool) = ('MetaData n "GHC.Internal.Generics" "ghc-internal" newtype_ :: Meta)

type MetaField (n :: Symbol) = ('MetaSel ('Just n) 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta)

instance Generic (URec (Ptr ()) p) where
  type
    Rep (URec (Ptr ()) p) =
      D1
        (MetaGenerics "URec" 'False)
        (C1 ('MetaCons "UAddr" 'PrefixI 'True :: Meta) (S1 (MetaField "uAddr#") (URec (Ptr ()))))
  from (UAddr value) = M1 (M1 (M1 (UAddr value)))
  to r = case unM1 (unM1 (unM1 r)) of
    UAddr value -> UAddr value

instance Generic (URec Char p) where
  type
    Rep (URec Char p) =
      D1
        (MetaGenerics "URec" 'False)
        (C1 ('MetaCons "UChar" 'PrefixI 'True :: Meta) (S1 (MetaField "uChar#") (URec Char)))
  from (UChar value) = M1 (M1 (M1 (UChar value)))
  to r = case unM1 (unM1 (unM1 r)) of
    UChar value -> UChar value

instance Generic (URec Double p) where
  type
    Rep (URec Double p) =
      D1
        (MetaGenerics "URec" 'False)
        (C1 ('MetaCons "UDouble" 'PrefixI 'True :: Meta) (S1 (MetaField "uDouble#") (URec Double)))
  from (UDouble value) = M1 (M1 (M1 (UDouble value)))
  to r = case unM1 (unM1 (unM1 r)) of
    UDouble value -> UDouble value

instance Generic (URec Float p) where
  type
    Rep (URec Float p) =
      D1
        (MetaGenerics "URec" 'False)
        (C1 ('MetaCons "UFloat" 'PrefixI 'True :: Meta) (S1 (MetaField "uFloat#") (URec Float)))
  from (UFloat value) = M1 (M1 (M1 (UFloat value)))
  to r = case unM1 (unM1 (unM1 r)) of
    UFloat value -> UFloat value

instance Generic (URec Int p) where
  type
    Rep (URec Int p) =
      D1
        (MetaGenerics "URec" 'False)
        (C1 ('MetaCons "UInt" 'PrefixI 'True :: Meta) (S1 (MetaField "uInt#") (URec Int)))
  from (UInt value) = M1 (M1 (M1 (UInt value)))
  to r = case unM1 (unM1 (unM1 r)) of
    UInt value -> UInt value

instance Generic (URec Word p) where
  type
    Rep (URec Word p) =
      D1
        (MetaGenerics "URec" 'False)
        (C1 ('MetaCons "UWord" 'PrefixI 'True :: Meta) (S1 (MetaField "uWord#") (URec Word)))
  from (UWord value) = M1 (M1 (M1 (UWord value)))
  to r = case unM1 (unM1 (unM1 r)) of
    UWord value -> UWord value

instance Generic (V1 p) where
  type Rep (V1 p) = D1 (MetaGenerics "V1" 'False) V1
  from x = case x of {}
  to r = case unM1 r of {}

instance Generic (U1 p) where
  type Rep (U1 p) = D1 (MetaGenerics "U1" 'False) (C1 (MetaC "U1") U1)
  from U1 = M1 (M1 U1)
  to _ = U1

instance Generic (Par1 p) where
  type Rep (Par1 p) = D1 (MetaGenerics "Par1" 'True) (C1 ('MetaCons "Par1" 'PrefixI 'True :: Meta) (S1 (MetaField "unPar1") (Rec0 p)))
  from (Par1 a) = M1 (M1 (M1 (K1 a)))
  to r = Par1 (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (Rec1 f p) where
  type Rep (Rec1 f p) = D1 (MetaGenerics "Rec1" 'True) (C1 ('MetaCons "Rec1" 'PrefixI 'True :: Meta) (S1 (MetaField "unRec1") (Rec0 (f p))))
  from (Rec1 a) = M1 (M1 (M1 (K1 a)))
  to r = Rec1 (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (K1 i c p) where
  type Rep (K1 i c p) = D1 (MetaGenerics "K1" 'True) (C1 ('MetaCons "K1" 'PrefixI 'True :: Meta) (S1 (MetaField "unK1") (Rec0 c)))
  from (K1 a) = M1 (M1 (M1 (K1 a)))
  to r = K1 (unK1 (unM1 (unM1 (unM1 r))))

instance Generic (M1 i c f p) where
  type Rep (M1 i c f p) = D1 (MetaGenerics "M1" 'True) (C1 ('MetaCons "M1" 'PrefixI 'True :: Meta) (S1 (MetaField "unM1") (Rec0 (f p))))
  from (M1 a) = M1 (M1 (M1 (K1 a)))
  to r = M1 (unK1 (unM1 (unM1 (unM1 r))))

instance Generic ((f :+: g) p) where
  type Rep ((f :+: g) p) = D1 (MetaGenerics ":+:" 'False) (C1 (MetaC "L1") (S1 MetaS (Rec0 (f p))) :+: C1 (MetaC "R1") (S1 MetaS (Rec0 (g p))))
  from (L1 a) = M1 (L1 (M1 (M1 (K1 a))))
  from (R1 b) = M1 (R1 (M1 (M1 (K1 b))))
  to r = case unM1 r of
    L1 left -> L1 (unK1 (unM1 (unM1 left)))
    R1 right -> R1 (unK1 (unM1 (unM1 right)))

instance Generic ((f :*: g) p) where
  type Rep ((f :*: g) p) = D1 (MetaGenerics ":*:" 'False) (C1 ('MetaCons ":*:" ('InfixI 'RightAssociative 6) 'False :: Meta) (S1 MetaS (Rec0 (f p)) :*: S1 MetaS (Rec0 (g p))))
  from (a :*: b) = M1 (M1 (M1 (K1 a) :*: M1 (K1 b)))
  to r = case unM1 (unM1 r) of
    a :*: b -> unK1 (unM1 a) :*: unK1 (unM1 b)

instance Generic ((f :.: g) p) where
  type Rep ((f :.: g) p) = D1 (MetaGenerics ":.:" 'True) (C1 ('MetaCons "Comp1" 'PrefixI 'True :: Meta) (S1 (MetaField "unComp1") (Rec0 (f (g p)))))
  from (Comp1 a) = M1 (M1 (M1 (K1 a)))
  to r = Comp1 (unK1 (unM1 (unM1 (unM1 r))))

-- * Eq and Ord instances

instance Eq (V1 p) where
  _ == _ = True

instance Ord (V1 p) where
  compare _ _ = EQ

instance Eq (U1 p) where
  _ == _ = True

instance Ord (U1 p) where
  compare _ _ = EQ

instance (Eq p) => Eq (Par1 p) where
  Par1 left == Par1 right = left == right

instance (Ord p) => Ord (Par1 p) where
  compare (Par1 left) (Par1 right) = compare left right

instance (Eq (f p)) => Eq (Rec1 f p) where
  Rec1 left == Rec1 right = left == right

instance (Ord (f p)) => Ord (Rec1 f p) where
  compare (Rec1 left) (Rec1 right) = compare left right

instance (Eq c) => Eq (K1 i c p) where
  K1 left == K1 right = left == right

instance (Ord c) => Ord (K1 i c p) where
  compare (K1 left) (K1 right) = compare left right

instance (Eq (f p)) => Eq (M1 i c f p) where
  M1 left == M1 right = left == right

instance (Ord (f p)) => Ord (M1 i c f p) where
  compare (M1 left) (M1 right) = compare left right

instance (Eq (f p), Eq (g p)) => Eq ((f :+: g) p) where
  L1 left == L1 right = left == right
  R1 left == R1 right = left == right
  _ == _ = False

-- | As the derived instance does, order 'L1' before 'R1'.
instance (Ord (f p), Ord (g p)) => Ord ((f :+: g) p) where
  compare (L1 left) (L1 right) = compare left right
  compare (L1 _) (R1 _) = LT
  compare (R1 _) (L1 _) = GT
  compare (R1 left) (R1 right) = compare left right

instance (Eq (f p), Eq (g p)) => Eq ((f :*: g) p) where
  (leftFirst :*: leftSecond) == (rightFirst :*: rightSecond) =
    case leftFirst == rightFirst of
      True -> leftSecond == rightSecond
      False -> False

instance (Ord (f p), Ord (g p)) => Ord ((f :*: g) p) where
  compare (leftFirst :*: leftSecond) (rightFirst :*: rightSecond) =
    case compare leftFirst rightFirst of
      EQ -> compare leftSecond rightSecond
      order -> order

instance (Eq (f (g p))) => Eq ((f :.: g) p) where
  Comp1 left == Comp1 right = left == right

instance (Ord (f (g p))) => Ord ((f :.: g) p) where
  compare (Comp1 left) (Comp1 right) = compare left right

-- * Eq1 and Ord1 instances

instance Eq1 V1 where
  liftEq _ v _ = case v of {}

instance Ord1 V1 where
  liftCompare _ v _ = case v of {}

instance Eq1 U1 where
  liftEq _ _ _ = True

instance Ord1 U1 where
  liftCompare _ _ _ = EQ

instance Eq1 Par1 where
  liftEq eq (Par1 left) (Par1 right) = eq left right

instance Ord1 Par1 where
  liftCompare comp (Par1 left) (Par1 right) = comp left right

instance (Eq1 f) => Eq1 (Rec1 f) where
  liftEq eq (Rec1 left) (Rec1 right) = liftEq eq left right

instance (Ord1 f) => Ord1 (Rec1 f) where
  liftCompare comp (Rec1 left) (Rec1 right) = liftCompare comp left right

instance (Eq c) => Eq1 (K1 i c) where
  liftEq _ (K1 left) (K1 right) = left == right

instance (Ord c) => Ord1 (K1 i c) where
  liftCompare _ (K1 left) (K1 right) = compare left right

instance (Eq1 f) => Eq1 (M1 i c f) where
  liftEq eq (M1 left) (M1 right) = liftEq eq left right

instance (Ord1 f) => Ord1 (M1 i c f) where
  liftCompare comp (M1 left) (M1 right) = liftCompare comp left right

instance (Eq1 f, Eq1 g) => Eq1 (f :+: g) where
  liftEq eq (L1 left) (L1 right) = liftEq eq left right
  liftEq eq (R1 left) (R1 right) = liftEq eq left right
  liftEq _ _ _ = False

-- | As the 'Ord' instance does, order 'L1' before 'R1'.
instance (Ord1 f, Ord1 g) => Ord1 (f :+: g) where
  liftCompare comp (L1 left) (L1 right) = liftCompare comp left right
  liftCompare _ (L1 _) (R1 _) = LT
  liftCompare _ (R1 _) (L1 _) = GT
  liftCompare comp (R1 left) (R1 right) = liftCompare comp left right

instance (Eq1 f, Eq1 g) => Eq1 (f :*: g) where
  liftEq eq (leftFirst :*: leftSecond) (rightFirst :*: rightSecond) =
    case liftEq eq leftFirst rightFirst of
      True -> liftEq eq leftSecond rightSecond
      False -> False

instance (Ord1 f, Ord1 g) => Ord1 (f :*: g) where
  liftCompare comp (leftFirst :*: leftSecond) (rightFirst :*: rightSecond) =
    case liftCompare comp leftFirst rightFirst of
      EQ -> liftCompare comp leftSecond rightSecond
      order -> order

instance (Eq1 f, Eq1 g) => Eq1 (f :.: g) where
  liftEq eq (Comp1 left) (Comp1 right) = liftEq (liftEq eq) left right

instance (Ord1 f, Ord1 g) => Ord1 (f :.: g) where
  liftCompare comp (Comp1 left) (Comp1 right) = liftCompare (liftCompare comp) left right

-- * Functor instances

instance Functor V1 where
  fmap _ v = case v of {}

instance Functor U1 where
  fmap _ _ = U1

instance Functor Par1 where
  fmap f (Par1 value) = Par1 (f value)

instance (Functor f) => Functor (Rec1 f) where
  fmap f (Rec1 values) = Rec1 (fmap f values)

instance Functor (K1 i c) where
  fmap _ (K1 value) = K1 value

instance (Functor f) => Functor (M1 i c f) where
  fmap f (M1 values) = M1 (fmap f values)

instance (Functor f, Functor g) => Functor (f :+: g) where
  fmap f (L1 values) = L1 (fmap f values)
  fmap f (R1 values) = R1 (fmap f values)

instance (Functor f, Functor g) => Functor (f :*: g) where
  fmap f (left :*: right) = fmap f left :*: fmap f right

instance (Functor f, Functor g) => Functor (f :.: g) where
  fmap f (Comp1 values) = Comp1 (fmap (fmap f) values)

-- A constant of an unlifted kind has no value of the parameter, as K1.
instance Functor (URec (Ptr ())) where
  fmap _ (UAddr value) = UAddr value

instance Functor (URec Char) where
  fmap _ (UChar value) = UChar value

instance Functor (URec Double) where
  fmap _ (UDouble value) = UDouble value

instance Functor (URec Float) where
  fmap _ (UFloat value) = UFloat value

instance Functor (URec Int) where
  fmap _ (UInt value) = UInt value

instance Functor (URec Word) where
  fmap _ (UWord value) = UWord value

-- * Foldable instances

instance Foldable V1 where
  foldr _ _ v = case v of {}

instance Foldable U1 where
  foldr _ initial _ = initial

instance Foldable Par1 where
  foldr f initial (Par1 value) = f value initial

instance (Foldable f) => Foldable (Rec1 f) where
  foldr f initial (Rec1 values) = foldr f initial values

instance Foldable (K1 i c) where
  foldr _ initial _ = initial

instance (Foldable f) => Foldable (M1 i c f) where
  foldr f initial (M1 values) = foldr f initial values

instance (Foldable f, Foldable g) => Foldable (f :+: g) where
  foldr f initial (L1 values) = foldr f initial values
  foldr f initial (R1 values) = foldr f initial values

instance (Foldable f, Foldable g) => Foldable (f :*: g) where
  foldr f initial (left :*: right) = foldr f (foldr f initial right) left

instance (Foldable f, Foldable g) => Foldable (f :.: g) where
  foldr f initial (Comp1 values) = foldr (flip (foldr f)) initial values

instance Foldable (URec (Ptr ())) where
  foldr _ initial _ = initial

instance Foldable (URec Char) where
  foldr _ initial _ = initial

instance Foldable (URec Double) where
  foldr _ initial _ = initial

instance Foldable (URec Float) where
  foldr _ initial _ = initial

instance Foldable (URec Int) where
  foldr _ initial _ = initial

instance Foldable (URec Word) where
  foldr _ initial _ = initial

-- * Traversable instances

instance Traversable V1 where
  traverse _ v = case v of {}

instance Traversable U1 where
  traverse _ _ = pure U1

instance Traversable Par1 where
  traverse f (Par1 value) = fmap Par1 (f value)

instance (Traversable f) => Traversable (Rec1 f) where
  traverse f (Rec1 values) = fmap Rec1 (traverse f values)

instance Traversable (K1 i c) where
  traverse _ (K1 value) = pure (K1 value)

instance (Traversable f) => Traversable (M1 i c f) where
  traverse f (M1 values) = fmap M1 (traverse f values)

instance (Traversable f, Traversable g) => Traversable (f :+: g) where
  traverse f (L1 values) = fmap L1 (traverse f values)
  traverse f (R1 values) = fmap R1 (traverse f values)

instance (Traversable f, Traversable g) => Traversable (f :*: g) where
  traverse f (left :*: right) = (:*:) <$> traverse f left <*> traverse f right

instance (Traversable f, Traversable g) => Traversable (f :.: g) where
  traverse f (Comp1 values) = fmap Comp1 (traverse (traverse f) values)

instance Traversable (URec (Ptr ())) where
  traverse _ (UAddr value) = pure (UAddr value)

instance Traversable (URec Char) where
  traverse _ (UChar value) = pure (UChar value)

instance Traversable (URec Double) where
  traverse _ (UDouble value) = pure (UDouble value)

instance Traversable (URec Float) where
  traverse _ (UFloat value) = pure (UFloat value)

instance Traversable (URec Int) where
  traverse _ (UInt value) = pure (UInt value)

instance Traversable (URec Word) where
  traverse _ (UWord value) = pure (UWord value)

-- * Applicative and Monad instances

instance Applicative U1 where
  pure _ = U1
  _ <*> _ = U1

instance Applicative Par1 where
  pure = Par1
  Par1 f <*> Par1 value = Par1 (f value)

instance (Applicative f) => Applicative (Rec1 f) where
  pure value = Rec1 (pure value)
  Rec1 functions <*> Rec1 values = Rec1 (functions <*> values)

-- | As in GHC, the applicative of a constant field combines the constants
-- with 'mappend'.
instance (Monoid c) => Applicative (K1 i c) where
  pure _ = K1 mempty
  K1 left <*> K1 right = K1 (mappend left right)
  liftA2 _ (K1 left) (K1 right) = K1 (mappend left right)

instance (Applicative f) => Applicative (M1 i c f) where
  pure value = M1 (pure value)
  M1 functions <*> M1 values = M1 (functions <*> values)

instance (Applicative f, Applicative g) => Applicative (f :*: g) where
  pure value = pure value :*: pure value
  (leftFunctions :*: rightFunctions) <*> (leftValues :*: rightValues) =
    (leftFunctions <*> leftValues) :*: (rightFunctions <*> rightValues)

instance (Applicative f, Applicative g) => Applicative (f :.: g) where
  pure value = Comp1 (pure (pure value))
  Comp1 functions <*> Comp1 values = Comp1 (fmap (<*>) functions <*> values)

instance Monad U1 where
  _ >>= _ = U1

instance Monad Par1 where
  Par1 value >>= f = f value

instance (Monad f) => Monad (Rec1 f) where
  Rec1 values >>= f = Rec1 (values >>= \value -> unRec1 (f value))

instance (Monad f) => Monad (M1 i c f) where
  M1 values >>= f = M1 (values >>= \value -> unM1 (f value))

instance (Monad f, Monad g) => Monad (f :*: g) where
  (left :*: right) >>= f =
    (left >>= \value -> leftFactor (f value)) :*: (right >>= \value -> rightFactor (f value))
    where
      leftFactor (value :*: _) = value
      rightFactor (_ :*: value) = value

instance Alternative U1 where
  empty = U1
  _ <|> _ = U1

instance (Alternative f) => Alternative (Rec1 f) where
  empty = Rec1 empty
  Rec1 left <|> Rec1 right = Rec1 (left <|> right)

instance (Alternative f) => Alternative (M1 i c f) where
  empty = M1 empty
  M1 left <|> M1 right = M1 (left <|> right)

instance (Alternative f, Alternative g) => Alternative (f :*: g) where
  empty = empty :*: empty
  (leftFirst :*: rightFirst) <|> (leftSecond :*: rightSecond) =
    (leftFirst <|> leftSecond) :*: (rightFirst <|> rightSecond)

instance (Alternative f, Applicative g) => Alternative (f :.: g) where
  empty = Comp1 empty
  Comp1 left <|> Comp1 right = Comp1 (left <|> right)

instance Semigroup (U1 p) where
  _ <> _ = U1

instance Monoid (U1 p) where
  mempty = U1

instance (Semigroup p) => Semigroup (Par1 p) where
  Par1 left <> Par1 right = Par1 (left <> right)

instance (Monoid p) => Monoid (Par1 p) where
  mempty = Par1 mempty

instance (Semigroup (f p)) => Semigroup (Rec1 f p) where
  Rec1 left <> Rec1 right = Rec1 (left <> right)

instance (Monoid (f p)) => Monoid (Rec1 f p) where
  mempty = Rec1 mempty

instance (Semigroup c) => Semigroup (K1 i c p) where
  K1 left <> K1 right = K1 (left <> right)

instance (Monoid c) => Monoid (K1 i c p) where
  mempty = K1 mempty

instance (Semigroup (f p)) => Semigroup (M1 i c f p) where
  M1 left <> M1 right = M1 (left <> right)

instance (Monoid (f p)) => Monoid (M1 i c f p) where
  mempty = M1 mempty

instance (Semigroup (f p), Semigroup (g p)) => Semigroup ((f :*: g) p) where
  (leftA :*: leftB) <> (rightA :*: rightB) = (leftA <> rightA) :*: (leftB <> rightB)

instance (Monoid (f p), Monoid (g p)) => Monoid ((f :*: g) p) where
  mempty = mempty :*: mempty

instance (Semigroup (f (g p))) => Semigroup ((f :.: g) p) where
  Comp1 left <> Comp1 right = Comp1 (left <> right)

instance (Monoid (f (g p))) => Monoid ((f :.: g) p) where
  mempty = Comp1 mempty
