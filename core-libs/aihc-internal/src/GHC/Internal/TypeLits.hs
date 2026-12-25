{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoStarIsType #-}

-- | Type-level literals.
--
-- GHC declares these in @GHC.Internal.TypeLits@ and re-exports them here.
-- @aihc-internal@ depends on @aihc-base@ rather than the other way round,
-- so the declarations live here and the internal module re-exports them.
--
-- The functions @natVal@, @fromSNat@, and @withSomeSNat@ of this module use
-- 'Integer', as in GHC. Those of "GHC.TypeNats" use 'Natural'.
module GHC.Internal.TypeLits
  ( Nat,
    Symbol,
    KnownNat,
    natSing,
    natVal,
    natVal',
    sameNat,
    SNat,
    pattern SNat,
    fromSNat,
    withSomeSNat,
    withKnownNat,
    SomeNat (..),
    someNatVal,
    KnownSymbol,
    symbolSing,
    symbolVal,
    symbolVal',
    sameSymbol,
    SSymbol,
    pattern SSymbol,
    fromSSymbol,
    withSomeSSymbol,
    withKnownSymbol,
    SomeSymbol (..),
    someSymbolVal,
    KnownChar,
    charSing,
    charVal,
    charVal',
    sameChar,
    SChar,
    pattern SChar,
    fromSChar,
    withSomeSChar,
    withKnownChar,
    SomeChar (..),
    someCharVal,
    Natural,
    AppendSymbol,
    ConsSymbol,
    UnconsSymbol,
    CmpChar,
    CmpSymbol,
    CharToNat,
    NatToChar,
    TypeError,
    ErrorMessage (..),
    type (<=),
    type (<=?),
    OrderingI (..),
    cmpNat,
    cmpSymbol,
    cmpChar,
    CmpNat,
    type (+),
    type (-),
    type (*),
    type (^),
    Div,
    Mod,
    Log2,
  )
where

import Data.Proxy (Proxy (..))
import Data.Type.Equality (TestEquality (..), (:~:) (..))
import GHC.Internal.Data.Type.Ord (OrderingI (..), type (<=), type (<=?))
import GHC.Internal.Base (Maybe (..), (.))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.OrderingI (unsafeOrderingI)
import GHC.Internal.Real (Integral (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Magic.Dict (withDict)
import GHC.Internal.Bignum.Integer (Integer)
import GHC.Internal.Bignum.Natural (Natural)
import GHC.Prim (Proxy#)
import GHC.Prim.Natural (naturalFromInteger#)
import GHC.Internal.Real (toInteger)
import GHC.Internal.TypeError (ErrorMessage (..), TypeError)
import GHC.Internal.TypeNats (CmpNat, Div, KnownNat, cmpNat, Log2, Mod, Nat, SNat, SomeNat (..), natSing, sameNat, withKnownNat, pattern SNat, type (*), type (+), type (-), type (^))
import GHC.Internal.TypeNats qualified as Nats
import GHC.Types (Any, Char, Constraint, Ordering, Symbol, Type)
import GHC.Internal.Unsafe.Coerce (unsafeCoerce)

-- | The value of a known type-level natural, as an 'Integer'.
natVal :: forall n proxy. (KnownNat n) => proxy n -> Integer
natVal proxy = toInteger (Nats.natVal proxy)

-- | The value of a known type-level natural, through an unlifted proxy.
natVal' :: forall n. (KnownNat n) => Proxy# n -> Integer
natVal' proxy = toInteger (Nats.natVal' proxy)

-- | The value that a singleton is for, as an 'Integer'.
fromSNat :: SNat n -> Integer
fromSNat singleton = toInteger (Nats.fromSNat singleton)

-- | Supply a singleton for a runtime integer.
-- A negative number gives 'Nothing'.
withSomeSNat :: Integer -> (forall n. Maybe (SNat n) -> r) -> r
withSomeSNat value continuation =
  case value < 0 of
    True -> continuation Nothing
    False -> Nats.withSomeSNat (naturalFromInteger# value) (\singleton -> continuation (Just singleton))

-- | A type-level symbol whose value is known.
--
-- GHC gives the method the name @symbolSing@ and the type @SSymbol s@.
-- Here the method is the value itself, for the same reason as in
-- 'KnownNat'. The function 'symbolSing' gives the singleton.
type KnownSymbol :: Symbol -> Constraint
class KnownSymbol s where
  knownSymbolValue :: [Char]

-- | The singleton for a known type-level symbol.
symbolSing :: forall s. (KnownSymbol s) => SSymbol s
symbolSing = UnsafeSSymbol (knownSymbolValue @s)

-- | The value of a known type-level symbol.
symbolVal :: forall s proxy. (KnownSymbol s) => proxy s -> [Char]
symbolVal _ = knownSymbolValue @s

-- | The value of a known type-level symbol, through an unlifted proxy.
symbolVal' :: forall s. (KnownSymbol s) => Proxy# s -> [Char]
symbolVal' _ = knownSymbolValue @s

-- | Prove type equality when the symbols are equal.
sameSymbol :: forall a b proxy1 proxy2. (KnownSymbol a, KnownSymbol b) => proxy1 a -> proxy2 b -> Maybe (a :~: b)
sameSymbol left right =
  case symbolVal left == symbolVal right of
    True -> Just (unsafeCoerce (Refl :: a :~: a))
    False -> Nothing

-- | Compare two type-level symbols. The result proves the ordering.
cmpSymbol :: forall a b proxy1 proxy2. (KnownSymbol a, KnownSymbol b) => proxy1 a -> proxy2 b -> OrderingI a b
cmpSymbol left right = unsafeOrderingI (compare (symbolVal left) (symbolVal right))

-- | A singleton for a known type-level symbol.
type SSymbol :: Symbol -> Type
newtype SSymbol s = UnsafeSSymbol [Char]

-- | Match a singleton and get its dictionary, or build a singleton from a
-- dictionary.
pattern SSymbol :: forall s. () => (KnownSymbol s) => SSymbol s
pattern SSymbol <- (knownSymbolInstance -> KnownSymbolInstance)
  where
    SSymbol = symbolSing

{-# COMPLETE SSymbol #-}

-- | The evidence that the pattern 'SSymbol' gives.
data KnownSymbolInstance (s :: Symbol) where
  KnownSymbolInstance :: (KnownSymbol s) => KnownSymbolInstance s

knownSymbolInstance :: SSymbol s -> KnownSymbolInstance s
knownSymbolInstance singleton = withKnownSymbol singleton KnownSymbolInstance

-- | The value a singleton stands for.
fromSSymbol :: SSymbol s -> [Char]
fromSSymbol (UnsafeSSymbol value) = value

instance Eq (SSymbol a) where
  left == right = fromSSymbol left == fromSSymbol right

instance Ord (SSymbol a) where
  compare left right = compare (fromSSymbol left) (fromSSymbol right)

-- | GHC shows a singleton with a visible type application.
instance Show (SSymbol a) where
  showsPrec precedence singleton =
    showParen (precedence > 10) (showString "SSymbol @" . showsPrec 11 (fromSSymbol singleton))

-- | Equal values give equal type indices.
instance TestEquality SSymbol where
  testEquality left right =
    case fromSSymbol left == fromSSymbol right of
      True -> Just (unsafeCoerce Refl)
      False -> Nothing

-- | Supply a singleton for a runtime symbol.
-- Keep the type index private to each call.
{-# NOINLINE withSomeSSymbol #-}
withSomeSSymbol :: [Char] -> (forall s. SSymbol s -> r) -> r
withSomeSSymbol value continuation = continuation (UnsafeSSymbol value :: SSymbol Any)

-- | Give a runtime natural number its type index and dictionary.
-- A negative number gives 'Nothing'.
someNatVal :: Integer -> Maybe SomeNat
someNatVal value =
  case value < 0 of
    True -> Nothing
    False -> Just (Nats.someNatVal (naturalFromInteger# value))

-- | A symbol with its type index and dictionary.
data SomeSymbol where
  SomeSymbol :: (KnownSymbol s) => Proxy s -> SomeSymbol

-- | Give a runtime symbol its type index and dictionary.
someSymbolVal :: [Char] -> SomeSymbol
someSymbolVal value =
  withSomeSSymbol
    value
    ( \(singleton :: SSymbol s) ->
        withKnownSymbol singleton (SomeSymbol (Proxy :: Proxy s))
    )

-- | Supply the dictionary for a singleton symbol.
withKnownSymbol :: forall s r. SSymbol s -> ((KnownSymbol s) => r) -> r
withKnownSymbol (UnsafeSSymbol value) = withDict @(KnownSymbol s) value

-- | A type-level character whose value is known.
--
-- GHC gives the method the name @charSing@ and the type @SChar c@. Here
-- the method is the value itself, for the same reason as in 'KnownNat'.
-- The function 'charSing' gives the singleton.
type KnownChar :: Char -> Constraint
class KnownChar c where
  knownCharValue :: Char

-- | The singleton for a known type-level character.
charSing :: forall c. (KnownChar c) => SChar c
charSing = UnsafeSChar (knownCharValue @c)

-- | The value of a known type-level character.
charVal :: forall c proxy. (KnownChar c) => proxy c -> Char
charVal _ = knownCharValue @c

-- | The value of a known type-level character, through an unlifted proxy.
charVal' :: forall c. (KnownChar c) => Proxy# c -> Char
charVal' _ = knownCharValue @c

-- | Prove type equality when the characters are equal.
sameChar :: forall a b proxy1 proxy2. (KnownChar a, KnownChar b) => proxy1 a -> proxy2 b -> Maybe (a :~: b)
sameChar left right =
  case charVal left == charVal right of
    True -> Just (unsafeCoerce (Refl :: a :~: a))
    False -> Nothing

-- | Compare two type-level characters. The result proves the ordering.
cmpChar :: forall a b proxy1 proxy2. (KnownChar a, KnownChar b) => proxy1 a -> proxy2 b -> OrderingI a b
cmpChar left right = unsafeOrderingI (compare (charVal left) (charVal right))

-- | A singleton for a known type-level character.
type SChar :: Char -> Type
newtype SChar c = UnsafeSChar Char

-- | Match a singleton and get its dictionary, or build a singleton from a
-- dictionary.
pattern SChar :: forall c. () => (KnownChar c) => SChar c
pattern SChar <- (knownCharInstance -> KnownCharInstance)
  where
    SChar = charSing

{-# COMPLETE SChar #-}

-- | The evidence that the pattern 'SChar' gives.
data KnownCharInstance (c :: Char) where
  KnownCharInstance :: (KnownChar c) => KnownCharInstance c

knownCharInstance :: SChar c -> KnownCharInstance c
knownCharInstance singleton = withKnownChar singleton KnownCharInstance

-- | Supply a singleton for a runtime character.
-- Keep the type index private to each call.
{-# NOINLINE withSomeSChar #-}
withSomeSChar :: Char -> (forall c. SChar c -> r) -> r
withSomeSChar value continuation = continuation (UnsafeSChar value :: SChar Any)

-- | The value a singleton stands for.
fromSChar :: SChar c -> Char
fromSChar (UnsafeSChar value) = value

instance Eq (SChar a) where
  left == right = fromSChar left == fromSChar right

instance Ord (SChar a) where
  compare left right = compare (fromSChar left) (fromSChar right)

-- | GHC shows a singleton with a visible type application.
instance Show (SChar a) where
  showsPrec precedence singleton =
    showParen (precedence > 10) (showString "SChar @" . showsPrec 11 (fromSChar singleton))

-- | Equal values give equal type indices.
instance TestEquality SChar where
  testEquality left right =
    case fromSChar left == fromSChar right of
      True -> Just (unsafeCoerce Refl)
      False -> Nothing

-- | Supply the dictionary for a singleton character.
withKnownChar :: forall c r. SChar c -> ((KnownChar c) => r) -> r
withKnownChar (UnsafeSChar value) = withDict @(KnownChar c) value

-- | A character with its type index and dictionary.
data SomeChar where
  SomeChar :: (KnownChar c) => Proxy c -> SomeChar

-- | Give a runtime character its type index and dictionary.
someCharVal :: Char -> SomeChar
someCharVal value =
  withSomeSChar
    value
    ( \(singleton :: SChar c) ->
        withKnownChar singleton (SomeChar (Proxy :: Proxy c))
    )

-- | Join two symbols. The compiler computes the result for two literals.
-- It also reduces if one argument is the empty symbol.
type AppendSymbol :: Symbol -> Symbol -> Symbol
type family AppendSymbol a b

-- | Put a character in front of a symbol.
type ConsSymbol :: Char -> Symbol -> Symbol
type family ConsSymbol a b

-- | The first character and the rest of a symbol, or 'Nothing' for the
-- empty symbol. GHC computes this family itself. Here the compiler
-- computes the two parts, and the equations give the result.
type UnconsSymbol :: Symbol -> Maybe (Char, Symbol)
type family UnconsSymbol s where
  UnconsSymbol "" = 'Nothing
  UnconsSymbol s = 'Just '(UnconsSymbolHead s, UnconsSymbolTail s)

-- | The first character of a symbol that is not empty. Not exported.
type UnconsSymbolHead :: Symbol -> Char
type family UnconsSymbolHead s

-- | A symbol without its first character. Not exported.
type UnconsSymbolTail :: Symbol -> Symbol
type family UnconsSymbolTail s

-- | Compare two symbols as text. The result is a promoted 'Ordering'.
-- The compiler computes it for two literals. Otherwise it is stuck.
type CmpSymbol :: Symbol -> Symbol -> Ordering
type family CmpSymbol a b

-- | Compare two characters by code point. The result is a promoted 'Ordering'.
-- The compiler computes it for two literals. Otherwise it is stuck.
type CmpChar :: Char -> Char -> Ordering
type family CmpChar a b

-- | The code point of a character literal, as a natural number.
-- The compiler computes it for a literal. Otherwise it is stuck.
type CharToNat :: Char -> Nat
type family CharToNat c

-- | The character with a given code point.
-- The compiler computes it for a literal that is not more than 0x10FFFF.
-- Otherwise it is stuck.
type NatToChar :: Nat -> Char
type family NatToChar n
