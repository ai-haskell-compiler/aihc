{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Applicative functors and the types that use them.
module Control.Applicative
  ( Applicative (..),
    Alternative (..),
    Const (..),
    WrappedMonad (WrapMonad, unwrapMonad),
    WrappedArrow (WrapArrow, unwrapArrow),
    ZipList (..),
    asum,
    liftA,
    liftA3,
    optional,
    (<$>),
    (<$),
    (<**>),
  )
where

import Control.Arrow (Arrow (..), ArrowPlus (..), ArrowZero (..), (&&&), (>>>))
import GHC.Generics
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Types (Symbol)
import GHC.Internal.Base (Alternative (..), Applicative (..), Functor (..), Maybe (..), Monad (..), MonadPlus (..), const, liftA, liftA3, (<$), (<$>), (<**>))
import GHC.Internal.Data.Foldable (asum)
import GHC.Internal.Data.Functor.Const (Const (..))
import GHC.Internal.Functor.ZipList (ZipList (..))

-- | One occurrence of the action, or none.
optional :: (Alternative f) => f a -> f (Maybe a)
optional action = fmap Just action <|> pure Nothing

-- | Any 'Monad' can be made an 'Applicative' by sequencing its actions.
newtype WrappedMonad m a = WrapMonad {unwrapMonad :: m a}

instance (Monad m) => Functor (WrappedMonad m) where
  fmap f (WrapMonad action) = WrapMonad (action >>= \value -> return (f value))

instance (Monad m) => Applicative (WrappedMonad m) where
  pure value = WrapMonad (return value)
  WrapMonad functions <*> WrapMonad values =
    WrapMonad (functions >>= \function -> values >>= \value -> return (function value))

instance (Monad m) => Monad (WrappedMonad m) where
  WrapMonad action >>= f = WrapMonad (action >>= \value -> unwrapMonad (f value))

-- | Any 'Arrow' gives rise to an 'Applicative' in its output.
newtype WrappedArrow a b c = WrapArrow {unwrapArrow :: a b c}

instance (Arrow a) => Functor (WrappedArrow a b) where
  fmap f (WrapArrow arrow) = WrapArrow (arrow >>> arr f)

instance (Arrow a) => Applicative (WrappedArrow a b) where
  pure value = WrapArrow (arr (const value))
  WrapArrow functions <*> WrapArrow values =
    WrapArrow ((functions &&& values) >>> arr (\(function, value) -> function value))

instance (ArrowZero a, ArrowPlus a) => Alternative (WrappedArrow a b) where
  empty = WrapArrow zeroArrow
  WrapArrow left <|> WrapArrow right = WrapArrow (left <+> right)

-- GHC declares this instance beside 'WrappedMonad'. 'Control.Applicative'
-- cannot import this module, so it lives beside 'MonadPlus'.
instance (MonadPlus m) => Alternative (WrappedMonad m) where
  empty = WrapMonad mzero
  WrapMonad left <|> WrapMonad right = WrapMonad (left `mplus` right)

instance (MonadPlus m) => MonadPlus (WrappedMonad m)

-- The same type synonyms as in "GHC.Generics", for the instances below.
type MetaField (n :: Symbol) = ('MetaSel ('Just n) 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta)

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
