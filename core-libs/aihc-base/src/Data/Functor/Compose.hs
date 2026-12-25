{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | The composition of two functors.
module Data.Functor.Compose
  ( Compose (..),
  )
where

import Data.Data
import Data.Foldable (Foldable (..))
import Data.Functor.Classes (Eq1 (..), Ord1 (..), Read1 (..), Show1 (..))
import Data.Monoid (Monoid (..))
import Data.Traversable (Traversable (..))
import Data.Type.Equality (TestEquality (..), (:~:) (..))
import GHC.Float (Floating (..), RealFloat (..))
import GHC.Generics hiding (Prefix)
import GHC.Internal.Base (Alternative (..), Applicative (..), Functor (..), Maybe (..))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), (.))
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), String, ($), (.))
import GHC.Internal.Base (Maybe (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Data.Semigroup.Internal (Semigroup (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (Fractional (..), Integral (..), Real (..), RealFrac (..))
import GHC.Internal.Real (Integral (..))
import GHC.Internal.Show (Show (..))
import GHC.Internal.Show (Show (..), showParen, showString)
import GHC.Internal.Text.Read (lex, readParen)
import GHC.Prim.Read (ReadS)
import GHC.Types (Type)

-- | The composition of two functors.
-- 'fmap' maps over both layers.
-- Use 'getCompose' to get the nested value.
newtype Compose (f :: k -> Type) (g :: l -> k) (a :: l) = Compose {getCompose :: f (g a)}
  deriving newtype
    ( Eq,
      Ord,
      Bounded,
      Enum,
      Monoid,
      Num,
      Real,
      Integral,
      Fractional,
      RealFrac,
      Floating,
      RealFloat
    )

infixr 9 `Compose`

instance (Eq1 f, Eq1 g) => Eq1 (Compose f g) where
  liftEq eq (Compose left) (Compose right) = liftEq (liftEq eq) left right

instance (Ord1 f, Ord1 g) => Ord1 (Compose f g) where
  liftCompare comp (Compose left) (Compose right) = liftCompare (liftCompare comp) left right

instance (Read (f (g a))) => Read (Compose f g a) where
  readsPrec precedence = readParen (precedence > 10) readCompose

instance (Show (f (g a))) => Show (Compose f g a) where
  showsPrec precedence (Compose value) =
    showParen (precedence > 10) (showString "Compose " . showsPrec 11 value)

instance (Functor f, Functor g) => Functor (Compose f g) where
  fmap f (Compose value) = Compose (fmap (fmap f) value)

instance (Foldable f, Foldable g) => Foldable (Compose f g) where
  foldMap f (Compose value) = foldMap (foldMap f) value
  foldr f initial (Compose value) = foldr (foldComposeRight f) initial value
  foldl f initial (Compose value) = foldl (foldl f) initial value

instance (Traversable f, Traversable g) => Traversable (Compose f g) where
  traverse f (Compose value) = fmap Compose (traverse (traverse f) value)

instance (Applicative f, Applicative g) => Applicative (Compose f g) where
  pure value = Compose (pure (pure value))
  Compose functions <*> Compose values = Compose (fmap (<*>) functions <*> values)

instance (Alternative f, Applicative g) => Alternative (Compose f g) where
  empty = Compose empty
  Compose left <|> Compose right = Compose (left <|> right)
  some (Compose value) = Compose (fmap sequenceA (some value))
  many (Compose value) = Compose (fmap sequenceA (many value))

-- | If @g x@ and @g y@ are equal, then @x@ and @y@ are equal, because @g@ is
-- generative.
instance (TestEquality f) => TestEquality (Compose f g) where
  testEquality (Compose left) (Compose right) =
    case testEquality left right of
      Just Refl -> Just Refl
      Nothing -> Nothing

instance (Semigroup (f (g a))) => Semigroup (Compose f g a) where
  Compose left <> Compose right = Compose (left <> right)

readCompose :: (Read (f (g a))) => ReadS (Compose f g a)
readCompose input =
  case lex input of
    (constructor, afterConstructor) : _ ->
      case constructor == "Compose" of
        True -> wrapComposeReads (readsPrec 11 afterConstructor)
        False -> []
    [] -> []

wrapComposeReads :: [(f (g a), String)] -> [(Compose f g a, String)]
wrapComposeReads [] = []
wrapComposeReads ((value, rest) : results) = (Compose value, rest) : wrapComposeReads results

foldComposeRight :: (Foldable g) => (a -> b -> b) -> g a -> b -> b
foldComposeRight f inner rest = foldr f rest inner

instance (Show1 f, Show1 g) => Show1 (Compose f g) where
  liftShowsPrec sp sl precedence (Compose value) =
    showParen
      (precedence > 10)
      (showString "Compose " . liftShowsPrec (liftShowsPrec sp sl) (liftShowList sp sl) 11 value)

instance (Read1 f, Read1 g) => Read1 (Compose f g) where
  liftReadsPrec rp rl precedence = readParen (precedence > 10) $ \input ->
    [(Compose value, rest) | (name, afterName) <- lex input, name == "Compose", (value, rest) <- liftReadsPrec (liftReadsPrec rp rl) (liftReadList rp rl) 11 afterName]

instance Generic (Compose f g a) where
  type
    Rep (Compose f g a) =
      D1
        ('MetaData "Compose" "Data.Functor.Compose" "base" 'True :: Meta)
        (C1 ('MetaCons "Compose" 'PrefixI 'True :: Meta) (S1 ('MetaSel ('Just "getCompose") 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (Rec0 (f (g a)))))
  from (Compose x) = M1 (M1 (M1 (K1 x)))
  to r = Compose (unK1 (unM1 (unM1 (unM1 r))))

-- | As in GHC, the outer functor has the kind @Type -> Type@, because the
-- representation maps 'Rec1' over it.
instance (Functor f) => Generic1 (Compose (f :: Type -> Type) g) where
  type
    Rep1 (Compose f g) =
      D1
        ('MetaData "Compose" "Data.Functor.Compose" "base" 'True :: Meta)
        (C1 ('MetaCons "Compose" 'PrefixI 'True :: Meta) (S1 ('MetaSel ('Just "getCompose") 'NoSourceUnpackedness 'NoSourceStrictness 'DecidedLazy :: Meta) (f :.: Rec1 g)))
  from1 (Compose x) = M1 (M1 (M1 (Comp1 (fmap Rec1 x))))
  to1 r = Compose (fmap unRec1 (unComp1 (unM1 (unM1 (unM1 r)))))


instance forall k l (f :: k -> Type) (g :: l -> k) (a :: l). (Typeable k, Typeable l, Typeable f, Typeable g, Typeable a, Data (f (g a))) => Data (Compose f g a) where
  gfoldl k z (Compose x) = z Compose `k` x
  gunfold k z _ = k (z Compose)
  toConstr _ = composeConstr
  dataTypeOf _ = composeDataType

composeConstr :: Constr
composeConstr = mkConstr composeDataType "Compose" ["getCompose"] Prefix

composeDataType :: DataType
composeDataType = mkDataType "Data.Functor.Compose.Compose" [composeConstr]
