{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TypeOperators #-}

-- | A class of types that have an identity and a composition.
module GHC.Internal.Control.Category
  ( Category (..),
    (<<<),
    (>>>),
  )
where

import Data.Coerce (coerce)
import Data.Kind (Type)
import Data.Type.Equality ((:~:) (..), (:~~:) (..))
import GHC.Internal.Data.Type.Coercion (Coercion (..))

-- | A class of types that have an identity and an associative composition.
-- The type @cat a b@ is a morphism from @a@ to @b@.
class Category (cat :: k -> k -> Type) where
  -- | The identity morphism.
  -- Composition with it leaves a morphism unchanged.
  id :: cat a a
  -- | Compose two morphisms.
  -- The right argument comes first.
  (.) :: cat b c -> cat a b -> cat a c

infixr 9 .

instance Category (->) where
  id x = x
  (f . g) x = f (g x)

instance Category (:~:) where
  id = Refl
  Refl . Refl = Refl

instance Category (:~~:) where
  id = HRefl
  HRefl . HRefl = HRefl

instance Category Coercion where
  id = Coercion
  (.) Coercion = coerce

-- | Compose two morphisms from right to left.
-- This is '(.)'.
(<<<) :: (Category cat) => cat b c -> cat a b -> cat a c
(<<<) = (.)

infixr 1 <<<

-- | Compose two morphisms from left to right.
-- The left argument comes first.
(>>>) :: (Category cat) => cat a b -> cat b c -> cat a c
(>>>) inner outer = outer . inner

infixr 1 >>>
