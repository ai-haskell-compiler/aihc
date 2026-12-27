{-# LANGUAGE AllowAmbiguousTypes, DataKinds, FlexibleContexts, FlexibleInstances, GADTs, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, TypeApplications, TypeFamilies, TypeOperators #-}

-- | In @g@, the two givens show that @f@ is @Maybe@ and that the kind of
-- its argument is @Type@. The dictionary for @C f@ is used for @C Maybe@.
-- In @h@, the kinds of @a@ and @b@ are two applications of a type family,
-- and only the proof of the given shows that they are equal.
module Main where

import Data.Kind (Type)
import Data.Type.Equality

data P (f :: k) = P

class C (f :: k) where
  c :: P f -> String

g :: forall k1 k2 (f :: k1 -> Type) (g :: k2 -> Type) (a :: k1) (b :: k2). (C f) => (f a :~: g b) -> (g b :~: Maybe Int) -> P f -> P g -> String
g Refl Refl _ _ = c (P :: P Maybe)

type family G (x :: Type) :: Type

type instance G Int = Type

type instance G Bool = Type

data D (b :: k) where
  D :: (C b) => D b

h :: forall x y (a :: G x) (b :: G y). (a :~~: b) -> D b -> P a -> String
h HRefl D p = c p

instance C Maybe where
  c _ = "maybe"

instance C Int where
  c _ = "int"

main :: IO ()
main = do
  putStrLn (g Refl Refl (P :: P Maybe) P)
  putStrLn (h @Int @Bool @Int @Int HRefl D P)
