{-# LANGUAGE FlexibleContexts, FlexibleInstances, GADTs, KindSignatures, PolyKinds, RankNTypes, ScopedTypeVariables, TypeOperators #-}

-- | The two givens show that @f@ is @Maybe@ and that the kind of its
-- argument is @Type@. The dictionary for @C f@ is used for @C Maybe@.
-- The module exports @g@, so the code of @g@ stays.
module Main where

import Data.Kind (Type)
import Data.Type.Equality

data P (f :: k) = P

class C (f :: k) where
  c :: P f -> String

g :: forall k1 k2 (f :: k1 -> Type) (g :: k2 -> Type) (a :: k1) (b :: k2). (C f) => (f a :~: g b) -> (g b :~: Maybe Int) -> P f -> P g -> String
g Refl Refl _ _ = c (P :: P Maybe)

instance C Maybe where
  c _ = "maybe"

main :: IO ()
main = putStrLn (g Refl Refl (P :: P Maybe) P)
