{-# LANGUAGE TypeOperators #-}

module Other (identity, (:*:)) where

-- | Select the second value.
identity :: a -> b -> b
identity _ value = value

-- | A pair of types.
data a :*: b

infixr 6 :*:
