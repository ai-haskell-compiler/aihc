-- | A module of the program that "Main" does not import. The splices of
-- "Main" name its constructors and its class through "Helper".
module Tone (Tone (..), Label (..), Loud (..)) where

data Tone = Warm | Cold

class Label a where
  label :: a -> String

-- | "Helper" exports this class without its methods.
class Loud a where
  hushed :: a -> Int
  loud :: a -> Int
  loud value = 2 * hushed value
