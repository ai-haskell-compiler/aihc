{-# LANGUAGE DeriveLift #-}

-- | Types with strict fields that the module exports without their
-- constructors. The derived Lift instances name the constructors. Thus,
-- the code that a splice makes in "Main" calls the constructor wrappers of
-- this module, and the wrappers must be public.
module Abstract (Pair, pairSum, lifted, Choice, choice) where

import Language.Haskell.TH.Syntax (Code, Lift (..), Q)

data Pair = Pair !Int !Int
  deriving (Lift)

pairSum :: Pair -> Int
pairSum (Pair left right) = left + right

lifted :: Code Q Pair
lifted = liftTyped (Pair 2 3)

data Choice = First !Int | Second
  deriving (Lift, Show)

choice :: Code Q Choice
choice = liftTyped (First 4)
