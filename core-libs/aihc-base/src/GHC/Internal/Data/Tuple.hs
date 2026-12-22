-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.Tuple
  ( Solo (MkSolo, Solo),
    getSolo,
    fst,
    snd,
    curry,
    uncurry,
    swap,
  )
where

import GHC.Tuple (Solo (MkSolo, Solo), getSolo)

-- | Return the first component of a pair.
fst :: (a, b) -> a
fst (left, _) = left

-- | Return the second component of a pair.
snd :: (a, b) -> b
snd (_, right) = right

-- | Change a function on pairs into a function with two arguments.
curry :: ((a, b) -> c) -> a -> b -> c
curry function left right = function (left, right)

-- | Change a function with two arguments into a function on pairs.
-- As in GHC, it does not evaluate the pair until the function needs a field.
uncurry :: (a -> b -> c) -> (a, b) -> c
uncurry function pair = function (fst pair) (snd pair)

-- | Swap the two parts of a pair.
swap :: (a, b) -> (b, a)
swap (left, right) = (right, left)
