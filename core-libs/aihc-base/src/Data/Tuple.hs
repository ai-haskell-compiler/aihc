-- | Functions on pairs and on 'Solo'.
module Data.Tuple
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
import Prelude (curry, fst, snd, uncurry)

-- | Swap the two parts of a pair.
swap :: (a, b) -> (b, a)
swap (left, right) = (right, left)
