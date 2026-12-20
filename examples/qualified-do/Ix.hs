-- | An indexed state monad. Each step can change the type of the state.
-- The Monad class cannot give this type, because its bind keeps one type
-- for the state. Thus, this module exports its own bind, and a qualified
-- do block uses it.
module Ix (Ix, run, get, put, modify, (>>=), (>>), return) where

import Prelude ()

-- | A step from a state of type @i@ to a state of type @j@ with a result
-- of type @a@.
newtype Ix i j a = Ix (i -> (a, j))

run :: Ix i j a -> i -> (a, j)
run (Ix step) = step

get :: Ix i i i
get = Ix (\state -> (state, state))

put :: j -> Ix i j ()
put state = Ix (\_ -> ((), state))

modify :: (i -> j) -> Ix i j ()
modify change = Ix (\state -> ((), change state))

(>>=) :: Ix i j a -> (a -> Ix j k b) -> Ix i k b
Ix step >>= next =
  Ix
    ( \state ->
        let (value, state') = step state
         in run (next value) state'
    )

(>>) :: Ix i j a -> Ix j k b -> Ix i k b
first >> second = first >>= \_ -> second

return :: a -> Ix i i a
return value = Ix (\state -> (value, state))
