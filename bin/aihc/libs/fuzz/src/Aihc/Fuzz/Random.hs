-- | The random numbers of the fuzzer.
--
-- Each number comes from a seed and nothing else. Thus a run with the same
-- seed makes the same inputs on each host. The generator is SplitMix64.
module Aihc.Fuzz.Random
  ( Seed,
    childSeed,
    Draw,
    runDraw,
    below,
    between,
    chance,
    oneOf,
  )
where

import Control.Monad.Trans.State.Strict (State, evalState, state)
import Data.Bits (shiftR, xor)
import Data.Word (Word64)

type Seed = Word64

-- | The seed of a part of the work. Parts with different numbers get
-- sequences that do not depend on each other. Thus the parts can run in
-- any order and at the same time.
childSeed :: Seed -> Int -> Seed
childSeed seed number = mix (mix seed + golden * (fromIntegral number + 1))

-- | A computation that draws random numbers.
type Draw = State Word64

runDraw :: Seed -> Draw a -> a
runDraw seed draw = evalState draw seed

next :: Draw Word64
next = state $ \old -> let new = old + golden in (mix new, new)

-- | A number from 0 to the limit minus one. The limit must be positive. The
-- remainder prefers small numbers, but for the limits of the fuzzer the
-- difference is less than one in 2^40.
below :: Int -> Draw Int
below limit = (\word -> fromIntegral (word `rem` fromIntegral limit)) <$> next

-- | A number from the first number to the second number.
between :: Int -> Int -> Draw Int
between low high = (low +) <$> below (high - low + 1)

-- | True in the given number of cases out of 100.
chance :: Int -> Draw Bool
chance percent = (< percent) <$> below 100

-- | One element of a list that is not empty.
oneOf :: [a] -> Draw a
oneOf values = (values !!) <$> below (length values)

golden :: Word64
golden = 0x9e3779b97f4a7c15

mix :: Word64 -> Word64
mix word0 = word2 `xor` (word2 `shiftR` 31)
  where
    word1 = (word0 `xor` (word0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
    word2 = (word1 `xor` (word1 `shiftR` 27)) * 0x94d049bb133111eb
