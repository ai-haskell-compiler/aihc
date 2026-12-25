-- | Functions on functions.
module GHC.Internal.Data.Function
  ( id,
    const,
    (.),
    flip,
    ($),
    (&),
    on,
    fix,
    applyWhen,
  )
where

import GHC.Internal.Base (const, flip, id, ($), (.))
import GHC.Internal.Data.Bool (Bool (..))

-- | Apply a function to a value.
-- This is '$' with the arguments in the other order.
(&) :: a -> (a -> b) -> b
value & function = function value

infixl 1 &

-- | Apply the projection to both arguments and combine the results.
-- For example, @(==) \`on\` fst@ compares the first parts of two pairs.
on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on combine project left right = combine (project left) (project right)

infixl 0 `on`

-- | Find the fixed point of a function.
-- The function gets its own result as its argument.
-- If the function is strict in its argument, the result is undefined.
fix :: (a -> a) -> a
fix function = let result = function result in result

-- | Apply the function if the condition is 'True'.
-- If the condition is 'False', return the value unchanged.
applyWhen :: Bool -> (a -> a) -> a -> a
applyWhen True function value = function value
applyWhen False _ value = value
