-- | The 'Bool' type and functions on it.
module GHC.Internal.Data.Bool
  ( Bool (False, True),
    (&&),
    not,
    otherwise,
    (||),
    bool,
  )
where

import GHC.Classes (not, (&&), (||))
import GHC.Internal.Base (otherwise)
import GHC.Types (Bool (..))

-- | Select one of two values with a 'Bool'.
-- @bool f t b@ returns @f@ if @b@ is 'False' and @t@ if @b@ is 'True'.
-- The function does not evaluate the value it does not select.
bool :: a -> a -> Bool -> a
bool false _ False = false
bool _ true True = true
