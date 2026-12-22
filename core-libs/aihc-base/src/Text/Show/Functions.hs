-- | An orphan 'Show' instance for functions.
--
-- Import this module only for its instance.
module Text.Show.Functions () where

import GHC.Internal.Show (Show (..), showString)

-- | Show each function as @\<function\>@.
instance Show (a -> b) where
  showsPrec _ _ = showString "<function>"
