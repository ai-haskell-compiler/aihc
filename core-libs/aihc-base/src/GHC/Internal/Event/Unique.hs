-- | The unique number of a registration of the event manager.
--
-- This module has the name and the place of the module in GHC's
-- @ghc-internal@. A Template Haskell splice can name the type with
-- @mkNameG_tc "ghc-internal" "GHC.Internal.Event.Unique" "Unique"@, as
-- @text-show@ does.
module GHC.Internal.Event.Unique
  ( Unique (..),
  )
where

import Prelude (Eq, Int, Ord, Show)

-- | A unique number of the event manager.
newtype Unique = Unique {asInt :: Int}
  deriving (Eq, Ord, Show)
