-- | The key of a registration of the event manager.
--
-- This module has the name and the place of the module in GHC's
-- @ghc-internal@. A Template Haskell splice can name the type with
-- @mkNameG_tc "ghc-internal" "GHC.Internal.Event.Manager" "FdKey"@, as
-- @text-show@ does.
module GHC.Internal.Event.Manager
  ( FdKey (..),
  )
where

import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Event.Unique (Unique)
import GHC.Internal.Show (Show (..))
import GHC.Internal.System.Posix.Types (Fd)

-- | The key of a descriptor registration.
data FdKey = FdKey
  { keyFd :: Fd,
    keyUnique :: Unique
  }
  deriving (Eq, Show)
