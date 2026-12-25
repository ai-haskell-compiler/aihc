-- | The I/O events of the event manager.
--
-- This module has the name and the place of the module in GHC's
-- @ghc-internal@. A Template Haskell splice can name its values with
-- @mkNameG_v "ghc-internal" "GHC.Internal.Event.Internal.Types"@, as
-- @text-show@ does.
module GHC.Internal.Event.Internal.Types
  ( Event,
    evtRead,
    evtWrite,
    evtClose,
    eventIs,
    Lifetime (..),
  )
where

import GHC.Internal.Integer (Integer)
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bits ((.&.), (.|.))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Show (Show (..))

-- | A set of I/O events. Each bit is one event.
newtype Event = Event Int
  deriving (Eq)

instance Semigroup Event where
  Event left <> Event right = Event (left .|. right)

instance Monoid Event where
  mempty = Event 0

-- | The descriptor is ready to read.
evtRead :: Event
evtRead = Event 1

-- | The descriptor is ready to write.
evtWrite :: Event
evtWrite = Event 2

-- | The descriptor was closed.
evtClose :: Event
evtClose = Event 4

-- | Whether the first set of events has an event of the second set.
eventIs :: Event -> Event -> Bool
eventIs (Event left) (Event right) = left .&. right /= 0

-- | The number of times that a registration can fire.
data Lifetime = OneShot | MultiShot
  deriving (Eq, Show)
