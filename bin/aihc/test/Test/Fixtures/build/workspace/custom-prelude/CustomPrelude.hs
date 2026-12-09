-- | A Prelude that a package reexports with the name Prelude, as the
-- package rerebase does.
module CustomPrelude (module Exports) where

import CustomPrelude.Seven as Exports
import Prelude as Exports
