-- | A Prelude that a package reexports with the name Prelude, as the
-- package rerebase does.
module CustomPrelude (module Exports, seven) where

import Prelude as Exports

seven :: Int
seven = 7
