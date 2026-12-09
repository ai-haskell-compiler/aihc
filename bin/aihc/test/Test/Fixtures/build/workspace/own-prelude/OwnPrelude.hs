-- | A Prelude that the package reexports with the name Prelude.
module OwnPrelude (module Exports, seven) where

import Prelude as Exports

seven :: Int
seven = 7
