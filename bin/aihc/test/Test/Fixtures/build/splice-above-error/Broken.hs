-- | A module with a name that is not in scope.
module Broken (Broken (..)) where

data Broken = Broken Missing
