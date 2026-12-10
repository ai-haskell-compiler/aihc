-- | The package reexports CustomPrelude as Prelude, but only for its
-- dependents. Thus the implicit Prelude import of this module names the
-- Prelude of base, and the local seven is not ambiguous.
module Eight (eight) where

seven :: Int
seven = 1

eight :: Int
eight = seven + 7
