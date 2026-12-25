{-# LANGUAGE PolyKinds, RankNTypes, StandaloneKindSignatures #-}
module Demo where

import Dep

result = identity

-- The first field needs the visibility of the forall in the interface of
-- Dep.
type Again :: (forall (k :: *) -> k -> *) -> *
data Again f = Again (Use f) (f * Unit)

data Unit = Unit
