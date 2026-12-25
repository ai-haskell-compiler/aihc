{-# LANGUAGE PolyKinds, RankNTypes, StandaloneKindSignatures #-}
module Dep where

identity x = x

-- The kind of the parameter has a visible forall.
type Use :: (forall (k :: *) -> k -> *) -> *
data Use f = Use
