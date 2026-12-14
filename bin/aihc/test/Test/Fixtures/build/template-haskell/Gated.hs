{-# LANGUAGE CPP #-}

-- | A module that hides an import behind the version macro of a package.
module Gated (gatedValue) where

#if !MIN_VERSION_macro_gate(1,0,0)
import Gated.Missing ()
#endif

gatedValue :: Int
gatedValue = 11
