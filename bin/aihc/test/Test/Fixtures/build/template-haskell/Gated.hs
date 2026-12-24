{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}

-- | A module that hides an import behind the version macro of a package.
module Gated (gatedNumber, gatedValue) where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Name (..), NameFlavour (..))

#if !MIN_VERSION_macro_gate(1,0,0)
import Gated.Missing ()
#endif

gatedValue :: Int
gatedValue = 11

-- | The number of the first name from newName in this module.
gatedNumber :: Integer
gatedNumber = $(newName "x" >>= \name -> case name of Name _ (NameU number) -> litE (integerL number); _ -> fail "The name has no number.")
