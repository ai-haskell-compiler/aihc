{-# LANGUAGE TemplateHaskell #-}

-- | A module with a splice that needs the facts of a module with an error.
module Middle (middle) where

import Broken (Broken (..))
import Language.Haskell.TH

$(reify ''Broken >> (: []) <$> valD (varP (mkName "middle")) (normalB [|()|]) [])
