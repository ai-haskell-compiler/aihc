{-# LANGUAGE TemplateHaskell #-}

module Sorted (sorted) where

import Base.List (sort)
import Language.Haskell.TH.Syntax (lift)

-- | The name seven comes from the implicit Prelude. The splice sees the
-- same modules as this module.
sorted :: [Int]
sorted = $(lift (sort [seven, 3, 5]))
