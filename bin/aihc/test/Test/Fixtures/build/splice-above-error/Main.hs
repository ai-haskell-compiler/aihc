{-# LANGUAGE TemplateHaskell #-}

-- | A module with a splice that needs the facts of a module with an error.
module Main (main) where

import Broken (Broken (..))
import Language.Haskell.TH

$(reify ''Broken >> pure [])

main :: IO ()
main = pure ()
