{-# LANGUAGE TemplateHaskell #-}

module Nest (difference) where

import Language.Haskell.TH (Exp, Name, Q, varE)

-- | A function with the given number of parameters. Its result is the
-- first parameter minus the other parameters.
--
-- The quote runs one time for each parameter, and each run binds the
-- variable @parameter@. The name quote in the splice gives the name of the
-- variable of its own run.
difference :: Int -> Q Exp
difference count = go count []
  where
    go :: Int -> [Name] -> Q Exp
    go 0 names = foldl1 (\left right -> [|$left - $right|]) (map varE names)
    go remaining names = [|\parameter -> $(go (remaining - 1) (names ++ ['parameter]))|]
