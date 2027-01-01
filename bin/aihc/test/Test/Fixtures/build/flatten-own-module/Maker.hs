{-# LANGUAGE TemplateHaskellQuotes #-}

module Maker (Fields (..), Unit (..), letter, maker, own, same) where

import Hidden (hidden)
import Language.Haskell.TH (Code, Exp, Q)

maker :: Q Exp
maker = [|hidden|]

letter :: Code Q Char
letter = [||minBound||]

data Fields = Fields {field :: Int}

data Unit = Unit

own :: Code Q Unit
own = [||Unit||]

same :: Code Q (a -> a)
same = [||\value -> value||]
