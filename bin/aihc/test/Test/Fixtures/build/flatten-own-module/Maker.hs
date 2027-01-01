{-# LANGUAGE TemplateHaskellQuotes #-}

module Maker (letter, maker, same) where

import Hidden (hidden)
import Language.Haskell.TH (Code, Exp, Q)

maker :: Q Exp
maker = [|hidden|]

letter :: Code Q Char
letter = [||minBound||]

same :: Code Q (a -> a)
same = [||\value -> value||]
