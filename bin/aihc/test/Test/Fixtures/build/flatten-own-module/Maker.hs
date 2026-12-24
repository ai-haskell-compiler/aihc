{-# LANGUAGE TemplateHaskellQuotes #-}

module Maker (maker) where

import Hidden (hidden)
import Language.Haskell.TH (Exp, Q)

maker :: Q Exp
maker = [|hidden|]
