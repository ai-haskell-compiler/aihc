module Quoter (answer) where

import Language.Haskell.TH (Exp, Q, integerL, litE)

answer :: Q Exp
answer = litE (integerL 42)
