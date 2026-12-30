module Answer (answer) where

import Language.Haskell.TH (Exp, Q, integerL, litE)

answer :: Integer -> Q Exp
answer = litE . integerL
