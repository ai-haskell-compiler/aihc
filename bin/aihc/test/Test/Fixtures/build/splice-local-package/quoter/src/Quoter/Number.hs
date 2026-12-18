-- | A quasi-quoter for an integer literal.
module Quoter.Number (number) where

import Language.Haskell.TH (integerL, litE)
import Language.Haskell.TH.Quote (QuasiQuoter (..))

number :: QuasiQuoter
number =
  QuasiQuoter
    { quoteExp = litE . integerL . read,
      quotePat = const (fail "number: no pattern"),
      quoteType = const (fail "number: no type"),
      quoteDec = const (fail "number: no declaration")
    }
