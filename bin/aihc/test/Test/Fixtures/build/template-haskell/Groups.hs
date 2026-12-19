{-# LANGUAGE TemplateHaskell #-}

-- | A top-level declaration splice starts a declaration group. A
-- declaration sees only the declarations of its own group and of the
-- groups above it, as in GHC. The package plotlyhs uses this.
module Groups (groupAnswer, Answer (..)) where

import Language.Haskell.TH

data Probe = Probe

-- | The constructor False of this module is in a group below. Thus, this
-- False names the constructor of Prelude, and it is not ambiguous.
groupAnswer :: Bool
groupAnswer = False

$(pure [])

data Answer = Yes | False

-- | The reify makes the compiler check the declarations above the splice.
$(reify ''Probe >> pure [])
