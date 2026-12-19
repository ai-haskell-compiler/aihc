-- R comes into this module only from the interface of Lib.Class, without
-- its constructors. The copy of step3 brings a case on the constructors
-- of R.
module Use (use) where

import GHC.Prim (seq)
import GHC.Types (Int)
import Lib.Class (classy)
import Lib.Steps (step0)

use :: Int -> Int
use x = classy x `seq` step0 x
