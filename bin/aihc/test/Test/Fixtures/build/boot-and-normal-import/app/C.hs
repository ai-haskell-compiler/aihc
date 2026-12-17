module C where

-- The normal import makes A a dependency of C. The SOURCE import of the
-- same module must not remove that dependency.
import qualified A
import {-# SOURCE #-} qualified A as Boot (T)

answer :: Boot.T -> Int
answer t = A.value t + 1
