module Demo (Answer (..)) where

-- On Linux, stdlib.h includes bits/floatn.h of glibc. c2hs parses that
-- header as C.
#include <stdlib.h>

data Answer = Answer
