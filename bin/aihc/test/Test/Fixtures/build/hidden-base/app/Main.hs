module Main (main) where

-- The executable depends on @custom-prelude@ and not on @base@. Thus the
-- implicit Prelude import names only the Prelude of @custom-prelude@.
main :: IO ()
main = print seven
