module Main (main) where

import Optimized (optimizedValue)
import Source (source)
import Unoptimized (unoptimizedValue)

-- The executable options gives -O0 for the component. The pragmas of the
-- other two modules replace the option.
main :: IO ()
main = mapM_ putStrLn [source "main", optimizedValue, unoptimizedValue]
