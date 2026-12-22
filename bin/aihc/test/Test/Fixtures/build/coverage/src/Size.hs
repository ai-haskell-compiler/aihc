module Size (size, unusedSize) where

size :: String -> String
size text = if length text > 3 then "long" else "short"

unusedSize :: Int
unusedSize = 0
