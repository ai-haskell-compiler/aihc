module Helper (countLine) where

import Counter (count)

countLine :: String -> String
countLine text = "count " ++ show (count text)
