module Plain (plain, plainNote) where

import Paths_plain (getDataFileName)

plain :: Int
plain = 1

-- | The first line of the data file of the package.
plainNote :: IO String
plainNote = takeWhile (/= '\n') <$> (readFile =<< getDataFileName "note.txt")
