{-# LANGUAGE RankNTypes #-}

-- | The rule @fold/build@ changes the result of the first program. The second
-- program has the same functions without rules.
module Main (main) where

import Control.Exception (ErrorCall (..), evaluate, try)
import GHC.Exts (build)

plainBuild :: (forall b. (a -> b -> b) -> b -> b) -> [a]
plainBuild generate = generate (:) []

plainFoldr :: (a -> b -> b) -> b -> [a] -> b
plainFoldr combine initial = go
  where
    go [] = initial
    go (value : rest) = combine value (go rest)

report :: String -> Bool -> IO ()
report name value = do
  result <- try (evaluate value)
  putStrLn (name ++ ": " ++ either (\(ErrorCall _) -> "error") show result)

main :: IO ()
main = do
  report "with rules" (foldr (undefined :: Int -> Bool -> Bool) True (build seq))
  report "without rules" (plainFoldr (undefined :: Int -> Bool -> Bool) True (plainBuild seq))
