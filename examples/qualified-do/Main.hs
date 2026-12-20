{-# LANGUAGE QualifiedDo #-}

-- QualifiedDo: the block "Ix.do" takes its bind and then methods from the
-- module Ix. The state of the block starts as an Int, changes to a String,
-- and ends as a list of words. A plain do block in main uses the Monad
-- methods of IO.
module Main where

import Ix (Ix)
import qualified Ix

pipeline :: Ix Int [String] Int
pipeline = Ix.do
  count <- Ix.get
  Ix.put (show (count * 2))
  text <- Ix.get
  Ix.modify (\s -> words (s ++ " apples and " ++ s ++ " pears"))
  let total = count + length text
  Ix.return total

main :: IO ()
main = do
  let (total, final) = Ix.run pipeline 21
  print total
  print final
