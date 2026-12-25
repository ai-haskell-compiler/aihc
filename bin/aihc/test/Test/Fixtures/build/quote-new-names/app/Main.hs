{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Accessor (accessor)
import Nest (difference)
import Value (annotated)

accessor [d|data Slot = Slot {path :: Int}|]

main :: IO ()
main = do
  print ($(difference 3) 10 2 (1 :: Int))
  putStrLn $(annotated "the value of the parameter")
  print (withField 'x', path)

-- | The quote of the module Value does not refer to this variable.
value :: String
value = "the variable of Main"
