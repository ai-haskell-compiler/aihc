{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Quoter (answer)
-- Only the quasi-quote in the splice body uses this import.
import Quoter.Number (number)

main :: IO ()
main = print ($(answer [number|42|]) :: Int)
