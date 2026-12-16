{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Quoter (answer)

main :: IO ()
main = print ($(answer) :: Int)
