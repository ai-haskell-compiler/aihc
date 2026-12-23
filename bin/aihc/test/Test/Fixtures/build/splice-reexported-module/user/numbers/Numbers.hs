{-# LANGUAGE TemplateHaskell #-}

module Numbers (fortyTwo) where

-- The library of the package gives this module of the package quoter
-- again.
import Quoter.Number (answer)

fortyTwo :: Int
fortyTwo = $(answer)
