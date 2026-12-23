{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Language.Haskell.TH.Syntax (addModFinalizer, getQ, lift, putQ)

main :: IO ()
main = do
  -- The first splice adds an action that reads the state of the module. As
  -- in GHC, the action runs after all the splices of the module. Thus, it
  -- gets the state that the second splice wrote.
  print
    $( do
         addModFinalizer $ do
           state <- getQ
           if state == Just (2 :: Int)
             then pure ()
             else fail ("The action ran with the state " ++ show state ++ ".")
         putQ (1 :: Int)
         lift (1 :: Int)
     )
  print $(putQ (2 :: Int) >> lift (2 :: Int))
