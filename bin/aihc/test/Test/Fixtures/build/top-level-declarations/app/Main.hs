{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Language.Haskell.TH.Syntax (Body (..), Dec (..), Exp (..), Lit (..), Pat (..), Type (..), addTopDecls, mkName, newName)

limit :: Int
limit = 40

-- The declaration splice adds a top-level declaration, and gives no
-- declarations as its result. A declaration below the splice refers to the
-- added declaration.
$( do
     addTopDecls
       [ SigD (mkName "added") (ConT ''Int),
         ValD (VarP (mkName "added")) (NormalB (LitE (IntegerL 7))) []
       ]
     pure []
 )

total :: Int
total = added + 1

-- The splice is in the second equation of a function. The added
-- declaration does not divide the equations of the function.
pick :: Bool -> Int
pick False = 0
pick True =
  $( do
       name <- newName "picked"
       addTopDecls
         [ SigD name (ConT ''Int),
           ValD (VarP name) (NormalB (LitE (IntegerL 5))) []
         ]
       pure (VarE name)
   )

main :: IO ()
main = do
  -- The expression splice adds a top-level declaration with a new name,
  -- and its result refers to that declaration. The added declaration uses
  -- a declaration of the module.
  print
    $( do
         name <- newName "answer"
         addTopDecls
           [ SigD name (ConT ''Int),
             ValD (VarP name) (NormalB (InfixE (Just (VarE 'limit)) (VarE '(+)) (Just (LitE (IntegerL 2))))) []
           ]
         pure (VarE name)
     )
  print total
  print (pick True)
