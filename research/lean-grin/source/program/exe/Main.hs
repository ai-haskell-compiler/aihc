-- | A program that reaches each function that the translation starts from. The
-- compiler then keeps the function in the merged System FC. Nothing runs it.
module Main (main) where

import Aihc.Grin.Simplify (simplifyGrinProgram)
import Aihc.Grin.Syntax
import Containers

main :: IO ()
main = do
  -- The text of a program needs each constructor of the syntax. Without it, the
  -- compiler removes the constructors that the simplifier does not name.
  print (simplifyGrinProgram (GrinProgram [] [] [] [] [] [] [] mempty mempty))
  mapM_
    print
    [ length (textMap [("", ())]),
      length (functionMap [(FunctionName "", ())]),
      length (varMap ([] :: [(GrinVar, ())])),
      length (pointerMap [(("", []), ())]),
      length (functionSet [FunctionName ""]),
      length (varSetElements (varSet []))
    ]
