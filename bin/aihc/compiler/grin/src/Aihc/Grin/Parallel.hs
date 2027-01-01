-- | The work that a GRIN pass does for each function on its own.
--
-- The functions of a whole program go to all the capabilities. A module has
-- few functions, and the build of a package compiles its modules in
-- parallel. Thus the work for a small program stays on one thread.
module Aihc.Grin.Parallel
  ( mapFunctions,
    overFunctions,
  )
where

import Aihc.Grin.Syntax
import Aihc.Util.Parallel (parallelMap)
import Control.DeepSeq (NFData)

-- | Change each function of a program. See 'overFunctions'.
--
-- In a large program, a function that does not change keeps its object. A
-- thread must copy each new object that it gives to the other threads, and
-- many passes change only a few functions.
mapFunctions :: (GrinFunction -> GrinFunction) -> GrinProgram -> GrinProgram
mapFunctions change program
  | isLarge functions = program {grinFunctions = parallelMap changed functions}
  | otherwise = program {grinFunctions = map change functions}
  where
    functions = grinFunctions program
    changed function =
      let function' = change function
       in if sameFunction function function' then function else function'

-- | The result for each function, in the order of the functions. The
-- results of a small program are lazy.
--
-- Before the call, evaluate the facts that the results share. When two
-- threads share lazy data, its evaluation is costly.
overFunctions :: (NFData result) => (GrinFunction -> result) -> [GrinFunction] -> [result]
overFunctions result functions
  | isLarge functions = parallelMap result functions
  | otherwise = map result functions

-- | Whether a program has more functions than a module.
isLarge :: [GrinFunction] -> Bool
isLarge functions = not (null (drop 2000 functions))

-- | Whether two functions are the same. The equality of two variables does
-- not compare their representations, so this function compares them too.
sameFunction :: GrinFunction -> GrinFunction -> Bool
sameFunction left right =
  left == right && and (zipWith sameRep (functionVars left) (functionVars right))
  where
    sameRep var var' = grinVarRuntimeRep var == grinVarRuntimeRep var'
    functionVars function = grinFunctionParameters function <> concatMapExprs exprVars (grinFunctionBody function)
    exprVars expression = boundVars expression <> [var | GrinVarValue var <- exprValues expression]
    boundVars expression =
      case expression of
        GrinBind vars _ _ -> vars
        GrinStoreRec bindings _ -> map fst bindings
        GrinStoreRecUnchecked bindings _ -> map fst bindings
        GrinCase _ binder alternatives -> binder : concatMap grinAltBinders alternatives
        _ -> []
