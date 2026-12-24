{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE TemplateHaskell #-}

module Value (annotated) where

import Language.Haskell.TH (Exp, Q)

-- | The quote uses the parameter of the function. The type variable and the
-- variable of the type splice are different variables. Thus, the quote gets
-- the value of the parameter.
--
-- The fault that this function finds occurs only in the first function of a
-- module.
annotated :: String -> Q Exp
annotated value = [|(id :: forall a. a -> a) (value :: $(let result = [t|String|] in result))|]
