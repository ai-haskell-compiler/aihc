{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

module Quotes (byLet, byPattern, byOuterQuote, inTypedQuote, inDeclaration, atTwoLevels, inViewPattern) where

import Language.Haskell.TH (Exp, Q, appE, lamE, letE, mkName, varE)
import Language.Haskell.TH.Syntax (unTypeCode)

-- The splices bind @value@. The module Main also has a top-level @value@,
-- which none of the quotes can use.

byLet, byPattern, byOuterQuote, inTypedQuote, inDeclaration, atTwoLevels, inViewPattern :: String -> Q Exp
byLet text = [|id $(let value = text ++ "!" in [|value|])|]
byPattern text = [|id $((\value -> [|value|]) (text ++ "!"))|]
-- The two variables of the same name are at different levels.
byOuterQuote text = [|(\value -> value ++ $((\value -> [|value|]) "!")) text|]
inTypedQuote text = unTypeCode [||id $$(let value = text ++ "!" in [||value||])||]
inDeclaration text = do
  declarations <- [d|result = id $((\value -> [|value|]) (text ++ "!"))|]
  letE (map pure declarations) (varE (mkName "result"))
-- The splice in the nested quote binds the variable of a third quote.
atTwoLevels text = [|id $(let start = text in [|$(let value = start ++ "!" in [|value|])|])|]
-- The expression of a view pattern binds @value@. The pattern itself binds
-- @result@, and the code around the pattern uses it.
inViewPattern text = do
  pattern' <- [p|((\value -> value ++ "!") -> result)|]
  appE (lamE [pure pattern'] (varE (mkName "result"))) [|text|]
