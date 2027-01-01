{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The expression that replaces a typed quote.
module Aihc.Th.Quote.Typed
  ( typedQuoteResult,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Th.Quote.Library (call)
import Aihc.Th.Walk (gmapM)
import Data.Data (Data)
import Data.Text (Text)
import Data.Typeable (eqT, (:~:) (Refl))

-- | The expression that replaces a typed quote @[|| e ||]@, with @code@
-- the syntax tree of @e@: @typedQuoteResult code (\\quote -> e')@. In
-- @e'@, each typed splice @$$s@ becomes @typedQuoteSplice quote s@. Thus,
-- the type checker gives the quote the type of its body, and each splice
-- the monad of the quote, as GHC does. Without this, a variable that only
-- the body uses can have an ambiguous type.
--
-- A body with a different splice or a nested quote gives @code@ alone,
-- because the type checker cannot check that body at the level of the
-- quote.
typedQuoteResult :: Expr -> Expr -> Expr
typedQuoteResult body code =
  case typedQuoteBody body of
    Just body' ->
      call "typedQuoteResult" [EParen code, EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId typedQuoteVariable)] body')]
    Nothing -> code

-- | The name of the typed quote in the body that 'typedQuoteResult' makes.
-- The name has a prime after a lowercase prefix. Thus, it is not
-- probable that the body of a quote uses the same name.
typedQuoteVariable :: Text
typedQuoteVariable = "aihc'typedQuote"

-- | The body of a typed quote, with each typed splice @$$s@ changed into
-- @typedQuoteSplice quote s@. The result is 'Nothing' if the body has a
-- different splice, a quasi-quote, or a nested quote.
typedQuoteBody :: Expr -> Maybe Expr
typedQuoteBody = go
  where
    go :: forall value. (Data value) => value -> Maybe value
    go value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            ETHTypedSplice inner ->
              Just (call "typedQuoteSplice" [EVar (mkName Nothing NameVarId typedQuoteVariable), EParen inner])
            ETHSplice {} -> Nothing
            EQuasiQuote {} -> Nothing
            ETHExpQuote {} -> Nothing
            ETHTypedQuote {} -> Nothing
            ETHDeclQuote {} -> Nothing
            ETHTypeQuote {} -> Nothing
            ETHPatQuote {} -> Nothing
            _ -> gmapM go value
        Nothing ->
          case eqT @value @Type of
            Just Refl ->
              case value of
                TSplice {} -> Nothing
                TQuasiQuote {} -> Nothing
                _ -> gmapM go value
            Nothing ->
              case eqT @value @Pattern of
                Just Refl ->
                  case value of
                    PSplice {} -> Nothing
                    PQuasiQuote {} -> Nothing
                    _ -> gmapM go value
                Nothing ->
                  case eqT @value @Decl of
                    Just Refl ->
                      case value of
                        DeclSplice {} -> Nothing
                        _ -> gmapM go value
                    Nothing -> gmapM go value
