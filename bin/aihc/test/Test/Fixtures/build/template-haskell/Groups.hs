{-# LANGUAGE DataKinds, KindSignatures, ScopedTypeVariables, TemplateHaskell #-}

-- | A top-level declaration splice starts a declaration group. A
-- declaration sees only the declarations of its own group and of the
-- groups above it, as in GHC. The package plotlyhs uses this.
module Groups (Held (..), groupAnswer, groupNumber, Answer (..), made, madeCount, madeName, sameField, second) where

import Data.Proxy (Proxy (..))
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Name (..), NameFlavour (..))

data Probe = Probe

-- | The number of the first name from newName in this module.
groupNumber :: Integer
groupNumber = $(newName "x" >>= \name -> case name of Name _ (NameU number) -> litE (integerL number); _ -> fail "The name has no number.")

-- | The constructor False of this module is in a group below. Thus, this
-- False names the constructor of Prelude, and it is not ambiguous.
groupAnswer :: Bool
groupAnswer = False

$(pure [])

data Answer = Yes | False

-- | The reify makes the compiler check the declarations above the splice.
$(reify ''Probe >> pure [])

-- | A declaration splice declares the type Made. The splices below it quote
-- its names, as the package data-dword does. Before, the quotes did not
-- resolve, because the compiler binds the quotes before the splices run.
$(pure [DataD [] (mkName "Made") [] Nothing [NormalC (mkName "Made") []] []])

$(pure [SigD (mkName "made") (ConT ''Made), ValD (VarP (mkName "made")) (NormalB (ConE 'Made)) []])

madeName :: String
madeName = $(stringE (show (''Made, 'Made)))

-- | A declaration quote names the type and the constructor that a splice
-- above declares, as the package singletons-base does.
$([d|
  countMade :: Made -> Int
  countMade Made = 1
  |])

madeCount :: Int
madeCount = $([|countMade Made|])

-- | A type and a constructor of a quote have different names, also when
-- their texts agree. The type ConT then names the constructor, as the
-- package singletons-th needs.
$(do
    decls <- [d|newtype Same = Same Int|]
    case decls of
      [NewtypeD _ _ _ _ (NormalC constructor _) _] ->
        pure (decls <> [TySynD (mkName "PromotedSame") [] (ConT constructor)])
      _ -> fail "The quote does not have the expected form.")

sameField :: Int
sameField = field Proxy (Same 6)
  where
    field :: Proxy (PromotedSame :: Int -> Same) -> Same -> Int
    field _ (Same number) = number

-- A type variable of a quoted class head has a unique name, as in GHC. The
-- binder from newName "t" in the signature of the method does not bind it.
-- The package singletons-th makes such signatures.
$(do
    decls <- [d|class Held t where held :: forall a. t a -> a|]
    bound <- newName "t"
    case decls of
      [ClassD context name binders dependencies [SigD method ty]] ->
        pure [ClassD context name binders dependencies [SigD method (ForallT [PlainTV bound SpecifiedSpec] [] (AppT (AppT ArrowT (VarT bound)) ty))]]
      _ -> fail "The quote has a different form.")

instance Held Maybe where
  held _ value = case value of
    Just inner -> inner
    Nothing -> error "The value is empty."

-- The variables of the forall of a quoted signature also have unique names.
-- The signature and the binding use the same name.
$(do
    decls <- [d|second :: forall t. t -> t; second = \value -> (value :: t)|]
    bound <- newName "t"
    case decls of
      [SigD name (ForallT binders context ty), ValD pattern' (NormalB body) []] ->
        pure
          [ SigD name (ForallT (binders <> [PlainTV bound SpecifiedSpec]) context (AppT (AppT ArrowT (VarT bound)) ty)),
            ValD pattern' (NormalB (LamE [WildP] body)) []
          ]
      _ -> fail "The quote has a different form.")
