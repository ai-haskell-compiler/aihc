{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Type representations of type-level literals.
module Type.Reflection.Literal
  ( typeRepNat,
    typeRepSymbol,
    typeRepChar,
  )
where

import Data.Proxy (Proxy (..))
import GHC.Internal.Base (String)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Show (Show (..))
import GHC.TypeLits (KnownChar, KnownNat, KnownSymbol, Nat, Symbol, charVal, natVal, symbolVal)
import GHC.Types (KindRep (..), TrName (..), TyCon (..))
import Type.Reflection.Internal (TypeRep (..), typeRep)

-- | Construct a type literal representation from its singleton dictionary.
typeRepNat :: forall (n :: Nat). (KnownNat n) => TypeRep n
typeRepNat = literalTypeRep (show (natVal (Proxy :: Proxy n))) (typeRep :: TypeRep Nat)

-- | Construct a type literal representation for a known symbol.
typeRepSymbol :: forall (s :: Symbol). (KnownSymbol s) => TypeRep s
typeRepSymbol = literalTypeRep (show (symbolVal (Proxy :: Proxy s))) (typeRep :: TypeRep Symbol)

-- | Construct a type literal representation for a known character.
typeRepChar :: forall (c :: Char). (KnownChar c) => TypeRep c
typeRepChar = literalTypeRep (show (charVal (Proxy :: Proxy c))) (typeRep :: TypeRep Char)

literalTypeRep :: forall k (a :: k). String -> TypeRep k -> TypeRep a
literalTypeRep name (TypeRep kindCon@(TyCon modul _ _ _) _ _) =
  TypeRep (TyCon modul (TrNameD name) 0 (KindRepTyConApp kindCon [])) [] []
