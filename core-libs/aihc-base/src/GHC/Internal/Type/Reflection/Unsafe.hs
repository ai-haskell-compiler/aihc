{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

-- | Functions that build type representations and type constructors directly.
module GHC.Internal.Type.Reflection.Unsafe
  ( TyCon,
    mkTyCon,
    mkTrCon,
    mkTrApp,
    typeRepFingerprint,
    tyConFingerprint,
    tyConKindArgs,
    tyConKindRep,
    KindRep (..),
    TypeLitSort (..),
    pattern KindRepTypeLit,
  )
where

import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Fingerprint (Fingerprint (..), fingerprintFingerprints, fingerprintString)
import GHC.Internal.Base (List (..), String, map, unpackCString#, (++))
import GHC.Types (Int (..), KindRep (..), Module (..), TrName (..), TyCon (..), TypeLitSort (..))
import GHC.Internal.Word (Word64 (..))
import Type.Reflection.Internal (SomeTypeRep (..), TypeRep, mkTrApp, mkTrCon, splitApps, typeRepKindArguments)

-- | Build a type constructor. The compiler builds the constructors that
-- 'Type.Reflection.Typeable' evidence carries; this is for a caller that
-- deserialises one.
mkTyCon :: String -> String -> String -> Int -> KindRep -> TyCon
mkTyCon package moduleName name (I# kindArgs) kindRep =
  -- The separator cannot occur in any of the three names. The compiler
  -- makes the same fingerprint in 'Aihc.Fc.Desugar.Value'.
  case fingerprintString (package ++ "\NUL" ++ moduleName ++ "\NUL" ++ name) of
    Fingerprint (W64# high) (W64# low) ->
      TyCon high low (Module (TrNameD package) (TrNameD moduleName)) (TrNameD name) kindArgs kindRep

-- | The number of kind arguments that the kind representation of a type
-- constructor abstracts over.
tyConKindArgs :: TyCon -> Int
tyConKindArgs (TyCon _ _ _ _ kindArgs _) = I# kindArgs

-- | The kind representation of a type constructor.
tyConKindRep :: TyCon -> KindRep
tyConKindRep (TyCon _ _ _ _ _ kindRep) = kindRep

-- | A type literal in a kind, whichever way its text is stored. Building
-- one stores the text as a list, as a caller outside the compiler has no
-- string literal to point at.
pattern KindRepTypeLit :: TypeLitSort -> String -> KindRep
pattern KindRepTypeLit sort text <- (kindRepTypeLit -> Just (sort, text))
  where
    KindRepTypeLit sort text = KindRepTypeLitD sort text

{-# COMPLETE KindRepTyConApp, KindRepVar, KindRepApp, KindRepFun, KindRepTYPE, KindRepTypeLit #-}

kindRepTypeLit :: KindRep -> Maybe (TypeLitSort, String)
kindRepTypeLit (KindRepTypeLitS sort address) = Just (sort, unpackCString# address)
kindRepTypeLit (KindRepTypeLitD sort text) = Just (sort, text)
kindRepTypeLit _ = Nothing

-- | A fingerprint of a type representation.
--
-- GHC stores one in every 'TypeRep' and compares types by it. aihc builds
-- it on demand from the same structure that 'Type.Reflection.eqTypeRep'
-- walks, so it agrees with equality: equal representations fingerprint
-- alike, and distinct ones are only as likely to collide as the hash in
-- "GHC.Fingerprint" allows. Only a hash may depend on it.
typeRepFingerprint :: forall k (a :: k). TypeRep a -> Fingerprint
typeRepFingerprint representation =
  case splitApps representation of
    (constructor, arguments) ->
      fingerprintFingerprints
        ( tyConFingerprint constructor
            : map someTypeRepFingerprint (typeRepKindArguments representation ++ arguments)
        )

someTypeRepFingerprint :: SomeTypeRep -> Fingerprint
someTypeRepFingerprint (SomeTypeRep representation) = typeRepFingerprint representation

-- | The fingerprint of the package, the module, and the name of a type
-- constructor. 'Type.Reflection.eqTypeRep' compares these names.
tyConFingerprint :: TyCon -> Fingerprint
tyConFingerprint (TyCon high low _ _ _ _) = Fingerprint (W64# high) (W64# low)
