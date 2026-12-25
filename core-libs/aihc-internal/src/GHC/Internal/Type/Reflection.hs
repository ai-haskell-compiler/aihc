{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ViewPatterns #-}

-- | Type representations at run time. This module re-exports the
-- type representation functions of the internal module.
module GHC.Internal.Type.Reflection
  ( Typeable,
    typeRep,
    TypeRep,
    withTypeable,
    pattern TypeRep,
    (:~:) (..),
    (:~~:) (..),
    pattern Con,
    pattern Con',
    pattern App,
    pattern Fun,
    typeRepKind,
    someTypeRep,
    SomeTypeRep (..),
    someTypeRepTyCon,
    TyCon,
    Module,
    eqTypeRep,
    decTypeRep,
    typeOf,
    splitApps,
    typeRepTyCon,
    tyConPackage,
    tyConModule,
    tyConName,
    modulePackage,
    moduleName,
    rnfTypeRep,
    rnfSomeTypeRep,
    rnfTyCon,
    rnfModule,
  )
where

import Data.Type.Equality ((:~:) (..))
import GHC.Internal.Base (Maybe (..), Void, errorWithoutStackTrace, seq, (++))
import GHC.Internal.Data.Either (Either (..))
import GHC.Prim.Show (Show (..))
import Type.Reflection.Internal (TypeRep)
import Type.Reflection.Internal hiding (TypeRep (..))

-- | The evidence of a 'Typeable' instance.
data TypeableInstance (a :: k) where
  TypeableInstance :: (Typeable a) => TypeableInstance a

typeableInstance :: forall k (a :: k). TypeRep a -> TypeableInstance a
typeableInstance rep = withTypeable rep TypeableInstance

-- | A match on this pattern makes the 'Typeable' instance of the type
-- available. As an expression, it is 'typeRep'.
pattern TypeRep :: forall k (a :: k). () => (Typeable a) => TypeRep a
pattern TypeRep <- (typeableInstance -> TypeableInstance)
  where
    TypeRep = typeRep

{-# COMPLETE TypeRep #-}

-- | Decide if two type representations are equal.
decTypeRep :: forall k1 k2 (a :: k1) (b :: k2). TypeRep a -> TypeRep b -> Either (a :~~: b -> Void) (a :~~: b)
decTypeRep left right =
  case eqTypeRep left right of
    Just proof -> Right proof
    Nothing -> Left (\proof -> proof `seq` errorWithoutStackTrace ("decTypeRep: Impossible equality proof " ++ show left ++ " :~: " ++ show right))

-- | The type constructor of a type representation with an unknown kind.
someTypeRepTyCon :: SomeTypeRep -> TyCon
someTypeRepTyCon (SomeTypeRep rep) = typeRepTyCon rep
