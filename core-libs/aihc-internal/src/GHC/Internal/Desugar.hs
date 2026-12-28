{-# LANGUAGE ExistentialQuantification #-}

-- | The support code of the desugarer of GHC. Packages import '>>>' and the
-- wrapper for annotations from here. aihc does not use them.
module GHC.Internal.Desugar
  ( (>>>),
    AnnotationWrapper (..),
    toAnnotationWrapper,
  )
where

import GHC.Internal.Control.Arrow (Arrow)
import GHC.Internal.Control.Category qualified as Category
import GHC.Internal.Data.Data (Data)

-- | The composition of two arrows, from left to right. As in GHC, this
-- operator has no fixity declaration.
(>>>) :: forall arr. (Arrow arr) => forall a b c. arr a b -> arr b c -> arr a c
f >>> g = g Category.. f
{-# INLINE (>>>) #-}

-- | The value of an annotation, with the evidence that serializes it.
data AnnotationWrapper = forall a. (Data a) => AnnotationWrapper a

toAnnotationWrapper :: (Data a) => a -> AnnotationWrapper
toAnnotationWrapper = AnnotationWrapper
