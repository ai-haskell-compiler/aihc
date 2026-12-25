{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RoleAnnotations #-}

-- | A pointer to a constant C value. A @capi@ wrapper spells a
-- @ConstPtr a@ as @const T *@, where @T@ is the C spelling of @a@.
module GHC.Internal.Foreign.C.ConstPtr
  ( ConstPtr (..),
  )
where

import GHC.Classes (Eq (..), Ord (..))
import GHC.Internal.Base ((.))
import GHC.Internal.Ptr (Ptr)
import GHC.Internal.Show (Show (..), showParen, showString)

type role ConstPtr phantom

newtype {-# CTYPE "const void*" #-} ConstPtr a = ConstPtr {unConstPtr :: Ptr a}
  deriving newtype (Eq, Ord)

instance Show (ConstPtr a) where
  showsPrec d (ConstPtr p) = showParen (d > 10) (showString "ConstPtr " . showsPrec 11 p)
