-- | The exception types for arithmetic errors and their 'SomeException'
-- values. This module re-exports them from "GHC.Internal.Exception.Type"
-- of @aihc-prim@, which has the module name of GHC's @ghc-internal@.
module GHC.Exception.Type
  ( Exception (..),
    SomeException (..),
    ArithException (..),
    divZeroException,
    overflowException,
    ratioZeroDenomException,
    underflowException,
  )
where

import GHC.Internal.Exception.Type
  ( ArithException (..),
    Exception (..),
    SomeException (..),
    divZeroException,
    overflowException,
    ratioZeroDenomException,
    underflowException,
  )
