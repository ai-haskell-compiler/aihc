-- | The safe part of the marshalling interface.
-- This module re-exports all of the marshal modules, as "Foreign.Marshal"
-- does. Old versions of base had this module, and some packages still
-- import it.
module GHC.Internal.Foreign.Marshal.Safe
  ( module GHC.Internal.Foreign.Marshal.Alloc,
    module GHC.Internal.Foreign.Marshal.Array,
    module GHC.Internal.Foreign.Marshal.Error,
    module GHC.Internal.Foreign.Marshal.Pool,
    module GHC.Internal.Foreign.Marshal.Utils,
  )
where

import GHC.Internal.Foreign.Marshal.Alloc
import GHC.Internal.Foreign.Marshal.Array
import GHC.Internal.Foreign.Marshal.Error
import GHC.Internal.Foreign.Marshal.Pool
import GHC.Internal.Foreign.Marshal.Utils
