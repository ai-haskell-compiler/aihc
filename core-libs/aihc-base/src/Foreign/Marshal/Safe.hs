-- | The safe part of the marshalling interface.
-- This module re-exports all of "Foreign.Marshal".
-- Old versions of base had this module, and some packages still import it.
module Foreign.Marshal.Safe
  ( module Foreign.Marshal,
  )
where

import Foreign.Marshal
