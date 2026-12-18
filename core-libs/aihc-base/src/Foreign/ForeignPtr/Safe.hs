-- | The safe part of the foreign pointer interface.
-- This module re-exports all of "Foreign.ForeignPtr".
-- Old versions of base had this module, and some packages still import it.
module Foreign.ForeignPtr.Safe
  ( ForeignPtr,
    FinalizerPtr,
    FinalizerEnvPtr,
    newForeignPtr,
    newForeignPtr_,
    addForeignPtrFinalizer,
    newForeignPtrEnv,
    addForeignPtrFinalizerEnv,
    withForeignPtr,
    finalizeForeignPtr,
    touchForeignPtr,
    castForeignPtr,
    mallocForeignPtr,
    mallocForeignPtrBytes,
    mallocForeignPtrArray,
    mallocForeignPtrArray0,
  )
where

import Foreign.ForeignPtr
