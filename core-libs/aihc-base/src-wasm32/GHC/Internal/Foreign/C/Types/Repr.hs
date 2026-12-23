module GHC.Internal.Foreign.C.Types.Repr
  ( CIntPtrRep,
    CLongRep,
    CPtrdiffRep,
    CSizeRep,
    CSsizeRep,
    CUIntPtrRep,
    CULongRep,
  )
where

import GHC.Internal.Int (Int32)
import GHC.Internal.Word (Word32)

-- | Representation of pointer-width C types on wasm32 ILP32.
type CIntPtrRep = Int32

type CLongRep = Int32

type CPtrdiffRep = Int32

type CSsizeRep = Int32

type CSizeRep = Word32

type CUIntPtrRep = Word32

type CULongRep = Word32
