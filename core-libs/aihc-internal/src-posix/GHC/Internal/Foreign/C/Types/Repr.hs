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

import GHC.Internal.Int (Int64)
import GHC.Internal.Word (Word64)

-- | Representation of pointer-width C types on an LP64 platform.
type CIntPtrRep = Int64

type CLongRep = Int64

type CPtrdiffRep = Int64

type CSsizeRep = Int64

type CSizeRep = Word64

type CUIntPtrRep = Word64

type CULongRep = Word64
