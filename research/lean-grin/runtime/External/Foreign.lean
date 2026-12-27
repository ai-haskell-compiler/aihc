import Primop
import Fc.GHC.Internal.Foreign.C.Types
import Fc.GHC.Internal.Ptr
import Fc.GHC.Types
import Fc.GHC.Internal.Word

/-!
# The C functions that the program calls

A comparison of two byte strings calls `memcmp`.
-/

namespace External

open Primop

def memcmp (x y : Fc.GHC.Internal.Ptr.Ptr Fc.GHC.Internal.Word.Word8) (count : Fc.GHC.Internal.Foreign.C.Types.CSize) : Fc.GHC.Types.IO Fc.GHC.Internal.Foreign.C.Types.CInt :=
  fun state =>
    match x, y, count with
    | .Ptr x, .Ptr y, .«W64#» count =>
      let order := compareFrom x.bytes (position x.offset) y.bytes (position y.offset) count.toNat
      some (.«Tuple2#» state (.«I32#» (Int32.ofInt order.toInt)))

end External
