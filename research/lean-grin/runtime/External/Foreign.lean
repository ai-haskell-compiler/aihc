import Primop
import Fc.Foreign.C.Types
import Fc.GHC.Ptr
import Fc.GHC.Types
import Fc.GHC.Word

/-!
# The C functions that the program calls

A comparison of two byte strings calls `memcmp`.
-/

namespace External

open Primop

def memcmp (x y : Fc.GHC.Ptr.Ptr Fc.GHC.Word.Word8) (count : Fc.Foreign.C.Types.CSize) : Fc.GHC.Types.IO Fc.Foreign.C.Types.CInt :=
  fun state =>
    match x, y, count with
    | .Ptr x, .Ptr y, .«W64#» count =>
      let order := compareFrom x.bytes (position x.offset) y.bytes (position y.offset) count.toNat
      some (.«Tuple2#» state (.«I32#» (Int32.ofInt order.toInt)))

end External
