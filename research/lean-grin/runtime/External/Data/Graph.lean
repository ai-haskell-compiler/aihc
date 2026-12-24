import Primop
import Hs.Graph
import Fc.Data.Graph
import Fc.GHC.Classes
import Fc.GHC.Tuple
import Fc.GHC.Types

/-!
# `stronglyConnComp` of `Data.Graph`

The code of `containers` for this function uses mutable arrays of objects, and
`Primop.lean` has no such arrays. This file has the function by hand. `opaque`
hides it from the theorems.
-/

namespace External

open Fc.GHC.Types

def toList {α : Type} : «[]» α → List α
  | .«[]» => []
  | .«:» first rest => first :: toList rest

def ofList {α : Type} : List α → «[]» α
  | [] => .«[]»
  | first :: rest => .«:» first (ofList rest)

/-- The order of a Haskell dictionary. An error gives `eq`. -/
@[instance_reducible] def order {κ : Type} (dictionary : Fc.GHC.Classes.«$Dict$Ord» κ) : Ord κ where
  compare left right :=
    match (Fc.GHC.Classes.compare κ dictionary left).bind (· right) with
    | some .LT => .lt
    | some .GT => .gt
    | _ => .eq

end External

opaque Fc.Data.Graph.stronglyConnComp (key node : Type) (dictionary : Fc.GHC.Classes.«$Dict$Ord» key)
    (nodes : Fc.GHC.Types.«[]» (Fc.GHC.Tuple.Tuple3 node key (Fc.GHC.Types.«[]» key))) :
    Option (Fc.GHC.Types.«[]» (Fc.Data.Graph.SCC node)) :=
  let _ := External.order dictionary
  let entries := (External.toList nodes).map fun
    | .«(,,)» value own others => (value, own, External.toList others)
  let component : Hs.SCC node → Option (Fc.Data.Graph.SCC node)
    | .AcyclicSCC value => some (.AcyclicSCC value)
    | .CyclicSCC (first :: rest) => some (.NECyclicSCC first (External.ofList rest))
    | .CyclicSCC [] => none
  ((Hs.Graph.components entries).mapM component).map External.ofList
