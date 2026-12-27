import Grin.Machine

/-!
# An executable form of the machine

`step?` computes the next state. The file `proofs/Grin/Executable.lean`
proves that it agrees with the relation `Step`. The examples and the tests
run programs with `run`.
-/

namespace Grin

open Fc Fc.Containers Fc.Aihc.Grin.Syntax

/-- The operator `==` for the shapes of a closure. It is the generated
translation. -/
def sameShapes (x y : GHC.Types.«[]» (GHC.Types.«[]» GrinRep)) : Bool :=
  match GHC.Internal.Classes.«$fEqList$c==» _ «$dEq$2» x y with
  | some .True => true
  | _ => false

def sameTag : Tag → Tag → Bool
  | .con x missing, .con y missing' => x = y ∧ missing = missing'
  | .closure f shapes, .closure g shapes' => f = g && sameShapes shapes shapes'
  | .thunk f, .thunk g => f = g
  | _, _ => false

/-- The fields that a fetch with a tag reads from a cell. -/
def fetched (tag : Tag) (c : Cell) : Option (List Val) :=
  match c with
  | .susp f ws => if sameTag tag (.thunk f) then some ws else none
  | .node actual ws => if sameTag tag actual && !(tag matches .thunk _) then some ws else none
  | _ => none

/-- Enter a function with its arguments. -/
def enter (P : Program) (f : Name) (ws : List Val) (K : Stack) (H : Heap) : Option State := do
  let (parameters, body) ← P.functions f
  guard (parameters.length = ws.length)
  pure ⟨.run (Rho.empty.bind parameters ws) body, K, H⟩

/-- The next state, when the state has one. -/
def step? (P : Program) (s : State) : Option State :=
  let K := s.stack
  let H := s.heap
  match s.control with
  | .run ρ (.GrinConstant vs) => do
    let ws ← values P ρ (items vs)
    pure ⟨.ret ws, K, H⟩
  | .run ρ (.GrinBind xs e body) => pure ⟨.run ρ e, .bind (items xs) body ρ :: K, H⟩
  | .run ρ (.GrinStore n) => do
    let ws ← values P ρ (items (grinNodeFields n))
    pure ⟨.ret [.loc H.length], K, H ++ [storedCell (tagOf (grinNodeTag n)) ws]⟩
  | .run ρ (.GrinFetch tag v) =>
    match value P ρ v with
    | some (.loc a) => do
      let ws ← H[a]?.bind (fetched (tagOf tag))
      pure ⟨.ret ws, K, H⟩
    | _ => none
  | .run ρ (.GrinCall _ f vs) => do
    let ws ← values P ρ (items vs)
    enter P (nameOf f) ws K H
  | .run ρ (.GrinPrimitiveCall _ name vs) => do
    let ws ← values P ρ (items vs)
    let (rs, H') ← P.prim (nameOf name) ws H
    pure ⟨.ret rs, K, H'⟩
  | .run ρ (.GrinCase v binder alternatives) => do
    let w ← value P ρ v
    let i ← inspect H w
    let (alternative, fields) ← select w i (items alternatives)
    pure ⟨.run ((ρ.set binder w).bind (items (grinAltBinders alternative)) fields) (grinAltRhs alternative), K, H⟩
  | .run ρ (.GrinEval mode _ v) =>
    match value P ρ v with
    | some (.lit l) => pure ⟨.ret [.lit l], K, H⟩
    | some (.loc a) =>
      match mode, H[a]? with
      | .EvalUpdate, _ => pure ⟨.force a, K, H⟩
      | .EvalSingleEntry, some (.susp f ws) => enter P f ws (.single :: K) (H.set a .entered)
      | .EvalSingleEntry, some _ => pure ⟨.force a, K, H⟩
      | .EvalSingleEntry, none => none
    | none => none
  | .force a =>
    match H[a]? with
    | some (.node _ _) => pure ⟨.ret [.loc a], K, H⟩
    | some (.ind b) => pure ⟨.force b, K, H⟩
    | some (.susp f ws) => enter P f ws (.update a :: K) (H.set a .blackhole)
    | _ => none
  | .ret ws =>
    match K, ws with
    | .bind xs body ρ :: K, ws =>
      if xs.length = ws.length then pure ⟨.run (ρ.bind xs ws) body, K, H⟩ else none
    | .update a :: K, [.loc b] =>
      match H[a]? with
      | some .blackhole => pure ⟨.force a, K, H.set a (.ind b)⟩
      | _ => none
    | .single :: K, [.lit l] => pure ⟨.ret [.lit l], K, H⟩
    | .single :: K, [.loc a] =>
      match H[a]? with
      | some (.node _ _) => pure ⟨.ret [.loc a], K, H⟩
      | _ => none
    | _, _ => none
  | _ => none

/-- How an evaluation ends. -/
inductive Outcome where
  | result : List Val → Heap → Outcome
  | error : State → Outcome
  | outOfFuel : Outcome

/-- Take at most `fuel` steps. -/
def run (P : Program) : Nat → State → Outcome
  | 0, _ => .outOfFuel
  | fuel + 1, s =>
    match step? P s with
    | some t => run P fuel t
    | none =>
      match s with
      | ⟨.ret ws, [], H⟩ => .result ws H
      | _ => .error s

end Grin
