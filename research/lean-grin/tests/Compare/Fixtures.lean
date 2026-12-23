import Compare.Check

/-! `aihc-lean-compare` wrote this file. Do not edit it. -/

namespace Compare.Fixtures

open Aihc.Grin.Syntax Aihc.Grin.Simplify

/-! ## `allocation-case-result` -/

def env0 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$loop"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$loop"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList [("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), ("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env0
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env0
  (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"next", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"result", 0, (.BoxedRep .Lifted)⟩] (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"next", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"next", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩]) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"result", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩)]⟩)))))
  ((.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"next", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"result", 0, (.BoxedRep .Lifted)⟩] (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"next", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"next", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩]) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"result", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩)]⟩))))), [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$loop"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"next", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"result", 0, (.BoxedRep .Lifted)⟩] (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"next", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"next", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩]) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"result", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩)]⟩)))))⟩ .none

/-! ## `allocation-dependent-nodes` -/

def env1 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$loop"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$loop"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList [("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), ("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env1
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env1
  (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"pair", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)])⟩])))
  ((.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"pair", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)])⟩]))), [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$loop"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"pair", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)])⟩])))⟩ .none

/-! ## `allocation-nested-unused-branch` -/

def env2 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (3, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$loop"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$loop"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList [("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), ("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env2
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env2
  (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinCase (.GrinVarValue ⟨"other", 0, .IntRep⟩) ⟨"chosen", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩])⟩]))
  ((.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinCase (.GrinVarValue ⟨"other", 0, .IntRep⟩) ⟨"chosen", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩])⟩])), [⟨"flag", 0, .IntRep⟩, ⟨"other", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$loop"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"other", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinCase (.GrinVarValue ⟨"other", 0, .IntRep⟩) ⟨"chosen", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩])⟩]))⟩ .none

/-! ## `allocation-store-argument` -/

def env3 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$join"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[.IntRep]]), ("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env3
  (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"box", 0, (.BoxedRep .Lifted)⟩)])⟩])
  ((.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"box", 0, (.BoxedRep .Lifted)⟩)])⟩]), [⟨"box", 0, (.BoxedRep .Lifted)⟩, ⟨"flag", 0, .IntRep⟩])

#guard sameResult env3
  (.GrinBind [⟨"box", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"n", 0, .IntRep⟩)]⟩) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$join"⟩ [(.GrinVarValue ⟨"flag", 0, .IntRep⟩), (.GrinVarValue ⟨"box", 0, (.BoxedRep .Lifted)⟩)]))
  ((.GrinBind [⟨"box", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"n", 0, .IntRep⟩)]⟩) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$join"⟩ [(.GrinVarValue ⟨"flag", 0, .IntRep⟩), (.GrinVarValue ⟨"box", 0, (.BoxedRep .Lifted)⟩)])), [⟨"flag", 0, .IntRep⟩, ⟨"n", 0, .IntRep⟩])

#guard sameUnfolding ⟨⟨"$join"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"box", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"box", 0, (.BoxedRep .Lifted)⟩)])⟩])⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"n", 0, .IntRep⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"box", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"n", 0, .IntRep⟩)]⟩) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$join"⟩ [(.GrinVarValue ⟨"flag", 0, .IntRep⟩), (.GrinVarValue ⟨"box", 0, (.BoxedRep .Lifted)⟩)]))⟩ .none

/-! ## `allocation-unused-branches` -/

def env4 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$loop"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$recursive"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$shadow"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$loop"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList [("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), ("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env4
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env4
  (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩))⟩]))
  ((.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩))⟩])), [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env4
  (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, (.BoxedRep .Lifted)⟩) ⟨"selected", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Pair" 0), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩))⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩]))
  ((.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, (.BoxedRep .Lifted)⟩) ⟨"selected", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Pair" 0), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩))⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩])), [⟨"flag", 0, (.BoxedRep .Lifted)⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env4
  (.GrinStoreRec [(⟨"cycle", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"cycle", 0, (.BoxedRep .Lifted)⟩)]⟩)] (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"cycle", 0, (.BoxedRep .Lifted)⟩)])⟩]))
  ((.GrinStoreRec [(⟨"cycle", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"cycle", 0, (.BoxedRep .Lifted)⟩)]⟩)] (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"cycle", 0, (.BoxedRep .Lifted)⟩)])⟩])), [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$loop"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩))⟩]))⟩ .none

#guard sameUnfolding ⟨⟨"$shadow"⟩, [⟨"flag", 0, (.BoxedRep .Lifted)⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$loop"⟩), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinCase (.GrinVarValue ⟨"flag", 0, (.BoxedRep .Lifted)⟩) ⟨"selected", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Pair" 0), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩))⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩]))⟩ .none

#guard sameUnfolding ⟨⟨"$recursive"⟩, [⟨"flag", 0, .IntRep⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinStoreRec [(⟨"cycle", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"cycle", 0, (.BoxedRep .Lifted)⟩)]⟩)] (.GrinCase (.GrinVarValue ⟨"flag", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "Unit")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"cycle", 0, (.BoxedRep .Lifted)⟩)])⟩]))⟩ .none

/-! ## `apply-known-closure-groups` -/

def env5 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$add3"⟩, (3, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$exact"⟩, (3, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$grouped"⟩, (4, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$mix"⟩, (4, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$over"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$under"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList []), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env5
  (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env5
  (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"z", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"z", 0, (.BoxedRep .Lifted)⟩)), [⟨"z", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env5
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$add3"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩, ⟨"c", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env5
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)]]), [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env5
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$mix"⟩ [[.WordRep], [.IntRep, .IntRep], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"w", 0, .WordRep⟩)], [(.GrinVarValue ⟨"x", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)], [(.GrinVarValue ⟨"z", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$mix"⟩ [(.GrinVarValue ⟨"w", 0, .WordRep⟩), (.GrinVarValue ⟨"x", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩), (.GrinVarValue ⟨"z", 0, (.BoxedRep .Lifted)⟩)]), [⟨"w", 0, .WordRep⟩, ⟨"x", 0, .IntRep⟩, ⟨"y", 0, .IntRep⟩, ⟨"z", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env5
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$add3"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩, ⟨"z", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$mix"⟩, [⟨"w", 0, .WordRep⟩, ⟨"x", 0, .IntRep⟩, ⟨"y", 0, .IntRep⟩, ⟨"z", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"z", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$exact"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩, ⟨"c", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

#guard sameUnfolding ⟨⟨"$under"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

#guard sameUnfolding ⟨⟨"$grouped"⟩, [⟨"w", 0, .WordRep⟩, ⟨"x", 0, .IntRep⟩, ⟨"y", 0, .IntRep⟩, ⟨"z", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$mix"⟩ [[.WordRep], [.IntRep, .IntRep], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"w", 0, .WordRep⟩)], [(.GrinVarValue ⟨"x", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)], [(.GrinVarValue ⟨"z", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

#guard sameUnfolding ⟨⟨"$over"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$add3"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

/-! ## `apply-known-closure` -/

def env6 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$bindIO"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$local"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$partial"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$saturated"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList []), envStatics := (Hs.Map.fromList [("bind", ⟨(.GrinClosure ⟨"$bindIO"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env6
  (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env6
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "bind")) (.GrinBind [⟨"g", 0, (.BoxedRep .Lifted)⟩] (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"g", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])))
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$bindIO"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env6
  (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "bind") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]])
  ((.GrinStore ⟨(.GrinClosure ⟨"$bindIO"⟩ [[(.BoxedRep .Lifted)]]), [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env6
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$bindIO"⟩ [[(.BoxedRep .Lifted)]]), [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$bindIO"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$bindIO"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$saturated"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "bind")) (.GrinBind [⟨"g", 0, (.BoxedRep .Lifted)⟩] (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"g", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])))⟩ .none

#guard sameUnfolding ⟨⟨"$partial"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "bind") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]])⟩ .none

#guard sameUnfolding ⟨⟨"$local"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$bindIO"⟩ [[(.BoxedRep .Lifted)]]), [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

/-! ## `apply-result-layout-kept` -/

def env7 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$forwarding"⟩, (1, .ResultForwarded)), (⟨"$mismatch"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$unboxed"⟩, (1, (.ResultRep .IntRep)))]), envUnfoldings := (Hs.Map.fromList [(⟨"$forwarding"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] .ResultForwarded (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList []), envStatics := (Hs.Map.fromList [("forwarded", ⟨(.GrinClosure ⟨"$forwarding"⟩ [[(.BoxedRep .Lifted)]]), []⟩), ("unboxed", ⟨(.GrinClosure ⟨"$unboxed"⟩ [[(.BoxedRep .Lifted)]]), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env7
  (.GrinBind [⟨"y", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 0))]))
  ((.GrinBind [⟨"y", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 0))])), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env7
  (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env7
  (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinApply (.ResultRep .IntRep) (.GrinGlobalValue "unboxed") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "forwarded") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$unboxed"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env7
  (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "unboxed") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]])
  ((.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "unboxed") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$unboxed"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"y", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 0))]))⟩ .none

#guard sameUnfolding ⟨⟨"$forwarding"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], .ResultForwarded, (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] .ResultForwarded (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinApply (.ResultRep .IntRep) (.GrinGlobalValue "unboxed") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "forwarded") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

#guard sameUnfolding ⟨⟨"$mismatch"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "unboxed") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]])⟩ .none

/-! ## `box-worker-changed-by-later-pass` -/

def env8 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$box"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$box_unboxed"⟩, (2, (.ResultRep .IntRep))), (⟨"$entry"⟩, (1, (.ResultRep .IntRep)))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("I#", [[.IntRep]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList [(⟨"$box"⟩, ⟨"I#", .IntRep, ⟨⟨"$box_unboxed2"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)]) (.GrinConstant [(.GrinVarValue ⟨"m", 0, .IntRep⟩)]))))⟩⟩)]), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env8
  (.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)]) (.GrinStore ⟨(.GrinConstructor "I#" 0), [(.GrinVarValue ⟨"m", 0, .IntRep⟩)]⟩))))
  ((.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)]) (.GrinStore ⟨(.GrinConstructor "I#" 0), [(.GrinVarValue ⟨"m", 0, .IntRep⟩)]⟩)))), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, .IntRep⟩])

#guard sameResult env8
  (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)]))
  ((.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)])), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, .IntRep⟩])

#guard sameResult env8
  (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinVarValue ⟨"value", 0, .IntRep⟩)])))
  ((.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed2"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$box"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, .IntRep⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)]) (.GrinStore ⟨(.GrinConstructor "I#" 0), [(.GrinVarValue ⟨"m", 0, .IntRep⟩)]⟩))))⟩ .none

#guard sameUnfolding ⟨⟨"$box_unboxed"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinBind [⟨"n", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinVarValue ⟨"y", 0, .IntRep⟩)]))⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "I#" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinVarValue ⟨"value", 0, .IntRep⟩)])))⟩ .none

/-! ## `box-worker-changed-parameters` -/

def env9 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$box"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$box_unboxed"⟩, (2, (.ResultRep .IntRep))), (⟨"$entry"⟩, (1, (.ResultRep .IntRep))), (⟨"$old"⟩, (2, (.ResultRep .IntRep)))]), envUnfoldings := (Hs.Map.fromList [(⟨"$box_unboxed"⟩, (.Unfolding [⟨"pair_field", 0, .IntRep⟩, ⟨"pair_field", 1, .IntRep⟩] (.ResultRep .IntRep) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"pair_field", 0, .IntRep⟩), (.GrinVarValue ⟨"pair_field", 1, .IntRep⟩)]))), (⟨"$old"⟩, (.Unfolding [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩] (.ResultRep .IntRep) (.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed"⟩ [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)])))]), envConstructors := (Hs.Map.fromList [("Box", [[.IntRep]]), ("Pair", [[.IntRep], [.IntRep]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList [(⟨"$box"⟩, ⟨"Box", .IntRep, ⟨⟨"$box_unboxed2"⟩, [⟨"pair", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Pair" 0) (.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"sum", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)]) (.GrinConstant [(.GrinVarValue ⟨"sum", 0, .IntRep⟩)])))⟩⟩)]), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 2 }

#guard sameResult env9
  (.GrinBind [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Pair" 0) (.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"sum", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)]) (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"sum", 0, .IntRep⟩)]⟩)))
  ((.GrinBind [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Pair" 0) (.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"sum", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)]) (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"sum", 0, .IntRep⟩)]⟩))), [⟨"pair", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env9
  (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"pair_field", 0, .IntRep⟩), (.GrinVarValue ⟨"pair_field", 1, .IntRep⟩)])
  ((.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"pair_field", 0, .IntRep⟩), (.GrinVarValue ⟨"pair_field", 1, .IntRep⟩)]), [⟨"pair_field", 0, .IntRep⟩, ⟨"pair_field", 1, .IntRep⟩])

#guard sameResult env9
  (.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed"⟩ [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)])
  ((.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)]), [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩])

#guard sameResult env9
  (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinVarValue ⟨"value", 0, .IntRep⟩)])))
  ((.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed2"⟩ [(.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)]), [⟨"pair", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$box"⟩, [⟨"pair", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Pair" 0) (.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"sum", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)]) (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"sum", 0, .IntRep⟩)]⟩)))⟩ .none

#guard sameUnfolding ⟨⟨"$box_unboxed"⟩, [⟨"pair_field", 0, .IntRep⟩, ⟨"pair_field", 1, .IntRep⟩], (.ResultRep .IntRep), (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"pair_field", 0, .IntRep⟩), (.GrinVarValue ⟨"pair_field", 1, .IntRep⟩)])⟩ (.some (.Unfolding [⟨"pair_field", 0, .IntRep⟩, ⟨"pair_field", 1, .IntRep⟩] (.ResultRep .IntRep) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"pair_field", 0, .IntRep⟩), (.GrinVarValue ⟨"pair_field", 1, .IntRep⟩)])))

#guard sameUnfolding ⟨⟨"$old"⟩, [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed"⟩ [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)])⟩ (.some (.Unfolding [⟨"left", 0, .IntRep⟩, ⟨"right", 0, .IntRep⟩] (.ResultRep .IntRep) (.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed"⟩ [(.GrinVarValue ⟨"left", 0, .IntRep⟩), (.GrinVarValue ⟨"right", 0, .IntRep⟩)])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"pair", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"pair", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinVarValue ⟨"value", 0, .IntRep⟩)])))⟩ .none

/-! ## `box-worker-direct-call` -/

def env10 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$box"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$entry"⟩, (2, (.ResultRep .IntRep))), (⟨"$fail"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[.IntRep]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList [(⟨"$box"⟩, ⟨"Box", .IntRep, ⟨⟨"$box_unboxed"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinBind [⟨"diverged", 1, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"diverged", 1, (.BoxedRep .Lifted)⟩)))⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"index", 0, .IntRep⟩)])⟩])⟩⟩)]), envDiverging := (Hs.Set.fromList [⟨"$fail"⟩]), envUniqueOffset := 1 }

#guard sameResult env10
  (.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)), [⟨"exception", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env10
  (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"index", 0, .IntRep⟩)]⟩)⟩])
  ((.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"index", 0, .IntRep⟩)]⟩)⟩]), [⟨"exception", 0, (.BoxedRep .Lifted)⟩, ⟨"index", 0, .IntRep⟩])

#guard sameResult env10
  (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinVarValue ⟨"value", 0, .IntRep⟩)])))
  ((.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]), [⟨"exception", 0, (.BoxedRep .Lifted)⟩, ⟨"index", 0, .IntRep⟩])

#guard sameUnfolding ⟨⟨"$fail"⟩, [⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$box"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"index", 0, .IntRep⟩)]⟩)⟩])⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinConstant [(.GrinVarValue ⟨"value", 0, .IntRep⟩)])))⟩ .none

/-! ## `box-worker-field-name-in-use` -/

def env11 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$box"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$entry"⟩, (2, (.ResultRep .IntRep))), (⟨"$fail"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[.IntRep]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList [(⟨"$box"⟩, ⟨"Box", .IntRep, ⟨⟨"$box_unboxed"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinBind [⟨"diverged", 1, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"diverged", 1, (.BoxedRep .Lifted)⟩)))⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"index", 0, .IntRep⟩)])⟩])⟩⟩)]), envDiverging := (Hs.Set.fromList [⟨"$fail"⟩]), envUniqueOffset := 1 }

#guard sameResult env11
  (.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)), [⟨"exception", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env11
  (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"index", 0, .IntRep⟩)]⟩)⟩])
  ((.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"index", 0, .IntRep⟩)]⟩)⟩]), [⟨"exception", 0, (.BoxedRep .Lifted)⟩, ⟨"index", 0, .IntRep⟩])

#guard sameResult env11
  (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"boxed_field", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinPrimitiveCall .IntRep "-#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinVarValue ⟨"boxed_field", 0, .IntRep⟩)]))))
  ((.GrinBind [⟨"boxed_field", 1, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$box_unboxed"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinConstant [(.GrinVarValue ⟨"boxed_field", 1, .IntRep⟩)]) (.GrinBind [⟨"boxed_field", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinPrimitiveCall .IntRep "-#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinVarValue ⟨"boxed_field", 0, .IntRep⟩)])))), [⟨"exception", 0, (.BoxedRep .Lifted)⟩, ⟨"index", 0, .IntRep⟩])

#guard sameUnfolding ⟨⟨"$fail"⟩, [⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$box"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"index", 0, .IntRep⟩)]⟩)⟩])⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$box"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, .IntRep⟩] (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"boxed_field", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinPrimitiveCall .IntRep "-#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinVarValue ⟨"boxed_field", 0, .IntRep⟩)]))))⟩ .none

/-! ## `case-binder-evaluated` -/

def env12 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[.IntRep]]), ("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env12
  (.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinCase (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩) ⟨"w", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"w", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"inner", 0, .IntRep⟩] (.GrinCase (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩) ⟨"w2", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"m", 0, .IntRep⟩], (.GrinConstant [(.GrinVarValue ⟨"m", 0, .IntRep⟩)])⟩]) (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"inner", 0, .IntRep⟩)]⟩) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)]⟩))))⟩, ⟨.GrinDefaultAlt, [], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩))⟩]))
  ((.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinCase (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩) ⟨"w", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"w", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"inner", 0, .IntRep⟩] (.GrinConstant [(.GrinVarValue ⟨"n", 0, .IntRep⟩)]) (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"inner", 0, .IntRep⟩)]⟩) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)]⟩))))⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩)])⟩])), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"v", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinCase (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩) ⟨"w", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"w", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"inner", 0, .IntRep⟩] (.GrinCase (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩) ⟨"w2", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"m", 0, .IntRep⟩], (.GrinConstant [(.GrinVarValue ⟨"m", 0, .IntRep⟩)])⟩]) (.GrinBind [⟨"boxed", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"inner", 0, .IntRep⟩)]⟩) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)]⟩))))⟩, ⟨.GrinDefaultAlt, [], (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"v", 0, (.BoxedRep .Lifted)⟩))⟩]))⟩ .none

/-! ## `case-known-constructor` -/

def env13 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$default"⟩, (0, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$eq"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$literal"⟩, (0, (.ResultRep .IntRep))), (⟨"$local"⟩, (0, (.ResultRep .IntRep))), (⟨"$method"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$ne"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[.IntRep]]), ("Dict", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), ("Nil", [])]), envStatics := (Hs.Map.fromList [("Nil", ⟨(.GrinConstructor "Nil" 0), []⟩), ("dict", ⟨(.GrinConstructor "Dict" 0), [(.GrinGlobalValue "eq"), (.GrinGlobalValue "ne")]⟩), ("eq", ⟨(.GrinClosure ⟨"$eq"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩), ("ne", ⟨(.GrinClosure ⟨"$ne"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env13
  (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env13
  (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)), [⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env13
  (.GrinBind [⟨"d", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "dict")) (.GrinCase (.GrinVarValue ⟨"d", 0, (.BoxedRep .Lifted)⟩) ⟨"dictionary", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Dict" 0), [⟨"m0", 0, (.BoxedRep .Lifted)⟩, ⟨"m1", 0, (.BoxedRep .Lifted)⟩], (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"m1", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"g", 0, (.BoxedRep .Lifted)⟩] (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"g", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])))⟩]))
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ne"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env13
  (.GrinBind [⟨"b", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinLitValue (.GrinLitInt .IntRep 7))]⟩) (.GrinCase (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩) ⟨"boxed", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Nil" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 0))])⟩, ⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinConstant [(.GrinVarValue ⟨"n", 0, .IntRep⟩)])⟩]))
  ((.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 7))]), [])

#guard sameResult env13
  (.GrinCase (.GrinGlobalValue "Nil") ⟨"scrutinee", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"n", 0, .IntRep⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"scrutinee", 0, (.BoxedRep .Lifted)⟩)])⟩])
  ((.GrinConstant [(.GrinGlobalValue "Nil")]), [])

#guard sameResult env13
  (.GrinCase (.GrinLitValue (.GrinLitInt .IntRep 2)) ⟨"n", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 10))])⟩, ⟨(.GrinLitAlt (.GrinLitInt .IntRep 2)), [], (.GrinConstant [(.GrinVarValue ⟨"n", 0, .IntRep⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 30))])⟩])
  ((.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 2))]), [])

#guard sameUnfolding ⟨⟨"$eq"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$ne"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$method"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"d", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "dict")) (.GrinCase (.GrinVarValue ⟨"d", 0, (.BoxedRep .Lifted)⟩) ⟨"dictionary", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Dict" 0), [⟨"m0", 0, (.BoxedRep .Lifted)⟩, ⟨"m1", 0, (.BoxedRep .Lifted)⟩], (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"m1", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"g", 0, (.BoxedRep .Lifted)⟩] (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"g", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])))⟩]))⟩ .none

#guard sameUnfolding ⟨⟨"$local"⟩, [], (.ResultRep .IntRep), (.GrinBind [⟨"b", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinLitValue (.GrinLitInt .IntRep 7))]⟩) (.GrinCase (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩) ⟨"boxed", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Nil" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 0))])⟩, ⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinConstant [(.GrinVarValue ⟨"n", 0, .IntRep⟩)])⟩]))⟩ .none

#guard sameUnfolding ⟨⟨"$default"⟩, [], (.ResultRep (.BoxedRep .Lifted)), (.GrinCase (.GrinGlobalValue "Nil") ⟨"scrutinee", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Box" 0), [⟨"n", 0, .IntRep⟩], (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"n", 0, .IntRep⟩)]⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinVarValue ⟨"scrutinee", 0, (.BoxedRep .Lifted)⟩)])⟩])⟩ .none

#guard sameUnfolding ⟨⟨"$literal"⟩, [], (.ResultRep .IntRep), (.GrinCase (.GrinLitValue (.GrinLitInt .IntRep 2)) ⟨"n", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 10))])⟩, ⟨(.GrinLitAlt (.GrinLitInt .IntRep 2)), [], (.GrinConstant [(.GrinVarValue ⟨"n", 0, .IntRep⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 30))])⟩])⟩ .none

/-! ## `case-of-constructor-tails` -/

def env14 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$sign"⟩, (1, (.ResultRep .IntRep)))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("EQ", []), ("GT", []), ("LT", [])]), envStatics := (Hs.Map.fromList [("EQ", ⟨(.GrinConstructor "EQ" 0), []⟩), ("GT", ⟨(.GrinConstructor "GT" 0), []⟩), ("LT", ⟨(.GrinConstructor "LT" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env14
  (.GrinBind [⟨"order", 0, (.BoxedRep .Lifted)⟩] (.GrinBind [⟨"case_value", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "<#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 0))]) (.GrinCase (.GrinVarValue ⟨"case_value", 0, .IntRep⟩) ⟨"negative", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinConstant [(.GrinGlobalValue "LT")])⟩, ⟨.GrinDefaultAlt, [], (.GrinCase (.GrinVarValue ⟨"value", 0, .IntRep⟩) ⟨"zero", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "EQ")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "GT")])⟩])⟩])) (.GrinCase (.GrinVarValue ⟨"order", 0, (.BoxedRep .Lifted)⟩) ⟨"selected", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "LT" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 1))])⟩, ⟨(.GrinDataAlt "EQ" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 2))])⟩, ⟨(.GrinDataAlt "GT" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 3))])⟩]))
  ((.GrinBind [⟨"order", 0, (.BoxedRep .Lifted)⟩] (.GrinBind [⟨"case_value", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "<#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 0))]) (.GrinCase (.GrinVarValue ⟨"case_value", 0, .IntRep⟩) ⟨"negative", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinConstant [(.GrinGlobalValue "LT")])⟩, ⟨.GrinDefaultAlt, [], (.GrinCase (.GrinVarValue ⟨"value", 0, .IntRep⟩) ⟨"zero", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "EQ")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "GT")])⟩])⟩])) (.GrinCase (.GrinVarValue ⟨"order", 0, (.BoxedRep .Lifted)⟩) ⟨"selected", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "LT" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 1))])⟩, ⟨(.GrinDataAlt "EQ" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 2))])⟩, ⟨(.GrinDataAlt "GT" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 3))])⟩])), [⟨"value", 0, .IntRep⟩])

#guard sameUnfolding ⟨⟨"$sign"⟩, [⟨"value", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinBind [⟨"order", 0, (.BoxedRep .Lifted)⟩] (.GrinBind [⟨"case_value", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "<#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 0))]) (.GrinCase (.GrinVarValue ⟨"case_value", 0, .IntRep⟩) ⟨"negative", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 1)), [], (.GrinConstant [(.GrinGlobalValue "LT")])⟩, ⟨.GrinDefaultAlt, [], (.GrinCase (.GrinVarValue ⟨"value", 0, .IntRep⟩) ⟨"zero", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinGlobalValue "EQ")])⟩, ⟨.GrinDefaultAlt, [], (.GrinConstant [(.GrinGlobalValue "GT")])⟩])⟩])) (.GrinCase (.GrinVarValue ⟨"order", 0, (.BoxedRep .Lifted)⟩) ⟨"selected", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "LT" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 1))])⟩, ⟨(.GrinDataAlt "EQ" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 2))])⟩, ⟨(.GrinDataAlt "GT" 0), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 3))])⟩]))⟩ .none

/-! ## `case-selected-call` -/

def env15 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$next"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$run"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Done", [])]), envStatics := (Hs.Map.fromList [("Done", ⟨(.GrinConstructor "Done" 0), []⟩), ("done", ⟨(.GrinConstructor "Done" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env15
  (.GrinConstant [(.GrinGlobalValue "done")])
  ((.GrinConstant [(.GrinGlobalValue "done")]), [])

#guard sameResult env15
  (.GrinBind [⟨"function", 0, (.BoxedRep .Lifted)⟩] (.GrinCase (.GrinVarValue ⟨"choose", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinClosure ⟨"$next"⟩ [[.IntRep]]), []⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinClosure ⟨"$next"⟩ [[.IntRep]]), []⟩)⟩]) (.GrinBind [] (.GrinPrimitiveCall (.TupleRep []) "writeIntArray#" [(.GrinVarValue ⟨"array", 0, (.BoxedRep .Unlifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 0)), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"function", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"choose", 0, .IntRep⟩)]])))
  ((.GrinCase (.GrinVarValue ⟨"choose", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinBind [] (.GrinPrimitiveCall (.TupleRep []) "writeIntArray#" [(.GrinVarValue ⟨"array", 0, (.BoxedRep .Unlifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 0)), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$next"⟩ [(.GrinVarValue ⟨"choose", 0, .IntRep⟩)]))⟩, ⟨.GrinDefaultAlt, [], (.GrinBind [] (.GrinPrimitiveCall (.TupleRep []) "writeIntArray#" [(.GrinVarValue ⟨"array", 0, (.BoxedRep .Unlifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 0)), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$next"⟩ [(.GrinVarValue ⟨"choose", 0, .IntRep⟩)]))⟩]), [⟨"array", 0, (.BoxedRep .Unlifted)⟩, ⟨"choose", 0, .IntRep⟩])

#guard sameUnfolding ⟨⟨"$next"⟩, [⟨"x", 0, .IntRep⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinConstant [(.GrinGlobalValue "done")])⟩ .none

#guard sameUnfolding ⟨⟨"$run"⟩, [⟨"choose", 0, .IntRep⟩, ⟨"array", 0, (.BoxedRep .Unlifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"function", 0, (.BoxedRep .Lifted)⟩] (.GrinCase (.GrinVarValue ⟨"choose", 0, .IntRep⟩) ⟨"selected", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinStore ⟨(.GrinClosure ⟨"$next"⟩ [[.IntRep]]), []⟩)⟩, ⟨.GrinDefaultAlt, [], (.GrinStore ⟨(.GrinClosure ⟨"$next"⟩ [[.IntRep]]), []⟩)⟩]) (.GrinBind [] (.GrinPrimitiveCall (.TupleRep []) "writeIntArray#" [(.GrinVarValue ⟨"array", 0, (.BoxedRep .Unlifted)⟩), (.GrinLitValue (.GrinLitInt .IntRep 0)), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"function", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"choose", 0, .IntRep⟩)]])))⟩ .none

/-! ## `default-case-call` -/

def env16 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$source"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[(.BoxedRep .Lifted)]]), ("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env16
  (.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)]⟩))
  ((.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)]⟩)), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env16
  (.GrinBind [⟨"result", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$source"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCase (.GrinVarValue ⟨"result", 0, (.BoxedRep .Lifted)⟩) ⟨"value", 0, (.BoxedRep .Lifted)⟩ [⟨.GrinDefaultAlt, [], (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩)]⟩))⟩]))
  ((.GrinBind [⟨"result", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$source"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"result", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)]) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩)]⟩)))), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$source"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"value", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)]⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"result", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$source"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCase (.GrinVarValue ⟨"result", 0, (.BoxedRep .Lifted)⟩) ⟨"value", 0, (.BoxedRep .Lifted)⟩ [⟨.GrinDefaultAlt, [], (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"value", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩)]⟩))⟩]))⟩ .none

/-! ## `eval-known-value` -/

def env17 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$caf"⟩, (0, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$code"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$entry"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$code"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinConstant [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList [("Triple", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), ("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩), ("caf", ⟨(.GrinThunk ⟨"$caf"⟩), []⟩), ("fn", ⟨(.GrinClosure ⟨"$code"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env17
  (.GrinConstant [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinConstant [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env17
  (.GrinConstant [(.GrinGlobalValue "Unit")])
  ((.GrinConstant [(.GrinGlobalValue "Unit")]), [])

#guard sameResult env17
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "fn")) (.GrinBind [⟨"u", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "Unit")) (.GrinBind [⟨"c", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "caf")) (.GrinBind [⟨"local", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$caf"⟩), []⟩) (.GrinBind [⟨"l", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"local", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"e", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"t", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"e", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Triple" 0), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"u", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinStore ⟨(.GrinConstructor "Triple" 0), [(.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"l", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩)]⟩)))))))))
  ((.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinGlobalValue "fn")]) (.GrinBind [⟨"u", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinGlobalValue "Unit")]) (.GrinBind [⟨"c", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "caf")) (.GrinBind [⟨"local", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$caf"⟩), []⟩) (.GrinBind [⟨"l", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"local", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"e", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"t", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"e", 0, (.BoxedRep .Lifted)⟩)]) (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Triple" 0), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"u", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinStore ⟨(.GrinConstructor "Triple" 0), [(.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"l", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩)]⟩))))))))), [⟨"t", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$code"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinConstant [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinConstant [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$caf"⟩, [], (.ResultRep (.BoxedRep .Lifted)), (.GrinConstant [(.GrinGlobalValue "Unit")])⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"t", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "fn")) (.GrinBind [⟨"u", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "Unit")) (.GrinBind [⟨"c", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinGlobalValue "caf")) (.GrinBind [⟨"local", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$caf"⟩), []⟩) (.GrinBind [⟨"l", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"local", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"e", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"t", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"again", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"e", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Triple" 0), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"u", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinStore ⟨(.GrinConstructor "Triple" 0), [(.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"l", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"again", 0, (.BoxedRep .Lifted)⟩)]⟩)))))))))⟩ .none

/-! ## `inline-leaf-diverging-call` -/

def env18 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$check"⟩, (2, (.ResultRep .IntRep))), (⟨"$entry"⟩, (2, (.ResultRep .IntRep))), (⟨"$fail"⟩, (1, (.ResultRep .IntRep)))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList [⟨"$fail"⟩]), envUniqueOffset := 1 }

#guard sameResult env18
  (.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩))
  ((.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)), [⟨"exception", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env18
  (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep .IntRep) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))])⟩])
  ((.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep .IntRep) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))])⟩]), [⟨"exception", 0, (.BoxedRep .Lifted)⟩, ⟨"index", 0, .IntRep⟩])

#guard sameResult env18
  (.GrinBind [⟨"next", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$check"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"problem", 0, (.BoxedRep .Lifted)⟩)]) (.GrinPrimitiveCall .IntRep "*#" [(.GrinVarValue ⟨"next", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 2))]))
  ((.GrinBind [⟨"next", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$check"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"problem", 0, (.BoxedRep .Lifted)⟩)]) (.GrinPrimitiveCall .IntRep "*#" [(.GrinVarValue ⟨"next", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 2))])), [⟨"index", 0, .IntRep⟩, ⟨"problem", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$fail"⟩, [⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinThrow (.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩))⟩ .none

#guard sameUnfolding ⟨⟨"$check"⟩, [⟨"index", 0, .IntRep⟩, ⟨"exception", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinCase (.GrinVarValue ⟨"index", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinCall (.ResultRep .IntRep) ⟨"$fail"⟩ [(.GrinVarValue ⟨"exception", 0, (.BoxedRep .Lifted)⟩)])⟩, ⟨.GrinDefaultAlt, [], (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))])⟩])⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"index", 0, .IntRep⟩, ⟨"problem", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinBind [⟨"next", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$check"⟩ [(.GrinVarValue ⟨"index", 0, .IntRep⟩), (.GrinVarValue ⟨"problem", 0, (.BoxedRep .Lifted)⟩)]) (.GrinPrimitiveCall .IntRep "*#" [(.GrinVarValue ⟨"next", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 2))]))⟩ .none

/-! ## `inline-leaf-nested` -/

def env19 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (1, (.ResultRep .IntRep))), (⟨"$inner"⟩, (1, (.ResultRep .IntRep))), (⟨"$outer"⟩, (1, (.ResultRep .IntRep)))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Unit", [])]), envStatics := (Hs.Map.fromList [("Unit", ⟨(.GrinConstructor "Unit" 0), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env19
  (.GrinCase (.GrinVarValue ⟨"value", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 1))])⟩, ⟨.GrinDefaultAlt, [], (.GrinPrimitiveCall .IntRep "*#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 2))])⟩])
  ((.GrinCase (.GrinVarValue ⟨"value", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 1))])⟩, ⟨.GrinDefaultAlt, [], (.GrinPrimitiveCall .IntRep "*#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 2))])⟩]), [⟨"value", 0, .IntRep⟩])

#guard sameResult env19
  (.GrinBind [⟨"next", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep .IntRep) ⟨"$inner"⟩ [(.GrinVarValue ⟨"next", 0, .IntRep⟩)]))
  ((.GrinBind [⟨"next", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep .IntRep) ⟨"$inner"⟩ [(.GrinVarValue ⟨"next", 0, .IntRep⟩)])), [⟨"value", 0, .IntRep⟩])

#guard sameResult env19
  (.GrinBind [⟨"result", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$outer"⟩ [(.GrinVarValue ⟨"value", 0, .IntRep⟩)]) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"result", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 3))]))
  ((.GrinBind [⟨"result", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$outer"⟩ [(.GrinVarValue ⟨"value", 0, .IntRep⟩)]) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"result", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 3))])), [⟨"value", 0, .IntRep⟩])

#guard sameUnfolding ⟨⟨"$inner"⟩, [⟨"value", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinCase (.GrinVarValue ⟨"value", 0, .IntRep⟩) ⟨"checked", 0, .IntRep⟩ [⟨(.GrinLitAlt (.GrinLitInt .IntRep 0)), [], (.GrinConstant [(.GrinLitValue (.GrinLitInt .IntRep 1))])⟩, ⟨.GrinDefaultAlt, [], (.GrinPrimitiveCall .IntRep "*#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 2))])⟩])⟩ .none

#guard sameUnfolding ⟨⟨"$outer"⟩, [⟨"value", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinBind [⟨"next", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"value", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep .IntRep) ⟨"$inner"⟩ [(.GrinVarValue ⟨"next", 0, .IntRep⟩)]))⟩ .none

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"value", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinBind [⟨"result", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$outer"⟩ [(.GrinVarValue ⟨"value", 0, .IntRep⟩)]) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"result", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 3))]))⟩ .none

/-! ## `inline-single-operation` -/

def env20 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$applied"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$chain"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$cons"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$copy"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$flip"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$forward"⟩, (1, (.ResultRep .IntRep))), (⟨"$forwarder"⟩, (1, .ResultForwarded)), (⟨"$forwarding"⟩, (1, .ResultForwarded)), (⟨"$known"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$loop"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$ping"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$plus"⟩, (2, (.ResultRep .IntRep))), (⟨"$pong"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$primitive"⟩, (1, (.ResultRep .IntRep))), (⟨"$recursive"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$second"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$static"⟩, (1, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$store"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$wrap"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$cons"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩))), (⟨"$flip"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$forward"⟩, (.Unfolding [⟨"a", 0, (.BoxedRep .Lifted)⟩] (.ResultRep .IntRep) (.GrinCall (.ResultRep .IntRep) ⟨"$forwarder"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$forwarder"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] .ResultForwarded (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$forwarding"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] .ResultForwarded (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$loop"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$ping"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$pong"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$plus"⟩, (.Unfolding [⟨"a", 0, .IntRep⟩, ⟨"b", 0, .IntRep⟩] (.ResultRep .IntRep) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"a", 0, .IntRep⟩), (.GrinVarValue ⟨"b", 0, .IntRep⟩)]))), (⟨"$pong"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$second"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$static"⟩, (.Unfolding [⟨"a", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$wrap"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]))), (⟨"$store"⟩, (.Unfolding [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)])))]), envConstructors := (Hs.Map.fromList [("Cons", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]])]), envStatics := (Hs.Map.fromList [("cons", ⟨(.GrinClosure ⟨"$cons"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩)]), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env20
  (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)
  ((.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]), [⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"a", 0, .IntRep⟩), (.GrinVarValue ⟨"b", 0, .IntRep⟩)])
  ((.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"a", 0, .IntRep⟩), (.GrinVarValue ⟨"b", 0, .IntRep⟩)]), [⟨"a", 0, .IntRep⟩, ⟨"b", 0, .IntRep⟩])

#guard sameResult env20
  (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinGlobalValue "cons")]⟩)
  ((.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinGlobalValue "cons")]⟩), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$pong"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$pong"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$flip"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinGlobalValue "cons")])
  ((.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinGlobalValue "cons"), (.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinBind [⟨"c", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$second"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]))
  ((.GrinBind [⟨"c", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]) (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]⟩)), [⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$plus"⟩ [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep .IntRep) ⟨"$plus"⟩ [(.GrinVarValue ⟨"m", 0, .IntRep⟩), (.GrinVarValue ⟨"m", 0, .IntRep⟩)]))
  ((.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"m", 0, .IntRep⟩), (.GrinVarValue ⟨"m", 0, .IntRep⟩)])), [⟨"n", 0, .IntRep⟩])

#guard sameResult env20
  (.GrinBind [⟨"p", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCase (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩) ⟨"pair", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Cons" 0), [⟨"h", 0, (.BoxedRep .Lifted)⟩, ⟨"t", 0, (.BoxedRep .Lifted)⟩], (.GrinConstant [(.GrinVarValue ⟨"t", 0, (.BoxedRep .Lifted)⟩)])⟩]))
  ((.GrinConstant [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]), [⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "cons") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])
  ((.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinBind [⟨"b", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]))
  ((.GrinBind [⟨"b", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)])), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep .IntRep) ⟨"$forwarder"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep .IntRep) ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env20
  (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$wrap"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])
  ((.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$wrap"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]), [⟨"a", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$cons"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)))

#guard sameUnfolding ⟨⟨"$second"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$plus"⟩, [⟨"a", 0, .IntRep⟩, ⟨"b", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"a", 0, .IntRep⟩), (.GrinVarValue ⟨"b", 0, .IntRep⟩)])⟩ (.some (.Unfolding [⟨"a", 0, .IntRep⟩, ⟨"b", 0, .IntRep⟩] (.ResultRep .IntRep) (.GrinPrimitiveCall .IntRep "+#" [(.GrinVarValue ⟨"a", 0, .IntRep⟩), (.GrinVarValue ⟨"b", 0, .IntRep⟩)])))

#guard sameUnfolding ⟨⟨"$wrap"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinStore ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinGlobalValue "cons")]⟩)⟩ .none

#guard sameUnfolding ⟨⟨"$flip"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$loop"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$ping"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$pong"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$pong"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$pong"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$forwarding"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], .ResultForwarded, (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] .ResultForwarded (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$forwarder"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], .ResultForwarded, (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩] .ResultForwarded (.GrinCall .ResultForwarded ⟨"$forwarding"⟩ [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$store"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$chain"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$flip"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinGlobalValue "cons")])⟩ .none

#guard sameUnfolding ⟨⟨"$copy"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"c", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$second"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"c", 0, (.BoxedRep .Lifted)⟩)]))⟩ .none

#guard sameUnfolding ⟨⟨"$primitive"⟩, [⟨"n", 0, .IntRep⟩], (.ResultRep .IntRep), (.GrinBind [⟨"m", 0, .IntRep⟩] (.GrinCall (.ResultRep .IntRep) ⟨"$plus"⟩ [(.GrinVarValue ⟨"n", 0, .IntRep⟩), (.GrinLitValue (.GrinLitInt .IntRep 1))]) (.GrinCall (.ResultRep .IntRep) ⟨"$plus"⟩ [(.GrinVarValue ⟨"m", 0, .IntRep⟩), (.GrinVarValue ⟨"m", 0, .IntRep⟩)]))⟩ .none

#guard sameUnfolding ⟨⟨"$known"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"p", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$cons"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCase (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩) ⟨"pair", 0, (.BoxedRep .Lifted)⟩ [⟨(.GrinDataAlt "Cons" 0), [⟨"h", 0, (.BoxedRep .Lifted)⟩, ⟨"t", 0, (.BoxedRep .Lifted)⟩], (.GrinConstant [(.GrinVarValue ⟨"t", 0, (.BoxedRep .Lifted)⟩)])⟩]))⟩ .none

#guard sameUnfolding ⟨⟨"$applied"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩, ⟨"b", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinGlobalValue "cons") [[(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)], [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]])⟩ .none

#guard sameUnfolding ⟨⟨"$recursive"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"b", 0, (.BoxedRep .Lifted)⟩] (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$loop"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)]) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$ping"⟩ [(.GrinVarValue ⟨"b", 0, (.BoxedRep .Lifted)⟩)]))⟩ .none

#guard sameUnfolding ⟨⟨"$forward"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩], (.ResultRep .IntRep), (.GrinCall (.ResultRep .IntRep) ⟨"$forwarder"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"a", 0, (.BoxedRep .Lifted)⟩] (.ResultRep .IntRep) (.GrinCall (.ResultRep .IntRep) ⟨"$forwarder"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])))

#guard sameUnfolding ⟨⟨"$static"⟩, [⟨"a", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$wrap"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])⟩ (.some (.Unfolding [⟨"a", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinCall (.ResultRep (.BoxedRep .Lifted)) ⟨"$wrap"⟩ [(.GrinVarValue ⟨"a", 0, (.BoxedRep .Lifted)⟩)])))

/-! ## `single-entry-application` -/

def env21 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$fetched"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$pair"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$partial"⟩, (2, (.ResultRep (.BoxedRep .Lifted)))), (⟨"$shared"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList [(⟨"$pair"⟩, (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩))), (⟨"$partial"⟩, (.Unfolding [⟨"f", 0, (.BoxedRep .Lifted)⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]])))]), envConstructors := (Hs.Map.fromList [("Pair", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env21
  (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)
  ((.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env21
  (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]])
  ((.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]]), [⟨"f", 0, (.BoxedRep .Lifted)⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env21
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$partial"⟩), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"p", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalSingleEntry (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]]))))
  ((.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩), [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env21
  (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$partial"⟩), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"second", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"second", 0, (.BoxedRep .Lifted)⟩)]⟩)))))
  ((.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$partial"⟩), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"second", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"second", 0, (.BoxedRep .Lifted)⟩)]⟩))))), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameResult env21
  (.GrinBind [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.GrinFetch (.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)]]) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩)) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]]))
  ((.GrinBind [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.GrinFetch (.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)]]) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)), [⟨"p", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$pair"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)⟩ (.some (.Unfolding [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]⟩)))

#guard sameUnfolding ⟨⟨"$partial"⟩, [⟨"f", 0, (.BoxedRep .Lifted)⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]])⟩ (.some (.Unfolding [⟨"f", 0, (.BoxedRep .Lifted)⟩, ⟨"x", 0, (.BoxedRep .Lifted)⟩] (.ResultRep (.BoxedRep .Lifted)) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]])))

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$partial"⟩), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"p", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalSingleEntry (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]]))))⟩ .none

#guard sameUnfolding ⟨⟨"$shared"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"f", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]]), []⟩) (.GrinBind [⟨"thunk", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinThunk ⟨"$partial"⟩), [(.GrinVarValue ⟨"f", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"first", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinBind [⟨"second", 0, (.BoxedRep .Lifted)⟩] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"thunk", 0, (.BoxedRep .Lifted)⟩)) (.GrinStore ⟨(.GrinConstructor "Pair" 0), [(.GrinVarValue ⟨"first", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"second", 0, (.BoxedRep .Lifted)⟩)]⟩)))))⟩ .none

#guard sameUnfolding ⟨⟨"$fetched"⟩, [⟨"p", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.GrinFetch (.GrinClosure ⟨"$pair"⟩ [[(.BoxedRep .Lifted)]]) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩)) (.GrinApply (.ResultRep (.BoxedRep .Lifted)) (.GrinVarValue ⟨"p", 0, (.BoxedRep .Lifted)⟩) [[(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]]))⟩ .none

/-! ## `store-rec-split` -/

def env22 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (1, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[(.BoxedRep .Lifted)]]), ("Cons", [[(.BoxedRep .Lifted)], [(.BoxedRep .Lifted)]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env22
  (.GrinStoreRec [(⟨"unused", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"boxed", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"ones", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"twos", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"twos", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"dead", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩)] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)))
  ((.GrinStoreRec [(⟨"ones", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"twos", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"twos", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩)] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩)), [⟨"x", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinStoreRec [(⟨"unused", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"boxed", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"ones", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"twos", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"twos", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Cons" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩), (.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩), (⟨"dead", 0, (.BoxedRep .Lifted)⟩, ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"ones", 0, (.BoxedRep .Lifted)⟩)]⟩)] (.GrinEval .EvalUpdate (.BoxedRep .Lifted) (.GrinVarValue ⟨"boxed", 0, (.BoxedRep .Lifted)⟩)))⟩ .none

/-! ## `reused-binder` -/

def env23 : Env := { envFunctions := (Hs.Map.fromList [(⟨"$entry"⟩, (2, (.ResultRep (.BoxedRep .Lifted))))]), envUnfoldings := (Hs.Map.fromList []), envConstructors := (Hs.Map.fromList [("Box", [[(.BoxedRep .Lifted)]])]), envStatics := (Hs.Map.fromList []), envKnown := (Hs.Map.fromList []), envEvaluated := (Hs.Set.fromList []), envPointers := (Hs.Map.fromList []), envPointerVars := (Hs.Set.fromList []), envBoxWorkers := (Hs.Map.fromList []), envDiverging := (Hs.Set.fromList []), envUniqueOffset := 1 }

#guard sameResult env23
  (.GrinBind [⟨"q", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]) (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"q", 0, (.BoxedRep .Lifted)⟩))))
  ((.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]), [⟨"y", 0, (.BoxedRep .Lifted)⟩])

#guard sameUnfolding ⟨⟨"$entry"⟩, [⟨"x", 0, (.BoxedRep .Lifted)⟩, ⟨"y", 0, (.BoxedRep .Lifted)⟩], (.ResultRep (.BoxedRep .Lifted)), (.GrinBind [⟨"q", 0, (.BoxedRep .Lifted)⟩] (.GrinStore ⟨(.GrinConstructor "Box" 0), [(.GrinVarValue ⟨"x", 0, (.BoxedRep .Lifted)⟩)]⟩) (.GrinBind [⟨"x", 0, (.BoxedRep .Lifted)⟩] (.GrinConstant [(.GrinVarValue ⟨"y", 0, (.BoxedRep .Lifted)⟩)]) (.GrinFetch (.GrinConstructor "Box" 0) (.GrinVarValue ⟨"q", 0, (.BoxedRep .Lifted)⟩))))⟩ .none

end Compare.Fixtures
