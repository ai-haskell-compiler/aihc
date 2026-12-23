import Hs
import Aihc.Grin.Analysis
import Aihc.Grin.Syntax

/-!
# The Lean translation of `Aihc.Grin.Simplify`

`aihc-lean` wrote this file from the Haskell module. Do not edit it.
Run `scripts/regenerate.sh` to write it again.
-/

set_option linter.unusedVariables false

namespace Aihc.Grin.Simplify
open Aihc.Grin.Analysis Aihc.Grin.Syntax

/-- `Aihc.Grin.Simplify.Unfolding` -/
inductive Unfolding where
  | Unfolding : List GrinVar → GrinResultRep → GrinExpr → Unfolding

/-- `Aihc.Grin.Simplify.BoxWorker` -/
structure BoxWorker where
  boxWorkerConstructor : Hs.Text
  boxWorkerFieldRep : GrinRep
  boxWorkerFunction : GrinFunction

/-- `Aihc.Grin.Simplify.Env` -/
structure Env where
  envFunctions : (Hs.Map FunctionName) (Int × GrinResultRep)
  envUnfoldings : (Hs.Map FunctionName) Unfolding
  envConstructors : (Hs.Map Hs.Text) (List (List GrinRep))
  envStatics : (Hs.Map Hs.Text) GrinNode
  envKnown : (Hs.Map GrinVar) GrinNode
  envEvaluated : Hs.Set GrinVar
  envPointers : (Hs.Map (Hs.Text × (List GrinVar))) GrinVar
  envPointerVars : Hs.Set GrinVar
  envBoxWorkers : (Hs.Map FunctionName) BoxWorker
  envDiverging : Hs.Set FunctionName
  envUniqueOffset : Int

/-- `Aihc.Grin.Simplify.unboxedCase` / `isCaseValue` -/
def unboxedCase_isCaseValue (expression : GrinExpr) : Bool :=
  match expression with
  | .GrinCase _ _ _ => true
  | .GrinBind _ _ inner => unboxedCase_isCaseValue inner
  | _ => false

/-- `Aihc.Grin.Simplify.unboxedCall` -/
def unboxedCall (env : Env) (vars : List GrinVar) (value : GrinExpr) (body : GrinExpr) : Option GrinExpr :=
  match vars, value with
  | [var], .GrinCall resultRep name arguments =>
    if resultRep == liftedResultRep then
      match Hs.Map.lookup name env.envBoxWorkers with
      | .some worker =>
        let field :=
          GrinVar.mk
            (var.grinVarName ++ "_field")
            (var.grinVarUnique + env.envUniqueOffset)
            worker.boxWorkerFieldRep
        let box :=
          GrinExpr.GrinStore
            (GrinNode.mk
               (GrinNodeTag.GrinConstructor worker.boxWorkerConstructor 0)
               [GrinValue.GrinVarValue field])
        .some
          (GrinExpr.GrinBind
             [field]
             (GrinExpr.GrinCall
                (GrinResultRep.ResultRep worker.boxWorkerFieldRep)
                worker.boxWorkerFunction.grinFunctionName
                arguments)
             (GrinExpr.GrinBind [var] box body))
      | _ => .none
    else .none
  | _, _ => .none

/-- `Aihc.Grin.Simplify.selectAlternative` / `sameRep` -/
def selectAlternative_sameRep (var : GrinVar) (value : GrinValue) : Bool :=
  var.grinVarRuntimeRep == (grinValueRuntimeRep value)

/-- `Aihc.Grin.Simplify.pointerKey` / `fieldVar` -/
def pointerKey_fieldVar (value : GrinValue) : Option GrinVar :=
  match value with
  | .GrinVarValue var => .some var
  | _ => .none

/-- `Aihc.Grin.Simplify.pointerKey` -/
def pointerKey (node : GrinNode) : Option (Hs.Text × (List GrinVar)) :=
  match node with
  | .mk (.GrinConstructor name 0) (fields@(_ :: _)) =>
    (name, ·) <$> (Hs.traverse pointerKey_fieldVar fields)
  | _ => .none

/-- `Aihc.Grin.Simplify.knownPointer` -/
def knownPointer (env : Env) (node : GrinNode) : Option GrinVar :=
  (pointerKey node) >>= (fun item => Hs.Map.lookup item env.envPointers)

/-- `Aihc.Grin.Simplify.knownNode` -/
def knownNode (env : Env) (value : GrinValue) : Option GrinNode :=
  match value with
  | .GrinVarValue var => Hs.Map.lookup var env.envKnown
  | .GrinGlobalValue name => Hs.Map.lookup name env.envStatics
  | .GrinLitValue _ => .none

/-- `Aihc.Grin.Simplify.know` -/
def know (var : GrinVar) (node : GrinNode) (env : Env) : Env :=
  let known := { env with envKnown := Hs.Map.insert var node env.envKnown }
  let scrutinee' := pointerKey node
  match scrutinee' with
  | .some key =>
    if Hs.Map.notMember key env.envPointers then
      { known with
          envPointers := Hs.Map.insert key var env.envPointers,
          envPointerVars :=
            Hs.Set.insert var (Hs.foldl' (Hs.flip Hs.Set.insert) env.envPointerVars (Prod.snd key))
        }
    else known
  | _ => known

/-- `Aihc.Grin.Simplify.isValueNode` -/
def isValueNode (node : GrinNode) : Bool :=
  match node.grinNodeTag with
  | .GrinThunk _ => false
  | .GrinConstructor _ _ => true
  | .GrinClosure _ _ => true

/-- `Aihc.Grin.Simplify.isPureExpression` -/
def isPureExpression (expression : GrinExpr) : Bool :=
  match expression with
  | .GrinStore _ => true
  | .GrinConstant _ => true
  | _ => false

/-- `Aihc.Grin.Simplify.isEvaluated` -/
def isEvaluated (env : Env) (value : GrinValue) : Bool :=
  match knownNode env value with
  | .some node => isValueNode node
  | .none =>
    match value with
    | .GrinVarValue var => Hs.Set.member var env.envEvaluated
    | _ => false

/-- `Aihc.Grin.Simplify.isDataAlt` -/
def isDataAlt (name : Hs.Text) (altCon : GrinAltCon) : Bool :=
  match altCon with
  | .GrinDataAlt candidate _ => candidate == name
  | _ => false

/-- `Aihc.Grin.Simplify.inlineCall` / `substitute` -/
def inlineCall_substitute (substitution : Hs.Map GrinVar GrinValue) (value : GrinValue) : GrinValue :=
  match value with
  | .GrinVarValue var => Hs.Map.findWithDefault value var substitution
  | _ => value

/-- `Aihc.Grin.Simplify.inlineCall` / `substituteNode` -/
def inlineCall_substituteNode (substitution : Hs.Map GrinVar GrinValue) (arg1 : GrinNode) : GrinNode :=
  match arg1 with
  | .mk tag fields => GrinNode.mk tag (Hs.map (inlineCall_substitute substitution) fields)

/-- `Aihc.Grin.Simplify.functionUnfolding` / `placed` -/
def functionUnfolding_placed (function : GrinFunction) (unfolding : GrinExpr → Unfolding) (body : GrinExpr) : Option Unfolding :=
  if function.grinFunctionResultRep == GrinResultRep.ResultForwarded then .none
  else .some (unfolding body)

/-- `Aihc.Grin.Simplify.functionUnfolding` / `isVariable` -/
def functionUnfolding_isVariable (value : GrinValue) : Bool :=
  match value with
  | .GrinVarValue _ => true
  | _ => false

/-- `Aihc.Grin.Simplify.functionUnfolding` -/
def functionUnfolding (function : GrinFunction) : Option Unfolding :=
  let unfolding := Unfolding.Unfolding function.grinFunctionParameters function.grinFunctionResultRep
  let onlyVariables := Hs.all functionUnfolding_isVariable
  let scrutinee' := function.grinFunctionBody
  let next4 := fun (_ : Unit) =>
    let next3 := fun (_ : Unit) =>
      let next2 := fun (_ : Unit) =>
        let next1 := fun (_ : Unit) =>
          match scrutinee' with
          | body@(.GrinApply _ callee groups) =>
            if onlyVariables (callee :: (Hs.concat groups)) then .some (unfolding body)
            else .none
          | _ => .none
        match scrutinee' with
        | body@(.GrinCall _ _ values) =>
          if onlyVariables values then .some (unfolding body)
          else next1 ()
        | _ => next1 ()
      match scrutinee' with
      | body@(.GrinPrimitiveCall _ _ values) =>
        if onlyVariables values then functionUnfolding_placed function unfolding body
        else next2 ()
      | _ => next2 ()
    match scrutinee' with
    | body@(.GrinConstant values) =>
      if onlyVariables values then functionUnfolding_placed function unfolding body
      else next3 ()
    | _ => next3 ()
  match scrutinee' with
  | body@(.GrinStore node) =>
    if onlyVariables node.grinNodeFields then functionUnfolding_placed function unfolding body
    else next4 ()
  | _ => next4 ()

/-- `Aihc.Grin.Simplify.forget` -/
def forget (vars : List GrinVar) (env : Env) : Env :=
  let rebound := Hs.Set.fromList vars
  let (pointers, pointerVars) :=
    if Hs.Set.disjoint rebound env.envPointerVars then (env.envPointers, env.envPointerVars)
    else
      let kept :=
        Hs.Map.filterWithKey
          (fun (_, fields) var =>
             (Hs.Set.notMember var rebound) && (Hs.all (fun item => Hs.Set.notMember item rebound) fields))
          env.envPointers
      (kept,
       Hs.Set.fromList (Hs.concat (Hs.map (fun ((_, fields), var) => var :: fields) (Hs.Map.toList kept))))
  { env with
      envKnown := Hs.foldl' (Hs.flip Hs.Map.delete) env.envKnown vars,
      envEvaluated := Hs.Set.difference env.envEvaluated (Hs.Set.fromList vars),
      envPointers := pointers,
      envPointerVars := pointerVars
    }

/-- `Aihc.Grin.Simplify.fieldTails` / `deleteAll` -/
def fieldTails_deleteAll {b : Type} {c : Type} [Ord b] (binders : List b) (known : Hs.Map b c) : Hs.Map b c :=
  Hs.foldl' (Hs.flip Hs.Map.delete) known binders

/-- `Aihc.Grin.Simplify.fieldTails` / `boxField` -/
def fieldTails_boxField (constructor : Hs.Text) (node : GrinNode) : Option GrinValue :=
  match node with
  | .mk (.GrinConstructor name 0) [field] =>
    if name == constructor then .some field
    else .none
  | _ => .none

/-- `Aihc.Grin.Simplify.fieldTails` / `alternativeKnown` -/
def fieldTails_alternativeKnown (scrutinee : GrinValue) (binder : GrinVar) (alternative : GrinAlt) (known : Hs.Map GrinVar GrinNode) : Hs.Map GrinVar GrinNode :=
  let matched :=
    binder ::
      (Hs.concatMap
         (fun item => match item with
            | .GrinVarValue scrutineeVar => [scrutineeVar]
            | _ => [])
         [scrutinee])
  let cleared := fieldTails_deleteAll (matched ++ alternative.grinAltBinders) known
  let scrutinee' := alternative.grinAltCon
  match scrutinee' with
  | .GrinDataAlt name _ =>
    if (grinValueRuntimeRep scrutinee) == liftedGrinRep then
      let node :=
        GrinNode.mk
          (GrinNodeTag.GrinConstructor name 0)
          (Hs.map GrinValue.GrinVarValue alternative.grinAltBinders)
      Hs.foldl' (fun current matchedVar => Hs.Map.insert matchedVar node current) cleared matched
    else cleared
  | _ => cleared

/-- `Aihc.Grin.Simplify.evaluated` -/
def evaluated (var : GrinVar) (env : Env) : Env :=
  { env with envEvaluated := Hs.Set.insert var env.envEvaluated }

/-- `Aihc.Grin.Simplify.doesNotReturn` -/
def doesNotReturn (diverging : Hs.Set FunctionName) (expression : GrinExpr) : Bool :=
  match expression with
  | .GrinThrow _ => true
  | .GrinExit _ => true
  | .GrinCall _ name _ => Hs.Set.member name diverging
  | .GrinBind _ value body => (doesNotReturn diverging value) || (doesNotReturn diverging body)
  | .GrinStoreRec _ body => doesNotReturn diverging body
  | .GrinCase _ _ alternatives => Hs.all (fun x => doesNotReturn diverging x.grinAltRhs) alternatives
  | _ => false
termination_by sizeOf expression
decreasing_by all_goals hs_decreasing

mutual
/-- `Aihc.Grin.Simplify.fieldTails` / `go` -/
def fieldTails_go (env : Env) (constructor : Hs.Text) (var : GrinVar) (known : Hs.Map GrinVar GrinNode) (next : Int) (expression : GrinExpr) : Option (Option (GrinExpr × Int)) := do
  if doesNotReturn env.envDiverging expression then
    let diverged :=
      GrinVar.mk
        (var.grinVarName ++ ("_diverged" ++ (Hs.pack (Hs.show next))))
        (var.grinVarUnique + env.envUniqueOffset)
        liftedGrinRep
    pure
      (.some
         ((GrinExpr.GrinBind
             [diverged]
             expression
             (GrinExpr.GrinFetch (GrinNodeTag.GrinConstructor constructor 0) (GrinValue.GrinVarValue diverged)),
           next + 1)))
  else
    match expression with
    | .GrinStore node =>
      match fieldTails_boxField constructor node with
      | .some field => pure (.some (GrinExpr.GrinConstant [field], next))
      | _ => pure .none
    | .GrinConstant field1 =>
      let next1 := fun (_ : Unit) => do
        match field1 with
        | [.GrinGlobalValue name] =>
          match (fieldTails_boxField constructor) =<< (Hs.Map.lookup name env.envStatics) with
          | .some field => pure (.some (GrinExpr.GrinConstant [field], next))
          | _ => pure .none
        | _ => pure .none
      match field1 with
      | [.GrinVarValue pointer] =>
        match (fieldTails_boxField constructor) =<< (Hs.Map.lookup pointer known) with
        | .some field => pure (.some (GrinExpr.GrinConstant [field], next))
        | _ => next1 ()
      | _ => next1 ()
    | .GrinBind binders bound rest =>
      let known' :=
        match binders, bound with
        | [binder], .GrinStore node => Hs.Map.insert binder node (fieldTails_deleteAll binders known)
        | _, _ => fieldTails_deleteAll binders known
      pure
        ((Hs.first (GrinExpr.GrinBind binders bound)) <$>
           (← fieldTails_go env constructor var known' next rest))
    | .GrinStoreRec bindings rest =>
      pure
        ((Hs.first (GrinExpr.GrinStoreRec bindings)) <$>
           (← fieldTails_go env constructor var (fieldTails_deleteAll (Hs.map Prod.fst bindings) known) next rest))
    | .GrinCase scrutinee binder alternatives =>
      match (← List.foldlM (fieldTails_go_step env constructor var known scrutinee binder) (.some ([], next)) alternatives) with
      | .none => pure .none
      | .some (alternatives', next') =>
        pure (.some (GrinExpr.GrinCase scrutinee binder alternatives', next'))
    | _ => pure .none
partial_fixpoint

/-- `Aihc.Grin.Simplify.fieldTails` / `go` / `step` -/
def fieldTails_go_step (env : Env) (constructor : Hs.Text) (var : GrinVar) (known : Hs.Map GrinVar GrinNode) (scrutinee : GrinValue) (binder : GrinVar) (accumulated : Option ((List GrinAlt) × Int)) (alternative : GrinAlt) : Option (Option ((List GrinAlt) × Int)) := do
  match accumulated with
  | .none => pure .none
  | .some (done, current) =>
    match (← fieldTails_go env constructor var (fieldTails_alternativeKnown scrutinee binder alternative known) current alternative.grinAltRhs) with
    | .none => pure .none
    | .some (rhs, current') => pure (.some (done ++ [{ alternative with grinAltRhs := rhs }], current'))
partial_fixpoint

end

/-- `Aihc.Grin.Simplify.fieldTails` -/
def fieldTails (env : Env) (constructor : Hs.Text) (var : GrinVar) (expression0 : GrinExpr) : Option (Option GrinExpr) := do
  pure (Prod.fst <$> (← fieldTails_go env constructor var env.envKnown 0 expression0))

/-- `Aihc.Grin.Simplify.unboxedCase` -/
def unboxedCase (env : Env) (vars : List GrinVar) (value : GrinExpr) (body : GrinExpr) : Option (Option ((List GrinVar) × GrinExpr × GrinExpr)) := do
  match vars, body with
  | [var], .GrinBind fieldVars@([_]) (.GrinFetch (.GrinConstructor constructor 0) (.GrinVarValue fetched)) rest =>
    if unboxedCase_isCaseValue value then
      if fetched == var then
        if Hs.Set.notMember var (freeExprVars rest) then
          match Hs.Map.lookup constructor env.envConstructors with
          | .some [[rep]] =>
            if rep != liftedGrinRep then
              match (← fieldTails env constructor var value) with
              | .some value' => pure (.some (fieldVars, value', rest))
              | _ => pure .none
            else pure .none
          | _ => pure .none
        else pure .none
      else pure .none
    else pure .none
  | _, _ => pure .none

/-- `Aihc.Grin.Simplify.distributeCaseCall` / `smallCall` -/
def distributeCaseCall_smallCall (function : GrinVar) (remaining : Int) (expression : GrinExpr) : Bool :=
  if remaining <= 0 then false
  else
    match expression with
    | .GrinApply _ (.GrinVarValue callee) groups =>
      (callee == function) && (Hs.Set.notMember function (Hs.foldMap (Hs.foldMap freeValueVars) groups))
    | .GrinBind vars (operation@(.GrinPrimitiveCall _ _ _)) rest =>
      (Hs.notElem function vars) &&
        ((Hs.Set.notMember function (freeExprVars operation)) &&
           (distributeCaseCall_smallCall function (remaining - 1) rest))
    | _ => false

/-- `Aihc.Grin.Simplify.distributeCaseCall` / `simpleResult` -/
def distributeCaseCall_simpleResult (alternative : GrinAlt) : Bool :=
  match alternative.grinAltRhs with
  | .GrinStore (.mk (.GrinClosure _ _) _) => true
  | .GrinConstant [_] => true
  | rhs => isMatchFailure rhs

/-- `Aihc.Grin.Simplify.distributeCaseCall` / `knownClosureResult` -/
def distributeCaseCall_knownClosureResult (env : Env) (alternative : GrinAlt) : Bool :=
  match alternative.grinAltRhs with
  | .GrinStore (.mk (.GrinClosure _ _) _) => true
  | .GrinConstant [value] =>
    match knownNode env value with
    | .some (.mk (.GrinClosure _ _) _) => true
    | _ => false
  | _ => false

/-- `Aihc.Grin.Simplify.distributeCaseCall` -/
def distributeCaseCall (env : Env) (function : GrinVar) (binder : GrinVar) (alternatives : List GrinAlt) (body : GrinExpr) : Bool :=
  let continuationFree := Hs.Set.delete function (freeExprVars body)
  ((Hs.length alternatives) <= 4) &&
    ((Hs.all distributeCaseCall_simpleResult alternatives) &&
       ((Hs.any (distributeCaseCall_knownClosureResult env) alternatives) &&
          ((Hs.all
              (fun x =>
                 Hs.Set.disjoint
                   continuationFree
                   ((fun x => Hs.Set.fromList ((fun x => (binder :: ·) x.grinAltBinders) x)) x))
              alternatives) &&
             (distributeCaseCall_smallCall function 8 body))))

/-- `Aihc.Grin.Simplify.bindSimplified` -/
def bindSimplified (arg1 : List GrinVar) (arg2 : (GrinExpr × (Hs.Set GrinVar))) (arg3 : (GrinExpr × (Hs.Set GrinVar))) : (GrinExpr × (Hs.Set GrinVar)) :=
  match arg1, arg2, arg3 with
  | vars, (value, valueFree), (body, bodyFree) =>
    if (isPureExpression value) && (Bool.not (Hs.any (fun item => Hs.Set.member item bodyFree) vars)) then
      (body, bodyFree)
    else if body == (GrinExpr.GrinConstant (Hs.map GrinValue.GrinVarValue vars)) then (value, valueFree)
    else
      (GrinExpr.GrinBind vars value body,
       valueFree ++ (Hs.Set.difference bodyFree (Hs.Set.fromList vars)))

/-- `Aihc.Grin.Simplify.bindResults` -/
def bindResults (env : Env) (vars : List GrinVar) (value : GrinExpr) : Env :=
  let rebound := forget vars env
  match vars, value with
  | [var], .GrinStore node => know var node rebound
  | _, _ =>
    let next1 := fun (_ : Unit) =>
      match vars, value with
      | [var], .GrinEval _ _ _ => evaluated var rebound
      | _, _ =>
        match value with
        | .GrinFetch tag (.GrinVarValue pointer) =>
          if Hs.notElem pointer vars then
            let node := GrinNode.mk tag (Hs.map GrinValue.GrinVarValue vars)
            if isValueNode node then know pointer node rebound
            else rebound
          else rebound
        | _ => rebound
    match vars, value with
    | [var], .GrinConstant [copied] =>
      match knownNode rebound copied with
      | .some node => know var node rebound
      | _ =>
        if isEvaluated rebound copied then evaluated var rebound
        else next1 ()
    | _, _ => next1 ()

/-- `Aihc.Grin.Simplify.bindCopies` -/
def bindCopies (copies : List (GrinVar × GrinValue)) (body : GrinExpr) : GrinExpr :=
  Hs.foldr
    (fun (var, value) rest => GrinExpr.GrinBind [var] (GrinExpr.GrinConstant [value]) rest)
    body
    copies

/-- `Aihc.Grin.Simplify.selectAlternative` -/
def selectAlternative (env : Env) (scrutinee : GrinValue) (binder : GrinVar) (alternatives : List GrinAlt) : Option GrinExpr :=
  let defaultAlternative :=
    Hs.find (fun x => (· == GrinAltCon.GrinDefaultAlt) x.grinAltCon) alternatives
  match knownNode env scrutinee with
  | .some (.mk (.GrinConstructor name 0) fields) =>
    do
      let alternative ←
        (Hs.find (fun x => isDataAlt name x.grinAltCon) alternatives) <|> defaultAlternative
      let fieldBinds ←
        (let scrutinee' := alternative.grinAltCon
         let next1 := fun (_ : Unit) =>
           match scrutinee' with
           | .GrinDataAlt _ _ => .none
           | _ => .some []
         match scrutinee' with
         | .GrinDataAlt _ _ =>
           if (Hs.length alternative.grinAltBinders) == (Hs.length fields) then
             if Hs.and (Hs.zipWith selectAlternative_sameRep alternative.grinAltBinders fields) then
               .some (Hs.zip alternative.grinAltBinders fields)
             else next1 ()
           else next1 ()
         | _ => next1 ())
      .some (bindCopies ((binder, scrutinee) :: fieldBinds) alternative.grinAltRhs)
  | _ =>
    match scrutinee with
    | .GrinLitValue literal =>
      do
        let alternative ←
          (Hs.find (fun x => (· == (GrinAltCon.GrinLitAlt literal)) x.grinAltCon) alternatives) <|>
            defaultAlternative
        .some (bindCopies [(binder, scrutinee)] alternative.grinAltRhs)
    | _ => .none

/-- `Aihc.Grin.Simplify.applyKnown` -/
def applyKnown (env : Env) (resultRep : GrinResultRep) (node : GrinNode) (groups : List (List GrinValue)) : Option GrinExpr :=
  let fields := node.grinNodeFields ++ (Hs.concat groups)
  let groupReps := Hs.map (Hs.map grinValueRuntimeRep) groups
  let scrutinee' := node.grinNodeTag
  let next1 := fun (_ : Unit) =>
    match scrutinee' with
    | .GrinConstructor name remaining =>
      if remaining >= (Hs.length groups) then
        if resultRep == liftedResultRep then
          match Hs.Map.lookup name env.envConstructors with
          | .some layouts =>
            if (Hs.length layouts) >= remaining then
              if groupReps == (Hs.take (Hs.length groups) (Hs.drop ((Hs.length layouts) - remaining) layouts)) then
                .some
                  (GrinExpr.GrinStore
                     (GrinNode.mk (GrinNodeTag.GrinConstructor name (remaining - (Hs.length groups))) fields))
              else .none
            else .none
          | _ => .none
        else .none
      else .none
    | _ => .none
  match scrutinee' with
  | .GrinClosure functionName layouts =>
    if (Hs.length groups) <= (Hs.length layouts) then
      if groupReps == (Hs.take (Hs.length groups) layouts) then
        let scrutinee' := Hs.drop (Hs.length groups) layouts
        let next2 := fun (_ : Unit) =>
          match scrutinee' with
          | remaining@(_ :: _) =>
            if resultRep == liftedResultRep then
              .some (GrinExpr.GrinStore (GrinNode.mk (GrinNodeTag.GrinClosure functionName remaining) fields))
            else .none
          | _ => .none
        match scrutinee' with
        | [] =>
          match Hs.Map.lookup functionName env.envFunctions with
          | .some (arity, declared) =>
            if arity == (Hs.length fields) then
              if (declared == GrinResultRep.ResultForwarded) || (declared == resultRep) then
                .some (GrinExpr.GrinCall resultRep functionName fields)
              else next2 ()
            else next2 ()
          | _ => next2 ()
        | _ => next2 ()
      else next1 ()
    else next1 ()
  | _ => next1 ()

/-- `Aihc.Grin.Simplify.inlineCall` -/
def inlineCall (env : Env) (visited : Hs.Set FunctionName) (resultRep : GrinResultRep) (functionName : FunctionName) (arguments : List GrinValue) : Option (Option GrinExpr) := do
  match Hs.Map.lookup functionName env.envUnfoldings with
  | .none => pure .none
  | .some (.Unfolding parameters declared body) =>
    if (Hs.Set.member functionName visited) || (((Hs.length parameters) != (Hs.length arguments)) || ((declared != GrinResultRep.ResultForwarded) && (declared != resultRep))) then
      pure .none
    else
      let substitution := Hs.Map.fromList (Hs.zip parameters arguments)
      match body with
      | .GrinStore node => pure (.some (GrinExpr.GrinStore (inlineCall_substituteNode substitution node)))
      | .GrinConstant values =>
        pure (.some (GrinExpr.GrinConstant (Hs.map (inlineCall_substitute substitution) values)))
      | .GrinPrimitiveCall runtimeRep name values =>
        pure
          (.some
             (GrinExpr.GrinPrimitiveCall runtimeRep name (Hs.map (inlineCall_substitute substitution) values)))
      | .GrinApply calleeRep callee groups =>
        let groups' := Hs.map (Hs.map (inlineCall_substitute substitution)) groups
        let callee' := inlineCall_substitute substitution callee
        let siteRep :=
          if declared == GrinResultRep.ResultForwarded then resultRep
          else calleeRep
        match (knownNode env callee') >>= (fun node => applyKnown env siteRep node groups') with
        | .some (.GrinCall rep target values) =>
          pure
            ((← inlineCall env (Hs.Set.insert functionName visited) rep target values) <|>
               (.some (GrinExpr.GrinCall rep target values)))
        | .some applied => pure (.some applied)
        | .none => pure (.some (GrinExpr.GrinApply siteRep callee' groups'))
      | .GrinCall calleeRep callee values =>
        let arguments' := Hs.map (inlineCall_substitute substitution) values
        let siteRep :=
          if declared == GrinResultRep.ResultForwarded then resultRep
          else calleeRep
        pure
          ((← inlineCall env (Hs.Set.insert functionName visited) siteRep callee arguments') <|>
             (.some (GrinExpr.GrinCall siteRep callee arguments')))
      | _ => pure .none
partial_fixpoint

mutual
/-- `Aihc.Grin.Simplify.simplifyExpr` -/
def simplifyExpr (env : Env) (expression : GrinExpr) : Option (GrinExpr × (Hs.Set GrinVar)) := do
  match expression with
  | .GrinBind vars valueExpression body =>
    let next1 := fun (_ : Unit) => do
      if isMatchFailure valueExpression then pure (valueExpression, freeExprVars valueExpression)
      else
        match valueExpression with
        | .GrinStoreRec bindings inner =>
          simplifyExpr env (GrinExpr.GrinStoreRec bindings (GrinExpr.GrinBind vars inner body))
        | _ =>
          let (value', valueFree) ← simplifyExpr env valueExpression
          match unboxedCall env vars value' body with
          | .some unboxed => simplifyExpr env unboxed
          | .none =>
            match (← unboxedCase env vars value' body) with
            | .some (fieldVars, fieldValue, rest) =>
              pure
                (bindSimplified
                   fieldVars
                   (fieldValue, freeExprVars fieldValue)
                   (← simplifyExpr (bindResults env fieldVars fieldValue) rest))
            | _ =>
              pure (bindSimplified vars (value', valueFree) (← simplifyExpr (bindResults env vars value') body))
    match vars, valueExpression with
    | [function], .GrinCase scrutinee binder alternatives =>
      if distributeCaseCall env function binder alternatives body then
        simplifyExpr
          env
          (GrinExpr.GrinCase
             scrutinee
             binder
             (Hs.map
                (fun alt => { alt with grinAltRhs := GrinExpr.GrinBind [function] alt.grinAltRhs body })
                alternatives))
      else next1 ()
    | _, _ => next1 ()
  | .GrinStoreRec bindings body => simplifyStoreRec env bindings body
  | .GrinStoreRecUnchecked bindings body =>
    let inner :=
      Hs.foldl'
        (fun current (var, node) => know var node current)
        (forget (Hs.map Prod.fst bindings) env)
        bindings
    let (body', bodyFree) ← simplifyExpr inner body
    pure
      ((GrinExpr.GrinStoreRecUnchecked bindings body',
        Hs.Set.difference
          ((Hs.foldMap (fun x => freeNodeVars (Prod.snd x)) bindings) ++ bodyFree)
          (Hs.Set.fromList (Hs.map Prod.fst bindings))))
  | .GrinCall resultRep functionName arguments =>
    match (← inlineCall env Hs.Set.empty resultRep functionName arguments) with
    | .some inlined => pure (inlined, freeExprVars inlined)
    | _ => pure (expression, freeExprVars expression)
  | .GrinStore node =>
    match knownPointer env node with
    | .some var => pure (GrinExpr.GrinConstant [GrinValue.GrinVarValue var], Hs.Set.singleton var)
    | _ => pure (expression, freeExprVars expression)
  | .GrinEval field1 runtimeRep value =>
    let next2 := fun (_ : Unit) => do
      match field1 with
      | .EvalSingleEntry =>
        match knownNode env value with
        | .some (.mk (.GrinThunk function) fields) =>
          simplifyExpr env (GrinExpr.GrinCall (GrinResultRep.ResultRep runtimeRep) function fields)
        | _ => pure (expression, freeExprVars expression)
      | _ => pure (expression, freeExprVars expression)
    if isEvaluated env value then
      if isLiftedRuntimeRep runtimeRep then pure (GrinExpr.GrinConstant [value], freeValueVars value)
      else next2 ()
    else next2 ()
  | .GrinFetch tag value =>
    match knownNode env value with
    | .some (.mk tag' fields) =>
      if tag' == tag then pure (GrinExpr.GrinConstant fields, Hs.foldMap freeValueVars fields)
      else pure (expression, freeExprVars expression)
    | _ => pure (expression, freeExprVars expression)
  | .GrinApply resultRep function arguments =>
    match knownNode env function with
    | .some node =>
      match applyKnown env resultRep node arguments with
      | .some applied => simplifyExpr env applied
      | _ => pure (expression, freeExprVars expression)
    | _ => pure (expression, freeExprVars expression)
  | .GrinCase scrutinee binder alternatives =>
    match selectAlternative env scrutinee binder alternatives with
    | .some selected => simplifyExpr env selected
    | _ =>
      let simplified ← List.mapM (simplifyAlternative env scrutinee binder) alternatives
      let result :=
        match Hs.map Prod.fst simplified with
        | [.mk .GrinDefaultAlt [] rhs] => bindCopies [(binder, scrutinee)] rhs
        | alternatives' => GrinExpr.GrinCase scrutinee binder alternatives'
      pure (result, (freeValueVars scrutinee) ++ (Hs.foldMap Prod.snd simplified))
  | _ => pure (expression, freeExprVars expression)
partial_fixpoint

/-- `Aihc.Grin.Simplify.simplifyAlternative` -/
def simplifyAlternative (env : Env) (scrutinee : GrinValue) (binder : GrinVar) (alternative : GrinAlt) : Option (GrinAlt × (Hs.Set GrinVar)) := do
  let matched :=
    binder ::
      (match scrutinee with
       | .GrinVarValue var => [var]
       | _ => [])
  let altEnv :=
    if (grinValueRuntimeRep scrutinee) != liftedGrinRep then env
    else
      match alternative.grinAltCon with
      | .GrinDataAlt name _ =>
        let node :=
          GrinNode.mk
            (GrinNodeTag.GrinConstructor name 0)
            (Hs.map GrinValue.GrinVarValue alternative.grinAltBinders)
        Hs.foldl' (fun current var => know var node current) (forget matched env) matched
      | _ => Hs.foldl' (Hs.flip evaluated) (forget matched env) matched
  let (rhs, rhsFree) ← simplifyExpr altEnv alternative.grinAltRhs
  pure
    (({ alternative with grinAltRhs := rhs },
      Hs.Set.difference rhsFree (Hs.Set.fromList (binder :: alternative.grinAltBinders))))
partial_fixpoint

/-- `Aihc.Grin.Simplify.simplifyStoreRec` -/
def simplifyStoreRec (env : Env) (bindings : List (GrinVar × GrinNode)) (body : GrinExpr) : Option (GrinExpr × (Hs.Set GrinVar)) := do
  let groupVars := Hs.Set.fromList (Hs.map Prod.fst bindings)
  let components :=
    Hs.stronglyConnComp
      (Hs.map
         (fun (binding@(var, node)) =>
            (binding, var, Hs.Set.toList (Hs.Set.intersection (freeNodeVars node) groupVars)))
         bindings)
  simplifyStoreRec_allocate body (forget (Hs.map Prod.fst bindings) env) components
partial_fixpoint

/-- `Aihc.Grin.Simplify.simplifyStoreRec` / `allocate` -/
def simplifyStoreRec_allocate (body : GrinExpr) (current : Env) (remaining : List (Hs.SCC (GrinVar × GrinNode))) : Option (GrinExpr × (Hs.Set GrinVar)) := do
  match remaining with
  | [] => simplifyExpr current body
  | (.AcyclicSCC (var, node)) :: rest =>
    pure
      (bindSimplified
         [var]
         (GrinExpr.GrinStore node, freeNodeVars node)
         (← simplifyStoreRec_allocate body (know var node current) rest))
  | (.CyclicSCC group) :: rest =>
    let vars := Hs.map Prod.fst group
    let inner := Hs.foldl' (fun accumulated (var, node) => know var node accumulated) current group
    let (rest', restFree) ← simplifyStoreRec_allocate body inner rest
    if Hs.any (fun item => Hs.Set.member item restFree) vars then
      pure
        ((GrinExpr.GrinStoreRec group rest',
          Hs.Set.difference
            ((Hs.foldMap (fun x => freeNodeVars (Prod.snd x)) group) ++ restFree)
            (Hs.Set.fromList vars)))
    else pure (rest', restFree)
partial_fixpoint

end

end Aihc.Grin.Simplify
