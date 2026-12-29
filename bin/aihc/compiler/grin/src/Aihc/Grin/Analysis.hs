-- | Shared structural analyses over strict GRIN.
module Aihc.Grin.Analysis
  ( freeExprVars,
    freeNodeVars,
    freeValueVars,
    holdsPointer,
    immutableTag,
    isSaturatedConstructor,
    NodeHolders,
    keepsNoOtherField,
    maximumProgramVarUnique,
    minimumProgramVarUnique,
    nodeHolders,
    programVarUniqueRange,
  )
where

import Aihc.Grin.Syntax
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | Whether the pointer of a node keeps no value alive except the given
-- fields. The first list has each field of the node, and the second list
-- has the fields that the code needs. The predicate tells which of the
-- other fields keep nothing more alive.
--
-- A pass can give the code the pointer of a node in place of its fields.
-- The pointer keeps each pointer field of the node alive. Thus the pass can
-- do this only when the code needs each pointer field. If not, a value that
-- no later code uses stays in memory. The other fields are in the node
-- itself, so they keep nothing alive.
--
-- There is one exception. When the code needs a field that keeps the node
-- itself alive, the pointer keeps nothing more alive. See 'nodeHolders'.
keepsNoOtherField :: NodeHolders -> GrinNodeTag -> [GrinVar] -> [GrinVar] -> (GrinVar -> Bool) -> Bool
keepsNoOtherField (NodeHolders holders) tag fields needed harmless =
  all (\field -> field `elem` needed || harmless field) (filter holdsPointer fields)
    || any (`elem` needed) [field | (index, field) <- zip [0 ..] fields, Set.member index holding]
  where
    holding = Map.findWithDefault Set.empty tag holders

-- | Whether a tag is a constructor with all its fields. No application
-- gets such an object, because the object has no function type. The
-- points-to analysis can mix values of different types, thus its set for an
-- applied value can have this tag.
isSaturatedConstructor :: GrinNodeTag -> Bool
isSaturatedConstructor tag =
  case tag of
    GrinConstructor _ 0 -> True
    _ -> False

-- | Whether a variable can hold a pointer. A variable with components can
-- have a pointer in one of them.
holdsPointer :: GrinVar -> Bool
holdsPointer var =
  case grinVarRuntimeRep var of
    SumRep {} -> True
    TupleRep {} -> True
    runtimeRep -> isPointerRuntimeRep runtimeRep

-- | The positions of the fields that keep the node itself alive, for the
-- constructors that have such fields.
newtype NodeHolders = NodeHolders (Map GrinNodeTag (Set Int))

-- | Find the fields that keep their own node alive.
--
-- The closure of a recursive local function captures itself. When the
-- closure has an environment node, a field of that node is the closure,
-- and the closure holds the node. A group of such functions makes a longer
-- cycle. Only a recursive store can make a cycle, so the store shows it.
--
-- A field counts only when it holds the node at each store of the
-- constructor. Thus only a private constructor counts, because no other
-- unit stores it. A cycle through a thunk does not count, because the
-- evaluation of the thunk removes its fields.
--
-- An application of an unsaturated constructor also makes a node, and no
-- store shows the fields of that node. Thus a constructor with an
-- unsaturated node does not count.
nodeHolders :: GrinProgram -> NodeHolders
nodeHolders program =
  NodeHolders (Map.filter (not . Set.null) (Map.fromListWith Set.intersection (globalStores <> concatMap (stores . grinFunctionBody) (grinFunctions program))))
  where
    private = Set.fromList [grinConstructorName constructor | constructor <- grinConstructors program, grinConstructorVis constructor == GrinPrivate]
    -- The node that a store makes, or that an application of it can make.
    made node holding =
      case grinNodeTag node of
        GrinConstructor name remaining
          | Set.member name private -> [(GrinConstructor name 0, if remaining == 0 then holding else Set.empty)]
        _ -> []
    globalStores = concat [made (grinGlobalNode global) Set.empty | global <- grinGlobals program]
    stores expression =
      case expression of
        GrinBind _ value body -> stores value <> stores body
        GrinStore node -> single node
        GrinStoreUnchecked node -> single node
        GrinCpsUpdate _ _ node -> single node
        GrinStoreRec bindings body -> group bindings <> stores body
        GrinStoreRecUnchecked bindings body -> group bindings <> stores body
        GrinIfWhnf _ ready slow -> stores ready <> stores slow
        GrinCase _ _ alternatives -> concatMap (stores . grinAltRhs) alternatives
        _ -> []
    single node = made node Set.empty
    group bindings =
      concat
        [ made node (Set.fromList [index | (index, GrinVarValue field) <- zip [0 ..] (grinNodeFields node), Set.member field above])
        | (var, node) <- bindings,
          let above = reach Set.empty [var]
        ]
      where
        -- The nodes of the group that hold each node of the group.
        parents = Map.fromListWith (<>) [(field, [var]) | (var, node) <- bindings, immutableTag (grinNodeTag node), field <- Set.toList (freeNodeVars node)]
        reach seen pending =
          case pending of
            [] -> seen
            var : rest
              | Set.member var seen -> reach seen rest
              | otherwise -> reach (Set.insert var seen) (Map.findWithDefault [] var parents <> rest)

-- | Whether a node with the tag never changes after its store.
immutableTag :: GrinNodeTag -> Bool
immutableTag tag =
  case tag of
    GrinConstructor {} -> True
    GrinClosure {} -> True
    GrinThunk {} -> False

freeExprVars :: GrinExpr -> Set GrinVar
freeExprVars expression =
  case expression of
    GrinConstant values -> foldMap freeValueVars values
    GrinBind vars valueExpression body ->
      freeExprVars valueExpression <> (freeExprVars body `Set.difference` Set.fromList vars)
    GrinStore node -> freeNodeVars node
    GrinEnsureHeap requiredWords roots -> freeValueVars requiredWords <> foldMap freeValueVars roots
    GrinAllocate requiredWords pinned roots -> freeValueVars requiredWords <> freeValueVars pinned <> foldMap freeValueVars roots
    GrinSafepoint top roots -> foldMap freeValueVars (maybe roots (: roots) top)
    GrinStoreUnchecked node -> freeNodeVars node
    GrinStoreRec bindings body -> freeStoreRecVars bindings body
    GrinStoreRecUnchecked bindings body -> freeStoreRecVars bindings body
    GrinUpdate pointer value -> freeValueVars pointer <> freeValueVars value
    GrinUpdateBlackhole pointer value -> freeValueVars pointer <> freeValueVars value
    GrinCpsUpdate _ place node -> foldMap freeValueVars place <> freeNodeVars node
    GrinEval _ _ value -> freeValueVars value
    GrinFetch _ value -> freeValueVars value
    GrinCpsEval _ _ value continuation ->
      freeValueVars value <> freeValueVars continuation
    GrinCall _ _ arguments -> foldMap freeValueVars arguments
    GrinPrimitiveCall _ _ arguments -> foldMap freeValueVars arguments
    GrinCpsPrimitiveCall _ _ arguments continuation ->
      foldMap freeValueVars arguments <> freeValueVars continuation
    GrinApply _ function arguments -> freeValueVars function <> foldMap (foldMap freeValueVars) arguments
    GrinForward -> Set.empty
    GrinCpsApply _ function arguments continuation ->
      freeValueVars function <> foldMap (foldMap freeValueVars) arguments <> freeValueVars continuation
    GrinContinue continuation values -> freeValueVars continuation <> foldMap freeValueVars values
    GrinCpsRaise exception continuation -> freeValueVars exception <> freeValueVars continuation
    GrinHalt values -> foldMap freeValueVars values
    GrinExit status -> freeValueVars status
    GrinIfWhnf value ready slow -> freeValueVars value <> freeExprVars ready <> freeExprVars slow
    GrinCase scrutinee binder alternatives ->
      freeValueVars scrutinee <> foldMap (freeAlternativeVars binder) alternatives
    GrinThrow exception -> freeValueVars exception
    GrinCatch _ action handler state ->
      freeValueVars action <> freeValueVars handler <> foldMap freeValueVars state
    GrinForeignCallExpr _ arguments -> foldMap freeValueVars arguments

freeStoreRecVars :: [(GrinVar, GrinNode)] -> GrinExpr -> Set GrinVar
freeStoreRecVars bindings body =
  (foldMap (freeNodeVars . snd) bindings <> freeExprVars body)
    `Set.difference` Set.fromList (map fst bindings)

freeAlternativeVars :: GrinVar -> GrinAlt -> Set GrinVar
freeAlternativeVars binder alternative =
  freeExprVars (grinAltRhs alternative)
    `Set.difference` Set.fromList (binder : grinAltBinders alternative)

freeValueVars :: GrinValue -> Set GrinVar
freeValueVars value =
  case value of
    GrinVarValue var -> Set.singleton var
    GrinGlobalValue {} -> Set.empty
    GrinLitValue {} -> Set.empty

freeNodeVars :: GrinNode -> Set GrinVar
freeNodeVars = foldMap freeValueVars . grinNodeFields

maximumProgramVarUnique :: GrinProgram -> Int
maximumProgramVarUnique program = snd (programVarUniqueRange program)

-- | The smallest unique of a variable of a program, or 0 when it is larger.
-- The lowering counts some uniques down from 0. See 'maximumProgramVarUnique'.
minimumProgramVarUnique :: GrinProgram -> Int
minimumProgramVarUnique program = fst (programVarUniqueRange program)

-- | The smallest and the largest unique of a variable of a program, with 0
-- in the range. One walk of the program gives both.
programVarUniqueRange :: GrinProgram -> (Int, Int)
programVarUniqueRange program =
  case foldProgramVars program (UniqueRange 0 0) of
    UniqueRange smallest largest -> (smallest, largest)

data UniqueRange = UniqueRange !Int !Int

addUnique :: UniqueRange -> GrinVar -> UniqueRange
addUnique (UniqueRange smallest largest) var =
  let unique = grinVarUnique var
   in UniqueRange (min smallest unique) (max largest unique)

-- | Add each variable of a program to the range: the variables that the
-- program binds and the variables that it uses.
foldProgramVars :: GrinProgram -> UniqueRange -> UniqueRange
foldProgramVars program range0 =
  foldFunctions (foldGlobals (foldVars range0 (map fst (grinPrimitives program))) (grinGlobals program)) (grinFunctions program)
  where
    foldVars range vars =
      case vars of
        [] -> range
        var : rest -> let range' = addUnique range var in range' `seq` foldVars range' rest
    foldGlobals range globals =
      case globals of
        [] -> range
        global : rest -> let range' = values range (grinNodeFields (grinGlobalNode global)) in range' `seq` foldGlobals range' rest
    foldFunctions range functions =
      case functions of
        [] -> range
        function : rest ->
          let range' = expr (foldVars range (grinFunctionParameters function)) (grinFunctionBody function)
           in range' `seq` foldFunctions range' rest
    value range current =
      case current of
        GrinVarValue var -> addUnique range var
        GrinGlobalValue {} -> range
        GrinLitValue {} -> range
    values range current =
      case current of
        [] -> range
        first : rest -> let range' = value range first in range' `seq` values range' rest
    node range current = values range (grinNodeFields current)
    alternatives range current =
      case current of
        [] -> range
        alternative : rest ->
          let range' = expr (foldVars range (grinAltBinders alternative)) (grinAltRhs alternative)
           in range' `seq` alternatives range' rest
    bindings range current =
      case current of
        [] -> range
        (var, bound) : rest -> let range' = node (addUnique range var) bound in range' `seq` bindings range' rest
    expr range current =
      case current of
        GrinConstant vals -> values range vals
        GrinBind vars valueExpression body -> expr (expr (foldVars range vars) valueExpression) body
        GrinStore stored -> node range stored
        GrinEnsureHeap requiredWords roots -> values (value range requiredWords) roots
        GrinAllocate requiredWords pinned roots -> values (value (value range requiredWords) pinned) roots
        GrinSafepoint top roots -> values (maybe range (value range) top) roots
        GrinStoreUnchecked stored -> node range stored
        GrinStoreRec bound body -> expr (bindings range bound) body
        GrinStoreRecUnchecked bound body -> expr (bindings range bound) body
        GrinUpdate pointer updated -> value (value range pointer) updated
        GrinUpdateBlackhole pointer updated -> value (value range pointer) updated
        GrinCpsUpdate _ place stored -> node (values range place) stored
        GrinEval _ _ evaluated -> value range evaluated
        GrinCpsEval _ _ evaluated continuation -> value (value range evaluated) continuation
        GrinFetch _ fetched -> value range fetched
        GrinCall _ _ arguments -> values range arguments
        GrinPrimitiveCall _ _ arguments -> values range arguments
        GrinCpsPrimitiveCall _ _ arguments continuation -> values (value range continuation) arguments
        GrinApply _ function arguments -> List.foldl' values (value range function) arguments
        GrinForward -> range
        GrinCpsApply _ function arguments continuation -> List.foldl' values (value (value range function) continuation) arguments
        GrinContinue continuation vals -> values (value range continuation) vals
        GrinCpsRaise exception continuation -> value (value range exception) continuation
        GrinHalt vals -> values range vals
        GrinExit status -> value range status
        GrinIfWhnf tested ready slow -> expr (expr (value range tested) ready) slow
        GrinCase scrutinee binder alts -> alternatives (addUnique (value range scrutinee) binder) alts
        GrinThrow exception -> value range exception
        GrinCatch _ action handler state -> values (value (value range action) handler) state
        GrinForeignCallExpr _ arguments -> values range arguments
