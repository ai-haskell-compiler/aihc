-- | Static reference tables for GRIN functions.
--
-- The collector cannot keep every static object alive forever without also
-- keeping everything an evaluated CAF retains. A function's static reference
-- table names the static objects the function's code can reach without going
-- through a heap object, so the collector can mark exactly those objects when
-- the function is running and when one of its closures is traced.
--
-- Tables are chained instead of flattened: a table names the tables of the
-- functions it calls directly, and the runtime walks that graph. The reachable
-- set is therefore the same as a transitive closure, but the compiler never
-- computes one, every reference stays an ordinary relocation, and the analysis
-- does not need the whole program.
--
-- A function also needs the tables of objects that it can create.
-- A collection can occur before allocation, when no object carries those tables.
-- This rule also applies to continuation closures from CPS conversion.
module Aihc.Grin.Srt
  ( StaticObject (..),
    StaticReferenceTable (..),
    StaticReferences (..),
    lookupStaticReferenceTable,
    staticReferenceOwner,
    programStaticReferences,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Parallel (overFunctions)
import Aihc.Grin.Syntax
import Control.DeepSeq (NFData (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | One statically emitted object together with the collector's interest in
-- it. Untraced objects still exist in the data section; they simply never move
-- and never retain anything, so nothing has to mark them.
data StaticObject = StaticObject
  { staticObjectName :: !Text,
    staticObjectNode :: !GrinNode,
    staticObjectTraced :: !Bool,
    -- | Whether another unit can name this object. A private object is
    -- internal to the object file, which lets the assembler and the linker
    -- account for it as well.
    staticObjectVis :: !GrinVis
  }
  deriving (Eq, Show, Read)

-- | The static objects one function reaches directly, and the tables of the
-- functions it calls or uses as object entries.
data StaticReferenceTable = StaticReferenceTable
  { srtObjects :: ![Text],
    srtChildren :: ![FunctionName]
  }
  deriving (Eq, Ord, Show, Read)

-- | Every table in one program, and the static objects that need collector
-- tracing at all.
--
-- A function that has no table of its own can use the table of another
-- function. 'staticReferenceShared' gives that function.
data StaticReferences = StaticReferences
  { staticReferenceTables :: !(Map FunctionName StaticReferenceTable),
    staticReferenceShared :: !(Map FunctionName FunctionName),
    staticReferenceTracedObjects :: !(Set Text),
    -- | Every object that the backends emit into the data section. See
    -- 'programStaticObjects'.
    staticReferenceObjects :: ![StaticObject]
  }
  deriving (Eq, Show, Read)

-- | The function whose table a function uses, or 'Nothing' when the function
-- reaches no traced static object. Backends emit no symbol for an absent
-- table.
staticReferenceOwner :: StaticReferences -> FunctionName -> Maybe FunctionName
staticReferenceOwner references name
  | Map.member name (staticReferenceTables references) = Just name
  | otherwise = Map.lookup name (staticReferenceShared references)

-- | The table that a function uses, or 'Nothing' when the function reaches no
-- traced static object.
lookupStaticReferenceTable :: StaticReferences -> FunctionName -> Maybe StaticReferenceTable
lookupStaticReferenceTable references name =
  staticReferenceOwner references name >>= (`Map.lookup` staticReferenceTables references)

-- | Every object the backends emit into the data section: the program's
-- declared globals followed by the nullary constructors that only appear as
-- references. The first argument has the names of the explicit global
-- references of the program.
programStaticObjects :: Set Text -> GrinProgram -> [StaticObject]
programStaticObjects referencedNames program =
  [ StaticObject name node (staticNodeIsTraced node) vis
  | (name, node, vis) <- declaredGlobals <> implicitConstructors
  ]
  where
    declaredGlobals =
      [ (grinGlobalName global, grinGlobalNode global, grinGlobalVis global)
      | global <- grinGlobals program
      ]
    declaredNames = Set.fromList (map grinGlobalName (grinGlobals program))
    -- The shared object of a nullary constructor stands for a value of that
    -- constructor wherever one is named, including in another unit that
    -- builds one, so it follows the visibility of the constructor rather
    -- than of a declaration. Only this unit can name the object of a private
    -- constructor, and a case alternative compares against the info table
    -- and not the object. Thus a private constructor gets its object only
    -- when the program names it.
    implicitConstructors =
      [ (name, GrinNode (GrinConstructor name 0) [], vis)
      | constructor <- grinConstructors program,
        let name = grinConstructorName constructor
            vis = grinConstructorVis constructor,
        null (grinConstructorLayouts constructor),
        not (name `Set.member` declaredNames),
        vis == GrinPub || name `Set.member` referencedNames
      ]

-- | Whether the collector has to mark one static object.
--
-- Marking an object does two things: it scans the object's fields, and it
-- walks the static reference table on the object's info table. An object needs
-- marking when either of those can matter.
--
-- Closures and thunks always need it, because they carry code and therefore a
-- table. A static closure with no captured fields still names the static
-- objects its entry function reaches, and nothing else will walk that table
-- while the closure is only waiting to be entered.
--
-- A constructor has no code, so it matters only when it has fields at all.
-- That leaves nullary constructors, which can neither move nor retain
-- anything, out of the collector's bookkeeping entirely.
--
-- The constructor test is deliberately the field count rather than the field
-- representations. The collector follows the info table's pointer bitmap, and
-- a constructor's bitmap comes from the declared layout rather than from the
-- values this particular object stores. Marking every object that has fields
-- leaves that one decision with the bitmap, at the cost of scanning the
-- occasional static node whose fields are all unboxed.
staticNodeIsTraced :: GrinNode -> Bool
staticNodeIsTraced node =
  case grinNodeTag node of
    GrinThunk {} -> True
    GrinClosure {} -> True
    GrinConstructor {} -> not (null (grinNodeFields node))

programStaticReferences :: GrinProgram -> StaticReferences
programStaticReferences program =
  StaticReferences
    { staticReferenceTables = tables,
      staticReferenceShared = shared,
      staticReferenceTracedObjects = tracedNames,
      staticReferenceObjects = localObjects
    }
  where
    (tables, shared) =
      shareTables
        ( Map.fromList
            [ (name, StaticReferenceTable objects (children name))
            | name <- Set.toAscList reaching,
              let objects = MonoidMap.get name directObjects
            ]
            <> externTables
        )
    -- A closure or a thunk of an extern function is an object of this unit,
    -- and its info table names the table of the function. The code of the
    -- function can reach static objects of its own unit. The public value
    -- of the function names the table of the function in that unit, so the
    -- table of an extern function names that value. Without this table,
    -- the collector does not mark the CAFs that the function can reach
    -- while only such a closure keeps the function alive.
    externTables =
      Map.fromList
        [ (grinExternName extern, StaticReferenceTable [grinExternGlobal extern] [])
        | extern <- grinExternFunctions program
        ]
    functions = grinFunctions program
    -- The names in the code of each function, found once.
    names = Map.fromList (zip (map grinFunctionName functions) (overFunctions codeNames functions))
    localObjects = programStaticObjects (Set.fromList (concatMap namedGlobals (Map.elems names) <> concatMap (grinNodeGlobalReferences . grinGlobalNode) (grinGlobals program))) program
    tracedNames =
      Set.fromList [staticObjectName object | object <- localObjects, staticObjectTraced object]
    untracedNames =
      Set.fromList [staticObjectName object | object <- localObjects, not (staticObjectTraced object)]
    definedNames = Set.fromList (map grinFunctionName functions)
    directObjects =
      MonoidMap.fromList
        ( [(name, directObjectsOf named) | (name, named) <- Map.toAscList names]
            -- An object of this unit can have an extern function as its
            -- entry, for example a frame that continues in the function.
            -- The info table of such an object needs a table of this unit,
            -- and that table names the public value of the function.
            <> [(grinExternName extern, [grinExternGlobal extern]) | extern <- grinExternFunctions program]
        )
    -- A name is dropped only when this program defines the object and knows
    -- that it needs no marking. See 'codeNames'.
    directObjectsOf named =
      case externObjects named of
        [] -> mentioned
        externs -> Set.toAscList (Set.fromList (externs <> mentioned))
      where
        mentioned = filter (`Set.notMember` untracedNames) (namedObjects named)
    -- The table of an extern function is in its own unit. The public value
    -- of the function is a static object that names that table, so a call
    -- names the object instead.
    externGlobals = Map.fromList [(grinExternName extern, grinExternGlobal extern) | extern <- grinExternFunctions program]
    externObjects named
      | Map.null externGlobals = []
      | otherwise = [global | name <- Set.toList (namedFunctions named), Just global <- [Map.lookup name externGlobals]]
    directCalls =
      MonoidMap.fromMap
        (Map.mapWithKey (\name named -> Set.delete name (Set.filter (`Set.member` definedNames) (namedFunctions named))) names)
    -- The known callers of each function, from the direct calls.
    callers =
      MonoidMap.fromListWith
        (flip (<>))
        [ (callee, [caller])
        | (caller, callees) <- MonoidMap.toList directCalls,
          callee <- Set.toList callees
        ]
    -- A function reaches a traced static object when it mentions one or when
    -- one of its known callees does. A walk from the functions that mention
    -- one, up the callers, finds every such function once and drops the
    -- tables that would only ever be empty.
    reaching = walkCallers (MonoidMap.nonNullKeys directObjects) (Set.toAscList (MonoidMap.nonNullKeys directObjects))
    walkCallers found pending =
      case pending of
        [] -> found
        name : rest ->
          let new = [caller | caller <- MonoidMap.get name callers, not (Set.member caller found)]
           in walkCallers (foldr Set.insert found new) (new <> rest)
    children name =
      Set.toAscList (Set.intersection reaching (MonoidMap.get name directCalls))

-- | Remove each table that names no object and only one child table.
-- Such a table names the same static objects as its child, so its function
-- uses the table of the child. Also remove each table that names the same
-- objects and the same children as another table, so that its function
-- uses that table. The result gives the remaining tables and, for each
-- removed table, the function whose table replaces it.
--
-- After a removal, two children of a table can be the same table, and a
-- table can name itself. The children are then made unique and the table
-- itself is removed from them. A table can then name only one child, so the
-- step repeats until no table changes.
--
-- Each table names a traced static object or a child table that does, so a
-- chain of removed tables ends at a table that names an object. A cycle of
-- such tables cannot occur.
shareTables :: Map FunctionName StaticReferenceTable -> (Map FunctionName StaticReferenceTable, Map FunctionName FunctionName)
shareTables = go Map.empty
  where
    go shared tables
      | Map.null removed = (tables, shared)
      | otherwise = go shared' (Map.mapWithKey (rewrite shared') kept)
      where
        single = Map.mapMaybe onlyChild tables
        -- Of the tables with the same objects and children, the first
        -- table in name order stays.
        firsts = Map.fromListWith (\_ first -> first) [(table, name) | (name, table) <- Map.toAscList (Map.difference tables single)]
        same = Map.fromList [(name, first) | (name, table) <- Map.toList (Map.difference tables single), Just first <- [Map.lookup table firsts], first /= name]
        removed = single <> same
        kept = Map.difference tables removed
        resolve name = maybe name resolve (Map.lookup name removed)
        shared' = Map.map resolve (shared <> removed)
    onlyChild table =
      case table of
        StaticReferenceTable [] [child] -> Just child
        _ -> Nothing
    rewrite shared name table =
      table
        { srtChildren =
            Set.toAscList
              ( Set.delete
                  name
                  (Set.fromList [Map.findWithDefault child child shared | child <- srtChildren table])
              )
        }

-- | The names in the code of one function.
data CodeNames = CodeNames
  { -- | The static objects that the code mentions, in ascending order.
    namedObjects :: ![Text],
    -- | The explicit global references, in ascending order.
    namedGlobals :: ![Text],
    -- | The functions that 'bodyReferences' gives.
    namedFunctions :: !(Set FunctionName)
  }

instance NFData CodeNames where
  rnf (CodeNames objects globals functions) = rnf objects `seq` rnf globals `seq` rnf functions

-- | A function mentions a static object either through an explicit global
-- reference or through a free variable, which the backends materialize as a
-- global address. Both forms name a symbol the function's own code already
-- references, so naming them in a table adds no new link dependency.
--
-- Incremental compilation lowers one module at a time, so a function routinely
-- mentions a static object another module defines and this program knows
-- nothing about. Such an object must still be named, or nothing would keep an
-- imported CAF alive. A name is therefore dropped only when this program
-- defines the object and knows it needs no marking; anything else is named,
-- and the collector decides at run time whether the address is one it tracks.
codeNames :: GrinFunction -> CodeNames
codeNames function =
  CodeNames
    { namedObjects = Set.toAscList (Set.union freeNames globals),
      namedGlobals = Set.toAscList globals,
      namedFunctions = bodyReferences body
    }
  where
    body = grinFunctionBody function
    freeNames =
      Set.map grinVarName $
        Set.difference (freeExprVars body) (Set.fromList (grinFunctionParameters function))
    globals = Set.fromList (grinExprGlobalReferences body)

-- | Code references include calls and the entry functions of future objects.
-- Existing objects carry their own tables. Future objects need an edge from
-- the active function before an allocation can cause a collection.
--
-- An alternative for a closure or a thunk calls the function of the object.
-- The object is an existing object, so the call needs no edge. Without this
-- rule, a function that enters many closures would keep all static objects
-- of all their functions alive.
bodyReferences :: GrinExpr -> Set FunctionName
bodyReferences = referencesWithout Nothing

referencesWithout :: Maybe FunctionName -> GrinExpr -> Set FunctionName
referencesWithout entered expression =
  case expression of
    GrinCall _ name _
      | Just name == entered -> Set.empty
      | otherwise -> Set.singleton name
    GrinBind _ valueExpression body -> referencesWithout entered valueExpression <> referencesWithout entered body
    GrinStoreRec bindings body -> foldMap (nodeReferences . snd) bindings <> referencesWithout entered body
    GrinStoreRecUnchecked bindings body -> foldMap (nodeReferences . snd) bindings <> referencesWithout entered body
    GrinIfWhnf _ ready slow -> referencesWithout entered ready <> referencesWithout entered slow
    GrinCase _ _ alternatives -> foldMap alternativeReferences alternatives
    GrinConstant {} -> Set.empty
    GrinStore node -> nodeReferences node
    GrinEnsureHeap {} -> Set.empty
    GrinAllocate {} -> Set.empty
    GrinSafepoint {} -> Set.empty
    GrinStoreUnchecked node -> nodeReferences node
    GrinCpsUpdate _ _ node -> nodeReferences node
    GrinUpdate {} -> Set.empty
    GrinEval {} -> Set.empty
    GrinCpsEval {} -> Set.empty
    GrinFetch {} -> Set.empty
    GrinPrimitiveCall {} -> Set.empty
    GrinCpsPrimitiveCall {} -> Set.empty
    GrinApply {} -> Set.empty
    GrinForward -> Set.empty
    GrinCpsApply {} -> Set.empty
    GrinContinue {} -> Set.empty
    GrinCpsRaise {} -> Set.empty
    GrinUpdateBlackhole {} -> Set.empty
    GrinHalt {} -> Set.empty
    GrinExit {} -> Set.empty
    GrinThrow {} -> Set.empty
    GrinCatch {} -> Set.empty
    GrinForeignCallExpr {} -> Set.empty
  where
    alternativeReferences alternative =
      let entered' = case grinAltCon alternative of
            GrinTagAlt (GrinClosure name _) -> Just name
            GrinTagAlt (GrinThunk name) -> Just name
            _ -> entered
       in referencesWithout entered' (grinAltRhs alternative)

-- | Constructor nodes have no entry function.
nodeReferences :: GrinNode -> Set FunctionName
nodeReferences node =
  case grinNodeTag node of
    GrinThunk name -> Set.singleton name
    GrinClosure name _
      | name == grinUpdateFrameFunction -> Set.empty
      | otherwise -> Set.singleton name
    GrinConstructor {} -> Set.empty
