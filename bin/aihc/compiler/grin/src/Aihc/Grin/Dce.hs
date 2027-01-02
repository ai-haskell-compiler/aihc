-- | Drop the GRIN definitions that nothing outside the program can reach.
--
-- Reachability starts from the public globals: the names another unit can
-- link against. A separate build of one module keeps what that module
-- exports and what its exports use, and a whole-program build, which has
-- demoted every declaration but the entry to private before lowering, keeps
-- only what the entry uses. The same sweep serves both.
--
-- Two kinds of definition survive lowering with nothing left to reach them.
-- A static closure exists only because some use named a private function as
-- a value; when simplification replaces that use with a direct call, the
-- closure is orphaned. A dictionary is the same story one step further out:
-- once every field selection reads the field of a known static node, nothing
-- names the node. Neither is visible before GRIN, so System FC pruning
-- cannot see either one.
--
-- The sweep runs before the CPS transform, which appends continuation
-- functions that are reachable by construction from the functions that use
-- them.
module Aihc.Grin.Dce
  ( dceGrinProgram,
    sweptGrinProgram,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Parallel (overFunctions)
import Aihc.Grin.Syntax
import Control.DeepSeq (NFData (..))
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | One definition of the program. A global and a function never collide:
-- the two live in separate namespaces, and a value can own one of each.
data Key
  = GlobalKey !Text
  | FunctionKey !FunctionName
  | ConstructorKey !Text
  deriving (Eq, Ord, Show)

instance NFData Key where
  rnf key = key `seq` ()

-- | Sweep a program and check the result: no definition that survives may
-- name one that did not.
--
-- The reachability closure makes that true by construction, so a failure
-- means the reference reader below missed a place a name can occur — a node
-- kind or an expression form it does not walk. That is a silent bug
-- otherwise: the name goes missing and the object file loses a symbol or a
-- layout that something still needs. The check reads references back with
-- the program-wide walks in 'Aihc.Grin.Syntax', not with the per-definition
-- reader the sweep uses, so a gap in one is visible to the other.
sweptGrinProgram :: GrinProgram -> Either String GrinProgram
sweptGrinProgram program
  | null dangling = Right swept
  | otherwise =
      Left
        ( "GRIN dead-code elimination dropped definitions that the program still names: "
            <> T.unpack (T.intercalate ", " dangling)
        )
  where
    (swept, dropped) = sweep program
    dangling
      | Set.null dropped = []
      | otherwise = sort (map keyName (Set.toList (Set.fromList (concatMap (nodeDangling . grinGlobalNode) (grinGlobals swept) <> concat inFunctions))))
    inFunctions = overFunctions (exprDangling . grinFunctionBody) (grinFunctions swept)
    nodeDangling node = lost (grinNodeGlobalReferences node) (grinNodeConstructorTags node) (grinNodeFunctionNames node)
    exprDangling body = lost (grinExprGlobalReferences body) (grinExprConstructorTags body) (grinExprFunctionNames body)
    lost globals constructors functions =
      filter (`Set.member` dropped) (concatMap staticKeys globals <> map ConstructorKey constructors <> map FunctionKey functions)
    keyName key =
      case key of
        GlobalKey name -> name
        ConstructorKey name -> name
        FunctionKey name -> unFunctionName name

-- | The definitions of a program.
definitions :: GrinProgram -> [Key]
definitions program =
  map (GlobalKey . grinGlobalName) (grinGlobals program)
    <> map (FunctionKey . grinFunctionName) (grinFunctions program)
    <> map (ConstructorKey . grinConstructorName) (grinConstructors program)
    <> map (FunctionKey . grinExternName) (grinExternFunctions program)

-- | The definitions that a global-table reference can name.
--
-- A global-table reference names a static object, and a nullary
-- constructor has one without declaring a global: the backends give the
-- constructor a shared object that stands for every value of it. Such a
-- reference therefore reaches whichever of the two the program has.
staticKeys :: Text -> [Key]
staticKeys name = [GlobalKey name, ConstructorKey name]

-- | Keep the definitions that a public global or an exported function
-- reaches, and drop the rest.
dceGrinProgram :: GrinProgram -> GrinProgram
dceGrinProgram = fst . sweep

-- | The program without the definitions that nothing reaches, and these
-- definitions.
sweep :: GrinProgram -> (GrinProgram, Set Key)
sweep program
  | Set.null dropped = (program, dropped)
  | otherwise =
      ( program
          { grinGlobals = filter (kept . GlobalKey . grinGlobalName) (grinGlobals program),
            grinFunctions = filter (kept . FunctionKey . grinFunctionName) (grinFunctions program),
            grinConstructors = filter (kept . ConstructorKey . grinConstructorName) (grinConstructors program),
            grinExternFunctions = filter (kept . FunctionKey . grinExternName) (grinExternFunctions program)
          },
        dropped
      )
  where
    kept key = Set.notMember key dropped
    dropped = Map.keysSet (Map.filter (`IntSet.notMember` reachable) numbers)
    -- A number for each definition, so that the threads make small sets of
    -- what each function names.
    numbers = Map.fromList (zip (definitions program) [0 ..])
    numbered keys = IntSet.fromList (mapMaybe (`Map.lookup` numbers) keys)
    reachable =
      close
        IntSet.empty
        ( numbered
            ( map GlobalKey (grinGlobalRoots program)
                <> map ConstructorKey (grinConstructorRoots program)
                <> map FunctionKey (grinExportedFunctions program)
            )
        )
    -- Add the pending definitions, and then all that they name.
    close visited pending
      | IntSet.null new = visited
      | otherwise = close (IntSet.union visited new) (IntSet.unions [IntMap.findWithDefault IntSet.empty key references | key <- IntSet.toList new])
      where
        new = IntSet.difference pending visited
    -- What each definition names. A constructor names nothing: its layout
    -- holds runtime representations, not names.
    references =
      IntMap.fromListWith
        IntSet.union
        ( [ (numbers Map.! GlobalKey (grinGlobalName global), numbered (concatMap staticKeys (grinNodeGlobalReferences node) <> map FunctionKey (grinNodeFunctionNames node) <> map ConstructorKey (grinNodeConstructorTags node)))
          | global <- grinGlobals program,
            let node = grinGlobalNode global
          ]
            <> zip (map ((numbers Map.!) . FunctionKey . grinFunctionName) functions) (numbers `seq` overFunctions bodyReferences functions)
        )
    functions = grinFunctions program
    bodyReferences function =
      numbered (concatMap staticKeys (bodyGlobals function) <> map FunctionKey (grinExprFunctionNames body) <> map ConstructorKey (grinExprConstructorTags body))
      where
        body = grinFunctionBody function
    -- A body names a global either as an explicit global-table reference or,
    -- where lowering left one behind, as a free variable. Reading both is
    -- what 'Aihc.Grin.Srt' does to find the static objects of a function,
    -- and a free variable that happens to share a name with a global only
    -- ever keeps a definition that is already there.
    bodyGlobals function =
      grinExprGlobalReferences body
        <> [ grinVarName var
           | var <- Set.toList (Set.difference (freeExprVars body) parameters)
           ]
      where
        body = grinFunctionBody function
        parameters = Set.fromList (grinFunctionParameters function)
