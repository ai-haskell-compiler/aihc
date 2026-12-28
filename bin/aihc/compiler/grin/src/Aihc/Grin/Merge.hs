-- | Merge identical functions of a GC-GRIN program.
--
-- Inlining, CPS conversion, and closure conversion give many functions with
-- the same code: a continuation for each call site of an inlined function,
-- or a closure for each copy of a lambda. Two functions are identical when
-- their parameters, results, and bodies are the same after a consistent
-- renaming of their variables, and when the CPS and GC facts of the two
-- functions are the same. One of them then stays, and each reference to the
-- others refers to it.
--
-- The pass runs after GC lowering, because CPS conversion makes most of the
-- identical functions. The backends make the info tables, the entry code,
-- and the static reference tables of a function from its name, so a merged
-- function also has only one of each.
--
-- Another unit can call an exported function by its name, so the pass does
-- not merge exported functions.
--
-- A program that enumerates its thunks and closures also needs the pass
-- before the enumeration. After it, two copies of a function call different
-- dispatchers, and two copies of a thunk entry update different thunks.
-- Thus they are not identical any more.
module Aihc.Grin.Merge
  ( mergeIdenticalFunctions,
    mergeIdenticalPlainFunctions,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind, mapEnumeration)
import Aihc.Grin.Gc (GcGrinProgram (..))
import Aihc.Grin.Syntax
import Aihc.Util.Parallel (parallelMap)
import Control.DeepSeq (NFData (..))
import Control.Monad (guard)
import Control.Monad.Trans.State.Strict (State, evalState, get, put)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Merge identical functions until no two functions are identical.
--
-- A merge can make two other functions identical, for example two functions
-- that each call one of the merged functions. Thus, the merge repeats until
-- a round finds no identical functions. Each round removes at least one
-- function, so the repetition ends.
--
-- Only the key of a function that refers to a removed function changes in a
-- round. Thus, a round computes the keys of these functions again, and it
-- looks only at the groups of these keys. The first round looks at all
-- groups. The functions get their new references once, after the last round.
mergeIdenticalFunctions :: GcGrinProgram -> GcGrinProgram
mergeIdenticalFunctions gc
  | Map.null replacements = gc
  | otherwise = replaceFunctions replacements gc
  where
    replacements = identicalFunctions facts (gcGrinProgram gc)
    facts name =
      FunctionFacts
        { factsContinuation = Map.lookup name (gcFunctionContinuations gc),
          factsFrame = Map.lookup name (gcContinuationFrames gc),
          factsIsContinuation = Set.member name (gcContinuationFunctions gc),
          factsUpdates = Set.member name (gcUpdatingThunks gc)
        }

-- | Merge the identical functions of a program before CPS conversion.
mergeIdenticalPlainFunctions :: GrinProgram -> GrinProgram
mergeIdenticalPlainFunctions program = replaceProgramFunctions (identicalFunctions (const (FunctionFacts Nothing Nothing False False)) program) program

-- | The CPS and GC facts of a function.
data FunctionFacts = FunctionFacts
  { factsContinuation :: !(Maybe GrinVar),
    factsFrame :: !(Maybe ContinuationFrameKind),
    factsIsContinuation :: !Bool,
    factsUpdates :: !Bool
  }

-- | The functions to remove, each with the identical function that stays.
identicalFunctions :: (FunctionName -> FunctionFacts) -> GrinProgram -> Map FunctionName FunctionName
identicalFunctions facts program = mergeRounds candidates groups users (MonoidMap.nonNullKeys groups) Map.empty
  where
    exported = Set.fromList (grinExportedFunctions program)
    -- The candidates in program order. The first function of a group in
    -- program order stays.
    --
    -- The key of each function is a walk of its body, so the keys are made
    -- on all the capabilities. The threads cost more than the walks of a
    -- small program, such as one module.
    eligible = [(index, function) | (index, function) <- zip [0 ..] (grinFunctions program), not (Set.member (grinFunctionName function) exported)]
    candidates =
      IntMap.fromList
        (zip (map fst eligible) (zip (map (grinFunctionName . snd) eligible) (keysOf (hashedKey . functionKey facts . snd) eligible)))
    keysOf = if null (drop 4096 eligible) then map else parallelMap
    groups = positionsByKey candidates
    users =
      MonoidMap.fromList
        [ (referenced, IntSet.singleton index)
        | (index, (_, key)) <- IntMap.toList candidates,
          referenced <- keyFunctions (unhashedKey key)
        ]

-- | The state of the merge rounds: the key of each remaining candidate by its
-- position in the program, the candidates of each key, and the candidates
-- whose keys refer to each function.
mergeRounds ::
  IntMap (FunctionName, HashedKey) ->
  MonoidMap HashedKey IntSet ->
  MonoidMap FunctionName IntSet ->
  Set HashedKey ->
  Map FunctionName FunctionName ->
  Map FunctionName FunctionName
mergeRounds keys groups users dirty done
  | Map.null merged = done
  | otherwise = mergeRounds keys' groups'' users' dirty' done'
  where
    -- The kept and removed positions of each group that has more than one
    -- function.
    merges = mapMaybe merge (Set.toList dirty)
    merge key = do
      (kept, removed) <- IntSet.minView (MonoidMap.get key groups)
      guard (not (IntSet.null removed))
      pure (kept, removed)
    nameAt index = fst (keys IntMap.! index)
    merged =
      Map.fromList
        [ (nameAt removed, nameAt kept)
        | (kept, others) <- merges,
          removed <- IntSet.toList others
        ]
    removedPositions = IntSet.unions (map snd merges)
    rename name = Map.findWithDefault name name merged
    done' = Map.union (Map.map rename done) merged
    keysLeft = IntMap.withoutKeys keys removedPositions
    groups' = groups `MonoidMap.monus` positionsByKey (IntMap.restrictKeys keys removedPositions)
    affected =
      IntMap.restrictKeys
        keysLeft
        (foldMap (`MonoidMap.get` users) (Map.keysSet merged))
    renamed =
      IntMap.map (\(name, old) -> (name, hashedKey (renameKey name rename (unhashedKey old)))) affected
    keys' = IntMap.union renamed keysLeft
    groups'' = groups' `MonoidMap.monus` positionsByKey affected <> moved
    moved = positionsByKey renamed
    users' =
      MonoidMap.nullifyKeysIn (Map.keysSet merged) users
        <> MonoidMap.fromList
          [ (kept, MonoidMap.get removed users)
          | (removed, kept) <- Map.toList merged
          ]
    dirty' = MonoidMap.nonNullKeys moved

-- | The positions of each key.
positionsByKey :: IntMap (FunctionName, HashedKey) -> MonoidMap HashedKey IntSet
positionsByKey m =
  MonoidMap.fromList
    [(key, IntSet.singleton index) | (index, (_, key)) <- IntMap.toList m]

-- | The functions that a key refers to.
keyFunctions :: Key -> [FunctionName]
keyFunctions key = go key []
  where
    go current rest =
      case current of
        KeyNode _ parts -> foldr go rest parts
        KeyFunction name -> name : rest
        _ -> rest

-- | The key of a function after each reference to a removed function refers
-- to its replacement. The key is then the same as the key of the function
-- with the new references.
renameKey :: FunctionName -> (FunctionName -> FunctionName) -> Key -> Key
renameKey self rename = go
  where
    go key =
      case key of
        KeyNode index parts -> KeyNode index (map go parts)
        KeyFunction name ->
          let name' = rename name
           in if name' == self then KeySelf else KeyFunction name'
        _ -> key

-- | Remove the replaced functions and make each reference to one of them
-- refer to its replacement.
replaceFunctions :: Map FunctionName FunctionName -> GcGrinProgram -> GcGrinProgram
replaceFunctions replacements gc =
  gc
    { gcGrinProgram = replaceProgramFunctions replacements (gcGrinProgram gc),
      gcContinuationFunctions = Set.filter (`Map.notMember` replacements) (gcContinuationFunctions gc),
      gcContinuationFrames = Map.withoutKeys (gcContinuationFrames gc) removed,
      gcFunctionContinuations = Map.withoutKeys (gcFunctionContinuations gc) removed,
      gcUpdatingThunks = Set.filter (`Map.notMember` replacements) (gcUpdatingThunks gc),
      gcEnumeration = mapEnumeration rename <$> gcEnumeration gc
    }
  where
    removed = Map.keysSet replacements
    rename name = Map.findWithDefault name name replacements

replaceProgramFunctions :: Map FunctionName FunctionName -> GrinProgram -> GrinProgram
replaceProgramFunctions replacements program =
  program
    { grinFunctions =
        [ function {grinFunctionBody = replaceExpr rename (grinFunctionBody function)}
        | function <- grinFunctions program,
          not (Map.member (grinFunctionName function) replacements)
        ],
      grinGlobals =
        [ global {grinGlobalNode = replaceNode rename (grinGlobalNode global)}
        | global <- grinGlobals program
        ]
    }
  where
    rename name = Map.findWithDefault name name replacements

replaceExpr :: (FunctionName -> FunctionName) -> GrinExpr -> GrinExpr
replaceExpr rename = go
  where
    go expression =
      case expression of
        GrinBind vars value body -> GrinBind vars (go value) (go body)
        GrinStore node -> GrinStore (replaceNode rename node)
        GrinStoreUnchecked node -> GrinStoreUnchecked (replaceNode rename node)
        GrinCpsUpdate name place node -> GrinCpsUpdate (rename name) place (replaceNode rename node)
        GrinStoreRec bindings body -> GrinStoreRec (bindings' bindings) (go body)
        GrinStoreRecUnchecked bindings body -> GrinStoreRecUnchecked (bindings' bindings) (go body)
        GrinFetch tag value -> GrinFetch (replaceTag rename tag) value
        GrinIfWhnf value ready slow -> GrinIfWhnf value (go ready) (go slow)
        GrinCall rep name arguments -> GrinCall rep (rename name) arguments
        GrinCase scrutinee binder alternatives ->
          GrinCase scrutinee binder (distinctTags [alternative {grinAltCon = altCon (grinAltCon alternative), grinAltRhs = go (grinAltRhs alternative)} | alternative <- alternatives])
        GrinEval mode rep value -> GrinEval (update mode) rep value
        GrinCpsEval mode rep value continuation -> GrinCpsEval (update mode) rep value continuation
        _ -> expression
    altCon con =
      case con of
        GrinTagAlt tag -> GrinTagAlt (replaceTag rename tag)
        _ -> con
    update mode =
      case mode of
        EvalEnter name -> EvalEnter (rename name)
        _ -> mode
    bindings' bindings = [(var, replaceNode rename node) | (var, node) <- bindings]

-- | Keep the first alternative of each tag. A dispatcher has one alternative
-- for each function, so two functions that merge leave two alternatives for
-- one tag.
distinctTags :: [GrinAlt] -> [GrinAlt]
distinctTags = go Set.empty
  where
    go seen alternatives =
      case alternatives of
        [] -> []
        alternative : rest
          | GrinTagAlt tag <- grinAltCon alternative ->
              if Set.member tag seen
                then go seen rest
                else alternative : go (Set.insert tag seen) rest
          | otherwise -> alternative : go seen rest

replaceNode :: (FunctionName -> FunctionName) -> GrinNode -> GrinNode
replaceNode rename node = node {grinNodeTag = replaceTag rename (grinNodeTag node)}

replaceTag :: (FunctionName -> FunctionName) -> GrinNodeTag -> GrinNodeTag
replaceTag rename tag =
  case tag of
    GrinClosure name layouts -> GrinClosure (rename name) layouts
    GrinThunk name -> GrinThunk (rename name)
    GrinConstructor {} -> tag

-- | The comparison key of a function. Two functions have the same key when
-- they are identical.
data Key
  = KeyNode !Int ![Key]
  | KeyInt !Integer
  | KeyChar !Char
  | KeyText !Text
  | KeyBytes !ByteString
  | KeyRep !GrinRep
  | KeyResult !GrinResultRep
  | KeyFunction !FunctionName
  | KeySelf
  | KeyVar !Int !GrinRep
  deriving (Eq, Ord)

instance NFData Key where
  rnf key =
    case key of
      KeyNode _ parts -> rnf parts
      _ -> ()

-- | A key with a hash of it. Two keys of different functions are often
-- large and have the same start, so a comparison of two keys first
-- compares their hashes. The hash is a fixed function of the key, so the
-- order of the keys does not change from one run to the next.
data HashedKey = HashedKey !Int !Key
  deriving (Eq, Ord)

instance NFData HashedKey where
  rnf (HashedKey _ key) = rnf key

hashedKey :: Key -> HashedKey
hashedKey key = HashedKey (hashKey key) key

unhashedKey :: HashedKey -> Key
unhashedKey (HashedKey _ key) = key

-- | An FNV-1a style hash of the structure of a key.
hashKey :: Key -> Int
hashKey = go 0x0bf29ce484222325
  where
    mix :: Int -> Int -> Int
    mix hash value = (hash `xor` value) * 0x100000001b3
    text :: Int -> Text -> Int
    text = T.foldl' (\current char -> mix current (fromEnum char))
    go :: Int -> Key -> Int
    go hash key =
      case key of
        KeyNode index parts -> List.foldl' go (mix (mix hash 1) index) parts `mix` length parts
        KeyInt value -> mix (mix hash 2) (fromInteger value)
        KeyChar value -> mix (mix hash 3) (fromEnum value)
        KeyText value -> text (mix hash 4) value
        KeyBytes value -> BS.foldl' (\current byte -> mix current (fromIntegral byte)) (mix hash 5) value
        -- A representation is not hashed: the comparison of two keys
        -- with the same hash compares it.
        KeyRep _ -> mix hash 6
        KeyResult _ -> mix hash 7
        KeyFunction name -> text (mix hash 8) (unFunctionName name)
        KeySelf -> mix hash 9
        KeyVar number _ -> mix (mix hash 10) number

-- | The number of each variable, in the order of its first occurrence.
type KeyM = State (Map GrinVar Int)

functionKey :: (FunctionName -> FunctionFacts) -> GrinFunction -> Key
functionKey facts function =
  evalState
    ( do
        parameters <- mapM varKey (grinFunctionParameters function)
        continuation <- traverse varKey continuationVar
        body <- exprKey name (grinFunctionBody function)
        pure
          ( KeyNode
              0
              [ KeyNode 0 parameters,
                KeyResult (grinFunctionResultRep function),
                KeyInt (frameCode frame),
                KeyInt (if isContinuation then 1 else 0),
                KeyInt (if updates then 1 else 0),
                maybe (KeyNode 0 []) (KeyNode 1 . pure) continuation,
                body
              ]
          )
    )
    Map.empty
  where
    name = grinFunctionName function
    FunctionFacts continuationVar frame isContinuation updates = facts name
    frameCode = maybe (-1) (toInteger . fromEnum)

varKey :: GrinVar -> KeyM Key
varKey var = do
  numbers <- get
  case Map.lookup var numbers of
    Just number -> pure (KeyVar number (grinVarRuntimeRep var))
    Nothing -> do
      let number = Map.size numbers
      put (Map.insert var number numbers)
      pure (KeyVar number (grinVarRuntimeRep var))

exprKey :: FunctionName -> GrinExpr -> KeyM Key
exprKey self = go
  where
    node index parts = KeyNode index <$> sequence parts
    values = fmap (KeyNode 0) . mapM valueKey
    vars = fmap (KeyNode 0) . mapM varKey
    function name = pure (if name == self then KeySelf else KeyFunction name)
    nodeKey (GrinNode tag fields) = node 0 [tagKey tag, values fields]
    tagKey tag =
      case tag of
        GrinConstructor name remaining -> node 0 [pure (KeyText name), pure (KeyInt (toInteger remaining))]
        GrinClosure name layouts -> node 1 [function name, pure (KeyNode 0 [KeyNode 0 (map KeyRep layout) | layout <- layouts])]
        GrinThunk name -> node 2 [function name]
    bindings entries = KeyNode 0 <$> mapM (\(var, value) -> node 0 [varKey var, nodeKey value]) entries
    update mode =
      case mode of
        EvalUpdate -> pure (KeyInt 0)
        EvalSingleEntry -> pure (KeyInt 1)
        EvalEnter name -> function name
    go expression =
      case expression of
        GrinConstant vs -> node 0 [values vs]
        GrinBind bound value body -> node 1 [vars bound, go value, go body]
        GrinStore n -> node 2 [nodeKey n]
        GrinEnsureHeap required roots -> node 3 [valueKey required, values roots]
        GrinAllocate required pinned roots -> node 4 [valueKey required, valueKey pinned, values roots]
        GrinSafepoint top roots -> node 5 [maybe (pure (KeyNode 0 [])) (fmap (KeyNode 1 . pure) . valueKey) top, values roots]
        GrinStoreUnchecked n -> node 6 [nodeKey n]
        GrinStoreRec entries body -> node 7 [bindings entries, go body]
        GrinStoreRecUnchecked entries body -> node 8 [bindings entries, go body]
        GrinUpdate pointer value -> node 9 [valueKey pointer, valueKey value]
        GrinEval mode rep value -> node 10 [update mode, pure (KeyRep rep), valueKey value]
        GrinCpsEval mode rep value continuation -> node 11 [update mode, pure (KeyRep rep), valueKey value, valueKey continuation]
        GrinFetch tag value -> node 12 [tagKey tag, valueKey value]
        GrinIfWhnf value ready slow -> node 13 [valueKey value, go ready, go slow]
        GrinCall rep name arguments -> node 14 [pure (KeyResult rep), function name, values arguments]
        GrinPrimitiveCall rep name arguments -> node 15 [pure (KeyRep rep), pure (KeyText name), values arguments]
        GrinCpsPrimitiveCall rep name arguments continuation -> node 16 [pure (KeyRep rep), pure (KeyText name), values arguments, valueKey continuation]
        GrinApply rep value groups -> node 17 [pure (KeyResult rep), valueKey value, KeyNode 0 <$> mapM values groups]
        GrinForward -> node 18 []
        GrinCpsApply rep value groups continuation -> node 19 [pure (KeyResult rep), valueKey value, KeyNode 0 <$> mapM values groups, valueKey continuation]
        GrinContinue continuation arguments -> node 20 [valueKey continuation, values arguments]
        GrinCpsRaise exception continuation -> node 21 [valueKey exception, valueKey continuation]
        GrinUpdateBlackhole pointer value -> node 22 [valueKey pointer, valueKey value]
        GrinHalt vs -> node 23 [values vs]
        GrinCpsUpdate name place n -> node 29 [function name, values place, nodeKey n]
        GrinExit status -> node 24 [valueKey status]
        GrinCase scrutinee binder alternatives -> node 25 [valueKey scrutinee, varKey binder, KeyNode 0 <$> mapM alternativeKey alternatives]
        GrinThrow exception -> node 26 [valueKey exception]
        GrinCatch rep action handler state -> node 27 [pure (KeyRep rep), valueKey action, valueKey handler, values state]
        -- A foreign call has no order. Its printed form identifies it, and
        -- foreign calls are rare.
        GrinForeignCallExpr call arguments -> node 28 [pure (KeyText (T.pack (show call))), values arguments]
    alternativeKey (GrinAlt con binders rhs) = node 0 [altConKey con, vars binders, go rhs]
    altConKey con =
      case con of
        GrinDataAlt name index -> pure (KeyNode 0 [KeyText name, KeyInt (toInteger index)])
        GrinLitAlt literal -> pure (KeyNode 1 [literalKey literal])
        GrinDefaultAlt -> pure (KeyNode 2 [])
        GrinTagAlt tag -> KeyNode 3 . pure <$> tagKey tag

valueKey :: GrinValue -> KeyM Key
valueKey value =
  case value of
    GrinVarValue var -> varKey var
    GrinGlobalValue name -> pure (KeyNode 1 [KeyText name])
    GrinLitValue literal -> pure (KeyNode 2 [literalKey literal])

literalKey :: GrinLiteral -> Key
literalKey literal =
  case literal of
    GrinLitInt rep value -> KeyNode 0 [KeyRep rep, KeyInt value]
    GrinLitChar rep value -> KeyNode 1 [KeyRep rep, KeyChar value]
    GrinLitAddr bytes -> KeyNode 2 [KeyBytes bytes]
