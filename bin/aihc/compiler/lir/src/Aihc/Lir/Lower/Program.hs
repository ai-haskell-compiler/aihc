{-# LANGUAGE OverloadedStrings #-}

-- | Facts about a GRIN program that the lowering uses.
module Aihc.Lir.Lower.Program
  ( constructorStage,
    directFrameEntries,
    calledFunctions,
    tagPlaces,
    thunkEntryCall,
    inPositions,
    inParameterOrder,
    privateParameterPositions,
    directThunkEntries,
    thunkEntryFields,
    selfUpdatingThunkArity,
    constructorStageSymbol,
    costCentreFunction,
    functionNameParts,
    hasForeignCall,
    hasExpression,
    tableCompareLimit,
    constructorSwitchThreshold,
    programNodes,
    programIdentityCaseConstructors,
    programRepError,
    requiredNodeConstructorInfos,
    runtimeInfoKeyStages,
    runtimeInfoFunctionName,
    runtimeInfoKeyFields,
    runtimeInfoKeyLayout,
    runtimeInfoKeyRemainingArity,
    runtimeInfoKeyObjectKind,
    runtimeInfoKeyNext,
  )
where

import Aihc.Grin.Gc (thunkOwnerWords, ThunkLayout (..))
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerError (..))
import Aihc.Lir.Lower.Layout (constructorInfoSymbol, repType, runtimeObjectClosure, runtimeObjectNode, runtimeObjectPartialConstructor, runtimeObjectThunk)
import Aihc.Lir.Lower.Env (ConstructorStage (..), LowerEnv (..), ParameterPositions, RuntimeInfoKey (..))
import Aihc.Lir.Syntax
import Aihc.Native (renderLinkedPartialConstructorInfoSymbol)
import Control.Applicative ((<|>))
import Data.Char (isDigit)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The stage a node tag names. GRIN counts the arguments a constructor still
-- wants; zero of them means the constructor is finished.
constructorStage :: Int -> ConstructorStage
constructorStage remaining
  | remaining == 0 = SaturatedConstructor
  | otherwise = PartialConstructor

-- | A frame can enter its body when no direct call needs the original ABI.
-- A body with a reservation replays through its frame: see 'Replay'.
directFrameEntries :: Set FunctionName -> Set FunctionName -> Map FunctionName [Type] -> Map FunctionName [RuntimeInfoKey] -> Set FunctionName -> Map FunctionName Int
directFrameEntries frames forwards parameters shapes called =
  Map.fromList
    [ (name, length fields)
    | (name, [ClosureRuntimeInfo _ fields layouts]) <- Map.toList shapes,
      Set.member name frames,
      Set.notMember name forwards,
      Set.notMember name called,
      not (null layouts),
      length layouts <= grinApplyGroupLimit,
      Map.lookup name parameters == Just (map repType (fields <> concat layouts))
    ]

-- | The functions that a direct call of the program names. The call of the
-- entry of a thunk from the case that selects it is not such a call, because
-- that case has the thunk. See 'thunkEntryCall'.
calledFunctions :: GrinProgram -> Set FunctionName
calledFunctions program = foldl' (\names function -> calls names (grinFunctionBody function)) Set.empty (grinFunctions program)
  where
    calls names expression = case expression of
      GrinCall _ name _ -> Set.insert name names
      GrinCase scrutinee _ alternatives -> foldl' calls names [grinAltRhs alternative | alternative <- alternatives, isNothing (thunkEntryCall scrutinee alternative)]
      _ -> foldl' calls names (grinSubexpressions expression)

-- | A key for each tag of a thunk or of a closure in a case. The order of the
-- keys keeps the tags of one case together: first the tags of the largest
-- case, and in them the tags of the next one. A key is the ascending list of
-- the ranks of the cases with the tag. Each list has a last element that is
-- larger than each rank, thus a tag of more cases comes first.
tagPlaces :: GrinProgram -> Map (FunctionName, Maybe Int) [Int]
tagPlaces program =
  Map.map
    (<> [maxBound])
    (Map.fromListWith (flip (<>)) [(tag, [rank]) | (rank, tags) <- zip [0 ..] ranked, tag <- Set.toAscList tags])
  where
    ranked = List.sortOn (negate . Set.size) (Set.toAscList (foldl' cases Set.empty (map grinFunctionBody (grinFunctions program))))
    cases known expression = foldl' cases (known' expression) (grinSubexpressions expression)
      where
        known' (GrinCase _ _ alternatives)
          | tags <- Set.fromList [tag | GrinTagAlt node <- map grinAltCon alternatives, Just tag <- [tagOf node]],
            Set.size tags > tableCompareLimit =
              Set.insert tags known
        known' _ = known
    tagOf node = case node of
      GrinThunk name -> Just (name, Nothing)
      GrinClosure name layouts -> Just (name, Just (length layouts))
      GrinConstructor {} -> Nothing

-- | The entry that an alternative calls when it only enters the thunk of the
-- case: the arguments are the fields of the thunk, the thunk, and the
-- continuation. The result also has the last two arguments.
thunkEntryCall :: GrinValue -> GrinAlt -> Maybe (FunctionName, [GrinValue])
thunkEntryCall scrutinee alternative =
  case (grinAltCon alternative, grinAltRhs alternative) of
    (GrinTagAlt (GrinThunk name), GrinCall _ callee arguments)
      | callee == name,
        (fields, supplied@[object, _]) <- splitAt (length arguments - 2) arguments,
        fields == map GrinVarValue (grinAltBinders alternative),
        object == scrutinee ->
          Just (name, supplied)
    _ -> Nothing

-- | The expressions directly in an expression.
grinSubexpressions :: GrinExpr -> [GrinExpr]
grinSubexpressions expression = case expression of
  GrinBind _ value body -> [value, body]
  GrinStoreRec _ body -> [body]
  GrinStoreRecUnchecked _ body -> [body]
  GrinIfWhnf _ ready slow -> [ready, slow]
  GrinCase _ _ alternatives -> map grinAltRhs alternatives
  _ -> []

-- | Values in the order of the GRIN parameters, put in the order of the Lir
-- parameters.
inPositions :: ParameterPositions -> [a] -> [a]
inPositions positions values = map snd (List.sortOn fst (zip positions values))

-- | The arguments or the parameters of a function in the order of its Lir
-- parameters. The definition, a replay, a direct call, and the enter stub
-- all use this order.
inParameterOrder :: LowerEnv -> FunctionName -> [a] -> [a]
inParameterOrder env name = maybe id inPositions (Map.lookup name (envParameterPositions env))

-- | The parameter positions of the private functions that do not take their
-- parameters in the order of GRIN. The calling convention gives each
-- position its own register, so a value that has the same position in a
-- function and in the function that it calls needs no move.
--
-- The first call of a private function gives the positions: an argument that
-- is a parameter of the caller keeps its position. A reservation gives new
-- names to the live values, and they keep the positions too. A function that
-- only an enter stub calls takes the supplied values where the stub receives
-- them.
--
-- Most jumps go to the continuation of an evaluation. The ready branch of the
-- WHNF test calls it with the parameters of the caller, and the enter stub of
-- its frame can load the captures into any registers.
--
-- Another unit can call an exported function, and the runtime enters the
-- functions of the direct entries, so these functions keep the order of GRIN.
privateParameterPositions :: Set FunctionName -> Set FunctionName -> Map FunctionName Int -> Map FunctionName [RuntimeInfoKey] -> Set FunctionName -> GrinProgram -> Map FunctionName ParameterPositions
privateParameterPositions exported frames directEntries shapes called program =
  Map.filter (\positions -> positions /= grinOrder (length positions)) (foldl' visitRoot Map.empty (roots <> others))
  where
    functions = Map.fromList [(grinFunctionName function, function) | function <- grinFunctions program]
    -- A caller comes before the functions that it calls.
    (others, roots) = List.partition ((`Set.member` called) . grinFunctionName) (grinFunctions program)
    fixed name = Set.member name exported || Map.member name directEntries
    grinOrder count = [0 .. count - 1]
    visitRoot known function
      | Map.member name known = known
      | otherwise = visit (Map.insert name positions known) function positions
      where
        name = grinFunctionName function
        count = length (grinFunctionParameters function)
        positions
          | fixed name = grinOrder count
          | otherwise = case Map.lookup name shapes of
              -- The stub receives the object, the continuation if it takes
              -- one, and the supplied values.
              Just (ClosureRuntimeInfo _ fields layouts : _)
                | length fields + length (concat layouts) + (if Set.member name frames then 0 else 1) /= count -> grinOrder count
                | Set.member name frames -> place (stored <> map Just [1 .. supplied])
                | otherwise -> place (stored <> map Just [2 .. supplied + 1] <> [Just 1])
                where
                  stored = map (const Nothing) fields
                  supplied = length (concat layouts)
              _ -> grinOrder count
    visit known function positions = calls initial known (grinFunctionBody function)
      where
        -- A direct entry receives the object first, and it loads the stored
        -- values.
        initial = Map.fromList $ case Map.lookup (grinFunctionName function) directEntries of
          Just stored -> zip (drop stored (grinFunctionParameters function)) [1 ..]
          Nothing -> zip (grinFunctionParameters function) positions
        calls places current expression = case expression of
          GrinBind vars bound body
            | renamed@(_ : _) <- renamedRoots vars bound ->
                let moved = Map.fromList [(var, position) | (var, root) <- renamed, Just position <- [wanted places root]]
                 in calls (Map.union moved places) current body
          GrinCall _ callee arguments
            | Map.notMember callee current,
              not (fixed callee),
              Just target <- Map.lookup callee functions ->
                let chosen = place (map (wanted places) arguments)
                 in visit (Map.insert callee chosen current) target chosen
          _ -> foldl' (calls places) current (grinSubexpressions expression)
        wanted places argument = case argument of
          GrinVarValue var -> Map.lookup var places
          _ -> Nothing
    -- A collection can move the live values, so these operations give each
    -- live value a new name.
    renamedRoots vars bound = case bound of
      GrinEnsureHeap _ live -> zip vars live
      GrinSafepoint _ live -> zip vars live
      GrinAllocate _ _ live -> zip (drop 1 vars) live
      _ -> []
    -- Each value gets the position that it wants, if the function has that
    -- position and no earlier value has it. The other values take the free
    -- positions in their order.
    place :: [Maybe Int] -> ParameterPositions
    place wants = fill 0 wants
      where
        count = length wants
        owners = Map.fromListWith (\_ first -> first) [(position, index) | (index, Just position) <- zip [0 :: Int ..] wants, position < count]
        fill = go [position | position <- [0 .. count - 1], Map.notMember position owners]
        go free index rest = case rest of
          [] -> []
          Just position : more
            | Map.lookup position owners == Just index -> position : go free (index + 1) more
          _ : more -> case free of
            position : others' -> position : go others' (index + 1) more
            [] -> []

-- | A thunk can enter its body directly when no direct call needs the
-- original ABI and the body has no reservation. The body then takes the
-- thunk and the continuation, and loads the free variables itself. Each
-- frame push of the body checks the stack, because the body has no replay. A
-- body with a reservation keeps its stub: a replay could not load the free
-- variables again, because another capability can update the thunk in the
-- meantime, and the collector does not scan the free variables of an
-- evaluated thunk. In a program with an enumeration, the replay evaluates
-- the thunk again, thus each body can load the free variables. See
-- 'enterThunkSymbol'.
directThunkEntries :: Bool -> Set FunctionName -> Map FunctionName [Type] -> Map FunctionName [RuntimeInfoKey] -> Set FunctionName -> GrinProgram -> Map FunctionName Int
directThunkEntries enumerated updating parameters shapes called program =
  Map.fromList
    [ (name, length stored)
    | (name, [ThunkRuntimeInfo _ fields]) <- Map.toList shapes,
      Set.notMember name called,
      enumerated || Set.notMember name reserved,
      let stored = thunkEntryFields updating parameters name fields,
      Map.lookup name parameters == Just (stored <> [Ptr | Set.member name updating] <> [Ptr])
    ]
  where
    reserved = Set.fromList [grinFunctionName function | function <- grinFunctions program, reservation (grinFunctionBody function)]
    reservation expression = case expression of
      GrinEnsureHeap {} -> True
      GrinAllocate {} -> True
      GrinSafepoint {} -> True
      _ -> any reservation (grinSubexpressions expression)

-- | The fields of a thunk that its entry reads. A thunk that updates itself
-- can have more fields, which only make it large enough for its result. The
-- entry of such a thunk takes the thunk and the continuation after the
-- fields.
thunkEntryFields :: Set FunctionName -> Map FunctionName [Type] -> FunctionName -> [GrinRep] -> [Type]
thunkEntryFields updating parameters name fields
  | Set.member name updating = take (length (Map.findWithDefault [] name parameters) - 2) types
  | otherwise = types
  where
    types = map repType fields

-- | The remaining_arity byte of the info table of a thunk that updates
-- itself. An evaluation in the runtime then pushes no update frame. The
-- runtime has the same value in @AIHC_THUNK_SELF_UPDATING@.
selfUpdatingThunkArity :: Int
selfUpdatingThunkArity = 1

constructorStageSymbol :: Text -> ConstructorStage -> Symbol
constructorStageSymbol name stage =
  case stage of
    SaturatedConstructor -> constructorInfoSymbol name 0
    PartialConstructor -> Symbol (renderLinkedPartialConstructorInfoSymbol name)

-- | Aggregate representations describe results, never individual slots.
-- | A slot holds one scalar.
slotRepError :: GrinRep -> Maybe LowerError
slotRepError representation =
  case representation of
    SumRep {} -> Just (LowerUnsupportedRuntimeRep representation)
    TupleRep {} -> Just (LowerUnsupportedRuntimeRep representation)
    _ -> runtimeRepError representation

runtimeRepError :: GrinRep -> Maybe LowerError
runtimeRepError runtimeRep =
  case runtimeRep of
    VecRep {} -> Just (LowerUnsupportedRuntimeRep runtimeRep)
    TupleRep reps -> firstError runtimeRepError reps
    SumRep reps -> firstError runtimeRepError reps
    _ -> Nothing

-- | The function whose cost centre a function uses. A continuation that the
-- CPS pass made has the name of its function with @_cont@ and an optional
-- number, and it uses the cost centre of that function. The frame entry of
-- a continuation has the name of the continuation with @_frame@. Each other
-- function has its own cost centre.
costCentreFunction :: Set FunctionName -> FunctionName -> FunctionName
costCentreFunction continuations name
  | name `Set.member` continuations = FunctionName (stripContinuation (dropFrame (unFunctionName name)))
  | otherwise = name
  where
    dropFrame text = fromMaybe text (T.stripSuffix "_frame" text)
    stripContinuation text =
      case T.stripSuffix "_cont" text of
        Just parent -> parent
        Nothing ->
          let (base, digits) = T.breakOnEnd "_cont_" text
           in case T.stripSuffix "_cont_" base of
                Just parent | not (T.null digits), T.all isDigit digits -> parent
                _ -> text

-- | The package, the module, and the name of a GRIN function or
-- constructor, as the profiles show them. A name without a scope has an
-- empty package and module.
functionNameParts :: FunctionName -> ((Text, Text), Text)
functionNameParts name =
  case grinNameScope (unFunctionName name) of
    Just (GrinScope packageName moduleName, base) -> ((printable packageName, printable moduleName), printable (dropSigil base))
    Nothing -> (("", ""), printable (dropSigil (unFunctionName name)))
  where
    -- A GRIN function of a value has the name of the value after a sigil.
    dropSigil text = fromMaybe text (T.stripPrefix "$" text)
    printable = T.map (\c -> if c < ' ' then ':' else c)

hasForeignCall :: (GrinForeignTarget -> Bool) -> GrinExpr -> Bool
hasForeignCall predicate = hasExpression $ \expression -> case expression of
  GrinForeignCallExpr call _ -> predicate (grinForeignCallTarget call)
  _ -> False

hasExpression :: (GrinExpr -> Bool) -> GrinExpr -> Bool
hasExpression predicate expression =
  predicate expression || case expression of
    GrinBind _ value body -> descend value || descend body
    GrinStoreRecUnchecked _ body -> descend body
    GrinIfWhnf _ ready slow -> descend ready || descend slow
    GrinCase _ _ alternatives -> any (descend . grinAltRhs) alternatives
    _ -> False
  where
    descend = hasExpression predicate

-- | A case with this many info tables or fewer compares the header of the
-- object with each table.
tableCompareLimit :: Int
tableCompareLimit = 4

-- | A case with this many constructor alternatives or more selects its
-- alternative from the constructor index of the info table. A case with
-- fewer compares the table address in the header with each constructor.
-- That compare needs no load of the table, and the index load is one load
-- for the full case.
constructorSwitchThreshold :: Int
constructorSwitchThreshold = 4

-- Program queries

programNodes :: GrinProgram -> [GrinNode]
programNodes program = map grinGlobalNode (grinGlobals program) <> concatMap (exprNodes . grinFunctionBody) (grinFunctions program)

exprNodes :: GrinExpr -> [GrinNode]
exprNodes expression =
  case expression of
    GrinBind _ value body -> exprNodes value <> exprNodes body
    GrinStore node -> [node]
    GrinStoreUnchecked node -> [node]
    GrinStoreRec bindings body -> map snd bindings <> exprNodes body
    GrinStoreRecUnchecked bindings body -> map snd bindings <> exprNodes body
    GrinCpsUpdate _ _ node -> [node]
    GrinIfWhnf _ ready slow -> exprNodes ready <> exprNodes slow
    GrinCase _ _ alternatives -> concatMap (exprNodes . grinAltRhs) alternatives
    _ -> []

-- | The constructors whose saturated table a case compares the identity of
-- an object against. 'compileCase' does this when the target has no pointer
-- tags and the case has fewer than 'constructorSwitchThreshold' constructor
-- alternatives.
programIdentityCaseConstructors :: GrinProgram -> [Text]
programIdentityCaseConstructors program = concatMap (exprConstructors . grinFunctionBody) (grinFunctions program)
  where
    exprConstructors expression =
      case expression of
        GrinBind _ value body -> exprConstructors value <> exprConstructors body
        GrinStoreRec _ body -> exprConstructors body
        GrinStoreRecUnchecked _ body -> exprConstructors body
        GrinIfWhnf _ ready slow -> exprConstructors ready <> exprConstructors slow
        GrinCase _ _ alternatives ->
          let names = [name | GrinDataAlt name _ <- map grinAltCon alternatives]
              tested
                | any ((== GrinDefaultAlt) . grinAltCon) alternatives = names
                | otherwise = take (length names - 1) names
           in [name | length names < constructorSwitchThreshold, name <- tested]
                <> concatMap (exprConstructors . grinAltRhs) alternatives
        _ -> []

-- | The first error of a check of each representation in the program. Each
-- representation of a slot must be scalar: see 'slotRepError'. The walk
-- makes no list of the representations, because a program has one for each
-- variable and each value.
programRepError :: GrinProgram -> Maybe LowerError
programRepError program =
  firstError resultError (grinFunctions program)
    <|> firstError (slotRepError . grinValueRuntimeRep . GrinLitValue) (grinProgramLiterals program)
    <|> firstError nodeError (programNodes program)
    <|> firstError (firstError (firstError slotRepError) . grinConstructorLayouts) (grinConstructors program)
    <|> firstError functionError (grinFunctions program)
  where
    resultError function = case grinFunctionResultRep function of
      ResultRep rep -> runtimeRepError rep
      _ -> Nothing
    nodeError node = tagError (grinNodeTag node) <|> firstError (slotRepError . grinValueRuntimeRep) (grinNodeFields node)
    tagError tag = case tag of
      GrinClosure _ layouts -> firstError (firstError slotRepError) layouts
      _ -> Nothing
    functionError function = varsError (grinFunctionParameters function) <|> exprError (grinFunctionBody function)
    varError = slotRepError . grinVarRuntimeRep
    varsError = firstError varError
    exprError expression =
      case expression of
        GrinBind vars value body -> varsError vars <|> exprError value <|> exprError body
        GrinStoreRec bindings body -> firstError (varError . fst) bindings <|> exprError body
        GrinStoreRecUnchecked bindings body -> firstError (varError . fst) bindings <|> exprError body
        GrinIfWhnf value ready slow -> slotRepError (grinValueRuntimeRep value) <|> exprError ready <|> exprError slow
        GrinCase value binder alternatives ->
          slotRepError (grinValueRuntimeRep value)
            <|> varError binder
            <|> firstError (\alternative -> varsError (grinAltBinders alternative) <|> exprError (grinAltRhs alternative)) alternatives
        _ -> Nothing

firstError :: (value -> Maybe LowerError) -> [value] -> Maybe LowerError
firstError check values = case values of
  [] -> Nothing
  value : rest -> check value <|> firstError check rest

-- | The info tables one node needs. An unsaturated constructor names the
-- saturated table too: its own table points at it, and the runtime reads the
-- full width and the pointer map from there.
requiredNodeConstructorInfos :: GrinNode -> [RuntimeInfoKey]
requiredNodeConstructorInfos node =
  case grinNodeTag node of
    GrinConstructor name remaining
      | constructorStage remaining == SaturatedConstructor -> [ConstructorRuntimeInfo name SaturatedConstructor]
      | otherwise ->
          [ ConstructorRuntimeInfo name PartialConstructor,
            ConstructorRuntimeInfo name SaturatedConstructor
          ]
    _ -> []

runtimeInfoKeyStages :: GrinNode -> [RuntimeInfoKey]
runtimeInfoKeyStages node =
  case grinNodeTag node of
    GrinConstructor name remaining -> [ConstructorRuntimeInfo name (constructorStage remaining)]
    GrinClosure name layouts -> stages fields layouts
      where
        -- A stage that wants one group is the last one. The application
        -- that supplies the group enters the function, so no object of the
        -- stage after it exists.
        stages current remaining =
          ClosureRuntimeInfo name current remaining : case remaining of
            layout : rest@(_ : _) -> stages (current <> layout) rest
            _ -> []
    GrinThunk name -> [ThunkRuntimeInfo name fields]
  where
    fields = map grinValueRuntimeRep (grinNodeFields node)

runtimeInfoFunctionName :: RuntimeInfoKey -> Maybe FunctionName
runtimeInfoFunctionName key =
  case key of
    ConstructorRuntimeInfo {} -> Nothing
    ClosureRuntimeInfo name _ _ -> Just name
    ThunkRuntimeInfo name _ -> Just name

runtimeInfoKeyFields :: ThunkLayout -> RuntimeInfoKey -> [GrinRep]
runtimeInfoKeyFields layout key =
  case key of
    ConstructorRuntimeInfo {} -> []
    ClosureRuntimeInfo _ fields _ -> fields
    -- An owner word is field zero of the payload.
    ThunkRuntimeInfo _ fields -> replicate (thunkOwnerWords layout (length fields)) IntRep <> fields

-- | See 'infoLayout'.
runtimeInfoKeyLayout :: ThunkLayout -> RuntimeInfoKey -> [GrinRep]
runtimeInfoKeyLayout layout key =
  case key of
    ClosureRuntimeInfo _ fields layouts -> fields <> concat layouts
    _ -> runtimeInfoKeyFields layout key

runtimeInfoKeyRemainingArity :: RuntimeInfoKey -> Int
runtimeInfoKeyRemainingArity key =
  case key of
    ConstructorRuntimeInfo {} -> 0
    ClosureRuntimeInfo _ _ layouts -> length layouts
    ThunkRuntimeInfo {} -> 0

runtimeInfoKeyObjectKind :: RuntimeInfoKey -> Int
runtimeInfoKeyObjectKind key =
  case key of
    ConstructorRuntimeInfo _ SaturatedConstructor -> runtimeObjectNode
    ConstructorRuntimeInfo _ PartialConstructor -> runtimeObjectPartialConstructor
    ClosureRuntimeInfo {} -> runtimeObjectClosure
    ThunkRuntimeInfo {} -> runtimeObjectThunk

runtimeInfoKeyNext :: RuntimeInfoKey -> Maybe RuntimeInfoKey
runtimeInfoKeyNext key =
  case key of
    ConstructorRuntimeInfo name PartialConstructor -> Just (ConstructorRuntimeInfo name SaturatedConstructor)
    ConstructorRuntimeInfo {} -> Nothing
    ClosureRuntimeInfo name fields (layout : rest@(_ : _)) -> Just (ClosureRuntimeInfo name (fields <> layout) rest)
    ClosureRuntimeInfo {} -> Nothing
    ThunkRuntimeInfo {} -> Nothing
