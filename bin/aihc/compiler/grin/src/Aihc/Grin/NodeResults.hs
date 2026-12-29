{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Return a constructor in registers, as in the original GRIN papers.
--
-- A function whose every tail gives a known constructor gets a second
-- version. This version returns the number of the constructor and its
-- fields, and it stores no object. The layout is the one of an unboxed sum:
-- the constructors share the registers of their fields. A result with only
-- one possible constructor has no number.
--
-- > lookup k t = case t of          $lookup_node k t = case t of
-- >   Tip -> constant Nothing         Tip -> constant 1 0
-- >   Bin .. v .. -> store (Just v)   Bin .. v .. -> constant 0 v
--
-- A call uses this version when its result goes to a case. The case then
-- selects its alternative with the number. An alternative that also needs
-- the object stores it, and it does this as late as possible. Each other
-- call uses the first version.
--
-- A thunk whose tail is a call does not use this version. The stored node
-- could then replace the thunk, but the entry would need one more frame.
--
-- A tail can also be an evaluation. The second version then evaluates the
-- value in a frame of its own, and it reads the fields. It does this only
-- when each possible thunk updates itself. See 'updatesEachThunk'.
--
-- The pass can leave a store whose object no code uses, because the tail
-- now returns the fields. The pass removes these stores at the end.
--
-- The pass runs after 'Aihc.Grin.Enumerate'. Thus an application is a call
-- of a function with an alternative for each closure, and it can also give
-- its result in registers.
module Aihc.Grin.NodeResults
  ( returnNodesInRegisters,
  )
where

import Aihc.Grin.Analysis (freeExprVars, freeValueVars, maximumProgramVarUnique)
import Aihc.Grin.Cps (grinExprSize)
import Aihc.Grin.Dce (dceGrinProgram)
import Aihc.Grin.PointsTo (PointsTo, PossibleTags (..), resultTags, singleEntryFunctions, valueTags)
import Aihc.Grin.Syntax
import Control.Monad.Trans.State.Strict (State, gets, modify', runState)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | What the tails of a function give.
data Result
  = -- | Only these constructors. The flag tells if a tail stores an object.
    Nodes !Bool !(Set Text)
  | Other
  deriving (Eq)

instance Semigroup Result where
  Nodes stores names <> Nodes stores' names' = Nodes (stores || stores') (names <> names')
  _ <> _ = Other

instance Monoid Result where
  mempty = Nodes False Set.empty

-- | One tail of a function.
data Tail
  = TailResult !Result
  | -- | An object that the tail reads after an evaluation.
    TailObject
  | -- | The evaluation of a value.
    TailEval !GrinValue
  | TailCall !FunctionName

-- | The registers of a result. Each constructor has a number and the
-- positions of its fields.
data Layout = Layout
  { layoutNumbered :: !Bool,
    layoutSlots :: ![GrinRep],
    layoutConstructors :: ![(Text, [Int])]
  }

-- | The constructor and the fields of each variable that is a known object.
type Known = Map GrinVar (Text, [GrinValue])

data PassState = PassState
  { passUnique :: !Int,
    passNames :: !FunctionNames,
    passVersions :: !(Map (FunctionName, Set Text) FunctionName),
    -- | The versions that have a name and no body.
    passPending :: ![(FunctionName, Set Text, FunctionName)]
  }

type PassM = State PassState

-- | The most registers of a result. The other results stay on the heap.
nodeResultLimit :: Int
nodeResultLimit = 8

-- | The largest function, in the nodes of 'grinExprSize', that the program can
-- have two times.
copyLimit :: Int
copyLimit = 30

-- | Make and use the versions that return in registers. The result has no
-- function that the program does not need.
returnNodesInRegisters :: Maybe PointsTo -> GrinProgram -> GrinProgram
returnNodesInRegisters analysis program = dceGrinProgram program {grinFunctions = [function {grinFunctionBody = removeUnusedValues (grinFunctionBody function)} | function <- functions <> versions]}
  where
    ((functions, versions), _) =
      runState
        ( do
            plain <- mapM plainFunction (grinFunctions program)
            made <- pendingVersions
            wrapped <- mapM wrapVersion plain
            pure (wrapped, made)
        )
        PassState
          { passUnique = 1 + maximumProgramVarUnique program,
            passNames = functionNamesFrom (Set.fromList (map grinFunctionName (grinFunctions program) <> map grinExternName (grinExternFunctions program))),
            passVersions = Map.empty,
            passPending = []
          }
    definitions = Map.fromList [(grinFunctionName function, function) | function <- grinFunctions program]
    constructors = Map.fromList [(grinConstructorName constructor, concat (grinConstructorLayouts constructor)) | constructor <- grinConstructors program]
    -- Only a constructor without a field has a static object. A field can
    -- have no register, thus the layout of the fields does not show it.
    static = Set.fromList [grinConstructorName constructor | constructor <- grinConstructors program, null (grinConstructorLayouts constructor)]
    globals =
      Map.fromSet (,[]) static
        <> Map.fromList [(grinGlobalName global, (name, fields)) | global <- grinGlobals program, GrinNode (GrinConstructor name 0) fields <- [grinGlobalNode global]]

    -- The least result that agrees with all tails. A function that calls
    -- only itself has no constructor. The result of a tail that is not a
    -- call does not change, so it is made one time. The analysis can have
    -- hundreds of objects for it, and a program can have a hundred
    -- thousand functions. When the result of a function changes, only the
    -- functions with a tail call of it get a new result.
    results = settle (Map.keysSet definitions) (Map.map (const mempty) definitions)
      where
        tails = Map.mapWithKey summary definitions
        summary name function = (foldMap (tailResult Map.empty name object) others, Set.toList (Set.fromList callees))
          where
            given = functionTails globals Map.empty (grinFunctionBody function)
            callees = [callee | TailCall callee <- given]
            others = [result | result <- given, not (isCall result)]
            object = possibleNodes (analysis >>= \facts -> resultTags facts name)
        isCall given =
          case given of
            TailCall _ -> True
            _ -> False
        callers = Map.fromListWith (<>) [(callee, Set.singleton name) | (name, (_, callees)) <- Map.toList tails, callee <- callees]
        settle pending known
          | Set.null pending = known
          | otherwise = settle (foldMap (\name -> Map.findWithDefault Set.empty name callers) (Map.keys changed)) (changed <> known)
          where
            changed = Map.mapMaybeWithKey newResult (Map.restrictKeys tails pending)
            newResult name (own, callees)
              | next == Map.findWithDefault Other name known = Nothing
              | otherwise = Just next
              where
                next = own <> foldMap (\callee -> Map.findWithDefault Other callee known) callees
    -- The result of a tail of a function. The third argument is the result
    -- of the tails that give an object.
    tailResult known function object given =
      case given of
        TailResult value -> value
        TailObject -> object
        TailEval value
          | updatesEachThunk function value -> object
          | otherwise -> Other
        TailCall name -> Map.findWithDefault Other name known
    -- Whether each thunk that an evaluation can enter pushes an update frame.
    -- The second version needs a frame for the evaluation. A loop through
    -- thunks without update frames uses a constant stack, and the additional
    -- frames would make it use more and more. A static thunk is shared, so
    -- it always updates itself.
    updatesEachThunk function value =
      case value of
        GrinGlobalValue _ -> True
        GrinVarValue var
          | Just (PossibleTags tags False) <- analysis >>= \facts -> valueTags facts function var ->
              and [Set.notMember name singleEntry | GrinThunk name <- Set.toList tags]
        _ -> False
    singleEntry = maybe Set.empty singleEntryFunctions analysis
    possibleNodes tags =
      case tags of
        Just (PossibleTags known False)
          | not (Set.null known),
            Just names <- mapM saturated (Set.toList known) ->
              Nodes False (Set.fromList names)
        _ -> Other
    saturated tag =
      case tag of
        GrinConstructor name 0 | Map.member name constructors -> Just name
        _ -> Nothing
    indexes = Map.fromList [(grinConstructorName constructor, grinConstructorIndex constructor) | constructor <- grinConstructors program]
    layouts = Map.fromList [(names, nodeLayout names) | names <- Set.toList (Set.fromList [names | Nodes True names <- Map.elems results])]
    layoutOf names = Map.findWithDefault (nodeLayout names) names layouts
    -- The analysis can mix the constructors of two types. Then two of them
    -- can have the same index, and a case cannot select one.
    nodeLayout names
      | Set.size (Set.map (`Map.lookup` indexes) names) == Set.size names,
        length slots + (if numbered then 1 else 0) <= nodeResultLimit = Just (Layout numbered slots positions)
      | otherwise = Nothing
      where
        numbered = Set.size names > 1
        (slots, positions) = shareSlots [(name, Map.findWithDefault [] name constructors) | name <- Set.toAscList names]
    -- The constructors and the layout of a function that can return in
    -- registers.
    nodeResult name = do
      Nodes True names <- Map.lookup name results
      layout <- layoutOf names
      Just (names, layout)

    plainFunction function = do
      body <- rewrite (grinFunctionName function) Nothing Map.empty (grinFunctionBody function)
      pure function {grinFunctionBody = body}

    -- A large function with a version calls this version, thus the program
    -- has its code one time.
    wrapVersion function = do
      known <- gets passVersions
      case nodeResult (grinFunctionName function) of
        Just (names, layout)
          | Just version <- Map.lookup (grinFunctionName function, names) known,
            -- A store cannot give an abstract result.
            grinFunctionResultRep function == liftedResultRep,
            grinExprSize (grinFunctionBody function) > copyLimit -> do
              parameters <- mapM (\var -> freshVar (grinVarName var) (grinVarRuntimeRep var)) (grinFunctionParameters function)
              body <- storeResult layout version (map GrinVarValue parameters)
              pure function {grinFunctionParameters = parameters, grinFunctionBody = body}
        _ -> pure function

    -- Call a version and store its result.
    storeResult layout version arguments = do
      (vars, tag, slots) <- resultVars layout
      binder <- freshVar "$tag" IntRep
      let store (name, positions) = storeNode static name [slots !! position | position <- positions]
      pure (GrinBind vars (GrinCall (ResultRep (layoutRep layout)) version arguments) (selectNumber tag binder (zip [0 ..] (map store (layoutConstructors layout)))))

    pendingVersions = do
      pending <- gets passPending
      modify' (\state -> state {passPending = []})
      case pending of
        [] -> pure []
        _ -> (<>) <$> mapM versionFunction pending <*> pendingVersions
    versionFunction (name, names, version) = do
      let function = definitions Map.! name
          layout = fromMaybe (error "a node result has no layout") (layoutOf names)
      body <- rewrite name (Just (names, layout)) Map.empty (grinFunctionBody function)
      pure function {grinFunctionName = version, grinFunctionResultRep = ResultRep (layoutRep layout), grinFunctionBody = body}

    -- Rewrite the calls of an expression. With a layout, the tails return
    -- in registers.
    rewrite :: FunctionName -> Maybe (Set Text, Layout) -> Known -> GrinExpr -> PassM GrinExpr
    rewrite function target known expression =
      case expression of
        GrinBind [var] (GrinCall _ callee arguments) body
          | Just (names, layout) <- nodeResult callee,
            consumes var body -> do
              version <- versionOf callee names
              (vars, tag, slots) <- resultVars layout
              consumed <- consume static var layout tag slots body
              GrinBind vars (GrinCall (ResultRep (layoutRep layout)) version arguments) <$> rewrite function target known consumed
        GrinBind [var] value@(GrinCase _ _ (_ : _)) body
          | consumes var body,
            Nodes True names <- foldMap (tailResult results function (possibleNodes (analysis >>= \facts -> valueTags facts function var))) (functionTails globals known value),
            Just layout <- layoutOf names -> do
              (vars, tag, slots) <- resultVars layout
              consumed <- consume static var layout tag slots body
              GrinBind vars <$> rewrite function (Just (names, layout)) known value <*> rewrite function target known consumed
        GrinBind vars value body ->
          GrinBind vars <$> rewrite function Nothing known value <*> rewrite function target (bindKnown globals vars value known) body
        GrinStoreRec bindings body ->
          GrinStoreRec bindings <$> rewrite function target (groupKnown bindings known) body
        GrinCase _ _ [] -> pure expression
        GrinCase scrutinee binder alternatives ->
          GrinCase scrutinee binder
            <$> mapM
              (\alternative -> (\rhs -> alternative {grinAltRhs = rhs}) <$> rewrite function target (alternativeKnown scrutinee binder alternative known) (grinAltRhs alternative))
              alternatives
        _ -> case target of
          Just (names, layout) -> returnTail names layout known expression
          Nothing -> pure expression

    returnTail names layout known expression =
      case expression of
        GrinStore (GrinNode (GrinConstructor name 0) fields) -> pure (GrinConstant (nodeValues layout name fields))
        GrinConstant [value]
          | Just (name, fields) <- knownNode globals known value ->
              if Set.member name names
                then pure (GrinConstant (nodeValues layout name fields))
                else unreachable value
        GrinConstant [value] -> takeApart names layout value
        GrinEval {} -> do
          value <- freshVar "$evaluated" liftedGrinRep
          GrinBind [value] expression <$> takeApart names layout (GrinVarValue value)
        GrinCall _ callee arguments -> do
          version <- versionOf callee names
          pure (GrinCall (ResultRep (layoutRep layout)) version arguments)
        GrinPrimitiveCall _ name arguments -> pure (GrinPrimitiveCall (layoutRep layout) name arguments)
        _ -> pure expression

    -- Return the fields of an object that is evaluated.
    takeApart names layout object = do
      alternatives <- mapM alternative (Set.toAscList names)
      case alternatives of
        [(name, fields, rhs)] -> pure (if null fields then rhs else GrinBind fields (GrinFetch (GrinConstructor name 0) object) rhs)
        _ -> do
          binder <- freshVar "$object" liftedGrinRep
          pure (GrinCase object binder [GrinAlt (GrinDataAlt name (Map.findWithDefault 0 name indexes)) fields rhs | (name, fields, rhs) <- List.sortOn (\(name, _, _) -> Map.lookup name indexes) alternatives])
      where
        alternative name = do
          fields <- mapM (freshVar "$field") (Map.findWithDefault [] name constructors)
          pure (name, fields, GrinConstant (nodeValues layout name (map GrinVarValue fields)))

    versionOf name names = do
      existing <- gets (Map.lookup (name, names) . passVersions)
      case existing of
        Just version -> pure version
        Nothing -> do
          (version, claimed) <- gets (claimFunctionName (unFunctionName name <> "_node") . passNames)
          modify' (\state -> state {passNames = claimed, passVersions = Map.insert (name, names) version (passVersions state), passPending = (name, names, version) : passPending state})
          pure version

-- | The variables of a result, its number, and its fields.
resultVars :: Layout -> PassM ([GrinVar], Maybe GrinVar, [GrinValue])
resultVars layout = do
  slots <- mapM (freshVar "$node_field") (layoutSlots layout)
  if layoutNumbered layout
    then do
      tag <- freshVar "$node_tag" IntRep
      pure (tag : slots, Just tag, map GrinVarValue slots)
    else pure (slots, Nothing, map GrinVarValue slots)

layoutRep :: Layout -> GrinRep
layoutRep layout = TupleRep ([IntRep | layoutNumbered layout] <> layoutSlots layout)

-- | The registers of a node. No code reads a filler. The collector accepts
-- a null pointer.
nodeValues :: Layout -> Text -> [GrinValue] -> [GrinValue]
nodeValues layout name fields =
  [GrinLitValue (GrinLitInt IntRep number) | layoutNumbered layout]
    <> [Map.findWithDefault (GrinLitValue (GrinLitInt slotRep 0)) index given | (index, slotRep) <- zip [0 ..] (layoutSlots layout)]
  where
    (number, positions) = case [(index, places) | (index, (candidate, places)) <- zip [0 ..] (layoutConstructors layout), candidate == name] of
      found : _ -> found
      [] -> error "a node result has no such constructor"
    given = Map.fromList (zip positions fields)

-- | Give the constructors common registers. Two fields share a register only
-- when they have the same representation.
shareSlots :: [(Text, [GrinRep])] -> ([GrinRep], [(Text, [Int])])
shareSlots = List.foldl' add ([], [])
  where
    add (slots, placed) (name, reps) =
      let (slots', positions) = place slots reps in (slots', placed <> [(name, positions)])
    place slots = List.foldl' next (slots, [])
    next (slots, positions) fieldRep =
      case [index | (index, slotRep) <- zip [0 ..] slots, slotRep == fieldRep, index `notElem` positions] of
        index : _ -> (slots, positions <> [index])
        [] -> (slots <> [fieldRep], positions <> [length slots])

functionTails :: Map Text (Text, [GrinValue]) -> Known -> GrinExpr -> [Tail]
functionTails globals = go
  where
    go known expression =
      case expression of
        GrinBind vars value body -> go (bindKnown globals vars value known) body
        GrinStoreRec bindings body -> go (groupKnown bindings known) body
        GrinCase scrutinee binder alternatives -> concat [go (alternativeKnown scrutinee binder alternative known) (grinAltRhs alternative) | alternative <- alternatives]
        GrinStore (GrinNode (GrinConstructor name 0) fields) -> [TailResult (Nodes (not (null fields)) (Set.singleton name))]
        GrinConstant [value] | Just (name, _) <- knownNode globals known value -> [TailResult (Nodes False (Set.singleton name))]
        GrinConstant [value] | isLiftedRuntimeRep (grinValueRuntimeRep value) -> [TailObject]
        GrinEval _ runtimeRep value | isLiftedRuntimeRep runtimeRep -> [TailEval value]
        GrinCall _ name _ -> [TailCall name]
        GrinThrow _ -> []
        GrinPrimitiveCall _ name _ | name == "raise#" || name == "raiseIO#" -> []
        _ -> [TailResult Other]

knownNode :: Map Text (Text, [GrinValue]) -> Known -> GrinValue -> Maybe (Text, [GrinValue])
knownNode globals known value =
  case value of
    GrinVarValue var -> Map.lookup var known
    GrinGlobalValue name -> Map.lookup name globals
    GrinLitValue _ -> Nothing

bindKnown :: Map Text (Text, [GrinValue]) -> [GrinVar] -> GrinExpr -> Known -> Known
bindKnown globals vars value known =
  case (vars, value) of
    ([var], GrinStore (GrinNode (GrinConstructor name 0) fields)) -> Map.insert var (name, fields) known
    (_, GrinFetch (GrinConstructor name 0) (GrinVarValue pointer)) -> Map.insert pointer (name, map GrinVarValue vars) known
    ([var], GrinConstant [given]) | Just node <- knownNode globals known given -> Map.insert var node known
    _ -> known

groupKnown :: [(GrinVar, GrinNode)] -> Known -> Known
groupKnown bindings known = Map.fromList [(var, (name, fields)) | (var, GrinNode (GrinConstructor name 0) fields) <- bindings] <> known

alternativeKnown :: GrinValue -> GrinVar -> GrinAlt -> Known -> Known
alternativeKnown scrutinee binder alternative known =
  case grinAltCon alternative of
    GrinDataAlt name _ -> List.foldl' (\current var -> Map.insert var (name, map GrinVarValue (grinAltBinders alternative)) current) known (binder : [var | GrinVarValue var <- [scrutinee]])
    _ -> known

-- | Whether an expression takes a variable apart before each other use of
-- the variable.
consumes :: GrinVar -> GrinExpr -> Bool
consumes var expression =
  case expression of
    GrinBind _ (GrinFetch (GrinConstructor _ 0) (GrinVarValue pointer)) _ | pointer == var -> True
    GrinBind _ value body -> Set.notMember var (freeExprVars value) && consumes var body
    GrinCase (GrinVarValue scrutinee) _ alternatives -> scrutinee == var && not (null alternatives)
    _ -> False

-- | Replace the case that takes a result apart. See 'consumes'.
consume :: Set Text -> GrinVar -> Layout -> Maybe GrinVar -> [GrinValue] -> GrinExpr -> PassM GrinExpr
consume static var layout tag slots expression =
  case expression of
    GrinBind vars (GrinFetch (GrinConstructor name 0) (GrinVarValue pointer)) body
      | pointer == var -> case List.lookup name (layoutConstructors layout) of
          Just positions -> do
            let fields = [slots !! position | position <- positions]
            pure (GrinBind vars (GrinConstant fields) (sinkObject var Nothing (storeNode static name fields) (replaceFetches var name fields body)))
          Nothing -> unreachable (GrinLitValue (GrinLitInt IntRep 0))
    GrinBind vars value body -> GrinBind vars value <$> consume static var layout tag slots body
    GrinCase _ binder alternatives -> do
      number <- freshVar "$tag" IntRep
      let numbered = zip [0 ..] (layoutConstructors layout)
          fieldsOf positions = [slots !! position | position <- positions]
          explicit = Map.fromList [(name, alternative) | alternative <- alternatives, GrinDataAlt name _ <- [grinAltCon alternative]]
          others = List.find ((== GrinDefaultAlt) . grinAltCon) alternatives
          implicit = [entry | entry@(_, (name, _)) <- numbered, Map.notMember name explicit]
          shared rhs = any (`Set.member` freeExprVars rhs) [var, binder]
          withObject (name, positions) rhs =
            let fields = fieldsOf positions
             in sinkObject var (Just binder) (storeNode static name fields) (replaceFetches binder name fields (replaceFetches var name fields rhs))
          alternativeRhs entry@(name, positions) = case Map.lookup name explicit of
            Just alternative -> Just (withObject entry (GrinBind (grinAltBinders alternative) (GrinConstant (fieldsOf positions)) (grinAltRhs alternative)))
            Nothing | [_] <- implicit -> withObject entry . grinAltRhs <$> others
            Nothing -> Nothing
          chosen = [(index, rhs) | (index, entry) <- numbered, Just rhs <- [alternativeRhs entry]]
      rest <- case (others, implicit) of
        (Just alternative, _ : _ : _)
          | shared (grinAltRhs alternative) -> do
              inner <- freshVar "$tag" IntRep
              let object = selectNumber tag inner [(index, storeNode static name (fieldsOf positions)) | (index, (name, positions)) <- implicit]
              pure (Just (GrinBind [var] object (GrinBind [binder] (GrinConstant [GrinVarValue var]) (grinAltRhs alternative))))
          | otherwise -> pure (Just (grinAltRhs alternative))
        _ -> pure Nothing
      pure (selectNumberOr tag number chosen rest)
    _ -> error "a node result goes to no case"

selectNumber :: Maybe GrinVar -> GrinVar -> [(Integer, GrinExpr)] -> GrinExpr
selectNumber tag binder choices = selectNumberOr tag binder choices Nothing

-- | Select an expression with the number of the constructor.
selectNumberOr :: Maybe GrinVar -> GrinVar -> [(Integer, GrinExpr)] -> Maybe GrinExpr -> GrinExpr
selectNumberOr tag binder choices rest =
  case (tag, choices, rest) of
    (_, [], Just rhs) -> rhs
    (_, [(_, rhs)], Nothing) -> rhs
    (Just var, _, _) ->
      GrinCase
        (GrinVarValue var)
        binder
        ([GrinAlt (GrinLitAlt (GrinLitInt IntRep index)) [] rhs | (index, rhs) <- choices] <> [GrinAlt GrinDefaultAlt [] rhs | Just rhs <- [rest]])
    -- No alternative is for the one constructor, thus the path is dead.
    _ -> GrinCase (GrinLitValue (GrinLitInt IntRep 0)) binder []

-- | An expression on a path that the points-to analysis knows to be dead.
unreachable :: GrinValue -> PassM GrinExpr
unreachable value = do
  binder <- freshVar "$unreachable" (grinValueRuntimeRep value)
  pure (GrinCase value binder [])

-- | Store an object. The set has the constructors with a static object.
storeNode :: Set Text -> Text -> [GrinValue] -> GrinExpr
storeNode static name fields
  | Set.member name static = GrinConstant [GrinGlobalValue name]
  | otherwise = GrinStore (GrinNode (GrinConstructor name 0) fields)

-- | Use the fields that are in variables in place of each fetch from an
-- object.
replaceFetches :: GrinVar -> Text -> [GrinValue] -> GrinExpr -> GrinExpr
replaceFetches var name fields = go
  where
    go expression =
      case expression of
        GrinFetch (GrinConstructor constructor 0) (GrinVarValue pointer) | pointer == var, constructor == name -> GrinConstant fields
        GrinBind vars value body -> GrinBind vars (go value) (go body)
        GrinStoreRec bindings body -> GrinStoreRec bindings (go body)
        GrinCase scrutinee binder alternatives -> GrinCase scrutinee binder [alternative {grinAltRhs = go (grinAltRhs alternative)} | alternative <- alternatives]
        _ -> expression

-- | Bind the object where the expression needs it. A path that does not need
-- the object does not store it. The second variable is a different name of
-- the object.
sinkObject :: GrinVar -> Maybe GrinVar -> GrinExpr -> GrinExpr -> GrinExpr
sinkObject var alias object = go
  where
    names = var : maybeToList alias
    uses expression = any (`Set.member` freeExprVars expression) names
    go expression
      | not (uses expression) = expression
      | otherwise =
          case expression of
            GrinBind vars value body
              | direct value, not (uses value) -> GrinBind vars value (go body)
            GrinCase scrutinee binder alternatives
              | not (any (`Set.member` freeValueVars scrutinee) names) ->
                  GrinCase scrutinee binder [alternative {grinAltRhs = go (grinAltRhs alternative)} | alternative <- alternatives]
            _ -> GrinBind [var] object (foldr named expression alias)
    named other expression
      | Set.member other (freeExprVars expression) = GrinBind [other] (GrinConstant [GrinVarValue var]) expression
      | otherwise = expression
    direct value =
      case value of
        GrinConstant _ -> True
        GrinFetch _ _ -> True
        GrinStore _ -> True
        _ -> False

-- | Remove each store, each constant, and each fetch whose results no code
-- uses.
removeUnusedValues :: GrinExpr -> GrinExpr
removeUnusedValues = fst . go
  where
    -- The second result is the set of the free variables.
    go expression =
      case expression of
        GrinBind vars value body
          | pureValue value, all (`Set.notMember` free) vars -> (body', free)
          | otherwise ->
              let (value', used) = go value
               in (GrinBind vars value' body', used <> (free `Set.difference` Set.fromList vars))
          where
            (body', free) = go body
        GrinCase scrutinee binder alternatives ->
          let results = map alternativeResult alternatives
           in (GrinCase scrutinee binder (map fst results), freeValueVars scrutinee <> foldMap (\(_, free) -> Set.delete binder free) results)
        GrinStoreRec bindings body ->
          let group = GrinStoreRec bindings (fst (go body))
           in (group, freeExprVars group)
        _ -> (expression, freeExprVars expression)
    alternativeResult alternative =
      let (rhs, free) = go (grinAltRhs alternative)
       in (alternative {grinAltRhs = rhs}, free `Set.difference` Set.fromList (grinAltBinders alternative))
    pureValue value =
      case value of
        GrinStore _ -> True
        GrinConstant _ -> True
        GrinFetch _ _ -> True
        _ -> False

freshVar :: Text -> GrinRep -> PassM GrinVar
freshVar name runtimeRep = do
  unique <- gets passUnique
  modify' (\state -> state {passUnique = unique + 1})
  pure (GrinVar name unique runtimeRep)
