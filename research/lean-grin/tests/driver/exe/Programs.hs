-- | Closed programs for the comparison of the Haskell interpreter with the
-- Lean machine. Each program has the global @$result@. The comparison
-- evaluates it.
--
-- The programs use only the constructs that the machine has. They have no
-- recursion, so each evaluation ends.
module Programs
  ( explicitRuns,
    fixtureRuns,
    randomRuns,
  )
where

import Aihc.Grin.Syntax
import Control.Monad (replicateM)
import Control.Monad.Trans.State.Strict (evalState)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Random (Gen, below, choose, pick, upTo)

lifted :: GrinResultRep
lifted = ResultRep liftedGrinRep

pointer :: Text -> GrinVar
pointer name = GrinVar name 0 liftedGrinRep

-- | A program that evaluates an expression. The expression has a pointer as
-- its result.
withResult :: GrinProgram -> [GrinFunction] -> GrinExpr -> GrinProgram
withResult program functions expression =
  program
    { grinFunctions = grinFunctions program <> functions <> [GrinFunction (FunctionName "$test") [] lifted expression],
      grinGlobals = grinGlobals program <> [pubGlobal "$result" (GrinNode (GrinThunk (FunctionName "$test")) [])]
    }

emptyProgram :: GrinProgram
emptyProgram =
  GrinProgram
    { grinConstructors = [],
      grinImportedConstructors = Map.empty,
      grinPrimitives = [],
      grinForeignCalls = [],
      grinGlobals = [],
      grinFunctions = [],
      grinExternFunctions = [],
      grinExportedFunctions = [],
      grinSourceLocations = Map.empty
    }

-- * Explicit programs

-- | Cases that the random programs do not have, or have only rarely.
explicitRuns :: [(String, GrinProgram)]
explicitRuns =
  [ ( "the second evaluation of a single-entry thunk",
      withResult unit [] $
        GrinBind [thunk] (GrinStore (GrinNode (GrinThunk (FunctionName "$unit'")) [])) $
          GrinBind [first] (GrinEval EvalSingleEntry liftedGrinRep (GrinVarValue thunk)) $
            GrinEval EvalSingleEntry liftedGrinRep (GrinVarValue thunk)
    ),
    ( "a single-entry evaluation after an update",
      withResult unit [] $
        GrinBind [thunk] (GrinStore (GrinNode (GrinThunk (FunctionName "$unit'")) [])) $
          GrinBind [first] (GrinEval EvalUpdate liftedGrinRep (GrinVarValue thunk)) $
            GrinEval EvalSingleEntry liftedGrinRep (GrinVarValue thunk)
    ),
    ( "a thunk that evaluates itself",
      withResult
        unit {grinGlobals = pubGlobal "loop" (GrinNode (GrinThunk (FunctionName "$loop")) []) : grinGlobals unit}
        [GrinFunction (FunctionName "$loop") [] lifted (GrinEval EvalUpdate liftedGrinRep (GrinGlobalValue "loop"))]
        (GrinConstant [GrinGlobalValue "loop"])
    ),
    ( "a default alternative before a data alternative",
      withResult unit [] $
        GrinCase
          (GrinGlobalValue "$unit")
          first
          [ GrinAlt GrinDefaultAlt [] (GrinStore (GrinNode (GrinConstructor "First" 0) [])),
            GrinAlt (GrinDataAlt "$unit" 0) [] (GrinStore (GrinNode (GrinConstructor "Second" 0) []))
          ]
    )
  ]
  where
    thunk = pointer "thunk"
    first = pointer "first"
    unit =
      emptyProgram
        { grinGlobals = [pubGlobal "$unit" (GrinNode (GrinConstructor "$unit" 0) [])],
          grinFunctions = [GrinFunction (FunctionName "$unit'") [] lifted (GrinConstant [GrinGlobalValue "$unit"])]
        }

-- * The functions of the fixtures

-- | Calls of the functions of a program, with three choices for the
-- arguments: constructors, constructors with fields, and thunks.
fixtureRuns :: GrinProgram -> [GrinProgram]
fixtureRuns program =
  [ withResult program {grinGlobals = grinGlobals program <> [pubGlobal "$unit" (GrinNode (GrinConstructor "$unit" 0) [])]} [identity] (arguments choice (grinFunctionParameters function) [] (call function components))
  | function <- grinFunctions program,
    inMachine program function,
    Just components <- [resultComponents (grinFunctionResultRep function)],
    all (simpleRep . grinVarRuntimeRep) (grinFunctionParameters function),
    choice <- [0 .. if null (grinFunctionParameters function) then 0 else 2]
  ]
  where
    identity = GrinFunction (FunctionName "$identity") [pointer "x"] lifted (GrinConstant [GrinVarValue (pointer "x")])
    resultComponents result =
      case result of
        ResultRep rep -> Just (runtimeRepComponents rep)
        ResultForwarded -> Nothing
    simpleRep rep =
      case rep of
        BoxedRep _ -> True
        IntRep -> True
        _ -> False
    call function components values =
      let results = [GrinVar "result" index rep | (index, rep) <- zip [0 ..] components]
       in GrinBind results (GrinCall (grinFunctionResultRep function) (grinFunctionName function) values) $
            GrinStore (GrinNode (GrinConstructor "Result" 0) (map GrinVarValue results))
    arguments :: Int -> [GrinVar] -> [GrinValue] -> ([GrinValue] -> GrinExpr) -> GrinExpr
    arguments choice parameters done continue =
      case parameters of
        [] -> continue (reverse done)
        parameter : rest ->
          argument choice (length done) (grinVarRuntimeRep parameter) $ \value ->
            arguments choice rest (value : done) continue
    argument choice index rep continue =
      case rep of
        BoxedRep _ ->
          let name = pointer ("argument" <> T.pack (show index))
              constructors = grinConstructors program <> [pubConstructor "Unit'" 0 []]
              constructor = constructors !! ((choice + index) `mod` length constructors)
              fields = map field (concat (grinConstructorLayouts constructor))
              store = GrinBind [name] (GrinStore (GrinNode (GrinConstructor (grinConstructorName constructor) 0) fields))
              suspended = name {grinVarUnique = 1}
           in store $
                if choice == 2
                  then GrinBind [suspended] (GrinStore (GrinNode (GrinThunk (FunctionName "$identity")) [GrinVarValue name])) (continue (GrinVarValue suspended))
                  else continue (GrinVarValue name)
        _ -> continue (GrinLitValue (GrinLitInt rep (toInteger choice)))
      where
        field fieldRep =
          case fieldRep of
            BoxedRep _ -> GrinGlobalValue "$unit"
            _ -> GrinLitValue (GrinLitInt fieldRep (toInteger (choice + 5)))

-- | The machine has all constructs that the function can reach, and the
-- function cannot reach itself.
inMachine :: GrinProgram -> GrinFunction -> Bool
inMachine program = go Set.empty . grinFunctionName
  where
    functions = Map.fromList [(grinFunctionName function, function) | function <- grinFunctions program]
    globals = Map.fromList [(grinGlobalName global, grinGlobalNode global) | global <- grinGlobals program]
    go above name =
      Set.notMember name above
        && maybe False (expression (Set.insert name above) . grinFunctionBody) (Map.lookup name functions)
    expression above body =
      case body of
        GrinConstant values -> all (value above) values
        GrinBind vars inner rest -> not (null vars) && expression above inner && expression above rest
        GrinStore stored -> node above stored
        GrinEval _ _ operand -> value above operand
        GrinFetch _ operand -> value above operand
        GrinCall _ name values -> go above name && all (value above) values
        GrinPrimitiveCall _ name values -> name `elem` primitives && all (value above) values
        GrinCase scrutinee _ alternatives -> value above scrutinee && all (expression above . grinAltRhs) alternatives
        _ -> False
    node above (GrinNode tag fields) = tagged above tag && all (value above) fields
    tagged above tag =
      case tag of
        GrinConstructor _ _ -> True
        GrinClosure name _ -> go above name
        -- The interpreter rejects a thunk with an unlifted result, and the
        -- machine does not look at the result.
        GrinThunk name -> fmap grinFunctionResultRep (Map.lookup name functions) == Just lifted && go above name
    value above operand =
      case operand of
        GrinGlobalValue name -> maybe True (\(GrinNode tag _) -> tagged above tag) (Map.lookup name globals)
        _ -> True

primitives :: [Text]
primitives = ["+#", "-#", "*#", "<#", "==#"]

-- * Random programs

-- | What the generator knows about a value.
data Kind
  = -- | An integer.
    Number
  | -- | A pointer. The cell can be a thunk.
    Pointer
  | -- | A pointer at a node of an unknown constructor.
    Evaluated
  | -- | A pointer at a node of this constructor.
    Known Text
  deriving (Eq)

type Scope = [(GrinVar, Kind)]

constructorFields :: [(Text, [Kind])]
constructorFields = [("$unit", []), ("Box", [Pointer]), ("Pair", [Pointer, Pointer]), ("Int", [Number])]

data Signature = Signature FunctionName [Kind] Kind

-- | Random programs. Most of them have a result, and some have a runtime
-- error. The generator covers all constructs of the machine, shared thunks,
-- chains of indirections, and wrong operands.
randomRuns :: Int -> [GrinProgram]
randomRuns count = evalState (replicateM count randomProgram) 20261223

randomProgram :: Gen GrinProgram
randomProgram = do
  functions <- grow 4 []
  let signatures = map fst functions
      globals =
        [ pubGlobal "box" (GrinNode (GrinConstructor "Box" 0) [GrinGlobalValue "$unit"]),
          pubGlobal "outer" (GrinNode (GrinConstructor "Pair" 0) [GrinGlobalValue "box", GrinGlobalValue "$unit"])
        ]
      program =
        emptyProgram
          { grinConstructors = [pubConstructor name index (map ((: []) . kindRep) fields) | (index, (name, fields)) <- zip [0 ..] constructorFields],
            grinGlobals = globals,
            grinFunctions = map snd functions
          }
  withResult program [] <$> randomBody signatures [] Pointer 5
  where
    grow :: Int -> [(Signature, GrinFunction)] -> Gen [(Signature, GrinFunction)]
    grow count functions
      | count == 0 = pure (reverse functions)
      | otherwise = do
          kinds <- upTo 2 (pick [Pointer, Pointer, Number])
          result <- pick [Pointer, Pointer, Number]
          parameters <- mapM binder kinds
          body <- randomBody (map fst functions) (zip parameters kinds) result 4
          let name = FunctionName ("$f" <> T.pack (show count))
          grow (count - 1) ((Signature name kinds result, GrinFunction name parameters (ResultRep (kindRep result)) body) : functions)

kindRep :: Kind -> GrinRep
kindRep kind = if kind == Number then IntRep else liftedGrinRep

binder :: Kind -> Gen GrinVar
binder kind = GrinVar <$> pick ["a", "b", "c"] <*> below 100000 <*> pure (kindRep kind)

randomBody :: [Signature] -> Scope -> Kind -> Int -> Gen GrinExpr
randomBody signatures = body
  where
    body :: Scope -> Kind -> Int -> Gen GrinExpr
    body scope want depth
      | depth <= 0 = fst <$> simple scope want
      | otherwise =
          choose
            [ fst <$> simple scope want,
              bound scope want depth,
              bound scope want depth,
              bound scope want depth,
              nested scope want depth,
              cases scope want depth,
              cases scope want depth,
              fetched scope want depth
            ]
    -- A bind of a simple expression. Sometimes the binder has the name of
    -- another variable.
    bound scope want depth = do
      kind <- pick [Pointer, Pointer, Pointer, Number]
      (first, known) <- simple scope kind
      fresh <- binder kind
      other <- below 12
      let name = case scope of
            (old, _) : _ | other == 0 -> old {grinVarRuntimeRep = kindRep kind}
            _ -> fresh
      GrinBind [name] first <$> body ((name, known) : filter ((/= name) . fst) scope) want (depth - 1)
    nested scope want depth = do
      kind <- pick [Pointer, Number]
      first <- body scope kind (depth - 2)
      name <- binder kind
      GrinBind [name] first <$> body ((name, kind) : scope) want (depth - 1)
    fetched scope want depth =
      case [(var, name) | (var, Known name) <- scope] of
        [] -> bound scope want depth
        known -> do
          (var, name) <- pick known
          fields <- mapM (\kind -> (,) <$> binder kind <*> pure kind) (fieldsOf name)
          if null fields
            then bound scope want depth
            else GrinBind (map fst fields) (GrinFetch (GrinConstructor name 0) (GrinVarValue var)) <$> body (fields <> scope) want (depth - 1)
    cases scope want depth = do
      number <- below 3
      if number == 0
        then do
          scrutinee <- operand scope Number
          name <- binder Number
          alternatives <- upTo 2 $ do
            literal <- GrinLitInt IntRep . toInteger <$> below 3
            GrinAlt (GrinLitAlt literal) [] <$> body scope want (depth - 2)
          other <- body ((name, Number) : scope) want (depth - 1)
          pure (GrinCase scrutinee name (alternatives <> [GrinAlt GrinDefaultAlt [] other]))
        else do
          scrutinee <- operand scope Evaluated
          name <- binder Pointer
          alternatives <- upTo 3 $ do
            (constructor, kinds) <- pick constructorFields
            fields <- mapM (\kind -> (,) <$> binder kind <*> pure kind) kinds
            GrinAlt (GrinDataAlt constructor 0) (map fst fields) <$> body (fields <> ((name, Known constructor) : scope)) want (depth - 2)
          missing <- below 10
          other <- body ((name, Evaluated) : scope) want (depth - 2)
          pure (GrinCase scrutinee name (alternatives <> [GrinAlt GrinDefaultAlt [] other | missing /= 0]))
    simple :: Scope -> Kind -> Gen (GrinExpr, Kind)
    simple scope want
      | want == Number =
          choose
            [ (,Number) . GrinConstant . (: []) <$> operand scope Number,
              (,Number) <$> (GrinPrimitiveCall IntRep <$> pick primitives <*> replicateM 2 (operand scope Number)),
              calls [signature | signature@(Signature _ _ Number) <- signatures]
            ]
      | otherwise =
          choose
            [ (,Pointer) . GrinConstant . (: []) <$> operand scope Pointer,
              constructed,
              constructed,
              suspended,
              suspended,
              (,Evaluated) <$> (GrinEval <$> pick [EvalUpdate, EvalSingleEntry, EvalSingleEntry] <*> pure liftedGrinRep <*> operand scope Pointer),
              (,Evaluated) <$> (GrinEval EvalUpdate liftedGrinRep <$> operand scope Pointer),
              calls pointers
            ]
      where
        pointers = [signature | signature@(Signature _ _ Pointer) <- signatures]
        constructed = do
          (name, kinds) <- pick constructorFields
          fields <- mapM (operand scope) kinds
          pure (GrinStore (GrinNode (GrinConstructor name 0) fields), Known name)
        suspended =
          case pointers of
            [] -> constructed
            _ -> do
              Signature name kinds _ <- pick pointers
              values <- mapM (operand scope) kinds
              pure (GrinStore (GrinNode (GrinThunk name) values), Pointer)
        calls candidates =
          case candidates of
            [] -> (,want) . GrinConstant . (: []) <$> operand scope want
            _ -> do
              Signature name kinds result <- pick candidates
              values <- mapM (operand scope) kinds
              pure (GrinCall (ResultRep (kindRep result)) name values, result)
    -- One operand in 60 is wrong: its variable has no value.
    operand :: Scope -> Kind -> Gen GrinValue
    operand scope want = do
      wrong <- below 60
      if wrong == 0
        then pure (GrinVarValue (GrinVar "unbound" 0 (kindRep want)))
        else choose (constant : [GrinVarValue <$> pick matching | not (null matching), _ <- [1 :: Int .. 3]])
      where
        matching = [var | (var, kind) <- scope, fits kind]
        fits kind =
          case want of
            Number -> kind == Number
            Pointer -> kind /= Number
            _ -> kind `notElem` [Number, Pointer]
        constant
          | want == Number = GrinLitValue . GrinLitInt IntRep . toInteger <$> below 3
          | otherwise = GrinGlobalValue <$> pick ["$unit", "box", "outer"]
    fieldsOf name = concat [fields | (constructor, fields) <- constructorFields, constructor == name]
