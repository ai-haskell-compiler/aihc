-- | GRIN from run-time code.
--
-- The program is lazy, as the evaluator of "Cubical.Code" is. Each argument
-- that needs work becomes a thunk. Each function, each thunk, and each
-- elimination that repeats becomes a GRIN function, and its free variables
-- become parameters.
--
-- An erased argument has an empty argument group, and an erased argument of a
-- constructor has no field. Thus erased code has no value at run time.
module Cubical.Grin
  ( grinProgram,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Syntax
import Control.Monad.Trans.State.Strict (State, execState, get, gets, modify')
import Cubical.Code
import Cubical.Core (Mode (..), Name)
import Data.ByteString qualified as B
import Data.List (nub, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T

-- | The state while the functions of the program are made.
data Made = Made
  { -- | Each function, and the definition that it comes from.
    madeFunctions :: [(Text, GrinFunction)],
    madeNames :: FunctionNames,
    -- | The next number for each variable name of the present function.
    madeVariables :: Map Text Int,
    -- | The definition that the present function comes from.
    madeOwner :: Text
  }

type Make = State Made

-- | The value of each variable. The first one is the nearest.
type Env = [GrinValue]

-- | The facts of the program that the functions below use.
data Known = Known
  { -- | The number of arguments of each definition that is a function.
    knownArities :: Map Name Int,
    -- | The number and the argument modes of each constructor. The numbers are
    -- different for all constructors, because the program has no types. Thus
    -- all constructors are in one data declaration.
    knownConstructors :: Map Name (Int, [Mode]),
    -- | The definitions of univalent code.
    knownUnivalent :: Set Name
  }

-- | A program that prints the value of each code, one on each line. The name
-- of its global is @$main@. A name with @$@ cannot come from the source.
grinProgram :: Program -> [Code] -> GrinProgram
grinProgram program commands =
  GrinProgram
    { grinConstructors =
        [ GrinConstructorDecl name (replicate fields [liftedGrinRep]) index GrinPrivate
        | (name, index, fields) <- (token, 0, 0) : (couple, 1, 2) : [(T.pack name, index, length (filter (== Run) modes)) | (name, (index, modes)) <- Map.toList constructors]
        ],
      grinPrimitives = [],
      grinForeignCalls = [writeCall],
      grinGlobals = GrinGlobal "$main" (GrinNode (GrinClosure mainName [[]]) []) GrinPub : globals,
      grinFunctions = mainFunction : functions <> [showFunction shown (closureTags (filter (usual . grinGlobalName) globals) [function | (owner, function) <- owned, usual owner]), parenthesisFunction],
      grinExternFunctions = [],
      grinExportedFunctions = [],
      grinSourceLocations = Map.empty,
      grinImportedConstructors = Map.empty
    }
  where
    definitions = reachable (Map.fromList (programDefinitions program <> programUnivalent program)) commands
    -- The program prints only usual values. Thus it never prints a function or
    -- a library node of univalent code.
    usual name = Set.notMember name univalent
    univalent = Set.fromList (map (T.pack . fst) (programUnivalent program))
    shown = Map.filterWithKey (\name _ -> take 1 name /= "$") constructors
    modesOf = Map.fromList (programConstructors program)
    constructors =
      Map.fromList
        [ (name, (index, Map.findWithDefault [] name modesOf))
        | (index, name) <- zip [2 ..] (nub (filter (/= pairNode) (concatMap constructorNames (commands <> map snd definitions))))
        ]
    known =
      Known
        { knownArities = Map.fromList [(name, length arguments) | (name, code) <- definitions, let (arguments, _) = functionParts code, not (null arguments)],
          knownConstructors = Map.insert pairNode (1, [Run, Run]) constructors,
          knownUnivalent = Set.map T.unpack univalent
        }
    commandNames = [FunctionName ("$run" <> T.pack (show index)) | index <- [1 .. length commands]]
    -- The backend refuses a private global that no code uses.
    globals = [global | global <- map (uncurry definitionGlobal) definitions, Set.member (grinGlobalName global) used]
    used = Set.fromList (concatMap (grinExprGlobalReferences . grinFunctionBody) functions)
    functions = map snd owned
    owned = reverse (madeFunctions (execState make (Made [] (functionNamesFrom Set.empty) Map.empty "")))
    make = do
      mapM_ (\(name, code) -> topLevel (FunctionName (T.pack name)) code) definitions
      mapM_ (uncurry topLevel) (zip commandNames commands)
    topLevel name code = do
      modify' (\made -> made {madeOwner = unFunctionName name})
      makeFunction known name [] [] code

    mainName = FunctionName "$main"
    mainFunction =
      GrinFunction mainName [] liftedResultRep $
        foldr
          (\(index, name) rest -> GrinBind [variable "value" index] (GrinCall liftedResultRep name []) (sequenceOutput index [Show (variable "value" index) 0, Write "\n"] rest))
          (GrinConstant [GrinGlobalValue token])
          (zip [0 ..] commandNames)

-- | The definitions that the commands need.
reachable :: Map Name Code -> [Code] -> [(Name, Code)]
reachable definitions = Map.toList . foldl visit Map.empty . concatMap calls
  where
    visit found name
      | Map.member name found = found
      | otherwise = maybe found (\code -> foldl visit (Map.insert name code found) (calls code)) (Map.lookup name definitions)
    calls code = [name | Call name <- parts code]

constructorNames :: Code -> [Name]
constructorNames code = concatMap names (parts code)
  where
    names part =
      case part of
        Make name _ -> [name]
        Fold methods _ -> [name | Method name _ _ <- methods]
        _ -> []

-- | The code and all code in it.
parts :: Code -> [Code]
parts code = code : concatMap parts (children code)

children :: Code -> [Code]
children code =
  case code of
    Function _ _ body -> [body]
    Apply function argument -> function : maybe [] pure argument
    Make _ arguments -> catMaybes arguments
    Fold methods value -> value : [body | Method _ _ body <- methods]
    Both left right -> [left, right]
    FirstPart pair -> [pair]
    SecondPart pair -> [pair]
    _ -> []

-- | The arguments of a function, and its body.
functionParts :: Code -> ([(Mode, Name)], Code)
functionParts code =
  case code of
    Function mode name body -> let (arguments, inner) = functionParts body in ((mode, name) : arguments, inner)
    _ -> ([], code)

-- | The free variables of code.
freeVariables :: Env -> Code -> [GrinVar]
freeVariables env code = nub [var | index <- go 0 code, GrinVarValue var <- [env !! index]]
  where
    go :: Int -> Code -> [Int]
    go depth part =
      case part of
        Local index -> [index - depth | index >= depth]
        Function Run _ body -> go (depth + 1) body
        _ -> concatMap (go depth) (children part)

-- | A definition that is a function is a value. Each other definition is one
-- thunk that all code shares.
definitionGlobal :: Name -> Code -> GrinGlobal
definitionGlobal name code = GrinGlobal global (GrinNode tag []) GrinPrivate
  where
    global = T.pack name
    tag =
      case fst (functionParts code) of
        [] -> GrinThunk (FunctionName global)
        arguments -> GrinClosure (FunctionName global) (map (layout . fst) arguments)

layout :: Mode -> [GrinRep]
layout mode =
  case mode of
    Run -> [liftedGrinRep]
    Erased -> []

token, couple :: Text
token = "$token"
couple = T.pack pairNode

-- | Code that gives the value in weak-head normal form.
evaluate :: Known -> Env -> Code -> Make GrinExpr
evaluate known env code =
  case code of
    Local index -> pure (force (env !! index))
    Call name -> pure (force (GrinGlobalValue (T.pack name)))
    Function {} -> GrinStore <$> closure known env code
    Apply function argument -> application function [argument]
    Make name arguments ->
      delayAll known env arguments $ \values ->
        pure $
          case catMaybes values of
            [] -> GrinConstant [GrinGlobalValue (T.pack name)]
            fields -> GrinStore (GrinNode (GrinConstructor (T.pack name) 0) fields)
    Fold methods value
      | repeats methods -> do
          name <- newName "elim"
          let captured = freeVariables env (Fold methods Token)
          addFunction name captured $ do
            argument <- newVariable "value"
            body <- bind "value" (force (GrinVarValue argument)) (branches known env (Just (name, captured)) methods)
            pure ([argument], body)
          value' <- evaluate known env value
          bind "value" value' $ \found ->
            pure (GrinCall liftedResultRep name (map GrinVarValue captured <> [found]))
      | otherwise -> do
          value' <- evaluate known env value
          bind "value" value' (branches known env Nothing methods)
    Both left right ->
      delayAll known env [Just left, Just right] $ \values ->
        pure (GrinStore (GrinNode (GrinConstructor couple 0) (catMaybes values)))
    FirstPart pair -> part fst pair
    SecondPart pair -> part snd pair
    Token -> pure (GrinConstant [GrinGlobalValue token])
    Unreachable -> do
      binder <- newVariable "none"
      pure (GrinCase (GrinGlobalValue token) binder [])
  where
    application function arguments =
      case function of
        Apply inner argument -> application inner (argument : arguments)
        _ -> delayAll known env arguments (apply known env function)
    part select pair = do
      pair' <- evaluate known env pair
      bind "pair" pair' $ \found -> do
        binder <- newVariable "pair"
        left <- newVariable "left"
        right <- newVariable "right"
        pure (GrinCase found binder [GrinAlt (GrinDataAlt couple 1) [left, right] (force (GrinVarValue (select (left, right))))])

force :: GrinValue -> GrinExpr
force = GrinEval EvalUpdate liftedGrinRep

-- | Does an elimination use the results of recursive arguments?
repeats :: [Method] -> Bool
repeats methods = or [True | Method _ results _ <- methods, ResultOf _ _ <- results]

-- | Apply code to arguments that have values.
apply :: Known -> Env -> Code -> [Maybe GrinValue] -> Make GrinExpr
apply known env function arguments =
  case (function, arguments) of
    (_, []) -> evaluate known env function
    (Function _ _ body, argument : rest) -> apply known (maybe env (: env) argument) body rest
    (Call name, _)
      | Just arity <- Map.lookup name (knownArities known),
        (first, rest) <- splitAt arity arguments,
        length first == arity ->
          applyValue (GrinCall liftedResultRep (FunctionName (T.pack name)) (catMaybes first)) rest
    _ -> do
      function' <- evaluate known env function
      applyValue function' arguments

-- | Apply the result of an expression.
applyValue :: GrinExpr -> [Maybe GrinValue] -> Make GrinExpr
applyValue function arguments =
  case splitAt grinApplyGroupLimit arguments of
    ([], _) -> pure function
    (first, rest) ->
      bind "function" function $ \found ->
        applyValue (GrinApply liftedResultRep found (map (maybe [] pure) first)) rest

-- | The branches of an elimination. If the elimination repeats, the first
-- argument has its function and the first arguments of this function.
branches :: Known -> Env -> Maybe (FunctionName, [GrinVar]) -> [Method] -> GrinValue -> Make GrinExpr
branches known env again methods value = do
  binder <- newVariable "value"
  GrinCase value binder <$> mapM branch methods
  where
    branch (Method name results body) = do
      let (index, modes) = fromMaybe (0, []) (Map.lookup name (knownConstructors known))
          names = map snd (fst (functionParts body)) <> repeat "field"
      fields <- mapM (\(mode, field) -> if mode == Run then Just <$> newVariable field else pure Nothing) (zip modes names)
      let arguments = map (fmap GrinVarValue) fields
      GrinAlt (GrinDataAlt (T.pack name) index) (catMaybes fields)
        <$> withResults arguments results (apply known env body . (arguments <>))
    withResults arguments results continue =
      case results of
        [] -> continue []
        ResultOf index modes : rest
          | Just (name, captured) <- again,
            Just argument <- arguments !! index ->
              store "result" (resultNode name captured modes argument) $ \result ->
                withResults arguments rest (continue . (Just result :))
        _ : rest -> withResults arguments rest (continue . (Nothing :))

-- | The result for a recursive argument. If the argument is a function, the
-- result is a function of the same arguments.
resultNode :: FunctionName -> [GrinVar] -> [Mode] -> GrinValue -> Make GrinNode
resultNode name captured modes argument
  | null modes = pure (GrinNode (GrinThunk name) values)
  | otherwise = do
      under <- newName "under"
      addFunction under captured $ do
        function' <- newVariable "function"
        arguments <- mapM (\mode -> if mode == Run then Just <$> newVariable "argument" else pure Nothing) modes
        applied <- applyValue (force (GrinVarValue function')) (map (fmap GrinVarValue) arguments)
        body <- bind "value" applied $ \value -> pure (GrinCall liftedResultRep name (map GrinVarValue captured <> [value]))
        pure (function' : catMaybes arguments, body)
      pure (GrinNode (GrinClosure under (map layout modes)) values)
  where
    values = map GrinVarValue captured <> [argument]

-- | Give code a value without evaluation. The value is a thunk if the code
-- needs work.
delay :: Known -> Env -> Code -> (GrinValue -> Make GrinExpr) -> Make GrinExpr
delay known env code continue =
  case code of
    Local index -> continue (env !! index)
    Call name -> continue (GrinGlobalValue (T.pack name))
    Token -> continue (GrinGlobalValue token)
    Make name arguments
      | all isNothing arguments -> continue (GrinGlobalValue (T.pack name))
      | otherwise ->
          delayAll known env arguments $ \values ->
            store "data" (pure (GrinNode (GrinConstructor (T.pack name) 0) (catMaybes values))) continue
    Both left right ->
      delayAll known env [Just left, Just right] $ \values ->
        store "pair" (pure (GrinNode (GrinConstructor couple 0) (catMaybes values))) continue
    Function {} -> store "function" (closure known env code) continue
    _ | Just node <- simpleCall [] code -> store "thunk" (pure node) continue
    _ -> store "thunk" thunk continue
  where
    -- In univalent code, most thunks only call a definition with all its
    -- arguments. Such a thunk needs no new function. Usual code does not use this
    -- rule, because the study compares it with the code of the earlier steps.
    simpleCall arguments part =
      case part of
        Apply function (Just (Local index)) -> simpleCall (env !! index : arguments) function
        Call name
          | Set.member name (knownUnivalent known),
            Map.lookup name (knownArities known) == Just (length arguments) ->
              Just (GrinNode (GrinThunk (FunctionName (T.pack name))) arguments)
        _ -> Nothing
    thunk = do
      name <- newName "thunk"
      let captured = freeVariables env code
      makeFunction known name captured env code
      pure (GrinNode (GrinThunk name) (map GrinVarValue captured))

delayAll :: Known -> Env -> [Argument] -> ([Maybe GrinValue] -> Make GrinExpr) -> Make GrinExpr
delayAll known env arguments continue =
  case arguments of
    [] -> continue []
    Nothing : rest -> delayAll known env rest (continue . (Nothing :))
    Just argument : rest -> delay known env argument $ \value -> delayAll known env rest (continue . (Just value :))

-- | A function value. The function gets its free variables first.
closure :: Known -> Env -> Code -> Make GrinNode
closure known env code = do
  name <- newName "function"
  let captured = freeVariables env code
  makeFunction known name captured env code
  pure (GrinNode (GrinClosure name (map (layout . fst) (fst (functionParts code)))) (map GrinVarValue captured))

-- | Make a GRIN function from code, for the given free variables of the code.
makeFunction :: Known -> FunctionName -> [GrinVar] -> Env -> Code -> Make ()
makeFunction known name captured env code =
  addFunction name captured $ do
    let (arguments, body) = functionParts code
    variables <- mapM newVariable [argument | (Run, argument) <- arguments]
    body' <- evaluate known (reverse (map GrinVarValue variables) <> env) body
    pure (variables, body')

-- | Add a function. The action gives the other parameters and the body.
addFunction :: FunctionName -> [GrinVar] -> Make ([GrinVar], GrinExpr) -> Make ()
addFunction name captured make = do
  outer <- gets madeVariables
  modify' (\made -> made {madeVariables = Map.fromListWith max [(grinVarName var, grinVarUnique var + 1) | var <- captured]})
  (parameters, body) <- make
  modify' (\made -> made {madeVariables = outer, madeFunctions = (madeOwner made, GrinFunction name (captured <> parameters) liftedResultRep body) : madeFunctions made})

newName :: Text -> Make FunctionName
newName text = do
  made <- get
  let (name, names) = claimFunctionName (madeOwner made <> "$" <> text) (madeNames made)
  modify' (\_ -> made {madeNames = names})
  pure name

newVariable :: Name -> Make GrinVar
newVariable name = do
  numbers <- gets madeVariables
  let text = T.pack name
      number = Map.findWithDefault 0 text numbers
  modify' (\made -> made {madeVariables = Map.insert text (number + 1) numbers})
  pure (variable text number)

variable :: Text -> Int -> GrinVar
variable name number = GrinVar name number liftedGrinRep

bind :: Name -> GrinExpr -> (GrinValue -> Make GrinExpr) -> Make GrinExpr
bind name expression continue = do
  var <- newVariable name
  GrinBind [var] expression <$> continue (GrinVarValue var)

-- | Store a node if the code after it uses the node.
store :: Name -> Make GrinNode -> (GrinValue -> Make GrinExpr) -> Make GrinExpr
store name make continue = do
  var <- newVariable name
  rest <- continue (GrinVarValue var)
  if Set.member var (freeExprVars rest)
    then (\node -> GrinBind [var] (GrinStore node) rest) <$> make
    else pure rest

-- | A part of the output: text, or a value. The number is 1 if a constructor
-- with arguments must have parentheses.
data Output
  = Write Text
  | Show GrinVar Integer

-- | Print the parts, and then continue. The number makes the names of the
-- results different.
sequenceOutput :: Int -> [Output] -> GrinExpr -> GrinExpr
sequenceOutput number outputs rest = foldr step rest (zip [100 * number ..] (joined outputs))
  where
    joined (Write left : Write right : more) = joined (Write (left <> right) : more)
    joined (output : more) = output : joined more
    joined [] = []
    step (index, output) next =
      case output of
        Write text -> GrinBind [GrinVar "written" index Int64Rep] (write (GrinLitValue (GrinLitAddr (T.encodeUtf8 text))) (B.length (T.encodeUtf8 text))) next
        Show var inside -> GrinBind [variable "shown" index] (GrinCall liftedResultRep showName [GrinVarValue var, number' inside]) next
    number' = GrinLitValue . GrinLitInt IntRep

showName, parenthesisName :: FunctionName
showName = FunctionName "$show"
parenthesisName = FunctionName "$parenthesis"

-- | The function that prints a value, as 'runCode' shows it. Its first test
-- finds a function, and its second test finds the constructor.
showFunction :: Map Name (Int, [Mode]) -> [GrinAlt] -> GrinFunction
showFunction constructors functions =
  GrinFunction showName [value, inside] liftedResultRep $
    GrinBind [found] (force (GrinVarValue value)) $
      if null functions
        then examine
        else GrinCase (GrinVarValue found) (variable "tested" 0) (functions <> [GrinAlt GrinDefaultAlt [] examine])
  where
    value = variable "value" 0
    found = variable "value" 1
    inside = GrinVar "inside" 0 IntRep
    end = GrinConstant [GrinGlobalValue token]
    examine =
      GrinCase (GrinVarValue found) (variable "tested" 1) $
        [ GrinAlt (GrinDataAlt token 0) [] (sequenceOutput 0 [Write "_"] end),
          GrinAlt (GrinDataAlt couple 1) [left, right] $
            sequenceOutput 0 [Write "(", Show left 0, Write ", ", Show right 0, Write ")"] end
        ]
          <> [showConstructor name index modes | (name, (index, modes)) <- Map.toList constructors]
    left = variable "left" 0
    right = variable "right" 0
    showConstructor name index modes =
      GrinAlt (GrinDataAlt (T.pack name) index) (catMaybes fields) $
        if null modes
          then sequenceOutput 0 [Write (T.pack name)] end
          else
            GrinBind [variable "open" 0] (parenthesis "(") $
              sequenceOutput 0 (Write (T.pack name) : concat [[Write " ", maybe (Write "_") (`Show` 1) field] | field <- fields]) $
                parenthesis ")"
      where
        fields = [if mode == Run then Just (variable "field" number) else Nothing | (number, mode) <- zip [0 ..] modes]
    parenthesis text = GrinCall liftedResultRep parenthesisName [GrinVarValue inside, GrinLitValue (GrinLitAddr text)]

-- | The function that prints a parenthesis if its first argument is not 0.
parenthesisFunction :: GrinFunction
parenthesisFunction =
  GrinFunction parenthesisName [inside, text] liftedResultRep $
    GrinCase
      (GrinVarValue inside)
      (GrinVar "tested" 0 IntRep)
      [ GrinAlt (GrinLitAlt (GrinLitInt IntRep 0)) [] end,
        GrinAlt GrinDefaultAlt [] (GrinBind [GrinVar "written" 0 Int64Rep] (write (GrinVarValue text) 1) end)
      ]
  where
    inside = GrinVar "inside" 0 IntRep
    text = GrinVar "text" 0 AddrRep
    end = GrinConstant [GrinGlobalValue token]

-- | An alternative for each function value that the program can have. A
-- function that has a part of its arguments is a different value.
closureTags :: [GrinGlobal] -> [GrinFunction] -> [GrinAlt]
closureTags globals functions =
  [ GrinAlt (GrinTagAlt (GrinClosure name layouts)) (take (length parameters - length (concat layouts)) parameters) $
      sequenceOutput 0 [Write "<function>"] (GrinConstant [GrinGlobalValue token])
  | (name, layouts) <- nub [(name, rest) | GrinClosure name layouts <- tags, rest <- tails layouts, not (null rest)],
    Just parameters <- [lookup name [(grinFunctionName made, grinFunctionParameters made) | made <- functions]]
  ]
  where
    tags = map grinNodeTag (map grinGlobalNode globals <> concatMap (grinExprNodes . grinFunctionBody) functions)

-- | Write bytes to the standard output.
write :: GrinValue -> Int -> GrinExpr
write address size =
  GrinForeignCallExpr writeCall [GrinLitValue (GrinLitInt Int32Rep 1), address, GrinLitValue (GrinLitInt Word64Rep (toInteger size))]

writeCall :: GrinForeignCall
writeCall =
  GrinForeignCall
    { grinForeignCallName = "$write",
      grinForeignCallSymbol = "write",
      grinForeignCallTarget = GrinForeignUnsafeFunction,
      grinForeignCallSignature =
        GrinForeignSignature
          { grinForeignArgumentTypes = [GrinForeignInt32, GrinForeignAddr, GrinForeignWord64],
            grinForeignResultType = GrinForeignInt64,
            grinForeignEffect = GrinForeignRealWorld
          }
    }
