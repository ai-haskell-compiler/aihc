-- The functions that make a binder get a new number with the name of the old
-- number. Thus the code below the binder cannot use the old number.
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- | Univalent code: the code of terms that can use @Glue@ when they run.
--
-- A usual definition can also run as univalent code. The program then has the
-- two forms of the definition, and usual code never calls the univalent form.
-- Usual code can call a univalent definition only through its boundary: the
-- type of the definition must have the same values in the two types of code, or
-- a function between such values.
module Cubical.Univalent
  ( univalentCode,
    usualCode,
    otherForm,
    runTimeProgram,
  )
where

import Control.Monad (unless, void)
import Cubical.Code
import Cubical.Core
import Cubical.Equivalence
import Cubical.Evaluate (whnf)
import Cubical.Library
import Cubical.Open
import Cubical.Signature
import Data.Either (fromRight)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)

-- | What a binder gives to the term below it.
data Binding
  = -- | The value of a term variable. There is none if the variable is erased.
    Value Name (Maybe Open)
  | Interval Open

-- | The definitions for the univalent form of a definition.
univalentCode :: Signature -> Name -> Term -> Either [String] [(Name, Code)]
univalentCode signature name term = closedDefinition (univalentName name) <$> translate signature Nothing [] term

univalentName :: Name -> Name
univalentName name = name <> "$univalent"

-- | Translate a term. While the operations of a data type are made, the second
-- argument is its name.
translate :: Signature -> Maybe Name -> [Binding] -> Term -> Either [String] Open
translate signature own = go
  where
    go bindings term =
      case term of
        Bound index ->
          case drop index bindings of
            Value _ (Just value) : _ -> Right value
            Value name Nothing : _ -> fault ("The variable `" <> name <> "` is erased.")
            _ -> error "aihc-cubical: a term variable has no binder"
        Free _ -> error "aihc-cubical: the term is not closed"
        Global name ->
          case Map.lookup name (entries signature) of
            Just (Definition {definitionUnivalent = code}) -> Known (univalentName name) <$ code
            Just (PartialDefinition {partialUnivalent = code}) -> Known (univalentName name) <$ code
            _ -> error "aihc-cubical: no definition"
        Universe _ -> Right (Node "$U" [])
        Pi mode hint domain codomain ->
          type' "$Pi" <$> (if mode == Run then go bindings domain else Right erased) <*> function bindings mode hint codomain
        Lam mode hint body -> function bindings mode hint body
        App Run function argument -> At <$> go bindings function <*> go bindings argument
        App Erased function _ -> (`At` erased) <$> go bindings function
        Sigma hint left right -> type' "$Sigma" <$> go bindings left <*> function bindings Run hint right
        Pair left right -> pair <$> go bindings left <*> go bindings right
        First value -> first <$> go bindings value
        Second value -> second <$> go bindings value
        Path hint line left right -> do
          line' <- path bindings hint line
          left' <- go bindings left
          right' <- go bindings right
          Right (Node "$Path" [line', left', right'])
        PathLam hint body -> path bindings hint body
        PathApp _ _ path dim -> (`At` interval bindings dim) <$> go bindings path
        Data name parameters -> do
          let info = lookupData signature name
          unless (own == Just name) . void $ dataOperations signature name
          parameters' <- traverse (go bindings) [parameter | ((Run, _, _), parameter) <- zip (dataParameters info) parameters]
          Right (dataType signature name parameters')
        Con name _ arguments dims -> do
          let (_, constructor) = lookupConstructor signature name
          arguments' <- traverse (go bindings) [value | (argument, value) <- zip (conArguments constructor) arguments, argMode argument == Run]
          Right (Node name (arguments' <> map (interval bindings) dims))
        Elim name _ motive methods value
          | null (dataConstructors info), not (dataPartial info) -> Right Impossible
          | otherwise -> do
              let self = "elim_" <> show (length bindings)
                  argument = unique bindings "value"
              alternatives <- sequence [method bindings self constructor body | (constructor, body) <- zip (dataConstructors info) methods]
              forComposition <- if dataHigher info then pure <$> compositionMethod bindings name self motive else Right []
              Repeat self argument (Match (Var argument) (alternatives <> forComposition)) <$> go bindings value
          where
            info = lookupData signature name
        Coe from to hint line value -> do
          line' <- path bindings hint line
          value' <- go bindings value
          Right (Direct "$coe" [interval bindings from, interval bindings to, line', value'])
        HCom from to ty tubes value -> do
          ty' <- go bindings ty
          tubes' <- system bindings (path bindings (Hint "i")) tubes
          value' <- go bindings value
          Right (Direct "$hcom" [interval bindings from, interval bindings to, ty', tubes', value'])
        Glue base covers -> do
          base' <- go bindings base
          covers' <- system bindings (cover bindings) covers
          Right (Direct "$typeOfGlue" [base', covers'])
        GlueTerm parts base -> do
          parts' <- system bindings (go bindings . snd) parts
          base' <- go bindings base
          Right (Direct "$valueOfGlue" [parts', base'])
        Unglue covers value -> do
          covers' <- system bindings (cover bindings) covers
          value' <- go bindings value
          Right (Direct "$unglue" [covers', value'])

    type' name left right = Node name [left, right]
    cover bindings (Cover ty equiv) = (\ty' equiv' -> Node "$cover" [ty', equiv']) <$> go bindings ty <*> go bindings equiv
    system bindings change branches =
      System <$> traverse (\(face, body) -> (,) [(interval bindings left, interval bindings right) | (left, right) <- face] <$> change body) branches
    function bindings mode (Hint name) (Scope body) = Lambda variable <$> go (Value name value : bindings) body
      where
        variable = unique bindings name
        value = if mode == Run then Just (Var variable) else Nothing
    path bindings (Hint name) (Scope body) = Lambda variable <$> go (Interval (Var variable) : bindings) body
      where
        variable = unique bindings name

    -- A method is a function of the arguments, then of the results for the
    -- recursive arguments, and then of the interval arguments.
    method bindings self constructor body = do
      let Fields arguments dims = mapFields (unique bindings) (fieldsOf constructor)
          values = map (fmap Var) arguments
          results = [recur self (argType argument) <$> value | (argument, value) <- zip (conArguments constructor) values, argRecursive argument]
      body' <- under bindings (values <> results) (map Var dims) body
      Right (conName constructor, fieldNames (Fields arguments dims), body')
    under bindings values dims body =
      case (values, dims, body) of
        (value : rest, _, Lam _ (Hint name) (Scope inner)) -> do
          let variable = unique bindings name
          inner' <- under (Value name (Var variable <$ value) : bindings) rest dims inner
          Right (maybe id (Let variable) value inner')
        ([], dim : rest, PathLam _ (Scope inner)) -> under (Interval dim : bindings) [] rest inner
        ([], [], _) -> go bindings body
        _ -> error "aihc-cubical: a method has too few binders"

    -- The result for a composition is a composition of the results. The type of
    -- the result can use the value, thus the result moves along the motive.
    compositionMethod bindings name self motive = do
      motive' <- because ("The result type of `elim` for `" <> name <> "` must be run-time code.") (go bindings motive)
      let fields@[from, to, tubes, base] = map (unique bindings) ["from", "to", "tubes", "base"]
          at = unique bindings "at"
          again value = Direct self [value]
      Right
        ( "$composition",
          fields,
          com
            (Var from)
            (Var to)
            (Lambda at (At motive' (Node "$composition" [Var from, Var at, Var tubes, Var base])))
            (each (Var tubes) "tube" (Lambda "k" (again (At (Var "tube") (Var "k")))))
            (again (Var base))
        )

    erased = Node "$erased" []

interval :: [Binding] -> Dim -> Open
interval bindings dim =
  case dim of
    Zero -> Node "$0" []
    One -> Node "$1" []
    DimBound index | Interval value : _ <- drop index bindings -> value
    _ -> error "aihc-cubical: an interval variable has no binder"

fault :: String -> Either [String] a
fault reason = Left [reason]

-- | Give one more reason after the reasons of the fault.
because :: String -> Either [String] a -> Either [String] a
because reason = either (Left . (<> [reason])) Right

-- | A name that is different for each variable in scope.
unique :: [a] -> Name -> Name
unique bindings name = name <> "_" <> show (length bindings)

-- | The result for a recursive argument, as in 'traverseShape'.
recur :: Name -> Term -> Open -> Open
recur self = go (0 :: Int)
  where
    go depth ty value =
      case ty of
        Lam _ _ (Scope body) -> go depth body value
        Pi mode _ _ (Scope codomain) -> below codomain (\variable -> At value (if mode == Run then variable else Node "$erased" []))
        Path _ (Scope line) _ _ -> below line (At value)
        _ -> Direct self [value]
      where
        below body change = let variable = "under" <> show depth in Lambda variable (go (depth + 1) body (change (Var variable)))

-- | The names for the fields of a constructor: its arguments, and its interval
-- arguments. An erased argument has no field.
data Fields = Fields [Maybe Name] [Name]

fieldsOf :: ConInfo -> Fields
fieldsOf constructor =
  Fields
    [if argMode argument == Run then Just ("field" <> show index) else Nothing | (index, argument) <- zip [0 :: Int ..] (conArguments constructor)]
    ["dim" <> show index | (index, _) <- zip [0 :: Int ..] (conDims constructor)]

mapFields :: (Name -> Name) -> Fields -> Fields
mapFields change (Fields arguments dims) = Fields (map (fmap change) arguments) (map change dims)

fieldNames :: Fields -> [Name]
fieldNames (Fields arguments dims) = catMaybes arguments <> dims

parameterModes :: DataInfo -> [Mode]
parameterModes info = [mode | (mode, _, _) <- dataParameters info]

-- Data types

-- | A data type as a value: its operations and its run-time parameters.
dataType :: Signature -> Name -> [Open] -> Open
dataType signature name parameters = dataNode signature name (foldr (\value rest -> Node "$more" [value, rest]) (Node "$end" []) parameters)

dataNode :: Signature -> Name -> Open -> Open
dataNode signature name parameters = Node "$data" [Known move, Known base, parameters]
  where
    info = lookupData signature name
    move = if Run `elem` parameterModes info then moveName name else keepValue
    base
      | dataHigher info = keepComposition
      | null (dataParameters info), plain signature 0 (Data name []) = keepBase
      | otherwise = composeName name

moveName, composeName :: Name -> Name
moveName = (<> "$coe")
composeName = (<> "$hcom")

-- | The functions that do @coe@ and @hcom@ in a data type, if 'dataNode' uses them.
dataOperations :: Signature -> Name -> Either [String] [(Name, Code)]
dataOperations signature name =
  (<>)
    <$> operation (Run `elem` parameterModes info) moveName [] ((<> [moveComposition | dataHigher info]) <$> traverse move constructors)
    <*> operation (not (dataHigher info)) composeName ["tubes"] (traverse compose constructors)
  where
    info = lookupData signature name
    constructors = dataConstructors info
    operation necessary nameOf more alternatives
      | necessary = directDefinition (nameOf name) (["from", "to", "parameters"] <> more <> ["value"]) . Match (Var "value") <$> alternatives
      | otherwise = Right []

    move constructor = do
      let Fields _ dimNames = fieldsOf constructor
          dims = map Var dimNames
      (bound, argumentsAt) <- argumentLines constructor (At (Var "parameters")) (\_ ty value _ to -> Direct "$coe" [Var "from", to, ty, value])
      ends <- boundary constructor (parameterValues (At (Var "parameters") (Var "k")) <> argumentsAt (Var "k")) dims
      let made = Node (conName constructor) (catMaybes (argumentsAt (Var "to")) <> dims)
          -- The boundary of this value is not the result for the boundary. The
          -- tubes connect them.
          repaired = Node "$composition" [Var "to", Var "from", System [(face, Lambda "k" (moveFrom (Var "k") end)) | (face, end) <- ends], made]
      Right
        ( conName constructor,
          fieldNames (fieldsOf constructor),
          bound (if null dims then made else repaired)
        )
    moveComposition =
      ( "$composition",
        ["start", "end", "tubes", "base"],
        Node "$composition" [Var "start", Var "end", each (Var "tubes") "tube" (Lambda "k" (moveFrom (Var "from") (At (Var "tube") (Var "k")))), moveFrom (Var "from") (Var "base")]
      )
    moveFrom from value = Direct "$coe" [from, Var "to", Lambda "m" (dataNode signature name (At (Var "parameters") (Var "m"))), value]

    compose constructor = do
      let names = fieldNames (fieldsOf constructor)
          field index value = Match value [(conName constructor, names, Var index)]
      (bound, argumentsAt) <- argumentLines constructor (const (Var "parameters")) $ \argument ty value index to ->
        let tube body = each (Var "tubes") "tube" (Lambda "k" (body (field index (At (Var "tube") (Var "k")))))
         in if argDependent argument
              then com (Var "from") to ty (tube id) value
              else Direct "$hcom" [Var "from", to, At ty to, tube id, value]
      Right (conName constructor, names, bound (Node (conName constructor) (catMaybes (argumentsAt (Var "to")))))

    -- Each argument becomes a line, because the type of a later argument can use
    -- it. The result has the definitions of the lines, and the arguments at a
    -- point of the lines.
    argumentLines constructor parametersAt step = go [] [] (zip arguments (conArguments constructor))
      where
        Fields arguments _ = fieldsOf constructor
        go found made [] = Right (\result -> foldr (uncurry Let) result made, at found)
        go found made ((Nothing, _) : rest) = go (found <> [Nothing]) made rest
        go found made ((Just field, argument) : rest) = do
          ty <- below [] (parameterValues (parametersAt (Var "at")) <> at found (Var "at")) [] (argType argument)
          let line = field <> "Line"
          go (found <> [Just line]) (made <> [(line, Lambda "m" (step argument (Lambda "at" ty) (Var field) field (Var "m")))]) rest
        at found point = [(`At` point) . Var <$> line | line <- found]

    parameterValues parameters = snd (foldl number (0, []) (parameterModes info))
      where
        number (count, found) mode
          | mode == Run = (count + 1, found <> [Just (parameter count parameters)])
          | otherwise = (count, found <> [Nothing])

    -- The value on each face. The first values are the parameters, and then the
    -- arguments follow.
    boundary constructor values dims =
      because ("The boundary of `" <> conName constructor <> "` must be run-time code.") (traverse end (conBoundary constructor))
      where
        end (face, body) = (,) [(dim left, dim right) | (left, right) <- face] <$> below [] values dims (closed body)
        dim expression =
          case expression of
            DimFree variable -> dims !! (variable - length values)
            _ -> interval [] expression
        hints = [hint | (_, hint, _) <- dataParameters info] <> map argHint (conArguments constructor)
        closed body = foldr closeArgument (foldr closeInterval body (zip [length values ..] (conDims constructor))) (zip [0 ..] hints)
        closeArgument (variable, hint) = Lam Run hint . closeTerm variable
        closeInterval (variable, hint) = PathLam hint . closeDim variable

    below bindings values dims term =
      case (values, dims, term) of
        (value : rest, _, Lam _ (Hint binder) (Scope body)) -> below (Value binder value : bindings) rest dims body
        ([], dim : rest, PathLam _ (Scope body)) -> below (Interval dim : bindings) [] rest body
        _ -> translate signature (Just name) bindings term

-- The boundary between usual code and univalent code

-- | Does each value of the type have the same form in usual code and in
-- univalent code? Such a value is data without functions, types, and paths.
-- Thus it also never contains an interval variable.
plain :: Signature -> Int -> Term -> Bool
plain signature next ty =
  case whnf signature next ty of
    Sigma _ left right -> plain signature next left && plain signature (next + 1) (openTerm (Free next) right)
    Data name parameters
      | info <- lookupData signature name, not (dataHigher info) -> all (constructorIsPlain name parameters) (dataConstructors info)
    _ -> False
  where
    constructorIsPlain name parameters constructor =
      and
        [ itself name parameters found || (not (argRecursive argument) && plain signature inner found)
        | (argument, found) <- zip (conArguments constructor) (argumentTypes constructor parameters (map Free [next .. inner - 1])),
          argMode argument == Run
        ]
      where
        inner = next + length (conArguments constructor)
    itself name parameters found =
      case found of
        Data name' parameters' -> name == name' && parameters == parameters'
        _ -> False

-- | The univalent form of a usual definition. If each argument is plain, it
-- only calls the usual code. The program then has one form of the definition.
--
-- Here and in 'toUsual', the number gives the name of the next variable. The
-- value can use a variable with a smaller number.
fromUsual :: Signature -> Int -> Term -> Open -> Maybe Open
fromUsual signature next ty value
  | plain signature next ty = Just value
  | otherwise =
      case whnf signature next ty of
        Pi mode _ domain codomain
          | mode == Erased || plain signature next domain ->
              constant <$> fromUsual signature (next + 1) (openTerm (Free next) codomain) (UsualCall value (if mode == Run then Just (Var variable) else Nothing))
        Sigma _ left right ->
          shared (pair <$> fromUsual signature (next + 1) left (first (Var variable)) <*> fromUsual signature (next + 1) (openTerm (Free next) right) (second (Var variable)))
        Path _ line _ _ -> constant <$> fromUsual signature (next + 1) (openDim (DimFree next) line) value
        _ -> Nothing
  where
    variable = "argument" <> show next
    shared = fmap (Let variable value)
    constant body = Direct "$constant" [Operation [variable] body]

-- | The usual form of a univalent value.
toUsual :: Signature -> Int -> Term -> Open -> Maybe Open
toUsual signature next ty value
  | plain signature next ty = Just value
  | otherwise =
      case whnf signature next ty of
        Pi Run _ domain codomain -> do
          argument <- fromUsual signature (next + 1) domain (Var variable)
          UsualFunction Run variable <$> toUsual signature (next + 1) (openTerm (Free next) codomain) (At value argument)
        Pi Erased _ _ codomain -> UsualFunction Erased variable <$> toUsual signature (next + 1) (openTerm (Free next) codomain) (At value (Node "$erased" []))
        Sigma _ left right ->
          shared (pair <$> toUsual signature (next + 1) left (first (Var variable)) <*> toUsual signature (next + 1) (openTerm (Free next) right) (second (Var variable)))
        Path _ line _ _ -> toUsual signature (next + 1) (openDim (DimFree next) line) (At value (Node "$0" []))
        _ -> Nothing
  where
    variable = "argument" <> show next
    shared = fmap (Let variable value)

-- | The code that usual code calls for a univalent definition.
usualCode :: Signature -> Name -> Term -> Either [String] Code
usualCode signature name ty =
  case toUsual signature 0 ty (Known (univalentName name)) of
    Just open | [(_, code)] <- usualDefinition name open -> Right code
    _ -> fault ("The definition `" <> name <> "` is univalent, and usual code cannot use a value of its type.")

-- | The univalent form of a definition that is not univalent. If the reason is
-- not in the definition, the caller gives it.
otherForm :: Signature -> Name -> Term -> Either [String] [(Name, Code)] -> Either [String] [(Name, Code)]
otherForm signature name ty separate =
  case fromUsual signature 0 ty (Known name) of
    Just open -> Right (closedDefinition (univalentName name) open)
    Nothing -> either (Left . (<> ["The definition `" <> name <> "` has no univalent form."])) Right separate

-- | The definitions and the constructors that exist at run time.
runTimeProgram :: Signature -> Program
runTimeProgram signature =
  Program
    { programDefinitions = [(name, found) | (name, Just found, _) <- definitions],
      programUnivalent =
        complete (concat [other | (_, _, other) <- definitions])
          <> complete (concat [directDefinition name parameters body | (name, parameters, body) <- library (map summary constructors)])
          <> equivalences,
      programConstructors = Map.toList modes <> [(name, replicate count Run) | (name, count) <- nodes]
    }
  where
    definitions =
      [ case entry of
          Definition {definitionCode = code, definitionUnivalent = other} -> (name, either (const Nothing) Just code, fromRight [] other)
          PartialDefinition {partialCode = code, partialUnivalent = other} -> (name, code, fromRight [] other)
          DataType _ -> (name, Nothing, fromRight [] (dataOperations signature name))
          ConstructorOf _ -> (name, Nothing, [])
      | (name, entry) <- Map.toList (entries signature)
      ]
    -- Usual code and univalent code use the same constructors.
    complete = map (fmap (withErased (\name -> Map.findWithDefault [] name modes)))
    modes =
      Map.fromList
        [ (conName constructor, map argMode (conArguments constructor) <> map (const Run) (conDims constructor))
        | (_, constructor) <- constructors
        ]
    constructors = [(owner, constructor) | (owner, DataType info) <- Map.toList (entries signature), constructor <- dataConstructors info]
    summary (owner, constructor) =
      ( conName constructor,
        length (fieldNames (fieldsOf constructor)),
        not (null (dataParameters (lookupData signature owner)) && plain signature 0 (Data owner []))
      )

-- | The types that the rule for @Glue@ needs, as functions.
equivalences :: [(Name, Code)]
equivalences =
  concat
    [ definition "$equivalence" (lambda 0 $ \next source -> lambda next $ \next target -> equivalence next source target),
      definition "$identity" (lambda 0 identityEquivalence),
      definition "$fiber" (lambda 0 $ \next source -> lambda next $ \next target -> lambda next $ \next f -> lambda next $ \next point -> fiber next source target f point)
    ]
  where
    lambda next body = Lam Run (Hint "x") (bindTerm next body)
    definition name term = either (error . unlines) (closedDefinition name) (translate emptySignature Nothing [] term)
