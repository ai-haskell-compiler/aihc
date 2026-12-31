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
        Con name _ arguments dims
          | null dims -> do
              let (owner, info) = lookupConstructor signature name
              supported signature owner
              Node name <$> traverse (go bindings) [argument | (ArgInfo {argMode = Run}, argument) <- zip (conArguments info) arguments]
          | otherwise -> fault ("`" <> name <> "` is a constructor of paths.")
        Elim name _ _ methods value
          | null (dataConstructors info), not (dataPartial info) -> Right Impossible
          | otherwise -> do
              supported signature name
              let self = "elim_" <> show (length bindings)
                  argument = "value_" <> show (length bindings)
              alternatives <- sequence [method bindings self constructor body | (constructor, body) <- zip (dataConstructors info) methods]
              Repeat self argument (Match (Var argument) alternatives) <$> go bindings value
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

    -- A method is a function of the arguments, and then of the results for the
    -- recursive arguments.
    method bindings self constructor body = do
      let arguments = conArguments constructor
          fields = [(argMode argument, unique bindings ("field" <> show index)) | (index, argument) <- zip [0 :: Int ..] arguments]
          values = [if mode == Run then Just (Var field) else Nothing | (mode, field) <- fields]
          results = [recur self (argType argument) <$> value | (argument, value) <- zip arguments values, argRecursive argument]
      body' <- under bindings (values <> results) body
      Right (conName constructor, [field | (Run, field) <- fields], body')
    under bindings values body =
      case (values, body) of
        (value : rest, Lam _ (Hint name) (Scope inner)) -> do
          let variable = unique bindings name
          inner' <- under (Value name (Var variable <$ value) : bindings) rest inner
          Right (maybe id (Let variable) value inner')
        ([], _) -> go bindings body
        _ -> error "aihc-cubical: a method has too few binders"

    interval bindings dim =
      case dim of
        Zero -> Node "$0" []
        One -> Node "$1" []
        DimBound index | Interval value : _ <- drop index bindings -> value
        _ -> error "aihc-cubical: an interval variable has no binder"

    erased = Node "$erased" []

fault :: String -> Either [String] a
fault reason = Left [reason]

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

-- | Univalent code cannot use a data type with a constructor of paths.
supported :: Signature -> Name -> Either [String] ()
supported signature name
  | dataHigher (lookupData signature name) = fault ("The data type `" <> name <> "` has a constructor of paths.")
  | otherwise = Right ()

-- Data types

-- | A data type as a value: its operations and its run-time parameters.
dataType :: Signature -> Name -> [Open] -> Open
dataType signature name parameters = Node "$data" [move, base, foldr (\value rest -> Node "$more" [value, rest]) (Node "$end" []) parameters]
  where
    move = Known (if null parameters then keepValue else moveName name)
    base = Known (if plain signature 0 (Data name []) && null (dataParameters (lookupData signature name)) then keepBase else composeName name)

moveName, composeName :: Name -> Name
moveName = (<> "$coe")
composeName = (<> "$hcom")

-- | The functions that do @coe@ and @hcom@ in a data type.
dataOperations :: Signature -> Name -> Either [String] [(Name, Code)]
dataOperations signature name = do
  supported signature name
  moves <- traverse move constructors
  compositions <- traverse composition constructors
  Right $
    directDefinition (moveName name) ["from", "to", "parameters", "value"] (Match (Var "value") moves)
      <> directDefinition (composeName name) ["from", "to", "parameters", "tubes", "value"] (Match (Var "value") compositions)
  where
    info = lookupData signature name
    constructors = dataConstructors info

    move constructor = arguments constructor (\at -> At (Var "parameters") at) $ \_ ty value _ to ->
      Direct "$coe" [Var "from", to, ty, value]
    composition constructor = arguments constructor (const (Var "parameters")) $ \argument ty value index to ->
      let tube body = Direct "$map" [Lambda "tube" (Lambda "k" (body (field constructor index (At (Var "tube") (Var "k"))))), Var "tubes"]
       in if argDependent argument
            then com (Var "from") to ty (tube id) value
            else Direct "$hcom" [Var "from", to, At ty to, tube id, value]
    field constructor index value = Match value [(conName constructor, names constructor, Var ("field" <> show index))]
    names constructor = ["field" <> show index | (index, argument) <- zip [0 :: Int ..] (conArguments constructor), argMode argument == Run]

    -- The result has the same constructor. Each argument becomes a line,
    -- because the type of a later argument can use it.
    arguments constructor parametersAt step = do
      lines' <- go [] (zip [0 :: Int ..] (conArguments constructor))
      let result = Node (conName constructor) [At (Var line) (Var "to") | (line, _) <- lines']
      Right (conName constructor, names constructor, foldr (uncurry Let) result lines')
      where
        go _ [] = Right []
        go before ((index, argument) : rest)
          | argMode argument == Erased = go (before <> [Nothing]) rest
          | otherwise = do
              let run = [mode | (mode, _, _) <- dataParameters info]
                  parameterValues = snd (foldl number (0, []) run)
                  number (count, found) mode
                    | mode == Run = (count + 1 :: Int, found <> [Just (parameter count (parametersAt (Var "at")))])
                    | otherwise = (count, found <> [Nothing])
                  values = parameterValues <> [(`At` Var "at") . Var <$> value | value <- before]
              ty <- argumentType values (argType argument)
              let line = "line" <> show index
                  body = Lambda "m" (step argument (Lambda "at" ty) (Var ("field" <> show index)) index (Var "m"))
              ((line, body) :) <$> go (before <> [Just line]) rest
    argumentType values term = below [] values term
    below bindings values term =
      case (values, term) of
        (value : rest, Lam _ (Hint binder) (Scope body)) -> below (Value binder value : bindings) rest body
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
    { programDefinitions =
        concatMap definitions (Map.toList (entries signature))
          <> concat [directDefinition name parameters body | (name, parameters, body) <- library (map summary constructors)]
          <> equivalences,
      programConstructors = [(name, modes) | (_, name, modes) <- constructors] <> [(name, replicate count Run) | (name, count) <- nodes]
    }
  where
    definitions (name, entry) =
      case entry of
        Definition {definitionCode = code, definitionUnivalent = other} -> [(name, found) | Right found <- [code]] <> fromRight [] other
        PartialDefinition {partialCode = code, partialUnivalent = other} -> [(name, found) | Just found <- [code]] <> fromRight [] other
        DataType _ -> fromRight [] (dataOperations signature name)
        ConstructorOf _ -> []
    constructors =
      [ (name, conName constructor, map argMode (conArguments constructor))
      | (name, DataType info) <- Map.toList (entries signature),
        constructor <- dataConstructors info,
        null (conDims constructor)
      ]
    summary (owner, name, modes)
      | null (dataParameters (lookupData signature owner)), plain signature 0 (Data owner []) = (name, Nothing)
      | otherwise = (name, Just (length (filter (== Run) modes)))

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
