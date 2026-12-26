-- | Reductions of the whole program before the translation.
--
-- Each reduction keeps the meaning of the program. The purpose is to reach
-- less code, and to have fewer calls through a dictionary:
--
-- * The selection of a method from a known instance is the method.
-- * A call that never returns is the primitive @raise#@. The message of the
--   error goes away.
-- * A small function replaces its call when the function does not always
--   evaluate an argument. The Lean code thus does not evaluate the argument
--   too early.
-- * A function that only calls another function replaces its call.
-- * A local definition with one use, which the program does not always
--   evaluate, moves to its use.
-- * A local action of @ST@ with one use moves to its use. A bind of two actions
--   is then two calls with a state.
-- * A dictionary has no field for a method that nothing selects.
-- * A definition that gives a function without all its arguments takes them as
--   parameters.
module Whole.Reduce (reduceProgram, reach, typeEnvironment, raise, isAtom, isValue, isDictionaryReference, occurrences) where

import Aihc.Fc.Imports (axiomReferences, declReferences, typeReferences)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf
import Aihc.Fc.Views (Arg, castedSpine, collectSpine)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Data.Foldable (toList)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Whole.Strict
import Whole.Term

-- | Reduce until nothing changes.
reduceProgram :: PackageId -> Set Name -> [Name] -> Program -> Fresh Program
reduceProgram package external roots = go (0 :: Int)
  where
    go rounds program = do
      let known = facts package external program
      next <- mapValues (\declaration -> reduceValue known declaration >>= etaExpand known (valName declaration `Set.member` recursive known) (valType declaration)) (reach external roots program)
      let result = reach external roots (dropFields next)
      if rounds == limit || size result == size program then pure result else go (rounds + 1) result
    limit = 12
    size program = (length (programDecls program), sum [sizeOf (valBody declaration) | DeclVal declaration <- programDecls program])

typeEnvironment :: PackageId -> Program -> TypeEnv
typeEnvironment package = evaluateTypeEnv . withUnboxedTuples . typeEnvFromProgram package

data Facts = Facts
  { types :: !TypeEnv,
    bodies :: !(Map Name Expr),
    demands :: !Signatures,
    recursive :: !(Set Name),
    raiseName :: !Name
  }

facts :: PackageId -> Set Name -> Program -> Facts
facts package external program =
  Facts
    { types = typeEnvironment package program,
      bodies = Map.fromList [(valName declaration, valBody declaration) | declaration <- values],
      demands = signatures values,
      recursive = Set.fromList (concat [names | CyclicSCC names <- stronglyConnComp [(valName declaration, valName declaration, Set.toList (valueNames (valBody declaration))) | declaration <- values]]),
      raiseName = Name "raise#" SortValue (OriginTop package "GHC.Prim")
    }
  where
    values = [declaration | DeclVal declaration <- programDecls program, valName declaration `Set.notMember` external]

-- | The primitive that raises an error, at a result type.
raise :: Name -> Type -> Expr
raise name ty = ExForeignCall (ForeignCall name Prim [] (TyForAll (Binder variable star) (TyVar variable))) [ty] []
  where
    variable = name {nameText = "a", nameSort = SortTypeVariable}
    star = TyCon name {nameText = "Type", nameSort = SortSynonym}

reduceValue :: Facts -> ValDecl -> Fresh Expr
reduceValue known declaration = reduce known (types known) (valBody declaration)

-- | Add the parameters that the type has and the definition does not have.
--
-- An action of @ST@ is a function of the state. A recursive function that gives
-- an action also takes the state as a parameter. Without this parameter, the
-- recursive call is in a function, and Lean does not accept the definition.
etaExpand :: Facts -> Bool -> Type -> Expr -> Fresh Expr
etaExpand known isRecursive = go
  where
    go ty expr =
      case (ty, expr) of
        (TyForAll binder rest, ExTyLam own body) -> ExTyLam own <$> go (substType (binderName binder) (TyVar (binderName own)) rest) body
        (TyFun _ _ _ rest, ExLam binder body) -> ExLam binder <$> go rest body
        (TyFun _ _ argument rest, _)
          | isRecursive || waits expr -> do
              name <- freshName (Name "x" SortValue (OriginLocal (Unique 0)))
              ExLam (Binder name argument) <$> go rest (ExApp (withoutCasts expr) (ExVar name))
        (_, ExCast (ExLam {}) _) -> pure expr
        _
          | isRecursive, Just (coercion, state) <- actionType (types known) ty -> do
              name <- freshName (Name "state" SortValue (OriginLocal (Unique 0)))
              pure (ExCast (ExLam (Binder name state) (ExApp (ExCast expr coercion) (ExVar name))) (CoSym coercion))
          | otherwise -> pure expr
    withoutCasts expr = case expr of
      ExCast body _ -> withoutCasts body
      _ -> expr
    -- A known function that has too few arguments.
    waits expr =
      case castedSpine expr of
        (ExVar name, arguments)
          | Just signature <- Map.lookup name (demands known) ->
              let given = [argument | Right argument <- arguments]
               in length given < signatureArity signature && all isValue given
        _ -> False

-- | The coercion from an action of the @ST@ monad to its function, and the type
-- of the state.
actionType :: TypeEnv -> Type -> Maybe (Coercion, Type)
actionType env ty =
  listToMaybe
    [ (CoAxiom (axiomName axiom) arguments, state)
    | axiom <- Map.elems (teAxioms env),
      Just (arguments, TyFun _ _ state@(TyApp (TyCon token) _) _) <- [matchRepresentationalAxiom env axiom ty],
      nameText token == "State#"
    ]

reduce :: Facts -> TypeEnv -> Expr -> Fresh Expr
reduce known = go
  where
    go env expr =
      case expr of
        ExVar {} -> spine env expr []
        ExApp {} -> application env expr
        ExTyApp {} -> application env expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
        ExLam binder body -> ExLam binder <$> go (extendBinder env binder) body
        ExTyLam binder body -> ExTyLam binder <$> go (extendBinder env binder) body
        ExLet (Bind binder rhs) body -> do
          rhs' <- go env rhs
          let named = binderName binder
              count = occurrences named body
          if count == 0
            then go env body
            else
              if isAtom rhs' || (count == 1 && (isScrutinee named body || (givesAction env (binderType binder) && isCalled named body && (isValue rhs' || not (underLambda named body))) || not (isValue rhs') && not (underLambda named body) && not (forces named body)))
                then substitute noSubstitution {valuesOf = Map.singleton named rhs'} body >>= go env
                else ExLet (Bind binder rhs') <$> go (extendBinder env binder) body
        ExRec binds body -> do
          let inner = extendBinders env (map bindBinder binds)
          rights <- mapM (go inner . bindRhs) binds
          ExRec (zipWith (Bind . bindBinder) binds rights) <$> go inner body
        ExCase scrutinee binder alternatives -> do
          scrutinee' <- go env scrutinee
          case knownConstructor known scrutinee' of
            Just found -> do
              (con, arguments) <- found
              case select con alternatives of
                Just alt
                  | length (altBinders alt) == length arguments || null (altBinders alt),
                    all isReference arguments || null (altBinders alt) -> do
                      let fields = Map.fromList (zip (map binderName (altBinders alt)) arguments)
                          whole = maybe Map.empty (\named -> Map.singleton (binderName named) scrutinee') binder
                      substitute noSubstitution {valuesOf = fields <> whole} (altRhs alt) >>= go env
                _ -> branches env scrutinee' binder alternatives
            Nothing -> branches env scrutinee' binder alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> go env scrutinee
        ExCast body coercion -> do
          body' <- go env body
          opened <- openDictionary coercion body'
          case opened of
            Just inner -> go env inner
            Nothing -> pure (cancel body' coercion)
        ExForeignCall call types' arguments
          | nameText (foreignCallName call) == "raise#", Just ty <- exprType env expr -> pure (raise (raiseName known) ty)
          | otherwise -> ExForeignCall call types' <$> mapM (go env) arguments
    -- An action, or a function that gives an action.
    givesAction env ty =
      case viewFun env ty of
        Just (_, _, _, result) -> givesAction env result
        Nothing -> isJust (actionType env ty)
    -- An expression that the program evaluates at one place can move there.
    forces name body =
      case demand (demands known) body of
        Diverges -> False
        Forces names -> name `Set.member` names
    branches env scrutinee binder alternatives = do
      let inner = maybe env (extendBinder env) binder
      ExCase scrutinee binder <$> mapM (\alt -> (\rhs -> alt {altRhs = rhs}) <$> go (extendBinders inner (altTypeBinders alt <> altBinders alt)) (altRhs alt)) alternatives
    application env expr = do
      let (function, arguments) = collectSpine expr
      arguments' <- mapM (either (pure . Left) (fmap Right . go env)) arguments
      function' <- case function of
        ExVar {} -> pure function
        _ -> go env function
      spine env function' arguments'
    spine env function arguments =
      case function of
        ExApp {} -> let (inner, before) = collectSpine function in spine env inner (before <> arguments)
        ExTyApp {} -> let (inner, before) = collectSpine function in spine env inner (before <> arguments)
        ExLam {} | not (null arguments) -> beta env function arguments
        ExTyLam {} | not (null arguments) -> beta env function arguments
        ExLet bind body | not (null arguments) -> ExLet bind <$> spine (extendBinder env (bindBinder bind)) body arguments
        ExCase scrutinee binder alternatives
          | not (null arguments),
            all (either (const True) isAtom) arguments ->
              branches env scrutinee binder (fmap (\alt -> alt {altRhs = applyArgs (altRhs alt) arguments}) alternatives)
        ExCast (ExLet bind body) coercion | not (null arguments) -> ExLet bind <$> spine (extendBinder env (bindBinder bind)) (cancel body coercion) arguments
        ExCast (ExCase scrutinee binder alternatives) coercion
          | not (null arguments),
            all (either (const True) isAtom) arguments ->
              branches env scrutinee binder (fmap (\alt -> alt {altRhs = applyArgs (cancel (altRhs alt) coercion) arguments}) alternatives)
        ExVar name
          | Just signature <- Map.lookup name (demands known),
            signatureDiverges signature,
            length [() | Right _ <- arguments] >= signatureArity signature,
            Just ty <- exprType env (applyArgs function arguments) ->
              pure (raise (raiseName known) ty)
          | Just body <- Map.lookup name (bodies known),
            name `Set.notMember` recursive known,
            copies name body arguments -> do
              body' <- instantiate noSubstitution body
              beta env body' arguments
        _ -> pure (applyArgs function arguments)
    -- Apply a function that has new names for all its binders.
    beta env function arguments =
      case (function, arguments) of
        (ExTyLam binder body, Left ty : rest) -> do
          body' <- substitute noSubstitution {typesOf = Map.singleton (binderName binder) ty} body
          beta env body' rest
        (ExLam binder body, Right argument : rest)
          | isAtom argument || occurrences (binderName binder) body == 0 -> do
              body' <- substitute noSubstitution {valuesOf = Map.singleton (binderName binder) argument} body
              beta env body' rest
          | otherwise -> ExLet (Bind binder argument) <$> beta (extendBinder env binder) body rest
        (_, []) -> go env function
        _ -> do
          function' <- go env function
          case function' of
            ExLam {} -> beta env function' arguments
            ExTyLam {} -> beta env function' arguments
            _ -> spine env function' arguments
    copies name body arguments =
      saturated && (isSelection || isDefault || isCall inner || (size <= 6 && not (isCase inner)) || (size <= 60 && early))
      where
        (parameters, inner) = valueParameters body
        saturated = prefixLength body > 0 && prefixLength body <= length arguments
        size = sizeOf inner
        -- The function only calls another function.
        isCall body' =
          case collectSpine body' of
            (ExVar callee, given@(_ : _)) -> nameSort callee /= SortDataConstructor && all (either (const True) isAtom) given
            _ -> False
        -- The default method of a class, for a known instance.
        isDefault = "$dm" `T.isPrefixOf` nameText name && any isKnown valueArguments
        valueArguments = [argument | Right argument <- arguments]
        strict = maybe (repeat True) signatureStrict (Map.lookup name (demands known))
        -- The call evaluates an argument that the function can ignore.
        early = or [not isStrict && not (isValue argument) | (isStrict, argument) <- zip strict valueArguments]
        -- The function selects a field of a known dictionary.
        isSelection =
          case inner of
            ExCase (ExVar field) _ _ -> selects field
            ExCast (ExVar field) (CoAxiom axiom _) | isDictionary axiom -> selects field
            _ -> False
        isCase body' = case body' of
          ExCase {} -> True
          _ -> False
        selects field =
          or
            [ isDictionaryType (binderType binder) && isKnown argument
            | (binder, argument) <- zip parameters valueArguments,
              binderName binder == field
            ]
        isKnown argument =
          case collectSpine argument of
            (ExVar global, _) -> Map.member global (bodies known)
            _ -> False
    -- The dictionary of a class with one method is the method.
    openDictionary coercion body =
      case (coercion, collectSpine body) of
        (CoAxiom axiom _, (ExVar global, arguments))
          | isDictionary axiom,
            Just definition <- Map.lookup global (bodies known),
            prefixLength definition <= length arguments -> do
              definition' <- instantiate noSubstitution definition
              opened <- unwrap definition' arguments
              pure $ case opened of
                Just (ExCast inner (CoSym (CoAxiom other _))) | other == axiom -> Just inner
                _ -> Nothing
        _ -> pure Nothing
    cancel body coercion =
      case (body, coercion) of
        (ExCast inner (CoSym (CoAxiom one _)), CoAxiom other _) | one == other -> inner
        (ExCast inner (CoAxiom one _), CoSym (CoAxiom other _)) | one == other -> inner
        _ -> ExCast body coercion

-- | The number of leading binders.
prefixLength :: Expr -> Int
prefixLength expr =
  case expr of
    ExLam _ body -> 1 + prefixLength body
    ExTyLam _ body -> 1 + prefixLength body
    _ -> 0

-- | Apply a function to arguments that a copy cannot make more costly.
unwrap :: Expr -> [Arg] -> Fresh (Maybe Expr)
unwrap function arguments =
  case (function, arguments) of
    (ExTyLam binder body, Left ty : rest) -> do
      body' <- substitute noSubstitution {typesOf = Map.singleton (binderName binder) ty} body
      unwrap body' rest
    (ExLam binder body, Right argument : rest)
      | isReference argument -> do
          body' <- substitute noSubstitution {valuesOf = Map.singleton (binderName binder) argument} body
          unwrap body' rest
    (_, []) -> pure (Just function)
    _ -> pure Nothing

-- | The constructor and the fields of a known dictionary or a known constant.
knownConstructor :: Facts -> Expr -> Maybe (Fresh (Name, [Expr]))
knownConstructor known = go (8 :: Int)
  where
    go steps expr =
      case collectSpine expr of
        (ExVar name, arguments)
          | nameSort name == SortDataConstructor -> Just (pure (name, [argument | Right argument <- arguments]))
          | Just con <- constructorOf steps name,
            Just body <- Map.lookup name (bodies known),
            prefixLength body == length arguments,
            isDictionary con || null arguments,
            all (either (const True) isReference) arguments ->
              Just $ do
                body' <- instantiate noSubstitution body
                opened <- unwrap body' arguments
                fromMaybe (pure (con, [])) (opened >>= go (steps - 1))
        _ -> Nothing
    -- The constructor that the body of a value gives.
    constructorOf steps name = do
      body <- Map.lookup name (bodies known)
      case collectSpine (snd (valueParameters body)) of
        (ExVar next, arguments)
          | nameSort next == SortDataConstructor -> Just next
          | steps > 0,
            Just callee <- Map.lookup next (bodies known),
            prefixLength callee == length arguments ->
              constructorOf (steps - 1) next
        _ -> Nothing

select :: Name -> NonEmpty Alt -> Maybe Alt
select con alternatives =
  case [alt | alt <- toList alternatives, matches (altCon alt)] of
    alt : _ -> Just alt
    [] -> Nothing
  where
    matches altCon' =
      case altCon' of
        AltData name -> name == con
        AltDefault -> True
        AltLit {} -> False

isDictionaryType :: Type -> Bool
isDictionaryType ty =
  case ty of
    TyCon name -> isDictionary name
    TyApp function _ -> isDictionaryType function
    _ -> False

-- | An expression that a copy does not make more costly.
isAtom :: Expr -> Bool
isAtom expr =
  case expr of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExTyApp function _ -> isAtom function
    ExCast body _ -> isAtom body
    _ -> isDictionaryReference expr

-- | A name with its type arguments and its dictionaries.
isReference :: Expr -> Bool
isReference expr =
  case expr of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExTyApp function _ -> isReference function
    ExApp function argument -> isReference function && isReference argument
    ExCast body _ -> isReference body
    ExTyLam _ body -> isReference body
    _ -> False

isDictionaryReference :: Expr -> Bool
isDictionaryReference expr =
  case collectSpine expr of
    (ExVar name, arguments) -> ("$fx" `T.isPrefixOf` nameText name || "$f" `T.isPrefixOf` nameText name && not ("$c" `T.isInfixOf` nameText name)) && all (either (const True) isAtom) arguments
    _ -> False

-- | An expression whose evaluation does nothing and cannot fail.
isValue :: Expr -> Bool
isValue expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isValue body
    ExCast body _ -> isValue body
    _ | isAtom expr -> True
    _ ->
      case collectSpine expr of
        (ExVar con, arguments) | nameSort con == SortDataConstructor -> all (either (const True) isValue) arguments
        _ -> False

-- | Whether an expression first evaluates the variable and selects an alternative.
isScrutinee :: Name -> Expr -> Bool
isScrutinee name expr =
  case expr of
    ExCase (ExVar scrutinee) _ _ -> scrutinee == name
    _ -> False

-- | Whether an expression calls the variable.
isCalled :: Name -> Expr -> Bool
isCalled name expr =
  case castedSpine expr of
    (ExVar function, _ : _) | function == name -> True
    _ -> any (isCalled name) (children expr)

-- | Whether a name occurs in a function. The program can then evaluate the name
-- more than one time.
underLambda :: Name -> Expr -> Bool
underLambda name expr =
  case expr of
    ExLam _ body -> occurrences name body > 0
    ExRec binds body -> any ((> 0) . occurrences name . bindRhs) binds || underLambda name body
    _ -> any (underLambda name) (children expr)

occurrences :: Name -> Expr -> Int
occurrences name expr =
  case expr of
    ExVar other | other == name -> 1
    ExCast body coercion -> occurrences name body + (if mentions coercion then 1 else 0)
    ExCoercion coercion | mentions coercion -> 1
    _ -> sum (map (occurrences name) (children expr))
  where
    mentions coercion = name `Set.member` freeLocals (ExCoercion coercion)

-- | Remove each dictionary field that no pattern reads.
dropFields :: Program -> Program
dropFields program
  | Map.null dropped = program
  | otherwise = program {programDecls = map decl (programDecls program)}
  where
    values = [valBody declaration | DeclVal declaration <- programDecls program]
    dictionaries =
      Map.fromList
        [ (conName con, valueArity (conType con))
        | DeclType declaration <- programDecls program,
          con <- typeCons declaration,
          isDictionary (conName con)
        ]
    read' = Map.unionsWith (<>) (map reads' values)
    reads' expr = Map.unionsWith (<>) (here expr : map reads' (children expr))
    here expr =
      case expr of
        ExCase _ _ alternatives ->
          Map.fromListWith
            (<>)
            [ (con, Set.fromList [index | (index, field) <- zip [0 :: Int ..] (altBinders alt), occurrences (binderName field) (altRhs alt) > 0])
            | alt <- toList alternatives,
              AltData con <- [altCon alt],
              Map.member con dictionaries
            ]
        _ -> Map.empty
    dropped = Map.filter (not . Set.null) (Map.mapWithKey (\con arity -> Set.fromList [0 .. arity - 1] `Set.difference` Map.findWithDefault Set.empty con read') dictionaries)
    decl one =
      case one of
        DeclVal declaration -> DeclVal declaration {valBody = expression (valBody declaration)}
        DeclType declaration -> DeclType declaration {typeCons = map constructor (typeCons declaration)}
        _ -> one
    constructor con =
      case Map.lookup (conName con) dropped of
        Just gone -> con {conType = dropArrows gone 0 (conType con), conStrictFields = mempty}
        Nothing -> con
    dropArrows gone index ty =
      case ty of
        TyForAll binder body -> TyForAll binder (dropArrows gone index body)
        TyFun r1 r2 argument result
          | index `Set.member` gone -> dropArrows gone (index + 1) result
          | otherwise -> TyFun r1 r2 argument (dropArrows gone (index + 1 :: Int) result)
        _ -> ty
    without gone list = [value | (index, value) <- zip [0 :: Int ..] list, index `Set.notMember` gone]
    expression expr =
      case expr of
        ExApp {} -> application expr
        ExTyApp {} -> application expr
        ExVar {} -> expr
        ExLit {} -> expr
        ExCoercion {} -> expr
        ExLam binder body -> ExLam binder (expression body)
        ExTyLam binder body -> ExTyLam binder (expression body)
        ExLet (Bind binder rhs) body -> ExLet (Bind binder (expression rhs)) (expression body)
        ExRec binds body -> ExRec [Bind binder (expression rhs) | Bind binder rhs <- binds] (expression body)
        ExCase scrutinee binder alternatives -> ExCase (expression scrutinee) binder (fmap alternative alternatives)
        ExAbsurd scrutinee ty -> ExAbsurd (expression scrutinee) ty
        ExCast body coercion -> ExCast (expression body) coercion
        ExForeignCall call types' arguments -> ExForeignCall call types' (map expression arguments)
    alternative alt =
      case altCon alt of
        AltData con | Just gone <- Map.lookup con dropped -> alt {altBinders = without gone (altBinders alt), altRhs = expression (altRhs alt)}
        _ -> alt {altRhs = expression (altRhs alt)}
    application expr =
      let (function, arguments) = collectSpine expr
          arguments' = map (fmap expression) arguments
       in case function of
            ExVar con
              | Just gone <- Map.lookup con dropped ->
                  applyArgs function ([argument | argument@(Left _) <- arguments'] <> map Right (without gone [argument | Right argument <- arguments']))
            ExVar {} -> applyArgs function arguments'
            _ -> applyArgs (expression function) arguments'

valueArity :: Type -> Int
valueArity ty =
  case ty of
    TyForAll _ body -> valueArity body
    TyFun _ _ _ result -> 1 + valueArity result
    _ -> 0

-- | Keep the declarations that the roots reach. A type keeps all its
-- constructors. The program has no other body for an external name.
reach :: Set Name -> [Name] -> Program -> Program
reach external roots program = program {programDecls = filter keep (programDecls program)}
  where
    keep decl =
      case decl of
        DeclType declaration -> typeName declaration `Set.member` reachable
        DeclSynonym declaration -> synName declaration `Set.member` reachable
        DeclAxiom declaration -> axiomName declaration `Set.member` reachable
        DeclVal declaration -> valName declaration `Set.member` reachable && valName declaration `Set.notMember` external
        DeclRule {} -> False
    reachable = close Set.empty roots
    close visited pending =
      case pending of
        [] -> visited
        name : rest
          | Set.member name visited -> close visited rest
          | otherwise -> close (Set.insert name visited) (Set.toList (Map.findWithDefault Set.empty name references) <> rest)
    references = Map.fromListWith (<>) (concatMap entries (programDecls program))
    entries decl =
      case decl of
        DeclType declaration ->
          (typeName declaration, foldMap (typeReferences . binderType) (typeBinders declaration) <> foldMap (typeReferences . conType) (typeCons declaration))
            : [(conName con, Set.singleton (typeName declaration)) | con <- typeCons declaration]
        DeclSynonym declaration -> [(synName declaration, foldMap (typeReferences . binderType) (synBinders declaration) <> typeReferences (synBody declaration))]
        DeclAxiom declaration ->
          (axiomName declaration, axiomReferences declaration)
            : [(headName, Set.singleton (axiomName declaration)) | Just headName <- [typeHead (axiomLeft declaration)]]
        DeclVal declaration
          | valName declaration `Set.member` external -> [(valName declaration, typeReferences (valType declaration))]
          | otherwise -> [(valName declaration, declReferences decl)]
        DeclRule {} -> []
