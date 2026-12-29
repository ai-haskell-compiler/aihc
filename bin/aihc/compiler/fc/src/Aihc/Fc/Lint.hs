{-# LANGUAGE OverloadedStrings #-}

-- | Type-check System FC terms and types. Kinds are types.
module Aihc.Fc.Lint
  ( lintProgram,
    lintType,
    lintExpr,
    loadScopeClosure,
    ModuleLoader,
    storeModuleLoader,
    LintError (..),
  )
where

import Aihc.Fc.Binary (programFileName, readProgramFile)
import Aihc.Fc.Imports (unusedImports)
import Aihc.Fc.Name
import Aihc.Fc.Origins (programOrigins)
import Aihc.Fc.Size (isLiftedType, liftedCoercionOperand)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf hiding (coercionEndpoints)
import Aihc.Fc.Wired
import Aihc.Resolve (PackageId (..), packageIdText)
import Control.Monad (foldM, unless, when)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe, mapMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.FilePath ((</>))

data LintError
  = UnboundName !Name
  | TypeMismatch !String !Type !Type
  | KindMismatch !String !Type !Type
  | -- | A term binder whose type has no fixed runtime representation: the
    -- representation is the named type variable. The code generator has to
    -- place every bound value, so it needs the layout. A function's result
    -- carries no such rule; a function whose every exit is a tail call
    -- never places its result.
    RepresentationPolymorphicBinder !Name !Name
  | -- | A binder that binds a name again. The string names the
    -- declaration that holds the binder.
    ShadowedBinder !String !Name
  | -- | A strict field of the named constructor, at the zero-based
    -- position, gets a lifted value that is not known to be in weak-head
    -- normal form. Each construction must evaluate a strict field first.
    -- The string names the declaration that holds the construction.
    UnevaluatedStrictField !String !Name !Int
  | UnusedImport !Name
  | LintFailure !String
  deriving (Eq, Show)

type ModuleLoader = PackageId -> Text -> IO (Maybe Program)

lintProgram :: PackageId -> Program -> [LintError]
lintProgram primPackage program =
  let typeEnv = typeEnvFromProgram primPackage program
      -- The module does not have the body of an imported value, so the
      -- lint cannot know if it is a thunk. A pass can know this from the
      -- body that the interface gave, and the strip of the interfaces
      -- removes that body. Thus a strict field can take an imported value.
      imported = Set.filter ((== SortValue) . nameSort) (Map.keysSet (importHeaders (programImports program)))
      env = typeEnv {teEvaluated = topLevelValues typeEnv program `Set.union` imported}
   in map UnusedImport (unusedImports program)
        <> lintImportDeclarations env (programImports program)
        <> concatMap (lintDeclHeaders env) (programDecls program)
        <> concatMap (lintDeclBodies env) (programDecls program)

-- | The values of a program whose body is in weak-head normal form. A
-- value that is a function or a constructor application is never a thunk.
-- | The top-level values that are in weak-head normal form. A value whose
-- body names another top-level value is not one: GRIN lowers it to a
-- thunk that evaluates to the other value.
topLevelValues :: TypeEnv -> Program -> Set Name
topLevelValues env program =
  Set.fromList
    [ valName declaration
    | DeclVal declaration <- programDecls program,
      isValueExpr env (valBody declaration)
    ]

-- | Whether an expression is in weak-head normal form, as far as its
-- syntax and the evaluated binders in scope show it. The expression is
-- an argument: a constructor application there is built at that point,
-- so it is a value after the work of its unlifted fields.
isValueExpr :: TypeEnv -> Expr -> Bool
isValueExpr = valueExpr False

-- | Whether a lazy binding of an expression gives a variable that holds
-- a value. A constructor builds an unlifted field at once. An unlifted
-- field that does work thus makes the application a computation, and a
-- lazy let binds it as a thunk. An argument whose type is not known
-- counts as unlifted.
isBoundValue :: TypeEnv -> Expr -> Bool
isBoundValue = valueExpr True

valueExpr :: Bool -> TypeEnv -> Expr -> Bool
valueExpr bound env expr =
  case expr of
    ExLit {} -> True
    ExCoercion {} -> True
    ExVar name ->
      nameSort name == SortDataConstructor
        || Set.member name (teEvaluated env)
        || maybe False (not . isLiftedType env) (either (const Nothing) Just (lookupTerm env name))
    ExLam {} -> True
    ExTyLam _ body -> valueExpr bound env body
    ExTyApp body _ -> valueExpr bound env body
    ExCast body _ -> valueExpr bound env body
    ExPack _ _ payload -> valueExpr bound env payload
    ExLet _ body -> valueExpr bound env body
    ExUnpack _ _ _ body -> valueExpr bound env body
    ExRec _ body -> valueExpr bound env body
    ExApp {} ->
      case applicationHead expr of
        ExVar name -> nameSort name == SortDataConstructor && (not bound || all ready (valueArguments expr))
        _ -> False
    ExForeignCall {} -> maybe False (valueExpr bound env) (liftedCoercionOperand expr)
    _ -> False
  where
    ready argument = isAtom argument || maybe False (isLiftedType env) (exprType env argument)
    isAtom argument =
      case argument of
        ExVar {} -> True
        ExLit {} -> True
        ExCoercion {} -> True
        ExCast inner _ -> isAtom inner
        ExPack _ _ inner -> isAtom inner
        ExTyApp inner _ -> isAtom inner
        _ -> False

-- | The value arguments of an application spine.
valueArguments :: Expr -> [Expr]
valueArguments expr =
  case expr of
    ExApp function argument -> argument : valueArguments function
    ExTyApp function _ -> valueArguments function
    _ -> []

-- | The head of an application spine.
applicationHead :: Expr -> Expr
applicationHead expr =
  case expr of
    ExApp function _ -> applicationHead function
    ExTyApp function _ -> applicationHead function
    _ -> expr

-- | The number of value arguments in an application spine.
valueArgumentCount :: Expr -> Int
valueArgumentCount expr =
  case expr of
    ExApp function _ -> 1 + valueArgumentCount function
    ExTyApp function _ -> valueArgumentCount function
    _ -> 0

-- | Mark binders as evaluated.
evaluated :: [Name] -> TypeEnv -> TypeEnv
evaluated names env = env {teEvaluated = foldr Set.insert (teEvaluated env) names}

-- | Check the argument of an application whose head is a constructor
-- with strict fields: a lifted strict field must get a value.
checkStrictField :: TypeEnv -> Expr -> Type -> Expr -> Either LintError ()
checkStrictField env function expected argument =
  case applicationHead function of
    ExVar name
      | let strict = MonoidMap.get name (teConStrictFields env),
        let position = valueArgumentCount function,
        position `IntSet.member` strict,
        isLiftedType env expected,
        not (isValueExpr env argument) ->
          Left (UnevaluatedStrictField (take 600 (show argument)) name position)
    _ -> Right ()

loadScopeClosure :: ModuleLoader -> [Program] -> IO [Program]
loadScopeClosure loader seeds = do
  resolved <- go Map.empty (concatMap scopeKeys seeds)
  pure (List.nub (seeds <> catMaybes (Map.elems resolved)))
  where
    go resolved [] = pure resolved
    go resolved (key : rest)
      | Map.member key resolved = go resolved rest
      | otherwise = do
          loaded <- uncurry loader key
          case loaded of
            Nothing -> go (Map.insert key Nothing resolved) rest
            Just program ->
              go (Map.insert key (Just program) resolved) (rest <> scopeKeys program)

storeModuleLoader :: FilePath -> ModuleLoader
storeModuleLoader storeRoot package moduleName = do
  let path = storeRoot </> T.unpack (packageIdText package) </> moduleDirectoryText moduleName </> programFileName
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      loaded <- readProgramFile path
      case loaded of
        Left message -> fail ("Invalid core file " <> T.unpack message)
        Right program -> pure (Just program)

moduleDirectoryText :: Text -> FilePath
moduleDirectoryText name =
  List.foldl' (</>) "" (map T.unpack (T.splitOn "." name))

scopeKeys :: Program -> [(PackageId, Text)]
scopeKeys = Set.toList . programOrigins

lintImportDeclarations :: TypeEnv -> Imports -> [LintError]
lintImportDeclarations env imports =
  concatMap (eitherToList . lintType env) (Map.elems (importHeaders imports))
    <> concatMap (eitherToList . lintType env) (Map.elems (importSynonyms imports))
    <> concatMap (lintAxiomDecl env) (Map.elems (importAxioms imports))
    <> concatMap (eitherToList . lintType env) (Map.elems (importBinders imports))

lintDeclHeaders :: TypeEnv -> Decl -> [LintError]
lintDeclHeaders env decl =
  case decl of
    DeclType declaration -> lintTypeDecl env declaration
    DeclSynonym declaration -> lintSynonymDecl env declaration
    DeclAxiom declaration -> lintAxiomDecl env declaration
    DeclVal declaration -> eitherToList (lintType env (valType declaration))
    DeclRule declaration ->
      case ruleEnv env declaration of
        Left err -> [err]
        Right env' -> eitherToList (lintType env' (ruleType declaration))

-- | The environment of a rule's sides: the rule's binders over the program.
ruleEnv :: TypeEnv -> RuleDecl -> Either LintError TypeEnv
ruleEnv env declaration =
  foldM bindLocal env (ruleTypeBinders declaration <> ruleBinders declaration)

lintForeignImportDependency :: TypeEnv -> ForeignImportDependency -> [LintError]
lintForeignImportDependency env dependency =
  case dependency of
    ForeignAxiom name -> [UnboundName name | Map.notMember name (teAxioms env)]
    ForeignConstructor name -> [UnboundName name | Map.notMember name (teHeaders env)]

lintDeclBodies :: TypeEnv -> Decl -> [LintError]
lintDeclBodies env decl =
  case decl of
    DeclVal declaration ->
      map
        (addDeclarationContext (valName declaration))
        (eitherToList (checkExpr env "val body" (valType declaration) (valBody declaration)))
    DeclRule declaration ->
      case ruleEnv env declaration of
        Left _ -> []
        Right env' ->
          let context side = T.unpack (ruleName declaration) <> ": rule " <> side
           in eitherToList (checkExpr env' (context "left-hand side") (ruleType declaration) (ruleLhs declaration))
                <> eitherToList (checkExpr env' (context "right-hand side") (ruleType declaration) (ruleRhs declaration))
    _ -> []

addDeclarationContext :: Name -> LintError -> LintError
addDeclarationContext name lintError =
  let contextPrefix context = T.unpack (nameText name) <> ": " <> context
   in case lintError of
        TypeMismatch context expected actual -> TypeMismatch (contextPrefix context) expected actual
        KindMismatch context expected actual -> KindMismatch (contextPrefix context) expected actual
        LintFailure message -> LintFailure (contextPrefix message)
        UnevaluatedStrictField context con position -> UnevaluatedStrictField (contextPrefix context) con position
        ShadowedBinder context name' -> ShadowedBinder (contextPrefix context) name'
        other -> other

lintTypeDecl :: TypeEnv -> TypeDecl -> [LintError]
lintTypeDecl env declaration =
  case foldM bindLocal env (typeBinders declaration) of
    Left err -> [err]
    Right binderEnv ->
      eitherToList (lintType binderEnv (typeResult declaration))
        <> concatMap (eitherToList . lintType env . conType) (typeCons declaration)
        <> [LintFailure ("type family " <> T.unpack (nameText (typeName declaration)) <> " has a constructor") | typeIsFamily declaration, not (null (typeCons declaration))]

lintSynonymDecl :: TypeEnv -> SynonymDecl -> [LintError]
lintSynonymDecl env declaration =
  case foldM bindLocal env (synBinders declaration) of
    Left err -> [err]
    Right binderEnv ->
      case (lintType binderEnv (synResult declaration), lintType binderEnv (synBody declaration)) of
        (Left err, _) -> [err]
        (_, Left err) -> [err]
        (Right {}, Right bodyKind) ->
          [KindMismatch "synonym body" (synResult declaration) bodyKind | not (kindsEqual binderEnv (synResult declaration) bodyKind)]

lintAxiomDecl :: TypeEnv -> AxiomDecl -> [LintError]
lintAxiomDecl env declaration =
  case foldM bindLocal env (axiomBinders declaration) of
    Left err -> [err]
    Right binderEnv ->
      case (lintType binderEnv (axiomLeft declaration), lintType binderEnv (axiomRight declaration)) of
        (Left err, _) -> [err]
        (_, Left err) -> [err]
        (Right leftKind, Right rightKind) ->
          -- The two sides are compared as kinds: a type family such as
          -- @Rep a :: Type -> Type@ has a FUN kind, while the partially
          -- applied constructor on the right takes its kind from a header
          -- that binds every parameter with a forall. The two spell the
          -- same non-dependent kind function.
          [KindMismatch "axiom sides" leftKind rightKind | not (kindsEqual binderEnv leftKind rightKind)]
            <> [LintFailure (T.unpack (nameText (axiomName declaration)) <> ": the left side of a nominal axiom is not a saturated type family application") | axiomRole declaration == Nominal, not (isEquationSide (axiomLeft declaration))]
  where
    -- A nominal axiom is an equation of a type family. Without the mark,
    -- the lint would take the family as an injective type constructor.
    isEquationSide left =
      case typeHead left of
        Just name -> Map.lookup name (teFamilies env) == Just (length (typeArguments left))
        Nothing -> False

bindLocal :: TypeEnv -> Binder -> Either LintError TypeEnv
bindLocal env binder = do
  let name = binderName binder
  when (Map.member name (teBinders env)) (Left (ShadowedBinder "" name))
  bindTypeLocal env binder

-- | Bind the binder of a forall in a type. The binder can bind a name that
-- an enclosing binder of the program also binds. The lint makes types from
-- the declarations, for example the right side of a newtype axiom, and
-- their binders do not know the local scope. Type substitution renames a
-- binder that the replacement would capture, so the inner binder is safe.
bindTypeLocal :: TypeEnv -> Binder -> Either LintError TypeEnv
bindTypeLocal env binder = do
  _ <- lintType env (binderType binder)
  let name = binderName binder
  case repOf env (binderType binder) of
    Just (TyVar representation) -> Left (RepresentationPolymorphicBinder name representation)
    _ -> pure ()
  when (Map.member name (teHeaders env)) (Left (ShadowedBinder "" name))
  pure (extendBinder env binder)

lintType :: TypeEnv -> Type -> Either LintError Type
lintType env ty =
  case ty of
    TyVar name ->
      case lookupBinderType env name of
        Nothing -> Left (UnboundName name)
        Just kind -> Right kind
    TyCon name ->
      case lookupTypeHeader env name of
        Nothing -> Left (UnboundName name)
        Just kind -> Right kind
    -- A literal's kind is the type constructor it names, which must be
    -- declared like any other.
    TyLit kindName _
      | Nothing <- lookupHeaderType env kindName -> Left (UnboundName kindName)
      | otherwise -> Right (TyCon kindName)
    TyApp function argument -> do
      functionKind <- lintType env function
      argumentKind <- lintType env argument
      applyKind env function functionKind argument argumentKind
    TyFun r1 r2 argument result -> lintFun env r1 r2 argument result
    TyForAll binder body -> do
      binderEnv <- bindTypeLocal env binder
      lintType binderEnv body
    -- An existential type has the kind of its body. The binder is not in
    -- scope outside the type, thus that kind cannot name it.
    TyExists binder body -> do
      binderEnv <- bindTypeLocal env binder
      bodyKind <- lintType binderEnv body
      when (typeUsesName (binderName binder) bodyKind) (Left (LintFailure ("the kind of an existential type names its binder: " <> show (binderName binder))))
      Right bodyKind
    TyEq left right -> do
      -- Equality evidence can relate types with different kinds.
      _ <- lintType env left
      _ <- lintType env right
      Right (typeAppRep env (equalityRep (tePrimPackage env)))

lintFun :: TypeEnv -> Type -> Type -> Type -> Type -> Either LintError Type
lintFun env r1 r2 argument result = do
  r1Kind <- lintType env r1
  r2Kind <- lintType env r2
  argumentKind <- lintType env argument
  resultKind <- lintType env result
  let runtimeRep = runtimeRepKind env
      typeKind = typeKindType env
  unless (typesEqual env r1Kind runtimeRep) (Left (KindMismatch "FUN r1" runtimeRep r1Kind))
  unless (typesEqual env r2Kind runtimeRep) (Left (KindMismatch "FUN r2" runtimeRep r2Kind))
  -- Local nominal evidence can refine the kinds of the argument and the
  -- result, as in a type application.
  unless (kindsEqual env (typeAppRep env r1) argumentKind) (Left (KindMismatch "FUN argument" (typeAppRep env r1) argumentKind))
  unless (kindsEqual env (typeAppRep env r2) resultKind) (Left (KindMismatch "FUN result" (typeAppRep env r2) resultKind))
  Right typeKind

applyKind :: TypeEnv -> Type -> Type -> Type -> Type -> Either LintError Type
applyKind env function functionKind argument argumentKind =
  case viewForAll env functionKind of
    Just (binder, body) -> do
      unless (kindsCompatible env function (binderType binder) argumentKind) (Left (KindMismatch "type application argument" (binderType binder) argumentKind))
      Right (substType (binderName binder) argument body)
    Nothing ->
      case viewFun env functionKind of
        Just (_, _, expected, result) -> do
          unless (kindsCompatible env function expected argumentKind) (Left (KindMismatch "type application argument" expected argumentKind))
          Right result
        Nothing
          | refined /= functionKind -> applyKind env function refined argument argumentKind
          | otherwise -> Left (LintFailure ("type application to a type that is not a pi-type or FUN: " <> show functionKind))
  where
    refined = refineKind env functionKind

kindsCompatible :: TypeEnv -> Type -> Type -> Type -> Bool
kindsCompatible env function expected actual =
  kindsEqual env expected actual
    || (isTYPEName env function && isTypeKind env expected && isRuntimeRepKind env actual)

isTYPEName :: TypeEnv -> Type -> Bool
isTYPEName env ty =
  case ty of
    TyCon name -> name == typeConstructor (tePrimPackage env)
    _ -> False

isTypeKind :: TypeEnv -> Type -> Bool
isTypeKind env = typesEqual env (typeKindType env)

isRuntimeRepKind :: TypeEnv -> Type -> Bool
isRuntimeRepKind env = typesEqual env (runtimeRepKind env)

typeKindType :: TypeEnv -> Type
typeKindType env = typeSynonym (tePrimPackage env)

runtimeRepKind :: TypeEnv -> Type
runtimeRepKind env = TyCon (runtimeRepConstructor (tePrimPackage env))

typeAppRep :: TypeEnv -> Type -> Type
typeAppRep env =
  TyApp (TyCon (typeConstructor (tePrimPackage env)))

checkExpr :: TypeEnv -> String -> Type -> Expr -> Either LintError ()
checkExpr env context expected expr =
  case expr of
    ExLit literal ty -> do
      unless (typesEqual env expected ty) (Left (TypeMismatch "literal type" expected ty))
      checkLiteral env ty literal
    ExLam binder body ->
      case viewFun env expected of
        Just (_, _, argument, result) -> do
          unless (typesEqual env argument (binderType binder)) (Left (TypeMismatch "lambda binder" argument (binderType binder)))
          binderEnv <- bindLocal env binder
          checkExpr binderEnv "lambda body" result body
        Nothing -> inferAndCompare
    ExTyLam binder body ->
      case viewForAll env expected of
        Just (expectedBinder, expectedBody) -> do
          unless (typesEqual env (binderType expectedBinder) (binderType binder)) (Left (KindMismatch "type lambda binder" (binderType expectedBinder) (binderType binder)))
          binderEnv <- bindLocal env binder
          let bodyType = substType (binderName expectedBinder) (TyVar (binderName binder)) expectedBody
          checkExpr binderEnv "type lambda body" bodyType body
        Nothing -> inferAndCompare
    ExLet binding body -> do
      bindEnv <- lintNonRecBind env binding
      checkExpr bindEnv context expected body
    ExRec bindings body -> do
      recEnv <- bindRecGroup env bindings
      mapM_ (lintRecRhs recEnv) bindings
      checkExpr recEnv context expected body
    ExCast body coercion -> do
      (source, target) <- coercionEndpoints env coercion
      unless (typesEqual env expected target) (Left (TypeMismatch "cast target" expected target))
      checkExpr env "cast source" source body
    ExApp function argument
      | ExLam binder _ <- function -> do
          r1 <- representationOf env (binderType binder)
          r2 <- representationOf env expected
          checkExpr env "application function" (TyFun r1 r2 (binderType binder) expected) function
          checkExpr env "application argument" (binderType binder) argument
    _ -> inferAndCompare
  where
    inferAndCompare = do
      actual <- lintExpr env expr
      unless (typesEqual env expected actual) (Left (TypeMismatch context expected actual))

checkLiteral :: TypeEnv -> Type -> Literal -> Either LintError ()
checkLiteral env expected literal = do
  let representation = literalRepresentation literal
  representationKind <- lintType env representation
  let expectedRepresentationKind = runtimeRepKind env
  unless (typesEqual env expectedRepresentationKind representationKind) (Left (KindMismatch "literal representation" expectedRepresentationKind representationKind))
  checkLiteralRepresentation literal
  expectedRepresentation <- representationOf env expected
  unless (typesEqual env expectedRepresentation representation) (Left (TypeMismatch "literal representation" expectedRepresentation representation))

literalRepresentation :: Literal -> Type
literalRepresentation literal =
  case literal of
    LitInt representation _ -> representation
    LitChar representation _ -> representation
    LitAddr representation _ -> representation

checkLiteralRepresentation :: Literal -> Either LintError ()
checkLiteralRepresentation literal =
  case literal of
    LitInt (TyCon name) _
      | nameText name `elem` integerRepresentations -> Right ()
    LitInt {} -> Left (LintFailure "integer literal has an invalid representation")
    LitChar (TyCon name) _
      | nameText name == "WordRep" -> Right ()
    LitChar {} -> Left (LintFailure "character literal has an invalid representation")
    LitAddr (TyCon name) _
      | nameText name == "AddrRep" -> Right ()
    LitAddr {} -> Left (LintFailure "address literal has an invalid representation")
  where
    integerRepresentations =
      [ "IntRep",
        "WordRep",
        "Int8Rep",
        "Int16Rep",
        "Int32Rep",
        "Int64Rep",
        "Word8Rep",
        "Word16Rep",
        "Word32Rep",
        "Word64Rep",
        "FloatRep",
        "DoubleRep"
      ]

lintExpr :: TypeEnv -> Expr -> Either LintError Type
lintExpr env expr =
  case expr of
    ExCoercion proof -> do
      lintNominalCoercion env proof
      (left, right) <- coercionEndpoints env proof
      let ty = TyEq left right
      _ <- lintType env ty
      Right ty
    ExVar name -> lookupTerm env name
    ExLit literal ty -> checkLiteral env ty literal >> pure ty
    ExApp function argument -> do
      functionType <- lintExpr env function
      case viewFun env functionType of
        Just (_, _, expected, result) -> do
          checkExpr env "application argument" expected argument
          checkStrictField env function expected argument
          Right result
        Nothing -> Left (LintFailure ("application to a non-FUN type: " <> show functionType))
    ExTyApp function argument -> do
      functionType <- lintExpr env function
      argumentKind <- lintType env argument
      case viewForAll env functionType of
        Just (binder, body) -> do
          unless (kindsCompatible env argument (binderType binder) argumentKind) (Left (KindMismatch "type application argument" (binderType binder) argumentKind))
          Right (substType (binderName binder) argument body)
        Nothing -> Left (LintFailure ("type application to a non-pi type: " <> show functionType))
    ExLam binder body -> do
      binderEnv <- bindLocal env binder
      bodyType <- lintExpr binderEnv body
      r1 <- representationOf binderEnv (binderType binder)
      r2 <- representationOf binderEnv bodyType
      Right (TyFun r1 r2 (binderType binder) bodyType)
    ExTyLam binder body -> do
      binderEnv <- bindLocal env binder
      bodyType <- lintExpr binderEnv body
      Right (TyForAll binder bodyType)
    ExLet bind body -> do
      bindEnv <- lintNonRecBind env bind
      lintExpr bindEnv body
    ExRec binds body -> do
      recEnv <- bindRecGroup env binds
      mapM_ (lintRecRhs recEnv) binds
      lintExpr recEnv body
    ExAbsurd scrutinee resultType -> do
      _ <- lintExpr env scrutinee
      _ <- representationOf env resultType
      Right resultType
    ExCase scrutinee binder alts -> lintCase env scrutinee binder alts
    ExCast body coercion -> do
      (source, target) <- coercionEndpoints env coercion
      checkExpr env "cast source" source body
      Right target
    -- The payload has the body type of the package type, with the witness
    -- for the binder.
    ExPack package witness payload -> do
      _ <- lintType env package
      witnessKind <- lintType env witness
      case viewExists env package of
        Just (binder, body) -> do
          unless (typesEqual env (binderType binder) witnessKind) (Left (KindMismatch "pack witness" (binderType binder) witnessKind))
          checkExpr env "pack payload" (substType (binderName binder) witness body) payload
          Right package
        Nothing -> Left (LintFailure ("pack to a type that is not an existential type: " <> show package))
    -- The value binder has the body type of the package type, with the
    -- type binder for the binder of the package type. The type binder is
    -- not free in the type of the body.
    ExUnpack typeBinder binder package body -> do
      packageType <- lintExpr env package
      unless (nameSort (binderName typeBinder) == SortTypeVariable) (Left (LintFailure ("unpack type binder has an invalid name sort: " <> show (binderName typeBinder))))
      case viewExists env packageType of
        Just (expectedBinder, expectedBody) -> do
          unless (typesEqual env (binderType expectedBinder) (binderType typeBinder)) (Left (KindMismatch "unpack type binder" (binderType expectedBinder) (binderType typeBinder)))
          typeEnv <- bindLocal env typeBinder
          let payloadType = substType (binderName expectedBinder) (TyVar (binderName typeBinder)) expectedBody
          unless (typesEqual typeEnv payloadType (binderType binder)) (Left (TypeMismatch "unpack value binder" payloadType (binderType binder)))
          -- An unpack is lazy, and a binding of an unlifted type is
          -- strict. Thus the value binder has a lifted type.
          unless (isLiftedType typeEnv (binderType binder)) (Left (LintFailure ("the value binder of an unpack has an unlifted type: " <> show (binderName binder))))
          bodyEnv <- bindLocal typeEnv binder
          bodyType <- lintExpr bodyEnv body
          -- The type of the body can name the type binder in the argument
          -- of a synonym or of a family that drops it. The reduced type is
          -- then the type outside the unpack.
          let escapes = typeUsesName (binderName typeBinder)
              reduced = reduceType bodyEnv bodyType
          if not (escapes bodyType)
            then Right bodyType
            else do
              when (escapes reduced) (Left (LintFailure ("the type binder of an unpack is free in the type of its body: " <> show (binderName typeBinder))))
              Right reduced
        Nothing -> Left (LintFailure ("unpack of a type that is not an existential type: " <> show packageType))
    ExForeignCall call types arguments -> lintForeignCall env call types arguments

-- | A foreign call instantiates every leading binder of the foreign type and
-- fills every arrow of the foreign type. Its result is the type after the
-- arrows.
lintForeignCall :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Either LintError Type
lintForeignCall env call types arguments = do
  -- The foreign type is closed, so its binders cannot shadow a local binder.
  _ <- lintType env {teBinders = Map.empty} (foreignCallType call)
  case concatMap (lintForeignImportDependency env) (foreignCallDependencies call) of
    [] -> Right ()
    problem : _ -> Left problem
  instantiated <- foldM applyTypeArgument (foreignCallType call) types
  when (isJust (viewForAll env instantiated)) (Left (LintFailure ("foreign call has too few type arguments: " <> show (foreignCallName call))))
  -- The declared type gives the arity. A type argument can be a function
  -- type, and the call does not take the arguments of that function.
  -- An export call takes only the exported value. Its type is the type of
  -- that value to the same type, and that type can be a function type.
  let arity
        | isExportCall call = 1
        | otherwise = length (foreignArgumentTypes env (foreignTypeBody env (foreignCallType call)))
  unless (length arguments == arity) (Left (LintFailure ("foreign call has " <> show (length arguments) <> " arguments for an arity of " <> show arity <> ": " <> show (foreignCallName call))))
  foldM applyValueArgument instantiated arguments
  where
    applyTypeArgument functionType argument = do
      argumentKind <- lintType env argument
      case viewForAll env functionType of
        Just (binder, body) -> do
          unless (kindsCompatible env argument (binderType binder) argumentKind) (Left (KindMismatch "foreign call type argument" (binderType binder) argumentKind))
          Right (substType (binderName binder) argument body)
        Nothing -> Left (LintFailure ("foreign call has too many type arguments: " <> show (foreignCallName call)))
    applyValueArgument functionType argument =
      case viewFun env functionType of
        Just (_, _, expected, result) -> do
          checkExpr env "foreign call argument" expected argument
          Right result
        Nothing -> Left (LintFailure ("foreign call has too many arguments: " <> show (foreignCallName call)))

lookupTerm :: TypeEnv -> Name -> Either LintError Type
lookupTerm env name =
  case lookupBinderType env name of
    Just ty -> Right ty
    Nothing ->
      case lookupHeaderType env name of
        Just ty -> Right ty
        Nothing -> Left (UnboundName name)

lintNonRecBind :: TypeEnv -> Bind -> Either LintError TypeEnv
lintNonRecBind env bind = do
  _ <- lintType env (binderType (bindBinder bind))
  checkExpr env "let binding" (binderType (bindBinder bind)) (bindRhs bind)
  bindEnv <- bindLocal env (bindBinder bind)
  let name = binderName (bindBinder bind)
      withFields = maybe bindEnv (\fields -> bindEnv {teKnownFields = Map.insert name fields (teKnownFields bindEnv)}) (constructorFieldValues env (bindRhs bind))
  pure (if isBoundValue env (bindRhs bind) then evaluated [name] withFields else withFields)

-- | The constructor of a constructor application and its value
-- arguments. A pass can read the fields of a known constructor again
-- with a case. The field binders of that case then hold the arguments,
-- and an argument that is a value stays one. See 'teKnownFields'.
constructorFieldValues :: TypeEnv -> Expr -> Maybe (Name, [Either Bool Name])
constructorFieldValues env = go []
  where
    go arguments expr =
      case expr of
        ExApp function argument -> go (field argument : arguments) function
        ExTyApp function _ -> go arguments function
        ExVar name | nameSort name == SortDataConstructor -> Just (name, arguments)
        _ -> Nothing
    field argument =
      case argument of
        ExVar name -> Right name
        _ -> Left (isValueExpr env argument)

-- | Bind a recursive group. A binder whose right-hand side is a value is
-- evaluated.
bindRecGroup :: TypeEnv -> [Bind] -> Either LintError TypeEnv
bindRecGroup env binds = do
  recEnv <- foldM bindLocal env (map bindBinder binds)
  pure (evaluated [binderName (bindBinder bind) | bind <- binds, isBoundValue recEnv (bindRhs bind)] recEnv)

lintRecRhs :: TypeEnv -> Bind -> Either LintError ()
lintRecRhs env bind = checkExpr env "rec binding" (binderType (bindBinder bind)) (bindRhs bind)

lintCase :: TypeEnv -> Expr -> Maybe Binder -> NE.NonEmpty Alt -> Either LintError Type
lintCase env scrutinee binder alts = do
  let known = listToMaybe (mapMaybe (`Map.lookup` teKnownFields env) (scrutineeVariable scrutinee))
  (scrutineeType, caseEnv) <- case binder of
    Nothing -> do
      ty <- lintExpr env scrutinee
      pure (ty, env)
    Just named -> do
      checkExpr env "case binder" (binderType named) scrutinee
      inner <- evaluated [binderName named] <$> bindLocal env named
      pure (binderType named, maybe inner (\fields -> inner {teKnownFields = Map.insert (binderName named) fields (teKnownFields inner)}) known)
  let inner = (evaluated (evaluatedVariable scrutinee) caseEnv) {teScrutineeNames = scrutineeVariable scrutinee <> maybe [] (pure . binderName) binder}
  (resultIndex, resultType) <- lintCaseResult env inner scrutineeType alts
  mapM_ (lintAlt inner scrutineeType (Just resultType) . snd) [indexed | indexed <- zip [0 :: Int ..] (NE.toList alts), fst indexed /= resultIndex]
  Right resultType

-- | The result type of a case and the index of the alternative that gives it.
-- The type of an alternative can be well-kinded only under the coercion
-- binders of that alternative. For example, a GADT alternative with the
-- given @t ~ 'Notification@ can have a type that mentions @Method
-- 'Notification@ where the kind needs @Method t@. That type is not a correct
-- result type outside the alternative. Thus, the result type is the type of
-- the first alternative that has a representation in the outer environment.
-- If no alternative has one, the error of the first alternative is the result.
--
-- The type of an alternative can also name an existential of the
-- alternative only in a family argument. After a match on @Some flv@ with
-- @flv :: FlavorRepr x@, a result can have the type @E (SRBase ('SRBV x
-- w))@. The type checker compares types up to family reductions, thus the
-- result has no cast. The reduced type @E ('BV w)@ does not name @x@, and
-- it is a correct result type outside the alternative.
lintCaseResult :: TypeEnv -> TypeEnv -> Type -> NE.NonEmpty Alt -> Either LintError (Int, Type)
lintCaseResult outer inner scrutineeType alts = do
  firstType <- lintAlt inner scrutineeType Nothing (NE.head alts)
  case outerType firstType of
    Right resultType -> Right (0, resultType)
    Left firstError -> search firstError (zip [1 ..] (NE.tail alts))
  where
    search firstError [] = Left firstError
    search firstError ((index, alt) : rest) = do
      altType <- lintAlt inner scrutineeType Nothing alt
      case outerType altType of
        Right resultType -> Right (index, resultType)
        Left _ -> search firstError rest
    outerType ty = case representationOf outer ty of
      Right _ -> Right ty
      Left err ->
        let reduced = reduceType inner ty
         in case representationOf outer reduced of
              Right _ -> Right reduced
              Left _ -> Left err

lintAlt :: TypeEnv -> Type -> Maybe Type -> Alt -> Either LintError Type
lintAlt env scrutType expected alt =
  case altCon alt of
    AltDefault -> do
      unless (null (altTypeBinders alt)) (Left (LintFailure "default alternative has type binders"))
      unless (null (altBinders alt)) (Left (LintFailure "default alternative has field binders"))
      checkResult env
    AltLit literal -> do
      unless (null (altTypeBinders alt)) (Left (LintFailure "literal alternative has type binders"))
      unless (null (altBinders alt)) (Left (LintFailure "literal alternative has field binders"))
      matchLiteralAlternative env scrutType literal
      checkResult env
    AltData name ->
      case lookupHeaderType env name of
        Nothing -> Left (UnboundName name)
        Just constructorType -> do
          (existentials, fields, universals) <- matchConstructor env constructorType scrutType
          scopeEnv <- foldM bindLocal env (altTypeBinders alt)
          mapM_ (lintType scopeEnv . binderType) (altBinders alt)
          unless (length existentials == length (altTypeBinders alt)) (Left (LintFailure ("case alternative type binder count does not match constructor: " <> show name)))
          unless (length fields == length (altBinders alt)) (Left (LintFailure ("case alternative binder count does not match constructor: " <> show name)))
          -- The universal and the existential variables are substituted at the
          -- same time, because a variable that the scrutinee supplies for a
          -- universal can share its name with an existential of the
          -- declaration; substituting in two passes would capture it.
          (envEx, substitution) <- foldM (bindExistential name) (env, universals) (zip existentials (altTypeBinders alt))
          envFields <- foldM (bindField name) envEx (zip3 (map (isKindEvidence constructorType) fields) (map (substTypes substitution) fields) (altBinders alt))
          let strict = MonoidMap.get name (teConStrictFields env)
              strictBinders =
                [ binderName binder
                | (position, binder) <- zip [0 ..] (altBinders alt),
                  position `IntSet.member` strict
                ]
              -- The scrutinee is a known application of this
              -- constructor, so each field binder holds its argument.
              isValueField field = either id (`Set.member` teEvaluated env) field
              valueBinders = case mapMaybe (`Map.lookup` teKnownFields env) (teScrutineeNames env) of
                (constructor, values) : _
                  | constructor == name, length values == length (altBinders alt) -> [binderName binder | (field, binder) <- zip values (altBinders alt), isValueField field]
                _ -> []
              -- Inside the alternative, the scrutinee is this constructor
              -- applied to the field binders.
              scrutineeFields = (name, map (Right . binderName) (altBinders alt))
              known = List.foldl' (\current scrutinee -> Map.insert scrutinee scrutineeFields current) (teKnownFields envFields) (teScrutineeNames env)
          checkResult ((evaluated (strictBinders <> valueBinders) envFields) {teKnownFields = known})
  where
    checkResult inner = case expected of
      Nothing -> lintExpr inner (altRhs alt)
      Just result -> checkExpr inner "case alternative" result (altRhs alt) >> pure result

-- | The variable that a scrutinee names under its casts.
scrutineeVariable :: Expr -> [Name]
scrutineeVariable scrutinee =
  case scrutinee of
    ExVar name -> [name]
    ExCast body _ -> scrutineeVariable body
    ExPack _ _ payload -> scrutineeVariable payload
    _ -> []

-- | The variable that a case on the scrutinee evaluates. The code
-- generator erases type lambdas, type applications, and casts. Thus a case
-- on @Λa. f \@a@ evaluates @f@. A coercion between two lifted types also
-- evaluates its operand.
evaluatedVariable :: Expr -> [Name]
evaluatedVariable scrutinee =
  case scrutinee of
    ExVar name -> [name]
    ExCast body _ -> evaluatedVariable body
    ExPack _ _ payload -> evaluatedVariable payload
    ExTyLam _ body -> evaluatedVariable body
    ExTyApp body _ -> evaluatedVariable body
    ExForeignCall {} -> maybe [] evaluatedVariable (liftedCoercionOperand scrutinee)
    _ -> []

matchLiteralAlternative :: TypeEnv -> Type -> Literal -> Either LintError ()
matchLiteralAlternative = checkLiteral

-- | Whether a field of a constructor is the equality of two kinds. The field
-- @k1 ~ k2@ of @HRefl :: forall k1 k2 (a :: k1) (b :: k2). (k1 ~ k2, a ~ b)
-- => a :~~: b@ is an example.
isKindEvidence :: Type -> Type -> Bool
isKindEvidence constructorType field =
  case field of
    TyEq left right -> any isKindVariable [left, right]
    _ -> False
  where
    isKindVariable ty =
      case ty of
        TyVar name -> any (typeUsesName name) (binderKinds constructorType)
        _ -> False
    binderKinds ty =
      case ty of
        TyForAll binder body -> binderType binder : binderKinds body
        _ -> []

bindField :: Name -> TypeEnv -> (Bool, Type, Binder) -> Either LintError TypeEnv
bindField constructorName env (kindEvidence, expected, binder) = do
  env' <- bindLocal env binder
  -- The kind arguments of a type need no cast under a given kind equality.
  -- See 'kindsEqual'. Thus the evidence for the kinds needs none.
  let sameField =
        case (expected, binderType binder) of
          (TyEq left right, TyEq left' right') | kindEvidence -> kindsEqual env left left' && kindsEqual env right right'
          (_, actual) -> typesEqual env expected actual
  unless sameField (Left (TypeMismatch ("case alternative binder for " <> show constructorName) expected (binderType binder)))
  Right env'

bindExistential :: Name -> (TypeEnv, Map Name Type) -> (Binder, Binder) -> Either LintError (TypeEnv, Map Name Type)
bindExistential constructorName (env, substitution) (expected, actual) = do
  unless (nameSort (binderName actual) == SortTypeVariable) (Left (LintFailure ("case alternative type binder has an invalid name sort: " <> show constructorName)))
  env' <- bindLocal env actual
  let expectedKind = substTypes substitution (binderType expected)
  unless (typesEqual env' expectedKind (binderType actual)) (Left (KindMismatch ("case alternative type binder for " <> show constructorName) expectedKind (binderType actual)))
  Right (env', Map.insert (binderName expected) (TyVar (binderName actual)) substitution)

-- | The existential binders, the field types and the substitution that the
-- scrutinee gives the universal variables. The binders and the field types are
-- returned as the declaration spells them, so that the caller can substitute
-- the universals and the existentials in a single pass.
matchConstructor :: TypeEnv -> Type -> Type -> Either LintError ([Binder], [Type], Map Name Type)
matchConstructor env constructorType scrutType = do
  let (foralls, fields, result) = splitConType env constructorType
  subst <- matchExpected env (map binderName foralls) Map.empty result scrutType
  let existentials = [binder | binder <- foralls, binderName binder `Map.notMember` subst]
  Right (existentials, fields, subst)

splitConType :: TypeEnv -> Type -> ([Binder], [Type], Type)
splitConType env ty =
  case ty of
    TyForAll binder body ->
      let (binders, fields, result) = splitConType env body
       in (binder : binders, fields, result)
    TyFun _ _ argument body ->
      let (binders, fields, result) = splitConType env body
       in (binders, argument : fields, result)
    other ->
      let reduced = reduceType env other
       in if reduced == other
            then ([], [], other)
            else splitConType env reduced

matchExpected :: TypeEnv -> [Name] -> Map Name Type -> Type -> Type -> Either LintError (Map Name Type)
matchExpected env foralls subst expected actual =
  case (expected, actual) of
    (TyVar name, _)
      | name `elem` foralls ->
          case Map.lookup name subst of
            Nothing -> Right (Map.insert name actual subst)
            Just previous -> do
              unless (typesEqual env previous actual) (Left (TypeMismatch "constructor result" previous actual))
              Right subst
    _ -> matchReduced env foralls subst (reduceType env expected) (reduceType env actual)

matchReduced :: TypeEnv -> [Name] -> Map Name Type -> Type -> Type -> Either LintError (Map Name Type)
matchReduced env foralls subst expected actual =
  case (expected, actual) of
    (TyVar name, _)
      | name `elem` foralls -> matchExpected env foralls subst expected actual
      | TyVar other <- actual,
        name == other ->
          Right subst
      | otherwise -> Left (TypeMismatch "constructor result" expected actual)
    (TyCon left, TyCon right)
      | left == right -> Right subst
    (TyApp function1 argument1, TyApp function2 argument2) -> do
      subst' <- matchExpected env foralls subst function1 function2
      matchExpected env foralls subst' argument1 argument2
    (TyFun r1a r2a a1 b1, TyFun r1b r2b a2 b2) -> do
      subst1 <- matchExpected env foralls subst r1a r1b
      subst2 <- matchExpected env foralls subst1 r2a r2b
      subst3 <- matchExpected env foralls subst2 a1 a2
      matchExpected env foralls subst3 b1 b2
    (TyEq a1 b1, TyEq a2 b2) -> do
      subst' <- matchExpected env foralls subst a1 a2
      matchExpected env foralls subst' b1 b2
    _
      | typesEqual env expected actual -> Right subst
      | otherwise -> Left (TypeMismatch "constructor result" expected actual)

-- | Equality evidence cannot use representation equality axioms.
lintNominalCoercion :: TypeEnv -> Coercion -> Either LintError ()
lintNominalCoercion env proof =
  case proof of
    CoVar _ -> Right ()
    CoRefl _ -> Right ()
    CoSym inner -> lintNominalCoercion env inner
    CoTrans left right -> lintNominalCoercion env left >> lintNominalCoercion env right
    CoApp function argument -> lintNominalCoercion env function >> lintNominalCoercion env argument
    CoNth _ inner -> lintNominalCoercion env inner
    CoLeft inner -> lintNominalCoercion env inner
    CoRight inner -> lintNominalCoercion env inner
    CoKind inner -> lintNominalCoercion env inner
    CoFun domain range -> lintNominalCoercion env domain >> lintNominalCoercion env range
    CoForAll binder body -> do
      binderEnv <- bindLocal env binder
      lintNominalCoercion binderEnv body
    CoTyConApp _ arguments -> mapM_ (lintNominalCoercion env) arguments
    CoAxiom name _ ->
      case Map.lookup name (teAxioms env) of
        Just declaration | axiomRole declaration == Nominal -> Right ()
        _ -> Left (LintFailure "equality evidence requires a nominal axiom")

-- | The function parts and the argument parts of a nominal application
-- equality. The parts can have different kinds: from @f a ~ g b@, a nominal
-- equality proves @f ~ g@ and @a ~ b@, and 'CoKind' then proves that their
-- kinds are equal.
lintApplicationProjection :: TypeEnv -> Coercion -> Either LintError ((Type, Type), (Type, Type))
lintApplicationProjection env proof = do
  lintNominalCoercion env proof
  endpoints <- coercionEndpoints env proof
  maybe (Left (LintFailure "invalid application projection")) Right (projectApplication env endpoints)

coercionEndpoints :: TypeEnv -> Coercion -> Either LintError (Type, Type)
coercionEndpoints env coercion =
  case coercion of
    CoVar name -> do
      ty <- lookupTerm env name
      case reduceType env ty of
        TyEq left right -> Right (left, right)
        _ -> Left (LintFailure ("coercion variable does not have an equality type: " <> show name))
    CoRefl ty -> do
      _ <- lintType env ty
      Right (ty, ty)
    CoSym inner -> do
      (left, right) <- coercionEndpoints env inner
      Right (right, left)
    CoTrans left right -> do
      (from, middleLeft) <- coercionEndpoints env left
      (middleRight, to) <- coercionEndpoints env right
      unless (typesEqual env middleLeft middleRight) (Left (TypeMismatch "coercion transitivity" middleLeft middleRight))
      Right (from, to)
    CoApp function argument -> do
      lintNominalCoercion env function
      lintNominalCoercion env argument
      (leftFunction, rightFunction) <- coercionEndpoints env function
      (leftArgument, rightArgument) <- coercionEndpoints env argument
      let left = TyApp leftFunction leftArgument
          right = TyApp rightFunction rightArgument
      leftKind <- lintType env left
      rightKind <- lintType env right
      unless (kindsEqual env leftKind rightKind) (Left (KindMismatch "application coercion" leftKind rightKind))
      Right (left, right)
    CoNth index proof -> do
      lintNominalCoercion env proof
      endpoints <- coercionEndpoints env proof
      maybe (Left (LintFailure "invalid nominal argument projection")) Right (projectNominalArgument env index endpoints)
    CoLeft proof -> fst <$> lintApplicationProjection env proof
    CoRight proof -> snd <$> lintApplicationProjection env proof
    CoKind proof -> do
      lintNominalCoercion env proof
      (left, right) <- coercionEndpoints env proof
      (,) <$> lintType env left <*> lintType env right
    CoFun domain range -> do
      (leftDomain, rightDomain) <- coercionEndpoints env domain
      (leftRange, rightRange) <- coercionEndpoints env range
      left <- functionEndpoint leftDomain leftRange
      right <- functionEndpoint rightDomain rightRange
      Right (left, right)
      where
        functionEndpoint argument result = do
          _ <- lintType env argument
          _ <- lintType env result
          argumentRep <- maybe (Left (LintFailure "function coercion domain has no runtime representation")) Right (repOf env argument)
          resultRep <- maybe (Left (LintFailure "function coercion range has no runtime representation")) Right (repOf env result)
          let ty = TyFun argumentRep resultRep argument result
          _ <- lintType env ty
          Right ty
    CoForAll binder body -> do
      binderEnv <- bindLocal env binder
      (left, right) <- coercionEndpoints binderEnv body
      let quantified = TyForAll binder
      _ <- lintType env (quantified left)
      _ <- lintType env (quantified right)
      Right (quantified left, quantified right)
    CoTyConApp name arguments -> do
      header <- case lookupTypeHeader env name of
        Nothing -> Left (UnboundName name)
        Just ty -> Right ty
      pairs <- mapM (coercionEndpoints env) arguments
      checkTyConCoercion env header pairs
      Right (List.foldl' TyApp (TyCon name) (map fst pairs), List.foldl' TyApp (TyCon name) (map snd pairs))
    CoAxiom name arguments ->
      case Map.lookup name (teAxioms env) of
        Nothing -> Left (UnboundName name)
        Just declaration -> do
          unless (length arguments == length (axiomBinders declaration)) (Left (LintFailure ("coercion axiom arity mismatch: " <> show name)))
          mapM_ (lintType env) arguments
          let subst = Map.fromList (zip (map binderName (axiomBinders declaration)) arguments)
          mapM_
            ( \(binder, argument) -> do
                argumentKind <- lintType env argument
                unless (kindsEqual env (substTypes subst (binderType binder)) argumentKind) (Left (KindMismatch "coercion axiom argument" (binderType binder) argumentKind))
            )
            (zip (axiomBinders declaration) arguments)
          Right (substTypes subst (axiomLeft declaration), substTypes subst (axiomRight declaration))

-- | Check the arguments of a type constructor coercion against the
-- constructor header. A coercion can give fewer arguments than the header
-- has parameters. Then its two sides are partial applications, as a type
-- can be. For example, a family @V a :: Type -> Type@ has an arity of one,
-- and @V co@ relates two types of kind @Type -> Type@. A poly-kinded
-- result, such as the @k@ of @Param :: forall k. Nat -> k -> k@, can
-- become a function kind. It is not a parameter of the constructor, but it
-- can take more arguments: @Param n f a@ with @f :: k0 -> Type@.
-- | Check the kinds of the endpoints of each argument coercion. Each side
-- has its own kind: a dependent binder, as the kind argument @t@ of @C \@t
-- m@, takes the left endpoint on the left side and the right endpoint on
-- the right side. A proof of @t ~ 'KN@ and of @m ~ 'MN@ then relates @C
-- \@t m@, where @m :: Method t@, to @C \@'KN 'MN@.
checkTyConCoercion :: TypeEnv -> Type -> [(Type, Type)] -> Either LintError ()
checkTyConCoercion env header = go header header
  where
    go _ _ [] = Right ()
    go leftTy rightTy ((left, right) : rest) = do
      (leftExpected, leftRest) <- step leftTy left
      (rightExpected, rightRest) <- step rightTy right
      checkCoercionArgumentKind env leftExpected left
      checkCoercionArgumentKind env rightExpected right
      go leftRest rightRest rest
    step ty argument =
      case viewForAll env ty of
        Just (binder, body) -> Right (binderType binder, substType (binderName binder) argument body)
        Nothing ->
          case viewFun env ty of
            Just (_, _, expected, result) -> Right (expected, result)
            Nothing -> Left (LintFailure "type constructor coercion arity mismatch")

checkCoercionArgumentKind :: TypeEnv -> Type -> Type -> Either LintError ()
checkCoercionArgumentKind env expected argument = do
  kind <- lintType env argument
  unless (kindsEqual env expected kind) (Left (KindMismatch "type constructor coercion argument" expected kind))

representationOf :: TypeEnv -> Type -> Either LintError Type
representationOf env ty = do
  kind <- lintType env ty
  case representationFromKind env kind of
    Just representation -> Right representation
    Nothing -> Left (LintFailure ("term type does not have a TYPE representation: " <> show (reduceType env kind)))

eitherToList :: Either LintError a -> [LintError]
eitherToList = either pure (const [])

-- | A foreign export is a call with the export target.
isExportCall :: ForeignCall -> Bool
isExportCall call =
  case foreignCallConvention call of
    CCall specification -> ccallTarget specification == CCallExport
    _ -> False
