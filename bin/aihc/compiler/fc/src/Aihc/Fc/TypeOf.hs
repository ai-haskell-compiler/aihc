-- | typeOf and unfold tables for implicit FUN representations.
module Aihc.Fc.TypeOf
  ( TypeEnv (..),
    evaluateTypeEnv,
    ReducibleHead (..),
    FamilyEquations,
    familyAxioms,
    emptyTypeEnv,
    typeEnvFromProgram,
    typeEnvFromPrograms,
    unionTypeEnv,
    withUnboxedTuples,
    typeHead,
    typeArguments,
    isFamilyName,
    exprType,
    exprTypeWith,
    exprTypeUnreduced,
    caseResultType,
    representationFromKind,
    repOf,
    viewExists,
    viewForAll,
    viewForAllUnreduced,
    viewFun,
    foreignTypeBody,
    foreignArgumentTypes,
    applyType,
    lookupBinderType,
    lookupHeaderType,
    lookupTypeHeader,
    extendBinder,
    extendBinders,
    substType,
    substTypes,
    retypeResult,
    freshTypeVariableName,
    headCanReduce,
    reduceType,
    reducedTypeHead,
    typesEqual,
    kindsEqual,
    canBeEquality,
    dictionaryFields,
    evidenceConstructor,
    evidenceConstructorWith,
    isDictionaryType,
    refineKind,
    typeUsesName,
    typeVariableNames,
    coercionEndpoints,
    projectNominalArgument,
    projectApplication,
    applyRepresentationalAxiom,
    matchRepresentationalAxiom,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Wired
import Aihc.Resolve (PackageId)
import Aihc.Tc.Env (typeFamilyAxiomIndex)
import Aihc.Tc.TypeLitFamily (TypeLitValue (..), evaluateTypeLitFamily, isTypeLitFamilyModule, simplifyTypeLitFamily)
import Aihc.Tc.Types (Unique (..))
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard, zipWithM)
import Data.IntSet (IntSet)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text qualified as T

-- | Local headers, synonym bodies, and binder types used by typeOf.
data TypeEnv = TypeEnv
  { tePrimPackage :: PackageId,
    teHeaders :: Map Name Type,
    teSynonyms :: Map Name Type,
    teAxioms :: Map Name AxiomDecl,
    -- | The nominal axioms of each type family, by family name, in
    -- declaration order. They reduce a family application.
    teFamilyAxioms :: Map Name FamilyEquations,
    -- | The declared number of arguments of each type family, with its kind
    -- arguments. A family without an equation in scope is here too. Its
    -- applications do not reduce, but they are not applications of an
    -- injective type constructor. See 'isFamilyName'.
    teFamilies :: Map Name Int,
    -- | Each name that is a key of 'teSynonyms' or of 'teFamilyAxioms'.
    -- A reduction tests each type constructor, and most of them have
    -- nothing to reduce, so one lookup here replaces a lookup in each map.
    teReducibleHeads :: Map Name ReducibleHead,
    teBinders :: Map Name Type,
    teConRepresentations :: Map Name ConRepresentation,
    -- | The strict fields of each constructor.
    teConStrictFields :: MonoidMap Name IntSet,
    -- | The strict value parameters of each imported value that has one.
    -- See 'importStrictParameters'.
    teStrictParameters :: Map Name [Bool],
    -- | Every constructor of each data type that has one. A primitive
    -- type has no constructor, so a type with none is not recorded, and
    -- its constructors are not known.
    teDataCons :: Map Name [Name],
    -- | The term binders in scope that hold a value in weak-head normal
    -- form. Only the lint fills this set.
    teEvaluated :: Set.Set Name,
    -- | The local binders that are known constructor applications: the
    -- constructor, and each value argument. A let of an application and
    -- a constructor alternative of a case on a variable give an entry.
    -- An argument is a variable, or it is another expression, with
    -- whether that expression is a value in weak-head normal form. A
    -- later case on such a binder gives each field binder the value of
    -- its argument. Only the lint fills this map.
    teKnownFields :: Map Name (Name, [Either Bool Name]),
    -- | The variable scrutinee and the case binder of the case whose
    -- alternatives the lint checks. Only the lint fills this field.
    teScrutineeNames :: [Name]
  }
  deriving (Eq, Show)

-- | The equations of one type family, with an index for their selection.
--
-- An open family can have very many equations: the associated type @Rep@
-- has one for each derived @Generic@ instance. A reduction must not examine
-- all of them. The index selects the equations by the type constructor at
-- the head of one argument, the key argument.
--
-- The fields of the index are lazy, because most families of an environment
-- are never reduced.
data FamilyEquations = FamilyEquations
  { -- | All the equations, in declaration order.
    familyAxioms :: [AxiomDecl],
    -- | The position of the key argument, from zero.
    familyKeyPosition :: Int,
    -- | For each head of a key argument, the equations that can match it or
    -- block a later equation: those with the same head, and those of
    -- 'familyUnkeyed'. Each list is in declaration order.
    familyKeyed :: Map Name [AxiomDecl],
    -- | The equations whose key argument has no known head. A type variable
    -- matches each type. A type synonym can hide a different head.
    familyUnkeyed :: [AxiomDecl]
  }
  deriving (Eq, Show)

-- | Make the index of the equations of one family. The key argument is the
-- one that gives the smallest expected number of selected equations.
indexFamily :: [AxiomDecl] -> FamilyEquations
indexFamily equations =
  FamilyEquations
    { familyAxioms = equations,
      familyKeyPosition = position,
      familyKeyed = Map.map (map snd . withUnkeyed) keyed,
      familyUnkeyed = map snd unkeyed
    }
  where
    arguments = map (typeArguments . axiomLeft) equations
    position =
      case List.sortOn cost [0 .. minimum (maxBound : map length arguments) - 1] of
        best : _ | not (null equations) -> best
        _ -> 0
    cost candidate =
      let (groups, others) = partitionAt candidate
       in length others * length equations + sum [length group * length group | group <- Map.elems groups]
    (keyed, unkeyed) = partitionAt position
    withUnkeyed group
      | null unkeyed = group
      | otherwise = List.sortOn fst (group <> unkeyed)
    -- The numbers keep the declaration order.
    partitionAt candidate = foldr place (Map.empty, []) (zip3 [0 :: Int ..] equations arguments)
      where
        place (number, equation, types) (groups, others) =
          case typeHead =<< listToMaybe (drop candidate types) of
            Just name | nameSort name /= SortSynonym -> (Map.insertWith (<>) name [(number, equation)] groups, others)
            _ -> (groups, (number, equation) : others)

-- | The equations that a family application can match, and the equations
-- that can block one of them, in declaration order. The other equations are
-- apart from the application: their key argument has a different type
-- constructor at its head. A type variable or a family application in the
-- key argument can become each type, so it selects all the equations.
candidateEquations :: TypeEnv -> FamilyEquations -> Type -> [AxiomDecl]
candidateEquations env family source =
  case typeHead =<< listToMaybe (drop (familyKeyPosition family) (typeArguments source)) of
    Just name
      | not (isFamilyName env name) ->
          Map.findWithDefault (familyUnkeyed family) name (familyKeyed family)
    _ -> familyAxioms family

-- | Whether an equation of a family can match an application of the family.
-- Without such an equation the application is stuck, and the search for
-- equations that block a later one is not necessary.
--
-- An open family can have thousands of equations, as @Apply@ of the
-- singletons package does. 'candidateEquations' selects all of them for a
-- key argument with a type variable or a family application at its head,
-- because each equation can block a later one. But only an equation with the
-- same head, or with no known head, can match such an argument.
--
-- One lookup in 'familyKeyed' is sufficient for a known head. 'indexFamily'
-- adds the equations of 'familyUnkeyed' to each list of 'familyKeyed'.
canMatchEquation :: TypeEnv -> FamilyEquations -> Type -> Bool
canMatchEquation env family source =
  case drop (familyKeyPosition family) (typeArguments source) of
    -- An equation with a known head has a key argument, so its left-hand
    -- side has more arguments than the application.
    [] -> matches (familyUnkeyed family)
    key : _
      | Just name <- typeHead key,
        isFamilyName env name ->
          matches (Map.findWithDefault (familyUnkeyed family) name (familyKeyed family))
      | variableHead key -> matches (familyUnkeyed family)
      | otherwise -> True
  where
    matches = any (\equation -> isJust (applyNominalAxiom env equation source))
    variableHead ty =
      case ty of
        TyVar {} -> True
        TyApp function _ -> variableHead function
        _ -> False

-- | The arguments of a type application, from the first to the last.
typeArguments :: Type -> [Type]
typeArguments = go []
  where
    go arguments (TyApp function argument) = go (argument : arguments) function
    go arguments _ = arguments

-- | Evaluate each field of an environment to weak head normal form, and
-- give the environment. An environment is a chain of updates, one for
-- each declaration. Threads that share the environment must not each
-- evaluate the same chain, so the caller evaluates it first.
evaluateTypeEnv :: TypeEnv -> TypeEnv
evaluateTypeEnv env =
  teHeaders env
    `seq` teSynonyms env
    `seq` teAxioms env
    `seq` teFamilyAxioms env
    `seq` teFamilies env
    `seq` teReducibleHeads env
    `seq` teBinders env
    `seq` teConRepresentations env
    `seq` teConStrictFields env
    `seq` teStrictParameters env
    `seq` teDataCons env
    `seq` teEvaluated env
    `seq` teKnownFields env
    `seq` teScrutineeNames env
    `seq` env

-- | Why a type constructor can reduce. A synonym and a family cannot
-- have the same name, because a synonym has the sort 'SortSynonym' and a
-- family has the sort 'SortTypeConstructor'. If one name was in the two
-- maps, the synonym wins, as in 'reduceChanged'.
data ReducibleHead
  = HeadSynonym
  | HeadFamily
  deriving (Eq, Show)

-- | The head of the two heads of one name. See 'ReducibleHead'.
unionHead :: ReducibleHead -> ReducibleHead -> ReducibleHead
unionHead left right
  | left == HeadSynonym || right == HeadSynonym = HeadSynonym
  | otherwise = HeadFamily

-- | Record the family of a nominal axiom, as 'addFamilyAxiom' does.
addFamilyHead :: Map Name ReducibleHead -> AxiomDecl -> Map Name ReducibleHead
addFamilyHead heads declaration
  | axiomRole declaration /= Nominal = heads
  | Just family <- typeHead (axiomLeft declaration) = Map.insertWith (\_ old -> old) family HeadFamily heads
  | otherwise = heads

emptyTypeEnv :: PackageId -> TypeEnv
emptyTypeEnv primPackage =
  TypeEnv
    { tePrimPackage = primPackage,
      teHeaders = Map.empty,
      teSynonyms = Map.empty,
      teAxioms = Map.empty,
      teFamilyAxioms = Map.empty,
      teFamilies = Map.empty,
      teReducibleHeads = Map.empty,
      teBinders = Map.empty,
      teConRepresentations = Map.empty,
      teConStrictFields = MonoidMap.empty,
      teStrictParameters = Map.empty,
      teDataCons = Map.empty,
      teEvaluated = Set.empty,
      teKnownFields = Map.empty,
      teScrutineeNames = []
    }

unionTypeEnv :: TypeEnv -> TypeEnv -> TypeEnv
unionTypeEnv left right =
  TypeEnv
    { tePrimPackage = tePrimPackage left,
      teHeaders = teHeaders left `Map.union` teHeaders right,
      teSynonyms = teSynonyms left `Map.union` teSynonyms right,
      teAxioms = teAxioms left `Map.union` teAxioms right,
      teFamilyAxioms = Map.unionWith (\first second -> indexFamily (List.foldl' (flip insertEquation) (familyAxioms first) (familyAxioms second))) (teFamilyAxioms left) (teFamilyAxioms right),
      teFamilies = teFamilies left `Map.union` teFamilies right,
      teReducibleHeads = Map.unionWith unionHead (teReducibleHeads left) (teReducibleHeads right),
      teBinders = teBinders left `Map.union` teBinders right,
      teConRepresentations = teConRepresentations left `Map.union` teConRepresentations right,
      teConStrictFields = teConStrictFields left <> teConStrictFields right,
      teStrictParameters = teStrictParameters left `Map.union` teStrictParameters right,
      teDataCons = teDataCons left `Map.union` teDataCons right,
      teEvaluated = teEvaluated left `Set.union` teEvaluated right,
      teKnownFields = teKnownFields left `Map.union` teKnownFields right,
      teScrutineeNames = []
    }

typeEnvFromProgram :: PackageId -> Program -> TypeEnv
typeEnvFromProgram primPackage program =
  typeEnvFromPrograms primPackage [program]

-- | Register every header from every program. Later programs replace equal names.
typeEnvFromPrograms :: PackageId -> [Program] -> TypeEnv
typeEnvFromPrograms primPackage =
  extendTypeEnvWithPrograms (emptyTypeEnv primPackage)

extendTypeEnvWithPrograms :: TypeEnv -> [Program] -> TypeEnv
extendTypeEnvWithPrograms = List.foldl' addProgram
  where
    addProgram env program = List.foldl' addDecl (addImports env (programImports program)) (programDecls program)

-- | Add the declaration of each unboxed tuple, and of each unboxed sum that
-- a pass makes, that the environment does not know, when it knows the
-- names that such a declaration uses.
--
-- A module has a header only for the tuples that it uses. A pass that
-- makes a larger tuple, such as a worker that returns the fields of a
-- component of its result, needs the header of that tuple.
-- 'Aihc.Fc.Imports.pruneImports' then gives the program the imports of
-- each such tuple that it uses.
--
-- The type of a tuple has a size that grows with its arity, and a pass
-- reads few of these tuples. Thus the values of the new entries are lazy,
-- and only a tuple that the pass reads gets its declaration.
withUnboxedTuples :: TypeEnv -> TypeEnv
withUnboxedTuples env
  | all (`Map.member` teHeaders env) [runtimeRepConstructor package, typeConstructor package, wired "TupleRep", wired ":", wired "[]"],
    Map.member (liftedRepName package) (teSynonyms env) =
      env
        { teHeaders = LazyMap.fromList (sumRep <> concat [[(typeName declaration, headerType (typeBinders declaration) (typeResult declaration)), (conName constructor, conType constructor)] | (declaration, constructor) <- tuples]) `Map.union` teHeaders env,
          teConRepresentations = Map.fromList [(conName constructor, conRepresentation constructor) | (_, constructor) <- tuples] `Map.union` teConRepresentations env,
          teDataCons = Map.fromList [(typeName declaration, map conName (typeCons declaration)) | (declaration, _) <- tuples] `Map.union` teDataCons env
        }
  | otherwise = env
  where
    package = tePrimPackage env
    wired name = wiredGhcTypes package name SortDataConstructor
    -- The two constructors of a representation from a list have one type.
    sumRep = [(wired "SumRep", header) | Just header <- [Map.lookup (wired "TupleRep") (teHeaders env)]]
    -- Each declaration that the environment does not know.
    tuples =
      [ (declaration, constructor)
      | declaration <- map (unboxedTupleDecl package) [2 .. maxUnboxedTupleArity] <> unboxedSumDecls package,
        Map.notMember (typeName declaration) (teHeaders env),
        constructor <- typeCons declaration
      ]

addImports :: TypeEnv -> Imports -> TypeEnv
addImports env imports =
  env
    { teHeaders = importHeaders imports `Map.union` teHeaders env,
      teSynonyms = importSynonyms imports `Map.union` teSynonyms env,
      teAxioms = importAxioms imports `Map.union` teAxioms env,
      teFamilyAxioms = addImportedFamilyAxioms (teFamilyAxioms env) (Map.elems (importAxioms imports)),
      teFamilies = importFamilies imports `Map.union` teFamilies env,
      teReducibleHeads =
        List.foldl'
          addFamilyHead
          (Map.map (const HeadSynonym) (importSynonyms imports) `Map.union` teReducibleHeads env)
          (Map.elems (importAxioms imports)),
      teBinders = importBinders imports `Map.union` teBinders env,
      teConRepresentations = importConRepresentations imports `Map.union` teConRepresentations env,
      teConStrictFields = importConStrictFields imports <> teConStrictFields env,
      teStrictParameters = importStrictParameters imports `Map.union` teStrictParameters env,
      teDataCons = importDataCons imports `Map.union` teDataCons env
    }

addDecl :: TypeEnv -> Decl -> TypeEnv
addDecl env decl =
  case decl of
    DeclType declaration ->
      env
        { teHeaders = List.foldl' addConstructor (Map.insert (typeName declaration) (headerType (typeBinders declaration) (typeResult declaration)) (teHeaders env)) (typeCons declaration),
          teFamilies = if typeIsFamily declaration then Map.insert (typeName declaration) (length (typeBinders declaration)) (teFamilies env) else teFamilies env,
          teConRepresentations = Map.fromList [(conName con, conRepresentation con) | con <- typeCons declaration, conRepresentation con /= HeapConstructor] `Map.union` teConRepresentations env,
          teConStrictFields = strictFields <> teConStrictFields env,
          teDataCons = if null (typeCons declaration) then teDataCons env else Map.insert (typeName declaration) (map conName (typeCons declaration)) (teDataCons env)
        }
      where
        addConstructor headers constructor = Map.insert (conName constructor) (conType constructor) headers
        strictFields =
          MonoidMap.fromList
            [ (conName con, conStrictFields con)
            | con <- typeCons declaration
            ]
    DeclSynonym declaration ->
      env
        { teHeaders = Map.insert (synName declaration) (headerType (synBinders declaration) (synResult declaration)) (teHeaders env),
          teSynonyms = Map.insert (synName declaration) (foldr TyForAll (synBody declaration) (synBinders declaration)) (teSynonyms env),
          teReducibleHeads = Map.insert (synName declaration) HeadSynonym (teReducibleHeads env)
        }
    DeclAxiom declaration ->
      env
        { teAxioms = Map.insert (axiomName declaration) declaration (teAxioms env),
          teFamilyAxioms = addFamilyAxiom (teFamilyAxioms env) declaration,
          teReducibleHeads = addFamilyHead (teReducibleHeads env) declaration
        }
    DeclVal declaration ->
      env {teHeaders = Map.insert (valName declaration) (valType declaration) (teHeaders env)}
    DeclRule {} -> env

headerType :: [Binder] -> Type -> Type
headerType binders result = foldr TyForAll result binders

-- | Register a nominal axiom as an equation of the family at the head of
-- its left-hand side. The equations keep their declaration order, which
-- is the order of the index at the end of each closed-family axiom name.
-- The imports give the axioms in name order, and @$ax$F$10@ comes before
-- @$ax$F$9@ in that order.
addFamilyAxiom :: Map Name FamilyEquations -> AxiomDecl -> Map Name FamilyEquations
addFamilyAxiom families declaration
  | axiomRole declaration /= Nominal = families
  | otherwise =
      case typeHead (axiomLeft declaration) of
        Just family
          | declaration `elem` equations -> families
          | otherwise -> Map.insert family (indexFamily (insertEquation declaration equations)) families
          where
            equations = maybe [] familyAxioms (Map.lookup family families)
        Nothing -> families

-- | Register the nominal axioms of the imports. Each pass makes its type
-- environment again from the imports, so the equations of each family are
-- sorted one time and not inserted one by one. A stable sort keeps the
-- order of 'addFamilyAxiom': equal indices stay in the order of the list.
addImportedFamilyAxioms :: Map Name FamilyEquations -> [AxiomDecl] -> Map Name FamilyEquations
addImportedFamilyAxioms families declarations =
  Map.foldlWithKey' addFamily families grouped
  where
    -- Each list holds its equations in the reverse order of the input.
    grouped =
      Map.fromListWith
        (<>)
        [ (family, [declaration])
        | declaration <- declarations,
          axiomRole declaration == Nominal,
          Just family <- [typeHead (axiomLeft declaration)]
        ]
    addFamily current family equations =
      case Map.lookup family current of
        Nothing -> Map.insert family (indexFamily (List.sortOn equationIndex (reverse equations))) current
        Just _ -> List.foldl' addFamilyAxiom current (reverse equations)

-- | Put an equation after each equation whose index is not larger.
insertEquation :: AxiomDecl -> [AxiomDecl] -> [AxiomDecl]
insertEquation declaration equations =
  let (before, after) = span ((<= equationIndex declaration) . equationIndex) equations
   in before <> (declaration : after)

-- | The position of an equation in its closed family.
equationIndex :: AxiomDecl -> Int
equationIndex = typeFamilyAxiomIndex . nameText . axiomName

-- | The type constructor at the head of a type application.
typeHead :: Type -> Maybe Name
typeHead ty =
  case ty of
    TyCon name -> Just name
    TyApp function _ -> typeHead function
    _ -> Nothing

lookupBinderType :: TypeEnv -> Name -> Maybe Type
lookupBinderType env name = Map.lookup name (teBinders env)

lookupHeaderType :: TypeEnv -> Name -> Maybe Type
lookupHeaderType env name = Map.lookup name (teHeaders env)

-- | The kind of a type constructor that a type names. A data constructor
-- in a type is promoted, and it has the kind 'promotedKind' gives.
lookupTypeHeader :: TypeEnv -> Name -> Maybe Type
lookupTypeHeader env name
  | nameSort name == SortDataConstructor = promotedKind env <$> lookupHeaderType env name
  | otherwise = lookupHeaderType env name

-- | The kind of a promoted data constructor, from the type of the term
-- constructor. An equality of the context that gives a universal variable
-- its value goes into the kind, as in GHC. The GADT constructor @M1 :: M
-- 'A 'KR@ has the type @forall f t. (f ~ 'A) -> (t ~ 'KR) -> M f t@, and
-- the promoted @'M1@ has the kind @M 'A 'KR@. The type checker gives the
-- promoted constructor the same kind (see @registerTypeLevelDataCon@), and
-- its kind arguments agree with this kind.
--
-- A universal variable is a variable argument of the result type. Only the
-- equalities in front of the fields can be context equalities.
promotedKind :: TypeEnv -> Type -> Type
promotedKind env header
  | Map.null values = header
  | otherwise = foldr TyForAll (rebuild (zip [0 :: Int ..] context)) kept
  where
    (binders, body) = splitForAlls header
    (context, result) = splitEqualities body
    universals = Set.fromList [name | TyVar name <- resultArguments result]
    (values, consumed) = List.foldl' universalValue (Map.empty, Set.empty) (zip [0 :: Int ..] (map snd context))
    -- The kind of a kept binder can name a variable that has a value, as
    -- the @k@ of @(a :: k)@ with the equality @k ~ Type@.
    kept = [binder {binderType = substTypes values (binderType binder)} | binder <- binders, binderName binder `Map.notMember` values]
    universalValue (found, used) (position, equality) =
      case substTypes found equality of
        TyEq left right
          | Just found' <- equalValues found left right -> (found', Set.insert position used)
        _ -> (found, used)
    -- An equality of two applications of one constructor gives the
    -- equalities of its arguments, as the @TYPE r ~ Type@ of @VZ ::
    -- TyVar (x -> xs) x@ with @data TyVar (d :: Type) (k :: TYPE r)@ gives
    -- @r ~ LiftedRep@. The synonyms of the two sides are expanded first,
    -- because @Type@ is a synonym of @TYPE LiftedRep@. The equality is consumed only when each part gives
    -- a value or holds. A type family is not injective, thus @F a ~ F b@
    -- does not give @a ~ b@.
    equalValues found left right
      | left == right = Just found
      | Just value <- universalEquality left right = Just (bindValue found value)
      | Just value <- universalEquality right left = Just (bindValue found value)
      | (TyCon leftCon, leftArguments) <- spine (reduceSynonyms env left),
        (TyCon rightCon, rightArguments) <- spine (reduceSynonyms env right),
        leftCon == rightCon,
        Map.notMember leftCon (teReducibleHeads env),
        not (isFamilyName env leftCon),
        length leftArguments == length rightArguments =
          foldM (\current (a, b) -> equalValues current (substTypes current a) (substTypes current b)) found (zip leftArguments rightArguments)
      | otherwise = Nothing
    universalEquality left value =
      case left of
        TyVar variable
          | variable `Set.member` universals,
            variable `elem` map binderName binders,
            variable `notElem` typeVariableNames value ->
              Just (variable, value)
        _ -> Nothing
    bindValue found (variable, value) = Map.insert variable value (Map.map (substType variable value) found)
    spine ty = let arguments = collectArguments [] ty in (applicationHead ty, arguments)
    applicationHead ty =
      case ty of
        TyApp function _ -> applicationHead function
        _ -> ty
    rebuild remaining =
      case remaining of
        [] -> substTypes values result
        (position, ((r1, r2), equality)) : rest
          | position `Set.member` consumed -> rebuild rest
          | otherwise -> TyFun r1 r2 (substTypes values equality) (rebuild rest)
    splitForAlls ty =
      case ty of
        TyForAll binder rest -> let (more, inner) = splitForAlls rest in (binder : more, inner)
        _ -> ([], ty)
    splitEqualities ty =
      case ty of
        TyFun r1 r2 equality@TyEq {} rest ->
          let (more, inner) = splitEqualities rest in (((r1, r2), equality) : more, inner)
        _ -> ([], ty)
    resultArguments ty =
      case ty of
        TyFun _ _ _ rest -> resultArguments rest
        _ -> collectArguments [] ty
    collectArguments arguments ty =
      case ty of
        TyApp function argument -> collectArguments (argument : arguments) function
        _ -> arguments

typeOf :: TypeEnv -> Type -> Maybe Type
typeOf env ty =
  case ty of
    TyVar name ->
      Map.lookup name (teBinders env)
    TyCon name ->
      lookupTypeHeader env name
    -- A literal's kind is the type constructor it names.
    TyLit kindName _ ->
      Just (TyCon kindName)
    TyApp function argument ->
      do
        functionType <- typeOf env function
        applyType functionType argument
    TyFun {} ->
      Just (typeSynonym (tePrimPackage env))
    TyForAll binder body ->
      typeOf (extendBinder env binder) body
    -- An existential type has the kind of its body. The package is the
    -- payload at run time, thus the two have the same representation.
    TyExists binder body ->
      typeOf (extendBinder env binder) body
    TyEq {} ->
      Just (TyApp (TyCon (typeConstructor (tePrimPackage env))) (equalityRep (tePrimPackage env)))

applyType :: Type -> Type -> Maybe Type
applyType function argument =
  case function of
    TyForAll binder body ->
      Just (substType (binderName binder) argument body)
    TyFun _ _ _ result ->
      Just result
    _ ->
      Nothing

unfoldType :: TypeEnv -> Type -> Type
unfoldType env ty =
  case ty of
    TyCon name
      | Just body <- Map.lookup name (teSynonyms env) ->
          unfoldType env body
      | otherwise -> ty
    _ -> ty

-- | The TYPE argument of a kind. The function expands only the synonyms
-- that hide the TYPE application, so the argument keeps the form that the
-- kind gives: the kind @Type@ gives @LiftedRep@, not @BoxedRep Lifted@.
-- When no synonym gives the TYPE application, a family reduction can give
-- it.
representationFromKind :: TypeEnv -> Type -> Maybe Type
representationFromKind env kind =
  case kind of
    TyApp (TyCon name) representation
      | isWiredGhcTypes (tePrimPackage env) "TYPE" SortTypeConstructor name -> Just representation
    -- The body of a synonym is a different type, so the test needs no
    -- comparison of the two types.
    TyCon name
      | Just body <- Map.lookup name (teSynonyms env) ->
          representationFromKind env body
    _ ->
      case reduceType env kind of
        TyApp (TyCon name) representation
          | isWiredGhcTypes (tePrimPackage env) "TYPE" SortTypeConstructor name -> Just representation
        _
          -- A local kind equality can fix a kind variable. In @case
          -- eqTypeRep con (typeRep \@[]) of Just HRefl -> ...@, the
          -- argument @e@ of @con e@ has the kind variable @k@, and the
          -- match gives @k ~ Type@.
          | refined <- refineKind env kind,
            refined /= kind ->
              representationFromKind env refined
          | otherwise -> Nothing

repOf :: TypeEnv -> Type -> Maybe Type
repOf env ty = do
  kind <- typeOf env ty
  representation <- representationFromKind env kind
  -- Nominal evidence can fix the representation of a default method parameter.
  -- Use the FC evidence before the backend removes coercion parameters.
  pure $ case representation of
    TyVar {} -> refineKind env representation
    TyApp {} -> refineKind env representation
    _ -> representation

extendBinder :: TypeEnv -> Binder -> TypeEnv
extendBinder env binder =
  let !binders = Map.insert (binderName binder) (binderType binder) (teBinders env)
   in env {teBinders = binders}

-- | Put binders in scope with one new environment.
extendBinders :: TypeEnv -> [Binder] -> TypeEnv
extendBinders env binders =
  case binders of
    [] -> env
    _ ->
      let !scope' = List.foldl' (\scope binder -> Map.insert (binderName binder) (binderType binder) scope) (teBinders env) binders
       in env {teBinders = scope'}

substType :: Name -> Type -> Type -> Type
substType target replacement = go
  where
    -- A part without the variable stays the same object, so the result
    -- shares every part of the input that does not change.
    go ty =
      case ty of
        TyVar name
          | name == target -> replacement
          | otherwise -> ty
        TyCon {} -> ty
        TyLit {} -> ty
        TyApp function argument ->
          let !function' = go function
              !argument' = go argument
           in if sameObject function function' && sameObject argument argument' then ty else TyApp function' argument'
        TyFun r1 r2 argument result ->
          let !r1' = go r1
              !r2' = go r2
              !argument' = go argument
              !result' = go result
           in if sameObject r1 r1' && sameObject r2 r2' && sameObject argument argument' && sameObject result result' then ty else TyFun r1' r2' argument' result'
        TyForAll binder body -> quantified TyForAll binder body
        TyExists binder body -> quantified TyExists binder body
        TyEq left right ->
          let !left' = go left
              !right' = go right
           in if sameObject left left' && sameObject right right' then ty else TyEq left' right'
      where
        -- A forall type or an existential type. The first argument makes
        -- the type again.
        quantified quantifier binder body
          | binderName binder == target = rebuildQuantified quantifier ty binder (go (binderType binder)) body
          | binderName binder `elem` typeVariableNames replacement =
              let freshName = freshTypeVariableName (binderName binder) (target : typeVariableNames replacement <> typeVariableNames body)
                  freshBinder = binder {binderName = freshName, binderType = go (binderType binder)}
                  freshBody = substType (binderName binder) (TyVar freshName) body
               in quantifier freshBinder (go freshBody)
          | otherwise =
              let !kind' = go (binderType binder)
                  !body' = go body
               in if sameObject (binderType binder) kind' && sameObject body body' then ty else quantifier binder {binderType = kind'} body'

-- | A quantified type whose body stays, with a new kind of its binder when
-- the kind changed.
rebuildQuantified :: (Binder -> Type -> Type) -> Type -> Binder -> Type -> Type -> Type
rebuildQuantified quantifier ty binder kind' body
  | sameObject (binderType binder) kind' = ty
  | otherwise = quantifier binder {binderType = kind'} body

-- | Substitute types at the same time.
substTypes :: Map Name Type -> Type -> Type
substTypes = go
  where
    go current ty
      | Map.null current = ty
      | otherwise =
          case ty of
            TyVar name -> Map.findWithDefault ty name current
            TyCon {} -> ty
            TyLit {} -> ty
            TyApp function argument ->
              let !function' = go current function
                  !argument' = go current argument
               in if sameObject function function' && sameObject argument argument' then ty else TyApp function' argument'
            TyFun r1 r2 argument result ->
              let !r1' = go current r1
                  !r2' = go current r2
                  !argument' = go current argument
                  !result' = go current result
               in if sameObject r1 r1' && sameObject r2 r2' && sameObject argument argument' && sameObject result result' then ty else TyFun r1' r2' argument' result'
            TyForAll binder body -> quantified TyForAll binder body
            TyExists binder body -> quantified TyExists binder body
            TyEq left right ->
              let !left' = go current left
                  !right' = go current right
               in if sameObject left left' && sameObject right right' then ty else TyEq left' right'
          where
            -- A forall type or an existential type. The first argument
            -- makes the type again.
            quantified quantifier binder body
              | binderName binder `elem` concatMap typeVariableNames (Map.elems bodySubstitutions) =
                  let usedNames = Map.keys current <> concatMap typeVariableNames (Map.elems current) <> typeVariableNames body
                      freshName = freshTypeVariableName (binderName binder) usedNames
                      freshBinder = binder {binderName = freshName, binderType = go current (binderType binder)}
                      freshBody = substType (binderName binder) (TyVar freshName) body
                   in quantifier freshBinder (go (Map.delete freshName bodySubstitutions) freshBody)
              | otherwise =
                  let !kind' = go current (binderType binder)
                      !body' = go bodySubstitutions body
                   in if sameObject (binderType binder) kind' && sameObject body body' then ty else quantifier binder {binderType = kind'} body'
              where
                bodySubstitutions = Map.delete (binderName binder) current

typeVariableNames :: Type -> [Name]
typeVariableNames ty =
  case ty of
    TyVar name -> [name]
    TyCon {} -> []
    TyLit {} -> []
    TyApp function argument -> typeVariableNames function <> typeVariableNames argument
    TyFun r1 r2 argument result -> concatMap typeVariableNames [r1, r2, argument, result]
    TyForAll binder body -> binderName binder : typeVariableNames (binderType binder) <> typeVariableNames body
    TyExists binder body -> binderName binder : typeVariableNames (binderType binder) <> typeVariableNames body
    TyEq left right -> typeVariableNames left <> typeVariableNames right

freshTypeVariableName :: Name -> [Name] -> Name
freshTypeVariableName name used =
  case nameOrigin name of
    OriginLocal (Unique initial) -> choose (initial + 1)
    OriginTop {} -> name
  where
    choose unique =
      let candidate = name {nameOrigin = OriginLocal (Unique unique)}
       in if candidate `elem` used then choose (unique + 1) else candidate

-- | Unfold the synonyms of a type and reduce its type family applications.
reduceType :: TypeEnv -> Type -> Type
reduceType = reduceTypeWith True

viewForAll :: TypeEnv -> Type -> Maybe (Binder, Type)
viewForAll env ty =
  case ty of
    TyForAll {} -> view
    _
      | headCanReduce env ty -> view
      | otherwise -> Nothing
  where
    view =
      case reduceType env ty of
        TyForAll binder body -> Just (binder, body)
        _ -> Nothing

-- | The bodies of two quantified types with one name for the two binders,
-- and the binder with that name. The second body can name a free variable
-- that has the name of the first binder. Then the two binders get a new
-- name, thus that free variable does not become the bound variable.
sameBinderBodies :: Binder -> Type -> Binder -> Type -> (Binder, Type, Type)
sameBinderBodies binder1 body1 binder2 body2
  | name1 == name2 = (binder1, body1, body2)
  | typeUsesName name1 body2 =
      let fresh = freshTypeVariableName name1 (name2 : typeVariableNames body1 <> typeVariableNames body2)
       in (binder1 {binderName = fresh}, substType name1 (TyVar fresh) body1, substType name2 (TyVar fresh) body2)
  | otherwise = (binder1, body1, substType name2 (TyVar name1) body2)
  where
    name1 = binderName binder1
    name2 = binderName binder2

-- | The binder and the body of an existential type, under synonyms and
-- type family applications.
viewExists :: TypeEnv -> Type -> Maybe (Binder, Type)
viewExists env ty =
  case ty of
    TyExists binder body -> Just (binder, body)
    _
      | headCanReduce env ty ->
          case reduceType env ty of
            TyExists binder body -> Just (binder, body)
            _ -> Nothing
      | otherwise -> Nothing

viewFun :: TypeEnv -> Type -> Maybe (Type, Type, Type, Type)
viewFun env ty =
  case ty of
    -- A function type keeps the form of its representations, so a pass
    -- that copies them does not expand their synonyms.
    TyFun r1 r2 argument result -> Just (r1, r2, argument, result)
    _
      | headCanReduce env ty -> case reduceType env ty of
          TyFun r1 r2 argument result -> Just (r1, r2, argument, result)
          _ -> Nothing
      | otherwise -> Nothing

-- | The head of a type after its reduction. The type is reduced only when
-- the reduction can change the head.
reducedTypeHead :: TypeEnv -> Type -> Maybe Name
reducedTypeHead env ty
  | headCanReduce env ty = typeHead (reduceType env ty)
  | otherwise = typeHead ty

-- | The type after the leading binders of a foreign type.
foreignTypeBody :: TypeEnv -> Type -> Type
foreignTypeBody env ty =
  case viewForAll env ty of
    Just (_, body) -> foreignTypeBody env body
    Nothing -> ty

-- | The argument types of a foreign type after its binders, one for each arrow.
foreignArgumentTypes :: TypeEnv -> Type -> [Type]
foreignArgumentTypes env ty =
  case viewFun env ty of
    Just (_, _, argument, result) -> argument : foreignArgumentTypes env result
    Nothing -> []

-- | Unfold the synonyms of a type. A type family application stays as it
-- is, so the left-hand side of a family axiom keeps its shape.
reduceSynonyms :: TypeEnv -> Type -> Type
reduceSynonyms = reduceTypeWith False

-- | Reduce a type: unfold its synonyms, apply its type lambdas, make each
-- saturated arrow a function type, and, when the flag is set, rewrite each
-- family application with its equations. A type that has nothing to
-- reduce is the result as it is, so the walk makes no copy of it.
reduceTypeWith :: Bool -> TypeEnv -> Type -> Type
reduceTypeWith families env ty = fromMaybe ty (reduceChanged families env ty)

-- | The reduction of a type, or 'Nothing' when nothing in the type can
-- reduce: no part names a synonym, the arrow constructor or, when the flag
-- is set, a family, and no part applies a type lambda. One walk gives the
-- answer and the reduced parts, so no part is examined two times.
reduceChanged :: Bool -> TypeEnv -> Type -> Maybe Type
reduceChanged families env = go
  where
    -- The fields of a type are strict, so a reduced part is evaluated
    -- before it goes into its 'Just', and no thunk is made for it.
    go ty =
      case ty of
        TyVar {} -> Nothing
        TyLit {} -> Nothing
        TyCon name ->
          case Map.lookup name (teReducibleHeads env) of
            Just HeadSynonym -> Just $! reduce (unfoldType env ty)
            Just HeadFamily | families -> Just $! reduceFamily ty
            _
              | (families && builtinFamilyName name)
                  || isWiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor name ->
                  Just $! reduceFamily ty
              | otherwise -> Nothing
        TyApp function argument ->
          case go function of
            Just function' -> Just $! application function' argument (reduce argument)
            Nothing
              | TyForAll {} <- function -> Just $! application function argument argument
              | otherwise -> case go argument of
                  Just argument' -> Just $! application function argument argument'
                  Nothing -> Nothing
        TyFun r1 r2 argument result ->
          case go r1 of
            Just r1' -> Just $! TyFun r1' (reduce r2) (reduce argument) (reduce result)
            Nothing -> case go r2 of
              Just r2' -> Just $! TyFun r1 r2' (reduce argument) (reduce result)
              Nothing -> case go argument of
                Just argument' -> Just $! TyFun r1 r2 argument' (reduce result)
                Nothing -> case go result of
                  Just result' -> Just $! TyFun r1 r2 argument result'
                  Nothing -> Nothing
        -- The binder is in scope in the body. It can shadow a type
        -- variable of the environment, and a family reduction reads the
        -- kind of each variable that it matches.
        TyForAll binder body -> quantified TyForAll binder body
        TyExists binder body -> quantified TyExists binder body
        TyEq left right ->
          case go left of
            Just left' -> Just $! TyEq left' (reduce right)
            Nothing -> case go right of
              Just right' -> Just $! TyEq left right'
              Nothing -> Nothing
    -- A forall type or an existential type. The first argument makes the
    -- type again.
    quantified quantifier binder body =
      case go (binderType binder) of
        Just kind ->
          let binder' = binder {binderType = kind}
           in Just $! quantifier binder' (reduceTypeWith families (extendBinder env binder') body)
        Nothing -> case reduceChanged families (extendBinder env binder) body of
          Just body' -> Just $! quantifier binder body'
          Nothing -> Nothing
    -- An application whose function is reduced. A type lambda takes the
    -- argument as it is, before its reduction, and the result reduces
    -- again. Other functions take the reduced argument.
    application function argument reducedArgument =
      case function of
        TyForAll binder body -> reduce (substType (binderName binder) argument body)
        _ -> case saturatedArrow env (TyApp function reducedArgument) of
          -- The representations come from the kinds of the argument and
          -- the result, so they still need reduction.
          TyFun r1 r2 argument' result -> TyFun (reduce r1) (reduce r2) argument' result
          other -> reduceFamily other
    reduce = reduceTypeWith families env
    -- Only an application of a family can reduce. The test of the head
    -- is cheap, and most types fail it, so the reductions come after it.
    reduceFamily reduced
      | families,
        familyHeaded reduced,
        Just family <- typeHead reduced =
          reduceKnownFamily family reduced
      | otherwise = reduced
    -- Whether the head of the spine names a family. The test walks the
    -- spine and allocates nothing, so the head is taken only for the few
    -- types that pass it.
    familyHeaded reduced =
      case reduced of
        TyCon name -> Map.lookup name (teReducibleHeads env) == Just HeadFamily || builtinFamilyName name
        TyApp function _ -> familyHeaded function
        _ -> False
    reduceKnownFamily family reduced
      | Just result <- builtinFamily env reduced =
          reduceTypeWith families env result
      | Just equations <- Map.lookup family (teFamilyAxioms env),
        canMatchEquation env equations reduced,
        Just result <- applyFamilyEquations env (candidateEquations env equations reduced) reduced =
          reduceTypeWith families env result
      | otherwise = reduced

-- | Rewrite a family application with the first equation that matches it.
-- An earlier equation that does not match but is not apart from the
-- application blocks the later ones: @Assert 'True _ = ()@ may still
-- match @Assert (F g) msg@ once @F g@ reduces, so the catch-all
-- @Assert _ msg = msg@ after it must not fire. As in GHC's apartness
-- check, a type variable or a stuck family application in the
-- application unifies with any pattern.
applyFamilyEquations :: TypeEnv -> [AxiomDecl] -> Type -> Maybe Type
applyFamilyEquations env equations source = snd <$> select equations
  where
    select [] = Nothing
    select (equation : rest)
      | Just result <- applyNominalAxiom env equation source = Just (equation, result)
      -- An equation whose types match but whose binder kinds do not is
      -- apart from the application, as in GHC. The instance @JSON (f a) =
      -- f (JSON a)@ with @f :: Type -> Type@ does not block @JSON (Opts
      -- 'Auth)@ with @Opts :: CK -> Type@ (webauthn).
      | apartByKinds equation = select rest
      | axiomRole equation == Nominal,
        (patternHead, patternArguments) <- spine [] (reduceSynonyms env (axiomLeft equation)),
        (sourceHead, sourceArguments) <- spine [] source,
        patternHead == sourceHead,
        length patternArguments == length sourceArguments,
        couldUnifyAll (axiomBinders equation) patternArguments sourceArguments = do
          selected@(later, _) <- select rest
          -- A later equation can pass an earlier equation when the two are
          -- compatible, as in GHC: their left sides do not unify, or both
          -- give the same result under the unifier. The open instances
          -- @Eval (a && 'False) = 'False@ and @Eval ('True && b) = b@ of
          -- first-class-families unify with @a := 'True@ and @b := 'False@,
          -- thus @Eval ('True && F x)@ reduces to @F x@.
          -- As in GHC, the results must be the same without family
          -- reduction. A comparison that reduces families can come back
          -- here with a larger type each time: the catch-all
          -- @i + i' = Succ i + Pred i'@ of numtype-dk does not stop.
          guard (compatible equation later)
          pure selected
      | otherwise = select rest
    spine arguments (TyApp function argument) = spine (argument : arguments) function
    spine arguments headType = (headType, arguments)
    apartByKinds equation =
      axiomRole equation == Nominal
        && case matchAxiomTypes env (Map.fromList [(binderName binder, Nothing) | binder <- axiomBinders equation]) (reduceSynonyms env (axiomLeft equation)) source of
          Just substitution
            | all isJust (Map.elems substitution) ->
                case matchBinderKinds env (axiomBinders equation) substitution of
                  Nothing -> True
                  Just _ -> False
          _ -> False
    compatible earlier later =
      case unifyPatterns Map.empty [(reduceSynonyms env (axiomLeft earlier), reduceSynonyms env laterLeft)] of
        Nothing -> True
        Just unifier ->
          synonymsEqual
            (reduceSynonyms env (substTypes unifier (axiomRight earlier)))
            (reduceSynonyms env (substTypes unifier laterRight))
      where
        -- The two equations can use the same binder names. A prefix that
        -- a source name cannot have keeps the binders of each one apart.
        apart name = name {nameText = "$later$" <> nameText name}
        renaming = Map.fromList [(binderName binder, TyVar (apart (binderName binder))) | binder <- axiomBinders later]
        laterLeft = substTypes renaming (axiomLeft later)
        laterRight = substTypes renaming (axiomRight later)
        flexible = Set.fromList (map binderName (axiomBinders earlier) <> map (apart . binderName) (axiomBinders later))
        -- A first-order unifier of the binders of the two equations. Each
        -- binding is applied to the other bindings, thus the result is
        -- idempotent.
        unifyPatterns unifier pairs =
          case pairs of
            [] -> Just unifier
            (left, right) : rest ->
              case (substTypes unifier left, substTypes unifier right) of
                (left', right')
                  | left' == right' -> unifyPatterns unifier rest
                (TyVar name, other)
                  | Set.member name flexible -> bind name other >>= \next -> unifyPatterns next rest
                (other, TyVar name)
                  | Set.member name flexible -> bind name other >>= \next -> unifyPatterns next rest
                (TyApp function argument, TyApp function' argument') ->
                  unifyPatterns unifier ((function, function') : (argument, argument') : rest)
                (TyFun r1 r2 argument result, TyFun r1' r2' argument' result') ->
                  unifyPatterns unifier ([(r1, r1'), (r2, r2'), (argument, argument'), (result, result')] <> rest)
                (TyEq a b, TyEq a' b') ->
                  unifyPatterns unifier ((a, a') : (b, b') : rest)
                _ -> Nothing
          where
            bind name ty
              | typeUsesName name ty = Nothing
              | otherwise = Just (Map.insert name ty (Map.map (substType name ty) unifier))
    -- Structural equality of two types whose synonyms are unfolded. Bound
    -- type variables can have different names.
    synonymsEqual first second =
      case (first, second) of
        (TyForAll binder1 body1, TyForAll binder2 body2) ->
          synonymsEqual (binderType binder1) (binderType binder2)
            && synonymsEqual body1 (substType (binderName binder2) (TyVar (binderName binder1)) body2)
        (TyExists binder1 body1, TyExists binder2 body2) ->
          let (_, sameBody1, sameBody2) = sameBinderBodies binder1 body1 binder2 body2
           in synonymsEqual (binderType binder1) (binderType binder2) && synonymsEqual sameBody1 sameBody2
        (TyApp function1 argument1, TyApp function2 argument2) ->
          synonymsEqual function1 function2 && synonymsEqual argument1 argument2
        (TyFun r1a r2a a1 b1, TyFun r1b r2b a2 b2) ->
          and (zipWith synonymsEqual [r1a, r2a, a1, b1] [r1b, r2b, a2, b2])
        (TyEq a1 b1, TyEq a2 b2) -> synonymsEqual a1 a2 && synonymsEqual b1 b2
        _ -> first == second
    -- A pattern variable that occurs more than once, as @d@ in @d / d@,
    -- binds types that must unify with each other.
    couldUnifyAll binders patterns targets =
      case concat <$> zipWithM (bindings (extendBinders env binders)) patterns targets of
        Nothing -> False
        Just bound ->
          all
            consistent
            (Map.elems (Map.fromListWith (<>) [(name, [target]) | (name, target) <- bound]))
    consistent bound = and [typesCouldUnify left right | (left, rest) <- picks bound, right <- rest]
    picks values = case values of
      [] -> []
      value : rest -> (value, rest) : picks rest
    -- The types that the variables of a pattern bind when it unifies with
    -- a target.
    --
    -- Types of different kinds do not unify, as in GHC. The equation @W s
    -- (t (E s)) = ...@ with @t : (Type -> Type) -> Type@ is apart from @W s
    -- [a]@, thus it does not block the equation for @W s [a]@.
    bindings patternEnv patternType target =
      case (patternType, target) of
        (TyVar _, _) | kindsApart patternEnv patternType target -> Nothing
        (_, TyVar _) | kindsApart patternEnv patternType target -> Nothing
        (TyVar name, _) -> Just [(name, target)]
        (_, TyVar _) -> Just []
        (_, _) | isFamilyApplication target -> Just []
        (TyCon name, TyCon targetName) -> if name == targetName then Just [] else Nothing
        (TyLit _ literal, TyLit _ targetLiteral) -> if literal == targetLiteral then Just [] else Nothing
        -- A pattern @t a@ takes a type argument. It is apart from the
        -- application of a constructor to a kind argument, as @Void k@ is,
        -- because the kind of that constructor quantifies the argument.
        (TyApp (TyVar _) _, TyApp targetFunction _)
          | takesKindArgument targetFunction -> Nothing
        (TyApp function argument, TyApp targetFunction targetArgument) ->
          (<>) <$> bindings patternEnv function targetFunction <*> bindings patternEnv argument targetArgument
        (TyFun _ _ argument result, TyFun _ _ targetArgument targetResult) ->
          (<>) <$> bindings patternEnv argument targetArgument <*> bindings patternEnv result targetResult
        _ -> Nothing
    kindsApart patternEnv patternType target =
      case (typeOf patternEnv patternType, typeOf env target) of
        (Just patternKind, Just targetKind) ->
          not (typesCouldUnify (headerKindArrows env (reduceSynonyms env patternKind)) (headerKindArrows env (reduceSynonyms env targetKind)))
        _ -> False
    -- Whether two types that one pattern variable binds could become equal.
    typesCouldUnify left right
      | open left || open right = True
      | otherwise =
          case (left, right) of
            (TyCon name, TyCon name') -> name == name'
            (TyLit _ literal, TyLit _ literal') -> literal == literal'
            (TyApp function argument, TyApp function' argument') ->
              typesCouldUnify function function' && typesCouldUnify argument argument'
            (TyFun _ _ argument result, TyFun _ _ argument' result') ->
              typesCouldUnify argument argument' && typesCouldUnify result result'
            _ -> left == right
    open ty = case ty of
      TyVar _ -> True
      TyForAll {} -> True
      TyExists {} -> True
      _ -> isFamilyApplication ty
    takesKindArgument function =
      case reduceType env <$> typeOf env function of
        Just (TyForAll binder body) -> typeUsesName (binderName binder) body
        _ -> False
    isFamilyApplication ty =
      case typeHead ty of
        Just name -> isFamilyName env name
        Nothing -> False

-- | Whether a name is a type family, with or without an equation in scope.
-- To ask whether an application can reduce, use 'teReducibleHeads'.
isFamilyName :: TypeEnv -> Name -> Bool
isFamilyName env name = Map.member name (teFamilies env)

-- | Whether a type is the application of a type family to at most the
-- arguments that the family takes. Such an application is not injective.
-- With more arguments, it is an application of the saturated part, and that
-- application splits as each other application.
isSaturatedFamily :: TypeEnv -> Type -> Bool
isSaturatedFamily env ty =
  case (`Map.lookup` teFamilies env) =<< typeHead ty of
    Just arity -> length (typeArguments ty) <= arity
    Nothing -> False

-- | Whether a reduced type has no parts that an equality can give. It is a
-- saturated family application, or its head is not an injective constructor.
-- An application of a family to more arguments than it takes has parts.
hasNoInjectiveParts :: TypeEnv -> Type -> Bool
hasNoInjectiveParts env ty
  | maybe False (isFamilyName env) (typeHead ty) = isSaturatedFamily env ty
  | otherwise = headCanReduce env ty

-- | Whether a name is the head of a built-in type-literal family.
builtinFamilyName :: Name -> Bool
builtinFamilyName name =
  case nameOrigin name of
    OriginTop _ moduleName -> isTypeLitFamilyModule moduleName
    _ -> False

-- | The value of a built-in type-literal family -- the comparisons and the
-- arithmetic on naturals -- at literal arguments. The solver computes the
-- same functions, so a type it reduced compares equal to its result here.
-- The kind arguments of the family, if any, come before the literals.
--
-- An ordering result is a constructor of the family's result type, named
-- through the family's header so that it carries the package identity the
-- rest of the module uses, which is not the wired-in one.
builtinFamily :: TypeEnv -> Type -> Maybe Type
builtinFamily env ty =
  case spine [] ty of
    (TyCon family, arguments)
      | builtinFamilyName family,
        Just header <- Map.lookup family (teHeaders env),
        TyCon kindName <- resultType header,
        Just simplified <- simplifyTypeLitFamily (nameText family) literal (buildLiteral kindName) arguments ->
          Just simplified
      | builtinFamilyName family,
        (_, literalArguments@(TyLit _ _ : _)) <- break isLiteral arguments,
        Just literals <- traverse literal literalArguments -> do
          value <- evaluateTypeLitFamily (nameText family) literals
          header <- lookupHeaderType env family
          TyCon kindName <- pure (resultType header)
          case value of
            TypeLitSymbol symbol -> pure (TyLit kindName (TyLitSymbol symbol))
            TypeLitChar char -> pure (TyLit kindName (TyLitChar char))
            TypeLitNatural natural -> pure (TyLit kindName (TyLitNat natural))
            TypeLitOrdering ordering -> pure (TyCon (Name (T.pack (show ordering)) SortDataConstructor (nameOrigin kindName)))
    _ -> Nothing
  where
    buildLiteral kindName value = TyLit kindName $ case value of
      Tc.TyLitNat number -> TyLitNat number
      Tc.TyLitSymbol symbol -> TyLitSymbol symbol
      Tc.TyLitChar char -> TyLitChar char
    resultType header =
      case header of
        TyForAll _ body -> resultType body
        TyFun _ _ _ result -> resultType result
        result -> result
    spine arguments (TyApp function argument) = spine (argument : arguments) function
    spine arguments headType = (headType, arguments)
    isLiteral TyLit {} = True
    isLiteral _ = False
    literal argument =
      case argument of
        TyLit _ (TyLitNat value) -> Just (Tc.TyLitNat value)
        TyLit _ (TyLitSymbol value) -> Just (Tc.TyLitSymbol value)
        TyLit _ (TyLitChar value) -> Just (Tc.TyLitChar value)
        _ -> Nothing

-- | The function type of a saturated application of the arrow constructor.
-- The instantiation of a type variable with @(->)@ makes such an
-- application, and it is the same type as the function type.
saturatedArrow :: TypeEnv -> Type -> Type
saturatedArrow env ty =
  case ty of
    TyApp (TyApp (TyCon name) argument) result
      | isWiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor name,
        Just r1 <- repOf env argument,
        Just r2 <- repOf env result ->
          TyFun r1 r2 argument result
    _ -> ty

-- | Rewrite a type with a nominal family axiom whose left-hand side matches
-- it. The arguments of the type are already reduced.
applyNominalAxiom :: TypeEnv -> AxiomDecl -> Type -> Maybe Type
applyNominalAxiom env declaration source
  | axiomRole declaration /= Nominal = Nothing
  | otherwise = do
      substitution <- matchAxiomTypes env (Map.fromList [(binderName binder, Nothing) | binder <- axiomBinders declaration]) (reduceSynonyms env (axiomLeft declaration)) source
      resolved <- sequenceA =<< matchBinderKinds env (axiomBinders declaration) substitution
      pure (substTypes resolved (axiomRight declaration))

coercionEndpoints :: TypeEnv -> Coercion -> Maybe (Type, Type)
coercionEndpoints env coercion =
  case coercion of
    -- The type of the variable reduces first, as in the lint. A match on a
    -- GADT constructor binds @co : F a ~ (x ': xs)@ with a family on one
    -- side, and a projection of its arguments needs the reduct of @F a@.
    CoVar name ->
      case reduceType env <$> Map.lookup name (teBinders env) of
        Just (TyEq left right) -> Just (left, right)
        _ -> Nothing
    CoRefl ty -> Just (ty, ty)
    CoSym inner -> swap <$> coercionEndpoints env inner
    CoTrans first second -> do
      (left, middle) <- coercionEndpoints env first
      (middle', right) <- coercionEndpoints env second
      if typesEqual env middle middle' then Just (left, right) else Nothing
    CoApp function argument -> do
      (leftFunction, rightFunction) <- coercionEndpoints env function
      (leftArgument, rightArgument) <- coercionEndpoints env argument
      pure (TyApp leftFunction leftArgument, TyApp rightFunction rightArgument)
    CoNth index proof -> do
      endpoints <- coercionEndpoints env proof
      projectNominalArgument env index endpoints
    CoLeft proof -> fst <$> (projectApplication env =<< coercionEndpoints env proof)
    CoRight proof -> snd <$> (projectApplication env =<< coercionEndpoints env proof)
    CoKind proof -> do
      (left, right) <- coercionEndpoints env proof
      (,) <$> typeOf env left <*> typeOf env right
    CoFun domain range -> do
      (leftDomain, rightDomain) <- coercionEndpoints env domain
      (leftRange, rightRange) <- coercionEndpoints env range
      left <- TyFun <$> repOf env leftDomain <*> repOf env leftRange <*> pure leftDomain <*> pure leftRange
      right <- TyFun <$> repOf env rightDomain <*> repOf env rightRange <*> pure rightDomain <*> pure rightRange
      pure (left, right)
    -- The body can use the bound variable. For example, a function
    -- coercion in the body needs the kind of the variable for the
    -- representations of its sides. Thus, the variable is in scope, as
    -- in the lint.
    CoForAll binder body -> do
      (left, right) <- coercionEndpoints (extendBinder env binder) body
      pure (TyForAll binder left, TyForAll binder right)
    CoTyConApp name arguments -> do
      endpoints <- traverse (coercionEndpoints env) arguments
      pure (foldl TyApp (TyCon name) (map fst endpoints), foldl TyApp (TyCon name) (map snd endpoints))
    CoAxiom name arguments -> do
      declaration <- Map.lookup name (teAxioms env)
      if length arguments /= length (axiomBinders declaration)
        then Nothing
        else
          let substitution = Map.fromList (zip (map binderName (axiomBinders declaration)) arguments)
           in Just (substTypes substitution (axiomLeft declaration), substTypes substitution (axiomRight declaration))
  where
    swap (left, right) = (right, left)

-- | The right endpoint of a checked coercion. The result is the second
-- endpoint of 'coercionEndpoints'.
--
-- A composition needs only the target of its last part. The function does
-- not compare the middle types, because the lint does that. The type of a
-- nested case is the type of its innermost alternative. Thus each level
-- asks for the target of the same cast. In @recover-rtti@, the cast of a
-- match with 62 levels has a large proof, and the comparisons at each level
-- were the largest cost of the GRIN stage.
coercionTarget :: TypeEnv -> Coercion -> Maybe Type
coercionTarget env coercion =
  case coercion of
    CoSym inner -> coercionSource env inner
    CoTrans _ second -> coercionTarget env second
    CoApp function argument -> TyApp <$> coercionTarget env function <*> coercionTarget env argument
    CoTyConApp name arguments -> foldl TyApp (TyCon name) <$> traverse (coercionTarget env) arguments
    _ -> snd <$> coercionEndpoints env coercion

-- | The left endpoint of a checked coercion. See 'coercionTarget'.
coercionSource :: TypeEnv -> Coercion -> Maybe Type
coercionSource env coercion =
  case coercion of
    CoSym inner -> coercionTarget env inner
    CoTrans first _ -> coercionSource env first
    CoApp function argument -> TyApp <$> coercionSource env function <*> coercionSource env argument
    CoTyConApp name arguments -> foldl TyApp (TyCon name) <$> traverse (coercionSource env) arguments
    _ -> fst <$> coercionEndpoints env coercion

-- | Split both sides of an application equality into the function parts
-- and the argument parts. A saturated application of a family is not
-- injective, so it does not split. A family application with more
-- arguments than the family takes is an application of the saturated
-- part, and it splits: with @OpC :: Type -> Type -> Type@ of arity one,
-- @OpC rep rep ~ MemOp inner rep@ gives @OpC rep ~ MemOp inner@.
projectApplication :: TypeEnv -> (Type, Type) -> Maybe ((Type, Type), (Type, Type))
projectApplication env (left, right) =
  case (asApplication left, asApplication right) of
    (TyApp leftFunction leftArgument, TyApp rightFunction rightArgument)
      | not (isSaturatedFamily env left),
        not (isSaturatedFamily env right) ->
          Just ((leftFunction, rightFunction), (leftArgument, rightArgument))
    _ -> Nothing
  where
    -- A function type is an application of the arrow constructor. See
    -- 'saturatedArrow'.
    asApplication ty = case ty of
      TyFun _ _ argument result -> TyApp (TyApp (TyCon (wiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor)) argument) result
      _ -> ty

-- | Project equal nominal arguments from the same outer constructor.
-- Zero selects the last argument, after any implicit kind arguments.
--
-- Type equality reduces type family applications (see 'typesEqual'), so a
-- side can be a family application that reduces to a constructor
-- application. The type checker gives @nth 0 (co)@ for
-- @co : Append (x ': xs) r ~ (e ': r')@, because the left side reduces to
-- @x ': Append xs r@. Thus, when the written sides do not project, the
-- reduced sides are projected.
--
-- A side can also be the kind of a type constructor. For @co : Maybe ~ f@,
-- the type checker gives @nth 1 (kind co)@ as the proof of @Type ~ k@, and
-- the kind of @Maybe@ is @forall (a : Type). Type@. Thus such a kind is
-- projected as an arrow (see 'headerKindArrows').
projectNominalArgument :: TypeEnv -> Int -> (Type, Type) -> Maybe (Type, Type)
projectNominalArgument env index (left, right) =
  projectWrittenNominalArgument env index (left, right)
    <|> projectWrittenNominalArgument env index (projectable left, projectable right)
  where
    projectable = headerKindArrows env . reduceType env

projectWrittenNominalArgument :: TypeEnv -> Int -> (Type, Type) -> Maybe (Type, Type)
projectWrittenNominalArgument env index (left, right)
  | index < 0 = Nothing
  | otherwise = case (left, right) of
      (TyFun _ _ leftDomain leftRange, TyFun _ _ rightDomain rightRange) ->
        select [leftDomain, leftRange] [rightDomain, rightRange]
      _ -> case (spine [] left, spine [] right) of
        ((TyCon leftHead, leftArgs), (TyCon rightHead, rightArgs))
          | leftHead == rightHead ->
              -- Only the arguments after those that a family takes are
              -- equal.
              select (extraArguments leftHead leftArgs) (extraArguments leftHead rightArgs)
        _ -> Nothing
  where
    extraArguments = drop . (\name -> Map.findWithDefault 0 name (teFamilies env))
    select leftArgs rightArgs
      | length leftArgs == length rightArgs && index < length leftArgs =
          Just (reverse leftArgs !! index, reverse rightArgs !! index)
      | otherwise = Nothing
    spine args (TyApp function argument) = spine (argument : args) function
    spine args headType = (headType, args)

applyRepresentationalAxiom :: TypeEnv -> AxiomDecl -> Type -> Maybe Type
applyRepresentationalAxiom env declaration source =
  snd <$> matchRepresentationalAxiom env declaration source

-- | Match the left-hand side of a representational axiom against a type.
-- Returns the arguments that instantiate the axiom binders, in binder
-- order, and the right-hand side under them. The arguments are what a
-- @CoAxiom@ that unfolds this type needs, so a caller that has to name
-- the coercion, and not only the type it reveals, uses this.
matchRepresentationalAxiom :: TypeEnv -> AxiomDecl -> Type -> Maybe ([Type], Type)
matchRepresentationalAxiom env declaration source
  | axiomRole declaration /= Representational = Nothing
  | otherwise = do
      substitution <- matchAxiomTypes env (Map.fromList [(binderName binder, Nothing) | binder <- axiomBinders declaration]) (reduceType env (axiomLeft declaration)) (reduceType env source)
      resolved <- sequenceA =<< matchBinderKinds env (axiomBinders declaration) substitution
      arguments <- traverse (\binder -> Map.lookup (binderName binder) resolved) (axiomBinders declaration)
      pure (arguments, substTypes resolved (axiomRight declaration))

-- | Bind the axiom binders that only the kinds of other binders mention.
-- In @Indexed k1 (t a) i ~ Indexed (k0 -> k1) t ...@ with @t : k0 -> k1@
-- and @a : k0@, the left-hand side names @k0@ only in those kinds, so a
-- match of the type gives no @k0@. The kind of the type that a binder
-- matched gives it. A binder whose known kind does not match its kind in
-- the axiom rejects the match, as in GHC: @t a@ does not match @Void k@,
-- whose @k@ is a kind argument, because @Void@ has no function kind.
matchBinderKinds :: TypeEnv -> [Binder] -> Map Name (Maybe Type) -> Maybe (Map Name (Maybe Type))
matchBinderKinds env binders = go (length binders)
  where
    go fuel substitution = do
      next <- foldM matchKind substitution binders
      if fuel <= 0 || next == substitution then Just next else go (fuel - 1) next
    matchKind substitution binder =
      case Map.lookup (binderName binder) substitution of
        Just (Just actual)
          | Just actualKind <- typeOf env actual ->
              matchAxiomKinds env substitution (reduceSynonyms env (binderType binder)) (headerKindArrows env (reduceSynonyms env actualKind))
        _ -> Just substitution

-- | A header binds every parameter with a quantifier, so a partial
-- application has a kind like @forall (a : k). Type@. When the quantified
-- variable is not used, this kind is @k -> Type@ ('kindFunctionsEqual'),
-- which is the form the axioms use.
headerKindArrows :: TypeEnv -> Type -> Type
headerKindArrows env = asArrows
  where
    asArrows kind =
      case kind of
        TyForAll quantified body
          | not (typeUsesName (binderName quantified) body) ->
              TyFun liftedRep liftedRep (binderType quantified) (asArrows body)
        TyFun r1 r2 argument result -> TyFun r1 r2 argument (asArrows result)
        _ -> kind
    liftedRep =
      TyApp
        (TyCon (wiredGhcTypes (tePrimPackage env) "BoxedRep" SortDataConstructor))
        (TyCon (wiredGhcTypes (tePrimPackage env) "Lifted" SortDataConstructor))

-- | Match an axiom left-hand side against a type. The substitution holds
-- the axiom binders; a bound binder must match an equal type again.
--
-- Kinds are erased, thus local evidence can make two kinds equal
-- ('kindsEqual'). A binder that an equation names in two kind arguments can
-- match two such kinds. With @HeadLoT \@k \@ks ('(:&&:) \@k \@ks a as) = a@,
-- a match on @as ~ (:&&:) \@Type \@k0 a as1@ gives @HeadLoT \@Type \@tys
-- ((:&&:) \@Type \@k0 a as1)@ and the evidence @tys ~ k0@.
matchAxiomTypes :: TypeEnv -> Map Name (Maybe Type) -> Type -> Type -> Maybe (Map Name (Maybe Type))
matchAxiomTypes = matchAxiomWith False

-- | 'matchAxiomTypes' for the kind of an axiom binder.
matchAxiomKinds :: TypeEnv -> Map Name (Maybe Type) -> Type -> Type -> Maybe (Map Name (Maybe Type))
matchAxiomKinds = matchAxiomWith True

matchAxiomWith :: Bool -> TypeEnv -> Map Name (Maybe Type) -> Type -> Type -> Maybe (Map Name (Maybe Type))
matchAxiomWith inKind env = matchTypes inKind
  where
    -- The flag says whether the types are in a kind argument.
    matchTypes isKind substitution patternType actualType =
      case patternType of
        TyVar name
          | Just current <- Map.lookup name substitution ->
              case current of
                Nothing -> Just (Map.insert name (Just actualType) substitution)
                Just previous
                  | typesEqual env previous actualType -> Just substitution
                  | isKind, kindsEqual withoutFamilies previous actualType -> Just substitution
                  | otherwise -> Nothing
        TyVar name ->
          case actualType of
            TyVar actualName | name == actualName -> Just substitution
            _ -> Nothing
        TyCon name ->
          case actualType of
            TyCon actualName | name == actualName -> Just substitution
            _ -> Nothing
        -- A literal matches an equal literal of the same sort. The kind
        -- name follows from the sort, so the values decide.
        TyLit _ literal ->
          case actualType of
            TyLit _ actualLiteral | literal == actualLiteral -> Just substitution
            _ -> Nothing
        TyApp function argument ->
          case actualType of
            TyApp actualFunction actualArgument
              | not (splitsFamilyApplication patternType actualType) ->
                  matchTypes isKind substitution function actualFunction
                    >>= \next -> matchTypes (isKind || takesKind function) next argument actualArgument
            _ -> Nothing
        TyFun r1 r2 argument result ->
          case actualType of
            TyFun actualR1 actualR2 actualArgument actualResult ->
              matchTypes isKind substitution r1 actualR1
                >>= \s1 ->
                  matchTypes isKind s1 r2 actualR2
                    >>= \s2 ->
                      matchTypes isKind s2 argument actualArgument
                        >>= \s3 -> matchTypes isKind s3 result actualResult
            _ -> Nothing
        TyForAll {} -> Nothing
        TyExists {} -> Nothing
        TyEq left right ->
          case actualType of
            TyEq actualLeft actualRight ->
              matchTypes isKind substitution left actualLeft
                >>= \next -> matchTypes isKind next right actualRight
            _ -> Nothing

    -- The evidence can have a family application. A reduction of it would
    -- match an equation here again, and the match would not stop.
    withoutFamilies = env {teFamilyAxioms = Map.empty}

    -- Whether the next argument of a constructor application is a kind.
    takesKind function =
      case typeHead function of
        Just name
          | Just header <- lookupTypeHeader env name ->
              let count = length (typeArguments function)
               in or (drop count (dependentArgumentPositions header (count + 1)))
        _ -> False

    -- A family application is equal to the type that it reduces to. It is
    -- not an application of its head. Thus the pattern @f x@ of @Defined (f
    -- x) = Defined f@ does not match a stuck @F s@, and @f@ does not get the
    -- bare @F@. Only a pattern with the same family head matches a family
    -- application, as the left side of an axiom of that family. An
    -- over-applied family, as @F s b@ for @F@ with one argument, is an
    -- application of @F s@.
    splitsFamilyApplication patternType actualType =
      isSaturatedFamily env actualType && typeHead patternType /= typeHead actualType

-- | Reduce the type synonyms and the type family applications of two types,
-- then compare their structure. Local evidence can equate representations
-- and the kind arguments of a type constructor.
typesEqual :: TypeEnv -> Type -> Type -> Bool
typesEqual env left right =
  -- The comparison is reflexive, so two types of one form need no
  -- reduction.
  left == right || reducedLeft == reducedRight || eq reducedLeft reducedRight
  where
    -- The comparison of the two reduced types is only a short way. Most
    -- types that are equal have one form after the reduction, for example
    -- @Type@ and @TYPE LiftedRep@, and this test reads no binder. For
    -- different forms, 'eq' still decides. It examines each binder in
    -- scope for local evidence, so its cost increases with the number of
    -- the binders in scope.
    reducedLeft = reduceType env left
    reducedRight = reduceType env right
    -- Most scopes have no local evidence. Then the representations of
    -- the two types need no kind. The test must not reduce the evidence.
    -- The evidence @Compare a b ~ 'LT@ needs the match of the equation
    -- @Compare a a@, and that match compares @a@ with @b@ here again.
    canHaveEvidence = any (canGiveEquality env) (teBinders env)
    evidence = localEqualities env
    arrow = functionArrowConstructor (tePrimPackage env)
    eq first second
      | canHaveEvidence, runtimeRepresentationsEqual env evidence first second = True
    -- The kind arguments of a type constructor are erased like every
    -- other kind, so local nominal evidence may equate them. Its value
    -- type arguments still require a cast.
    eq first second
      | (TyCon headName, arguments1) <- spine [] first,
        (TyCon headName2, arguments2) <- spine [] second,
        headName == headName2,
        length arguments1 == length arguments2,
        Just header <- lookupTypeHeader env headName,
        let dependent = dependentArgumentPositions header (length arguments1),
        or dependent =
          and (zipWith3 argumentEqual dependent arguments1 arguments2)
      where
        argumentEqual isKind a b = eq a b || (isKind && kindsEqual env a b)
        spine args (TyApp function argument) = spine (argument : args) function
        spine args headType = (headType, args)
    eq (TyVar a) (TyVar b) = a == b
    eq (TyCon a) (TyCon b) = a == b
    eq (TyLit kind1 literal1) (TyLit kind2 literal2) = kind1 == kind2 && literal1 == literal2
    eq (TyApp function1 argument1) (TyApp function2 argument2) =
      eq function1 function2 && eq argument1 argument2
    eq (TyFun r1a r2a a1 b1) (TyFun r1b r2b a2 b2) =
      eq r1a r1b && eq r2a r2b && eq a1 a2 && eq b1 b2
    -- A saturated arrow application is the function type. Its
    -- representations follow from the argument and the result, so the
    -- comparison does not need them.
    eq (TyFun _ _ a1 b1) (TyApp (TyApp (TyCon name) a2) b2)
      | name == arrow = eq a1 a2 && eq b1 b2
    eq (TyApp (TyApp (TyCon name) a1) b1) (TyFun _ _ a2 b2)
      | name == arrow = eq a1 a2 && eq b1 b2
    eq (TyForAll binder1 body1) (TyForAll binder2 body2) =
      eq (binderType binder1) (binderType binder2)
        && typesEqual (extendBinder env binder1) body1 (substType (binderName binder2) (TyVar (binderName binder1)) body2)
    eq (TyExists binder1 body1) (TyExists binder2 body2) =
      let (binder, sameBody1, sameBody2) = sameBinderBodies binder1 body1 binder2 body2
       in eq (binderType binder1) (binderType binder2) && typesEqual (extendBinder env binder) sameBody1 sameBody2
    eq (TyEq a1 b1) (TyEq a2 b2) = eq a1 a2 && eq b1 b2
    eq _ _ = False

-- | Local nominal evidence can equate runtime representations in kinds
-- and FUN annotations. Equality between value types still requires a cast.
-- The caller gives the 'localEqualities' of the environment.
runtimeRepresentationsEqual :: TypeEnv -> [(Type, Type)] -> Type -> Type -> Bool
runtimeRepresentationsEqual env evidence left right =
  isRuntimeRepresentation left
    && isRuntimeRepresentation right
    && connected Set.empty left
  where
    isRuntimeRepresentation ty =
      fmap (reduceType env) (typeOf env ty) == Just (TyCon (runtimeRepConstructor (tePrimPackage env)))
    equalities =
      [ (reduceType env first, reduceType env second)
      | (first, second) <- evidence,
        isRuntimeRepresentation first,
        isRuntimeRepresentation second
      ]
    connected visited current
      | current == right = True
      | Set.member current visited = False
      | otherwise =
          any
            (connected (Set.insert current visited))
            [ next
            | (first, second) <- equalities,
              next <- [second | current == first] <> [first | current == second]
            ]

-- | The equalities that the local nominal evidence in scope gives.
--
-- Evidence that a type variable is equal to a type also equates their
-- kinds. The heterogeneous given @v ~~ v'@ with @v : k -> TYPE rep@ and
-- @v' : Type -> Type@ gives @k ~ Type@ and @rep ~ LiftedRep@. The given
-- @x ~~ (a -> b)@ with @x : TYPE rep@ gives @rep ~ LiftedRep@.
--
-- Evidence that two arrow kinds are equal also equates their parts. The
-- kind equality @k1 -> k2 -> k ~ Type -> Type -> Type@ of a match on
-- @HRefl@ gives @k1 ~ Type@, @k2 ~ Type@ and @k ~ Type@. The same is true
-- for two applications of one injective type constructor. The equality
-- @'[k] ~ '[Type]@ gives @k ~ Type@.
--
-- A dictionary has the evidence of its superclasses in its fields. See
-- 'evidenceEqualities'.
localEqualities :: TypeEnv -> [(Type, Type)]
localEqualities env = impliedEqualities env (fst (localEvidence env))

-- | The equalities of the binders in scope, and the types of the binders
-- and fields that are a type family application which does not reduce.
localEvidence :: TypeEnv -> ([(Type, Type)], [Type])
localEvidence env = foldMap (evidenceEqualities env) (Map.elems (teBinders env))

-- | The equalities, with those of their parts and of their kinds.
impliedEqualities :: TypeEnv -> [(Type, Type)] -> [(Type, Type)]
impliedEqualities env equalities =
  concat
    [ (left, right) : arrowEqualities left right <> variableKindEqualities left right <> applicationEqualities env left right <> injectiveParts env left right
    | (left, right) <- equalities
    ]
  where
    -- An equality of two types is also an equality of their kinds. Two
    -- constructor applications have the same kind. A type variable and a
    -- type family application that does not reduce can have another kind
    -- than the other side, as in @Interpret a x ~~ Interpret b x@ with @a ::
    -- Atom k1@ and @b :: Atom k2@.
    variableKindEqualities left right
      | hasOpenKind left || hasOpenKind right = kindEqualities env left right
      | otherwise = []
    hasOpenKind ty =
      case ty of
        TyVar {} -> True
        _ -> case typeHead ty of
          Just name -> isFamilyName env name
          Nothing -> False
    arrowEqualities left@TyFun {} right@TyFun {} = splitKinds env (reduceType env left) (reduceType env right)
    arrowEqualities _ _ = []

-- | The equalities that a value of a type is evidence for. The type can be
-- an equality or a dictionary with an equality in its fields. With @class (k
-- ~ Type) => C k@, a dictionary of @C k@ gives @k ~ Type@. A dictionary of
-- the constraint tuple @(k ~ Type, Show a)@ gives it too.
--
-- A class can be its own superclass through other classes, so a path of the
-- search has each class at most 'superClassFuel' times. A field that is a
-- parameter of the class has a part of the type, so it does not count.
--
-- The second result has the types that can become an equality or a
-- dictionary when other equalities rewrite them. An example is the
-- constraint @CF x k@ with the type family @CF@.
evidenceEqualities :: TypeEnv -> Type -> ([(Type, Type)], [Type])
evidenceEqualities env = evidence []
  where
    evidence seen ty
      | canBeEquality env ty = equalities seen (reduceType env ty)
      | otherwise = fields seen ty
    equalities seen ty =
      case ty of
        TyEq left right -> ([(left, right)], [])
        TyApp (TyApp function left) right
          | Just name <- typeHead function, isEqualityDictionary env name -> ([(left, right)], [])
        _
          | maybe False (isFamilyName env) (typeHead ty) -> ([], [ty])
          | otherwise -> fields seen ty
    fields seen ty =
      case typeHead ty of
        Just name
          | length (filter (== name) seen) < superClassFuel,
            Just header <- lookupHeaderType env =<< evidenceConstructor env name,
            let (parameters, types) = dictionaryFields header,
            let instantiation = Map.fromList (zip parameters (typeArguments ty)) ->
              foldMap (\field -> evidence (if isParameter field then seen else name : seen) (substTypes instantiation field)) types
        _ -> ([], [])
    isParameter field =
      case field of
        TyVar {} -> True
        _ -> False

-- | How many times one path through the superclasses of a dictionary can
-- have the same class. The type checker uses the same number.
superClassFuel :: Int
superClassFuel = 3

-- | The constructor of a dictionary type, if a field of it can be evidence
-- for an equality. The equality can also be in the dictionary of a
-- superclass. System FC does not show which fields are superclasses, so a
-- field with a variable at its head counts, as in a constraint tuple.
evidenceConstructor :: TypeEnv -> Name -> Maybe Name
evidenceConstructor env =
  evidenceConstructorWith (isEqualityDictionary env) (isFamilyName env) (\name -> Map.lookup name (teDataCons env)) (lookupHeaderType env)

-- | 'evidenceConstructor' with the tests for the equality dictionaries and
-- for the type families, the constructors of a type, and the headers.
evidenceConstructorWith :: (Name -> Bool) -> (Name -> Bool) -> (Name -> Maybe [Name]) -> (Name -> Maybe Type) -> Name -> Maybe Name
evidenceConstructorWith isEquality isFamily constructorsOf headerOf = search Set.empty
  where
    search seen name
      | isDictionaryType name,
        Set.notMember name seen,
        not (isEquality name),
        Just [constructor] <- constructorsOf name,
        Just header <- headerOf constructor,
        any (canHold (Set.insert name seen)) (snd (dictionaryFields header)) =
          Just constructor
      | otherwise = Nothing
    canHold seen field =
      case field of
        TyEq {} -> True
        TyVar {} -> True
        TyApp function _
          | hasVariableHead function -> True
        _ -> case typeHead field of
          Just name -> isEquality name || isFamily name || isJust (search seen name)
          Nothing -> False
    hasVariableHead ty =
      case ty of
        TyVar {} -> True
        TyApp function _ -> hasVariableHead function
        _ -> False

-- | Whether a name is the type of the dictionaries of a class.
isDictionaryType :: Name -> Bool
isDictionaryType name = nameSort name == SortTypeConstructor && "$Dict$" `T.isPrefixOf` nameText name

-- | The parameters and the types of the fields in the header of a
-- dictionary constructor.
dictionaryFields :: Type -> ([Name], [Type])
dictionaryFields header =
  case header of
    TyForAll binder body -> let (parameters, fields) = dictionaryFields body in (binderName binder : parameters, fields)
    TyFun _ _ field rest -> let (parameters, fields) = dictionaryFields rest in (parameters, field : fields)
    _ -> ([], [])

-- | The equalities of the parts of the kinds of two equal types.
kindEqualities :: TypeEnv -> Type -> Type -> [(Type, Type)]
kindEqualities env left right =
  case (typeOf env left, typeOf env right) of
    (Just leftKind, Just rightKind) -> splitKinds env (reduceType env leftKind) (reduceType env rightKind)
    _ -> []

-- | The equalities of the parts of two equal kinds. A type family is not
-- injective, so @G x ~ G y@ gives no equality of @x@ and @y@.
splitKinds :: TypeEnv -> Type -> Type -> [(Type, Type)]
splitKinds env = split
  where
    split first second
      | first == second = []
    split (TyFun r1 r2 argument1 result1) (TyFun r1' r2' argument2 result2) =
      concat (zipWith split [r1, r2, argument1, result1] [r1', r2', argument2, result2])
    split first@(TyApp function1 argument1) second@(TyApp function2 argument2)
      | not (hasNoInjectiveParts env first || hasNoInjectiveParts env second) =
          split function1 function2 <> split argument1 argument2
    split first second = [(first, second)]

-- | The equalities of the parts of two equal applications, and of the kinds
-- of these parts. A match on @App :: Rep f -> Rep a -> Rep (f a)@ with @f ::
-- k -> Type@ gives @f a ~ (b -> c)@. The parts are @f ~ (->) b@ and @a ~
-- c@, and their kinds give @k ~ Type@. The application of a variable can
-- have parts with other kinds than those of the other side. So can a family
-- application with more arguments than the family takes. With @F \@k Int ::
-- k -> Type@, the equality @F \@k Int a ~ Maybe Bool@ gives @k ~ Type@.
applicationEqualities :: TypeEnv -> Type -> Type -> [(Type, Type)]
applicationEqualities env left right
  | hasOpenHead left || hasOpenHead right,
    Just ((leftFunction, rightFunction), (leftArgument, rightArgument)) <- projectApplication env (left, right) =
      equalities leftFunction rightFunction
        <> equalities leftArgument rightArgument
        <> applicationEqualities env leftFunction rightFunction
  | otherwise = []
  where
    equalities leftPart rightPart = (leftPart, rightPart) : kindEqualities env leftPart rightPart
    -- 'projectApplication' does not split a saturated family application.
    hasOpenHead ty =
      case ty of
        TyApp function _ -> isOpenHead function
        _ -> False
    isOpenHead ty =
      case ty of
        TyVar {} -> True
        TyCon name -> isFamilyName env name
        TyApp function _ -> isOpenHead function
        _ -> False

-- | Whether the reduction of a type can give an equality. The test reads
-- only the head of the type and reduces nothing. A scope has many
-- binders, and nearly all of them fail this test.
canBeEquality :: TypeEnv -> Type -> Bool
canBeEquality env ty =
  case ty of
    TyEq {} -> True
    _ -> headCanReduce env ty || maybe False (isEqualityDictionary env) (typeHead ty)

-- | Whether a value of the type can give an equality: the type is an
-- equality, or a dictionary with an equality in its fields.
canGiveEquality :: TypeEnv -> Type -> Bool
canGiveEquality env ty = canBeEquality env ty || isJust (evidenceConstructor env =<< typeHead ty)

-- | Whether a name is the dictionary type of the class @~@ or @~~@. A type
-- family can give such a constraint. With @Interpret ('Kon (~~) ':@: a
-- ':@: b) x = Interpret a x ~~ Interpret b x@ of @kind-generics@, the
-- evidence of the constraint is a dictionary and not a coercion.
isEqualityDictionary :: TypeEnv -> Name -> Bool
isEqualityDictionary env name =
  any (\text -> isWiredGhcTypes (tePrimPackage env) text SortTypeConstructor name) ["$Dict$~~", "$Dict$~"]

-- | Whether the reduction of a type can change the outermost form of the
-- type or its head: the head is a synonym, a family, the arrow constructor
-- or an applied type lambda. The test reads only the head of the type and
-- reduces nothing.
headCanReduce :: TypeEnv -> Type -> Bool
headCanReduce env ty =
  case ty of
    TyCon name -> canReduce name
    TyApp function _ -> reducibleHead function
    _ -> False
  where
    canReduce name =
      Map.member name (teReducibleHeads env)
        || builtinFamilyName name
        || isWiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor name
    reducibleHead function =
      case function of
        TyApp inner _ -> reducibleHead inner
        TyCon name -> canReduce name
        TyForAll {} -> True
        _ -> False

-- | Which of the first @count@ parameters of a type constructor header
-- are dependent: a later binder's kind or the result kind mentions them.
-- Those positions take kinds, the others take types.
dependentArgumentPositions :: Type -> Int -> [Bool]
dependentArgumentPositions = go
  where
    go _ 0 = []
    go (TyForAll binder body) remaining = typeUsesName (binderName binder) body : go body (remaining - 1)
    go (TyFun _ _ _ result) remaining = False : go result (remaining - 1)
    go _ remaining = replicate remaining False

-- | Equality between kinds. Two shapes count as the same kind beyond
-- structural equality:
--
-- * A type constructor's header binds every parameter with a forall, so a
--   partial application such as @Sum f g@ has the kind
--   @forall (p : Type). Type@ while a binder annotated @Type -> Type@ has a
--   FUN kind; the two describe the same non-dependent kind function.
--
-- * Kinds are erased, so local nominal evidence such as the
--   @k ~ (Type -> Type)@ a GADT match binds may equate them without a cast,
--   as it already does for runtime representations. Equality between the
--   types of values still requires a cast.
kindsEqual :: TypeEnv -> Type -> Type -> Bool
kindsEqual env expected actual =
  same expected actual || same (refineKind env expected) (refineKind env actual)
  where
    same first second = typesEqual env first second || kindFunctionsEqual env first second

-- | Rewrite the type variables and the type family applications of a kind
-- with the local nominal evidence that equates them to another type. With
-- the evidence @G x ~ Type@, the kind @G x@ becomes @Type@.
--
-- Two equalities of the same left side give more equalities. The evidence
-- @as ~ (b1 : bs1)@ and @as ~ (b2 : bs2)@ of two matches gives @bs1 ~ bs2@.
-- The evidence @k2 ~ k1@ and @k2 ~ Type@ gives @k1 ~ Type@. If neither side
-- of an equality can be a left side, its parts give the equalities.
--
-- The equalities can also rewrite the type of a binder to an equality. With
-- @type instance CF Int k = (k ~ Type)@, the evidence @x ~ Int@ and @CF x k@
-- gives @k ~ Type@.
refineKind :: TypeEnv -> Type -> Type
refineKind env = refineKindWith env (settle (length stuckTypes) equalities)
  where
    (equalities, stuckTypes) = localEvidence env
    settle :: Int -> [(Type, Type)] -> [(Type, Type)]
    settle fuel known
      | fuel <= 0 || null new = implied
      | otherwise = settle (fuel - 1) (known <> new)
      where
        implied = impliedEqualities env known
        new = filter (`notElem` known) (concatMap (fst . evidenceEqualities env . refineKindWith env implied) stuckTypes)

-- | 'refineKind' with the given equalities.
refineKindWith :: TypeEnv -> [(Type, Type)] -> Type -> Type
refineKindWith env equalities ty
  -- A type without a variable and without a type family stays as it is.
  -- Such a type, as @BoxedRep Lifted@, is the usual case, and the test does
  -- not reduce the type of each binder in scope.
  | not (hasOpenPart ty) = ty
  | Map.null rules = ty
  | otherwise = go (Map.size rules + 1) ty
  where
    hasOpenPart part = hasTypeVariable part || hasFamily part
    hasFamily part =
      case part of
        TyCon name -> isFamilyName env name
        TyApp function argument -> hasFamily function || hasFamily argument
        TyFun r1 r2 argument result -> any hasFamily [r1, r2, argument, result]
        TyEq left right -> hasFamily left || hasFamily right
        _ -> False
    hasPart part whole =
      part == whole
        || case whole of
          TyApp function argument -> hasPart part function || hasPart part argument
          TyFun r1 r2 argument result -> any (hasPart part) [r1, r2, argument, result]
          TyEq left right -> hasPart part left || hasPart part right
          TyForAll _ body -> hasPart part body
          TyExists _ body -> hasPart part body
          _ -> False
    isFamily = maybe False (isFamilyName env) . typeHead
    rules = Map.fromListWith preferConstructor (definitions <> joined [] definitions)
    substitution = Map.fromList [(name, other) | (TyVar name, other) <- Map.toList rules]
    -- The rules for the variables also rewrite the left side of a family.
    families = closeKeys (Map.size rules) (Map.fromListWith preferConstructor [(rewriteVariables family, other) | (family, other) <- Map.toList rules, isFamily family])
    -- The rules for the families also rewrite the arguments of the left
    -- side of another family. The rule for the left side as it was stays.
    closeKeys :: Int -> Map Type Type -> Map Type Type
    closeKeys fuel known
      | fuel <= 0 || Map.keysSet next == Map.keysSet known = known
      | otherwise = closeKeys (fuel - 1) next
      where
        next = Map.unionWith preferConstructor known (Map.fromListWith preferConstructor [(rewritten, other) | (family, other) <- Map.toList known, let rewritten = replaceParts known family, rewritten /= family])
    rewriteVariables = repeated (Map.size substitution + 1) (substTypes substitution)
    definitions = concatMap definition equalities
    definition (left, right) =
      case orient left right of
        [] | left /= right -> concatMap definition (injectiveParts env left right <> applicationEqualities env left right)
        oriented -> [(from, other) | (from, other) <- oriented, not (occursIn from other)]
    occursIn from other =
      case from of
        TyVar name -> typeUsesName name other
        _ -> hasPart from other
    joined _ [] = []
    joined seen (new@(from, other) : rest)
      | new `elem` seen = joined seen rest
      | otherwise =
          let implied = concat [concatMap definition ((other, earlier) : injectiveParts env other earlier <> applicationEqualities env other earlier) | (earlierFrom, earlier) <- seen, earlierFrom == from]
           in implied <> joined (new : seen) (rest <> implied)
    -- Two variables rewrite the greater name to the smaller one, so both
    -- sides of a comparison reach the same representative.
    orient (TyVar left) (TyVar right)
      | left == right = []
      | left > right = [(TyVar left, TyVar right)]
      | otherwise = [(TyVar right, TyVar left)]
    orient left@TyVar {} right = [(left, right)]
    orient left right@TyVar {} = [(right, left)]
    orient left right
      | left == right = []
      | isFamily left, not (isFamily right) || left > right = [(left, right)]
      | isFamily right = [(right, left)]
      | otherwise = []
    preferConstructor first second =
      case first of
        TyVar {} -> second
        _
          | isFamily first, not (isVariable second) -> second
          | otherwise -> first
    isVariable part =
      case part of
        TyVar {} -> True
        _ -> False
    go fuel = repeated fuel (replaceFamilies . substTypes substitution)
    repeated :: Int -> (Type -> Type) -> Type -> Type
    repeated fuel step current
      | fuel <= 0 || next == current = current
      | otherwise = repeated (fuel - 1) step next
      where
        next = step current
    -- A binder can have the name of a variable in a left side, so the
    -- rewrite does not go below a binder.
    replaceFamilies = replaceWith families
    replaceWith known current
      | Map.null known = current
      | Just other <- Map.lookup current known = other
      | otherwise = replaceParts known current
    replaceParts known current =
      case current of
        TyApp function argument -> TyApp (replaceWith known function) (replaceWith known argument)
        TyFun r1 r2 argument result -> TyFun (replaceWith known r1) (replaceWith known r2) (replaceWith known argument) (replaceWith known result)
        TyEq left right -> TyEq (replaceWith known left) (replaceWith known right)
        _ -> current

-- | The equalities of the parts of two equal applications of one injective
-- type constructor, or of two equal arrows. Two other types give no
-- equality.
injectiveParts :: TypeEnv -> Type -> Type -> [(Type, Type)]
injectiveParts env left right
  | hasNoInjectiveParts env left || hasNoInjectiveParts env right = []
  | otherwise = fromMaybe [] (parts left right)
  where
    -- The saturated part of an application of a family to more arguments
    -- than it takes has no parts.
    parts left' right'
      | isSaturatedFamily env left' || isSaturatedFamily env right' = Just [(left', right') | left' /= right']
    parts (TyCon leftName) (TyCon rightName)
      | leftName == rightName = Just []
    parts (TyApp leftFunction leftArgument) (TyApp rightFunction rightArgument) =
      (<> argumentParts leftArgument rightArgument) <$> parts leftFunction rightFunction
    parts (TyFun r1 r2 argument result) (TyFun r1' r2' argument' result') =
      Just (concat (zipWith argumentParts [r1, r2, argument, result] [r1', r2', argument', result']))
    parts _ _ = Nothing
    argumentParts leftArgument rightArgument
      | leftArgument == rightArgument = []
      | isOpen leftArgument || isOpen rightArgument = [(leftArgument, rightArgument)]
      -- The arguments @f n@ and @f m@ have a variable at the head. The caller
      -- splits their equality with 'applicationEqualities'.
      | otherwise = fromMaybe [(leftArgument, rightArgument)] (parts leftArgument rightArgument)
    isOpen ty =
      case ty of
        TyVar {} -> True
        _ -> hasNoInjectiveParts env ty

-- | Whether a type names a type variable, free or bound.
hasTypeVariable :: Type -> Bool
hasTypeVariable ty =
  case ty of
    TyVar {} -> True
    TyCon {} -> False
    TyLit {} -> False
    TyApp function argument -> hasTypeVariable function || hasTypeVariable argument
    TyFun r1 r2 argument result -> hasTypeVariable r1 || hasTypeVariable r2 || hasTypeVariable argument || hasTypeVariable result
    TyForAll {} -> True
    TyExists {} -> True
    TyEq left right -> hasTypeVariable left || hasTypeVariable right

kindFunctionsEqual :: TypeEnv -> Type -> Type -> Bool
kindFunctionsEqual env left right =
  compareKinds env (reduceType env left) (reduceType env right)
  where
    compareKinds scope first second
      | typesEqual scope first second = True
    compareKinds scope (TyFun _ _ argument result) (TyForAll binder body) =
      not (typeUsesName (binderName binder) body)
        && typesEqual scope argument (binderType binder)
        && compareKinds scope result body
    compareKinds scope (TyForAll binder body) (TyFun _ _ argument result) =
      not (typeUsesName (binderName binder) body)
        && typesEqual scope (binderType binder) argument
        && compareKinds scope body result
    -- The kind @forall k. k -> Type@ of a class parameter and the kind
    -- @forall (k : Type). forall (b : k). Type@ of a partial application.
    compareKinds scope (TyForAll binder1 body1) (TyForAll binder2 body2) =
      typesEqual scope (binderType binder1) (binderType binder2)
        && compareKinds (extendBinder scope binder1) body1 (substType (binderName binder2) (TyVar (binderName binder1)) body2)
    compareKinds _ _ _ = False

typeUsesName :: Name -> Type -> Bool
typeUsesName target ty =
  case ty of
    TyVar name -> name == target
    TyCon {} -> False
    TyLit {} -> False
    TyApp function argument -> typeUsesName target function || typeUsesName target argument
    TyFun r1 r2 argument result -> any (typeUsesName target) [r1, r2, argument, result]
    TyForAll binder body -> quantified binder body
    TyExists binder body -> quantified binder body
    TyEq left right -> typeUsesName target left || typeUsesName target right
  where
    quantified binder body
      | binderName binder == target = typeUsesName target (binderType binder)
      | otherwise = typeUsesName target (binderType binder) || typeUsesName target body

-- | Get the type of a checked FC expression.
exprType :: TypeEnv -> Expr -> Maybe Type
exprType = exprTypeWith Map.empty

-- | Get a checked FC expression type after a type substitution.
exprTypeWith :: Map Name Type -> TypeEnv -> Expr -> Maybe Type
exprTypeWith = exprTypeVia viewForAll

-- | Get a type that is equal to the type of 'exprType', but that can keep
-- synonyms and family applications that 'exprType' reduces.
--
-- 'exprType' reduces the full type of a function at each of its type
-- arguments. A test of the type, such as the test for a lifted type, does
-- not need that. Do not put this type in the program: use 'exprType' for
-- that, so that the form of the type does not change.
exprTypeUnreduced :: TypeEnv -> Expr -> Maybe Type
exprTypeUnreduced = exprTypeVia viewForAllUnreduced Map.empty

-- | 'viewForAll' that reduces a type only when it is not a quantified type
-- already.
viewForAllUnreduced :: TypeEnv -> Type -> Maybe (Binder, Type)
viewForAllUnreduced env ty =
  case ty of
    TyForAll binder body -> Just (binder, body)
    _ -> viewForAll env ty

-- | 'exprTypeWith' with the given view of a quantified type.
exprTypeVia :: (TypeEnv -> Type -> Maybe (Binder, Type)) -> Map Name Type -> TypeEnv -> Expr -> Maybe Type
exprTypeVia quantified substitution env expression =
  case expression of
    ExVar name -> onType <$> (lookupBinderType env name <|> lookupHeaderType env name)
    ExLit _ ty -> Just (onType ty)
    ExApp function _ -> do
      functionType <- go function
      (_, _, _, result) <- viewFun env functionType
      pure result
    ExTyApp function argument -> do
      -- The reduction of the last instantiation also reduces what the
      -- earlier type arguments give.
      functionType <- exprTypeVia viewForAllUnreduced substitution env function
      (binder, body) <- quantified env functionType
      pure (substType (binderName binder) (onType argument) body)
    ExLam binder body -> do
      let named = onBinder binder
          inner = extendBinder env named
      result <- exprTypeVia quantified substitution inner body
      r1 <- repOf inner (binderType named)
      r2 <- repOf inner result
      pure (TyFun r1 r2 (binderType named) result)
    ExTyLam binder body ->
      let named = onBinder binder
          scoped = Map.delete (binderName binder) substitution
       in TyForAll named <$> exprTypeVia quantified scoped (extendBinder env named) body
    ExLet binding body -> exprTypeVia quantified substitution (extendBinder env (onBinder (bindBinder binding))) body
    ExRec bindings body -> exprTypeVia quantified substitution (List.foldl' extendBinder env (map (onBinder . bindBinder) bindings)) body
    ExCase _ binder alternatives -> caseResultTypeVia quantified substitution env binder alternatives
    ExAbsurd _ result -> Just (onType result)
    ExCast _ coercion -> onType <$> coercionTarget env coercion
    ExPack package _ _ -> Just (onType package)
    -- The type binder is not free in the type of the body.
    ExUnpack typeBinder binder _ body ->
      let namedType = onBinder typeBinder
          scoped = Map.delete (binderName typeBinder) substitution
          named = binder {binderType = substTypes scoped (binderType binder)}
          inner = extendBinder (extendBinder env namedType) named
          escapes = typeUsesName (binderName typeBinder)
       in do
            result <- exprTypeVia quantified scoped inner body
            -- A synonym or a family can drop the type binder. See the
            -- rule for an unpack in 'Aihc.Fc.Lint.lintExpr'.
            if not (escapes result)
              then pure result
              else do
                let reduced = reduceType inner result
                guard (not (escapes reduced))
                pure reduced
    ExCoercion coercion -> do
      (left, right) <- coercionEndpoints env coercion
      pure (TyEq (onType left) (onType right))
    ExForeignCall call types arguments -> do
      instantiated <- foldM instantiate (foreignCallType call) types
      foldM apply instantiated arguments
  where
    onType = substTypes substitution
    onBinder binder = binder {binderType = onType (binderType binder)}
    go = exprTypeVia quantified substitution env
    instantiate ty argument = do
      (binder, body) <- quantified env ty
      pure (substType (binderName binder) (onType argument) body)
    apply ty _ = do
      (_, _, _, result) <- viewFun env ty
      pure result

-- | Get a case result type from its first alternative.
-- Alternative type variables must not occur free in the result type.
caseResultType :: TypeEnv -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Type
caseResultType = caseResultTypeVia viewForAll Map.empty

caseResultTypeVia :: (TypeEnv -> Type -> Maybe (Binder, Type)) -> Map Name Type -> TypeEnv -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Type
caseResultTypeVia quantified substitution env binder alternatives = do
  let first = NE.head alternatives
      onBinder current named = named {binderType = substTypes current (binderType named)}
      caseEnv = foldl extendBinder env (onBinder substitution <$> binder)
      bindType (current, scopedEnv) named =
        (Map.delete (binderName named) current, extendBinder scopedEnv (onBinder current named))
      (scoped, typeEnv) = List.foldl' bindType (substitution, caseEnv) (altTypeBinders first)
      inner = List.foldl' extendBinder typeEnv (map (onBinder scoped) (altBinders first))
  result <- exprTypeVia quantified scoped inner (altRhs first)
  -- The type of the alternative can name an existential of the
  -- alternative only in a family argument, as @E (SRBase ('SRBV x w))@.
  -- Its reduced type @E ('BV w)@ is then a correct result type outside
  -- the alternative. See 'Aihc.Fc.Lint.lintCaseResult'.
  let escapes ty = any (\bound -> typeUsesName (binderName bound) ty) (altTypeBinders first)
      reduced = reduceType inner result
  if not (escapes result)
    then pure result
    else do
      guard (not (escapes reduced))
      pure reduced

-- | A function type with the result after a number of arrows replaced,
-- and the result representation of the last of those arrows.
retypeResult :: Int -> Type -> Type -> Type -> Maybe Type
retypeResult count rep result ty =
  case ty of
    TyFun argumentRep resultRep argument inner
      | count == 1 -> Just (TyFun argumentRep rep argument result)
      | count > 1 -> TyFun argumentRep resultRep argument <$> retypeResult (count - 1) rep result inner
    _ -> Nothing
