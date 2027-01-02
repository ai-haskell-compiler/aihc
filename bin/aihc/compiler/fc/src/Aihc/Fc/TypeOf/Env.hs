-- | The facts about the types of a program.
module Aihc.Fc.TypeOf.Env
  ( TypeEnv (..),
    FamilyEquations (..),
    candidateEquations,
    typeArguments,
    evaluateTypeEnv,
    ReducibleHead (..),
    emptyTypeEnv,
    unionTypeEnv,
    typeEnvFromProgram,
    typeEnvFromPrograms,
    withUnboxedTuples,
    typeHead,
    lookupBinderType,
    lookupHeaderType,
    unfoldType,
    extendBinder,
    extendBinders,
    isFamilyName,
    isSaturatedFamily,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Wired
import Aihc.Resolve (PackageId)
import Aihc.Tc.Env (typeFamilyAxiomIndex)
import Data.IntSet (IntSet)
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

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

unfoldType :: TypeEnv -> Type -> Type
unfoldType env ty =
  case ty of
    TyCon name
      | Just body <- Map.lookup name (teSynonyms env) ->
          unfoldType env body
      | otherwise -> ty
    _ -> ty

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
