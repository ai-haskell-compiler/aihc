-- | Select and check the facts that a System FC program imports.
module Aihc.Fc.Imports
  ( OpenEquation (..),
    addImportsOf,
    addTupleImports,
    axiomReferences,
    declReferences,
    declReferencesWithEquality,
    declTopReferences,
    exprReferences,
    emptyImports,
    equationsByName,
    importsForProgramLookup,
    mergeImports,
    missingImports,
    pruneImports,
    reachedNames,
    referencesFromImports,
    restrictImports,
    restrictInterfaceWith,
    restrictProgram,
    restrictProgramWith,
    selectImports,
    typeReferences,
    unusedImports,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf
  ( TypeEnv (..),
    dictionaryFields,
    emptyTypeEnv,
    evidenceConstructor,
    evidenceConstructorWith,
    familyAxioms,
    isDictionaryType,
    isFamilyName,
    typeEnvFromProgram,
    typeArguments,
    typeHead,
    unionTypeEnv,
  )
import Aihc.Fc.Views (declaredNames)
import Aihc.Fc.Wired (equalityRep, unboxedConstructorDecl, wiredGhcTypes)
import Aihc.Resolve (PackageId)
import Control.Monad (foldM)
import Data.IntSet (IntSet)
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

type References = Set Name

emptyImports :: Imports
emptyImports = Imports Map.empty Map.empty Map.empty Map.empty Map.empty MonoidMap.empty Map.empty Map.empty Map.empty

-- | One equation of an open type family of another module.
data OpenEquation = OpenEquation
  { openEquationName :: !Name,
    openEquationFamily :: !Name,
    -- | The names that each application has if the equation matches it.
    openEquationNeeds :: [Name],
    openEquationFacts :: Either String TypeEnv
  }

-- | Convert each used name when the import closure first needs it. The second
-- function gives the equations of an open type family.
importsForProgramLookup :: PackageId -> (Name -> Either String (Maybe TypeEnv)) -> (Name -> [OpenEquation]) -> Program -> Either String Imports
importsForProgramLookup primPackage lookupFact lookupEquations program = do
  let localProgram = program {programImports = emptyImports}
      localNames = namesInTypeEnv (typeEnvFromProgram primPackage localProgram)
      -- A local name is never an import, so the walk collects the
      -- top-level names only.
      roots =
        ( foldl' (declRefs (topWalksWithEquality (equalityRepNames primPackage))) Set.empty (programDecls program)
            <> referencesFromImports (programImports program)
        )
          `Set.difference` localNames
  (available, selectedNames) <- closeLookup lookupFact lookupEquations (programDecls program) localNames primPackage roots
  let selectedImports = importsForNames available selectedNames
  pure (mergeImports selectedImports (programImports program))

-- | Keep the declarations that the predicate accepts, and make an import
-- of every other declared name that they reach.
--
-- A program that keeps part of its declarations must still name the rest.
-- The module that declares them defines them, and the kept declarations
-- call them, so each one becomes an import, together with the types and
-- the axioms that its header reaches. An import that nothing reaches goes
-- away, as 'pruneImports' drops it.
--
-- The optimizer interface of a module is such a program, and so is the
-- program of a module after the values of an interface are removed again.
restrictProgram :: PackageId -> (Decl -> Bool) -> Program -> Program
restrictProgram primPackage keep program =
  restrictProgramWith (typeEnvFromProgram primPackage program) keep program

-- | 'restrictProgram' with the type environment of the program already
-- known. A caller that restricts one program many times builds that
-- environment one time.
restrictProgramWith :: TypeEnv -> (Decl -> Bool) -> Program -> Program
restrictProgramWith available keep program =
  pruneImports program {programImports = imports, programDecls = kept}
  where
    kept = filter keep (programDecls program)
    declared = Set.fromList (concatMap declaredNames kept)
    walks = topWalksWithEquality (equalityRepNames (tePrimPackage available))
    roots = foldl' (declRefs walks) Set.empty kept `Set.difference` declared
    needed = closeReferences available declared roots
    imports = mergeImports (programImports program) (importsForNames available needed)

-- | Keep the declarations of an interface that the predicate accepts,
-- with an import of each other name that they reach. The environment has
-- the facts of the interface, and 'equationsByName' of its imports gives
-- the equations.
--
-- A graft copies a few values of a large interface. 'restrictProgramWith'
-- starts from all the imports of the interface and prunes them. This
-- function takes only the facts of the names that the declarations reach,
-- so its cost does not grow with the interface.
--
-- The result is the result of 'restrictProgramWith'. Thus a nominal
-- equation comes in with a name of its left side, as in 'pruneImports',
-- also when the declarations do not reach its family. A body from another
-- interface can use the family at the type that these declarations give.
restrictInterfaceWith :: TypeEnv -> Map Name [Name] -> (Decl -> Bool) -> Program -> Program
restrictInterfaceWith available equations keep program =
  program {programImports = importsForNames available needed, programDecls = kept}
  where
    kept = filter keep (programDecls program)
    declared = Set.fromList (concatMap declaredNames kept)
    walks = topWalksWithEquality (equalityRepNames (tePrimPackage available))
    needed = close Set.empty (Set.toList (foldl' (declRefs walks) Set.empty kept))
    close done pending =
      case pending of
        [] -> done
        name : rest
          | Set.member name done || Set.member name declared -> close done rest
          | otherwise -> close (Set.insert name done) (Map.findWithDefault [] name equations <> Set.toList (referencesForName available name) <> rest)

-- | The top-level names that the declarations of a program name, and
-- that the program does not declare or import.
--
-- A program of the passes has an import for each name that it uses. A
-- pass that copies a body from the interface of another module can bring
-- a name that the program did not use before. This function finds such
-- names.
--
-- The caller gives the declarations that can have such a name. A
-- declaration that the pass did not change cannot have one, and the walk
-- of it would find nothing.
missingImports :: PackageId -> Program -> [Decl] -> Set Name
missingImports primPackage program changed = Set.filter (not . known) roots
  where
    known = isDeclaredOrImported program
    walks = topWalksWithEquality (equalityRepNames primPackage)
    roots = foldl' (declRefs walks) Set.empty changed

-- | Whether a program declares a name or has an import for it.
isDeclaredOrImported :: Program -> Name -> Bool
isDeclaredOrImported program = known
  where
    imports = programImports program
    declared = Set.fromList (concatMap declaredNames (programDecls program))
    known name =
      Set.member name declared
        || Map.member name (importHeaders imports)
        || Map.member name (importSynonyms imports)
        || Map.member name (importAxioms imports)
        || Map.member name (importBinders imports)

-- | Add the imports of the given names to a program, from an environment
-- that has their facts. The facts of a name reach types and axioms. Each
-- of these that the program does not have becomes an import too.
--
-- The environment can be much larger than the program, so the walk does
-- work only for the names that it adds.
--
-- A case on an added constructor needs all constructors of its data
-- type. The program can import that type without its constructors. An
-- example is a type that comes from the interface of a module that has
-- the type only from a boot file. The type is then known, and the walk
-- does not add it again. Thus each added constructor also adds the
-- constructors of its type.
addImportsOf :: TypeEnv -> Set Name -> Program -> Program
addImportsOf available names program
  | Set.null names = program
  | otherwise = program {programImports = added {importDataCons = Map.union (importDataCons added) typeConstructors}}
  where
    added = mergeImports (programImports program) (importsForNames available needed)
    known = isDeclaredOrImported program
    needed = close Set.empty (Set.toList names)
    -- The constructors of each type that has an added constructor. A
    -- type that the program declares declares its constructors too, so
    -- the program cannot add a constructor of such a type.
    typeConstructors =
      Map.fromList
        [ (typeName', constructors)
        | name <- Set.toList needed,
          nameSort name == SortDataConstructor,
          Just header <- [Map.lookup name (teHeaders available)],
          typeName' <- Set.toList (typeReferences header),
          Just constructors <- [Map.lookup typeName' (teDataCons available)],
          name `elem` constructors
        ]
    close done pending =
      case pending of
        [] -> done
        name : rest
          | Set.member name done || known name -> close done rest
          | otherwise -> close (Set.insert name done) (Set.toList (referencesForName available name) <> rest)

-- | The names that the roots reach in an environment, and the roots. The
-- result has each name that a pass can lead to from the roots:
--
-- * The names of the facts of a reached name.
-- * The nominal equations that have a reached name on the left side.
--   'pruneImports' keeps such an equation.
-- * The constructors of a reached type. A pass can take a value of the
--   type apart, although the program names no constructor of it.
reachedNames :: TypeEnv -> Set Name -> Set Name
reachedNames available = close Set.empty . Set.toList
  where
    close done pending =
      case pending of
        [] -> done
        name : rest
          | Set.member name done -> close done rest
          | otherwise -> close (Set.insert name done) (Map.findWithDefault [] name equations <> Map.findWithDefault [] name (teDataCons available) <> Set.toList (referencesForName available name) <> rest)
    equations = equationsByName (teAxioms available)

-- | The nominal equations, by each name of their left side.
equationsByName :: Map Name AxiomDecl -> Map Name [Name]
equationsByName axioms =
  Map.fromListWith
    (<>)
    [ (reference, [name])
    | (name, axiom) <- Map.toList axioms,
      reference <- equationNames axiom
    ]

-- | The names of the left side of a nominal equation. Each one brings the
-- equation into the reach.
equationNames :: AxiomDecl -> [Name]
equationNames axiom
  | axiomRole axiom == Nominal = Set.toList (typeReferences (axiomLeft axiom))
  | otherwise = []

-- | The top-level names that 'restrictProgram' starts from for one
-- declaration.
declReferencesWithEquality :: TypeEnv -> Decl -> Set Name
declReferencesWithEquality available =
  declRefs (topWalksWithEquality (equalityRepNames (tePrimPackage available))) Set.empty

-- | The names that the roots reach, without the names the program
-- declares. The type of an import reaches the types and the axioms that
-- it mentions, so those become imports too.
closeReferences :: TypeEnv -> Set Name -> References -> Set Name
closeReferences available declared = go Set.empty
  where
    go done pending =
      case Set.minView pending of
        Nothing -> done
        Just (name, rest)
          | Set.member name done || Set.member name declared -> go done rest
          | otherwise -> go (Set.insert name done) (rest <> (referencesForName available name `Set.difference` done))

-- | The names that the pending names reach, with the facts of each one.
--
-- A closed family brings all its equations, because an equation that does
-- not match can block a later one. The equations of an open family do not
-- block each other. Without a condition, a module that uses @Rep@ imports
-- each visible type that has a @Generic@ instance, and the work for a package
-- is quadratic. Thus an equation of an open family comes in only in these
-- conditions:
--
-- * The walk reached all the names that the equation needs. Before that, the
--   program has no application that the equation can match.
-- * A declaration applies the family to a type that is not known, and the
--   equation can match when that type is known. An example is @PrimState m@.
--   Another module can copy the declaration and use it at the type @IO@. That
--   module possibly does not name the family, so it cannot find the equation.
closeLookup ::
  (Name -> Either String (Maybe TypeEnv)) ->
  (Name -> [OpenEquation]) ->
  [Decl] ->
  Set Name ->
  PackageId ->
  Set Name ->
  Either String (TypeEnv, Set Name)
closeLookup lookupFact lookupEquations decls localNames primPackage = go Set.empty Set.empty Map.empty (emptyTypeEnv primPackage)
  where
    -- The waiting equations have as a key the first name that they need and
    -- that the walk did not reach.
    go visited selected waiting env pending =
      case Set.minView pending of
        Nothing -> finish visited selected waiting env
        Just (name, rest)
          | Set.member name visited || Set.member name localNames -> go visited selected waiting env rest
          | nameInTypeEnv env name -> reach env name rest
          | otherwise ->
              case lookupFact name of
                Left message -> Left message
                Right Nothing -> do
                  (waiting', env', ready) <- release env []
                  go visited' selected waiting' env' (rest <> ready)
                Right (Just fragment) -> do
                  env' <- loadDictionary Set.empty (unionTypeEnv env fragment) name
                  reach env' name rest
          where
            visited' = Set.insert name visited
            reach current reachedName others = do
              let found = if Map.member reachedName (teFamilies current) then lookupEquations reachedName else []
              (waiting', env', ready) <- release current found
              let newNames = referencesForName env' reachedName `Set.difference` localNames `Set.difference` visited'
              go visited' (Set.insert reachedName selected) waiting' env' (others <> ready <> newNames)
            -- The equations that waited for this name, and the new ones.
            release current found =
              foldM place (Map.delete name waiting, current, Set.empty) (found <> Map.findWithDefault [] name waiting)
            place (waiting', current, ready) equation =
              case dropWhile isReached (openEquationNeeds equation) of
                [] -> do
                  facts <- openEquationFacts equation
                  pure (waiting', unionTypeEnv current facts, Set.insert (openEquationName equation) ready)
                needs@(next : _) -> Right (Map.insertWith (<>) next [equation {openEquationNeeds = needs}] waiting', current, ready)
            isReached needed = Set.member needed visited' || Set.member needed localNames
    -- The walk is at its end. Add the waiting equations that a use of their
    -- family can match later, and go on with the names of these equations.
    finish visited selected waiting env = do
      let equations = concat (Map.elems waiting)
          uses
            | null equations = Map.empty
            | otherwise = openFamilyUses env (Set.fromList (map openEquationFamily equations)) selected decls
          matches facts equation =
            or
              [ and (zipWith compatible use (argumentHeads env (typeArguments (axiomLeft axiom))))
              | use <- maybe [] Set.toList (Map.lookup (openEquationFamily equation) uses),
                Just axiom <- [Map.lookup (openEquationName equation) (teAxioms facts)]
              ]
          release (kept, added) equation
            | Map.notMember (openEquationFamily equation) uses = Right (equation : kept, added)
            | otherwise = do
                facts <- openEquationFacts equation
                Right (if matches facts equation then (kept, (openEquationName equation, facts) : added) else (equation : kept, added))
      (kept, added) <- foldM release ([], []) equations
      if null added
        then Right (env, selected)
        else
          go
            visited
            selected
            (Map.fromListWith (<>) [(needed, [equation]) | equation <- kept, needed : _ <- [openEquationNeeds equation]])
            (foldl' unionTypeEnv env (map snd added))
            (Set.fromList (map fst added))
    compatible (Just left) (Just right) = left == right
    compatible _ _ = True
    -- 'evidenceConstructor' needs the constructor of a dictionary type, and
    -- the types at the heads of the fields.
    loadDictionary seen env name
      | isDictionaryType name,
        Set.notMember name seen,
        Just [constructor] <- Map.lookup name (teDataCons env) = do
          env' <- load env constructor
          let heads = maybe [] (mapMaybe typeHead . snd . dictionaryFields) (Map.lookup constructor (teHeaders env'))
          foldM (\current headName -> load current headName >>= \next -> loadDictionary (Set.insert name seen) next headName) env' heads
      | otherwise = Right env
    load env name
      | Set.member name localNames || nameInTypeEnv env name = Right env
      | otherwise = maybe env (unionTypeEnv env) <$> lookupFact name

-- | The applications of the given families to types that are not fully known,
-- in the declarations and in the bodies of the selected synonyms. Each
-- application gives the heads of its arguments.
openFamilyUses :: TypeEnv -> Set Name -> Set Name -> [Decl] -> Map Name (Set [Maybe Name])
openFamilyUses env families selected decls =
  foldl' (walkType walks) (foldl' (declRefs walks) Map.empty decls) (Map.elems (Map.restrictKeys (teSynonyms env) selected))
  where
    walks = walksWith (const id) id addUse
    addUse ty uses
      | Just family <- typeHead ty,
        Set.member family families,
        Just arity <- Map.lookup family (teFamilies env),
        arguments <- take arity (typeArguments ty),
        length arguments == arity,
        any isOpen arguments =
          Map.insertWith Set.union family (Set.singleton (argumentHeads env arguments)) uses
      | otherwise = uses
    isOpen ty =
      case ty of
        TyVar _ -> True
        TyCon name -> isFamilyName env name
        TyApp function argument -> isOpen function || isOpen argument
        TyFun _ _ argument result -> isOpen argument || isOpen result
        TyForAll _ body -> isOpen body
        TyExists _ body -> isOpen body
        TyEq left right -> isOpen left || isOpen right
        TyLit _ _ -> False

-- | The type constructor at the head of each argument. An argument has no
-- such head when a later substitution or reduction can change it.
argumentHeads :: TypeEnv -> [Type] -> [Maybe Name]
argumentHeads env = map (\argument -> typeHead argument >>= known)
  where
    known name
      | nameSort name == SortSynonym || isFamilyName env name = Nothing
      | otherwise = Just name

nameInTypeEnv :: TypeEnv -> Name -> Bool
nameInTypeEnv env name =
  Map.member name (teHeaders env)
    || Map.member name (teSynonyms env)
    || Map.member name (teAxioms env)
    || Map.member name (teBinders env)

referencesForName :: TypeEnv -> Name -> References
referencesForName available name =
  foldMap typeReferences (Map.lookup name (teHeaders available))
    <> foldMap typeReferences (Map.lookup name (teSynonyms available))
    <> foldMap axiomReferences (Map.lookup name (teAxioms available))
    <> foldMap typeReferences (Map.lookup name (teBinders available))
    <> familyEquationNames available name
    <> evidenceReferences available name

-- | The constructor of a dictionary type that can hold evidence for an
-- equality. A use of the type imports it. System FC then finds the equality
-- in the fields of a dictionary that is in scope.
evidenceReferences :: TypeEnv -> Name -> References
evidenceReferences available = foldMap Set.singleton . evidenceConstructor available

-- | The equations of a type family. A use of the family imports them, so
-- the applications of the family reduce. The names come from the index of
-- the environment. A walk of all axioms for each name is quadratic.
familyEquationNames :: TypeEnv -> Name -> References
familyEquationNames available family =
  Set.fromList (map axiomName (maybe [] familyAxioms (Map.lookup family (teFamilyAxioms available))))

importsForNames :: TypeEnv -> Set Name -> Imports
importsForNames available names =
  restrictImports
    names
    Imports
      { importHeaders = teHeaders available,
        importSynonyms = teSynonyms available,
        importAxioms = teAxioms available,
        importBinders = teBinders available,
        importConRepresentations = teConRepresentations available,
        importConStrictFields = teConStrictFields available,
        importDataCons = teDataCons available,
        importStrictParameters = teStrictParameters available,
        importFamilies = teFamilies available
      }

-- | Apply one selection of names to each map of the imports.
selectImports :: (forall a. Map Name a -> Map Name a) -> (MonoidMap Name IntSet -> MonoidMap Name IntSet) -> Imports -> Imports
selectImports select selectStrictFields imports =
  Imports
    { importHeaders = select (importHeaders imports),
      importSynonyms = select (importSynonyms imports),
      importAxioms = select (importAxioms imports),
      importBinders = select (importBinders imports),
      importConRepresentations = select (importConRepresentations imports),
      importConStrictFields = selectStrictFields (importConStrictFields imports),
      importDataCons = select (importDataCons imports),
      importStrictParameters = select (importStrictParameters imports),
      importFamilies = select (importFamilies imports)
    }

-- | The imports of the given names.
restrictImports :: Set Name -> Imports -> Imports
restrictImports names = selectImports (`Map.restrictKeys` names) (MonoidMap.nullifyKeysNotIn names)

-- | The facts of two sets of imports. The first set gives a fact that both
-- have.
mergeImports :: Imports -> Imports -> Imports
mergeImports preferred fallback =
  Imports
    { importHeaders = Map.union (importHeaders preferred) (importHeaders fallback),
      importSynonyms = Map.union (importSynonyms preferred) (importSynonyms fallback),
      importAxioms = Map.union (importAxioms preferred) (importAxioms fallback),
      importBinders = Map.union (importBinders preferred) (importBinders fallback),
      importConRepresentations = Map.union (importConRepresentations preferred) (importConRepresentations fallback),
      importConStrictFields = importConStrictFields preferred <> importConStrictFields fallback,
      importDataCons = Map.union (importDataCons preferred) (importDataCons fallback),
      importStrictParameters = Map.union (importStrictParameters preferred) (importStrictParameters fallback),
      importFamilies = Map.union (importFamilies preferred) (importFamilies fallback)
    }

-- | Return one entry for each import declaration that has no use.
unusedImports :: Program -> [Name]
unusedImports program =
  filter (`Set.notMember` usedNames) importNames
  where
    imports = programImports program
    -- Only the names of imports are tested, and a local name is never an
    -- import, so the walk collects the top-level names only.
    walks = topWalksWithEquality (importedEqualityRepNames imports)
    directReferences = foldl' (declRefs walks) Set.empty (programDecls program)
    importReferences = referencesFromImports imports
    referencedNames = directReferences <> importReferences
    usedNames = referencedNames <> familyEquations <> evidenceConstructors
    -- An equation of a referenced family is in use through the family.
    familyEquations =
      Set.fromList
        [ name
        | (name, axiom) <- Map.toList (importAxioms imports),
          axiomRole axiom == Nominal,
          Just family <- [typeHead (axiomLeft axiom)],
          Set.member family referencedNames
        ]
    -- The constructor of a dictionary type is in use through the type.
    evidenceConstructors =
      Set.fromList
        [ constructor
        | (dictionary, [constructor]) <- Map.toList (importDataCons imports),
          isDictionaryType dictionary,
          Set.member dictionary referencedNames
        ]
    importNames =
      Map.keys (importHeaders imports)
        <> Map.keys (importSynonyms imports)
        <> Map.keys (importAxioms imports)
        <> Map.keys (importBinders imports)

namesInTypeEnv :: TypeEnv -> Set Name
namesInTypeEnv env =
  Map.keysSet (teHeaders env)
    <> Map.keysSet (teSynonyms env)
    <> Map.keysSet (teAxioms env)
    <> Map.keysSet (teBinders env)

referencesFromImports :: Imports -> References
referencesFromImports imports =
  foldMap (uncurry entryTypeReferences) (Map.toList (importHeaders imports))
    <> foldMap (uncurry entryTypeReferences) (Map.toList (importSynonyms imports))
    <> foldMap (uncurry entryAxiomReferences) (Map.toList (importAxioms imports))
    <> foldMap (uncurry entryTypeReferences) (Map.toList (importBinders imports))

entryTypeReferences :: Name -> Type -> References
entryTypeReferences name = Set.delete name . typeReferences

entryAxiomReferences :: Name -> AxiomDecl -> References
entryAxiomReferences name = Set.delete name . axiomReferences

declReferences :: Decl -> References
declReferences = declRefs allWalks Set.empty

-- | The top-level names that a declaration names. These are the names
-- that can be imports.
declTopReferences :: Decl -> References
declTopReferences = declRefs topWalks Set.empty

declRefs :: Walks refs -> refs -> Decl -> refs
declRefs walks refs decl =
  case decl of
    DeclType declaration ->
      foldl' (walkType walks) (foldl' (walkBinder walks) refs (typeBinders declaration)) (typeResult declaration : map conType (typeCons declaration))
    DeclSynonym declaration ->
      walkType walks (walkType walks (foldl' (walkBinder walks) refs (synBinders declaration)) (synResult declaration)) (synBody declaration)
    DeclAxiom declaration -> walkAxiom walks refs declaration
    DeclVal declaration -> walkExpr walks (walkType walks refs (valType declaration)) (valBody declaration)
    DeclRule declaration ->
      walkExpr
        walks
        (walkExpr walks (walkType walks (foldl' (walkBinder walks) refs (ruleTypeBinders declaration <> ruleBinders declaration)) (ruleType declaration)) (ruleLhs declaration))
        (ruleRhs declaration)

axiomReferences :: AxiomDecl -> References
axiomReferences = walkAxiom allWalks Set.empty

typeReferences :: Type -> References
typeReferences = walkType allWalks Set.empty

exprReferences :: Expr -> References
exprReferences = walkExpr allWalks Set.empty

-- The functions below add the references to a set. Each name goes into
-- the set one time, without a set for each part of the term.

-- | The walks over the parts of a program, with the function that adds
-- one name to the set. A walk can also collect other facts.
data Walks refs = Walks
  { walkAxiom :: refs -> AxiomDecl -> refs,
    walkBinder :: refs -> Binder -> refs,
    walkType :: refs -> Type -> refs,
    walkExpr :: refs -> Expr -> refs
  }

-- Each use of 'walksWith' gets its own copy of the walks, with the
-- function inlined. The last function gets each type application.
{-# INLINE walksWith #-}
walksWith :: (Name -> refs -> refs) -> (refs -> refs) -> (Type -> refs -> refs) -> Walks refs
walksWith insert equality application = Walks axiomRefs binderRefs typeRefs exprRefs
  where
    axiomRefs refs declaration =
      typeRefs (typeRefs (foldl' binderRefs refs (axiomBinders declaration)) (axiomLeft declaration)) (axiomRight declaration)

    binderRefs refs = typeRefs refs . binderType

    typeRefs !refs ty =
      case ty of
        TyVar name -> insert name refs
        TyCon name -> insert name refs
        TyApp function argument -> application ty (typeRefs (typeRefs refs function) argument)
        TyFun r1 r2 argument result -> typeRefs (typeRefs (typeRefs (typeRefs refs r1) r2) argument) result
        TyForAll binder body -> typeRefs (binderRefs refs binder) body
        TyExists binder body -> typeRefs (binderRefs refs binder) body
        TyEq left right -> equality (typeRefs (typeRefs refs left) right)
        TyLit kindName _ -> insert kindName refs

    exprRefs !refs expr =
      case expr of
        ExVar name -> insert name refs
        ExLit literal ty -> typeRefs (literalRefs refs literal) ty
        ExApp function argument -> exprRefs (exprRefs refs function) argument
        ExTyApp function argument -> typeRefs (exprRefs refs function) argument
        ExLam binder body -> exprRefs (binderRefs refs binder) body
        ExTyLam binder body -> exprRefs (binderRefs refs binder) body
        ExLet binding body -> exprRefs (bindRefs refs binding) body
        ExRec bindings body -> exprRefs (foldl' bindRefs refs bindings) body
        ExCase scrutinee binder alts ->
          foldl' altRefs (foldl' binderRefs (exprRefs refs scrutinee) binder) alts
        ExCoercion proof -> coercionRefs refs proof
        ExAbsurd scrutinee resultType -> typeRefs (exprRefs refs scrutinee) resultType
        ExCast body coercion -> coercionRefs (exprRefs refs body) coercion
        ExPack package witness payload -> exprRefs (typeRefs (typeRefs refs package) witness) payload
        ExUnpack typeBinder binder package body ->
          exprRefs (exprRefs (binderRefs (binderRefs refs typeBinder) binder) package) body
        ExForeignCall call types arguments ->
          foldl' exprRefs (foldl' typeRefs (foreignCallRefs refs call) types) arguments

    -- A foreign call carries its own type, so the imported name of the
    -- foreign import is not a reference. Its type and its dependencies are.
    foreignCallRefs refs call =
      foldl' dependencyRefs (typeRefs refs (foreignCallType call)) (foreignCallDependencies call)
      where
        dependencyRefs current dependency =
          case dependency of
            ForeignAxiom name -> insert name current
            ForeignConstructor name -> insert name current

    bindRefs refs binding = exprRefs (binderRefs refs (bindBinder binding)) (bindRhs binding)

    altRefs refs alternative =
      exprRefs
        ( foldl'
            binderRefs
            (foldl' binderRefs (altConRefs refs (altCon alternative)) (altTypeBinders alternative))
            (altBinders alternative)
        )
        (altRhs alternative)

    altConRefs refs altCon =
      case altCon of
        AltData name -> insert name refs
        AltLit literal -> literalRefs refs literal
        AltDefault -> refs

    literalRefs refs literal =
      case literal of
        LitInt representation _ -> typeRefs refs representation
        LitChar representation _ -> typeRefs refs representation
        LitAddr representation _ -> typeRefs refs representation

    coercionRefs !refs coercion =
      case coercion of
        CoVar name -> insert name refs
        CoRefl ty -> typeRefs refs ty
        CoSym inner -> coercionRefs refs inner
        CoTrans left right -> coercionRefs (coercionRefs refs left) right
        CoApp function argument -> coercionRefs (coercionRefs refs function) argument
        CoNth _ proof -> coercionRefs refs proof
        CoLeft proof -> coercionRefs refs proof
        CoRight proof -> coercionRefs refs proof
        CoKind proof -> coercionRefs refs proof
        CoFun domain range -> coercionRefs (coercionRefs refs domain) range
        CoForAll binder body -> coercionRefs (binderRefs refs binder) body
        CoTyConApp name arguments -> foldl' coercionRefs (insert name refs) arguments
        CoAxiom name arguments -> foldl' typeRefs (insert name refs) arguments

-- | Every name: the top-level names and the local ones.
allWalks :: Walks References
allWalks = walksWith insertNew id (const id)

-- | The names of 'equalityRep'.
--
-- A program does not always write the representation of equality
-- evidence. A lambda that binds evidence has a function type with that
-- representation, but only the lint makes that type. Thus a walk that
-- finds the imports of a program adds these names at each equality type.
equalityRepNames :: PackageId -> Set Name
equalityRepNames = typeReferences . equalityRep

-- | The names of 'equalityRep' that the imports hold. A program that is
-- already desugared has these imports if it has equality types.
importedEqualityRepNames :: Imports -> Set Name
importedEqualityRepNames imports =
  Set.filter isEqualityRepName (Map.keysSet (importHeaders imports))
  where
    isEqualityRepName name =
      case nameOrigin name of
        OriginTop package _ ->
          nameText name `elem` ["TupleRep", "[]", "RuntimeRep"]
            && Set.member name (equalityRepNames package)
        OriginLocal {} -> False

-- | Add a name to a set. A name that the set holds stays: an insert of an
-- equal name would copy the path to it.
insertNew :: Name -> References -> References
insertNew name refs
  | Set.member name refs = refs
  | otherwise = Set.insert name refs

-- | The top-level names only. A local name is never an import, so a walk
-- that looks for imports does not put the local names in its set.
topWalks :: Walks References
topWalks = walksWith insertTop id (const id)

-- | 'topWalks', and each equality type also adds the given names.
topWalksWithEquality :: Set Name -> Walks References
topWalksWithEquality names = walksWith insertTop (Set.union names) (const id)

insertTop :: Name -> References -> References
insertTop name refs =
  case nameOrigin name of
    OriginLocal {} -> refs
    OriginTop {} -> insertNew name refs

-- | Add the imports of each unboxed tuple or sum that the declarations name and
-- that the program neither imports nor declares. A pass can make an
-- unboxed tuple that the program did not use before, and the passes that
-- follow need its type.
--
-- Only a pass that makes a tuple with 'Aihc.Fc.TypeOf.withUnboxedTuples'
-- calls this. The other passes use only the names that the program
-- declares or imports, and the walk of a program is not cheap. The inliner
-- can copy a tuple with the body of a value of another module. It then
-- adds the import with 'missingImports', as for each other name.
--
-- The pass does not call 'pruneImports'. An import that no declaration
-- reaches any more does no harm to a pass. Thus the plan prunes one time,
-- after its last pass.
addTupleImports :: Program -> Program
addTupleImports program
  | null newTuples = program
  | otherwise = program {programImports = importDeclarations newTuples (programImports program)}
  where
    tuples = foldl' (declRefs tupleWalks) Set.empty (programDecls program)
    imported = importHeaders (programImports program)
    candidates = [name | name <- Set.toList tuples, Map.notMember name imported]
    declared = Set.fromList (concatMap declaredNames (programDecls program))
    newTuples =
      if null candidates
        then []
        else newUnboxedDecls [name | name <- candidates, Set.notMember name declared]
    tupleWalks = walksWith insertTuple id (const id)
    insertTuple name refs =
      case nameSort name of
        SortTypeConstructor | isTuple name -> Set.insert name refs
        SortDataConstructor | isTuple name -> Set.insert name refs
        _ -> refs
    isTuple name = case unboxedConstructorDecl name of
      Just _ -> True
      Nothing -> False

-- | The declarations of the unboxed tuples and sums with the given names,
-- each one time.
newUnboxedDecls :: [Name] -> [TypeDecl]
newUnboxedDecls names = Map.elems (Map.fromList [(typeName declaration, declaration) | Just declaration <- map unboxedConstructorDecl names])

-- | Add the imports of declarations of unboxed tuples and sums. A sum also
-- needs the constructor of its representation. That constructor has the
-- type of the constructor of a tuple representation.
importDeclarations :: [TypeDecl] -> Imports -> Imports
importDeclarations declarations imports = foldr (mergeImports . importsOf) withSumRep declarations
  where
    packages = [(package, declaration) | declaration <- declarations, OriginTop package _ <- [nameOrigin (typeName declaration)]]
    withSumRep = imports {importHeaders = Map.union (importHeaders imports) (Map.fromList sumReps)}
    sumReps =
      [ (wiredGhcTypes package "SumRep" SortDataConstructor, header)
      | (package, declaration) <- packages,
        any (isSum . conRepresentation) (typeCons declaration),
        Just header <- [Map.lookup (wiredGhcTypes package "TupleRep" SortDataConstructor) (importHeaders imports)]
      ]
    isSum representation =
      case representation of
        UnboxedSumConstructor {} -> True
        _ -> False
    importsOf declaration =
      case nameOrigin (typeName declaration) of
        OriginTop package _ ->
          let env = typeEnvFromProgram package (Program emptyImports [DeclType declaration] Map.empty)
           in importsForNames env (Set.fromList (typeName declaration : map conName (typeCons declaration)))
        OriginLocal {} -> emptyImports

-- | Keep only the imports that the declarations reach. Normalization and
-- inlining drop bindings, and with them the last use of an import.
--
-- A pass can also make an unboxed tuple that the program did not use
-- before. Such a tuple gets its imports here, from
-- 'unboxedConstructorDecl'. An unboxed sum gets them in the same way.
pruneImports :: Program -> Program
pruneImports program = program {programImports = imports'}
  where
    -- Only a top-level name can be an import.
    walks = topWalksWithEquality (importedEqualityRepNames (programImports program))
    direct = foldl' (declRefs walks) Set.empty (programDecls program)
    declared = Set.fromList (concatMap declaredNames (programDecls program))
    newTuples =
      newUnboxedDecls
        [ name
        | name <- Set.toList direct,
          Map.notMember name (importHeaders (programImports program)),
          Set.notMember name declared
        ]
    imports
      | null newTuples = programImports program
      | otherwise = importDeclarations newTuples (programImports program)
    used = close Set.empty (Set.toList direct)
    -- Each name comes in one time, and brings the references of its own
    -- imports. A nominal equation comes in with a name of its left side.
    close done pending =
      case pending of
        [] -> done
        name : rest
          | Set.member name done -> close done rest
          | otherwise -> close (Set.insert name done) (Set.toList (referencesOf name) <> rest)
    referencesOf name =
      foldMap typeReferences (Map.lookup name (importHeaders imports))
        <> foldMap typeReferences (Map.lookup name (importSynonyms imports))
        <> foldMap typeReferences (Map.lookup name (importBinders imports))
        <> foldMap axiomReferences (Map.lookup name (importAxioms imports))
        <> foldMap axiomReferences (Map.findWithDefault [] name nominalEquations)
        <> foldMap Set.singleton (evidenceConstructorOf name)
    -- See 'evidenceReferences'.
    evidenceConstructorOf =
      evidenceConstructorWith
        (`Set.member` equalityDictionaries)
        (`Map.member` importFamilies imports)
        (\name -> Map.lookup name (importDataCons imports))
        (\name -> Map.lookup name (importHeaders imports))
    equalityDictionaries = Set.filter ((`elem` ["$Dict$~", "$Dict$~~"]) . nameText) (Map.keysSet (importHeaders imports))
    -- The nominal equations, by each name of their left side.
    nominalEquations =
      Map.fromListWith
        (<>)
        [ (reference, [axiom])
        | axiom <- Map.elems (importAxioms imports),
          axiomRole axiom == Nominal,
          reference <- Set.toList (typeReferences (axiomLeft axiom))
        ]
    -- An equation of a family that the program uses stays with the family.
    keepAxiom current name axiom =
      Set.member name current
        || (axiomRole axiom == Nominal && not (Set.disjoint current (typeReferences (axiomLeft axiom))))
    imports' = (restrictImports used imports) {importAxioms = Map.filterWithKey (keepAxiom used) (importAxioms imports)}
