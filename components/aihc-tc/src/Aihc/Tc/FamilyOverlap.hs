{-# LANGUAGE OverloadedStrings #-}

-- | The overlap of the instances of open type families and data families.
--
-- The reduction of an open family takes any equation that matches. This is
-- sound only when two equations that match one type give one result. Thus
-- each pair of instances that one module can see must be compatible, as in
-- GHC:
--
-- * Two equations of a type family are compatible when their left sides are
--   apart, or when the unifier of the left sides makes the right sides
--   equal.
--
-- * Two instances of a data family are compatible only when their heads are
--   apart. Each instance is a different data type.
--
-- A closed family has an order, thus its equations are not part of this.
--
-- The comparison of all pairs of a large family is costly. Thus
-- 'overlapCandidates' first groups the instances by the constructors in
-- their arguments, and gives only the pairs that no constructor keeps apart.
-- Then 'familyInstancesConflict' decides each pair.
--
-- A family such as @Rep@ has thousands of instances, and a module adds only
-- a few. Thus a 'FamilyInstanceIndex' finds the known instances by the
-- constructor of their first argument, and the comparison does not read the
-- other known instances.
module Aihc.Tc.FamilyOverlap
  ( FamilyInstance (..),
    familyInstanceHead,
    familyInstanceOrigin,
    familyInstanceKey,
    openFamilyInstances,
    FamilyInstanceIndex,
    emptyFamilyInstanceIndex,
    addFamilyInstanceIndex,
    overlapCandidates,
    mapFamilyInstance,
    ComparedInstance (..),
    comparedInstance,
    familyInstancesConflict,
  )
where

import Aihc.Tc.Env (DataFamilyInstanceInfo (..), TypeFamilyInstanceInfo (..), dataFamilyAxiomKey, typeFamilyAxiomKey)
import Aihc.Tc.Types
import Data.List (tails, unsnoc)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | An instance of an open type family or of a data family.
data FamilyInstance
  = OpenFamilyEquation !TypeFamilyInstanceInfo
  | DataFamilyInstance !DataFamilyInstanceInfo
  deriving (Show)

-- | The family application at the head of an instance.
familyInstanceHead :: FamilyInstance -> TcType
familyInstanceHead familyInstance =
  case familyInstance of
    OpenFamilyEquation info -> tfiiLeft info
    DataFamilyInstance info -> dfiiFamilyType info

familyInstanceRight :: FamilyInstance -> Maybe TcType
familyInstanceRight familyInstance =
  case familyInstance of
    OpenFamilyEquation info -> Just (tfiiRight info)
    DataFamilyInstance _ -> Nothing

-- | The package and the module of an instance.
familyInstanceOrigin :: FamilyInstance -> TcModuleIdentity
familyInstanceOrigin familyInstance =
  case familyInstance of
    OpenFamilyEquation info -> tfiiOrigin info
    DataFamilyInstance info -> tyConModuleIdentity (dfiiRepresentationTyCon info)

familyInstanceKey :: FamilyInstance -> TcAxiomKey
familyInstanceKey familyInstance =
  case familyInstance of
    OpenFamilyEquation info -> typeFamilyAxiomKey info
    DataFamilyInstance info -> dataFamilyAxiomKey info

-- | The instances of the given tables without the equations of closed
-- families.
openFamilyInstances :: Map TcAxiomKey TypeFamilyInstanceInfo -> Map TcAxiomKey DataFamilyInstanceInfo -> [FamilyInstance]
openFamilyInstances equations instances =
  [OpenFamilyEquation info | info <- Map.elems equations, not (tfiiClosed info)]
    <> map DataFamilyInstance (Map.elems instances)

-- | The instances of open families, by their family. A module group sees
-- many families but adds instances to only a few of them, thus the instances
-- of a family are lazy.
--
-- The units share the parts of an index, as they share the parts of an
-- 'Aihc.Tc.Env.InstanceIndex'.
type FamilyInstanceIndex = Map TyCon IndexedFamily

-- | The instances of one family by the constructor of their first visible
-- argument. An instance without such a constructor is open.
data IndexedFamily = IndexedFamily
  { indexedOpen :: ![FamilyInstance],
    indexedByHead :: !(Map RigidHead [FamilyInstance])
  }
  deriving (Show)

emptyFamilyInstanceIndex :: FamilyInstanceIndex
emptyFamilyInstanceIndex = Map.empty

-- | Add instances to an index. The index must not have the instances.
addFamilyInstanceIndex :: [FamilyInstance] -> FamilyInstanceIndex -> FamilyInstanceIndex
addFamilyInstanceIndex added index =
  Map.foldlWithKey' addFamily index (instancesByFamily added)
  where
    addFamily families family instances =
      LazyMap.insertWith (\_ known -> addAll known instances) family (addAll (IndexedFamily [] Map.empty) instances) families
    addAll = foldl' addInstance
    addInstance (IndexedFamily open byHead) familyInstance =
      case firstArgumentHead familyInstance of
        Just rigid -> IndexedFamily open (Map.insertWith (<>) rigid [familyInstance] byHead)
        Nothing -> IndexedFamily (familyInstance : open) byHead

-- | The instances of an index that the first argument does not keep apart
-- from all the given instances of the family.
indexedCandidates :: TyCon -> [FamilyInstance] -> FamilyInstanceIndex -> [FamilyInstance]
indexedCandidates family instances index =
  case Map.lookup family index of
    Nothing -> []
    Just (IndexedFamily open byHead) ->
      open <> case mapM firstArgumentHead instances of
        Just heads -> concat (Map.elems (Map.restrictKeys byHead (Set.fromList heads)))
        Nothing -> concat (Map.elems byHead)

instancesByFamily :: [FamilyInstance] -> Map TyCon [FamilyInstance]
instancesByFamily instances =
  Map.fromListWith
    (flip (<>))
    [(family, [familyInstance]) | familyInstance <- instances, TcTyConApp family _ _ <- [familyInstanceHead familyInstance]]

firstArgumentHead :: FamilyInstance -> Maybe RigidHead
firstArgumentHead familyInstance =
  case familyInstanceHead familyInstance of
    TcTyConApp _ _ (argument : _) -> fst <$> rigidHead argument
    _ -> Nothing

-- | Apply a function to the head of an instance and to the right side of an
-- equation.
mapFamilyInstance :: (Applicative f) => (TcType -> f TcType) -> FamilyInstance -> f FamilyInstance
mapFamilyInstance change familyInstance =
  case familyInstance of
    OpenFamilyEquation info -> (\left right -> OpenFamilyEquation info {tfiiLeft = left, tfiiRight = right}) <$> change (tfiiLeft info) <*> change (tfiiRight info)
    DataFamilyInstance info -> (\ty -> DataFamilyInstance info {dfiiFamilyType = ty}) <$> change (dfiiFamilyType info)

-- Candidates -----------------------------------------------------------------

-- | The pairs of a new instance and a different instance of one family, new
-- or known, that no constructor in the arguments keeps apart. The predicate
-- gives the constructors that can be type families. Only a kind can have
-- one: 'Aihc.Tc.Validity.checkFamilyEquationPatterns' reports a family in a
-- visible argument. The index has the known instances.
overlapCandidates :: (TyCon -> Bool) -> FamilyInstanceIndex -> [FamilyInstance] -> [(FamilyInstance, FamilyInstance)]
overlapCandidates mayReduce known new =
  concat
    [ within (rows instances) <> cross (rows instances) (rows (indexedCandidates family instances known))
    | (family, instances) <- Map.toList (instancesByFamily new),
      let rows = map (candidateRow (rowWidth instances))
    ]
  where
    -- The numbers of the visible arguments and of the kind arguments.
    rowWidth instances =
      case map familyInstanceHead (take 1 instances) of
        TcTyConApp _ kindArguments arguments : _ -> (length arguments, length kindArguments)
        _ -> (0, 0)
    candidateRow (visible, kinds) familyInstance =
      case familyInstanceHead familyInstance of
        TcTyConApp _ kindArguments arguments -> CandidateRow (columns visible arguments <> map (>>= rigidKind) (columns kinds kindArguments)) familyInstance
        _ -> CandidateRow (columns (visible + kinds) []) familyInstance
    rigidKind ty =
      case ty of
        TcTyConApp tyCon _ _ | mayReduce tyCon -> Nothing
        -- The arguments of the constructor can have a family.
        TcTyConApp tyCon _ _ -> Just (TcTyConApp tyCon [] [])
        TcTyLit {} -> Just ty
        _ -> Nothing

-- | An instance and the types that can keep it apart from another instance.
-- The rows of one comparison have the same number of columns, and one column
-- has the types of one place. A column with 'Nothing' keeps nothing apart.
data CandidateRow = CandidateRow ![Maybe TcType] !FamilyInstance

columns :: Int -> [TcType] -> [Maybe TcType]
columns width types = take width (map Just types <> repeat Nothing)

-- | The pairs of a row of the first list and a row of the second list.
cross :: [CandidateRow] -> [CandidateRow] -> [(FamilyInstance, FamilyInstance)]
cross [] _ = []
cross _ [] = []
cross left right =
  case (firstColumn left, firstColumn right) of
    (Just leftColumn, Just rightColumn) ->
      cross (openRows leftColumn) (openRows rightColumn <> concatMap closeColumn (rigidRows rightColumn))
        <> cross (concatMap closeColumn (rigidRows leftColumn)) (openRows rightColumn)
        <> concat (Map.elems (Map.intersectionWith crossRigid (rigidRows leftColumn) (rigidRows rightColumn)))
    _ -> [(first, second) | CandidateRow _ first <- left, CandidateRow _ second <- right]
  where
    crossRigid leftRows rightRows = cross (openColumn width leftRows) (openColumn width rightRows)
      where
        width = constructorWidth leftRows

-- | The pairs of two different rows of one list.
within :: [CandidateRow] -> [(FamilyInstance, FamilyInstance)]
within [] = []
within [_] = []
within rows =
  case firstColumn rows of
    Just column ->
      within (openRows column)
        <> cross (openRows column) (concatMap closeColumn (rigidRows column))
        <> concatMap (\same -> within (openColumn (constructorWidth same) same)) (rigidRows column)
    Nothing -> [(first, second) | CandidateRow _ first : rest <- tails rows, CandidateRow _ second <- rest]

-- | The rows by the constructor in their first column. The rows without a
-- constructor there do not have the column any more.
data FirstColumn = FirstColumn
  { openRows :: [CandidateRow],
    rigidRows :: Map RigidHead [([TcType], CandidateRow)]
  }

-- | The result is 'Nothing' when the rows have no column. For a constructor,
-- the arguments are separate from the row without its first column.
firstColumn :: [CandidateRow] -> Maybe FirstColumn
firstColumn rows =
  case rows of
    CandidateRow [] _ : _ -> Nothing
    _ -> Just (foldr add (FirstColumn [] Map.empty) rows)
  where
    add (CandidateRow types familyInstance) column =
      case types of
        first : rest
          | Just ty <- first,
            Just (rigid, arguments) <- rigidHead ty ->
              column {rigidRows = Map.insertWith (<>) rigid [(arguments, CandidateRow rest familyInstance)] (rigidRows column)}
          | otherwise -> column {openRows = CandidateRow rest familyInstance : openRows column}
        [] -> column

-- | Forget the first column of the rows of one constructor.
closeColumn :: [([TcType], CandidateRow)] -> [CandidateRow]
closeColumn = map snd

-- | Replace the first column of the rows of one constructor with its
-- arguments. An application with a different number of arguments has no
-- place that agrees, thus its new columns keep nothing apart.
openColumn :: Int -> [([TcType], CandidateRow)] -> [CandidateRow]
openColumn width rows =
  [ CandidateRow (columns width (if length arguments == width then arguments else []) <> rest) familyInstance
  | (arguments, CandidateRow rest familyInstance) <- rows
  ]

constructorWidth :: [([TcType], CandidateRow)] -> Int
constructorWidth rows =
  case rows of
    (arguments, _) : _ -> length arguments
    [] -> 0

-- | A constructor that keeps a type apart from each type with a different
-- constructor.
data RigidHead
  = RigidTyCon !GlobalName
  | RigidLiteral !TyLit
  | RigidArrow
  deriving (Eq, Ord, Show)

-- | The constructor of a type and its visible arguments.
rigidHead :: TcType -> Maybe (RigidHead, [TcType])
rigidHead ty =
  case ty of
    TcTyConApp tyCon _ arguments | not (looseTyCon tyCon) -> Just (RigidTyCon (tyConKey tyCon), arguments)
    TcTyLit literal -> Just (RigidLiteral literal, [])
    TcFunTy argument result -> Just (RigidArrow, [argument, result])
    _ -> Nothing

-- | A constructor that can be equal to a type of a different form. As in
-- GHC, @TYPE r@ and @Constraint@ are not apart. @FUN@ is the constructor of
-- the arrow.
looseTyCon :: TyCon -> Bool
looseTyCon tyCon = tyConName tyCon `elem` ["TYPE", "CONSTRAINT", "Constraint", "FUN"]

-- Decision -------------------------------------------------------------------

-- | An instance with the uniques of its variables. A large family has many
-- pairs, thus these are found only one time for each instance.
data ComparedInstance = ComparedInstance
  { comparedFamilyInstance :: !FamilyInstance,
    comparedUniques :: Set Unique
  }

comparedInstance :: FamilyInstance -> ComparedInstance
comparedInstance familyInstance =
  ComparedInstance familyInstance (Set.fromList (concatMap allUniques (familyInstanceHead familyInstance : maybe [] pure (familyInstanceRight familyInstance))))

-- | Whether two instances of one open family conflict. The types must have
-- no synonyms. The function that gives the kind of a type can fail. The
-- predicate gives the type families.
--
-- Two different instances have different variables. In one module group each
-- variable has its own unique, and each unit has its own range of uniques,
-- see 'Aihc.Tc.Share.publishTcInterface'. The equations of one class
-- instance can share a variable of the instance, but it is then at the same
-- place in both.
familyInstancesConflict :: (TcType -> Maybe TcType) -> (TyCon -> Bool) -> ComparedInstance -> ComparedInstance -> Bool
familyInstancesConflict kindOf family (ComparedInstance left leftUniques) (ComparedInstance right rightUniques) =
  case (familyInstanceHead left, familyInstanceHead right) of
    (TcTyConApp _ leftKinds leftArguments, TcTyConApp _ rightKinds rightArguments) ->
      case unifyParts kindOf family variables (zip leftArguments rightArguments <> pairedKindArguments leftKinds rightKinds) of
        Nothing -> False
        Just overlap ->
          case (familyInstanceRight left, familyInstanceRight right) of
            (Just leftResult, Just rightResult) ->
              overlapInfinite overlap || not (equalType (resolveAll overlap leftResult) (resolveAll overlap rightResult))
            _ -> True
    _ -> False
  where
    variables unique = unique `Set.member` leftUniques || unique `Set.member` rightUniques

-- | The uniques of the free variables of a type and of their kinds.
allUniques :: TcType -> [Unique]
allUniques ty =
  case ty of
    TcTyVar variable -> tvUnique variable : allUniques (tvKind variable)
    TcForAllTy variable body -> allUniques (tvKind variable) <> filter (/= tvUnique variable) (allUniques body)
    _ -> foldMapTypeParts predicateUniques allUniques ty
  where
    predicateUniques predicate =
      case predicate of
        QuantifiedPred binders antecedents consequent -> filter (`notElem` map tvUnique binders) (concatMap predicateUniques (consequent : antecedents))
        _ -> foldMapPredParts (const mempty) allUniques predicate

-- | What makes two left sides equal. In an infinite overlap, a variable
-- must be equal to a type that has the variable, as in @F a a@ and
-- @F [b] b@. GHC does not count such left sides as apart, and a family can
-- reduce to such a type.
data Overlap = Overlap
  { overlapInfinite :: !Bool,
    overlapSubstitution :: !(Map Unique TcType)
  }

-- | Unify pairs of types. The result is 'Nothing' when a pair is apart. A
-- pair that is not known to be apart, as a family application, does not
-- change the substitution. Thus each unifier of all pairs is an instance of
-- the substitution. Each variable can get a type. A variable that is not a
-- variable of the instances comes from the kind of a constructor and is not known.
unifyParts :: (TcType -> Maybe TcType) -> (TyCon -> Bool) -> (Unique -> Bool) -> [(TcType, TcType)] -> Maybe Overlap
unifyParts kindOf family variables = go (Overlap False Map.empty)
  where
    go overlap pairs =
      case pairs of
        [] -> Just overlap
        (left, right) : rest -> step overlap (resolve overlap left) (resolve overlap right) rest
    resolve overlap ty =
      case variableUnique ty >>= (`Map.lookup` overlapSubstitution overlap) of
        Just bound -> resolve overlap bound
        Nothing -> ty
    step overlap left right rest =
      case (left, right) of
        _
          | Just leftVariable <- variableUnique left,
            Just rightVariable <- variableUnique right,
            leftVariable == rightVariable ->
              go overlap rest
          | Just variable <- variableUnique left -> bind overlap variable left right rest
          | Just variable <- variableUnique right -> bind overlap variable right left rest
        (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments)
          | family leftTyCon || family rightTyCon -> go overlap rest
          | leftTyCon == rightTyCon,
            length leftArguments == length rightArguments ->
              go overlap (pairedKindArguments leftKinds rightKinds <> zip leftArguments rightArguments <> rest)
          | leftTyCon == rightTyCon -> go overlap rest
          | looseTyCon leftTyCon && looseTyCon rightTyCon -> go overlap rest
          | otherwise -> Nothing
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          go overlap ((leftArgument, rightArgument) : (leftResult, rightResult) : rest)
        (TcArrowTy, TcArrowTy) -> go overlap rest
        (TcTyLit leftLiteral, TcTyLit rightLiteral)
          | leftLiteral == rightLiteral -> go overlap rest
          | otherwise -> Nothing
        _
          | unknown left || unknown right -> go overlap rest
        (TcAppTy {}, _) -> split
        (_, TcAppTy {}) -> split
        _ -> Nothing
      where
        split =
          case (splitApplication left, splitApplication right) of
            (Just (leftFunction, leftArgument), Just (rightFunction, rightArgument)) ->
              go overlap ((leftFunction, rightFunction) : (leftArgument, rightArgument) : rest)
            _ -> Nothing
    -- A type that can be equal to a type of a different form.
    unknown ty =
      case ty of
        TcTyConApp tyCon _ _ -> family tyCon || looseTyCon tyCon && tyConName tyCon == "FUN"
        TcForAllTy {} -> True
        TcQualTy {} -> True
        TcMetaTv {} -> True
        _ -> False
    -- A variable is equal to a type only when their kinds are equal.
    bind overlap variable variableType ty rest
      | not (variables variable) = go overlap rest
      | variable `elem` allUniques (resolveAll overlap ty) = go overlap {overlapInfinite = True} rest
      | otherwise =
          go
            overlap {overlapSubstitution = Map.insert variable ty (overlapSubstitution overlap)}
            ([(leftKind, rightKind) | Just leftKind <- [kindOf variableType], Just rightKind <- [kindOf ty]] <> rest)

variableUnique :: TcType -> Maybe Unique
variableUnique ty =
  case ty of
    TcTyVar variable -> Just (tvUnique variable)
    _ -> Nothing

-- | The function and the last argument of an application. An arrow is an
-- application of @(->)@.
splitApplication :: TcType -> Maybe (TcType, TcType)
splitApplication ty =
  case ty of
    TcAppTy function argument -> Just (function, argument)
    TcFunTy argument result -> Just (TcAppTy TcArrowTy argument, result)
    TcTyConApp tyCon kindArguments arguments
      | Just (initial, final) <- unsnoc arguments -> Just (TcTyConApp tyCon kindArguments initial, final)
    _ -> Nothing

-- | Apply a substitution to a type until no variable of the type has a type.
-- The substitution has no cycle.
resolveAll :: Overlap -> TcType -> TcType
resolveAll overlap ty
  | any (`Map.member` overlapSubstitution overlap) (allUniques ty) = resolveAll overlap (substituted ty)
  | otherwise = ty
  where
    substituted = applySubst (overlapSubstitution overlap)
