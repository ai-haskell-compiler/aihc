{-# LANGUAGE OverloadedStrings #-}

-- | The models of the incomplete pattern check.
--
-- A model describes a set of values: for each variable, the constructor
-- that it has or the constructors that it does not have. The check starts
-- with a model of all values, and each clause removes the values that it
-- matches. The method is \"Lower Your Guards\" (Graf, Peyton Jones, and
-- Scott, ICFP 2020). Only the part that finds the uncovered values is
-- here.
module Aihc.Tc.Coverage.Model
  ( Model,
    Var,
    emptyModel,
    assumeInModel,
    modelType,
    setModelType,
    freshVar,
    conVar,
    aliasVar,
    lookupAlias,
    lookupExpr,
    nameExpr,
    Con (..),
    ConKey (..),
    Shape (..),
    LiteralKey (..),
    conOfDataCon,
    sumCon,
    dataConstructors,
    forceVar,
    varFields,
    takeCon,
    refuseCon,
    refineCon,
    witnesses,
    Witness (..),
  )
where

import Aihc.Resolve (Entity, globalTerm)
import Aihc.Tc.Coverage.Types
import Aihc.Tc.Env
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Syntax (Expr)
import Aihc.Tc.Types
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | A variable of the model. It stands for one value.
type Var = Int

-- | The identity of a constructor in a pattern.
data ConKey
  = ConNamed !Entity
  | ConTuple
  | -- | The alternative of an unboxed sum.
    ConSum !Int
  | ConLiteral !LiteralKey
  deriving (Eq, Ord, Show)

data LiteralKey
  = LiteralNumber !Rational
  | LiteralChar !Char
  | LiteralText !Text
  deriving (Eq, Ord, Show)

data Con = Con
  { conKey :: !ConKey,
    -- | The name for a message.
    conName :: !Text,
    conShape :: !Shape
  }

-- | How a constructor matches.
data Shape
  = -- | A constructor of a data type. The flag tells whether the data type
    -- is a newtype. A match on a newtype does not force the value.
    ShapeData !DataConInfo !Bool
  | -- | A pattern synonym with this number of arguments. It can overlap
    -- with each other constructor.
    ShapePatSyn !PatSynInfo
  | -- | A tuple with this number of items, and whether it is boxed.
    ShapeTuple !Bool !Int
  | ShapeSum !Int
  | -- | A literal, and whether its type is fixed. Two different literals
    -- of a type with a user-defined @Eq@ instance can be equal.
    ShapeLiteral !Bool

data VarInfo = VarInfo
  { varType :: !(Maybe TcType),
    -- | The constructors that the value matches, with the variables of
    -- their fields.
    varCons :: ![(Con, [Var])],
    -- | The constructors that the value does not match, last one first.
    varRefused :: ![Con],
    varRefusedKeys :: !(Set ConKey),
    -- | Whether the value is evaluated. Then it is not bottom.
    varForced :: !Bool
  }

data Model = Model
  { modelNext :: !Int,
    modelVars :: !(IntMap VarInfo),
    -- | The variables of the program.
    modelAliases :: !(Map Entity Var),
    -- | The expressions of the program that have a variable. A second match
    -- on an equal expression gets the same variable.
    modelExprs :: ![(Expr, Var)],
    modelTypes :: !TypeFacts,
    -- | Whether a match of the model has a constructor that the type maybe
    -- does not permit. Then it is not known that the values exist.
    modelUncertain :: !Bool
  }

emptyModel :: Model
emptyModel = Model 0 IntMap.empty Map.empty [] noTypeFacts False

-- | Add the predicates of a signature.
assumeInModel :: Facts -> [Pred] -> Model -> Model
assumeInModel facts predicates model =
  model {modelTypes = snd (assumePredicates facts predicates (modelTypes model))}

freshVar :: Maybe TcType -> Model -> (Var, Model)
freshVar ty model =
  ( var,
    model
      { modelNext = var + 1,
        modelVars = IntMap.insert var (VarInfo ty [] [] Set.empty False) (modelVars model)
      }
  )
  where
    var = modelNext model

-- | A variable with a known constructor and the variables of its fields.
conVar :: Con -> [Var] -> Model -> (Var, Model)
conVar con fields model =
  let (var, model') = freshVar Nothing model
   in (var, changeVar (\info -> info {varCons = [(con, fields)], varForced = True}) var model')

freshVars :: [Maybe TcType] -> Model -> ([Var], Model)
freshVars types model = (reverse vars, model')
  where
    (vars, model') = List.foldl' step ([], model) types
    step (found, current) ty = let (var, next) = freshVar ty current in (var : found, next)

varInfo :: Var -> Model -> VarInfo
varInfo var model = fromMaybe (VarInfo Nothing [] [] Set.empty False) (IntMap.lookup var (modelVars model))

changeVar :: (VarInfo -> VarInfo) -> Var -> Model -> Model
changeVar change var model = model {modelVars = IntMap.adjust change var (modelVars model)}

-- | The type of a variable with all known equalities.
modelType :: Facts -> Model -> Var -> Maybe TcType
modelType facts model var = normalizeType facts (modelTypes model) <$> varType (varInfo var model)

-- | Give a variable the type of a pattern, if it has no type with a known
-- type constructor. The two types are equal in a correct program.
setModelType :: Facts -> Maybe TcType -> Var -> Model -> Model
setModelType facts annotated var model =
  case (annotated, modelType facts model var) of
    (Nothing, _) -> model
    (Just ty, Nothing) -> withType ty
    (Just ty, Just known)
      | sameType ty known -> model
      | otherwise ->
          let linked = case assumeEqualities facts [(known, ty)] (modelTypes model) of
                (Impossible, _) -> model
                (_, types) -> model {modelTypes = types}
           in case known of
                TcTyConApp tyCon _ _ | not (factIsTypeFamily facts tyCon) -> linked
                _ -> changeVar (\info -> info {varType = Just ty}) var linked
  where
    withType ty = changeVar (\info -> info {varType = Just ty}) var model

aliasVar :: Entity -> Var -> Model -> Model
aliasVar entity var model = model {modelAliases = Map.insert entity var (modelAliases model)}

lookupAlias :: Entity -> Model -> Maybe Var
lookupAlias entity = Map.lookup entity . modelAliases

lookupExpr :: Expr -> Model -> Maybe Var
lookupExpr expr = List.lookup expr . modelExprs

nameExpr :: Expr -> Var -> Model -> Model
nameExpr expr var model = model {modelExprs = (expr, var) : modelExprs model}

-- Constructors

conOfDataCon :: Bool -> DataConInfo -> Con
conOfDataCon isNewtype info =
  Con (ConNamed (dataConEntity info)) (dciName info) (ShapeData info isNewtype)

dataConEntity :: DataConInfo -> Entity
dataConEntity info = let TcModuleIdentity package modu = dciOrigin info in globalTerm package modu (dciName info)

-- | All constructors of a type. 'Nothing' when the type is not a data
-- type, or when the check does not know it.
dataConstructors :: Facts -> TcType -> Maybe [Con]
dataConstructors facts ty =
  case ty of
    TcTyConApp tyCon _ _
      | Just info <- factDataType facts tyCon,
        dtiFlavor info `elem` [DataTyCon, NewtypeTyCon],
        not (null (dtiConstructors info)) || not (isPrimitive tyCon) ->
          Just (map (conOfDataCon (dtiFlavor info == NewtypeTyCon)) (dtiConstructors info))
      | instances@(_ : _) <- [info | info <- factFamilyInstances facts tyCon, isMatch (matchTypes [dfiiFamilyType info] [ty])] ->
          Just (concat [map (conOfDataCon (dfiiIsNewtype info)) (dfiiConstructors info) | info <- take 1 instances])
    _ -> Nothing
  where
    isMatch = maybe False (const True)
    -- A primitive type, such as @Int#@, has values but no constructors.
    isPrimitive tyCon = tyConPackageId tyCon == tyConPackageId (factBoolTyCon facts)

-- | All constructors of a value with this type and these refused
-- constructors. An unboxed sum has no declaration, so a refused
-- alternative gives the number of alternatives.
constructorsOf :: Facts -> Maybe TcType -> [Con] -> Maybe [Con]
constructorsOf facts ty refused =
  case [arity | Con {conShape = ShapeSum arity} <- refused] of
    arity : _ -> Just (map (sumCon arity) [0 .. arity - 1])
    [] -> dataConstructors facts =<< ty

-- | The alternative of an unboxed sum with this number of alternatives.
sumCon :: Int -> Int -> Con
sumCon arity alternative = Con (ConSum alternative) "" (ShapeSum arity)

-- | The constructor is the only one of its type, so its match cannot fail.
irrefutable :: Con -> Bool
irrefutable con =
  case conShape con of
    ShapeTuple {} -> True
    ShapeData _ isNewtype -> isNewtype
    _ -> False

-- | A match of a tuple or a newtype constructor does not remove a value.
forcesValue :: Con -> Bool
forcesValue con =
  case conShape con of
    ShapeData _ isNewtype -> not isNewtype
    _ -> True

-- | Whether a value cannot match both constructors.
disjoint :: Con -> Con -> Bool
disjoint left right =
  conKey left /= conKey right
    && case (conShape left, conShape right) of
      (ShapePatSyn {}, _) -> False
      (_, ShapePatSyn {}) -> False
      (ShapeLiteral leftFixed, ShapeLiteral rightFixed) -> leftFixed && rightFixed
      (ShapeLiteral {}, _) -> False
      (_, ShapeLiteral {}) -> False
      _ -> True

-- | The evaluated values of a variable.
forceVar :: Var -> Model -> Model
forceVar = changeVar (\info -> info {varForced = True})

-- | The variables of the fields, when the value has the constructor
-- already.
varFields :: Con -> Var -> Model -> Maybe [Var]
varFields con var model =
  List.lookup (conKey con) [(conKey known, fields) | (known, fields) <- varCons (varInfo var model)]

-- | The values of a variable that have a constructor, with the variables of
-- its fields. 'Nothing' when no value has it. The type arguments are those
-- of the pattern in the program, or an empty list.
takeCon :: Facts -> Con -> [TcType] -> Var -> Model -> Maybe ([Var], Model)
takeCon facts con arguments var model
  | conKey con `Set.member` varRefusedKeys info = Nothing
  | any (disjoint con . fst) (varCons info) = Nothing
  | otherwise =
      case refineCon facts con arguments var model of
        (Impossible, _, _) -> Nothing
        (verdict, fields, refined)
          -- The value can have no member of a @COMPLETE@ set now.
          | not (null (varRefused info)), inhabited facts recursionLimit refined var == Impossible -> Nothing
          | otherwise -> Just (fields, refined {modelUncertain = modelUncertain refined || verdict == Unknown})
  where
    info = varInfo var model

-- | The values of a variable that do not have a constructor. 'Nothing' when
-- there is no such value.
refuseCon :: Facts -> Con -> Var -> Model -> Maybe Model
refuseCon facts con var model
  | irrefutable con = Nothing
  | any (disjoint con . fst) (varCons info) = Just model
  | conKey con `Set.member` varRefusedKeys info = Just model
  | inhabited facts recursionLimit refused var == Impossible = Nothing
  | otherwise = Just refused
  where
    info = varInfo var model
    refused =
      changeVar
        (\old -> old {varRefused = con : varRefused old, varRefusedKeys = Set.insert (conKey con) (varRefusedKeys old), varForced = True})
        var
        model

-- | Give a variable a constructor. The result has the variables of its
-- fields. The verdict tells whether the type permits the constructor.
refineCon :: Facts -> Con -> [TcType] -> Var -> Model -> (Verdict, [Var], Model)
refineCon facts con arguments var model =
  case conShape con of
    ShapeData info isNewtype ->
      let (verdict, types, typed) = instantiateDataCon facts info arguments (modelType facts model var) model
          (fields, extended) = freshVars (map Just types) typed
          -- A newtype value and its field are the same value, thus an
          -- evaluated newtype value has an evaluated field.
          evaluated = isNewtype && varForced (varInfo var model)
          strict = [field | (field, fieldInfo) <- zip fields (dciFields info), evaluated || dcfiStrict fieldInfo]
       in (verdict, fields, attach fields (List.foldl' (flip forceVar) extended strict))
    ShapePatSyn info -> plain (replicate (psiArity info) Nothing)
    ShapeTuple _ count ->
      plain $ case modelType facts model var of
        Just (TcTyConApp _ _ items) | length items == count -> map Just items
        _ -> replicate count Nothing
    ShapeSum _ -> plain $ case (conKey con, modelType facts model var) of
      (ConSum alternative, Just (TcTyConApp _ _ items)) | ty : _ <- drop alternative items -> [Just ty]
      _ -> [Nothing]
    ShapeLiteral _ -> plain []
  where
    plain types =
      let (fields, extended) = freshVars types model
       in (Possible, fields, attach fields extended)
    attach fields =
      changeVar
        (\info -> info {varCons = varCons info <> [(con, fields)], varForced = varForced info || forcesValue con})
        var

-- | The field types of a constructor for a value of this type. The type
-- equalities of the constructor go into the model.
--
-- The type arguments are for the universal and the existential variables.
-- With them, the types of the fields have the same existential variables as
-- the types in the program.
instantiateDataCon :: Facts -> DataConInfo -> [TcType] -> Maybe TcType -> Model -> (Verdict, [TcType], Model)
instantiateDataCon facts info arguments valueType model =
  (verdict, map (applySubst substitution) (dataConArgTypes info), renamed {modelTypes = types})
  where
    universal = case valueType of
      Just ty -> fromMaybe Map.empty (matchTypes [dciResTy info] [ty])
      Nothing -> Map.empty
    variables = dciUnivTyVars info <> dciExTyVars info
    existential
      | length arguments == length variables =
          Map.fromList (drop (length (dciUnivTyVars info)) (zip (map tvUnique variables) arguments))
      | otherwise = Map.empty
    known = Map.union universal existential
    missing = [variable | variable <- variables, isNothing (Map.lookup (tvUnique variable) known)]
    start = modelNext model
    -- A fresh type variable takes its number from the same supply as the
    -- variables of the model.
    renamed = model {modelNext = start + length missing}
    fresh = Map.fromList [(tvUnique variable, TcTyVar (mkTyVarId (tvName variable) (Unique (negate (number + 1))) (tvKind variable))) | (number, variable) <- zip [start ..] missing]
    substitution = Map.union known fresh
    resultEquality = case valueType of
      Just ty | Map.null universal, not (null (dciUnivTyVars info)) -> [(applySubst substitution (dciResTy info), ty)]
      _ -> []
    (resultVerdict, resultTypes) = assumeEqualities facts resultEquality (modelTypes model)
    (verdict, types)
      | resultVerdict == Impossible = (Impossible, resultTypes)
      | otherwise =
          let (contextVerdict, contextTypes) = assumePredicates facts (map (applySubstPred substitution) (dciTheta info)) resultTypes
           in (resultVerdict `worst` contextVerdict, contextTypes)

-- Values that exist

-- | The number of strict fields that the test goes into. A strict field of
-- a recursive type would have no end.
recursionLimit :: Int
recursionLimit = 4

-- | Whether a variable of the model has a value.
inhabited :: Facts -> Int -> Model -> Var -> Verdict
inhabited facts fuel model var
  | not (varForced info) = Possible
  -- As in GHC, this test also applies to a value with a known constructor.
  | any (all excluded) (refusedSets facts ty (varRefused info)) = Impossible
  | not (null (varCons info)) = Possible
  | fuel <= 0 = Possible
  | otherwise =
      case constructorsOf facts ty (varRefused info) of
        Just constructors -> best (map verdictOf (filter notRefused constructors))
        Nothing
          | isNothing ty, null (varRefused info) -> Unknown
          | otherwise -> Possible
  where
    info = varInfo var model
    ty = modelType facts model var
    excluded key = key `Set.member` varRefusedKeys info || any (otherDataCon key . fst) (varCons info)
    -- A value has only one constructor of its data type.
    otherDataCon key known =
      case (key, conShape known) of
        (ConNamed entity, ShapeData {}) -> key /= conKey known && isNothing (factPatSyn facts entity)
        _ -> False
    notRefused con = conKey con `Set.notMember` varRefusedKeys info
    verdictOf con = conVerdict facts fuel con var model
    best verdicts =
      case List.dropWhile (/= Possible) verdicts of
        _ : _ -> Possible
        [] -> maximum (Impossible : verdicts)

-- | Whether a value with this constructor exists.
conVerdict :: Facts -> Int -> Con -> Var -> Model -> Verdict
conVerdict facts fuel con var model =
  case refineCon facts con [] var model of
    (Impossible, _, _) -> Impossible
    (verdict, fields, refined) ->
      List.foldl' (\current field -> if current == Impossible then current else current `worst` inhabited facts (fuel - 1) refined field) verdict fields

-- | The members of the @COMPLETE@ sets that contain one of the
-- constructors and that apply to the type.
refusedSets :: Facts -> Maybe TcType -> [Con] -> [[ConKey]]
refusedSets facts ty refused =
  [ map ConNamed (completeSetMembers set)
  | Con {conKey = ConNamed entity} <- refused,
    set <- factCompleteSets facts entity,
    applies (completeSetType set)
  ]
  where
    applies Nothing = True
    applies (Just key) =
      case ty of
        Just (TcTyConApp tyCon _ _) -> key == tyConKey tyCon
        _ -> False

-- | An example of a value that no clause matches.
data Witness
  = WitnessAny
  | WitnessCon !Con ![Witness]
  | -- | Each value that is not one of these literals or pattern synonyms.
    WitnessNot ![Text]

-- | The examples of a model, one for each different value of the given
-- variables. Each example has one item for each variable.
witnesses :: Facts -> [Var] -> Model -> [[Witness]]
witnesses facts roots model =
  [ map (witness complete) roots
  | not (modelUncertain model),
    complete <- instantiateAll facts roots model,
    all (\var -> inhabited facts recursionLimit complete var == Possible) (IntMap.keys (modelVars complete))
  ]

witness :: Model -> Var -> Witness
witness model var =
  case varCons info of
    [] | null (varRefused info) -> WitnessAny
    [] -> WitnessNot (reverse (map conName (varRefused info)))
    (con, fields) : _ -> WitnessCon con (map (witness model) fields)
  where
    info = varInfo var model

-- | Give a constructor to each variable that has refused constructors.
instantiateAll :: Facts -> [Var] -> Model -> [Model]
instantiateAll facts vars model =
  case vars of
    [] -> [model]
    var : rest ->
      let info = varInfo var model
       in case varCons info of
            (_, fields) : _ -> instantiateAll facts (fields <> rest) model
            [] ->
              case remaining info var of
                Nothing -> instantiateAll facts rest model
                Just constructors ->
                  [ complete
                  | con <- constructors,
                    conVerdict facts recursionLimit con var model == Possible,
                    let (_, _, refined) = refineCon facts con [] var model,
                    complete <- instantiateAll facts rest refined
                  ]
  where
    remaining info var
      | null (varRefused info) = Nothing
      | otherwise =
          let ty = modelType facts model var
              notRefused con = conKey con `Set.notMember` varRefusedKeys info
              isLiteral con = case conShape con of
                ShapeLiteral _ -> True
                _ -> False
              declared
                | all isLiteral (varRefused info) = Nothing
                -- A program does not see the constructor of a type such as
                -- @Int@.
                | Just [con] <- constructors, T.isSuffixOf "#" (conName con), all ((/= conKey con) . conKey) (varRefused info) = Nothing
                | otherwise = constructors
              constructors = constructorsOf facts ty (varRefused info)
              -- A complete set gives examples, as the constructors of a
              -- data type do.
              members keys = traverse (member (fromMaybe [] declared)) [entity | ConNamed entity <- keys, ConNamed entity `Set.notMember` varRefusedKeys info]
              choices = maybe id ((:) . filter notRefused) declared (mapMaybe members (refusedSets facts ty (varRefused info)))
           in -- As in GHC, the set with the fewest examples is the best.
              listToMaybe (List.sortOn length choices)
    member declared entity =
      case factPatSyn facts entity of
        Just info -> Just (Con (ConNamed entity) (psiName info) (ShapePatSyn info))
        Nothing -> List.find ((== ConNamed entity) . conKey) declared
