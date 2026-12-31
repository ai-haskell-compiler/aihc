-- | The roles of the parameters of a data type.
--
-- The rules need the facts of other type constructors: the data types of
-- the fields, and which class is @Coercible@. The caller gives these facts.
-- Thus, the constraint solver and a consumer of a module interface use the
-- same rules.
module Aihc.Tc.Roles
  ( Role (..),
    RoleFacts (..),
    tyConRoles,
    isPhantomParameter,
    permitsPhantomRole,
    isRepresentationParameter,
    isRepresentationPredicate,
    constructorAtParameter,
    typeVariables,
  )
where

import Aihc.Tc.Env (ClassInfo (..), DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..), Role (..), annotatedRole)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Types
import Control.Monad (zipWithM)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The facts of other type constructors that the rules use.
data RoleFacts m = RoleFacts
  { -- | The data type of a type constructor, if it is a data type.
    roleFactsDataType :: TyCon -> m (Maybe DataTypeInfo),
    -- | Whether a class is @Coercible@.
    roleFactsIsCoercible :: TyCon -> m Bool,
    -- | The class of a type constructor, if it is a class.
    roleFactsClass :: TyCon -> m (Maybe ClassInfo)
  }

-- | The role of each parameter of a data type. A parameter with a role
-- annotation has that role. A parameter that no field, context, or
-- constructor result type uses is phantom. A parameter that the fields use
-- only in representation positions is representational. Each other
-- parameter is nominal.
tyConRoles :: (Monad m) => RoleFacts m -> DataTypeInfo -> m [Role]
tyConRoles facts dataType =
  mapM role [0 .. length (dtiTyVars dataType) - 1]
  where
    constructor = dtiTyCon dataType
    role index = do
      phantom <- isPhantomParameter facts constructor index
      if phantom
        then pure PhantomRole
        else do
          representational <- isRepresentationParameter facts constructor index
          pure (if representational then RepresentationalRole else NominalRole)

-- | Whether one parameter of a data type is phantom: no field, context,
-- or constructor result type uses it, and no role annotation gives it a
-- stronger role. A field that gives the parameter only to phantom parameters of
-- other data types does not use it, as in GHC. Thus the parameter of
-- @data Managed a = Managed (ForeignPtr a)@ is phantom.
isPhantomParameter :: (Monad m) => RoleFacts m -> TyCon -> Int -> m Bool
isPhantomParameter facts = phantomParameter facts []

-- | A recursive data type uses the same parameter check at each
-- occurrence, so an occurrence that the check already visits is phantom.
phantomParameter :: (Monad m) => RoleFacts m -> [(TyCon, Int)] -> TyCon -> Int -> m Bool
phantomParameter facts visited constructor index
  | (constructor, index) `elem` visited = pure True
  | otherwise = do
      info <- roleFactsDataType facts constructor
      case info of
        Just dataType
          | Just role <- annotatedRole dataType index -> pure (role == PhantomRole)
          | otherwise -> unusedParameter facts visited dataType index
        Nothing -> pure False

-- | Whether the constructors of a data type permit the phantom role for
-- one parameter. The check does not read the role annotation of that
-- parameter, so a check of the annotation can use it.
permitsPhantomRole :: (Monad m) => RoleFacts m -> DataTypeInfo -> Int -> m Bool
permitsPhantomRole facts = unusedParameter facts []

unusedParameter :: (Monad m) => RoleFacts m -> [(TyCon, Int)] -> DataTypeInfo -> Int -> m Bool
unusedParameter facts visited dataType index =
  case drop index (dtiTyVars dataType) of
    parameter : _ -> and <$> mapM (unused parameter) (dtiConstructors dataType)
    [] -> pure False
  where
    next = (dtiTyCon dataType, index) : visited
    unused parameter con = case constructorAtParameter dataType index con of
      Just substitution
        | not (any (mentions parameter . applySubst substitution . tvKind) (dciExTyVars con)),
          not (any (mentionsPred parameter . applySubstPred substitution) (dciTheta con)) ->
            not . or <$> mapM (phantomUse facts next parameter . applySubst substitution . dcfiType) (dciFields con)
      _ -> pure False

-- | Whether a type uses a variable at a position that is not phantom.
phantomUse :: (Monad m) => RoleFacts m -> [(TyCon, Int)] -> TyVarId -> TcType -> m Bool
phantomUse facts visited variable ty
  | not (mentions variable ty) = pure False
  | otherwise = case ty of
      TcTyConApp constructor kindArguments arguments
        | not (any (mentions variable) kindArguments) ->
            or <$> zipWithM argumentUse [0 ..] arguments
        where
          argumentUse index argument
            | not (mentions variable argument) = pure False
            | otherwise = do
                phantom <- phantomParameter facts visited constructor index
                if phantom then pure False else phantomUse facts visited variable argument
      TcFunTy argument result ->
        (||) <$> phantomUse facts visited variable argument <*> phantomUse facts visited variable result
      TcForAllTy binder body
        | not (mentions variable (tvKind binder)) -> phantomUse facts visited variable body
      _ -> pure True

-- | The substitution from the variables of a constructor to the
-- parameters of its data type, for the check of one parameter.
--
-- A GADT constructor can fix an index, as @Codec Json a b@ does. The fixed
-- index is an equality, so it makes only its own parameter nominal, as in
-- GHC. Each other parameter that the result type gives as a variable gets
-- that variable. The variable must not occur in another result argument,
-- because then an equality mentions the parameter.
constructorAtParameter :: DataTypeInfo -> Int -> DataConInfo -> Maybe (Map Unique TcType)
constructorAtParameter dataType index con =
  case matchTypes [dciResTy con] [expected] of
    Just substitution -> Just substitution
    Nothing -> case dciResTy con of
      TcTyCon _ arguments
        | index < length arguments,
          length arguments == length parameters,
          TcTyVar variable <- arguments !! index,
          length (filter (elem (tvUnique variable) . typeVariables) arguments) == 1 ->
            Just (Map.singleton (tvUnique variable) (TcTyVar (parameters !! index)))
      _ -> Nothing
  where
    parameters = dtiTyVars dataType
    expected = TcTyCon (dtiTyCon dataType) (map TcTyVar parameters)

-- | Whether one parameter of a type constructor holds its representation
-- role. Newtype deriving lifts coercions through such parameters.
isRepresentationParameter :: (Monad m) => RoleFacts m -> TyCon -> Int -> m Bool
isRepresentationParameter facts = representationParameter facts []

-- | A parameter can change representation only through representation
-- positions. Recursive data types use the same parameter check at each
-- occurrence.
representationParameter :: (Monad m) => RoleFacts m -> [(TyCon, Int)] -> TyCon -> Int -> m Bool
representationParameter facts visited constructor index
  | (constructor, index) `elem` visited = pure True
  | otherwise = do
      info <- roleFactsDataType facts constructor
      case info of
        Just dataType
          | Just role <- annotatedRole dataType index -> pure (role /= NominalRole)
          | index < length (dtiTyVars dataType) -> do
              let parameter = dtiTyVars dataType !! index
              and <$> mapM (checkConstructor parameter dataType) (dtiConstructors dataType)
          | otherwise -> pure False
        Nothing -> pure False
  where
    next = (constructor, index) : visited
    -- An existential variable is not a parameter, so the fields decide
    -- the role as they do in a constructor without one. An existential
    -- whose kind mentions the parameter makes it nominal.
    checkConstructor parameter dataType con
      | Just substitution <- constructorAtParameter dataType index con,
        not (any (mentions parameter . applySubst substitution . tvKind) (dciExTyVars con)) = do
          contextAllows <- and <$> mapM (contextPosition parameter . applySubstPred substitution) (dciTheta con)
          fieldsAllow <- and <$> mapM (representationPosition facts next parameter . applySubst substitution . dcfiType) (dciFields con)
          pure (contextAllows && fieldsAllow)
      | otherwise = pure False
    contextPosition parameter = predicatePosition facts next parameter

-- | Whether a constructor context uses a variable only in representation
-- positions, so that the context permits a representational role.
isRepresentationPredicate :: (Monad m) => RoleFacts m -> TyVarId -> Pred -> m Bool
isRepresentationPredicate facts = predicatePosition facts []

-- | Whether a predicate uses a variable only in representation positions.
--
-- Both arguments of a @Coercible@ predicate are representation positions,
-- as the role of @Coercible@ is representational. The argument of a class
-- parameter with an explicit representational role is a representation
-- position, as in GHC. The head variable of a constraint @c t@ is also a
-- representation position. Any other predicate that mentions the variable
-- makes it nominal.
predicatePosition :: (Monad m) => RoleFacts m -> [(TyCon, Int)] -> TyVarId -> Pred -> m Bool
predicatePosition facts visited variable predicate =
  case predicate of
    ClassPredApp className classKindArguments arguments -> do
      coercible <- roleFactsIsCoercible facts className
      classInfo <- roleFactsClass facts className
      let representational index
            | coercible && length arguments == 2 = True
            | otherwise = maybe False (or . take 1 . drop index . ciRepresentationalRoles) classInfo
          checkArgument index argument
            | not (mentions variable argument) = pure True
            | representational index = representationPosition facts visited variable argument
            | otherwise = pure False
      -- A kind argument is nominal: a parameter that a kind argument
      -- mentions is not representational.
      if any (mentions variable) classKindArguments
        then pure False
        else and <$> zipWithM checkArgument [0 ..] arguments
    EqPred left right -> pure (not (mentions variable left || mentions variable right))
    IParamPred _ payload -> pure (not (mentions variable payload))
    -- The head variable of @c t@ is a representation position, as in the
    -- type application @f a@. The arguments stay nominal.
    IrredPred constraint
      | mentions variable constraint -> representationPosition facts visited variable constraint
      | otherwise -> pure True
    QuantifiedPred {} -> pure False

representationPosition :: (Monad m) => RoleFacts m -> [(TyCon, Int)] -> TyVarId -> TcType -> m Bool
representationPosition facts visited variable ty = case ty of
  TcTyVar binder -> pure (not (mentions variable (tvKind binder)))
  TcMetaTv _ -> pure False
  TcArrowTy -> pure False
  TcTyLit {} -> pure False
  TcKindedTyCon {} -> pure True
  TcFunTy argument result -> do
    left <- representationPosition facts visited variable argument
    right <- representationPosition facts visited variable result
    pure (left && right)
  TcTyCon constructor arguments ->
    and <$> zipWithM checkArgument [0 ..] arguments
    where
      checkArgument index argument
        | not (mentions variable argument) = pure True
        | otherwise = do
            phantom <- phantomParameter facts [] constructor index
            if phantom
              then pure True
              else do
                allowed <- representationParameter facts visited constructor index
                if allowed then representationPosition facts visited variable argument else pure False
  TcAppTy function argument
    | mentions variable argument -> pure False
    | otherwise -> representationPosition facts visited variable function
  TcForAllTy binder body
    | mentions variable (tvKind binder) -> pure False
    | otherwise -> representationPosition facts visited variable body
  -- A constraint in a field is like an argument of the class type
  -- constructor. Thus each predicate and the body must allow the change.
  TcQualTy predicates body -> do
    predicatesAllow <- and <$> mapM (predicatePosition facts visited variable) predicates
    bodyAllows <- representationPosition facts visited variable body
    pure (predicatesAllow && bodyAllows)

mentions :: TyVarId -> TcType -> Bool
mentions variable = elem (tvUnique variable) . typeVariables

mentionsPred :: TyVarId -> Pred -> Bool
mentionsPred variable = elem (tvUnique variable) . predicateVariables

typeVariables :: TcType -> [Unique]
typeVariables ty = nub $ case ty of
  TcTyVar binder -> [tvUnique binder] <> typeVariables (tvKind binder)
  TcForAllTy binder body -> typeVariables (tvKind binder) <> filter (/= tvUnique binder) (typeVariables body)
  _ -> foldMapTypeParts predicateVariables typeVariables ty

predicateVariables :: Pred -> [Unique]
predicateVariables predicate = case predicate of
  QuantifiedPred binders antecedents consequent ->
    concatMap (filter (`notElem` map tvUnique binders) . predicateVariables) (consequent : antecedents)
  _ -> foldMapPredParts (const mempty) typeVariables predicate
