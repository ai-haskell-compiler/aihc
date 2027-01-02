-- | The types that a newtype unwraps to.
module Aihc.Tc.Solve.Coercible.Representation
  ( unwrapEither,
    representationAgainst,
    unwrappings,
    stepLimit,
    tooLarge,
    isDataFamily,
  )
where

import Aihc.Tc.Env
import Aihc.Tc.Kind (tcTypeKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Roles qualified as Roles
import Aihc.Tc.Solve.Coercible.Shape (constructorApplication, hasForAll, hasRigidHead, largerThan, splitApplication)
import Aihc.Tc.Types
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)

-- | The type that an application of a newtype unwraps to. The result is
-- 'Nothing' for a type that does not unwrap.
representation :: TcType -> TcM (Maybe TcType)
representation ty = maybe (pure Nothing) (uncurry (applicationRepresentation ty)) (constructorApplication ty)

-- | The 'representation' of a type from its constructor and arguments.
applicationRepresentation :: TcType -> TyCon -> [TcType] -> TcM (Maybe TcType)
applicationRepresentation ty constructor arguments = do
  info <- lookupDataType constructor
  case info of
    Just dataType
      | dtiFlavor dataType == NewtypeTyCon,
        length arguments <= length (dtiTyVars dataType),
        [con] <- dtiConstructors dataType,
        [field] <- dciFields con,
        Just body <- etaReduce (drop (length arguments) (dtiTyVars dataType)) (dcfiType field) -> do
          let TcModuleIdentity package moduleName' = dciOrigin con
          visible <- isTermVisible (GlobalTerm package moduleName' (dciName con))
          if visible
            then do
              kindSubstitution <- fieldKindSubstitution dataType ty arguments body
              let substitution = Map.fromList (zip (map tvUnique (dtiTyVars dataType)) arguments) `Map.union` kindSubstitution
              pure (Just (applySubst substitution body))
            else pure Nothing
    _ -> familyInstanceRepresentation constructor arguments

-- | The substitution of the arguments replaces each free parameter of the
-- field, with its kind. A binder of a polytype field keeps the kind of
-- the declaration. In @newtype A (f :: k -> Type) = A (forall (t ::
-- k). f t)@, the binder @t@ of @A g@ must have the kind of the argument
-- of @g@, as the binder of the other side has. Thus the kind variables
-- of the declaration get the kinds of the arguments, as in the axiom.
-- A kind argument of the field can also name such a variable: with
-- @newtype N (f :: k) = N (P f)@, the field has the type @P \@k f@.
-- Only the kind of a missing argument can name the variable: with
-- @newtype Rec a (x :: k) = Rec (K1 R a x)@, the kind of @Rec Int@
-- gives @k@.
fieldKindSubstitution :: DataTypeInfo -> TcType -> [TcType] -> TcType -> TcM (Map.Map Unique TcType)
fieldKindSubstitution dataType ty arguments body
  | hasForAll body || any (`notElem` map tvUnique parameters) (Roles.typeVariables body) = do
      argumentKinds <- mapM tcTypeKind arguments
      kind <- tcTypeKind ty
      let (given, missing) = splitAt (length arguments) parameters
          declaredKind = foldr (TcFunTy . tvKind) (dtiResultKind dataType) missing
      pure (fromMaybe Map.empty (matchTypes (declaredKind : map tvKind given) (kind : argumentKinds)))
  | otherwise = pure Map.empty
  where
    parameters = dtiTyVars dataType

-- | A newtype that is not fully applied has a representation when GHC
-- can eta-reduce its axiom. For @newtype Graph a = UG (G.Graph a)@,
-- the unapplied @Graph@ has the representation @G.Graph@. Each missing
-- parameter must be a trailing argument of the field type, and the
-- remaining function must not mention it.
etaReduce :: [TyVarId] -> TcType -> Maybe TcType
etaReduce missing fieldType = do
  body <- stripArguments (reverse missing) fieldType
  if any (`elem` Roles.typeVariables body) (map tvUnique missing)
    then Nothing
    else Just body

-- | Remove the variables from the end of an application, the last one
-- first.
stripArguments :: [TyVarId] -> TcType -> Maybe TcType
stripArguments [] body = Just body
stripArguments (variable : rest) body =
  case splitApplication body of
    Just (function, TcTyVar argument)
      | tvUnique argument == tvUnique variable -> stripArguments rest function
    _ -> Nothing

-- | Unwrap the left type, or the right type if the left one does not
-- unwrap.
unwrapEither :: TcType -> TcType -> TcM (Maybe (TcType, TcType))
unwrapEither left right = do
  leftRepresentation <- representation left
  case leftRepresentation of
    Just inner -> pure (Just (inner, right))
    Nothing -> fmap (left,) <$> representation right

-- | Only a given can relate a type with a rigid head to a newtype that
-- unwraps without end. The search must come to that given, and thus it
-- does not unwrap the newtype. The check unwraps the whole list, so it is
-- only for the first application of the newtype in the search. The
-- visited list has the type itself as its first element.
representationAgainst :: (TcType -> TcM TcType) -> TcType -> TcType -> [TcType] -> TcM (Maybe TcType)
representationAgainst normalize other ty visitedTypes
  | hasRigidHead other && sameHeads ty visitedTypes <= 1 = do
      inner <- representation ty
      hasEnd <- if isJust inner then fst <$> unwrappings normalize [ty] else pure True
      pure (if hasEnd then inner else Nothing)
  | otherwise = representation ty

-- | A type and each type that it unwraps to, and whether the list has an
-- end. A recursive newtype can unwrap to a type of the list, and the
-- search stops there. It can also unwrap to a larger type each time, as
-- @newtype N a = N (N [a])@ does, and then no type comes back. Such a
-- list goes through one of its newtypes again and again, thus the limit
-- is for each newtype. A long chain of different newtypes has no limit,
-- because it has an end.
--
-- When the search reaches the limit, the list stops before the first
-- newtype that comes back. The types after that would only make many
-- more edges for each given.
unwrappings :: (TcType -> TcM TcType) -> [TcType] -> TcM (Bool, [TcType])
unwrappings normalize seen@(current : earlier) = do
  large <- tooLarge current earlier
  if large || sameHeads current earlier >= stepLimit
    then pure (False, beforeRepeatedHead [] (reverse seen))
    else do
      inner <- traverse normalize =<< representation current
      case inner of
        Just next | not (any (equalType next) seen) -> unwrappings normalize (next : seen)
        _ -> pure (True, reverse seen)
unwrappings _ [] = pure (True, [])

-- | The types before the first one with a constructor that comes back.
beforeRepeatedHead :: [TcType] -> [TcType] -> [TcType]
beforeRepeatedHead earlier (ty : rest) | sameHeads ty earlier == 0 = ty : beforeRepeatedHead (ty : earlier) rest
beforeRepeatedHead _ _ = []

-- | The limit for the steps of the search.
stepLimit :: Int
stepLimit = 100

-- | How many of the types are applications of the constructor of this one.
sameHeads :: TcType -> [TcType] -> Int
sameHeads ty types =
  case constructorApplication ty of
    Just (constructor, _) -> length [() | Just (constructor', _) <- map constructorApplication types, constructor == constructor']
    Nothing -> 0

-- | With @newtype N a = N (N (a, a))@, the type doubles at each step, and
-- 100 steps have no end. Thus the search does not unwrap a large
-- application of a newtype that it unwrapped before.
tooLarge :: TcType -> [TcType] -> TcM Bool
tooLarge ty earlier
  | sameHeads ty earlier > 0 && largerThan 1000000 ty = isJust <$> representation ty
  | otherwise = pure False

-- | The representation of a data family application that matches a newtype
-- instance. As for an ordinary newtype, the instance constructor must be in
-- scope. The FC desugarer casts with the axioms of the instance.
familyInstanceRepresentation :: TyCon -> [TcType] -> TcM (Maybe TcType)
familyInstanceRepresentation constructor arguments = do
  family <- isDataFamily constructor
  if not family
    then pure Nothing
    else do
      instances <- getDataFamilyInstances
      let target = TcTyCon constructor arguments
          candidates =
            [ (con, applySubst substitution (dcfiType field))
            | familyInstance <- instances,
              dfiiIsNewtype familyInstance,
              TcTyCon familyTyCon _ <- [dfiiFamilyType familyInstance],
              familyTyCon == constructor,
              [con] <- [dfiiConstructors familyInstance],
              null (dciExTyVars con),
              null (dciTheta con),
              [field] <- [dciFields con],
              Just substitution <- [matchTypes [dciResTy con] [target]]
            ]
      case candidates of
        [(con, inner)] -> do
          let TcModuleIdentity package moduleName' = dciOrigin con
          visible <- isTermVisible (GlobalTerm package moduleName' (dciName con))
          pure (if visible then Just inner else Nothing)
        _ -> pure Nothing

isDataFamily :: TyCon -> TcM Bool
isDataFamily constructor = do
  info <- lookupTyConByIdentity constructor
  pure (fmap tciFlavor info == Just DataFamilyTyCon)
