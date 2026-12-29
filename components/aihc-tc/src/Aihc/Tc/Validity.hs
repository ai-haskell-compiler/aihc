{-# LANGUAGE OverloadedStrings #-}

-- | Validity checks of declarations that GHC makes when it registers them.
--
-- Each check rejects a declaration that GHC rejects. Where the type checker
-- knows less than GHC, as the roles of a primitive type, a check accepts the
-- declaration. Thus a check can miss an invalid declaration, but it does
-- not reject a valid one.
module Aihc.Tc.Validity
  ( checkInstanceTermination,
    checkFamilyEquationPatterns,
    checkInjectiveEquation,
    checkOwnFamilyInstances,
    checkRepeatedDataFamilyInstance,
    checkImportedFamilyInstances,
    checkAssociatedInstanceIndices,
    checkRoleAnnotation,
    checkDefaultSignatureShape,
    checkSharedFieldResults,
    appliedTyCons,
    isTypeFamily,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Annotations (renderTcType)
import Aihc.Tc.Env (DataConInfo (..), DataConFieldInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), annotatedRole, dataFamilyAxiomKey)
import Aihc.Tc.Env qualified as Env (Role (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.FamilyOverlap
import Aihc.Tc.FunDep (UnifyOpen (..), atPositions, freshenTypes, unifyOpen)
import Aihc.Tc.Kind (expandTcTypeSynonyms)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad (TcM, emitError, getDataFamilyInstanceMap, getFamilyInstances, getImportedFamilyPairs, getKindLookup, getKinds, getOwnFamilyInstances, getTypeFamilyInstanceMap, getTypeFamilyInstances, getUndecidableInstances, lookupDataType, lookupTyConByIdentity, sameTypeFamilyEquation)
import Aihc.Tc.Roles (constructorAtParameter, isRepresentationPredicate)
import Aihc.Tc.Solve.Coercible (solverRoleFacts)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reduceTypeFamilies)
import Aihc.Tc.Syntax (Role (..))
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (filterM, forM_, join, unless, when, (>=>))
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- Instance termination -------------------------------------------------------

-- | Check the Paterson conditions on the context of an instance, as GHC
-- does without @UndecidableInstances@. Each class constraint of the context
-- must have no type family application, no type variable more often than
-- the head, and fewer constructors and variables than the head. Without
-- these conditions, the solver can loop on the instance. As in GHC, the
-- head types include the invisible kind arguments of the class, and the
-- constraints count only their visible arguments.
checkInstanceTermination :: Maybe SourceSpan -> [TcType] -> [Pred] -> TcM ()
checkInstanceTermination loc headTypes context = do
  undecidable <- getUndecidableInstances
  unless undecidable $ do
    heads <- mapM normalized headTypes
    let headSize = sum (map typeSize heads)
        -- The head also counts the variables of its kinds. In @SingI
        -- ('WrapSing (s :: Sing a))@ the head names @a@ only in a kind. This
        -- makes the check lenient where GHC can count otherwise.
        headVariables = concatMap allVariables heads
    forM_ context $ \predicate ->
      case predicate of
        ClassPred classTyCon arguments
          | tyConName classTyCon `notElem` terminatingClasses -> do
              arguments' <- mapM normalized arguments
              families <- filterM isTypeFamily (concatMap appliedTyCons arguments')
              let variables = visibleVariables =<< arguments'
                  excess = [variable | variable <- nub variables, count variable variables > count variable headVariables]
                  report message = emitError loc (OtherError ("the constraint " <> T.unpack (tyConName classTyCon) <> " of the instance context " <> message <> " (UndecidableInstances permits it)"))
              if not (null families)
                then report "has a type family application"
                else
                  if not (null excess)
                    then report "mentions a type variable more often than the instance head"
                    -- A constraint without type variables cannot make the
                    -- solver loop. GHC still counts its size, but this
                    -- check accepts it, as a standalone deriving context
                    -- @Show Int => Show Weight@ from Template Haskell.
                    else when (not (null variables) && sum (map typeSize arguments') >= headSize) (report "is no smaller than the instance head")
        _ -> pure ()
  where
    count variable = length . filter (== variable)
    normalized = zonkType >=> expandTcTypeSynonyms Set.empty
    -- GHC does not check these classes, because their instances are built
    -- in and do not recurse.
    terminatingClasses = ["Typeable", "Coercible", "~", "~~", "WithDict", "Unsatisfiable"]

-- | The size of a type as GHC counts it for the Paterson conditions: the
-- number of type constructors and type variables. Kind arguments do not
-- count.
typeSize :: TcType -> Int
typeSize ty =
  case ty of
    TcTyConApp _ _ arguments -> 1 + sum (map typeSize arguments)
    -- GHC counts the multiplicity of the arrow, and not the arrow.
    TcFunTy argument result -> 1 + typeSize argument + typeSize result
    TcAppTy function argument -> typeSize function + typeSize argument
    TcForAllTy _ body -> typeSize body
    TcQualTy _ body -> typeSize body
    _ -> 1

-- | The type variables of the visible parts of a type, one entry for each
-- occurrence.
visibleVariables :: TcType -> [Unique]
visibleVariables ty =
  case ty of
    TcTyVar variable -> [tvUnique variable]
    TcTyConApp _ _ arguments -> concatMap visibleVariables arguments
    TcFunTy argument result -> visibleVariables argument <> visibleVariables result
    TcAppTy function argument -> visibleVariables function <> visibleVariables argument
    TcForAllTy variable body -> filter (/= tvUnique variable) (visibleVariables body)
    TcQualTy _ body -> visibleVariables body
    _ -> []

-- | The type variables of a type, with the variables of its kind arguments
-- and of the kinds of its type variables, one entry for each occurrence.
allVariables :: TcType -> [Unique]
allVariables ty =
  case ty of
    TcTyVar variable -> tvUnique variable : allVariables (tvKind variable)
    TcTyConApp _ kindArguments arguments -> concatMap allVariables (kindArguments <> arguments)
    TcFunTy argument result -> allVariables argument <> allVariables result
    TcAppTy function argument -> allVariables function <> allVariables argument
    TcForAllTy variable body -> allVariables (tvKind variable) <> filter (/= tvUnique variable) (allVariables body)
    TcQualTy _ body -> allVariables body
    _ -> []

-- | The type constructors that a type applies, in its visible parts.
appliedTyCons :: TcType -> [TyCon]
appliedTyCons ty =
  case ty of
    TcTyConApp tyCon _ arguments -> tyCon : concatMap appliedTyCons arguments
    TcFunTy argument result -> appliedTyCons argument <> appliedTyCons result
    TcForAllTy _ body -> appliedTyCons body
    TcQualTy _ body -> appliedTyCons body
    TcAppTy function argument -> appliedTyCons function <> appliedTyCons argument
    _ -> []

isTypeFamily :: TyCon -> TcM Bool
isTypeFamily tyCon = maybe False ((== TypeFamilyTyCon) . tciFlavor) <$> lookupTyConByIdentity tyCon

-- Type family equations ------------------------------------------------------

-- | Reject a type family application in an argument of the left side of a
-- type family equation. A family application can reduce to any type, thus
-- the equation cannot match on it.
checkFamilyEquationPatterns :: TcType -> TcM ()
checkFamilyEquationPatterns left =
  case left of
    TcTyConApp familyTyCon _ arguments -> do
      families <- filterM isTypeFamily (concatMap appliedTyCons arguments)
      forM_ (take 1 families) $ \family ->
        emitError
          Nothing
          ( OtherError
              ( "the equation of type family "
                  <> T.unpack (tyConName familyTyCon)
                  <> " cannot match on the type family application "
                  <> T.unpack (tyConName family)
              )
          )
    _ -> pure ()

-- | Check an equation of an open injective type family against the
-- injectivity annotation, as GHC does:
--
--   * the right side must determine each type variable of the injective
--     arguments of the left side;
--   * two equations whose right sides unify must have the same injective
--     arguments under that unifier.
--
-- A family application on the right side determines only its own
-- injective arguments.
checkInjectiveEquation :: TypeFamilyInstanceInfo -> TcM ()
checkInjectiveEquation info =
  case tfiiLeft info of
    TcTyConApp familyTyCon _ arguments -> do
      familyInfo <- lookupTyConByIdentity familyTyCon
      forM_ (familyInfo >>= tciInjectivity) $ \positions -> do
        let familyName = T.unpack (tyConName familyTyCon)
            injectiveArguments = atPositions positions arguments
            leftVariables = nub (concatMap visibleVariables injectiveArguments)
        determined <- injectiveVariables (tfiiRight info)
        let missing = [tvName variable | variable <- tfiiTyVars info, tvUnique variable `elem` leftVariables, tvUnique variable `notElem` determined]
        unless (null missing) $
          emitError
            Nothing
            ( OtherError
                ( "the right side of an equation of the injective type family "
                    <> familyName
                    <> " does not determine the type variable "
                    <> T.unpack (T.intercalate ", " missing)
                )
            )
        others <- filter (sameFamily familyTyCon) <$> getTypeFamilyInstances
        forM_ (filter (not . sameTypeFamilyEquation info) others) $ \other -> do
          otherTypes <- freshenTypes (tfiiTyVars other) [tfiiRight other, tfiiLeft other]
          case otherTypes of
            [otherRight, TcTyConApp _ _ otherArguments] ->
              case unifyOpen Map.empty [eraseKindArguments (tfiiRight info)] [eraseKindArguments otherRight] of
                Unified substitution -> do
                  let resolve = map (eraseKindArguments . resolveSubstitution substitution)
                  when (resolve injectiveArguments /= resolve (atPositions positions otherArguments)) $
                    emitError
                      Nothing
                      ( OtherError
                          ( "two equations of the injective type family "
                              <> familyName
                              <> " have right sides that unify and different injective arguments"
                          )
                      )
                _ -> pure ()
            _ -> pure ()
    _ -> pure ()
  where
    sameFamily familyTyCon other = case tfiiLeft other of
      TcTyConApp otherTyCon _ _ -> otherTyCon == familyTyCon
      _ -> False

-- | Apply a substitution until no variable that it binds is left. The
-- substitution comes from 'unifyOpen' and is acyclic.
resolveSubstitution :: Map Unique TcType -> TcType -> TcType
resolveSubstitution substitution ty = iterate (applySubst substitution) ty !! (Map.size substitution + 1)

-- | The type variables that a type determines: a type variable, the type
-- variables of its kind, and the type variables of each argument of a type
-- constructor that is not a family. A type family determines only its
-- injective arguments.
injectiveVariables :: TcType -> TcM [Unique]
injectiveVariables ty =
  case ty of
    TcTyVar variable -> (tvUnique variable :) <$> injectiveVariables (tvKind variable)
    TcTyConApp tyCon kindArguments arguments -> do
      info <- lookupTyConByIdentity tyCon
      case info of
        Just familyInfo
          | tciFlavor familyInfo == TypeFamilyTyCon ->
              concat <$> mapM injectiveVariables (maybe [] (`atPositions` arguments) (tciInjectivity familyInfo))
        _ -> concat <$> mapM injectiveVariables (kindArguments <> arguments)
    TcFunTy argument result -> (<>) <$> injectiveVariables argument <*> injectiveVariables result
    TcAppTy function argument -> (<>) <$> injectiveVariables function <*> injectiveVariables argument
    TcForAllTy variable body -> (<>) <$> injectiveVariables (tvKind variable) <*> (filter (/= tvUnique variable) <$> injectiveVariables body)
    TcQualTy predicates body -> (<>) <$> (concat <$> mapM injectiveVariables (concatMap predicateTypes predicates)) <*> injectiveVariables body
    _ -> pure []
  where
    predicateTypes predicate =
      case predicate of
        ClassPred _ arguments -> arguments
        EqPred left right -> [left, right]
        IParamPred _ payload -> [payload]
        IrredPred constraint -> [constraint]
        QuantifiedPred _ antecedents consequent -> concatMap predicateTypes (consequent : antecedents)

-- | Compare the family instances of this module group with each instance of
-- the same family that the group can see. The kinds of the instances must be
-- settled. See "Aihc.Tc.FamilyOverlap".
checkOwnFamilyInstances :: TcM ()
checkOwnFamilyInstances = do
  places <- getOwnFamilyInstances
  unless (Map.null places) $ do
    equations <- getTypeFamilyInstanceMap
    dataInstances <- getDataFamilyInstanceMap
    visible <- getFamilyInstances
    own <- mapM settledFamilyInstance (openFamilyInstances (Map.intersection equations places) (Map.intersection dataInstances places))
    family <- isTypeFamilyTyCon
    let isOwn = (`Map.member` places) . familyInstanceKey
        place familyInstance = join (Map.lookup (familyInstanceKey familyInstance) places)
        -- The error is at the later one of two instances of the group.
        order familyInstance = (isOwn familyInstance, place familyInstance, familyInstanceText familyInstance)
    conflicts <- familyConflicts (overlapCandidates family (filter (not . isOwn) . visible) own)
    forM_ (sortOn (\(earlier, later) -> (order later, order earlier)) (map (inOrderOf order) conflicts)) $ \(earlier, later) ->
      reportFamilyConflict (place later) earlier later

-- | Compare the imported family instances that no module group below this
-- one compared. Two modules that do not import each other can have
-- instances that conflict. As in GHC, the first module that sees both
-- modules reports this, although it uses no such instance.
checkImportedFamilyInstances :: Maybe SourceSpan -> TcM ()
checkImportedFamilyInstances location = do
  conflicts <- getImportedFamilyPairs >>= familyConflicts
  forM_ (sortOn (\(first, second) -> (familyInstanceText first, familyInstanceText second)) (map (inOrderOf familyInstanceText) conflicts)) $
    uncurry (reportFamilyConflict location)

-- | Report a data family instance that has the names of an earlier instance.
-- The result is whether the two conflict.
checkRepeatedDataFamilyInstance :: DataFamilyInstanceInfo -> TcM Bool
checkRepeatedDataFamilyInstance info = do
  known <- Map.lookup (dataFamilyAxiomKey info) <$> getDataFamilyInstanceMap
  case known of
    Just earlier -> do
      conflict <- familyConflictTest
      left <- comparedInstance <$> settledFamilyInstance (DataFamilyInstance earlier)
      right <- comparedInstance <$> settledFamilyInstance (DataFamilyInstance info)
      when (conflict left right) $
        reportFamilyConflict Nothing (comparedFamilyInstance left) (comparedFamilyInstance right)
      pure (conflict left right)
    Nothing -> pure False

-- | 'familyInstancesConflict' with the kinds and the families in scope.
familyConflictTest :: TcM (ComparedInstance -> ComparedInstance -> Bool)
familyConflictTest = do
  kinds <- getKinds
  kindEnv <- getKindLookup
  familyInstancesConflict (either (const Nothing) Just . typeKindWith kinds kindEnv) <$> isTypeFamilyTyCon

-- | The pairs that conflict, with settled types. One instance can be in many
-- pairs, thus each instance is settled only one time. The two instances of
-- a pair must have different keys.
familyConflicts :: [(FamilyInstance, FamilyInstance)] -> TcM [(FamilyInstance, FamilyInstance)]
familyConflicts pairs = do
  conflict <- familyConflictTest
  let go _ found [] = pure found
      go known found ((first, second) : rest) = do
        (withFirst, left) <- compared known first
        (withBoth, right) <- compared withFirst second
        go withBoth (if conflict left right then (comparedFamilyInstance left, comparedFamilyInstance right) : found else found) rest
      compared known familyInstance =
        case Map.lookup key known of
          Just ready -> pure (known, ready)
          Nothing -> do
            ready <- comparedInstance <$> settledFamilyInstance familyInstance
            pure (Map.insert key ready known, ready)
        where
          key = familyInstanceKey familyInstance
  go Map.empty [] pairs

-- | An instance with its final types. As in GHC, a family application in a
-- kind is reduced: with @Kind I = Flag@, @F (a :: Kind I)@ is
-- @F (a :: Flag)@. Other family applications in the right side are not
-- reduced.
settledFamilyInstance :: FamilyInstance -> TcM FamilyInstance
settledFamilyInstance = mapFamilyInstance (final >=> withSettledKinds)
  where
    final = zonkType >=> expandTcTypeSynonyms Set.empty
    settledKind = final >=> reduceTypeFamilies >=> withSettledKinds
    withSettledKinds ty =
      case ty of
        TcTyVar variable -> (\kind -> TcTyVar (setTyVarKind kind variable)) <$> settledKind (tvKind variable)
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM settledKind kindArguments <*> mapM withSettledKinds arguments
        TcFunTy argument result -> TcFunTy <$> withSettledKinds argument <*> withSettledKinds result
        TcAppTy function argument -> TcAppTy <$> withSettledKinds function <*> withSettledKinds argument
        _ -> pure ty

inOrderOf :: (Ord key) => (FamilyInstance -> key) -> (FamilyInstance, FamilyInstance) -> (FamilyInstance, FamilyInstance)
inOrderOf key (first, second)
  | key first > key second = (second, first)
  | otherwise = (first, second)

-- | The module, the package, and the source text of an instance. This does
-- not depend on the order of the facts.
familyInstanceText :: FamilyInstance -> (Text, Text, String)
familyInstanceText familyInstance = (moduleName, packageIdText package, rendered)
  where
    (package, moduleName) = familyInstanceOrigin familyInstance
    rendered =
      case familyInstance of
        OpenFamilyEquation info -> "type instance " <> renderTcType (tfiiLeft info) <> " = " <> renderTcType (tfiiRight info)
        DataFamilyInstance info -> (if dfiiIsNewtype info then "newtype" else "data") <> " instance " <> renderTcType (dfiiFamilyType info)

reportFamilyConflict :: Maybe SourceSpan -> FamilyInstance -> FamilyInstance -> TcM ()
reportFamilyConflict location first second =
  emitError location (OtherError ("conflicting family instance declarations: " <> described first <> " and " <> described second))
  where
    samePackage = fst (familyInstanceOrigin first) == fst (familyInstanceOrigin second)
    described familyInstance =
      let (moduleName, package, rendered) = familyInstanceText familyInstance
       in "‘" <> rendered <> "’ in the module " <> T.unpack moduleName <> if samePackage then "" else " of the package " <> T.unpack package

-- | Check that the class arguments of an associated type family equation
-- are the instance head types. In @instance C () where type F Flag = ()@,
-- the class argument is @()@, not @Flag@. The check accepts an equation
-- whose argument is more general than the head type, as a wildcard.
checkAssociatedInstanceIndices :: [(Int, Int)] -> [TcType] -> TcType -> TcM ()
checkAssociatedInstanceIndices classPositions headTypes left =
  case left of
    TcTyConApp familyTyCon _ arguments -> do
      let pairs = [(argument, headType) | (familyPosition, classPosition) <- classPositions, argument <- take 1 (drop familyPosition arguments), headType <- take 1 (drop classPosition headTypes)]
      patterns <- mapM (normalized . fst) pairs
      targets <- mapM (normalized . snd) pairs
      when (isNothing (matchTypes patterns targets)) $
        emitError
          Nothing
          ( OtherError
              ( "the associated type family equation of "
                  <> T.unpack (tyConName familyTyCon)
                  <> " has a class argument that is not the instance head type"
              )
          )
    _ -> pure ()
  where
    normalized = fmap eraseKindArguments . (zonkType >=> expandTcTypeSynonyms Set.empty)

-- Role annotations -----------------------------------------------------------

-- | Reject a role annotation that is weaker than the role that the data
-- type needs. A phantom role is wrong for a parameter that a field uses,
-- and a representational role is wrong for a parameter that a type family
-- or a type application takes.
--
-- The checks are lenient. A type constructor that is not a data type, as
-- a primitive type, does not make a parameter nominal or used here.
checkRoleAnnotation :: Text -> DataTypeInfo -> [Role] -> TcM ()
checkRoleAnnotation typeName dataType roles =
  forM_ (zip [0 ..] roles) $ \(index, role) ->
    case role of
      RolePhantom -> do
        unused <- parameterUnused [] dataType index
        unless unused (report index "phantom")
      RoleRepresentational -> do
        nominal <- parameterNominal [] dataType index
        when nominal (report index "representational")
      _ -> pure ()
  where
    report index roleName =
      emitError
        Nothing
        ( OtherError
            ( "the role annotation of "
                <> T.unpack typeName
                <> " gives parameter "
                <> show (index + 1 :: Int)
                <> " the "
                <> roleName
                <> " role, but the declaration needs a stronger role"
            )
        )

-- | The constructors of a data type at its own parameters, for the check
-- of one parameter, each with the substitution from the result type to the
-- parameters. 'Nothing' marks a constructor whose result type fixes the
-- index of the parameter, as a GADT constructor can.
constructorsAtParameter :: DataTypeInfo -> Int -> [(DataConInfo, Maybe (Map Unique TcType))]
constructorsAtParameter dataType index =
  [ (constructor, constructorAtParameter dataType index constructor)
  | constructor <- dtiConstructors dataType
  ]

-- | Whether no constructor uses a parameter, except in phantom positions.
parameterUnused :: [(TyCon, Int)] -> DataTypeInfo -> Int -> TcM Bool
parameterUnused visited dataType index
  | index >= length (dtiTyVars dataType) = pure True
  | otherwise = and <$> mapM unused (constructorsAtParameter dataType index)
  where
    parameter = dtiTyVars dataType !! index
    next = (dtiTyCon dataType, index) : visited
    unused (_, Nothing) = pure False
    unused (constructor, Just substitution)
      | any (mentions parameter . applySubst substitution . tvKind) (dciExTyVars constructor) = pure False
      | any (mentionsPred parameter . applySubstPred substitution) (dciTheta constructor) = pure False
      | otherwise = not . or <$> mapM (usesParameter next parameter . applySubst substitution . dcfiType) (dciFields constructor)

-- | Whether a type uses a variable in a position that is not phantom.
usesParameter :: [(TyCon, Int)] -> TyVarId -> TcType -> TcM Bool
usesParameter visited parameter ty
  | not (mentions parameter ty) = pure False
  | otherwise =
      case ty of
        TcTyConApp tyCon kindArguments arguments
          | not (any (mentions parameter) kindArguments) -> do
              dataType <- lookupDataType tyCon
              or <$> mapM (argumentUses dataType) (zip [0 ..] arguments)
        TcFunTy argument result -> (||) <$> usesParameter visited parameter argument <*> usesParameter visited parameter result
        TcForAllTy variable body
          | not (mentions parameter (tvKind variable)) -> usesParameter visited parameter body
        _ -> pure True
  where
    argumentUses dataType (index, argument)
      | not (mentions parameter argument) = pure False
      | otherwise = do
          phantom <- case dataType of
            Just info
              | (dtiTyCon info, index) `elem` visited -> pure True
              | Just role <- annotatedRole info index -> pure (role == Env.PhantomRole)
              | otherwise -> parameterUnused visited info index
            _ -> pure False
          if phantom then pure False else usesParameter visited parameter argument

-- | Whether a parameter must be nominal: a type family or a type
-- application takes it, a kind or a context mentions it, a GADT result
-- fixes it, or a nominal parameter of another data type takes it.
parameterNominal :: [(TyCon, Int)] -> DataTypeInfo -> Int -> TcM Bool
parameterNominal visited dataType index
  | index >= length (dtiTyVars dataType) = pure False
  | (dtiTyCon dataType, index) `elem` visited = pure False
  | Just role <- annotatedRole dataType index = pure (role == Env.NominalRole)
  | otherwise = or <$> mapM nominal (constructorsAtParameter dataType index)
  where
    parameter = dtiTyVars dataType !! index
    next = (dtiTyCon dataType, index) : visited
    nominal (_, Nothing) = pure True
    nominal (constructor, Just substitution)
      | any (mentions parameter . applySubst substitution . tvKind) (dciExTyVars constructor) = pure True
      | otherwise = do
          -- A context as @Coercible a Text@ uses the parameter only in
          -- representation positions, so it permits a representational role.
          contextAllows <- and <$> mapM (isRepresentationPredicate solverRoleFacts parameter . applySubstPred substitution) (dciTheta constructor)
          if contextAllows
            then or <$> mapM (forcesNominal next parameter . applySubst substitution . dcfiType) (dciFields constructor)
            else pure True

forcesNominal :: [(TyCon, Int)] -> TyVarId -> TcType -> TcM Bool
forcesNominal visited parameter ty
  | not (mentions parameter ty) = pure False
  | otherwise =
      case ty of
        TcTyVar variable -> pure (mentions parameter (tvKind variable))
        TcTyConApp tyCon kindArguments arguments
          | any (mentions parameter) kindArguments -> pure True
          | otherwise -> do
              family <- isTypeFamily tyCon
              if family
                then pure True
                else do
                  dataType <- lookupDataType tyCon
                  or <$> mapM (argumentForces dataType) (zip [0 ..] arguments)
        TcAppTy function argument
          | mentions parameter argument -> pure True
          | otherwise -> forcesNominal visited parameter function
        TcFunTy argument result -> (||) <$> forcesNominal visited parameter argument <*> forcesNominal visited parameter result
        TcForAllTy variable body
          | mentions parameter (tvKind variable) -> pure True
          | otherwise -> forcesNominal visited parameter body
        TcQualTy predicates body
          | any (mentionsPred parameter) predicates -> pure True
          | otherwise -> forcesNominal visited parameter body
        _ -> pure False
  where
    argumentForces dataType (index, argument)
      | not (mentions parameter argument) = pure False
      | otherwise = do
          nominal <- maybe (pure False) (\info -> parameterNominal visited info index) dataType
          if nominal then pure True else forcesNominal visited parameter argument

mentions :: TyVarId -> TcType -> Bool
mentions = typeMentionsTyVar

mentionsPred :: TyVarId -> Pred -> Bool
mentionsPred variable predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any (mentions variable) (classKindArguments <> arguments)
    EqPred left right -> mentions variable left || mentions variable right
    IParamPred _ payload -> mentions variable payload
    IrredPred constraint -> mentions variable constraint
    QuantifiedPred _ antecedents consequent -> any (mentionsPred variable) (consequent : antecedents)

-- Classes ----------------------------------------------------------------------

-- | Check that a default method signature has the shape of the method
-- type once the contexts are removed. GHC rejects @default run :: () ->
-- ()@ for @run :: a -> a@. The check accepts a default type that is more
-- general than the method type.
checkDefaultSignatureShape :: Text -> TypeScheme -> TypeScheme -> TcM ()
checkDefaultSignatureShape methodName methodScheme defaultScheme = do
  methodType <- normalized (typeSchemeBody methodScheme)
  defaultType <- normalized (typeSchemeBody defaultScheme)
  when (isNothing (matchTypes [defaultType] [methodType])) $
    emitError
      Nothing
      ( OtherError
          ( "the default signature of "
              <> T.unpack methodName
              <> " does not have the shape of the method type"
          )
      )
  where
    normalized = fmap (eraseKindArguments . stripQuantifiers) . (zonkType >=> expandTcTypeSynonyms Set.empty)
    stripQuantifiers ty =
      case ty of
        TcForAllTy _ body -> stripQuantifiers body
        TcQualTy _ body -> stripQuantifiers body
        _ -> ty

-- | Check that the constructors that share a record field have the same
-- result type. A GADT can give them different indices, and then the
-- selector has no single type. The first constructor gives the result type
-- that the others must match, as in GHC.
checkSharedFieldResults :: Text -> [(DataConInfo, TcType)] -> TcM ()
checkSharedFieldResults label constructors =
  case constructors of
    (first, firstResult) : rest ->
      forM_ rest $ \(other, otherResult) ->
        unless (isJust (matchTypes [firstResult] [otherResult])) $
          emitError
            Nothing
            ( OtherError
                ( "the constructors "
                    <> T.unpack (dciName first)
                    <> " and "
                    <> T.unpack (dciName other)
                    <> " share the field "
                    <> T.unpack label
                    <> " but have different result types"
                )
            )
    [] -> pure ()
