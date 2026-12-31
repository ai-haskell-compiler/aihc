{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The check and the annotation of instance declarations.
module Aihc.Tc.Generate.Decl.Instance
  ( annotateInstanceDeclTc,
    annotateInstanceDeclWithPlan,
    methodExpectedScheme,
  )
where

import Aihc.Resolve (Resolved (..))
import Aihc.Tc.Annotations
  ( TcClassMethodAnnotation (..),
    TcDerivingPlan (..),
    TcDictBinderAnnotation (..),
    TcInstanceAnnotation (..),
  )
import Aihc.Tc.Constraint
import Aihc.Tc.Deriving.Cast (checkCoercedInstance)
import Aihc.Tc.Deriving.Context (constraintTypeDictBinder)
import Aihc.Tc.Env (AssociatedTypeInfo (..), ClassInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (EvTerm (..), EvVar)
import Aihc.Tc.Generate.Decl.Common (associatedDefaultAxiomName, checkInstanceHeadTypes, instanceDeclTypeFamilyInsts, lookupInstanceDictName, makeInstanceTyVarEnv, missingTypeInfo, predType, resolveInstanceTyVars, sourceTypeFamilyAxiomNames, typeFamilyInstName, valueDeclBinderNames, zonkPredWithDefaultKinds)
import Aihc.Tc.Kind (instanceHeadArguments, surfaceContextToPreds, tcTypeKind, unifyKinds, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), reduceByInstance, reportUnsolvedDict, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality)
import Aihc.Tc.Solve.Family (reclassifyIrreduciblePred)
import Aihc.Tc.Solve.FunDep (improveFunDeps)
import Aihc.Tc.Solve.Injective (improveInjectivity)
import Aihc.Tc.Syntax
  ( SourceSpan,
    Decl (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Name (..),
    TypeFamilyInst (..),
    knownSourceSpan,
    instanceHeadName,
    nameResolved,
    nameText,
    peelInstanceDeclItemSourceSpan,
  )
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..))
import Aihc.Tc.Zonk (defaultPredKinds, defaultTypeKinds, zonkType)
import Control.Monad (zipWithM_, (<=<), (>=>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

annotateInstanceDeclTc :: TcModuleIdentity -> Bool -> InstanceDecl -> TcM Decl
annotateInstanceDeclTc origin derived = annotateInstanceDeclWithPlan origin derived Nothing

annotateInstanceDeclWithPlan :: TcModuleIdentity -> Bool -> Maybe TcDerivingPlan -> InstanceDecl -> TcM Decl
annotateInstanceDeclWithPlan origin derived coercedPlan instanceDecl =
  case (instanceHeadName (instanceDeclHead instanceDecl), instanceHeadArguments (instanceDeclHead instanceDecl)) of
    -- An instance of a nullary class has no head types and still needs to be
    -- registered and annotated: the FC desugarer refuses an instance
    -- declaration that carries no type-checker annotation.
    (Nothing, _) -> pure (DeclInstance instanceDecl)
    (Just className, headArgTypes) -> do
      (rawTvIds, tvEnv) <- makeInstanceTyVarEnv instanceDecl headArgTypes
      let classNameText = nameText className
      rawHeadTys <- checkInstanceHeadTypes className tvEnv headArgTypes
      rawContext <- surfaceContextToPreds tvEnv (instanceDeclContext instanceDecl)
      tvIds <- resolveInstanceTyVars origin rawTvIds rawHeadTys
      headTys <- mapM defaultTypeKinds rawHeadTys
      -- A synonym in the context can put a kind meta in a type position:
      -- @type Arity (ty :: k) = Arity' k@ in servant. The meta is solved,
      -- but the kind defaults do not zonk a type, thus the context is
      -- zonked first.
      context <- mapM (defaultPredKinds <=< zonkPredWithDefaultKinds) rawContext
      kinds <- getKinds
      classInfo <- lookupClassNamed className
      info <- maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure classInfo
      dictName <- lookupInstanceDictName origin (knownSourceSpan (nameSourceSpan className)) (ciTyCon info) headTys
      kindSubstitution <- instanceKindSubstitution info headTys
      let classSubstitution =
            Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip (ciTyVars info) headTys] <> kindSubstitution
          superClassTypes = map (applySubst classSubstitution) (ciSuperClassTypes info)
          defaults = ciDefaultMethods info
      superClasses <- mapM constraintTypePred superClassTypes
      superClassEvidence <- mapM (solveInstanceSuperClass classNameText context) superClasses
      -- Only a method the instance leaves to its class default needs the
      -- evidence of the default signature.
      let definedMethods =
            [ name
            | item <- instanceDeclItems instanceDecl,
              InstanceItemBind _ valueDecl <- [peelInstanceDeclItemSourceSpan item],
              name <- valueDeclBinderNames valueDecl
            ]
      defaultMethodUses <-
        sequence
          [ do
              expectedScheme <- methodExpectedScheme info headTys methodName
              let ForAll _ methodPredicates methodBody = expectedScheme
              -- A variable the default signature quantifies on its own and
              -- keeps out of the method type -- @f@ in @(RandomGen f,
              -- FrozenGen f m, g ~ MutableGen f m)@ -- is chosen when the
              -- instance takes the default, not fixed by it. It stands for
              -- whatever the signature's own constraints determine, so it is
              -- solved here rather than held rigid. A variable the method
              -- type does mention is determined by the match below instead.
              let classVariables = map tvUnique (ciKindTyVars info <> ciTyVars info)
                  signatureOwnVariables = [variable | variable <- signatureVariables, tvUnique variable `notElem` classVariables]
              signatureMetas <-
                Map.fromList
                  <$> sequence
                    [ (tvUnique variable,) <$> freshMetaTvOfKind (tvKind variable)
                    | variable <- signatureOwnVariables,
                      not (typeMentionsTyVar variable signatureBody)
                    ]
              let openSubstitution = Map.union signatureMetas classSubstitution
                  signatureSubstitution =
                    fromMaybe Map.empty (matchTypes [applySubst openSubstitution signatureBody] [methodBody])
                  instantiateSignature = applySubst signatureSubstitution . applySubst openSubstitution
                  predicates =
                    map (applySubstPred signatureSubstitution . applySubstPred openSubstitution) signaturePredicates
              evidence <- solveInstanceDefaultSignature classNameText (context <> methodPredicates) predicates
              -- The instance head gives the class binders of the worker. A
              -- binder the method type shares is the method's own variable,
              -- which the wrapper binds; one the signature keeps to itself
              -- is whatever solving chose.
              signatureTypes <- mapM (zonkType . instantiateSignature . TcTyVar) signatureVariables
              pure (methodName, signatureTypes, evidence)
          | methodName <- defaults,
            methodName `notElem` definedMethods,
            isNothing coercedPlan,
            Just (ForAll signatureVariables signaturePredicates signatureBody) <- [lookup methodName (ciDefaultSignatures info)]
          ]
      -- Without a default signature, the worker has the type of the method.
      ordinaryDefaultTypes <-
        sequence
          [ (methodName,) <$> methodTypesAtHead info headTys methodName
          | methodName <- defaults,
            methodName `notElem` definedMethods,
            isNothing coercedPlan,
            isNothing (lookup methodName (ciDefaultSignatures info))
          ]
      -- GHC warns when an instance leaves out a method with no default and
      -- fills the slot with a body that raises; the desugarer does the same.
      let missingMethods =
            [ methodName
            | not derived,
              (methodName, _) <- ciMethods info,
              methodName `notElem` definedMethods,
              methodName `notElem` defaults
            ]
      mapM_
        ( \methodName ->
            emitWarning
              (Just "missing-methods")
              (knownSourceSpan (nameSourceSpan className))
              (OtherError ("no implementation of " <> T.unpack methodName <> ", and class " <> T.unpack classNameText <> " gives no default; calling it raises at run time"))
        )
        missingMethods
      noMethodError <-
        if null missingMethods
          then pure Nothing
          else checkNoMethodBindingError (knownSourceSpan (nameSourceSpan className)) (instanceDeclNoMethodError instanceDecl)
      contextDicts <- mapM predDictBinder context
      superClassBinders <- mapM predDictBinder superClasses
      familyInstances <- getTypeFamilyInstanceMap
      let TcModuleIdentity originPackage originModule = origin
          lookupEquation axiomName =
            Map.lookup (TcAxiomKey originPackage originModule axiomName) familyInstances
          explicitNames = mapMaybe typeFamilyInstName (instanceDeclTypeFamilyInsts instanceDecl)
          explicitEquation familyInst = listToMaybe (mapMaybe lookupEquation (sourceTypeFamilyAxiomNames origin (Just dictName) (typeFamilyInstLhs familyInst) (typeFamilyInstRhs familyInst)))
          defaultEquations =
            [ equation
            | associated <- ciAssociatedTypes info,
              tyConName (atiTyCon associated) `notElem` explicitNames,
              Just _ <- [atiDefault associated],
              Just equation <- [lookupEquation (associatedDefaultAxiomName associated dictName)]
            ]
          annotateItem item =
            case item of
              InstanceItemSourceSpan ann inner -> InstanceItemSourceSpan ann (annotateItem inner)
              InstanceItemError ann inner -> InstanceItemError ann (annotateItem inner)
              InstanceItemTypeFamilyInst familyInst
                | Just equation <- explicitEquation familyInst -> InstanceItemTypeFamilyInst familyInst {typeFamilyInstInfo = Just equation}
              _ -> item
          items = map annotateItem (instanceDeclItems instanceDecl)
          associatedEquations = mapMaybe explicitEquation (instanceDeclTypeFamilyInsts instanceDecl) <> defaultEquations
      let dictTy = foldr TcForAllTy (TcQualTy context (TcTyCon (ciTyCon info) headTys)) tvIds
          methodOrder = map fst (ciMethods info)
          specializeVariable variable = setTyVarKind (applySubst kindSubstitution (tvKind variable)) variable
          classTyVars = map specializeVariable (ciTyVars info)
          specializeKinds (name, Scheme inferred specified predicates body) =
            ( name,
              Scheme
                (specializeVariables inferred)
                (specializeVariables specified)
                (map (applySubstPred kindSubstitution) predicates)
                (applySubst kindSubstitution body)
            )
          specializeVariables variables =
            [specializeVariable variable | variable <- variables, Map.notMember (tvUnique variable) kindSubstitution]
          classMethods = zipWith (classMethodFromInfo info {ciTyVars = classTyVars}) [0 :: Int ..] (map specializeKinds (ciMethods info))
          instAnn =
            TcInstanceAnnotation
              { tcInstanceDictName = dictName,
                tcInstanceDictType = dictTy,
                tcInstanceClassTyCon = ciTyCon info,
                tcInstanceTyVars = tvIds,
                tcInstanceHeadTypes = headTys,
                tcInstanceClassTyVars = classTyVars,
                tcInstanceClassOrigin = ciOrigin info,
                tcInstanceClassSuperClasses = map (constraintTypeDictBinder kinds) (ciSuperClassTypes info),
                tcInstanceClassMethods = classMethods,
                tcInstanceContextDicts = contextDicts,
                tcInstanceSuperClasses = zip superClassBinders superClassEvidence,
                tcInstanceMethodOrder = methodOrder,
                tcInstanceDefaultMethods = defaults,
                tcInstanceDefaultMethodEvidence = [(methodName, evidence) | (methodName, _, evidence) <- defaultMethodUses],
                tcInstanceDefaultMethodTypes = ordinaryDefaultTypes <> [(methodName, signatureTypes) | (methodName, signatureTypes, _) <- defaultMethodUses],
                tcInstanceAssociatedTypes = associatedEquations,
                tcInstanceNoMethodError = noMethodError,
                tcInstanceCoerced = Nothing
              }
      checkedAnn <- case coercedPlan of
        Nothing -> pure instAnn
        Just plan -> checkCoercedInstance origin solveInstanceSuperClass (proveInstanceCoercible (ciName info)) methodExpectedScheme methodSelectorTypes plan info context instAnn
      pure (DeclInstance (instanceDecl {instanceDeclItems = items, instanceDeclTc = Just checkedAnn}))

-- | The function that the body of a missing method calls. GHC calls
-- @noMethodBindingError@ of @Control.Exception.Base@, thus the method
-- raises a 'NoMethodError' that a program can catch. The type must be
-- @forall a. Addr# -> a@, because the desugarer applies the function to a
-- string literal at the type of the method.
--
-- A module that cannot see the function, such as a module of a package
-- below @aihc-base@, gets no function here. The type check of the module
-- does not need it. The desugarer reports the problem if it must make the
-- body of the method.
checkNoMethodBindingError :: Maybe SourceSpan -> Maybe Name -> TcM (Maybe Resolved)
checkNoMethodBindingError sp name =
  case nameResolved =<< name of
    Nothing -> pure Nothing
    Just resolution -> do
      binder <- lookupResolvedTerm "noMethodBindingError" (resolutionTarget resolution)
      case binder of
        Just (TcIdBinder (ForAll [variable] [] (TcFunTy (TcTyCon addrTyCon []) (TcTyVar result))) _)
          | tvUnique variable == tvUnique result,
            tyConName addrTyCon == "Addr#",
            tyConModuleName addrTyCon == "GHC.Prim" ->
              pure (Just resolution)
        _ -> do
          emitError sp (OtherError "noMethodBindingError must have the type forall a. Addr# -> a")
          pure Nothing

classMethodFromInfo :: ClassInfo -> Int -> (Text, TypeScheme) -> TcClassMethodAnnotation
classMethodFromInfo info index (methodName, scheme) =
  let methodType = schemeToType scheme
      (typeVariables, _) = collectForAllTypes methodType
      dictionaryType = TcTyCon (ciTyCon info) (map TcTyVar (ciTyVars info))
   in TcClassMethodAnnotation
        { tcClassMethodName = methodName,
          tcClassMethodType = methodType,
          tcClassMethodTyVars = typeVariables,
          tcClassMethodDictType = dictionaryType,
          tcClassMethodIndex = index
        }

-- | Discharge the context of the default signature that an instance takes
-- for a method it leaves out.
--
-- The predicates are solved one at a time, but they are one set: an
-- equality among them can name a type family whose injectivity annotation
-- determines a variable that the dictionary predicates mention. Improving
-- the equalities first gives the dictionaries that variable; without it
-- @f@ in @(RandomGen f, FrozenGen f m, g ~ MutableGen f m)@ would stay a
-- meta variable that no predicate on its own can solve.
-- | Solve the constraints of a default signature at an instance.
--
-- A constraint can be stuck only until a different constraint solves a
-- meta variable. In @(Functor f, Element (f a) ~ a, f a ~ mono)@, the last
-- equality chooses @f@ and @a@. Thus, the solver tries the stuck constraints
-- again while one round solves a constraint or a meta variable.
--
-- A variable of the default signature that the method type does not
-- mention is a meta variable here. A functional dependency can determine
-- it from a given: in @(Sat s0, State s0 m)@ with the given @State s m@
-- and @m -> s@, the dependency gives @s0 := s@. Thus each round first
-- improves the pending constraints against the givens.
solveInstanceDefaultSignature :: Text -> [Pred] -> [Pred] -> TcM [EvTerm]
solveInstanceDefaultSignature className givens predicates = do
  _ <- improveInjectivity givens [predicate | predicate@EqPred {} <- predicates]
  solved <- go Map.empty (zip [0 :: Int ..] predicates)
  pure (Map.elems solved)
  where
    go solved pending = do
      improvable <- mapM (newWanted (InstOrigin className) Nothing . snd) pending
      _ <- improveFunDeps givens improvable
      before <- mapM (zonkPredWithDefaultKinds . snd) pending
      attempts <- mapM (\(index, predicate) -> (index,predicate,) <$> attemptInstanceConstraint className givens predicate) pending
      after <- mapM (zonkPredWithDefaultKinds . snd) pending
      let newlySolved = Map.fromList [(index, term) | (index, _, Right term) <- attempts]
          stuck = [(index, predicate, failure) | (index, predicate, Left failure) <- attempts]
          solved' = Map.union solved newlySolved
          progress = not (Map.null newlySolved) || before /= after
      if null stuck
        then pure solved'
        else
          if progress
            then go solved' [(index, predicate) | (index, predicate, _) <- stuck]
            else do
              reported <-
                mapM
                  ( \(index, _, (constraint, evidenceVariable)) -> do
                      reportUnsolvedDict constraint
                      pure (index, EvVarTerm evidenceVariable)
                  )
                  stuck
              pure (Map.union solved' (Map.fromList reported))

solveInstanceSuperClass :: Text -> [Pred] -> Pred -> TcM EvTerm
solveInstanceSuperClass className givens predicate = do
  fromInstance <- superClassFromInstance className givens predicate
  result <- maybe (attemptInstanceConstraint className givens predicate) (pure . Right) fromInstance
  case result of
    Right term -> pure term
    Left (stuck, evidenceVariable) -> do
      reportUnsolvedDict stuck
      pure (EvVarTerm evidenceVariable)

-- | Whether the givens prove that two types have the same representation.
-- A failed proof keeps no unification.
proveInstanceCoercible :: Text -> [Pred] -> TcType -> TcType -> TcM Bool
proveInstanceCoercible className givens source target = do
  coercible <- wiredTyConIdentity tcWiringCoercibleTyCon
  saved <- saveTcSnapshot
  result <- attemptInstanceConstraint className givens (ClassPred coercible [source, target])
  case result of
    Right _ -> pure True
    Left _ -> False <$ restoreTcSnapshot saved

-- | Solve a superclass of an instance through the single instance that
-- matches it. Only the instance context uses the givens.
--
-- A superclass of a given can be the dictionary that the instance
-- defines. In @instance (Alt p, Inp (Fx p)) => Pars (Fx p)@ with @class
-- Pars m => Look m@ and @class Look m => Inp m@, the given @Inp (Fx p)@
-- gives @Pars (Fx p)@, and its superclass @Alt (Fx p)@. If the superclass
-- of the dictionary comes from that path, the dictionary refers to itself
-- and the program does not end. GHC does not use such a path. The instance
-- @Alt p => Alt (Fx p)@ gives the superclass without a loop.
--
-- The instance matches the normal form of the superclass for the givens.
--
-- When the instance cannot solve the superclass, the state goes back, and
-- the usual solution applies.
superClassFromInstance :: Text -> [Pred] -> Pred -> TcM (Maybe EvTerm)
superClassFromInstance className givens predicate =
  case predicate of
    -- Without a given, the usual solution uses only instances, and it
    -- shares the dictionaries of an instance cycle.
    ClassPred {} | not (null givens) -> do
      saved <- saveTcSnapshot
      constraint <- newWanted (InstOrigin className) Nothing predicate
      reduced <- reduceByInstance IgnoreGivens givens constraint
      solved <- case reduced of
        Just parts -> all isSolved <$> mapM (solveDictWithGivens givens) parts
        Nothing -> pure False
      evidence <- if solved then lookupEvidence (ctEvVar constraint) >>= traverse expand else pure Nothing
      case evidence of
        Just term -> pure (Just term)
        Nothing -> do
          restoreTcSnapshot saved
          pure Nothing
    _ -> pure Nothing
  where
    isSolved result =
      case result of
        DictSolved -> True
        DictStuck _ -> False
    expand term =
      case term of
        EvDict origin name types arguments -> EvDict origin name types <$> mapM expandArgument arguments
        EvCast inner coercion -> (`EvCast` coercion) <$> expand inner
        _ -> pure term
    expandArgument argument =
      case argument of
        EvVarTerm variable -> fromMaybe argument <$> lookupEvidence variable
        _ -> pure argument

-- | Try to solve one instance constraint. A stuck constraint gives no error.
-- The stuck result keeps the evidence variable of the attempt.
attemptInstanceConstraint :: Text -> [Pred] -> Pred -> TcM (Either (Ct, EvVar) EvTerm)
attemptInstanceConstraint className givens predicate = do
  constraint <- newWanted (InstOrigin className) Nothing predicate
  result <- case predicate of
    EqPred {} -> do
      equality <- withGivenPredicates givens (solveEquality constraint)
      pure $ case equality of
        EqSolved -> DictSolved
        _ -> DictStuck constraint
    _ -> solveDictWithGivens givens constraint
  case result of
    DictSolved -> do
      evidence <- lookupEvidence (ctEvVar constraint)
      case evidence of
        Just term -> pure (Right term)
        Nothing -> missingTypeInfo ("superclass evidence for " <> T.unpack className)
    DictStuck stuck -> pure (Left (stuck, ctEvVar constraint))

instanceKindSubstitution :: ClassInfo -> [TcType] -> TcM (Map Unique TcType)
instanceKindSubstitution info arguments = do
  formalKinds <- mapM (zonkKind . tvKind) (ciTyVars info)
  actualKinds <- mapM (tcTypeKind >=> zonkKind) arguments
  let initial = Map.unions [fromMaybe Map.empty (matchTypes [formal] [actual]) | (formal, actual) <- zip formalKinds actualKinds]
  zipWithM_ unifyKinds (map (applySubst initial) formalKinds) actualKinds
  resolvedKinds <- mapM zonkKind actualKinds
  pure (fromMaybe initial (matchTypes formalKinds resolvedKinds))

methodExpectedScheme :: ClassInfo -> [TcType] -> Text -> TcM TypeScheme
methodExpectedScheme classInfo headTys methodName = do
  (NestedScheme _ inferred specified _ body, subst, methodPredicates) <- methodHeadSubstitution classInfo headTys methodName
  -- A method context can apply a class variable: @c a@ in
  -- @class KnownMinCtxt c where inj :: c a => ...@. At the head
  -- @Num@, it is the class predicate @Num a@.
  predicates' <- mapM (reclassifyIrreduciblePred . applySubstPred subst) methodPredicates
  pure
    ( Scheme
        (methodBindersAtHead subst inferred)
        (methodBindersAtHead subst specified)
        predicates'
        (applySubst subst body)
    )

-- | The type arguments of the selector of a class method at an instance
-- head. A method with a context of its own gives 'Nothing'. Its selector
-- takes the dictionaries of that context after all its type arguments.
methodSelectorTypes :: ClassInfo -> [TcType] -> Text -> TcM (Maybe [TcType])
methodSelectorTypes classInfo headTys methodName = do
  (_, _, methodPredicates) <- methodHeadSubstitution classInfo headTys methodName
  if null methodPredicates
    then Just <$> methodTypesAtHead classInfo headTys methodName
    else pure Nothing

-- | The type arguments of a class method at an instance head, one for each
-- quantifier of the method type. A class variable gets its head type. A
-- method variable stays a variable, as in 'methodExpectedScheme'. The kind
-- variables of the method can come before the class variables.
methodTypesAtHead :: ClassInfo -> [TcType] -> Text -> TcM [TcType]
methodTypesAtHead classInfo headTys methodName = do
  (NestedScheme _ inferred specified _ _, subst, _) <- methodHeadSubstitution classInfo headTys methodName
  pure [Map.findWithDefault (TcTyVar (methodBinderAtHead subst tyVar)) (tvUnique tyVar) subst | tyVar <- inferred <> specified]

-- | The scheme of a class method, the substitution of its class variables
-- and class kind variables at an instance head, and the predicates of the
-- method without the class receiver.
methodHeadSubstitution :: ClassInfo -> [TcType] -> Text -> TcM (TypeScheme, Map Unique TcType, [Pred])
methodHeadSubstitution classInfo headTys methodName =
  case lookup methodName (ciMethods classInfo) of
    Just scheme@(Scheme _ _ predicates _) ->
      case splitClassReceiver predicates headTys of
        Just (receiverSubst, methodPredicates) -> do
          kindSubst <- instanceKindSubstitution classInfo headTys
          pure (scheme, receiverSubst <> kindSubst, methodPredicates)
        Nothing -> missingTypeInfo ("class method receiver for " <> T.unpack methodName)
    Nothing -> missingTypeInfo ("class method " <> T.unpack methodName)

-- | The binders of a method scheme that stay quantified at an instance
-- head. Such a binder can still mention a class kind variable in its kind:
-- @p :: k -> Type@ in
-- @class HasResolution (a :: k) where resolution :: p a -> Integer@.
methodBindersAtHead :: Map Unique TcType -> [TyVarId] -> [TyVarId]
methodBindersAtHead subst tyVars =
  [methodBinderAtHead subst tyVar | tyVar <- tyVars, not (Map.member (tvUnique tyVar) subst)]

methodBinderAtHead :: Map Unique TcType -> TyVarId -> TyVarId
methodBinderAtHead subst tyVar = setTyVarKind (applySubst subst (tvKind tyVar)) tyVar

splitClassReceiver :: [Pred] -> [TcType] -> Maybe (Map Unique TcType, [Pred])
splitClassReceiver [] _ = Nothing
splitClassReceiver (predicate : predicates) headTys =
  case predicate of
    ClassPred _ classArgs -> (,predicates) <$> matchTypes classArgs headTys
    _ -> do
      (subst, rest) <- splitClassReceiver predicates headTys
      pure (subst, predicate : rest)

predDictBinder :: Pred -> TcM TcDictBinderAnnotation
predDictBinder pred' =
  case pred' of
    ClassPred classTyCon args ->
      pure (TcDictBinderAnnotation (tyConName classTyCon) args (TcTyCon classTyCon args) pred')
    EqPred {} -> do
      ty <- predType pred'
      pure (TcDictBinderAnnotation "<constraint>" [] ty pred')
    QuantifiedPred {} -> do
      ty <- predType pred'
      pure (TcDictBinderAnnotation "<quantified>" [] ty pred')
    IrredPred constraint ->
      pure (TcDictBinderAnnotation "<irreducible>" [] constraint pred')
    IParamPred name payload -> do
      ty <- predType pred'
      pure (TcDictBinderAnnotation name [payload] ty pred')

constraintTypePred :: TcType -> TcM Pred
constraintTypePred ty = do
  kinds <- getKinds
  case constraintTypeToPred kinds ty of
    Just predicate -> pure predicate
    Nothing -> missingTypeInfo ("class predicate for constraint " <> show ty)
