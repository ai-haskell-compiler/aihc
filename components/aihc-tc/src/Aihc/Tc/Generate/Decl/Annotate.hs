{-# LANGUAGE OverloadedStrings #-}

-- | The type annotations of the declarations, after the check of the module
-- body.
module Aihc.Tc.Generate.Decl.Annotate
  ( annotatePendingModule,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Annotations
  ( TcAnnotated (..),
    TcAnnotation (..),
    TcClassAnnotation (..),
    TcClassMethodAnnotation (..),
    TcForeignAbiType (..),
    TcForeignCApi (..),
    TcForeignCApiKind (..),
    TcForeignEffect (..),
    TcForeignImportAnnotation (..),
    TcForeignImportInfo (..),
    TcForeignMarshal (..),
    TcForeignSafety (..),
    TcForeignTarget (..),
    TcInstanceMethodAnnotation (..),
    renderTcType,
    typeAnnotation,
  )
import Aihc.Tc.Deriving.Context (constraintTypeDictBinder)
import Aihc.Tc.Env (CType (..), ClassInfo (..), DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..), TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generate.Bind (binderType)
import Aihc.Tc.Generate.Decl.Common (PendingModule (..), TcBindingResult (..), classDeclMethodNames, dataDeclArity, dataFamilyInstHeadTyCon, defaultMethodName, isForeignImport, lookupDataFamilyInstanceInfo, missingTypeInfo, mkDeclaredTyCon, newtypeDeclArity, patSynBinderSpan, patternBindingResultName, patternSpan, predType, sourceTypeFamilyAxiomNames, typeFamilyHeadName, unqualifiedNameSpan, valueDeclBinderName, valueDeclBinderNames)
import Aihc.Tc.Generate.Decl.Instance (annotateInstanceDeclTc)
import Aihc.Tc.Instantiate (instantiate)
import Aihc.Tc.Kind (defaultKindMetas, sigToScheme)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( SourceSpan,
    BinderHead (..),
    CallConv (..),
    ClassDecl (..),
    ClassDeclItem (..),
    DataConDecl (..),
    DataDecl (..),
    DataFamilyDecl (..),
    DataFamilyInst (..),
    Decl (..),
    FieldDecl (..),
    ForeignDecl (..),
    ForeignEntitySpec (..),
    ForeignSafety (..),
    GadtBody (..),
    InstanceDecl (..),
    Module (..),
    Name (..),
    NewtypeDecl (..),
    PatSynDecl (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeFamilyInst (..),
    TypeSynDecl (..),
    UnqualifiedName (..),
    ValueDecl (..),
    annotateDecl,
    binderHeadName,
    peelDeclSourceSpan,
    peelTypeHead,
    recordSelectorNames,
    setDataConTc,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.TypeScheme (equivalentTypeSchemes, schemeToType, typeSchemeFromType)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Wiring (TcWiring (..), builtinDataCon)
import Aihc.Tc.Zonk (zonkType)
import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, when, zipWithM)
import Data.Char (isAlpha, isAlphaNum, isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The unqualified name the binding's key spells.
tbName :: TcBindingResult -> Text
tbName = termKeyName . tbKey

-- | The key one constructor of a declaration is registered under. A
-- constructor the source names has a resolver identity of its own; a
-- built-in form takes the identity of the type it declares, which is what
-- 'registerDataConWithResult' keys it by.
dataConIdentityKey :: TyCon -> DataConIdentity -> TcM Entity
dataConIdentityKey parent identity =
  case identity of
    DeclaredDataCon name -> resolvedUnqualifiedTermKey name
    BuiltinDataConIdentity builtin -> do
      wiring <- getWiring
      pure (tyConMemberTermKey parent (tyConName (builtinDataCon wiring builtin)))

-- | The keys of every constructor one declaration binds, in source order.
dataConKeys :: TyCon -> DataConDecl -> TcM [Entity]
dataConKeys parent = mapM (dataConIdentityKey parent) . dataConIdentities

annotatePendingModule :: PendingModule -> TcM Module
annotatePendingModule pending = do
  -- Only bindings that checked without errors are eligible for value
  -- annotations. Failed bindings remain in the recovery environment, but
  -- they must not be rendered as successful inferred types.
  annotateModuleTc (Map.fromList [(tbName result, tbType result) | result <- pendingValueResults pending]) (pendingSyntax pending)

annotateModuleTc :: Map Text TcType -> Module -> TcM Module
annotateModuleTc checkedValueTypes m = do
  let classMethods = collectClassMethodNames (moduleDecls m)
  decls <- mapM (annotateDeclTc (resolvedModuleOrigin m) classMethods checkedValueTypes False) (moduleDecls m)
  pure (m {moduleDecls = decls})

annotateDeclTc :: (Text, Text) -> Map Text [Text] -> Map Text TcType -> Bool -> Decl -> TcM Decl
annotateDeclTc origin classMethods checkedValueTypes derived decl =
  case decl of
    DeclInstance instanceDecl
      | isJust (instanceDeclTc instanceDecl) -> pure decl
    DeclSourceSpan ann inner ->
      DeclSourceSpan ann <$> annotateDeclTc origin classMethods checkedValueTypes derived inner
    DeclTc info inner ->
      DeclTc info <$> annotateDeclTc origin classMethods checkedValueTypes derived inner
    DeclError err inner ->
      DeclError err <$> annotateDeclTc origin classMethods checkedValueTypes derived inner
    DeclValue valueDecl
      | valueDeclWasChecked checkedValueTypes valueDecl -> do
          (ty, valueDecl') <- annotateValueDeclTc checkedValueTypes valueDecl
          pure (annotateDeclAt (valueDeclSpan valueDecl) (typeAnnotation ty) (DeclValue valueDecl'))
      | otherwise -> pure decl
    DeclData dataDecl -> annotateDataDeclTc dataDecl
    DeclTypeData dataDecl -> asTypeData <$> annotateDataDeclTc dataDecl
      where
        asTypeData annotated =
          case annotated of
            DeclData annotatedDecl -> DeclTypeData annotatedDecl
            _ -> annotated
    DeclNewtype newtypeDecl -> annotateNewtypeDeclTc newtypeDecl
    DeclTypeSyn typeSynDecl -> annotateTypeSynDeclTc typeSynDecl
    DeclDataFamilyDecl familyDecl -> annotateDataFamilyDeclTc familyDecl
    DeclDataFamilyInst familyInst -> annotateDataFamilyInstTc origin familyInst
    DeclTypeFamilyDecl familyDecl -> annotateTypeFamilyDeclTc familyDecl
    DeclTypeFamilyInst familyInst -> annotateTypeFamilyInstTc origin familyInst
    DeclForeign foreignDecl
      | isForeignImport foreignDecl -> annotateForeignDeclTc foreignDecl
      | otherwise -> annotateForeignExportTc foreignDecl
    DeclClass classDecl -> annotateClassDeclTc classDecl
    DeclInstance instanceDecl -> annotateInstanceDeclTc origin (derived || isJust (instanceDeclDerived instanceDecl)) instanceDecl
    DeclStandaloneDeriving {} -> pure decl
    DeclPatSyn patSynDecl
      | Just ty <- Map.lookup (unqualifiedNameText (patSynDeclName patSynDecl)) checkedValueTypes ->
          pure (annotateDeclAt (patSynBinderSpan (patSynDeclName patSynDecl)) (typeAnnotation ty) decl)
    _ -> pure decl

valueDeclWasChecked :: Map Text TcType -> ValueDecl -> Bool
valueDeclWasChecked checkedValueTypes valueDecl =
  any (`Map.member` checkedValueTypes) (valueDeclBinderNames valueDecl)

annotateClassDeclTc :: ClassDecl -> TcM Decl
annotateClassDeclTc classDecl = do
  let className = unqualifiedNameText (binderHeadName (classDeclHead classDecl))
  classInfo <- lookupDeclaredClass (binderHeadName (classDeclHead classDecl))
  case classInfo of
    Nothing -> missingTypeInfo ("class " <> T.unpack className)
    Just info -> do
      kinds <- getKinds
      methods <- zipWithM (annotateClassMethod (ciTyCon info)) [0 :: Int ..] (classDeclMethodNames classDecl)
      items <- mapM (annotateClassDefaultItem (ciTyCon info)) (classDeclItems classDecl)
      let checked =
            TcClassAnnotation
              { tcClassTyCon = ciTyCon info,
                tcClassKindTyVars = ciKindTyVars info,
                tcClassTyVars = ciTyVars info,
                tcClassSuperClasses = map (constraintTypeDictBinder kinds) (ciSuperClassTypes info),
                tcClassMethods = methods,
                tcClassDefaultMethods = ciDefaultMethods info,
                tcClassDefaultSignatures =
                  [(methodName, schemeToType signature) | (methodName, signature) <- ciDefaultSignatures info],
                tcClassAssociatedTypes = ciAssociatedTypes info,
                tcClassFunDeps = ciFunDeps info
              }
      pure (DeclClass (classDecl {classDeclItems = items, classDeclTc = Just checked}))

annotateClassDefaultItem :: TyCon -> ClassDeclItem -> TcM ClassDeclItem
annotateClassDefaultItem classTyCon item =
  case item of
    ClassItemSourceSpan ann inner -> ClassItemSourceSpan ann <$> annotateClassDefaultItem classTyCon inner
    ClassItemError ann inner -> ClassItemError ann <$> annotateClassDefaultItem classTyCon inner
    ClassItemDefault _ valueDecl ->
      case valueDeclBinderName valueDecl of
        Just (methodName, _) -> do
          methodTy <- bindingType (tyConMemberTermKey classTyCon (defaultMethodName methodName))
          pure (ClassItemDefault (Just (TcInstanceMethodAnnotation methodName methodTy)) valueDecl)
        Nothing -> pure item
    ClassItemTypeFamilyDecl familyDecl ->
      case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
        Nothing -> pure item
        Just familyBinder -> do
          ty <- tyConBindingType familyBinder
          let annotatedHead = annotateTypeFamilyHead (typeAnnotation ty) (typeFamilyDeclHead familyDecl)
          pure (ClassItemTypeFamilyDecl (familyDecl {typeFamilyDeclHead = annotatedHead}))
    _ -> pure item

annotateClassMethod :: TyCon -> Int -> Text -> TcM TcClassMethodAnnotation
annotateClassMethod classTyCon index methodName = do
  methodTy <- bindingType (tyConMemberTermKey classTyCon methodName)
  let (tvs, _) = collectForAllTypes methodTy
  dictTy <- selectorDictTypeTc methodName methodTy
  pure
    TcClassMethodAnnotation
      { tcClassMethodName = methodName,
        tcClassMethodType = methodTy,
        tcClassMethodTyVars = tvs,
        tcClassMethodDictType = dictTy,
        tcClassMethodIndex = index
      }

annotateDataDeclTc :: DataDecl -> TcM Decl
annotateDataDeclTc dataDecl = do
  let binder = binderHeadName (dataDeclHead dataDecl)
      tyName = unqualifiedNameText binder
  ty <- tyConBindingType binder
  parent <- mkDeclaredTyCon binder tyName (dataDeclArity dataDecl)
  constructors <- mapM (annotateDataConDeclTc parent) (dataDeclConstructors dataDecl)
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (dataDeclHead dataDecl)
  pure (DeclData (dataDecl {dataDeclHead = annotatedHead, dataDeclConstructors = constructors}))

annotateNewtypeDeclTc :: NewtypeDecl -> TcM Decl
annotateNewtypeDeclTc newtypeDecl = do
  let binder = binderHeadName (newtypeDeclHead newtypeDecl)
      tyName = unqualifiedNameText binder
  ty <- tyConBindingType binder
  parent <- mkDeclaredTyCon binder tyName (newtypeDeclArity newtypeDecl)
  constructor <- mapM (annotateDataConDeclTc parent) (newtypeDeclConstructor newtypeDecl)
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (newtypeDeclHead newtypeDecl)
  pure (DeclNewtype (newtypeDecl {newtypeDeclHead = annotatedHead, newtypeDeclConstructor = constructor}))

annotateTypeSynDeclTc :: TypeSynDecl -> TcM Decl
annotateTypeSynDeclTc typeSynDecl = do
  ty <- tyConBindingType (binderHeadName (typeSynHead typeSynDecl))
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (typeSynHead typeSynDecl)
  pure (DeclTypeSyn (typeSynDecl {typeSynHead = annotatedHead}))

annotateDataFamilyDeclTc :: DataFamilyDecl -> TcM Decl
annotateDataFamilyDeclTc familyDecl = do
  ty <- tyConBindingType (binderHeadName (dataFamilyDeclHead familyDecl))
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (dataFamilyDeclHead familyDecl)
  pure (DeclDataFamilyDecl (familyDecl {dataFamilyDeclHead = annotatedHead}))

annotateTypeFamilyDeclTc :: TypeFamilyDecl -> TcM Decl
annotateTypeFamilyDeclTc familyDecl =
  case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
    Nothing -> pure (DeclTypeFamilyDecl familyDecl)
    Just familyBinder -> do
      ty <- tyConBindingType familyBinder
      let annotatedHead = annotateTypeFamilyHead (typeAnnotation ty) (typeFamilyDeclHead familyDecl)
      pure (DeclTypeFamilyDecl (familyDecl {typeFamilyDeclHead = annotatedHead}))

annotateTypeFamilyHead :: TcAnnotation -> Type -> Type
annotateTypeFamilyHead tcAnn ty =
  case peelTypeHead ty of
    TCon name promo -> TCon (annotateName tcAnn name) promo
    TInfix left name promo right -> TInfix left (annotateName tcAnn name) promo right
    TApp function argument -> TApp (annotateTypeFamilyHead tcAnn function) argument
    TTypeApp function argument -> TTypeApp (annotateTypeFamilyHead tcAnn function) argument
    other -> other

annotateName :: TcAnnotation -> Name -> Name
annotateName tcAnn name =
  name {nameTc = nameTc name <|> Just (fromTcAnnotation tcAnn)}

annotateTypeFamilyInstTc :: (Text, Text) -> TypeFamilyInst -> TcM Decl
annotateTypeFamilyInstTc (packageName, moduleName') familyInst = do
  let expectedKeys =
        map
          (TcAxiomKey (PackageId packageName) moduleName')
          (sourceTypeFamilyAxiomNames (packageName, moduleName') Nothing (typeFamilyInstLhs familyInst) (typeFamilyInstRhs familyInst))
  familyInstances <- getTypeFamilyInstanceMap
  case listToMaybe (mapMaybe (`Map.lookup` familyInstances) expectedKeys) of
    Just familyInstance ->
      pure (DeclTypeFamilyInst familyInst {typeFamilyInstInfo = Just familyInstance})
    Nothing -> pure (DeclTypeFamilyInst familyInst)

annotateDataFamilyInstTc :: (Text, Text) -> DataFamilyInst -> TcM Decl
annotateDataFamilyInstTc origin familyInst = do
  -- 'registerDataFamilyInstance' keys the constructors by the checked
  -- head, which is the data family itself.
  parent <- dataFamilyInstHeadTyCon familyInst
  constructors <- mapM (annotateRegisteredDataConDeclTc parent) (dataFamilyInstConstructors familyInst)
  maybeInfo <- lookupDataFamilyInstanceInfo origin familyInst
  pure (DeclDataFamilyInst (familyInst {dataFamilyInstConstructors = constructors, dataFamilyInstInfo = maybeInfo}))

annotateRegisteredDataConDeclTc :: TyCon -> DataConDecl -> TcM DataConDecl
annotateRegisteredDataConDeclTc parent dataConDecl = do
  keys <- dataConKeys parent dataConDecl
  case keys of
    [] -> pure dataConDecl
    key : _ -> do
      maybeBinder <- lookupTermKey key
      case maybeBinder of
        Just (TcIdBinder scheme _) -> annotateWithType (schemeToType scheme)
        Just (TcMonoIdBinder ty) -> annotateWithType ty
        Nothing -> pure dataConDecl
  where
    annotateWithType ty = do
      zonkedTy <- zonkType ty
      pure (setDataConTc zonkedTy dataConDecl)

annotateBinderHeadName :: TcAnnotation -> BinderHead UnqualifiedName -> BinderHead UnqualifiedName
annotateBinderHeadName tcAnn head' =
  case head' of
    PrefixBinderHead name params ->
      PrefixBinderHead (annotateUnqualifiedName tcAnn name) params
    InfixBinderHead lhs name rhs params ->
      InfixBinderHead lhs (annotateUnqualifiedName tcAnn name) rhs params

annotateUnqualifiedName :: TcAnnotation -> UnqualifiedName -> UnqualifiedName
annotateUnqualifiedName tcAnn name =
  name {unqualifiedNameTc = unqualifiedNameTc name <|> Just (fromTcAnnotation tcAnn)}

annotateDataConDeclTc :: TyCon -> DataConDecl -> TcM DataConDecl
annotateDataConDeclTc parent dataConDecl = do
  keys <- dataConKeys parent dataConDecl
  case keys of
    [] -> pure dataConDecl
    key : _ -> do
      ty <- dataConBindingType key
      selectors <- annotateRecordSelectorNames parent dataConDecl >>= recordSelectorTypes parent
      pure (setDataConTc ty selectors)

-- | Put the checked selector type on each field name that has a selector.
-- A field whose type has an existential variable has none.
recordSelectorTypes :: TyCon -> DataConDecl -> TcM DataConDecl
recordSelectorTypes parent declaration =
  case declaration of
    DataConSourceSpan ann inner -> DataConSourceSpan ann <$> recordSelectorTypes parent inner
    RecordCon tc forallVars context constructor fields ->
      RecordCon tc forallVars context constructor <$> mapM annotateField fields
    GadtCon tc forallBinders context constructors (GadtRecordBody fields result) ->
      GadtCon tc forallBinders context constructors . (`GadtRecordBody` result) <$> mapM annotateField fields
    _ -> pure declaration
  where
    annotateField field = do
      types <- mapM selectorTypeOf (fieldNames field)
      pure field {fieldSelectorTypes = catMaybes types}
    selectorTypeOf name = do
      let label = unqualifiedNameText name
          selector = Map.findWithDefault label label (recordSelectorNames [declaration])
      binder <- lookupTermKey (tyConMemberTermKey parent selector)
      case binder of
        Just _ -> do
          ty <- bindingType (tyConMemberTermKey parent selector)
          pure (Just (label, ty))
        Nothing -> pure Nothing

annotateRecordSelectorNames :: TyCon -> DataConDecl -> TcM DataConDecl
annotateRecordSelectorNames parent declaration =
  case declaration of
    RecordCon tc forallVars context constructor fields ->
      RecordCon tc forallVars context constructor <$> mapM annotateField fields
    GadtCon tc forallBinders context constructors (GadtRecordBody fields result) ->
      GadtCon tc forallBinders context constructors . (`GadtRecordBody` result) <$> mapM annotateField fields
    _ -> pure declaration
  where
    annotateField field = do
      names <- mapM annotateSelectorName (fieldNames field)
      pure field {fieldNames = names}
    -- A record selector belongs to the declaration, so it is keyed like
    -- the type, which is how 'registerRecordSelectors' registers it.
    annotateSelectorName name = do
      let label = unqualifiedNameText name
          selector = Map.findWithDefault label label (recordSelectorNames [declaration])
      ty <- bindingType (tyConMemberTermKey parent selector)
      pure (annotateUnqualifiedName (typeAnnotation ty) name)

dataConBindingType :: Entity -> TcM TcType
dataConBindingType key = do
  mBinder <- lookupTermKey key
  case mBinder of
    Just (TcIdBinder scheme _) -> zonkType (schemeToType scheme)
    Just (TcMonoIdBinder ty) -> zonkType ty
    Nothing -> missingTypeInfo ("data constructor " <> T.unpack (termKeyName key))

annotateForeignDeclTc :: ForeignDecl -> TcM Decl
annotateForeignDeclTc foreignDecl = do
  key <- resolvedUnqualifiedTermKey (foreignName foreignDecl)
  ty <- bindingType key
  let sourceSpan = unqualifiedNameSpan (foreignName foreignDecl)
      annotatedWith plan = annotateDeclAt sourceSpan (typeAnnotation ty) (DeclForeign foreignDecl {foreignPlan = plan})
      annotated = annotatedWith Nothing
  case foreignCallConv foreignDecl of
    callConv | callConv == CCall || callConv == CApi -> do
      let declaredName = unqualifiedNameText (foreignName foreignDecl)
          capi = callConv == CApi
      checkedPlan <- case foreignEntity foreignDecl of
        ForeignEntityWrapper | not capi -> checkForeignWrapper sourceSpan declaredName ty
        ForeignEntityDynamic | not capi -> do
          checkForeignDynamic sourceSpan ty
          checkForeignImportType sourceSpan TcForeignDynamic declaredName ty
        _ -> do
          entity <- checkForeignEntity sourceSpan capi declaredName (foreignEntity foreignDecl)
          plan <- checkForeignImportType sourceSpan (foreignEntityTarget entity) (foreignEntityName entity) ty
          checked <- checkForeignTarget sourceSpan plan {tcForeignCApi = foreignCApiFor capi entity}
          refineFunctionAddress ty checked
      let safety = foreignSafetyMark (foreignSafety foreignDecl)
      checkForeignHeapObjects sourceSpan safety checkedPlan
      registerForeignImport key (TcForeignCCallImport safety checkedPlan)
      pure (annotatedWith (Just checkedPlan))
    CPrim -> do
      checkPrimitiveImportType sourceSpan key ty
      let entity = case foreignEntity foreignDecl of
            ForeignEntityNamed text
              | named <- T.strip text,
                not (T.null named),
                named /= unqualifiedNameText (foreignName foreignDecl) ->
                  Just named
            _ -> Nothing
      registerForeignImport key (TcForeignPrimImport entity)
      pure annotated
    _ -> pure annotated

-- | Check the unlifted heap objects of a foreign import, such as a
-- @ThreadId#@.  As in GHC, C gets the address of the object.  Only an
-- argument of an @unsafe@ call can be one.  The collector can move the
-- object during a safe call, and C cannot give a heap object back.
checkForeignHeapObjects :: Maybe SourceSpan -> TcForeignSafety -> TcForeignImportAnnotation -> TcM ()
checkForeignHeapObjects sourceSpan safety plan = do
  when (isForeignHeapObject (tcForeignResult plan)) $
    emitError sourceSpan (OtherError ("a foreign import cannot give a heap object: " <> renderTcType (tcForeignSourceType (tcForeignResult plan))))
  forM_ (filter isForeignHeapObject (tcForeignArguments plan)) $ \argument ->
    unless (safety == TcForeignUnsafe) $
      emitError sourceSpan (OtherError ("only an unsafe foreign import can take a heap object: " <> renderTcType (tcForeignSourceType argument)))

isForeignHeapObject :: TcForeignMarshal -> Bool
isForeignHeapObject marshal = tcForeignAbiType marshal == TcForeignHeapObject

-- | Check a foreign export. The exported value must have the declared type,
-- or a type without constraints that the declared type instantiates. The
-- declared type must be one that a C function can take and give, as the
-- callback of a @wrapper@ import. The entity string is the C symbol. Without
-- it, the symbol is the name of the value.
annotateForeignExportTc :: ForeignDecl -> TcM Decl
annotateForeignExportTc foreignDecl = do
  key <- resolvedUnqualifiedTermKey (foreignName foreignDecl)
  valueType <- bindingType key
  declaredScheme <- sigToScheme (foreignType foreignDecl)
  let declared = schemeToType declaredScheme
      sourceSpan = unqualifiedNameSpan (foreignName foreignDecl)
      annotatedWith plan = annotateDeclAt sourceSpan (typeAnnotation declared) (DeclForeign foreignDecl {foreignPlan = plan})
      valueScheme = typeSchemeFromType valueType
      symbol = case foreignEntity foreignDecl of
        ForeignEntityNamed text
          | named <- T.strip text,
            not (T.null named) ->
              named
        _ -> unqualifiedNameText (foreignName foreignDecl)
  case foreignCallConv foreignDecl of
    CCall -> do
      unless (equivalentTypeSchemes valueScheme declaredScheme) $ do
        (instantiated, predicates) <- instantiate valueScheme
        unless (null predicates) $
          emitError sourceSpan (OtherError "a foreign export of a value with constraints must repeat the type of the value")
        unified <- unifyTypes instantiated declared
        either (emitError sourceSpan) pure unified
      let (arguments, result) = splitFunctionType declared
      when (null arguments && not (isIOType result)) $
        emitError sourceSpan (OtherError "a foreign export must be a function or an IO action")
      plan <- checkForeignImportType sourceSpan TcForeignCall symbol declared
      when (any (isByteArrayType . tcForeignSourceType) (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a foreign export cannot use a byte array value")
      when (any isForeignHeapObject (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a foreign export cannot use a heap object")
      pure (annotatedWith (Just plan))
    _ -> do
      emitError sourceSpan (OtherError "a foreign export must use the ccall calling convention")
      pure (annotatedWith Nothing)
  where
    isIOType (TcTyCon (TyCon "IO" 1) [_]) = True
    isIOType _ = False
    isByteArrayType (TcTyCon constructor _) = tyConName constructor `elem` ["ByteArray#", "MutableByteArray#"]
    isByteArrayType _ = False

-- | A primitive declaration must retain the configured primitive type.
checkPrimitiveImportType :: Maybe SourceSpan -> Entity -> TcType -> TcM ()
checkPrimitiveImportType sourceSpan key declaredType = do
  wiring <- getWiring
  case key of
    GlobalTerm package declaredModule name -> do
      let canonicalIdentity@(canonicalPackage, canonicalModule, canonicalName) = tcWiringPrimitiveTerm wiring name
          canonicalKey = GlobalTerm canonicalPackage canonicalModule canonicalName
          canonicalLabel = T.unpack (canonicalModule <> "." <> canonicalName)
      when ((package, declaredModule, name) /= canonicalIdentity) $
        if Set.member canonicalIdentity (tcWiringRestrictedPrimitiveTerms wiring)
          then emitError sourceSpan (OtherError ("foreign primitive " <> T.unpack name <> " is only accepted at the configured identity " <> canonicalLabel))
          else do
            canonical <- lookupTermKey canonicalKey
            case canonical of
              Just binder -> do
                let canonicalType = case binder of
                      TcIdBinder scheme _ -> schemeToType scheme
                      TcMonoIdBinder ty -> ty
                unless (equivalentTypeSchemes (typeSchemeFromType canonicalType) (typeSchemeFromType declaredType)) $
                  emitError sourceSpan (OtherError ("foreign import prim " <> T.unpack name <> " must repeat the type of " <> canonicalLabel <> ": expected " <> renderTcType canonicalType <> ", got " <> renderTcType declaredType))
              Nothing -> pure ()
    _ -> pure ()

-- | Record the checked calling convention of a foreign import, so that the
-- interface of the module carries it.
registerForeignImport :: Entity -> TcForeignImportInfo -> TcM ()
registerForeignImport key info =
  modifyDeclarations $ \state -> state {tcsForeignImports = Map.insert key info (tcsForeignImports state)}

-- | The safety mark of a foreign import. A missing mark is safe.
foreignSafetyMark :: Maybe ForeignSafety -> TcForeignSafety
foreignSafetyMark safety =
  case safety of
    Nothing -> TcForeignSafe
    Just Safe -> TcForeignSafe
    Just Unsafe -> TcForeignUnsafe
    Just Interruptible -> TcForeignInterruptible

-- | How a foreign import reaches its entity, when the entity string says it
-- is reached through a header.
--
-- A @ccall@ import reaches its entity through the platform ABI, so it records
-- nothing.  So does an address import under either convention: GHC reads
-- @capi "header.h &x"@ as the address of the symbol @x@ rather than as
-- something the header defines.
foreignCApiFor :: Bool -> ForeignEntity -> Maybe TcForeignCApi
foreignCApiFor capi entity
  | not capi = Nothing
  | foreignEntityTarget entity == TcForeignAddress = Nothing
  | otherwise =
      Just
        TcForeignCApi
          { tcForeignCApiHeader = foreignEntityHeader entity,
            tcForeignCApiKind = if foreignEntityIsValue entity then TcForeignCApiValue else TcForeignCApiFunction
          }

-- | Read the C entity of a foreign import and report a bad entity.
checkForeignEntity :: Maybe SourceSpan -> Bool -> Text -> ForeignEntitySpec -> TcM ForeignEntity
checkForeignEntity sourceSpan capi declaredName entity =
  case resolveForeignEntity capi declaredName entity of
    Right resolved -> pure resolved
    Left message -> do
      emitError sourceSpan (OtherError message)
      pure (callEntity declaredName)

-- | The C entity string has the form @[static] [header] [&|value] [symbol]@.
-- The @static@ keyword says the entity is not a dynamic library import, which
-- is the only kind this compiler makes, so it is accepted and then ignored, as
-- GHC does.
--
-- The parser removes the @static@ keyword.  This function must read an
-- optional header file name, an optional @&@ address mark or @value@ keyword,
-- and the C entity.  An empty entity, or an entity that gives only a header
-- file name, names the declared Haskell function.
--
-- A @ccall@ import ignores the header, because it calls its entity through
-- the platform ABI.  A @capi@ import keeps it, see 'foreignCApiFor'.
resolveForeignEntity :: Bool -> Text -> ForeignEntitySpec -> Either String ForeignEntity
resolveForeignEntity capi declaredName entity =
  case entity of
    ForeignEntityOmitted -> Right (callEntity declaredName)
    ForeignEntityStatic Nothing -> Right (callEntity declaredName)
    ForeignEntityStatic (Just text) -> readEntityText TcForeignCall text
    ForeignEntityNamed text -> readEntityText TcForeignCall text
    ForeignEntityAddress Nothing -> Right (addressEntity declaredName)
    ForeignEntityAddress (Just text) -> readEntityText TcForeignAddress text
    ForeignEntityDynamic -> Left "a dynamic foreign import is not supported"
    ForeignEntityWrapper -> Left "a wrapper foreign import is not supported"
  where
    -- Read the entity words. If that fails, read them again without the first
    -- word, which is then the header file name.
    readEntityText defaultTarget text =
      let entityWords = T.words text
          withoutHeader = readEntityWords defaultTarget entityWords
          withHeader = do
            header <- listToMaybe entityWords
            resolved <- readEntityWords defaultTarget (drop 1 entityWords)
            pure resolved {foreignEntityHeader = Just header}
       in case withoutHeader <|> withHeader of
            Just resolved
              | Just problem <- entityProblem resolved -> Left (problem <> ": " <> T.unpack text)
              | otherwise -> Right resolved
            Nothing -> Left ("unsupported foreign import entity: " <> T.unpack text)
    readEntityWords defaultTarget entityWords =
      case entityWords of
        [] -> Just (ForeignEntity defaultTarget Nothing False declaredName)
        ["&"] -> Just (addressEntity declaredName)
        ["&", name] -> addressEntity <$> cIdentifier name
        -- A @value@ entity reads a C constant rather than calling a function.
        ["value", name] -> valueEntity <$> cIdentifier name
        [name]
          | Just addressName <- T.stripPrefix "&" name -> addressEntity <$> cIdentifier addressName
          | otherwise -> ForeignEntity defaultTarget Nothing False <$> cIdentifier name
        _ -> Nothing
    -- Only @capi@ reaches a constant through a header, so only @capi@ reads
    -- the @value@ keyword; under @ccall@ it would have to name a function.
    entityProblem resolved
      | foreignEntityIsValue resolved && not capi = Just "a value entity needs the capi calling convention"
      | capi, Just header <- foreignEntityHeader resolved, not (validHeaderName header) = Just "unsupported header file name in a foreign import entity"
      | otherwise = Nothing
    -- The header name of a @capi@ import is written into a generated C
    -- file, so it must be a name an include directive can hold. A @ccall@
    -- import does not use its header name, as in GHC, thus any name is
    -- permitted there.
    validHeaderName header =
      not (T.null header) && T.all (\character -> not (isSpace character) && character `notElem` ['"', '\\', '>', '<']) header
    cIdentifier name =
      case T.uncons name of
        Just (first, rest)
          | isIdentifierStart first && T.all isIdentifierPart rest -> Just name
        _ -> Nothing
    isIdentifierStart character = isAlpha character || character == '_'
    isIdentifierPart character = isAlphaNum character || character == '_'

-- | The C entity a foreign import names, as the entity string spells it.
data ForeignEntity = ForeignEntity
  { foreignEntityTarget :: !TcForeignTarget,
    -- | The header file the entity names, which only a @capi@ import uses.
    foreignEntityHeader :: !(Maybe Text),
    -- | Whether the entity is a @value@ rather than a function.
    foreignEntityIsValue :: !Bool,
    foreignEntityName :: !Text
  }
  deriving (Eq, Show)

callEntity :: Text -> ForeignEntity
callEntity = ForeignEntity TcForeignCall Nothing False

addressEntity :: Text -> ForeignEntity
addressEntity = ForeignEntity TcForeignAddress Nothing False

valueEntity :: Text -> ForeignEntity
valueEntity = ForeignEntity TcForeignCall Nothing True

-- | An address import (@foreign import ccall "&sym"@) names static data
-- rather than a function, so it takes no arguments and its value is the
-- symbol address itself.
checkForeignTarget :: Maybe SourceSpan -> TcForeignImportAnnotation -> TcM TcForeignImportAnnotation
checkForeignTarget sourceSpan plan =
  case tcForeignTarget plan of
    TcForeignDynamic -> pure plan
    TcForeignWrapper _ -> pure plan
    TcForeignFunctionAddress _ -> pure plan
    TcForeignAddress -> do
      unless (null (tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "an address foreign import must not take arguments")
      unless (tcForeignEffect plan == TcForeignPure) $
        emitError sourceSpan (OtherError "an address foreign import must not return IO")
      unless (tcForeignAbiType (tcForeignResult plan) == TcForeignAddr) $
        emitError sourceSpan (OtherError "an address foreign import must produce a pointer")
      pure plan
    TcForeignCall
      | Just capi <- tcForeignCApi plan,
        tcForeignCApiKind capi == TcForeignCApiValue -> do
          unless (null (tcForeignArguments plan)) $
            emitError sourceSpan (OtherError "a value foreign import must not take arguments")
          when (tcForeignAbiType (tcForeignResult plan) == TcForeignVoid) $
            emitError sourceSpan (OtherError "a value foreign import must produce a value")
          pure plan
      | otherwise -> pure plan

-- | An address import of type @FunPtr f@ takes the signature of @f@, so a
-- target that declares the function can, as wasm does when it links.  A
-- pointee that is no foreign function type, such as a type variable, leaves
-- the import a plain address.
refineFunctionAddress :: TcType -> TcForeignImportAnnotation -> TcM TcForeignImportAnnotation
refineFunctionAddress ty plan =
  case (tcForeignTarget plan, snd (splitFunctionType ty)) of
    (TcForeignAddress, TcTyCon (TyCon "FunPtr" 1) [pointee]) -> do
      let (argumentTypes, resultType) = splitFunctionType pointee
          (effect, valueResultType) =
            case resultType of
              TcTyCon (TyCon "IO" 1) [ioResult] -> (TcForeignRealWorld, ioResult)
              _ -> (TcForeignPure, resultType)
      arguments <- mapM resolveForeignValueType argumentTypes
      result <- resolveForeignValueType valueResultType
      pure $ case (sequence arguments, result) of
        (Right argumentMarshals, Right resultMarshal)
          | all ((/= TcForeignVoid) . tcForeignAbiType) argumentMarshals ->
              plan
                { tcForeignArguments = argumentMarshals,
                  tcForeignResult = resultMarshal,
                  tcForeignEffect = effect,
                  tcForeignTarget = TcForeignFunctionAddress (tcForeignResult plan)
                }
        _ -> plan
    _ -> pure plan

checkForeignImportType :: Maybe SourceSpan -> TcForeignTarget -> Text -> TcType -> TcM TcForeignImportAnnotation
checkForeignImportType sourceSpan target symbol ty = do
  let (argumentTypes, resultType) = splitFunctionType ty
      (effect, valueResultType) =
        case resultType of
          TcTyCon (TyCon "IO" 1) [ioResult] -> (TcForeignRealWorld, ioResult)
          _ -> (TcForeignPure, resultType)
  arguments <- mapM (checkForeignValueType sourceSpan) argumentTypes
  result <- checkForeignValueType sourceSpan valueResultType
  when (any ((== TcForeignVoid) . tcForeignAbiType) arguments) $
    emitError sourceSpan (OtherError "a foreign import argument must not have a unit type")
  pure
    TcForeignImportAnnotation
      { tcForeignArguments = arguments,
        tcForeignResult = result,
        tcForeignEffect = effect,
        tcForeignSymbol = symbol,
        tcForeignTarget = target,
        tcForeignCApi = Nothing
      }

-- | A wrapper preserves the callback ABI and the function pointer representation.
checkForeignWrapper :: Maybe SourceSpan -> Text -> TcType -> TcM TcForeignImportAnnotation
checkForeignWrapper sourceSpan symbol ty =
  case splitFunctionType ty of
    ([callback], TcTyCon (TyCon "IO" 1) [pointer]) -> do
      pointee <- foreignFunPtrPointee pointer
      case pointee of
        Just pointed -> checkWrapper callback pointer pointed
        Nothing -> wrongShape
    _ -> wrongShape
  where
    checkWrapper callback pointer pointed = do
      -- A type variable of the import is free in both types, and a type
      -- scheme comparison renames only variables that it binds.
      unless (callback == pointed || equivalentTypeSchemes (typeSchemeFromType callback) (typeSchemeFromType pointed)) $
        emitError sourceSpan (OtherError "a wrapper result must point to its callback type")
      let (callbackArguments, callbackResult) = splitFunctionType callback
      when (null callbackArguments && not (isIO callbackResult)) $
        emitError sourceSpan (OtherError "a callback must be a function or an IO action")
      pointerMarshal <- checkForeignValueType sourceSpan pointer
      plan <- checkForeignImportType sourceSpan TcForeignCall symbol callback
      when (any (isByteArray . tcForeignSourceType) (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a callback cannot use a byte array value")
      when (any isForeignHeapObject (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a callback cannot use a heap object")
      pure plan {tcForeignTarget = TcForeignWrapper pointerMarshal}
    wrongShape = do
      emitError sourceSpan (OtherError "a wrapper import must have type f -> IO (FunPtr f)")
      checkForeignImportType sourceSpan TcForeignCall symbol ty
    isIO (TcTyCon (TyCon "IO" 1) [_]) = True
    isIO _ = False
    isByteArray (TcTyCon constructor _) = tyConName constructor `elem` ["ByteArray#", "MutableByteArray#"]
    isByteArray _ = False

-- | The pointee of a function pointer type. The type can be a newtype of
-- a function pointer, as @newtype Callback = Callback (FunPtr (IO ()))@:
-- the FFI chapter of the Haskell report marshals a value through any
-- number of newtypes, and GHC accepts such a wrapper result.
foreignFunPtrPointee :: TcType -> TcM (Maybe TcType)
foreignFunPtrPointee = go (0 :: Int)
  where
    go depth ty =
      case ty of
        TcTyCon (TyCon "FunPtr" 1) [pointed] -> pure (Just pointed)
        TcTyCon tyCon _
          | depth < 64 -> do
              mDataType <- lookupDataType tyCon
              case mDataType of
                Just dataType
                  | dtiFlavor dataType == NewtypeTyCon,
                    [constructor] <- dtiConstructors dataType,
                    [field] <- dciFields constructor,
                    Just substitution <- matchTypes [dciResTy constructor] [ty] ->
                      go (depth + 1) (applySubst substitution (dcfiType field))
                _ -> pure Nothing
        _ -> pure Nothing

checkForeignDynamic :: Maybe SourceSpan -> TcType -> TcM ()
checkForeignDynamic sourceSpan ty =
  case ty of
    TcForAllTy _ body -> checkForeignDynamic sourceSpan body
    TcFunTy (TcTyCon (TyCon "FunPtr" 1) [pointed]) function
      -- A type variable of the import is free in both types, and a type
      -- scheme comparison renames only variables that it binds.
      | pointed == function || equivalentTypeSchemes (typeSchemeFromType pointed) (typeSchemeFromType function) -> pure ()
    _ -> emitError sourceSpan (OtherError "a dynamic import must have type FunPtr f -> f")

checkForeignValueType :: Maybe SourceSpan -> TcType -> TcM TcForeignMarshal
checkForeignValueType sourceSpan ty = do
  resolved <- resolveForeignValueType ty
  case resolved of
    Right marshal -> pure marshal
    Left problem -> do
      emitError sourceSpan (OtherError ("unsupported foreign import value type: " <> problem))
      primitiveMarshal ty [] "Int32#" TcForeignInt32 Nothing

-- | Find the primitive representation of a foreign value type.  The FFI
-- chapter of the Haskell report marshals a value through any number of
-- newtypes, and the boxed integer and pointer types of the base library are
-- single-constructor, single-field data types around a primitive type.  Both
-- unwrap the same way: through the one constructor of the type to its one
-- field, until a primitive type or a nullary constructor (the unit type of a
-- result) appears.
resolveForeignValueType :: TcType -> TcM (Either String TcForeignMarshal)
resolveForeignValueType sourceType = do
  cType <- foreignCType sourceType
  go cType (0 :: Int) [] sourceType
  where
    go cType depth constructors ty
      | depth > maximumUnwrapDepth = pure (Left ("too many newtype layers in " <> renderTcType sourceType))
      | otherwise =
          case ty of
            TcTyCon tyCon _
              | Just (primitiveName, abiType) <- lookup (tyConName tyCon, tyConArity tyCon) primitiveForeignTypes ->
                  Right <$> primitiveMarshal sourceType (reverse constructors) primitiveName abiType cType
              -- A byte array argument passes the address of its payload.
              | (tyConName tyCon, tyConArity tyCon) `elem` [("ByteArray#", 0), ("MutableByteArray#", 1)] ->
                  pure (Right (byteArrayMarshal ty))
              -- A thread passes the address of its heap object.  GHC base
              -- gives a ThreadId# to rts_getThreadId in this way.
              | (tyConName tyCon, tyConArity tyCon) == ("ThreadId#", 0) ->
                  pure (Right (heapObjectMarshal ty))
              | otherwise -> do
                  mDataType <- lookupDataType tyCon
                  case mDataType of
                    -- A Bool is an HsBool, which GHC declares as a C int of
                    -- the word width: False is 0, True is 1, and a nonzero
                    -- result is True. The constructors carry the two tags.
                    Just dataType
                      | isBoolTyCon tyCon,
                        constructorNames@[_, _] <- map dciName (dtiConstructors dataType) ->
                          Right <$> primitiveMarshal sourceType (reverse constructors <> constructorNames) "Int#" TcForeignInt cType
                    Just dataType
                      | [constructor] <- dtiConstructors dataType,
                        null (dciExTyVars constructor),
                        null (dciTheta constructor) ->
                          case dciFields constructor of
                            [field]
                              | Just substitution <- matchTypes [dciResTy constructor] [ty] ->
                                  go cType (depth + 1) (dciName constructor : constructors) (applySubst substitution (dcfiType field))
                            [] -> pure (Right (voidMarshal (reverse (dciName constructor : constructors))))
                            _ -> unsupported ty
                    _ -> unsupported ty
            _ -> unsupported ty
    unsupported ty
      | ty == sourceType = pure (Left (renderTcType ty))
      | otherwise = pure (Left (renderTcType ty <> " in " <> renderTcType sourceType))
    maximumUnwrapDepth = 64
    isBoolTyCon tyCon = tyConName tyCon == "Bool" && tyConModuleName tyCon == "GHC.Types" && tyConArity tyCon == 0
    byteArrayMarshal ty =
      TcForeignMarshal
        { tcForeignSourceType = sourceType,
          tcForeignPrimitiveType = ty,
          tcForeignConstructors = [],
          tcForeignAbiType = TcForeignAddr,
          tcForeignCType = Nothing
        }
    heapObjectMarshal ty =
      TcForeignMarshal
        { tcForeignSourceType = sourceType,
          tcForeignPrimitiveType = ty,
          tcForeignConstructors = [],
          tcForeignAbiType = TcForeignHeapObject,
          tcForeignCType = Nothing
        }
    voidMarshal constructors =
      TcForeignMarshal
        { tcForeignSourceType = sourceType,
          tcForeignPrimitiveType = sourceType,
          tcForeignConstructors = constructors,
          tcForeignAbiType = TcForeignVoid,
          tcForeignCType = Nothing
        }

-- | The C spelling of a foreign value type for a @capi@ wrapper, as GHC
-- derives it: a pointer type is spelled as a pointer to the C type of its
-- pointee, a type with a @CTYPE@ pragma is spelled as the pragma says, and a
-- newtype without one is spelled as its field.  A type with no spelling
-- along that path, a bare @Ptr a@ or a plain integer newtype for instance,
-- gives nothing, and the wrapper falls back to the ABI type.  The fallback
-- is why the pointee matters: a @void *@ satisfies a C function, but a
-- macro that reads through the pointer needs the real type.
foreignCType :: TcType -> TcM (Maybe CType)
foreignCType = go (0 :: Int)
  where
    go depth ty
      | depth > 64 = pure Nothing
      | otherwise =
          case ty of
            TcTyCon tyCon [pointee]
              | tyConName tyCon `elem` ["Ptr", "FunPtr"] -> fmap (pointer "") <$> go (depth + 1) pointee
              | tyConName tyCon == "ConstPtr" -> fmap (pointer "const ") <$> go (depth + 1) pointee
            TcTyCon tyCon _ -> do
              mDataType <- lookupDataType tyCon
              case mDataType of
                Just dataType
                  | Just cType <- dtiCType dataType -> pure (Just cType)
                  | dtiFlavor dataType == NewtypeTyCon,
                    [constructor] <- dtiConstructors dataType,
                    [field] <- dciFields constructor,
                    Just substitution <- matchTypes [dciResTy constructor] [ty] ->
                      go (depth + 1) (applySubst substitution (dcfiType field))
                _ -> pure Nothing
            _ -> pure Nothing
    pointer qualifier cType = cType {cTypeName = qualifier <> cTypeName cType <> " *"}

-- | Primitive types that the C ABI bridge understands, with the ABI value
-- each one marshals as.
primitiveForeignTypes :: [((Text, Int), (Text, TcForeignAbiType))]
primitiveForeignTypes =
  [ (("Int#", 0), ("Int#", TcForeignInt)),
    (("Int8#", 0), ("Int8#", TcForeignInt8)),
    (("Int16#", 0), ("Int16#", TcForeignInt16)),
    (("Int32#", 0), ("Int32#", TcForeignInt32)),
    (("Int64#", 0), ("Int64#", TcForeignInt64)),
    (("Word#", 0), ("Word#", TcForeignWord)),
    (("Word8#", 0), ("Word8#", TcForeignWord8)),
    (("Word16#", 0), ("Word16#", TcForeignWord16)),
    (("Word32#", 0), ("Word32#", TcForeignWord32)),
    (("Word64#", 0), ("Word64#", TcForeignWord64)),
    (("Float#", 0), ("Float#", TcForeignFloat)),
    (("Double#", 0), ("Double#", TcForeignDouble)),
    (("Addr#", 0), ("Addr#", TcForeignAddr)),
    -- A Char# is a Unicode code point, which C sees as a 32-bit word, and a
    -- StablePtr# is an address the runtime hands out.
    (("Char#", 0), ("Char#", TcForeignWord32)),
    (("StablePtr#", 1), ("StablePtr#", TcForeignAddr))
  ]

primitiveMarshal :: TcType -> [Text] -> Text -> TcForeignAbiType -> Maybe CType -> TcM TcForeignMarshal
primitiveMarshal sourceType constructors primitiveName abiType cType = do
  wiring <- getWiring
  kinds <- getKinds
  primitiveTyCon <- mkWiredTyCon (tcWiringPrimitiveTyCon wiring primitiveName) (typeKind kinds)
  pure
    TcForeignMarshal
      { tcForeignSourceType = sourceType,
        tcForeignPrimitiveType = TcTyCon primitiveTyCon [],
        tcForeignConstructors = constructors,
        tcForeignAbiType = abiType,
        tcForeignCType = cType
      }

annotateDeclAt :: Maybe SourceSpan -> TcAnnotation -> Decl -> Decl
annotateDeclAt Nothing tcAnn decl =
  annotateDecl (tcAnnType tcAnn) decl
annotateDeclAt (Just sp) tcAnn decl =
  DeclSourceSpan sp (annotateDecl (tcAnnType tcAnn) decl)

valueDeclSpan :: ValueDecl -> Maybe SourceSpan
valueDeclSpan valueDecl =
  case valueDecl of
    FunctionBind name _ -> unqualifiedNameSpan name
    PatternBind _ pat _ -> patternSpan pat

-- | The kind a declaration head is annotated with.
--
-- The binder carries the resolver identity of the declaration it heads, so
-- the kind is read from that declaration's own entry. Looking the name up
-- across the whole type-constructor environment would pick whichever
-- same-named constructor the environment iterates first, and default its
-- kind meta-variables rather than this declaration's.
tyConBindingType :: UnqualifiedName -> TcM TcType
tyConBindingType binder = do
  mInfo <- lookupDeclaredTyCon binder
  case mInfo of
    Just info -> defaultKindMetas (typeSchemeBody (tciKindScheme info))
    Nothing -> missingTypeInfo ("type constructor " <> T.unpack (unqualifiedNameText binder))

annotateValueDeclTc :: Map Text TcType -> ValueDecl -> TcM (TcType, ValueDecl)
annotateValueDeclTc checkedValueTypes valueDecl =
  case valueDecl of
    FunctionBind name matches -> do
      bindingTy <- checkedBinderType name
      pure (bindingTy, FunctionBind name matches)
    PatternBind anns pat rhs ->
      case patternBinderName pat of
        Just name -> do
          bindingTy <- checkedBinderType name
          pure (bindingTy, PatternBind anns pat rhs)
        Nothing -> do
          -- A pattern binding that binds no single name is named by its
          -- shape, so only the checked results can give it a type.
          let name = patternBindingResultName pat
          ty <- maybe (missingTypeInfo ("pattern binding " <> T.unpack name)) pure (Map.lookup name checkedValueTypes)
          pure (ty, valueDecl)
  where
    checkedBinderType name =
      case Map.lookup (unqualifiedNameText name) checkedValueTypes of
        Just ty -> pure ty
        Nothing -> bindingType =<< resolvedUnqualifiedTermKey name

bindingType :: Entity -> TcM TcType
bindingType key = do
  mBinder <- lookupTermKey key
  case mBinder of
    Just binder -> pure (binderType binder)
    Nothing -> missingTypeInfo ("binding " <> T.unpack (termKeyName key))

selectorDictTypeTc :: Text -> TcType -> TcM TcType
selectorDictTypeTc methodName methodTy =
  case snd (collectForAllTypes methodTy) of
    TcQualTy (pred' : _) _ -> predType pred'
    _ -> missingTypeInfo ("class dictionary type for method selector " <> T.unpack methodName)

collectClassMethodNames :: [Decl] -> Map Text [Text]
collectClassMethodNames = Map.fromList . mapMaybe collect
  where
    collect decl =
      case peelDeclSourceSpan decl of
        DeclClass classDecl ->
          Just (unqualifiedNameText (binderHeadName (classDeclHead classDecl)), classDeclMethodNames classDecl)
        _ -> Nothing
