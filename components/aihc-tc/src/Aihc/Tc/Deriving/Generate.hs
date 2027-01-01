{-# LANGUAGE OverloadedStrings #-}

-- | Write derived instances as surface instance declarations.
--
-- A deriving plan with a resolved context becomes an ordinary
-- @instance ctx => C (T a) where ...@ whose method equations are built here
-- from the checked constructor layout of the datatype. The declaration then
-- goes through the same instance checker and System FC lowering as source,
-- so no later phase needs to know that it was derived.
--
-- Generated names carry resolver annotations, the way the resolver would
-- have left them: constructors and methods point at their defining module,
-- pattern variables are locals with uniques that no resolver local uses, and
-- library values come from the 'DerivingReferences' of the configuration.
module Aihc.Tc.Deriving.Generate
  ( generateDerivedInstances,
  )
where

import Aihc.Resolve (PackageId (..), ResolutionNamespace (..))
import Aihc.Tc.Annotations
  ( TcDerivedInstance (..),
    TcDerivingContext (..),
    TcDerivingPlan (..),
    TcDerivingStrategy (..),
  )
import Aihc.Tc.Deriving.Context (UnliftedFieldType, declDerivingPlans, newtypeRepresentation, stockFieldTypes, typeTyVars, unliftedFieldReferences)
import Aihc.Tc.Deriving.Generate.Data (dataItems, liftItems)
import Aihc.Tc.Deriving.Generate.Functorial (foldableItems, functorItems, functorialItems, traversableItems)
import Aihc.Tc.Deriving.Generate.Generic (GenericMode (..), genericItems)
import Aihc.Tc.Deriving.Generate.Header (datatypeKindVariables, familyArgumentKinds, genericKindBinders, openKindBinders, standaloneViaBinders, surfaceHeadType)
import Aihc.Tc.Deriving.Generate.Report (boundedItems, enumItems, eqItems, ixItems, ordItems, readItems, showItems)
import Aihc.Tc.Deriving.Generate.Syntax (Gen (..), referenceIdentityOf, surfacePred, surfaceType, tyConNameSyntax)
import Aihc.Tc.Deriving.Generate.Table (eqTableItems, ordTableItems, showTableItems, tableConstructors)
import Aihc.Tc.Deriving.References
import Aihc.Tc.Deriving.StockClass (StockClass (..), StockMethods (..), generatesStockMethods, lookupStockClass, stockClassMethodsOf)
import Aihc.Tc.Deriving.Strategy (isGeneratedStockClass)
import Aihc.Tc.Env (AssociatedTypeInfo (..), ClassInfo (..), DataTypeInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Kind (isWildcardContext)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( Decl (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Module (..),
    NameType (..),
    StandaloneDerivingDecl (..),
    Type (..),
    TypeFamilyInst (..),
    TypeHeadForm (..),
    TypePromotion (..),
    mkUnqualifiedName,
  )
import Aihc.Tc.Types
import Control.Monad (forM, guard)
import Data.Functor ((<&>))
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Text qualified as T

-- | The instance declarations of the selected deriving plans of a module. A
-- plan whose context is unresolved has already reported its error; a plan for
-- a strategy or class the generator does not support reports a warning and
-- produces no instance.
generateDerivedInstances :: (TcDerivingPlan -> Bool) -> TcModuleIdentity -> Module -> TcM [Decl]
generateDerivedInstances selected origin modu = do
  references <- getDerivingReferences
  primPackage <- getPrimPackage
  unlifted <- unliftedFieldReferences
  tables <- getDerivingTables
  concat <$> mapM (declDerivedInstances tables selected references primPackage unlifted origin) (moduleDecls modu)

declDerivedInstances :: DerivingTables -> (TcDerivingPlan -> Bool) -> DerivingReferences -> PackageId -> [(UnliftedFieldType, UnliftedFieldReferences)] -> TcModuleIdentity -> Decl -> TcM [Decl]
declDerivedInstances tables selected references primPackage unlifted origin decl =
  case decl of
    DeclSourceSpan _ inner -> declDerivedInstances tables selected references primPackage unlifted origin inner
    DeclTc _ inner -> declDerivedInstances tables selected references primPackage unlifted origin inner
    DeclError _ inner -> declDerivedInstances tables selected references primPackage unlifted origin inner
    _ ->
      case filter selected (declDerivingPlans decl) of
        [] -> pure []
        plans -> do
          kinds <- getKinds
          catMaybes <$> mapM (generatePlan tables kinds references primPackage unlifted origin decl) plans

generatePlan :: DerivingTables -> TcKinds -> DerivingReferences -> PackageId -> [(UnliftedFieldType, UnliftedFieldReferences)] -> TcModuleIdentity -> Decl -> TcDerivingPlan -> TcM (Maybe Decl)
generatePlan tables kinds references primPackage unlifted origin sourceDecl plan =
  case supportedStrategy of
    Left message -> do
      emitWarning Nothing (tcDerivingSourceSpan plan) (OtherError message)
      pure Nothing
    Right () ->
      case tcDerivingContext plan of
        -- Context inference already reported why the plan has no context.
        TcDerivingInferContext -> pure Nothing
        TcDerivingExplicitContext context -> do
          available <- referencesAvailable gen
          header <- instanceHeader context
          case (available, header) of
            (Just missing, _) -> do
              emitError (genSpan gen) (OtherError (mechanism <> " needs " <> missing <> ", which is not available in this compilation"))
              pure Nothing
            (Nothing, Nothing) -> do
              emitError (genSpan gen) (OtherError (mechanism <> " cannot express the instance head or context as source syntax"))
              pure Nothing
            (Nothing, Just (headerBinders, headerContext, surfaceHead)) -> do
              items <- generateItems gen
              let polyKinded = polyKindedBinders headerBinders
                  forallBinders = maybe headerBinders fst polyKinded
                  surfaceContext = headerContext <> maybe [] snd polyKinded
              pure $
                items <&> \generated ->
                  maybe id DeclSourceSpan (genSpan gen) $
                    DeclInstance
                      InstanceDecl
                        { instanceDeclPragmas = [],
                          instanceDeclWarning = Nothing,
                          instanceDeclForall = forallBinders,
                          instanceDeclContext = surfaceContext,
                          instanceDeclHead = surfaceHead,
                          instanceDeclItems = generated,
                          instanceDeclNoMethodError = Nothing,
                          instanceDeclTc = Nothing,
                          instanceDeclDerived =
                            Just
                              TcDerivedInstance
                                { -- An instance from a deriving clause, not from a
                                  -- standalone deriving declaration, gets the
                                  -- liberal coverage condition.
                                  tcDerivedByClause = not (tcDerivingStandalone plan),
                                  tcDerivedCoercedPlan = coercedPlan
                                }
                        }
  where
    -- Both strategies that coerce another instance need the plan again when
    -- the generated header is checked, to prove the casts of its methods.
    coercedPlan =
      case tcDerivingStrategy plan of
        TcDerivingNewtype -> Just plan
        TcDerivingVia {} -> Just plan
        _ -> Nothing
    gen =
      Gen
        { genSpan = tcDerivingSourceSpan plan,
          genKinds = kinds,
          genReferences = references,
          genPrimPackage = primPackage,
          genUnliftedFields = unlifted,
          genTables = tables,
          genPlan = plan,
          genClassOrigin = fromMaybe origin (tcDerivingClassOrigin plan)
        }
    className = T.unpack (tcDerivingClassName plan)
    -- A derived Generic instance of a poly-kinded datatype binds the kind
    -- variables of the datatype, as its Rep equation does. A derived Data
    -- instance binds them as well, and asks Typeable of each, as GHC does:
    -- @Typeable (Unit f)@ for @f :: k -> Type@ needs @Typeable k@.
    -- A standalone declaration keeps the header that the user wrote, as
    -- in GHC. Its context can name the kinds with its own variables.
    polyKindedBinders headerBinders = do
      guard (null headerBinders)
      guard (not (isStandalone sourceDecl))
      dataType <- tcDerivingDataType plan
      guard (not (null (datatypeKindVariables dataType)))
      case stockClassMethodsOf (tcDerivingClassName plan) of
        Just StockGenericMethods -> (,[]) <$> genericKindBinders gen dataType
        Just StockGeneric1Methods -> (,[]) <$> genericKindBinders gen dataType
        Just StockDataMethods
          | TcDerivingExplicitContext context <- tcDerivingContext plan,
            typeableTyCon : _ <- [classTyCon | ClassPred classTyCon _ <- context, tyConName classTyCon == "Typeable"] -> do
              binders <- genericKindBinders gen dataType
              let kindContext =
                    [ TApp (TCon (tyConNameSyntax (genSpan gen) typeableTyCon) Unpromoted) (TVar (mkUnqualifiedName NameVarId name))
                    | name <- nub (map tvName (datatypeKindVariables dataType))
                    ]
              pure (binders, kindContext)
        _ -> Nothing
    isStandalone declaration =
      case declaration of
        DeclStandaloneDeriving {} -> True
        _ -> False
    datatypeDescription = maybe "datatype" (("datatype " <>) . T.unpack . dtiName) (tcDerivingDataType plan)
    mechanism =
      case tcDerivingStrategy plan of
        TcDerivingStock -> "stock " <> className <> " deriving"
        TcDerivingNewtype -> "newtype " <> className <> " deriving"
        TcDerivingAnyclass -> "anyclass " <> className <> " deriving"
        TcDerivingVia {} -> "via " <> className <> " deriving"
    supportedStrategy =
      case tcDerivingStrategy plan of
        TcDerivingAnyclass -> Right ()
        TcDerivingNewtype -> Right ()
        TcDerivingStock
          -- The class must be the one the configuration names, package
          -- included. A user class that repeats a core-library module name
          -- reaches here after the strategy check reported it, and the
          -- generator must not write method bodies for it.
          | not (isGeneratedStockClass references (tcDerivingClassName plan) (tcDerivingClassOrigin plan)) ->
              Left ("stock deriving of " <> className <> " is not available for a class outside the core libraries")
          -- A representation names the datatype applied to its arguments,
          -- and the kind arguments of a poly-kinded head are not among
          -- them. The instance and its equation bind the kind variables
          -- explicitly ('genericKindBinders'). A datatype whose parameter
          -- kinds have no source syntax gets no instance.
          | stockClassMethodsOf (tcDerivingClassName plan) `elem` [Just StockGenericMethods, Just StockGeneric1Methods],
            Just dataType <- tcDerivingDataType plan,
            not (null (datatypeKindVariables dataType)),
            isNothing (genericKindBinders gen dataType) ->
              Left ("stock deriving of " <> className <> " is not supported for the poly-kinded " <> datatypeDescription <> "; no instance is generated")
          | generatesStockMethods (tcDerivingClassName plan) -> Right ()
          | otherwise -> Left ("stock deriving of " <> className <> " is not supported yet; no instance is generated")
        TcDerivingVia {} -> Right ()
    -- A standalone declaration keeps the syntax the user wrote. An attached
    -- clause renders its checked head and inferred context.
    instanceHeader context =
      case sourceDecl of
        DeclStandaloneDeriving derivingDecl -> do
          binders <- standaloneViaBinders plan
          -- A wildcard context has no syntax of its own. The inferred
          -- context of the plan replaces it.
          let written = standaloneDerivingContext derivingDecl
              surfaceContext
                | isWildcardContext written = mapM (surfacePred (genSpan gen)) context
                | otherwise = Just written
          pure (surfaceContext <&> \headerContext -> (fromMaybe (standaloneDerivingForall derivingDecl) binders, headerContext, standaloneDerivingHead derivingDecl))
        _ -> do
          kindBinders <- openKindBinders plan context
          writtenKinds <- familyArgumentKinds plan
          pure $ do
            surfaceContext <- mapM (surfacePred (genSpan gen)) context
            headArguments <- mapM (surfaceHeadType (genSpan gen) writtenKinds) (tcDerivingHeadTypes plan)
            let (forallBinders, kindContext) = kindBinders
            pure (forallBinders, surfaceContext <> kindContext, foldl TApp (TCon (tyConNameSyntax (genSpan gen) (tcDerivingClassTyCon plan)) Unpromoted) headArguments)

-- | The method equations of a plan, or 'Nothing' after reporting why the
-- datatype cannot be derived.
generateItems :: Gen -> TcM (Maybe [InstanceDeclItem])
generateItems gen =
  case tcDerivingStrategy plan of
    TcDerivingAnyclass -> pure (Just [])
    TcDerivingNewtype ->
      case newtypeRepresentation plan of
        Left message -> failWith message
        Right representation -> associatedItems gen representation
    TcDerivingStock ->
      case (stockFieldTypes plan, tcDerivingDataType plan) of
        (Left message, _) -> failWith message
        (Right fieldTypes, Just dataType) ->
          let constructors = dtiConstructors dataType
           in case stockClassMethodsOf (tcDerivingClassName plan) of
                Just StockEqMethods -> Just <$> maybe (eqItems gen (zip constructors fieldTypes)) (eqTableItems gen) (tableConstructors gen derivingTablesCompare (zip constructors fieldTypes))
                Just StockOrdMethods -> Just <$> maybe (ordItems gen (zip constructors fieldTypes)) (ordTableItems gen) (tableConstructors gen derivingTablesCompare (zip constructors fieldTypes))
                Just StockShowMethods -> Just <$> maybe (showItems gen (zip constructors fieldTypes)) (showTableItems gen) (tableConstructors gen derivingTablesShow (zip constructors fieldTypes))
                Just StockReadMethods -> Just <$> readItems gen constructors
                Just StockBoundedMethods -> boundedItems gen constructors
                Just StockEnumMethods -> enumItems gen constructors
                Just StockIxMethods -> ixItems gen constructors
                Just StockLiftMethods -> Just <$> liftItems gen constructors
                Just StockFunctorMethods -> functorialItems gen functorItems constructors
                Just StockFoldableMethods -> functorialItems gen foldableItems constructors
                Just StockTraversableMethods -> functorialItems gen traversableItems constructors
                Just StockGenericMethods -> genericItems gen GenericMode dataType
                Just StockGeneric1Methods -> genericItems gen Generic1Mode dataType
                Just StockDataMethods -> dataItems gen dataType
                Nothing -> failWith ("stock deriving of " <> T.unpack (tcDerivingClassName plan) <> " is not supported yet")
        (Right _, Nothing) -> failWith "stock deriving requires checked datatype metadata"
    TcDerivingVia viaType -> associatedItems gen viaType
  where
    plan = genPlan gen
    failWith message = do
      emitError (genSpan gen) (OtherError message)
      pure Nothing

-- | The first library reference the plan needs that the type environment
-- does not know, as a description for the error message.
referencesAvailable :: Gen -> TcM (Maybe String)
referencesAvailable gen = do
  present <- forM needed $ \reference -> do
    let (package, moduleName, name) = referenceIdentityOf gen reference
    binder <- lookupTermKey (GlobalTerm package moduleName name)
    pure (reference, binder)
  pure (listToMaybe [describe reference | (reference, Nothing) <- present])
  where
    references = genReferences gen
    -- Only a stock body mentions a library name that is not a method of
    -- the class being derived; the coercing strategies mention none.
    needed =
      case tcDerivingStrategy (genPlan gen) of
        TcDerivingStock ->
          [ select references
          | Just stockClass <- [lookupStockClass (tcDerivingClassName (genPlan gen))],
            select <- stockClassReferences stockClass
          ]
            <> [ select (derivingTables references)
               | genTables gen /= noDerivingTables,
                 stockClassMethodsOf (tcDerivingClassName (genPlan gen)) `elem` [Just StockEqMethods, Just StockOrdMethods, Just StockShowMethods],
                 select <- tableReferenceList,
                 referenceNamespace (select (derivingTables references)) == ResolutionNamespaceTerm
               ]
        _ -> []
    describe reference = T.unpack (referenceModule reference <> "." <> referenceName reference)
    listToMaybe candidates =
      case candidates of
        [] -> Nothing
        candidate : _ -> Just candidate

-- * Newtype

-- | Forward associated equations to the representation type.
associatedItems :: Gen -> TcType -> TcM (Maybe [InstanceDeclItem])
associatedItems gen representation = do
  info <- lookupClass (tcDerivingClassTyCon plan)
  case info of
    Nothing -> pure Nothing
    Just classInfo -> sequence <$> mapM familyItem (ciAssociatedTypes classInfo)
  where
    plan = genPlan gen
    heads = tcDerivingHeadTypes plan
    targetPosition = length heads - 1
    familyItem associated
      | Just targetPosition `notElem` atiClassParams associated = reject
      | otherwise =
          case (familyArguments heads, familyArguments (init heads <> [representation])) of
            (Just lhsArguments, Just rhsArguments) ->
              pure (Just (InstanceItemTypeFamilyInst (TypeFamilyInst [] TypeHeadPrefix (familyType lhsArguments) (familyType rhsArguments) Nothing)))
            _ -> reject
      where
        -- A family parameter that is not a class parameter, as the @a@ of
        -- @type StM m a@, is a fresh variable on both sides of the equation.
        familyArguments classArguments =
          sequence
            [ maybe (Just (TVar (mkUnqualifiedName NameVarId name))) (surfaceType (genSpan gen) . (classArguments !!)) position
            | (position, name) <- zip (atiClassParams associated) extraNames
            ]
        familyType = foldl TApp (TCon (tyConNameSyntax (genSpan gen) (atiTyCon associated)) Unpromoted)
        usedNames = map tvName (concatMap typeTyVars (representation : heads))
        extraNames = filter (`notElem` usedNames) ["t" <> T.pack (show index) | index <- [0 :: Int ..]]
        reject = do
          emitError (genSpan gen) (OtherError "newtype deriving requires supported associated type parameters")
          pure Nothing
