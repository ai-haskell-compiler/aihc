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

import Aihc.Resolve (Identifier (..), OperatorFixity (..), PackageId (..), ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Annotations
  ( TcDerivedInstance (..),
    TcDerivingContext (..),
    TcDerivingPlan (..),
    TcDerivingStrategy (..),
  )
import Aihc.Tc.Deriving.Context (GenericField (..), UnliftedFieldType, declDerivingPlans, functorialFieldUses, generic1FieldShapes, newtypeRepresentation, stockFieldTypes, typeTyVars, unliftedFieldReferences)
import Aihc.Tc.Deriving.Functorial (FieldUse (..))
import Aihc.Tc.Deriving.References
import Aihc.Tc.Deriving.StockClass (StockClass (..), StockMethods (..), StockObligations (..), generatesStockMethods, lookupStockClass, stockClassMethodsOf, stockClassObligationsOf)
import Aihc.Tc.Deriving.Strategy (isGeneratedStockClass)
import Aihc.Tc.Env (AssociatedTypeInfo (..), ClassInfo (..), DataConFieldInfo (..), DataConFieldUnpack (..), DataConInfo (..), DataConSourceForm (..), DataTypeInfo (..), TyConFlavor (..), TyConInfo (..), repHasUnpack)
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Kind (isWildcardContext, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( noSourceSpan, SourceSpan,
    ArrowKind (..),
    BuiltinCon (..),
    CaseAlt (..),
    Decl (..),
    Expr (..),
    FixityAssoc (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Literal (..),
    LiteralMatch (..),
    LiteralSyntax (..),
    Match (..),
    MatchHeadForm (..),
    Module (..),
    Name (..),
    NameType (..),
    NumericType (..),
    Pattern (..),
    ResolutionResult (..),
    Rhs (..),
    SourceSpan,
    StandaloneDerivingDecl (..),
    TupleFlavor (..),
    TyVarBSpecificity (..),
    TyVarBVisibility (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyInst (..),
    TypeHeadForm (..),
    TypeLiteral (..),
    TypePromotion (..),
    UnqualifiedName (..),
    ValueDecl (..),
    mkUnqualifiedName,
    qualifyName,
  )
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Types
import Control.Monad (foldM, forM, guard, zipWithM)
import Data.Char (isAscii)
import Data.Foldable (find, foldrM)
import Data.Functor ((<&>))
import Data.List (nub)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The instance declarations for every deriving plan of a module. A plan
-- whose context is unresolved has already reported its error; a plan for a
-- strategy or class the generator does not support reports a warning and
-- produces no instance.
-- | The instance declarations of the selected deriving plans of a module.
generateDerivedInstances :: (TcDerivingPlan -> Bool) -> TcModuleIdentity -> Module -> TcM [Decl]
generateDerivedInstances selected origin modu = do
  references <- getDerivingReferences
  primPackage <- getPrimPackage
  unlifted <- unliftedFieldReferences
  tables <- isDerivingTablesEnabled
  concat <$> mapM (declDerivedInstances tables selected references primPackage unlifted origin) (moduleDecls modu)

declDerivedInstances :: Bool -> (TcDerivingPlan -> Bool) -> DerivingReferences -> PackageId -> [(UnliftedFieldType, UnliftedFieldReferences)] -> TcModuleIdentity -> Decl -> TcM [Decl]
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

-- | The generation context of one plan.
data Gen = Gen
  { genSpan :: !(Maybe SourceSpan),
    genKinds :: !TcKinds,
    genReferences :: !DerivingReferences,
    -- | The primitive package, which most references come from.
    genPrimPackage :: !PackageId,
    -- | The unlifted field types that a derived @Eq@ or @Ord@ compares
    -- with primitive operators, by identity.
    genUnliftedFields :: ![(UnliftedFieldType, UnliftedFieldReferences)],
    -- | Whether an instance can be a table. See 'tableConstructors'.
    genTables :: !Bool,
    genPlan :: !TcDerivingPlan,
    -- | Package and module of the class, where its methods live, and where
    -- a reference of the class package comes from.
    genClassOrigin :: !TcModuleIdentity
  }

generatePlan :: Bool -> TcKinds -> DerivingReferences -> PackageId -> [(UnliftedFieldType, UnliftedFieldReferences)] -> TcModuleIdentity -> Decl -> TcDerivingPlan -> TcM (Maybe Decl)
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

-- | The explicit binders and the extra context of a derived instance whose
-- context asks @Typeable@ of a parameter with an open kind.
--
-- The instance checker reads the rendered header again and generalizes
-- each open kind to a kind variable @k@. The representation of a type at
-- that parameter then needs @Typeable k@ too, and the header can only name
-- @k@ if it binds it. Thus the header becomes
-- @forall k a (b :: k). (Typeable b, Typeable k, ...) => ...@, which is
-- the context GHC infers. An open kind can also be a part of a kind, as
-- the @k1@ in @g :: k1 -> Type@ of @newtype Flip g a f = Flip (g (f a))@.
-- Each parameter with an open part gets its kind, and each open part in
-- the kind of a @Typeable@ parameter gets @Typeable@. A header without
-- such a parameter stays as it was, without binders.
openKindBinders :: TcDerivingPlan -> [Pred] -> TcM ([TyVarBinder], [Type])
openKindBinders plan context = do
  kinds <- mapM (\tyVar -> (,) tyVar <$> zonkKind (tvKind tyVar)) (tcDerivingTyVars plan)
  let kindOf tyVar = lookup tyVar kinds
      typeableParameters =
        [ (classTyCon, kind)
        | ClassPred classTyCon [TcTyVar tyVar] <- context,
          tyConName classTyCon == "Typeable",
          Just kind <- [kindOf tyVar],
          not (null (kindMetas kind))
        ]
      openUniques = nub (concatMap (kindMetas . snd) kinds)
      usedNames = map (tvName . fst) kinds
      kindNames = zip openUniques (filter (`notElem` usedNames) [T.pack ("k" <> show index) | index <- [0 :: Int ..]])
      kindVariable unique = TVar . mkUnqualifiedName NameVarId <$> lookup unique kindNames
      binder name kind = TyVarBinder noSourceSpan name kind TyVarBSpecified TyVarBVisible
      parameterKind kind
        | null (kindMetas kind) = Nothing
        | otherwise = openSurfaceKind kindNames kind
  pure $
    if null typeableParameters
      then ([], [])
      else
        ( [binder name Nothing | (_, name) <- kindNames]
            <> [binder (tvName tyVar) (parameterKind kind) | (tyVar, kind) <- kinds],
          nub
            [ TApp (TCon (tyConNameSyntax (tcDerivingSourceSpan plan) classTyCon) Unpromoted) kindType
            | (classTyCon, kind) <- typeableParameters,
              unique <- nub (kindMetas kind),
              Just kindType <- [kindVariable unique]
            ]
        )

-- | The binders of a standalone deriving via header, with the kinds of the
-- plan.
--
-- The instance checker reads the header that the user wrote again, but
-- not the via type. The via type can fix a kind of the head, as the @m ::
-- Type -> Type@ of @deriving via WrappedFunctor (ContT r (m :: Type ->
-- Type)) instance Inply (ContT r m)@. Without the via type, the checker
-- generalizes @m@ to @k -> Type@, and the head does not agree with the via
-- type. Thus the header binds each parameter with its kind in the plan.
-- A kind variable of the plan gets a binder first, with a name that no
-- parameter has. A kind without source syntax keeps the header as the user
-- wrote it.
standaloneViaBinders :: TcDerivingPlan -> TcM (Maybe [TyVarBinder])
standaloneViaBinders plan =
  case tcDerivingStrategy plan of
    TcDerivingVia {} -> do
      kinds <- mapM (zonkKind . tvKind) parameters
      let parameterUniques = map tvUnique parameters
          kindVariables = nubByUnique [variable | kind <- kinds, variable <- typeTyVars kind, tvUnique variable `notElem` parameterUniques]
          freshNames = filter (`notElem` map tvName parameters) [T.pack ("k" <> show index) | index <- [0 :: Int ..]]
          renamed = zipWith (\variable name -> mkTyVarId name (tvUnique variable) (tvKind variable)) kindVariables freshNames
          renaming = Map.fromList [(tvUnique variable, TcTyVar variable) | variable <- renamed]
          binder name kind = TyVarBinder noSourceSpan name kind TyVarBSpecified TyVarBVisible
      pure $ do
        guard (all (null . kindMetas) kinds)
        kindTypes <- mapM (surfaceType Nothing . applySubst renaming) kinds
        pure ([binder (tvName variable) Nothing | variable <- renamed] <> zipWith (\parameter kind -> binder (tvName parameter) (Just kind)) parameters kindTypes)
    _ -> pure Nothing
  where
    parameters = tcDerivingTyVars plan
    nubByUnique = foldr (\variable rest -> variable : filter ((/= tvUnique variable) . tvUnique) rest) []

-- | The kinds that the header of a derived data family instance must write
-- on its parameters.
--
-- The instance checker reads the rendered header again and infers the kind
-- of each parameter from the family. A family is more general than its
-- instance, as @Adaptation (t :: k)@ for the instance
-- @Adaptation (t :: Mode)@. Without the kind, the instance checker
-- generalizes @t@ to a new kind, and the derived instance does not agree
-- with the axioms of the family instance. Thus each parameter that is an
-- argument of the family gets its kind, if the kind has no meta variables.
familyArgumentKinds :: TcDerivingPlan -> TcM [(TyVarId, TcType)]
familyArgumentKinds plan =
  case reverse (tcDerivingHeadTypes plan) of
    TcTyCon family arguments : _ -> do
      familyInfo <- lookupTyConByIdentity family
      case tciFlavor <$> familyInfo of
        Just DataFamilyTyCon ->
          catMaybes
            <$> sequence
              [ do
                  kind <- zonkKind (tvKind tyVar)
                  pure (if null (kindMetas kind) then Just (tyVar, kind) else Nothing)
              | TcTyVar tyVar <- arguments,
                tyVar `elem` tcDerivingTyVars plan
              ]
        _ -> pure []
    _ -> pure []

-- | A head type as source syntax. Each family argument that
-- 'familyArgumentKinds' names gets its kind.
surfaceHeadType :: Maybe SourceSpan -> [(TyVarId, TcType)] -> TcType -> Maybe Type
surfaceHeadType sp writtenKinds ty =
  case ty of
    TcTyCon tyCon arguments
      | not (null writtenKinds),
        tyConNamespace tyCon == ResolutionNamespaceType ->
          foldl TApp (TCon (tyConNameSyntax sp tyCon) Unpromoted) <$> mapM argument arguments
    _ -> surfaceType sp ty
  where
    argument (TcTyVar tyVar)
      | Just kind <- lookup tyVar writtenKinds =
          TKindSig (TVar (mkUnqualifiedName NameVarId (tvName tyVar))) <$> surfaceType sp kind
    argument other = surfaceType sp other

-- | The meta variables of a kind, in the order of their first occurrence.
kindMetas :: TcType -> [Unique]
kindMetas kind =
  nub $ case kind of
    TcMetaTv unique -> [unique]
    TcKindedTyCon _ arguments -> concatMap kindMetas arguments
    TcTyConApp _ kindArguments arguments -> concatMap kindMetas kindArguments <> concatMap kindMetas arguments
    TcFunTy argument result -> kindMetas argument <> kindMetas result
    TcAppTy function argument -> kindMetas function <> kindMetas argument
    _ -> []

-- | A kind as source syntax, with a name for each of its meta variables.
openSurfaceKind :: [(Unique, Text)] -> TcType -> Maybe Type
openSurfaceKind names kind =
  case kind of
    TcMetaTv unique -> TVar . mkUnqualifiedName NameVarId <$> lookup unique names
    TcFunTy argument result -> TFun ArrowUnrestricted <$> openSurfaceKind names argument <*> openSurfaceKind names result
    TcAppTy function argument -> TApp <$> openSurfaceKind names function <*> openSurfaceKind names argument
    TcTyCon tyCon arguments
      | not (all (null . kindMetas) arguments) ->
          foldl TApp (TCon (tyConNameSyntax Nothing tyCon) Unpromoted) <$> mapM (openSurfaceKind names) arguments
    _ -> surfaceType Nothing kind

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
                Just StockEqMethods -> Just <$> maybe (eqItems gen (zip constructors fieldTypes)) (eqTableItems gen) (tableConstructors gen (zip constructors fieldTypes))
                Just StockOrdMethods -> Just <$> maybe (ordItems gen (zip constructors fieldTypes)) (ordTableItems gen) (tableConstructors gen (zip constructors fieldTypes))
                Just StockShowMethods -> Just <$> maybe (showItems gen (zip constructors fieldTypes)) (showTableItems gen) (tableConstructors gen (zip constructors fieldTypes))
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
               | genTables gen,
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

-- * Tables

-- | The constructors of a datatype with the types of their fields as source
-- syntax, if the instance can use "GHC.Prim.Deriving".
--
-- The library functions read a field by its position. Thus each field is
-- one boxed word of the constructor, and a constructor has no evidence.
tableConstructors :: Gen -> [(DataConInfo, [TcType])] -> Maybe [(DataConInfo, [Type])]
tableConstructors gen constructors = do
  guard (genTables gen)
  guard (not (null constructors))
  dataType <- tcDerivingDataType (genPlan gen)
  guard (dtiFlavor dataType /= NewtypeTyCon)
  forM constructors $ \(constructor, fieldTypes) -> do
    guard (null (dciExTyVars constructor) && null (dciTheta constructor))
    guard (not (any (repHasUnpack . dcfiRep) (dciFields constructor)))
    -- A primitive string literal holds bytes, thus the names are ASCII.
    guard (T.all isAscii (T.concat (dciName constructor : mapMaybe dcfiLabel (dciFields constructor))))
    surfaceTypes <- forM fieldTypes $ \fieldType -> do
      guard (isNothing (unliftedFieldOperators gen fieldType))
      guard (not (losesKindArguments fieldType))
      surfaceType (genSpan gen) fieldType
    pure (constructor, surfaceTypes)

-- | Whether a type has a kind argument, which its source syntax loses.
-- 'surfaceType' writes the type @W ('M \@Bool b)@ of a field as @W ('M b)@,
-- and the check of the generated method then finds a different kind. The
-- methods without a table get the type from the pattern, thus they do not
-- write it.
losesKindArguments :: TcType -> Bool
losesKindArguments ty =
  case ty of
    -- The first element gives the kind of the empty list at the end.
    TcTyConApp cons _ [element, TcKindedTyCon nil _]
      | isWiredData cons ":", isWiredData nil "[]" -> losesKindArguments element
    TcKindedTyCon {} -> True
    TcTyConApp _ kindArguments arguments -> not (null kindArguments) || any losesKindArguments arguments
    TcAppTy function argument -> losesKindArguments function || losesKindArguments argument
    TcFunTy argument result -> losesKindArguments argument || losesKindArguments result
    _ -> False
  where
    isWiredData tyCon name =
      tyConName tyCon == name
        && tyConNamespace tyCon == ResolutionNamespaceTerm
        && not (tyConKeepsKindArguments tyCon)

-- | Whether all uses of the instance share one table. An instance with a
-- context makes a value again for each dictionary of the context.
sharesTable :: Gen -> Bool
sharesTable gen =
  case tcDerivingContext (genPlan gen) of
    TcDerivingExplicitContext [] -> True
    _ -> False

-- | A name of "GHC.Prim.Deriving", applied to arguments.
tableApp :: Gen -> (TableReferences -> DerivingReference) -> [Expr] -> Expr
tableApp gen select = applyN gen (referenceExpr gen (select . derivingTables))

-- | A binary search tree of the entries, which are in the order of their
-- keys.
tableTree :: Expr -> (entry -> Expr -> Expr -> Expr) -> [entry] -> Expr
tableTree empty branch = go
  where
    go entries =
      case splitAt (length entries `div` 2) entries of
        (lower, entry : higher) -> branch entry (go lower) (go higher)
        _ -> empty

-- | A function from the constructor index. The last expression is the
-- result for each index without an entry.
indexFunction :: Gen -> [(Integer, Expr)] -> Maybe Expr -> TcM Expr
indexFunction gen entries other = do
  index <- freshLocal gen "i"
  let alternatives =
        case (other, reverse entries) of
          (Nothing, (_, final) : earlier) -> map literal (reverse earlier) <> [(atPattern gen PWildcard, final)]
          _ -> map literal entries <> [(atPattern gen PWildcard, result) | Just result <- [other]]
      literal (key, result) = (intHashPattern gen key, result)
  pure (lambda gen index (caseOf gen (localExpr gen index) alternatives))

-- | The names of "GHC.Prim.Deriving" that a derived @Eq@ or @Ord@ uses.
data FieldTable = FieldTable
  { fieldTableNone :: TableReferences -> DerivingReference,
    fieldTableNode :: TableReferences -> DerivingReference,
    fieldTableEnd :: TableReferences -> DerivingReference,
    fieldTableField :: TableReferences -> DerivingReference,
    fieldTableByIndex :: TableReferences -> DerivingReference,
    fieldTableByTable :: TableReferences -> DerivingReference,
    fieldTableByFields :: TableReferences -> DerivingReference
  }

-- | The method of a derived @Eq@ or @Ord@. The entries are the constructors
-- with fields.
fieldTableMethod :: Gen -> FieldTable -> [(DataConInfo, [Type])] -> TcM Expr
fieldTableMethod gen names constructors
  | null entries = pure (tableApp gen (fieldTableByIndex names) [])
  | sharesTable gen = pure (tableApp gen (fieldTableByTable names) [tableTree (tableApp gen (fieldTableNone names) []) branch entries])
  | otherwise = do
      function <- indexFunction gen entries (if length entries == length constructors then Nothing else Just end)
      pure (tableApp gen (fieldTableByFields names) [function])
  where
    entries = [(index, foldr fieldEntry end fieldTypes) | (index, (_, fieldTypes)) <- zip [0 ..] constructors, not (null fieldTypes)]
    end = tableApp gen (fieldTableEnd names) []
    branch (index, fields) lower higher = tableApp gen (fieldTableNode names) [intHashLiteral gen index, fields, lower, higher]
    fieldEntry fieldType rest = applyN gen (at gen (ETypeApp (tableApp gen (fieldTableField names) []) fieldType)) [rest]

eqTableItems :: Gen -> [(DataConInfo, [Type])] -> TcM [InstanceDeclItem]
eqTableItems gen constructors = do
  body <- fieldTableMethod gen (FieldTable tableEqNone tableEqConstructor tableEqEnd tableEqField tableEqByIndex tableEqByTable tableEqByFields) constructors
  pure [methodBind gen "==" [simpleMatch gen [] body]]

ordTableItems :: Gen -> [(DataConInfo, [Type])] -> TcM [InstanceDeclItem]
ordTableItems gen constructors = do
  body <- fieldTableMethod gen (FieldTable tableOrdNone tableOrdConstructor tableOrdEnd tableOrdField tableCompareByIndex tableCompareByTable tableCompareByFields) constructors
  pure [methodBind gen "compare" [simpleMatch gen [] body]]

showTableItems :: Gen -> [(DataConInfo, [Type])] -> TcM [InstanceDeclItem]
showTableItems gen constructors = do
  body <-
    if sharesTable gen
      then pure (tableApp gen tableShowsPrecByTable [tableTree (tableApp gen tableShowNone []) branch entries])
      else (\function -> tableApp gen tableShowsPrecByOutput [function]) <$> indexFunction gen [(index, output entry) | (index, entry) <- entries] Nothing
  pure [methodBind gen "showsPrec" [simpleMatch gen [] body]]
  where
    entries = zip [0 ..] constructors
    output (constructor, fieldTypes)
      | null fieldTypes = tableApp gen tableShowOnlyName [text (prefixConstructorText constructor)]
      | otherwise = tableApp gen tableShowOutput (constructorOutput constructor fieldTypes)
    branch (index, (constructor, fieldTypes)) lower higher
      | null fieldTypes = tableApp gen tableShowName [intHashLiteral gen index, text (prefixConstructorText constructor), lower, higher]
      | otherwise = tableApp gen tableShowConstructor ([intHashLiteral gen index] <> constructorOutput constructor fieldTypes <> [lower, higher])
    constructorOutput constructor fieldTypes =
      let (precedence, parts) = showParts constructor fieldTypes
       in [intHashLiteral gen precedence, foldr piece (tableApp gen tableShowEnd []) parts]
    piece part rest =
      case part of
        Left value -> tableApp gen tableShowText [text value, rest]
        Right (precedence, fieldType) -> applyN gen (at gen (ETypeApp (tableApp gen tableShowField []) fieldType)) [intHashLiteral gen precedence, rest]
    text value = at gen (EStringHash Nothing (referenceSyntax gen (tableAddr . derivingTables)) value (T.pack (show (T.unpack value)) <> "#"))

-- * Eq

-- | The equality equations. A lifted field compares with @(==)@ of its
-- instance; an unlifted field has no instance and compares with the
-- primitive operator of its type, as GHC does.
--
-- An enumeration with many constructors compares the constructor indices,
-- as GHC does. One equation for each constructor would make the code
-- linear in the number of constructors. The threshold is the one of
-- 'ordItems'.
eqItems :: Gen -> [(DataConInfo, [TcType])] -> TcM [InstanceDeclItem]
eqItems gen constructors
  -- An empty datatype has no value to compare. As in GHC, @(==)@ is
  -- 'True' and does not force its arguments.
  | null constructors =
      pure [methodBind gen "==" [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard] (referenceExpr gen derivingTrue)]]
  | length constructors >= 4,
    all (null . dciFields . fst) constructors = do
      left <- freshLocal gen "x"
      right <- freshLocal gen "y"
      leftIndex <- freshLocal gen "i"
      rightIndex <- freshLocal gen "j"
      let less first second = applyN gen (referenceExpr gen derivingIntLess) [localExpr gen first, localExpr gen second]
          bindIndex index value inner =
            caseOf gen (applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value]) [(atPattern gen (PVar index), inner)]
          false = (atPattern gen PWildcard, referenceExpr gen derivingFalse)
          body =
            bindIndex leftIndex left $
              bindIndex rightIndex right $
                caseOf
                  gen
                  (less leftIndex rightIndex)
                  [ (intHashPattern gen 0, caseOf gen (less rightIndex leftIndex) [(intHashPattern gen 0, referenceExpr gen derivingTrue), false]),
                    false
                  ]
      pure [methodBind gen "==" [simpleMatch gen [atPattern gen (PVar left), atPattern gen (PVar right)] body]]
  | otherwise = do
      matches <- mapM constructorMatch constructors
      let fallback = [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard] (referenceExpr gen derivingFalse) | length constructors > 1]
      pure [methodBind gen "==" (matches <> fallback)]
  where
    constructorMatch (constructor, fieldTypes) = do
      lefts <- fieldLocals gen "a" constructor
      rights <- fieldLocals gen "b" constructor
      pure
        ( simpleMatch
            gen
            [constructorPattern gen constructor (map Just lefts), constructorPattern gen constructor (map Just rights)]
            (conjunction (zipWith3 fieldEquality lefts rights fieldTypes))
        )
    fieldEquality left right fieldType =
      case unliftedFieldOperators gen fieldType of
        Just operators -> primitiveTest gen (applyN gen (referenceExprOf gen (unliftedFieldEq operators)) [localExpr gen left, localExpr gen right])
        Nothing -> methodApp gen "==" [localExpr gen left, localExpr gen right]
    conjunction tests =
      case tests of
        [] -> referenceExpr gen derivingTrue
        [test] -> test
        test : rest ->
          caseOf
            gen
            test
            [ (referencePattern gen derivingTrue, conjunction rest),
              (referencePattern gen derivingFalse, referenceExpr gen derivingFalse)
            ]

-- | The primitive comparison operators of an unlifted field type, or
-- 'Nothing' for a field whose class instance compares it.
unliftedFieldOperators :: Gen -> TcType -> Maybe UnliftedFieldReferences
unliftedFieldOperators gen fieldType =
  case fieldType of
    TcTyCon tyCon [] ->
      snd <$> find ((== (tyConPackageId tyCon, tyConModuleName tyCon, tyConName tyCon)) . fst) (genUnliftedFields gen)
    _ -> Nothing

-- | The 'Bool' of a primitive comparison, whose @Int#@ result is @0#@ for
-- false and any other value for true.
primitiveTest :: Gen -> Expr -> Expr
primitiveTest gen test =
  caseOf
    gen
    test
    [ (intHashPattern gen 0, referenceExpr gen derivingFalse),
      (atPattern gen PWildcard, referenceExpr gen derivingTrue)
    ]

-- * Ord

-- | The @compare@ equations. A lifted field compares with @compare@ of its
-- instance; an unlifted field compares with the less-than and equality
-- operators of its type, as GHC does.
--
-- A datatype with many constructors compares the constructor indices of two
-- different constructors, as GHC does. A case with one alternative for each
-- earlier constructor would make the code quadratic in the number of
-- constructors. An enumeration only compares the indices.
ordItems :: Gen -> [(DataConInfo, [TcType])] -> TcM [InstanceDeclItem]
ordItems gen constructors =
  case constructors of
    -- An empty datatype has no value to compare. As in GHC, @compare@ is
    -- 'EQ' and does not force its arguments.
    [] ->
      pure [methodBind gen "compare" [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard] (referenceExpr gen derivingEQ)]]
    [(constructor, fieldTypes)] -> do
      lefts <- fieldLocals gen "a" constructor
      rights <- fieldLocals gen "b" constructor
      pure
        [ methodBind
            gen
            "compare"
            [simpleMatch gen [constructorPattern gen constructor (map Just lefts), constructorPattern gen constructor (map Just rights)] (compareFields (zip3 lefts rights fieldTypes))]
        ]
    _
      | useIndices,
        all (null . dciFields . fst) constructors -> do
          left <- freshLocal gen "x"
          right <- freshLocal gen "y"
          leftIndex <- freshLocal gen "i"
          rightIndex <- freshLocal gen "j"
          let less first second = applyN gen (referenceExpr gen derivingIntLess) [localExpr gen first, localExpr gen second]
              body =
                bindIndex leftIndex left $
                  bindIndex rightIndex right $
                    caseOf
                      gen
                      (less leftIndex rightIndex)
                      [ (intHashPattern gen 0, caseOf gen (less rightIndex leftIndex) [(intHashPattern gen 0, referenceExpr gen derivingEQ), (atPattern gen PWildcard, referenceExpr gen derivingGT)]),
                        (atPattern gen PWildcard, referenceExpr gen derivingLT)
                      ]
          pure [methodBind gen "compare" [simpleMatch gen [atPattern gen (PVar left), atPattern gen (PVar right)] body]]
    _ -> do
      left <- freshLocal gen "x"
      right <- freshLocal gen "y"
      alternatives <- mapM (outerAlternative right) (zip [0 :: Int ..] constructors)
      pure [methodBind gen "compare" [simpleMatch gen [atPattern gen (PVar left), atPattern gen (PVar right)] (caseOf gen (localExpr gen left) alternatives)]]
  where
    lastIndex = length constructors - 1
    -- The threshold is the one at which a case selects its alternative from
    -- the constructor index.
    useIndices = length constructors >= 4
    constructorIndex value = applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value]
    bindIndex index value body = caseOf gen (constructorIndex value) [(atPattern gen (PVar index), body)]
    -- The constructors before this one compare greater, the same
    -- constructor compares its fields, and every later one compares less.
    outerAlternative right (index, (constructor, fieldTypes)) = do
      lefts <- fieldLocals gen "a" constructor
      rights <- fieldLocals gen "b" constructor
      let earlier =
            [ (constructorPattern gen other (map (const Nothing) (dciFields other)), referenceExpr gen derivingGT)
            | (other, _) <- take index constructors
            ]
          same = (constructorPattern gen constructor (map Just rights), compareFields (zip3 lefts rights fieldTypes))
          later = [(atPattern gen PWildcard, referenceExpr gen derivingLT) | index < lastIndex]
          -- The other constructor is earlier when its index is less.
          different =
            ( atPattern gen PWildcard,
              caseOf
                gen
                (applyN gen (referenceExpr gen derivingIntLess) [constructorIndex right, intHashLiteral gen (toInteger index)])
                [ (intHashPattern gen 0, referenceExpr gen derivingLT),
                  (atPattern gen PWildcard, referenceExpr gen derivingGT)
                ]
            )
          others
            | useIndices && index > 0 && index < lastIndex = [different]
            | otherwise = earlier <> later
      pure (constructorPattern gen constructor (map Just lefts), caseOf gen (localExpr gen right) (same : others))
    compareFields fields =
      case fields of
        [] -> referenceExpr gen derivingEQ
        [field] -> compareField field
        field : rest ->
          caseOf
            gen
            (compareField field)
            [ (referencePattern gen derivingLT, referenceExpr gen derivingLT),
              (referencePattern gen derivingGT, referenceExpr gen derivingGT),
              (referencePattern gen derivingEQ, compareFields rest)
            ]
    compareField (left, right, fieldType) =
      case unliftedFieldOperators gen fieldType of
        Just operators ->
          let operator select = applyN gen (referenceExprOf gen (select operators)) [localExpr gen left, localExpr gen right]
              orderingWhenNotLess =
                caseOf
                  gen
                  (operator unliftedFieldEq)
                  [ (intHashPattern gen 0, referenceExpr gen derivingGT),
                    (atPattern gen PWildcard, referenceExpr gen derivingEQ)
                  ]
           in caseOf
                gen
                (operator unliftedFieldLt)
                [ (intHashPattern gen 0, orderingWhenNotLess),
                  (atPattern gen PWildcard, referenceExpr gen derivingLT)
                ]
        Nothing -> methodApp gen "compare" [localExpr gen left, localExpr gen right]

-- * Show

showItems :: Gen -> [(DataConInfo, [TcType])] -> TcM [InstanceDeclItem]
showItems gen constructors
  -- An empty datatype has no constructor to match. As in GHC, @showsPrec@
  -- takes its argument apart with an empty case.
  | null constructors = do
      value <- freshLocal gen "x"
      pure [methodBind gen "showsPrec" [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar value)] (caseOf gen (localExpr gen value) [])]]
  | otherwise = do
      matches <- mapM constructorMatch constructors
      pure [methodBind gen "showsPrec" matches]
  where
    constructorMatch (constructor, fieldTypes)
      | null (dciFields constructor) = do
          body <- showStringExpr (prefixConstructorText constructor)
          pure (simpleMatch gen [atPattern gen PWildcard, constructorPattern gen constructor []] body)
      | otherwise = do
          precedence <- freshLocal gen "d"
          fields <- fieldLocals gen "a" constructor
          suffix <- freshLocal gen "s"
          rendering <- freshLocal gen "k"
          tail' <- freshLocal gen "t"
          let (parenPrecedence, parts) = showParts constructor (zip fields fieldTypes)
              pieces = map (either showStringPiece (uncurry showsPrecPiece)) parts
          rendered <- chainPieces pieces (localExpr gen tail')
          let -- @showParen (d >= p) k s@, with the rendering @k@ bound once
              -- so the pieces are not written out for both branches.
              body =
                lambda gen suffix $
                  applyN
                    gen
                    ( lambda gen rendering $
                        caseOf
                          gen
                          (applyN gen (referenceExpr gen derivingGreaterOrEqual) [localExpr gen precedence, intLiteral gen parenPrecedence])
                          [ (referencePattern gen derivingTrue, cons '(' (applyN gen (localExpr gen rendering) [cons ')' (localExpr gen suffix)])),
                            (referencePattern gen derivingFalse, applyN gen (localExpr gen rendering) [localExpr gen suffix])
                          ]
                    )
                    [lambda gen tail' rendered]
          pure (simpleMatch gen [atPattern gen (PVar precedence), constructorPattern gen constructor (map Just fields)] body)
    -- Apply each piece to the rest of the output, from the last piece to
    -- the first. The rest of the output is the lazy argument of a
    -- @showsPrec@ piece. If the rest is not a variable, a @let@ binds it
    -- before the piece uses it. The binding of each piece refers only to
    -- its field and to the binding of the next piece. Without the @let@,
    -- the argument of each @showsPrec@ is a thunk that contains all of
    -- the later fields, and the code of a record grows with the square of
    -- the number of fields.
    chainPieces pieces tailExpr = do
      (bindings, rendered, _) <- foldM addPiece ([], tailExpr, True) (reverse pieces)
      pure (foldr (\(name, value) body -> letExpr gen name value body) rendered bindings)
    addPiece (bindings, rest, restIsVariable) (lazyRest, piece)
      | lazyRest && not restIsVariable = do
          name <- freshLocal gen "r"
          pure (bindings <> [(name, rest)], piece (localExpr gen name), False)
      | otherwise = pure (bindings, piece rest, False)
    -- @showString text@ as a chain of list constructors, so the rendering
    -- needs nothing beyond the primitive package.
    showStringPiece text = (False, \rest -> showStringText text rest)
    showStringText text rest = foldr cons rest (T.unpack text)
    showsPrecPiece precedence (field, fieldType) = (True, showsPrecText precedence (field, fieldType))
    showsPrecText precedence (field, fieldType) rest =
      case unliftedFieldShow =<< unliftedFieldOperators gen fieldType of
        Just (boxConstructor, suffix) ->
          methodApp gen "showsPrec" [intLiteral gen 0, applyN gen (referenceExprOf gen boxConstructor) [localExpr gen field], showStringText suffix rest]
        Nothing -> methodApp gen "showsPrec" [intLiteral gen precedence, localExpr gen field, rest]
    showStringExpr text = do
      suffix <- freshLocal gen "s"
      pure (lambda gen suffix (showStringText text (localExpr gen suffix)))
    cons character rest = applyN gen (referenceExpr gen derivingCons) [at gen (EChar Nothing character (T.pack (show character))), rest]

-- | The precedence from which the output of a constructor with fields needs
-- parentheses, and the parts of the output: a text, or a field with the
-- precedence of its context.
showParts :: DataConInfo -> [field] -> (Integer, [Either Text (Integer, field)])
showParts constructor fields =
  case dciSourceForm constructor of
    RecordDataCon ->
      ( 11,
        Left (prefixConstructorText constructor <> " {")
          : concat
            [ [Left (separator <> fieldLabelText label <> " = "), Right (0, field)]
            | (index, (label, field)) <- zip [0 :: Int ..] (zip (map dcfiLabel (dciFields constructor)) fields),
              let separator = if index == 0 then "" else ", "
            ]
            <> [Left "}"]
      )
    InfixDataCon fixity
      | [left, right] <- fields ->
          -- The two fields have the same context, whatever the
          -- associativity is, as in the Haskell 2010 report.
          let context = toInteger (operatorFixityPrecedence fixity) + 1
           in ( context,
                [Right (context, left), Left (" " <> infixConstructorText constructor <> " "), Right (context, right)]
              )
    _ ->
      ( 11,
        Left (prefixConstructorText constructor <> " ") : List.intersperse (Left " ") [Right (11, field) | field <- fields]
      )

prefixConstructorText :: DataConInfo -> Text
prefixConstructorText constructor
  | isSymbolic (dciName constructor) = "(" <> dciName constructor <> ")"
  | otherwise = dciName constructor

infixConstructorText :: DataConInfo -> Text
infixConstructorText constructor
  | isSymbolic (dciName constructor) = dciName constructor
  | otherwise = "`" <> dciName constructor <> "`"

fieldLabelText :: Maybe Text -> Text
fieldLabelText label =
  case label of
    Just text
      | isSymbolic text -> "(" <> text <> ")"
      | otherwise -> text
    Nothing -> ""

-- * Read

-- | The @Read@ methods of a datatype, in the shape GHC derives: one
-- @readPrec@ alternative for each constructor, and the list methods that
-- break the mutual recursion of the class defaults.
readItems :: Gen -> [DataConInfo] -> TcM [InstanceDeclItem]
readItems gen constructors = do
  alternatives <- mapM constructorParser constructors
  let body =
        case alternatives of
          [] -> referenceExpr gen derivingReadFail
          first : rest -> foldl alternative first rest
  -- The class defaults give the other three methods. They do not call each
  -- other, so @readPrec@ alone is a complete instance.
  pure [methodBind gen "readPrec" [simpleMatch gen [] (applyN gen (referenceExpr gen derivingReadParens) [body])]]
  where
    alternative left right = applyN gen (referenceExpr gen derivingReadAlternative) [left, right]

    -- The parser of one constructor. A nullary constructor needs no
    -- precedence context, because it consumes one lexeme.
    constructorParser constructor
      | null (dciFields constructor) =
          pure (constructorStart constructor)
      | otherwise = do
          fields <- fieldLocals gen "a" constructor
          let (precedence, parser) = constructorBody constructor fields
          pure (atPrecedence precedence parser)

    -- The precedence context of the alternative, and the parser inside it.
    -- The parser reads the constructor and applies it to one field at a
    -- time. With a function for each field, each function would hold all of
    -- the fields before it, and the code of a record would grow with the
    -- square of the number of fields.
    constructorBody constructor fields =
      case dciSourceForm constructor of
        RecordDataCon ->
          ( 11,
            applyN gen (referenceExpr gen derivingReadRecordEnd) [foldl recordField (constructorStart constructor) (zip ("{" : repeat ",") (map dcfiLabel (dciFields constructor)))]
          )
        InfixDataCon fixity
          | [left, right] <- fields ->
              ( toInteger (operatorFixityPrecedence fixity),
                bindParse
                  stepReadPrec
                  left
                  ( thenParse
                      (expectInfixName constructor)
                      (bindParse stepReadPrec right (returnParse (applyN gen (constructorExpr gen constructor) (map (localExpr gen) fields))))
                  )
              )
        _ -> (10, foldl argument (constructorStart constructor) fields)
    argument parser _ = applyN gen (referenceExpr gen derivingReadArgument) [parser, methodExpr gen "readPrec"]
    recordField parser (punctuation, label) =
      let text = fromMaybe "" label
          reader = if isSymbolic text then derivingReadSymRecordField else derivingReadRecordField
       in applyN gen (referenceExpr gen reader) [parser, stringExpr gen punctuation, stringExpr gen text, methodExpr gen "readPrec"]
    -- The parser of the constructor name, which gives the constructor.
    constructorStart constructor
      | isSymbolic (dciName constructor) = thenParse (expectConstructorName constructor) (returnParse (constructorExpr gen constructor))
      | otherwise = applyN gen (referenceExpr gen derivingReadConstructor) [stringExpr gen (dciName constructor), constructorExpr gen constructor]

    -- A symbolic constructor in prefix position keeps its parentheses,
    -- which lex as separate tokens.
    expectConstructorName constructor
      | isSymbolic (dciName constructor) =
          thenParse
            (expectPunc "(")
            (thenParse (expectLexeme derivingLexemeSymbol (dciName constructor)) (expectPunc ")"))
      | otherwise = expectIdent (dciName constructor)

    -- A backquoted constructor lexes as three tokens, an operator as one.
    expectInfixName constructor
      | isSymbolic (dciName constructor) = expectLexeme derivingLexemeSymbol (dciName constructor)
      | otherwise =
          thenParse
            (expectPunc "`")
            (thenParse (expectLexeme derivingLexemeIdent (dciName constructor)) (expectPunc "`"))

    atPrecedence precedence parser =
      applyN gen (referenceExpr gen derivingReadPrecContext) [intLiteral gen precedence, parser]
    stepReadPrec = applyN gen (referenceExpr gen derivingReadStep) [methodExpr gen "readPrec"]
    expectIdent = expectLexeme derivingLexemeIdent
    expectPunc = expectLexeme derivingLexemePunc
    expectLexeme select text =
      applyN gen (referenceExpr gen derivingReadExpect) [applyN gen (referenceExpr gen select) [stringExpr gen text]]
    thenParse first rest = applyN gen (referenceExpr gen derivingThen) [first, rest]
    bindParse parser binder rest =
      applyN gen (referenceExpr gen derivingBind) [parser, lambda gen binder rest]
    returnParse value = applyN gen (referenceExpr gen derivingReturn) [value]

-- | A string as an explicit list of characters, so the generated code needs
-- no literal desugaring.
stringExpr :: Gen -> Text -> Expr
stringExpr gen text = at gen (listExpr gen [at gen (EChar Nothing character (T.pack (show character))) | character <- T.unpack text])

-- * Bounded

boundedItems :: Gen -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
boundedItems gen constructors
  | all (null . dciFields) constructors,
    first : _ <- constructors =
      pure (Just [bound "minBound" (constructorExpr gen first), bound "maxBound" (constructorExpr gen (last constructors))])
  | [constructor] <- constructors =
      pure
        ( Just
            [ bound "minBound" (applyN gen (constructorExpr gen constructor) (map (const (methodExpr gen "minBound")) (dciFields constructor))),
              bound "maxBound" (applyN gen (constructorExpr gen constructor) (map (const (methodExpr gen "maxBound")) (dciFields constructor)))
            ]
        )
  | otherwise = do
      emitError (genSpan gen) (OtherError "stock Bounded deriving requires an enumeration or a single-constructor type")
      pure Nothing
  where
    bound name body = methodBind gen name [simpleMatch gen [] body]

-- * Enum

-- | The @Enum@ methods of an enumeration, in the shape GHC derives them.
--
-- Only a datatype whose constructors all have no fields can be enumerated,
-- so a constructor with a field is reported rather than given a body it
-- could not write. The constructors are numbered from zero in declaration
-- order, which is the numbering 'Bounded' and 'Ord' already agree with.
--
-- The tag is unboxed on both sides, so neither direction needs a numeric
-- class: @fromEnum@ boxes the constructor index of the value, and @toEnum@
-- switches on the unboxed tag. Neither is a chain of comparisons, so a
-- @200@-constructor enumeration costs at most a single switch.
--
-- An argument outside the enumeration matches no equation, which is the
-- runtime failure the compiler already reports for a case without a
-- matching alternative: @toEnum@ leaves the tags beside the enumeration
-- unmatched, and @succ@ and @pred@ the two ends. A datatype with a single
-- constructor has no step between neighbours at all, so it takes the class
-- defaults for @succ@ and @pred@, which fail through @toEnum@ instead.
--
-- @enumFrom@ and @enumFromThen@ are the two methods whose class defaults
-- run to the bounds of 'Int' rather than to the last constructor, so both
-- are written here against the constructors of the datatype.
enumItems :: Gen -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
enumItems gen constructors
  | first : _ <- constructors,
    all (null . dciFields) constructors = do
      let lastConstructor = last constructors
      toEnumTag <- freshLocal gen "t"
      fromEnumValue <- freshLocal gen "x"
      fromValue <- freshLocal gen "x"
      thenFirst <- freshLocal gen "x"
      thenSecond <- freshLocal gen "y"
      pure
        ( Just
            ( [ methodBind
                  gen
                  "fromEnum"
                  [ simpleMatch
                      gen
                      [atPattern gen (PVar fromEnumValue)]
                      (applyN gen (referenceExpr gen derivingIntCon) [applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen fromEnumValue]])
                  ],
                methodBind
                  gen
                  "toEnum"
                  [ simpleMatch
                      gen
                      [atPattern gen (PCon (referenceSyntax gen derivingIntCon) [] [atPattern gen (PVar toEnumTag)])]
                      ( caseOf
                          gen
                          (localExpr gen toEnumTag)
                          [(intHashPattern gen index, constructorExpr gen constructor) | (index, constructor) <- indexed]
                      )
                  ]
              ]
                <> step "succ" (zip constructors (drop 1 constructors))
                <> step "pred" (zip (drop 1 constructors) constructors)
                <> [ methodBind
                       gen
                       "enumFrom"
                       [ simpleMatch
                           gen
                           [atPattern gen (PVar fromValue)]
                           (methodApp gen "enumFromTo" [localExpr gen fromValue, constructorExpr gen lastConstructor])
                       ],
                     methodBind
                       gen
                       "enumFromThen"
                       [ simpleMatch
                           gen
                           [atPattern gen (PVar thenFirst), atPattern gen (PVar thenSecond)]
                           ( caseOf
                               gen
                               ( applyN
                                   gen
                                   (referenceExpr gen derivingGreaterOrEqual)
                                   [methodApp gen "fromEnum" [localExpr gen thenSecond], methodApp gen "fromEnum" [localExpr gen thenFirst]]
                               )
                               [ (referencePattern gen derivingTrue, enumFromThenToward thenFirst thenSecond lastConstructor),
                                 (referencePattern gen derivingFalse, enumFromThenToward thenFirst thenSecond first)
                               ]
                           )
                       ]
                   ]
            )
        )
  | otherwise = do
      emitError (genSpan gen) (OtherError "stock Enum deriving requires an enumeration: a datatype with at least one constructor, none of which has a field")
      pure Nothing
  where
    indexed = zip [0 :: Integer ..] constructors
    -- One equation per neighbouring pair. A datatype with a single
    -- constructor has no pair, and then the method is left to the class
    -- default rather than written as an equation group without equations.
    step name pairs =
      [ methodBind gen name [simpleMatch gen [constructorPattern gen from []] (constructorExpr gen to) | (from, to) <- pairs]
      | not (null pairs)
      ]
    enumFromThenToward from second limit =
      methodApp gen "enumFromThenTo" [localExpr gen from, localExpr gen second, constructorExpr gen limit]

-- * Ix

-- | The @Ix@ methods of an enumeration or of a datatype with one
-- constructor, in the shape GHC derives them.
--
-- For an enumeration, the methods read the constructor index of each value, which is the
-- numbering of the derived @Ord@ and @Enum@ instances. @unsafeIndex@ is the
-- difference of two indices. @inRange@ compares the index of the value with
-- the two bounds. @range@ walks from the lower bound to the upper bound with
-- one local function. Each equation of that function gives one constructor
-- and the walk from the next one, so the code is linear in the number of
-- constructors. @index@, @rangeSize@ and @unsafeRangeSize@ keep their class
-- defaults, as in GHC.
ixItems :: Gen -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
ixItems gen constructors
  | _ : _ <- constructors,
    all (null . dciFields) constructors = do
      rangeLower <- freshLocal gen "l"
      rangeUpper <- freshLocal gen "u"
      lowerIndex <- freshLocal gen "i"
      upperIndex <- freshLocal gen "j"
      walk <- freshLocal gen "walk"
      indexLower <- freshLocal gen "l"
      indexValue <- freshLocal gen "x"
      inLower <- freshLocal gen "l"
      inUpper <- freshLocal gen "u"
      inValue <- freshLocal gen "x"
      inLowerIndex <- freshLocal gen "i"
      inUpperIndex <- freshLocal gen "j"
      inValueIndex <- freshLocal gen "k"
      let walkMatch (index, constructor) following =
            simpleMatch gen [constructorPattern gen constructor []] $
              case following of
                Just next ->
                  applyN
                    gen
                    (referenceExpr gen derivingCons)
                    [ constructorExpr gen constructor,
                      caseOf
                        gen
                        (less (intHashLiteral gen index) (localExpr gen upperIndex))
                        [ (intHashPattern gen 0, at gen (listExpr gen [])),
                          (atPattern gen PWildcard, applyN gen (localExpr gen walk) [constructorExpr gen next])
                        ]
                    ]
                Nothing -> at gen (listExpr gen [constructorExpr gen constructor])
          rangeBody =
            bindIndex lowerIndex rangeLower $
              bindIndex upperIndex rangeUpper $
                caseOf
                  gen
                  (less (localExpr gen upperIndex) (localExpr gen lowerIndex))
                  [ ( intHashPattern gen 0,
                      at gen $
                        ELetDecls
                          [DeclValue (FunctionBind walk (zipWith walkMatch indexed (map Just (drop 1 constructors) <> [Nothing])))]
                          (applyN gen (localExpr gen walk) [localExpr gen rangeLower])
                    ),
                    (atPattern gen PWildcard, at gen (listExpr gen []))
                  ]
          indexBody =
            applyN
              gen
              (referenceExpr gen derivingIntCon)
              [applyN gen (referenceExpr gen derivingIntMinus) [tag indexValue, tag indexLower]]
          false = referenceExpr gen derivingFalse
          inRangeBody =
            bindIndex inLowerIndex inLower $
              bindIndex inUpperIndex inUpper $
                bindIndex inValueIndex inValue $
                  caseOf
                    gen
                    (less (localExpr gen inValueIndex) (localExpr gen inLowerIndex))
                    [ ( intHashPattern gen 0,
                        caseOf
                          gen
                          (less (localExpr gen inUpperIndex) (localExpr gen inValueIndex))
                          [(intHashPattern gen 0, referenceExpr gen derivingTrue), (atPattern gen PWildcard, false)]
                      ),
                      (atPattern gen PWildcard, false)
                    ]
      pure
        ( Just
            [ methodBind gen "range" [simpleMatch gen [tuplePattern gen [rangeLower, rangeUpper]] rangeBody],
              methodBind
                gen
                "unsafeIndex"
                [simpleMatch gen [atPattern gen (PTuple Boxed [atPattern gen (PVar indexLower), atPattern gen PWildcard]), atPattern gen (PVar indexValue)] indexBody],
              methodBind gen "inRange" [simpleMatch gen [tuplePattern gen [inLower, inUpper], atPattern gen (PVar inValue)] inRangeBody]
            ]
        )
  | [constructor] <- constructors = Just <$> productIxItems gen constructor
  | otherwise = do
      emitError (genSpan gen) (OtherError "stock Ix deriving requires an enumeration or a datatype with one constructor")
      pure Nothing
  where
    indexed = zip [0 :: Integer ..] constructors
    less first second = applyN gen (referenceExpr gen derivingIntLess) [first, second]
    tag value = applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value]
    bindIndex index value body = caseOf gen (tag value) [(atPattern gen (PVar index), body)]

-- | The @Ix@ methods of a datatype with one constructor that has fields.
--
-- Each field is an index of its own, and the value is the tuple of these
-- indices. @range@ varies the last field fastest. @unsafeIndex@ adds the
-- index of each field to the index of the earlier fields times the size of
-- the range of the field, so that the last field has the factor one.
-- @inRange@ asks each field. These are the equations of GHC. @index@,
-- @rangeSize@ and @unsafeRangeSize@ keep their class defaults.
productIxItems :: Gen -> DataConInfo -> TcM [InstanceDeclItem]
productIxItems gen constructor = do
  rangeLowers <- fieldLocals gen "l" constructor
  rangeUppers <- fieldLocals gen "u" constructor
  rangeValues <- fieldLocals gen "i" constructor
  indexLowers <- fieldLocals gen "l" constructor
  indexUppers <- fieldLocals gen "u" constructor
  indexValues <- fieldLocals gen "i" constructor
  inLowers <- fieldLocals gen "l" constructor
  inUppers <- fieldLocals gen "u" constructor
  inValues <- fieldLocals gen "i" constructor
  boxedParts <- mapM (const (freshLocal gen "a")) indexValues
  boxedSizes <- mapM (const (freshLocal gen "s")) indexValues
  let bounds lowers uppers = atPattern gen (PTuple Boxed [constructorPattern gen constructor (map Just lowers), constructorPattern gen constructor (map Just uppers)])
      valuePattern values = constructorPattern gen constructor (map Just values)
      fieldBounds lower upper = tupleExpr gen [localExpr gen lower, localExpr gen upper]
      -- [C i1 .. in | i1 <- range (l1, u1), ..., in <- range (ln, un)]
      rangeBody =
        foldr
          ( \(lower, upper, value) rest ->
              applyN
                gen
                (referenceExpr gen derivingBind)
                [methodApp gen "range" [fieldBounds lower upper], lambda gen value rest]
          )
          (applyN gen (referenceExpr gen derivingReturn) [applyN gen (constructorExpr gen constructor) (map (localExpr gen) rangeValues)])
          (zip3 rangeLowers rangeUppers rangeValues)
      -- Unbox the index and the range size of each field, then combine
      -- them on Int#.
      unbox expression name body =
        caseOf gen expression [(atPattern gen (PCon (referenceSyntax gen derivingIntCon) [] [atPattern gen (PVar name)]), body)]
      fields = zip3 (zip indexLowers indexUppers) indexValues (zip boxedParts boxedSizes)
      combined =
        foldl
          ( \accumulated ((_, _), _, (part, size)) ->
              applyN
                gen
                (referenceExpr gen derivingIntPlus)
                [localExpr gen part, applyN gen (referenceExpr gen derivingIntTimes) [localExpr gen size, accumulated]]
          )
          (intHashLiteral gen 0)
          fields
      indexBody =
        foldr
          ( \((lower, upper), value, (part, size)) rest ->
              unbox (methodApp gen "unsafeIndex" [fieldBounds lower upper, localExpr gen value]) part $
                unbox (methodApp gen "unsafeRangeSize" [fieldBounds lower upper]) size rest
          )
          (applyN gen (referenceExpr gen derivingIntCon) [combined])
          fields
      inRangeBody =
        foldr
          ( \(lower, upper, value) rest ->
              caseOf
                gen
                (methodApp gen "inRange" [fieldBounds lower upper, localExpr gen value])
                [ (referencePattern gen derivingTrue, rest),
                  (referencePattern gen derivingFalse, referenceExpr gen derivingFalse)
                ]
          )
          (referenceExpr gen derivingTrue)
          (zip3 inLowers inUppers inValues)
  pure
    [ methodBind gen "range" [simpleMatch gen [bounds rangeLowers rangeUppers] rangeBody],
      methodBind gen "unsafeIndex" [simpleMatch gen [bounds indexLowers indexUppers, valuePattern indexValues] indexBody],
      methodBind gen "inRange" [simpleMatch gen [bounds inLowers inUppers, valuePattern inValues] inRangeBody]
    ]

-- * Lift

-- | @lift@ rebuilds the value as a Template Haskell expression: the
-- constructor by its package, module and spelling, applied to the lifted
-- fields. The fields are lifted in the quoting monad, which the @Quote@
-- constraint of the method makes a @Monad@, and the expression itself is
-- built from the constructors of @Exp@. @liftTyped@ is the same expression,
-- coerced.
liftItems :: Gen -> [DataConInfo] -> TcM [InstanceDeclItem]
liftItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no constructor to match. As in GHC, @lift@
        -- takes its argument apart with an empty case.
        emptyValue <- freshLocal gen "x"
        pure [simpleMatch gen [atPattern gen (PVar emptyValue)] (caseOf gen (localExpr gen emptyValue) [])]
      else mapM constructorMatch constructors
  value <- freshLocal gen "x"
  pure
    [ methodBind gen "lift" matches,
      methodBind
        gen
        "liftTyped"
        [ simpleMatch
            gen
            [atPattern gen (PVar value)]
            (applyN gen (referenceExpr gen derivingLiftCodeCoerce) [methodApp gen "lift" [localExpr gen value]])
        ]
    ]
  where
    constructorMatch constructor = do
      fields <- fieldLocals gen "a" constructor
      lifted <- mapM (const (freshLocal gen "e")) fields
      let application = foldl applyLifted (liftedConstructor constructor) lifted
          delivered = applyN gen (referenceExpr gen derivingPure) [application]
      pure
        ( simpleMatch
            gen
            [constructorPattern gen constructor (map Just fields)]
            (foldr liftField delivered (zip fields lifted))
        )
    -- Each field is lifted before the expression is assembled, because a
    -- lift happens in the quoting monad.
    liftField (field, binder) rest =
      applyN
        gen
        (referenceExpr gen derivingBind)
        [methodApp gen "lift" [localExpr gen field], lambda gen binder rest]
    applyLifted function argument =
      applyN gen (referenceExpr gen derivingLiftAppE) [function, localExpr gen argument]
    liftedConstructor constructor =
      applyN gen (referenceExpr gen derivingLiftConE) [constructorNameExpr gen constructor]

-- | The Template Haskell name of a data constructor, which carries the
-- package and the module it is declared in.
constructorNameExpr :: Gen -> DataConInfo -> Expr
constructorNameExpr gen constructor =
  applyN
    gen
    (referenceExpr gen derivingLiftDataConName)
    [stringExpr gen (packageIdText packageId), stringExpr gen moduleName', stringExpr gen (dciName constructor)]
  where
    TcModuleIdentity packageId moduleName' = dciOrigin constructor

-- * Data

-- | The @Data@ methods of a datatype, in the shape GHC derives them.
--
-- @gfoldl@ applies the constructor to its fields one at a time, and
-- @gunfold@ does the same for the constructor that a description selects.
-- @dataTypeOf@ describes the datatype by its qualified name and its
-- constructors, each of which names the description that lists it, and
-- @toConstr@ selects the description of a value from that list.
--
-- A type constructor of kind @Type -> Type@ or @Type -> Type -> Type@ also
-- gets @dataCast1@ or @dataCast2@, as in GHC, so that a generic function
-- can take a special case at the type constructor.
--
-- An empty datatype has no constructor. As in GHC, @gfoldl@ and @toConstr@
-- then take their argument apart with an empty case, @gunfold@ examines the
-- constructor index with an empty case, and @dataTypeOf@ gives an empty
-- list of constructors.
dataItems :: Gen -> DataTypeInfo -> TcM (Maybe [InstanceDeclItem])
dataItems gen dataType = do
  gfoldlMatches <- gfoldlEquations
  unfoldCombine <- freshLocal gen "k"
  unfoldWrap <- freshLocal gen "z"
  description <- freshLocal gen "c"
  tag <- freshLocal gen "t"
  value <- freshLocal gen "x"
  dataTypeBinder <- freshLocal gen "d"
  castItems <- dataCastItems
  let unfold constructor =
        iterate (\inner -> applyN gen (localExpr gen unfoldCombine) [inner]) (applyN gen (localExpr gen unfoldWrap) [constructorExpr gen constructor])
          !! length (dciFields constructor)
      gunfoldBody =
        case constructors of
          [] -> caseOf gen (applyN gen (dataReference dataConstrIndex) [localExpr gen description]) []
          [constructor] -> unfold constructor
          _ ->
            caseOf
              gen
              (applyN gen (dataReference dataConstrIndex) [localExpr gen description])
              [ ( atPattern gen (PCon (referenceSyntax gen derivingIntCon) [] [atPattern gen (PVar tag)]),
                  caseOf
                    gen
                    (localExpr gen tag)
                    ( [(intHashPattern gen index, unfold constructor) | (index, constructor) <- init indexed]
                        <> [(atPattern gen PWildcard, unfold (last constructors))]
                    )
                )
              ]
      -- With two or more constructors, the index of the constructor
      -- description is the constructor index plus one. One alternative for
      -- each constructor would make the code linear in the number of
      -- constructors. A newtype has one constructor, and its value has the
      -- representation of its field, so it does not read the index.
      toConstrBody
        | length constructors < 2 =
            caseOf
              gen
              (localExpr gen value)
              [ ( constructorPattern gen constructor (map (const Nothing) (dciFields constructor)),
                  applyN gen (dataReference dataIndexConstr) [methodApp gen "dataTypeOf" [localExpr gen value], intLiteral gen index]
                )
              | (index, constructor) <- indexed
              ]
        | otherwise =
            applyN
              gen
              (dataReference dataIndexConstr)
              [ methodApp gen "dataTypeOf" [localExpr gen value],
                applyN
                  gen
                  (referenceExpr gen derivingIntCon)
                  [applyN gen (referenceExpr gen derivingIntPlus) [applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value], intHashLiteral gen 1]]
              ]
      -- The description of the datatype is a knot: each constructor
      -- description names the datatype description, which takes the
      -- index of the constructor from the position of its name.
      dataTypeBody =
        at gen $
          ELetDecls
            [DeclValue (FunctionBind dataTypeBinder [simpleMatch gen [] (describeDataType dataTypeBinder)])]
            (localExpr gen dataTypeBinder)
  pure
    ( Just
        ( [ methodBind gen "gfoldl" gfoldlMatches,
            methodBind gen "gunfold" [simpleMatch gen [atPattern gen (PVar unfoldCombine), atPattern gen (PVar unfoldWrap), atPattern gen (PVar description)] gunfoldBody],
            methodBind gen "toConstr" [simpleMatch gen [atPattern gen (PVar value)] toConstrBody],
            methodBind gen "dataTypeOf" [simpleMatch gen [atPattern gen PWildcard] dataTypeBody]
          ]
            <> castItems
        )
    )
  where
    constructors = dtiConstructors dataType
    indexed = zip [1 :: Integer ..] constructors
    dataReference select = referenceExpr gen (select . derivingData)
    gfoldlEquations
      | null constructors = do
          emptyValue <- freshLocal gen "x"
          pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard, atPattern gen (PVar emptyValue)] (caseOf gen (localExpr gen emptyValue) [])]
      -- Each constructor without fields gives @z@ the value itself. One
      -- equation for all of them keeps the case small. The strict pattern
      -- keeps the evaluation of the value.
      | length (filter (null . dciFields) constructors) >= 2 = do
          wrap <- freshLocal gen "z"
          other <- freshLocal gen "x"
          matches <- mapM gfoldlMatch (filter (not . null . dciFields) constructors)
          let shared =
                simpleMatch
                  gen
                  [atPattern gen PWildcard, atPattern gen (PVar wrap), atPattern gen (PStrict (atPattern gen (PVar other)))]
                  (applyN gen (localExpr gen wrap) [localExpr gen other])
          pure (matches <> [shared])
      | otherwise = mapM gfoldlMatch constructors
    gfoldlMatch constructor = do
      combine <- freshLocal gen "k"
      wrap <- freshLocal gen "z"
      fields <- fieldLocals gen "a" constructor
      let body =
            foldl
              (\inner field -> applyN gen (localExpr gen combine) [inner, localExpr gen field])
              (applyN gen (localExpr gen wrap) [constructorExpr gen constructor])
              fields
      pure
        ( simpleMatch
            gen
            [atPattern gen (PVar combine), atPattern gen (PVar wrap), constructorPattern gen constructor (map Just fields)]
            body
        )
    describeDataType dataTypeBinder =
      applyN
        gen
        (dataReference dataMkDataType)
        [ stringExpr gen (tyConModuleName (dtiTyCon dataType) <> "." <> dtiName dataType),
          at gen (listExpr gen (map (describeConstructor dataTypeBinder) constructors))
        ]
    describeConstructor dataTypeBinder constructor =
      applyN
        gen
        (dataReference dataMkConstr)
        [ localExpr gen dataTypeBinder,
          stringExpr gen (dciName constructor),
          at gen (listExpr gen [stringExpr gen label | Just label <- map dcfiLabel (dciFields constructor)]),
          dataReference (if isSymbolic (dciName constructor) then dataInfix else dataPrefix)
        ]
    -- GHC gives the casts only to a type constructor whose parameters and
    -- result all have kind 'Type'.
    dataCastItems
      | all (isLiftedTypeKind . tvKind) (dtiTyVars dataType) && isLiftedTypeKind (dtiResultKind dataType) =
          case length (dtiTyVars dataType) of
            1 -> castItem "dataCast1" dataGcast1
            2 -> castItem "dataCast2" dataGcast2
            _ -> pure []
      | otherwise = pure []
    castItem name select = do
      function <- freshLocal gen "f"
      pure [methodBind gen name [simpleMatch gen [atPattern gen (PVar function)] (applyN gen (dataReference select) [localExpr gen function])]]
    isLiftedTypeKind kind =
      case kind of
        KType -> True
        _ -> False

-- * Functor, Foldable and Traversable

-- | The equations of a functor-like class, or 'Nothing' after reporting a
-- field that uses the last datatype parameter somewhere no instance can
-- reach.
functorialItems :: Gen -> (Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]) -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
functorialItems gen build constructors =
  case functorialUses (genKinds gen) (genPlan gen) constructors of
    Left message -> do
      emitError (genSpan gen) (OtherError message)
      pure Nothing
    Right uses -> Just <$> build gen uses

-- | What every field of every constructor does with the last parameter.
functorialUses :: TcKinds -> TcDerivingPlan -> [DataConInfo] -> Either String [(DataConInfo, [FieldUse])]
functorialUses kinds plan constructors =
  case stockClassObligationsOf (tcDerivingClassName plan) of
    Just (FunctorialObligations functions) -> zip constructors <$> functorialFieldUses kinds functions plan
    _ -> Left ("stock " <> T.unpack (tcDerivingClassName plan) <> " deriving is not functor-like")

functorItems :: Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]
functorItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no constructor to match. As in GHC, @fmap@
        -- takes its argument apart with an empty case.
        value <- freshLocal gen "x"
        pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar value)] (caseOf gen (localExpr gen value) [])]
      else mapM constructorMatch constructors
  pure [methodBind gen "fmap" matches]
  where
    constructorMatch (constructor, uses) = do
      function <- freshLocal gen "f"
      fields <- fieldLocals gen "a" constructor
      mapped <- zipWithM (mapField function) uses (map (localExpr gen) fields)
      pure
        ( simpleMatch
            gen
            [atPattern gen (PVar function), constructorPattern gen constructor (map Just fields)]
            (applyN gen (constructorExpr gen constructor) mapped)
        )
    -- A position in a domain maps with the same code as a position in a
    -- result. The two differ only at the parameter itself, and the
    -- analysis rejects the parameter in a domain.
    mapField function use value =
      case use of
        FieldAbsent -> pure value
        FieldParameter -> pure (applyN gen (localExpr gen function) [value])
        FieldContainer _ inner -> do
          step <- fieldFunction gen (mapField function) function inner
          pure (methodApp gen "fmap" [step, value])
        FieldTuple uses -> do
          components <- tupleLocals gen uses
          mapped <- zipWithM (mapField function) uses (map (localExpr gen) components)
          pure (caseOf gen value [(tuplePattern gen components, tupleExpr gen mapped)])
        FieldFunction domain result -> do
          argument <- freshLocal gen "x"
          mappedArgument <- mapField function domain (localExpr gen argument)
          body <- mapField function result (applyN gen value [mappedArgument])
          pure (lambda gen argument body)
        FieldForAll _ inner -> mapField function inner value

foldableItems :: Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]
foldableItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no elements, so the fold gives its
        -- initial value.
        initial <- freshLocal gen "z"
        pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar initial), atPattern gen PWildcard] (localExpr gen initial)]
      else mapM constructorMatch constructors
  pure [methodBind gen "foldr" matches]
  where
    constructorMatch (constructor, uses) = do
      function <- freshLocal gen "f"
      initial <- freshLocal gen "z"
      fields <- fieldLocals gen "a" constructor
      -- The fields fold from the right, so each one wraps what the fields
      -- after it have already folded.
      body <-
        foldrM
          (\(use, field) rest -> foldField function use (localExpr gen field) rest)
          (localExpr gen initial)
          (zip uses fields)
      pure
        ( simpleMatch
            gen
            [ atPattern gen (PVar function),
              atPattern gen (PVar initial),
              constructorPattern gen constructor (map Just fields)
            ]
            body
        )
    foldField function use value rest =
      case use of
        FieldAbsent -> pure rest
        FieldParameter -> pure (applyN gen (localExpr gen function) [value, rest])
        FieldContainer _ inner -> do
          step <- foldStep function inner
          pure (methodApp gen "foldr" [step, rest, value])
        FieldTuple uses -> do
          components <- tupleLocals gen uses
          body <-
            foldrM
              (\(componentUse, component) folded -> foldField function componentUse (localExpr gen component) folded)
              rest
              (zip uses components)
          pure (caseOf gen value [(tuplePattern gen components, body)])
        FieldFunction {} -> unvisitableField gen rest
        FieldForAll {} -> unvisitableField gen rest
    -- The step of a nested fold takes the element and what follows it.
    foldStep function inner =
      case inner of
        FieldParameter -> pure (localExpr gen function)
        _ -> do
          element <- freshLocal gen "y"
          rest <- freshLocal gen "r"
          body <- foldField function inner (localExpr gen element) (localExpr gen rest)
          pure (lambda gen element (lambda gen rest body))

traversableItems :: Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]
traversableItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no constructor to match. As in GHC,
        -- @traverse@ gives the empty case of its argument in @pure@.
        value <- freshLocal gen "x"
        pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar value)] (applyN gen (referenceExpr gen derivingPure) [caseOf gen (localExpr gen value) []])]
      else mapM constructorMatch constructors
  pure [methodBind gen "traverse" matches]
  where
    constructorMatch (constructor, uses) = do
      function <- freshLocal gen "f"
      fields <- fieldLocals gen "a" constructor
      -- A field that does not use the parameter goes into the constructor
      -- as it is, as in GHC. The field can have an unlifted type, as
      -- @Int#@, and then @pure@ cannot take it. Only the visited fields
      -- are parameters of the function that @pure@ takes.
      visited <-
        zipWithM
          ( \use field -> case use of
              FieldAbsent -> pure Nothing
              _ -> Just <$> visitField function use (localExpr gen field)
          )
          uses
          fields
      results <- mapM (traverse (const (freshLocal gen "b"))) visited
      let arguments = zipWith (\field result -> localExpr gen (fromMaybe field result)) fields results
          -- When each field is visited, @pure@ takes the constructor itself.
          rebuild
            | all isJust visited = constructorExpr gen constructor
            | otherwise = foldr (lambda gen) (applyN gen (constructorExpr gen constructor) arguments) (catMaybes results)
          applied = applyN gen (referenceExpr gen derivingPure) [rebuild]
      pure
        ( simpleMatch
            gen
            [atPattern gen (PVar function), constructorPattern gen constructor (map Just fields)]
            (foldl (\left right -> applyN gen (referenceExpr gen derivingApply) [left, right]) applied (catMaybes visited))
        )
    visitField function use value =
      case use of
        FieldAbsent -> pure (applyN gen (referenceExpr gen derivingPure) [value])
        FieldParameter -> pure (applyN gen (localExpr gen function) [value])
        FieldContainer _ inner -> do
          step <- fieldFunction gen (visitField function) function inner
          pure (methodApp gen "traverse" [step, value])
        FieldTuple uses -> do
          components <- tupleLocals gen uses
          visited <- zipWithM (visitField function) uses (map (localExpr gen) components)
          results <- tupleLocals gen uses
          let rebuild = foldr (lambda gen) (tupleExpr gen (map (localExpr gen) results)) results
              applied = applyN gen (referenceExpr gen derivingPure) [rebuild]
          pure
            ( caseOf
                gen
                value
                [ ( tuplePattern gen components,
                    foldl (\left right -> applyN gen (referenceExpr gen derivingApply) [left, right]) applied visited
                  )
                ]
            )
        FieldFunction {} -> unvisitableField gen value
        FieldForAll {} -> unvisitableField gen value

-- | Report a function or polymorphic field in a class that visits
-- elements. The analysis does not give these uses to @Foldable@ or
-- @Traversable@, so this is a defect in the compiler.
unvisitableField :: Gen -> Expr -> TcM Expr
unvisitableField gen value = do
  emitError (genSpan gen) (OtherError "internal error: a derived element visit reached a function or polymorphic field")
  pure value

-- | A fresh local for each component of a tuple field.
tupleLocals :: Gen -> [a] -> TcM [UnqualifiedName]
tupleLocals gen components =
  mapM (\index -> freshLocal gen ("t" <> T.pack (show index))) [1 .. length components]

-- | A boxed tuple pattern of variables.
tuplePattern :: Gen -> [UnqualifiedName] -> Pattern
tuplePattern gen components = atPattern gen (PTuple Boxed (map (atPattern gen . PVar) components))

-- | A boxed tuple expression.
tupleExpr :: Gen -> [Expr] -> Expr
tupleExpr gen components = at gen (ETuple Nothing (syntaxName gen ("(" <> T.replicate (max 0 (length components - 1)) "," <> ")")) Boxed (map Just components))

-- | The function a nested position is visited with: the function the method
-- was given when the position is the parameter itself, and a lambda that
-- goes one level deeper otherwise.
fieldFunction :: Gen -> (FieldUse -> Expr -> TcM Expr) -> UnqualifiedName -> FieldUse -> TcM Expr
fieldFunction gen visit function inner =
  case inner of
    FieldParameter -> pure (localExpr gen function)
    _ -> do
      element <- freshLocal gen "y"
      body <- visit inner (localExpr gen element)
      pure (lambda gen element body)

-- * Newtype

-- | Each class method at the newtype, wrapped and unwrapped around the
-- method at the representation type. A method whose type mentions the
-- class parameter somewhere the wrapper cannot reach keeps its default,
-- or is reported when it has none.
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

-- * Generic

-- | The @Rep@ equation and the @from@ and @to@ bodies of a datatype.
--
-- The representation is the shape of the datatype spelled out as a type:
-- a balanced sum of its constructors, each a balanced product of its
-- fields, with a metadata node around the datatype, around every
-- constructor and around every field. @from@ and @to@ walk that shape.
--
-- The balance matches GHC's, so that a representation aihc derives and one
-- GHC derives are the same type rather than two spellings of one datatype.
--
-- A derived @Generic1@ instance has the same shape. Only the fields are
-- different: a field that uses the last parameter of the datatype is a
-- @Par1@, a @Rec1@ or a composition, and not a @Rec0@.
genericItems :: Gen -> GenericMode -> DataTypeInfo -> TcM (Maybe [InstanceDeclItem])
genericItems gen mode dataType =
  case genericFieldShapes mode plan of
    Left message -> failWith message
    Right fieldShapes -> do
      maybeRepTyCon <- genericRepTyCon gen
      let surfaceHeads = mapM (surfaceType (genSpan gen)) (tcDerivingHeadTypes plan)
          surfaceFields = mapM (mapM (genericFieldRep gen)) fieldShapes
      case (maybeRepTyCon, surfaceHeads, surfaceFields) of
        (Nothing, _, _) -> failWith ("stock " <> className <> " deriving requires the representation associated type of the class")
        (_, Nothing, _) -> failWith ("stock " <> className <> " deriving cannot express the datatype as source syntax")
        (_, _, Nothing) -> failWith ("stock " <> className <> " deriving cannot express a constructor field as source syntax")
        (Just repTyCon, Just headTypes, Just fieldSyntax) -> do
          let constructors =
                [ (constructor, zip (dciFields constructor) fields)
                | (constructor, fields) <- zip (dtiConstructors dataType) fieldSyntax
                ]
              -- A poly-kinded datatype names its kind variables in the
              -- equation, so that the equation does not fix them.
              equationBinders
                | null (datatypeKindVariables dataType) = []
                | otherwise = fromMaybe [] (genericKindBinders gen dataType)
              equation =
                InstanceItemTypeFamilyInst
                  ( TypeFamilyInst
                      equationBinders
                      TypeHeadPrefix
                      (applyTypes (TCon (tyConNameSyntax (genSpan gen) repTyCon) Unpromoted) headTypes)
                      (genericRepType gen dataType constructors)
                      Nothing
                  )
          fromMatches <-
            if null constructors
              then do
                -- An empty datatype has no constructor to match. As in GHC,
                -- @from@ takes its argument apart with an empty case.
                value <- freshLocal gen "x"
                pure [simpleMatch gen [atPattern gen (PVar value)] (applyN gen (genericExpr gen genericM1) [caseOf gen (localExpr gen value) []])]
              else genericFromMatches gen constructors
          toItem <- genericToItem gen (genericMethodName mode "to") constructors
          pure (Just [equation, methodBind gen (genericMethodName mode "from") fromMatches, toItem])
  where
    plan = genPlan gen
    className = T.unpack (tcDerivingClassName plan)
    failWith message = do
      emitError (genSpan gen) (OtherError message)
      pure Nothing

-- | Which of the two generic classes a plan derives.
data GenericMode
  = -- | @Generic@: every field is a @Rec0@.
    GenericMode
  | -- | @Generic1@: the representation is over the last parameter of the
    -- datatype, which the instance head leaves out.
    Generic1Mode
  deriving (Eq, Show)

-- | A method name of the class, @from@ or @from1@ for example.
genericMethodName :: GenericMode -> Text -> Text
genericMethodName mode name =
  case mode of
    GenericMode -> name
    Generic1Mode -> name <> "1"

-- | The fields of every constructor, as the representation sees them.
genericFieldShapes :: GenericMode -> TcDerivingPlan -> Either String [[GenericField]]
genericFieldShapes mode plan =
  case mode of
    GenericMode -> map (map GenericConstant) <$> stockFieldTypes plan
    Generic1Mode -> generic1FieldShapes plan

-- | One field of a representation: its type in the representation, and
-- the conversions of a field value to and from that type.
data GenericFieldRep = GenericFieldRep
  { genericFieldType :: !Type,
    genericFieldFrom :: !(Expr -> TcM Expr),
    genericFieldTo :: !(Expr -> TcM Expr)
  }

-- | The representation of one field, or 'Nothing' when a type in it has no
-- source syntax.
genericFieldRep :: Gen -> GenericField -> Maybe GenericFieldRep
genericFieldRep gen field =
  case field of
    GenericConstant ty -> do
      surface <- surfaceType (genSpan gen) ty
      pure (wrapped (TApp (genericType gen genericRec0Type) surface) genericK1 genericUnK1)
    GenericParameter -> pure (wrapped (genericType gen genericPar1Type) genericPar1 genericUnPar1)
    _ -> genericContainerRep gen field
  where
    wrapped ty wrap unwrap =
      GenericFieldRep
        { genericFieldType = ty,
          genericFieldFrom = \value -> pure (applyN gen (genericExpr gen wrap) [value]),
          genericFieldTo = \value -> pure (applyN gen (genericExpr gen unwrap) [value])
        }

-- | The representation of a field that is a type applied to a use of the
-- parameter.
genericContainerRep :: Gen -> GenericField -> Maybe GenericFieldRep
genericContainerRep gen field =
  case field of
    GenericApplied function -> do
      surface <- surfaceType (genSpan gen) function
      pure
        GenericFieldRep
          { genericFieldType = TApp (genericType gen genericRec1Type) surface,
            genericFieldFrom = \value -> pure (applyN gen (genericExpr gen genericRec1) [value]),
            genericFieldTo = \value -> pure (applyN gen (genericExpr gen genericUnRec1) [value])
          }
    GenericComposed function inner -> do
      surface <- surfaceType (genSpan gen) function
      innerRep <- genericContainerRep gen inner
      pure
        GenericFieldRep
          { genericFieldType = typeOperator gen genericCompType surface (genericFieldType innerRep),
            genericFieldFrom = \value -> do
              converted <- mapped (genericFieldFrom innerRep) value
              pure (applyN gen (genericExpr gen genericComp1) [converted]),
            genericFieldTo = \value ->
              mapped (genericFieldTo innerRep) (applyN gen (genericExpr gen genericUnComp1) [value])
          }
    _ -> Nothing
  where
    mapped convert value = do
      element <- freshLocal gen "y"
      body <- convert (localExpr gen element)
      pure (applyN gen (referenceExpr gen derivingFmap) [lambda gen element body, value])

-- | The explicit binders of a derived Generic instance for a poly-kinded
-- datatype: the kind variables of the datatype, then each parameter with
-- its kind. @data Unit (f :: k -> Type)@ gives @forall k (f :: k -> *)@.
-- A @Generic1@ head does not apply the datatype to its last parameter.
-- Thus @newtype Tagged (s :: k) b@ gives @forall k (s :: k)@ for the head
-- @Tagged s@. The kind of the last parameter must not have a kind variable
-- that only it mentions, because no binder can name that variable.
-- The result is 'Nothing' when a kind has no source syntax.
genericKindBinders :: Gen -> DataTypeInfo -> Maybe [TyVarBinder]
genericKindBinders gen dataType = do
  let tyVars = dtiTyVars dataType
  headArguments <-
    case tcDerivingHeadTypes (genPlan gen) of
      -- A partial application that keeps its kind arguments comes from a
      -- standalone header, as @Generic1 (Biff p f g a)@ in bifunctors. Its
      -- context can fix a kind variable: @Functor (p (f a))@ gives @k1 :=
      -- Type@. The binders below do not see the context, thus they would
      -- make @k1@ rigid. This header gets no instance yet.
      [TcTyConApp _ kindArguments arguments]
        | null kindArguments || length arguments == length tyVars -> Just arguments
      _ -> Nothing
  let headTyVars = take (length headArguments) tyVars
      omittedTyVars = drop (length headArguments) tyVars
      generic1 = stockClassMethodsOf (tcDerivingClassName (genPlan gen)) == Just StockGeneric1Methods
  guard (length headArguments == length tyVars || (generic1 && length omittedTyVars == 1))
  headArgumentTyVars <- mapM argumentTyVar headArguments
  let names = map tvName headArgumentTyVars
      -- The plan of an attached clause can give a closed kind to a kind
      -- variable of the datatype. A Generic1 field @f (g x)@ gives
      -- @f :: Type -> Type@ for @f :: k2 -> Type@. The binders use that
      -- kind and do not bind the variable. A standalone declaration keeps
      -- the header that the user wrote, and the instance checker
      -- generalizes its kinds again. The plan defaults these kinds to
      -- 'Type', so they do not apply.
      fixedKinds
        | tcDerivingStandalone (genPlan gen) = Map.empty
        | otherwise =
            Map.filter closedKind (fromMaybe Map.empty (matchTypes (map tvKind headTyVars) (map tvKind headArgumentTyVars)))
      closedKind kind = null (kindMetas kind) && null (typeTyVars kind)
      openVariables = filter (\tyVar -> not (Map.member (tvUnique tyVar) fixedKinds))
  parameterKinds <- mapM (surfaceKind . applySubst fixedKinds . tvKind) headTyVars
  let kindVariables = nub (map tvName (openVariables (datatypeKindVariables dataType {dtiTyVars = headTyVars})))
      omittedKindVariables = map tvName (openVariables (datatypeKindVariables dataType {dtiTyVars = omittedTyVars}))
  guard (all (`elem` kindVariables) omittedKindVariables)
  guard (all (`notElem` names) kindVariables)
  pure ([binder name Nothing | name <- kindVariables] <> zipWith (\name kind -> binder name (Just kind)) names parameterKinds)
  where
    argumentTyVar argument =
      case argument of
        TcTyVar tyVar -> Just tyVar
        _ -> Nothing
    binder name kind = TyVarBinder noSourceSpan name kind TyVarBSpecified TyVarBVisible
    surfaceKind kind
      | kind == typeKind (genKinds gen) = Just (TStar "*")
      | otherwise =
          case kind of
            TcTyVar tyVar -> Just (TVar (mkUnqualifiedName NameVarId (tvName tyVar)))
            TcFunTy argument result -> TFun ArrowUnrestricted <$> surfaceKind argument <*> surfaceKind result
            _ -> surfaceType (genSpan gen) kind

-- | The kind variables a datatype is quantified over. A poly-kinded
-- datatype has some; one whose every parameter has a concrete kind has
-- none.
datatypeKindVariables :: DataTypeInfo -> [TyVarId]
datatypeKindVariables dataType =
  concatMap (variablesIn . tvKind) (dtiTyVars dataType) <> variablesIn (dtiResultKind dataType)
  where
    variablesIn = typeTyVarsWith (\tyVar -> tyVar : variablesIn (tvKind tyVar))

-- | Every type variable a type mentions, replaced by what the selector
-- makes of it.
typeTyVarsWith :: (TyVarId -> [TyVarId]) -> TcType -> [TyVarId]
typeTyVarsWith select = go
  where
    go ty =
      case ty of
        TcTyVar tyVar -> select tyVar
        TcTyCon _ arguments -> concatMap go arguments
        TcFunTy argument result -> go argument <> go result
        TcAppTy function argument -> go function <> go argument
        TcForAllTy tyVar body -> select tyVar <> go body
        TcQualTy _ body -> go body
        _ -> []

-- | The @Rep@ family of the class being derived.
genericRepTyCon :: Gen -> TcM (Maybe TyCon)
genericRepTyCon gen = do
  info <- lookupClass (tcDerivingClassTyCon (genPlan gen))
  pure $ case info of
    Just classInfo
      | [associated] <- ciAssociatedTypes classInfo -> Just (atiTyCon associated)
    _ -> Nothing

-- | The representation type of a datatype whose constructors are paired
-- with their fields and the surface syntax of each field type.
genericRepType :: Gen -> DataTypeInfo -> [(DataConInfo, [(DataConFieldInfo, GenericFieldRep)])] -> Type
genericRepType gen dataType constructors =
  applyTypes (genericType gen genericD1Type) [genericMetaDataType gen dataType, sum']
  where
    -- A datatype without constructors would be V1. Stock deriving refuses
    -- one before reaching here, so the default only says what the shape is.
    sum' =
      maybe
        (genericType gen genericV1Type)
        (foldRepTree (typeOperator gen genericSumType) constructorType)
        (repTree constructors)
    constructorType (constructor, fields) =
      applyTypes (genericType gen genericC1Type) [genericMetaConsType gen constructor, product']
      where
        product' =
          maybe
            (genericType gen genericU1Type)
            (foldRepTree (typeOperator gen genericProductType) fieldType)
            (repTree fields)
    fieldType (field, fieldRep) =
      applyTypes
        (genericType gen genericS1Type)
        [genericMetaSelType gen field, genericFieldType fieldRep]

-- | @'MetaData' name module package isNewtype@. The package is the unit
-- that declares the datatype, as in GHC.
genericMetaDataType :: Gen -> DataTypeInfo -> Type
genericMetaDataType gen dataType =
  applyTypes
    (genericPromoted gen genericMetaData)
    [ symbolLiteral (dtiName dataType),
      symbolLiteral (tyConModuleName (dtiTyCon dataType)),
      symbolLiteral (packageIdText (tyConPackageId (dtiTyCon dataType))),
      promotedBool gen (dtiFlavor dataType == NewtypeTyCon)
    ]

-- | @'MetaCons' name fixity isRecord@.
genericMetaConsType :: Gen -> DataConInfo -> Type
genericMetaConsType gen constructor =
  applyTypes (genericPromoted gen genericMetaCons) [symbolLiteral (dciName constructor), fixity, promotedBool gen isRecord]
  where
    isRecord = dciSourceForm constructor == RecordDataCon
    fixity =
      case dciSourceForm constructor of
        InfixDataCon (OperatorFixity assoc precedence) ->
          applyTypes (genericPromoted gen genericInfixI) [genericPromoted gen (associativity assoc), natLiteral (toInteger precedence)]
        _ -> genericPromoted gen genericPrefixI
    associativity assoc =
      case assoc of
        Infix -> genericNotAssociative
        InfixL -> genericLeftAssociative
        InfixR -> genericRightAssociative

-- | @'MetaSel' label unpackedness strictness decided@. The label is
-- @'Just@ the field name of a record field and @'Nothing@ otherwise.
genericMetaSelType :: Gen -> DataConFieldInfo -> Type
genericMetaSelType gen field =
  applyTypes (genericPromoted gen genericMetaSel) [label, unpackedness, strictness, decided]
  where
    label =
      case dcfiLabel field of
        Just name -> TApp (TCon (referenceSyntax gen derivingJust) Promoted) (symbolLiteral name)
        Nothing -> TCon (referenceSyntax gen derivingNothing) Promoted
    unpackedness =
      genericPromoted gen $ case dcfiUnpack field of
        NoFieldUnpack -> genericNoSourceUnpackedness
        UnpackField -> genericSourceUnpack
        NoUnpackField -> genericSourceNoUnpack
    strictness
      | dcfiBang field = genericPromoted gen genericSourceStrict
      | dcfiLazy field = genericPromoted gen genericSourceLazy
      | otherwise = genericPromoted gen genericNoSourceStrictness
    -- DecidedUnpack records a real unpacked product. A pragma that stays
    -- one pointer is only strict.
    decided
      | repHasUnpack (dcfiRep field) = genericPromoted gen genericDecidedUnpack
      | dcfiStrict field = genericPromoted gen genericDecidedStrict
      | otherwise = genericPromoted gen genericDecidedLazy

-- | The number of constructors from which @from@ and @to@ use the erased
-- form of the representation.
--
-- In the typed form, each sum node has the type of its subtree, with the
-- metadata of each constructor and field below it. The type check, the
-- desugarer and the optimizer then walk each part of the representation
-- one time for each level of the sum, and more than one time in each pass.
-- An erased term does not name these types, so its size for a constructor
-- does not depend on the size of the representation.
--
-- The optimizer cannot match a constructor through the coercion of the
-- erased form. Thus a small datatype keeps the typed form, whose methods
-- the optimizer can copy to a use and reduce there.
genericErasedThreshold :: Int
genericErasedThreshold = 8

usesErasedForm :: [constructor] -> Bool
usesErasedForm constructors = length constructors >= genericErasedThreshold

-- | The @from@ equations of a datatype with constructors, one for each
-- constructor.
--
-- The erased form is one case below a coercion. The metadata nodes are
-- newtypes, so they have no runtime form, and the erased term leaves them
-- out. Each alternative gives a sum of its own type. A coercion gives all
-- alternatives one type that no other part fixes. The outer coercion is
-- the only part that names the representation.
genericFromMatches :: Gen -> [(DataConInfo, [(DataConFieldInfo, GenericFieldRep)])] -> TcM [Match]
genericFromMatches gen constructors
  | usesErasedForm constructors = do
      value <- freshLocal gen "x"
      alternatives <- forM (repTreePaths constructors) $ \((constructor, fieldReps), path) -> do
        (pattern', product') <- genericFromProduct gen id constructor fieldReps
        pure (pattern', coerced gen (foldr inject product' path))
      pure [simpleMatch gen [atPattern gen (PVar value)] (coerced gen (caseOf gen (localExpr gen value) alternatives))]
  | otherwise =
      forM (repTreePaths constructors) $ \((constructor, fieldReps), path) -> do
        (pattern', product') <- genericFromProduct gen metadata constructor fieldReps
        pure (simpleMatch gen [pattern'] (metadata (foldr inject (metadata product') path)))
  where
    inject side inner = applyN gen (referenceExpr gen (sideConstructor side)) [inner]
    metadata inner = applyN gen (genericExpr gen genericM1) [inner]

-- | @unsafeCoerce# value@, between a representation and its erased form.
-- The coercion evaluates the value.
coerced :: Gen -> Expr -> Expr
coerced gen value = applyN gen (referenceExpr gen derivingUnsafeCoerce) [value]

-- | The pattern of one constructor with its fields, and the product of the
-- fields. The function adds the metadata to each field.
genericFromProduct :: Gen -> (Expr -> Expr) -> DataConInfo -> [(DataConFieldInfo, GenericFieldRep)] -> TcM (Pattern, Expr)
genericFromProduct gen metadata constructor fieldReps = do
  fields <- fieldLocals gen "a" constructor
  fieldExprs <- zipWithM (\(_, fieldRep) field -> genericFieldFrom fieldRep (localExpr gen field)) fieldReps fields
  let product' =
        maybe
          (genericExpr gen genericU1)
          (foldRepTree (\left right -> applyN gen (genericExpr gen genericProduct) [left, right]) metadata)
          (repTree fieldExprs)
  pure (constructorPattern gen constructor (map Just fields), product')

-- | The @to@ equation: a tree of cases that follows the sum to the leaf of
-- each constructor, and a case there that takes the fields out of the
-- product. Each node of the sum has one case with two alternatives. One
-- nested sum pattern for each constructor would repeat the upper nodes of
-- the sum in each pattern.
--
-- The metadata nodes are stripped with @unM1@ rather than matched. A
-- pattern would be the shorter code, but the argument has the type family
-- @Rep (T a) x@ rather than a saturated application of the newtype, and
-- the desugarer reads the arguments of a newtype pattern's axiom off its
-- checked type.
--
-- The erased form has no metadata nodes. Each node of the sum coerces its
-- scrutinee, so that the type of the node does not have the types of the
-- nodes below it. A case evaluates its scrutinee, and thus the coercion
-- does not change the evaluation. A leaf without a case has no coercion.
genericToItem :: Gen -> Text -> [(DataConInfo, [(DataConFieldInfo, GenericFieldRep)])] -> TcM InstanceDeclItem
genericToItem gen methodName constructors = do
  representation <- freshLocal gen "r"
  body <-
    case repTree constructors of
      Nothing -> pure (caseOf gen (unwrap (localExpr gen representation)) [])
      Just tree -> node tree (unwrap (localExpr gen representation))
  pure (methodBind gen methodName [simpleMatch gen [atPattern gen (PVar representation)] body])
  where
    erased = usesErasedForm constructors
    unwrap expr
      | erased = expr
      | otherwise = applyN gen (genericExpr gen genericUnM1) [expr]
    untyped expr
      | erased = coerced gen expr
      | otherwise = expr
    node tree scrutinee =
      case tree of
        RepLeaf constructor -> leaf constructor scrutinee
        RepBranch left right -> do
          leftNode <- freshLocal gen "c"
          rightNode <- freshLocal gen "c"
          leftBody <- node left (localExpr gen leftNode)
          rightBody <- node right (localExpr gen rightNode)
          pure
            ( caseOf
                gen
                (untyped scrutinee)
                [ (sidePattern RepLeft leftNode, leftBody),
                  (sidePattern RepRight rightNode, rightBody)
                ]
            )
    sidePattern side local =
      atPattern gen (PCon (referenceSyntax gen (sideConstructor side)) [] [atPattern gen (PVar local)])
    leaf (constructor, fieldReps) scrutinee = do
      fields <- fieldLocals gen "a" constructor
      fieldValues <- zipWithM (\(_, fieldRep) local -> genericFieldTo fieldRep (unwrap (localExpr gen local))) fieldReps fields
      let fieldPattern =
            maybe
              (atPattern gen PWildcard)
              (foldRepTree pairPattern (atPattern gen . PVar))
              (repTree fields)
          pairPattern left right = atPattern gen (PCon (referenceSyntax gen (genericProduct . derivingGeneric)) [] [left, right])
      pure
        ( caseOf
            gen
            (unwrap scrutinee)
            [(fieldPattern, applyN gen (constructorExpr gen constructor) fieldValues)]
        )

sideConstructor :: RepSide -> (DerivingReferences -> DerivingReference)
sideConstructor side =
  case side of
    RepLeft -> genericL1 . derivingGeneric
    RepRight -> genericR1 . derivingGeneric

-- | Which half of a sum a leaf of the representation sits in.
data RepSide = RepLeft | RepRight
  deriving (Eq, Show)

-- | The balanced tree that a sum or a product of a representation takes.
data RepTree a
  = RepLeaf a
  | RepBranch (RepTree a) (RepTree a)

-- | The balanced tree of a list, or 'Nothing' when it is empty. The split
-- is GHC's, so a representation aihc derives has the shape GHC gives it.
repTree :: [a] -> Maybe (RepTree a)
repTree items = go (length items) items
  where
    go _ [] = Nothing
    go 1 (item : _) = Just (RepLeaf item)
    go count items' =
      let half = count `div` 2
          (left, right) = splitAt half items'
       in RepBranch <$> go half left <*> go (count - half) right

foldRepTree :: (b -> b -> b) -> (a -> b) -> RepTree a -> b
foldRepTree branch leaf tree =
  case tree of
    RepLeaf item -> leaf item
    RepBranch left right -> branch (foldRepTree branch leaf left) (foldRepTree branch leaf right)

-- | Each item of a list with the path to its leaf of the balanced tree.
repTreePaths :: [a] -> [(a, [RepSide])]
repTreePaths items =
  maybe [] go (repTree items)
  where
    go tree =
      case tree of
        RepLeaf item -> [(item, [])]
        RepBranch left right ->
          [(item, RepLeft : path) | (item, path) <- go left]
            <> [(item, RepRight : path) | (item, path) <- go right]

applyTypes :: Type -> [Type] -> Type
applyTypes = foldl TApp

-- | A type of @GHC.Generics@, as source syntax.
genericType :: Gen -> (GenericReferences -> DerivingReference) -> Type
genericType gen select = TCon (referenceSyntax gen (select . derivingGeneric)) Unpromoted

-- | A type operator of @GHC.Generics@, as the prefix application it is
-- built up with.
typeOperator :: Gen -> (GenericReferences -> DerivingReference) -> Type -> Type -> Type
typeOperator gen select left right = applyTypes (genericType gen select) [left, right]

-- | A promoted constructor of @GHC.Generics@, as source syntax.
genericPromoted :: Gen -> (GenericReferences -> DerivingReference) -> Type
genericPromoted gen select = TCon (referenceSyntax gen (select . derivingGeneric)) Promoted

-- | A type-level string, spelled as a string literal.
symbolLiteral :: Text -> Type
symbolLiteral value = TTypeLit (TypeLitSymbol value (T.pack (show (T.unpack value))))

-- | A type-level natural number.
natLiteral :: Integer -> Type
natLiteral value = TTypeLit (TypeLitInteger value (T.pack (show value)))

promotedBool :: Gen -> Bool -> Type
promotedBool gen value = TCon (referenceSyntax gen (if value then derivingTrue else derivingFalse)) Promoted

genericExpr :: Gen -> (GenericReferences -> DerivingReference) -> Expr
genericExpr gen select = referenceExpr gen (select . derivingGeneric)

-- * Syntax builders

-- | A method equation group, placed at the deriving clause so diagnostics
-- and annotations of the generated code point at the clause.
methodBind :: Gen -> Text -> [Match] -> InstanceDeclItem
methodBind gen name matches =
  maybe id InstanceItemSourceSpan (genSpan gen) $
    InstanceItemBind Nothing (FunctionBind (UnqualifiedName (variableNameType name) name (genSpanAnns gen) Nothing Nothing) matches)

simpleMatch :: Gen -> [Pattern] -> Expr -> Match
simpleMatch gen patterns body =
  Match
    { matchSourceSpan = genSpanAnns gen,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = patterns,
      matchRhs = UnguardedRhs noSourceSpan [] body Nothing
    }

-- | Place a generated expression at the deriving clause, so every type
-- annotation the checker attaches to it has a source position.
at :: Gen -> Expr -> Expr
at gen = maybe id ESourceSpan (genSpan gen)

-- | The span annotation of generated syntax, or none when the deriving
-- clause it came from had no span of its own.
genSpanAnns :: Gen -> SourceSpan
genSpanAnns = fromMaybe noSourceSpan . genSpan

atPattern :: Gen -> Pattern -> Pattern
atPattern gen = maybe id PSourceSpan (genSpan gen)

caseOf :: Gen -> Expr -> [(Pattern, Expr)] -> Expr
caseOf gen scrutinee alternatives =
  at gen $
    ECase
      Nothing
      scrutinee
      [ CaseAlt {caseAltSourceSpan = genSpanAnns gen, caseAltPattern = atPattern gen pat, caseAltRhs = UnguardedRhs noSourceSpan [] body Nothing}
      | (pat, body) <- alternatives
      ]

-- | @let name = value in body@.
letExpr :: Gen -> UnqualifiedName -> Expr -> Expr -> Expr
letExpr gen name value body =
  at gen (ELetDecls [DeclValue (FunctionBind name [simpleMatch gen [] value])] body)

lambda :: Gen -> UnqualifiedName -> Expr -> Expr
lambda gen parameter body = at gen (ELambdaPats Nothing [atPattern gen (PVar parameter)] body)

applyN :: Gen -> Expr -> [Expr] -> Expr
applyN gen = foldl (\function argument -> at gen (EApp function argument))

-- | A pattern variable for each field of a constructor.
fieldLocals :: Gen -> Text -> DataConInfo -> TcM [UnqualifiedName]
fieldLocals gen prefix constructor =
  mapM (\index -> freshLocal gen (prefix <> T.pack (show index))) [1 .. length (dciFields constructor)]

-- | A local binder that the type checker makes. The negative unique does
-- not collide with a resolver local or with other synthesized binders.
freshLocal :: Gen -> Text -> TcM UnqualifiedName
freshLocal gen text = do
  Unique key <- freshUnique
  let unique = negate (1000 + key)
  pure
    ( UnqualifiedName
        NameVarId
        text
        (genSpanAnns gen)
        (Just (ResolutionOk (Resolved (genSpan gen) (IdentifierNamed text) ResolutionNamespaceTerm (EntityLocal (LocalId unique)))))
        Nothing
    )

localExpr :: Gen -> UnqualifiedName -> Expr
localExpr gen = at gen . EVar . qualifyName Nothing

-- | A constructor pattern whose fields are variables or wildcards.
constructorPattern :: Gen -> DataConInfo -> [Maybe UnqualifiedName] -> Pattern
constructorPattern gen constructor fields =
  atPattern gen (PCon (constructorName gen constructor) [] (map (atPattern gen . maybe PWildcard PVar) fields))

constructorExpr :: Gen -> DataConInfo -> Expr
constructorExpr gen constructor = at gen (EVar (constructorName gen constructor))

-- | A resolved occurrence of a constructor.
constructorName :: Gen -> DataConInfo -> Name
constructorName gen constructor =
  resolvedName (genSpan gen) packageId moduleName' (constructorNameType text) ResolutionNamespaceTerm text
  where
    TcModuleIdentity packageId moduleName' = dciOrigin constructor
    text = dciName constructor

-- | A resolved occurrence of a method of the class being derived.
methodExpr :: Gen -> Text -> Expr
methodExpr gen name =
  at gen $ EVar (resolvedName (genSpan gen) packageId moduleName' (variableNameType name) ResolutionNamespaceTerm name)
  where
    TcModuleIdentity packageId moduleName' = genClassOrigin gen

methodApp :: Gen -> Text -> [Expr] -> Expr
methodApp gen name = applyN gen (methodExpr gen name)

referenceSyntax :: Gen -> (DerivingReferences -> DerivingReference) -> Name
referenceSyntax gen select = referenceSyntaxOf gen (select (genReferences gen))

-- | A resolved occurrence of one reference, which need not sit in the
-- table itself.
referenceSyntaxOf :: Gen -> DerivingReference -> Name
referenceSyntaxOf gen reference =
  resolvedName (genSpan gen) package moduleName (referenceNameType reference) (referenceNamespace reference) name
  where
    (package, moduleName, name) = referenceIdentityOf gen reference

-- | The identity a reference denotes in this generation context: the
-- primitive package of the configuration, or the package the derived class
-- was found in.
referenceIdentityOf :: Gen -> DerivingReference -> (PackageId, Text, Text)
referenceIdentityOf gen =
  referenceIdentity (genPrimPackage gen) (moduleIdentityPackage (genClassOrigin gen))

referenceExpr :: Gen -> (DerivingReferences -> DerivingReference) -> Expr
referenceExpr gen select = at gen (EVar (referenceSyntax gen select))

referenceExprOf :: Gen -> DerivingReference -> Expr
referenceExprOf gen reference = at gen (EVar (referenceSyntaxOf gen reference))

referencePattern :: Gen -> (DerivingReferences -> DerivingReference) -> Pattern
referencePattern gen select = atPattern gen (PCon (referenceSyntax gen select) [] [])

-- | A boxed @Int@ literal built from a primitive literal, so the value
-- needs no numeric class.
intLiteral :: Gen -> Integer -> Expr
intLiteral gen value = at gen (EApp (referenceExpr gen derivingIntCon) (intHashLiteral gen value))

-- | An unboxed @Int#@ literal.
intHashLiteral :: Gen -> Integer -> Expr
intHashLiteral gen value = at gen (EInt Nothing (LiteralSyntaxPrimitive (intHashName gen)) value TIntHash (T.pack (show value) <> "#"))

-- | An ordinary list expression.
listExpr :: Gen -> [Expr] -> Expr
listExpr gen = EList Nothing (syntaxName gen "[]") Nothing

-- | The name of built-in list or tuple syntax. The type checker does not
-- read its resolution, so the name has none.
syntaxName :: Gen -> Text -> Name
syntaxName gen text =
  Name Nothing NameConSym text (fromMaybe noSourceSpan (genSpan gen)) Nothing Nothing Nothing

-- | The name of the type @Int#@ of a primitive literal.
intHashName :: Gen -> Name
intHashName gen =
  Name Nothing NameConId "Int#" (fromMaybe noSourceSpan (genSpan gen)) (Just (primitiveIntTypeAnnotation gen)) Nothing Nothing

-- | An unboxed @Int#@ literal pattern, which matches a tag without the
-- @Eq@ and @Num@ instances an overloaded literal pattern would ask for.
intHashPattern :: Gen -> Integer -> Pattern
intHashPattern gen value =
  atPattern gen $
    PLit (LiteralMatchPrimitive (intHashName gen)) (atLiteral gen (LitInt value TIntHash (T.pack (show value) <> "#")))

-- | Place a generated literal at the deriving clause, because the checker
-- attaches the literal type to the literal itself.
atLiteral :: Gen -> Literal -> Literal
atLiteral gen = maybe id LitSourceSpan (genSpan gen)

-- | The resolution of @Int#@ that a primitive literal carries, which is
-- what the resolver leaves on one it read from source.
primitiveIntTypeAnnotation :: Gen -> ResolutionResult
primitiveIntTypeAnnotation gen =
  ResolutionOk
    (Resolved (genSpan gen) (IdentifierNamed primTypeName) ResolutionNamespaceType (EntityGlobal (GlobalName primTypeName primTypePackage primTypeModule ResolutionNamespaceType)))
  where
    (primTypePackage, primTypeModule, primTypeName) =
      referenceIdentityOf gen (derivingIntPrimType (genReferences gen))

resolvedName :: Maybe SourceSpan -> PackageId -> Text -> NameType -> ResolutionNamespace -> Text -> Name
resolvedName sp packageId moduleName' nameType namespace text =
  Name
    (Just moduleName')
    nameType
    text
    (fromMaybe noSourceSpan sp)
    (Just (ResolutionOk (Resolved sp (IdentifierNamed text) namespace (EntityGlobal (GlobalName text packageId moduleName' namespace)))))
    Nothing
    Nothing

tyConNameSyntax :: Maybe SourceSpan -> TyCon -> Name
tyConNameSyntax sp tyCon =
  resolvedName sp (tyConPackageId tyCon) (tyConModuleName tyCon) (constructorNameType (tyConName tyCon)) (tyConNamespace tyCon) (tyConName tyCon)

constructorNameType :: Text -> NameType
constructorNameType text
  | isSymbolic text = NameConSym
  | otherwise = NameConId

variableNameType :: Text -> NameType
variableNameType text
  | isSymbolic text = NameVarSym
  | otherwise = NameVarId

isSymbolic :: Text -> Bool
isSymbolic text =
  case T.uncons text of
    Just (first, _) -> not (isIdentifierStart first)
    Nothing -> False
  where
    isIdentifierStart character =
      character == '_' || character `elem` ['a' .. 'z'] || character `elem` ['A' .. 'Z'] || character > '\x7f'

-- * Surface types

-- | The checked type as the source syntax that the instance checker reads
-- back, or 'Nothing' for a type without a source form.
surfaceType :: Maybe SourceSpan -> TcType -> Maybe Type
surfaceType sp ty =
  case ty of
    TcTyVar tyVar -> Just (TVar (mkUnqualifiedName NameVarId (tvName tyVar)))
    TcFunTy argument result -> TFun ArrowUnrestricted <$> surfaceType sp argument <*> surfaceType sp result
    TcAppTy function argument -> TApp <$> surfaceType sp function <*> surfaceType sp argument
    TcTyCon tyCon arguments
      | tyConNamespace tyCon == ResolutionNamespaceType ->
          foldl TApp (TCon (tyConNameSyntax sp tyCon) Unpromoted) <$> mapM (surfaceType sp) arguments
      -- A promoted data constructor, such as the @'File@ of
      -- @SymbolicPathX 'OnlyRelative from 'File@.
      | tyConNamespace tyCon == ResolutionNamespaceTerm ->
          foldl TApp (TCon (tyConNameSyntax sp tyCon) Promoted) <$> mapM (surfaceType sp) arguments
    -- A poly-kinded constructor that a use site applied to its kinds, such
    -- as the @Const@ of @b (Const a)@. Source syntax does not spell the
    -- kinds, and the check of the generated declaration infers them again.
    -- A partially applied arrow, as the @(->) r@ of a @Generic1@
    -- representation of @r -> m a@.
    TcArrowTy -> Just (TBuiltinCon BuiltinArrow Unpromoted)
    TcKindedTyCon tyCon _
      | tyConNamespace tyCon == ResolutionNamespaceType ->
          Just (TCon (tyConNameSyntax sp tyCon) Unpromoted)
      | tyConNamespace tyCon == ResolutionNamespaceTerm ->
          Just (TCon (tyConNameSyntax sp tyCon) Promoted)
    -- A type-level literal, such as the help text of @String <?> "name"@.
    TcTyLit literal -> Just $ case literal of
      TyLitNat value -> natLiteral value
      TyLitSymbol value -> symbolLiteral value
      TyLitChar value -> TTypeLit (TypeLitChar value (T.pack (show value)))
    _ -> Nothing

surfacePred :: Maybe SourceSpan -> Pred -> Maybe Type
surfacePred sp predicate =
  case predicate of
    ClassPred classTyCon arguments ->
      foldl TApp (TCon (tyConNameSyntax sp classTyCon) Unpromoted) <$> mapM (surfaceType sp) arguments
    _ -> Nothing
