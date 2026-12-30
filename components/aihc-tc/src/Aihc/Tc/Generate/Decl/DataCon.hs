{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The registration of the constructors and the record selectors of data and
-- newtype declarations.
module Aihc.Tc.Generate.Decl.DataCon
  ( closePromotedDataConKinds,
    predeclareTypeLevelDataConstructors,
    registerDataConstructors,
    registerNewtypeConstructor,
    registerRecordSelectors,
    registerDataConWithResult,
    checkedDataConInfos,
  )
where

import Aihc.Resolve (OperatorFixity (..), PackageId (..), ResolutionNamespace (..), Resolved (..), defaultOperatorFixity)
import Aihc.Tc.Env (CType (..), DataConFieldInfo (..), DataConFieldUnpack (..), DataConInfo (..), DataConSourceForm (..), DataTypeInfo (..), FieldRep (..), TyConFlavor (..), TyConInfo (..), dataConArgTypes)
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Decl.Common (TcBindingResult (..), closeKindVariables, dataConNames, dataDeclArity, missingTypeInfo, mkDeclaredTyCon, newtypeDeclArity, zonkPred)
import Aihc.Tc.Generate.Decl.KindScheme (memberTyVar, splitKindArrows, withKindArguments)
import Aihc.Tc.Generate.Decl.Header (hasOpenKindVariables, storeTyConInfo, typeDeclParamInfos)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetas)
import Aihc.Tc.Kind (ParamInfo (..), TvKindEnv, prenexPolytype, checkRuntimeType, checkSurfaceType, freeTypeVars, freshKindMeta, makeParamEnv, surfaceContextToPreds, expandResultKindArrows, tcTypeKind, unifyKinds, unifyKindsAt, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon)
import Aihc.Tc.Syntax
  ( SourceSpan,
    BangType (..),
    DataConDecl (..),
    DataDecl (..),
    Decl (..),
    FieldDecl (..),
    ForallTelescope (..),
    ForallVis (..),
    GadtBody (..),
    NewtypeDecl (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    TupleFlavor (..),
    TyVarBinder (..),
    Type (..),
    UnqualifiedName (..),
    knownSourceSpan,
    binderHeadName,
    binderHeadParams,
    binderResolved,
    gadtBodyResultType,
    peelDataConSourceSpan,
    recordSelectorNames,
    tyVarBinderKind,
    tyVarBinderName,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Validity (checkSharedFieldResults)
import Aihc.Tc.Wiring (BuiltinDataCon (..))
import Aihc.Tc.Zonk (zonkType)
import Aihc.Tc.Zonk qualified as Zonk
import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, unless, when, zipWithM_, (<=<))
import Data.List (nub, partition)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Close the kinds of the promoted data constructors of a group after the
-- kind generalization of the group. The generalization can make a kind
-- variable for the kind of a type parameter, as @k0@ for the @n@ of @data
-- Result n = OK@. The promoted @'OK@ then has the kind @forall k0 (n ::
-- k0). Result n@. A later group of the component can use @'OK@ before the
-- kinds of the component get their defaults. Without this step, that use
-- sees the parameter @n@ with the rigid kind @k0@, and @'OK :: Result Nat@
-- fails.
closePromotedDataConKinds :: [(Text, Text)] -> Set.Set GlobalName -> TcM ()
closePromotedDataConKinds polyKindOrigins keys = do
  state <- getsDeclarations id
  let promoted = Map.filter (\info -> (packageIdText (tyConPackageId (tciTyCon info)), tyConModuleName (tciTyCon info)) `elem` polyKindOrigins) (Map.restrictKeys (tcsGlobalTyCons state) keys)
  closed <- traverse close promoted
  unless (Map.null closed) $
    modifyDeclarations (\current -> current {tcsGlobalTyCons = closed `Map.union` tcsGlobalTyCons current})
  where
    close info = do
      let Scheme inferred specified predicates body = tciKindScheme info
      inferred' <- mapM zonkBinder inferred
      specified' <- mapM zonkBinder specified
      predicates' <- mapM zonkPred predicates
      body' <- zonkType body >>= keepResultKinds
      let bound = map tvUnique (inferred' <> specified')
          invented = filter ((`notElem` bound) . tvUnique) (closeKindVariables (inferred' <> specified'))
      pure info {tciKindScheme = Scheme inferred' (invented <> specified') predicates' body'}
    zonkBinder variable = (`setTyVarKind` variable) <$> zonkKind (tvKind variable)
    -- The result type of the declaration has no kind arguments. Its type
    -- parameters give them: @'Proxy@ has the kind @forall k (t :: k). Proxy
    -- \@k t@. A use of the constructor then has the kind argument, and an
    -- equation as @type instance Sing \@(Proxy (t :: k)) = SProxy@ finds
    -- its variable @k@.
    keepResultKinds ty =
      case ty of
        TcFunTy argument result -> TcFunTy argument <$> keepResultKinds result
        _ -> withKindArguments (\(ForAll variables predicates _) -> not (null variables) && null predicates) ty

-- | Keep the kind arguments in the result type of a constructor when the
-- kind of the data type has a nested @forall@. With @type T :: (j -> Type)
-- -> forall k. k -> Type@, the function @c :: forall k. k -> Type@ in @c a@
-- can stand for @T f@. The split of @T f a@ into @T f@, the kind of @a@, and
-- @a@ reads the kind arguments (see 'splitKindArgument').
nestedResultKindArguments :: TcType -> TcM TcType
nestedResultKindArguments = withKindArguments (not . null . nestedKindBinders)

predeclareTypeLevelDataConstructors :: Decl -> TcM ()
predeclareTypeLevelDataConstructors declaration =
  case declaration of
    DeclSourceSpan _ inner -> predeclareTypeLevelDataConstructors inner
    DeclTc _ inner -> predeclareTypeLevelDataConstructors inner
    DeclError _ inner -> predeclareTypeLevelDataConstructors inner
    DeclTypeData dataDeclaration -> predeclareTypeLevelDataConstructors (DeclData dataDeclaration)
    DeclData dataDeclaration -> do
      let parentBinder = binderHeadName (dataDeclHead dataDeclaration)
          parentName = unqualifiedNameText parentBinder
          parentArity = dataDeclArity dataDeclaration
      parent <- mkDeclaredTyCon parentBinder parentName parentArity
      mapM_ (predeclareConstructor parent) (dataDeclConstructors dataDeclaration)
    DeclNewtype newtypeDeclaration -> do
      let parentBinder = binderHeadName (newtypeDeclHead newtypeDeclaration)
          parentName = unqualifiedNameText parentBinder
          parentArity = newtypeDeclArity newtypeDeclaration
      parent <- mkDeclaredTyCon parentBinder parentName parentArity
      maybe (pure ()) (predeclareConstructor parent) (newtypeDeclConstructor newtypeDeclaration)
    _ -> pure ()
  where
    predeclareConstructor parent constructor = do
      let fields = dataConSourceFields constructor
          arity = length fields
      names <- dataConNames constructor
      mapM_ (predeclareName parent arity) names
    predeclareName parent arity name = do
      let dataConTyCon =
            mkTyConWithNamespace
              ResolutionNamespaceTerm
              (tyConPackageId parent)
              (tyConModuleName parent)
              name
              arity
      kindScheme <- Scheme [] [] [] <$> freshKindMeta
      storeTyConInfo
        TyConInfo
          { tciName = name,
            tciArity = arity,
            tciTyCon = dataConTyCon,
            tciKindScheme = kindScheme,
            tciFlavor = DataTyCon,
            tciTypeSynonym = Nothing,
            tciInjectivity = Nothing
          }

-- | Register the constructors of a data declaration. The flag tells
-- whether a @type data@ declaration declares them.
registerDataConstructors :: Bool -> (Text, Text) -> DataDecl -> TcM [TcBindingResult]
registerDataConstructors typeData origin dataDecl = do
  let tyBinder = binderHeadName (dataDeclHead dataDecl)
      tyName = unqualifiedNameText tyBinder
  maybeInfo <- lookupDeclaredTyCon tyBinder
  case maybeInfo of
    Nothing -> missingTypeInfo ("data type " <> T.unpack tyName)
    Just info -> do
      -- The kind of the type constructor has all parameter kinds of an open
      -- head. The variables that the head names are not in its scheme.
      let ForAll schemeVariables _ _ = tciKindScheme info
          inScope kind = all (`elem` (map tvName schemeVariables <> map tyVarBinderName (binderHeadParams (dataDeclHead dataDecl)))) (freeTypeVars kind)
          withoutOpenKind binder
            | maybe True inScope (tyVarBinderKind binder) = binder
            | otherwise = binder {tyVarBinderKind = Nothing}
          headBinders
            | hasOpenKindVariables dataDecl = map withoutOpenKind (binderHeadParams (dataDeclHead dataDecl))
            | otherwise = binderHeadParams (dataDeclHead dataDecl)
      (allKindParams, paramInfos) <- typeDeclParamInfos (Just (tciKindScheme info)) headBinders
      -- A visible dependent binder of the kind is a parameter of the
      -- constructors, not a kind parameter.
      let dependentBinders = map (tvUnique . snd) (visibleDependentBinders (tciKindScheme info))
          kindParams = filter (\param -> tvUnique (paramTyVar param) `notElem` dependentBinders) allKindParams
      let writtenTyVars = map paramTyVar paramInfos
      -- Do not instantiate the kind parameters of the scheme. They are in
      -- scope in the constructors, so an implicit parameter of kind @[x]@
      -- shares the @x@ of the declared kind.
      declaredResultKind <- case tciKindScheme info of
        -- The result kind can be a synonym of a kind arrow, as @Effect@ in
        -- @data Empty :: Effect@. Its arrows give parameters too.
        ForAll [] _ _ -> tcTypeKind (TcTyCon (tciTyCon info) (map TcTyVar writtenTyVars)) >>= expandResultKindArrows
        -- The result kind can name a visible dependent binder. The written
        -- parameter at its position stands for it.
        scheme@(ForAll _ _ body) ->
          let dependent =
                Map.fromList
                  [ (tvUnique binder, TcTyVar tyVar)
                  | (position, binder) <- visibleDependentBinders scheme,
                    tyVar <- take 1 (drop position writtenTyVars)
                  ]
           in applySubst dependent . snd . splitKindArrows (length writtenTyVars) <$> (zonkKind body >>= expandResultKindArrows)
      (implicitTyVars, resultKind) <- implicitDataParameters (implicitDependentBinders (tciKindScheme info) (length writtenTyVars)) declaredResultKind
      -- The constructors get the parameters that only the kind gives, so a
      -- GADT result such as @T Bool@ refines the index of @data T :: Type -> Type@.
      let implicitParamInfos = [ParamInfo (tvName tyVar) tyVar (tvKind tyVar) | tyVar <- implicitTyVars]
          tyVars = writtenTyVars <> implicitTyVars
      bindings <- mapM (registerDataCon False (tciTyCon info) kindParams (paramInfos <> implicitParamInfos)) (dataDeclConstructors dataDecl)
      constructors <- concat <$> mapM (checkedDataConInfos False (tciTyCon info)) (dataDeclConstructors dataDecl)
      mapM_ registerTypeLevelDataCon constructors
      selectorBindings <- registerRecordSelectors origin (dataDeclConstructors dataDecl) constructors
      addDataType
        DataTypeInfo
          { dtiName = tyName,
            dtiTyCon = tciTyCon info,
            dtiTyVars = tyVars,
            dtiResultKind = resultKind,
            dtiFlavor = DataTyCon,
            dtiConstructors = constructors,
            dtiAnnotatedRoles = [],
            dtiCType = cTypePragma (dataDeclCTypePragma dataDecl),
            dtiTypeData = typeData
          }
      pure (bindings <> selectorBindings)

-- | An inline GADT kind can give parameters that the data head omits.
-- The list gives, in order, the visible dependent binder at each of these
-- parameters, if any. That binder is the parameter itself, as for a written
-- parameter (see 'typeDeclParamInfos'). In @data D :: forall (n :: Name) ->
-- Proxy n -> Type@, the first parameter is @n@, and the kind of the second
-- parameter names it.
implicitDataParameters :: [Maybe TyVarId] -> TcType -> TcM ([TyVarId], TcType)
implicitDataParameters binders kind =
  case kind of
    TcFunTy argument result -> do
      let (binder, rest) = case binders of
            first : others -> (first, others)
            [] -> (Nothing, [])
      variable <- maybe (setTyVarKind argument <$> freshSkolemTv "$parameter") pure binder
      (variables, resultKind) <- implicitDataParameters rest result
      pure (variable : variables, resultKind)
    _ -> pure ([], kind)

-- | The visible dependent binders of a kind scheme at the parameters after
-- the written ones. See 'implicitDataParameters'.
implicitDependentBinders :: TypeScheme -> Int -> [Maybe TyVarId]
implicitDependentBinders scheme written =
  [Map.lookup position binders | position <- [written ..]]
  where
    binders = Map.fromList (visibleDependentBinders scheme)

registerNewtypeConstructor :: (Text, Text) -> NewtypeDecl -> TcM [TcBindingResult]
registerNewtypeConstructor origin newtypeDecl = do
  let tyBinder = binderHeadName (newtypeDeclHead newtypeDecl)
      tyName = unqualifiedNameText tyBinder
  maybeInfo <- lookupDeclaredTyCon tyBinder
  case maybeInfo of
    Nothing -> missingTypeInfo ("newtype " <> T.unpack tyName)
    Just info -> do
      (allKindParams, writtenParamInfos) <- typeDeclParamInfos (Just (tciKindScheme info)) (binderHeadParams (newtypeDeclHead newtypeDecl))
      -- A visible dependent binder of the kind is a parameter of the
      -- constructor, not a kind parameter. See 'registerDataConstructors'.
      let dependentBinders = map (tvUnique . snd) (visibleDependentBinders (tciKindScheme info))
          kindParams = filter (\param -> tvUnique (paramTyVar param) `notElem` dependentBinders) allKindParams
      -- As for a data type, an inline GADT kind can give parameters that
      -- the newtype head omits.
      let writtenTyVars = map paramTyVar writtenParamInfos
      declaredResultKind <- case tciKindScheme info of
        -- The result kind can be a synonym of a kind arrow, as @Effect@ in
        -- @data Empty :: Effect@. Its arrows give parameters too.
        ForAll [] _ _ -> tcTypeKind (TcTyCon (tciTyCon info) (map TcTyVar writtenTyVars)) >>= expandResultKindArrows
        scheme@(ForAll _ _ body) ->
          let dependent =
                Map.fromList
                  [ (tvUnique binder, TcTyVar tyVar)
                  | (position, binder) <- visibleDependentBinders scheme,
                    tyVar <- take 1 (drop position writtenTyVars)
                  ]
           in applySubst dependent . snd . splitKindArrows (length writtenTyVars) <$> (zonkKind body >>= expandResultKindArrows)
      (implicitTyVars, resultKind) <- implicitDataParameters (implicitDependentBinders (tciKindScheme info) (length writtenTyVars)) declaredResultKind
      let paramInfos = writtenParamInfos <> [ParamInfo (tvName tyVar) tyVar (tvKind tyVar) | tyVar <- implicitTyVars]
      registered <- mapM (registerDataCon True (tciTyCon info) kindParams paramInfos) (newtypeDeclConstructor newtypeDecl)
      let ForAll schemeKindVars _ _ = tciKindScheme info
      aligned <- mapM (alignNewtypeConstructor schemeKindVars implicitTyVars writtenTyVars) registered
      let constructor = fst <$> aligned
          tyVars = maybe writtenTyVars snd aligned
      constructors <- maybe (pure []) (checkedDataConInfos True (tciTyCon info)) (newtypeDeclConstructor newtypeDecl)
      mapM_ (emitError (newtypeConstructorSpan newtypeDecl) . OtherError) (concatMap newtypeConstructorErrors constructors)
      mapM_ registerTypeLevelDataCon constructors
      selectorBindings <- registerRecordSelectors origin (maybeToList (newtypeDeclConstructor newtypeDecl)) constructors
      -- The newtype and its field have one representation, so they have one
      -- kind. Compare the field with the constructor's own result, because
      -- a GADT constructor quantifies its own kind variables.
      forM_ constructors $ \constructorInfo -> do
        constructorResultKind <- tcTypeKind (dciResTy constructorInfo)
        forM_ (dataConArgTypes constructorInfo) $ \fieldType -> do
          fieldKind <- tcTypeKind fieldType
          unifyKindsAt (newtypeConstructorSpan newtypeDecl) constructorResultKind fieldKind
      addDataType
        DataTypeInfo
          { dtiName = tyName,
            dtiTyCon = tciTyCon info,
            dtiTyVars = tyVars,
            dtiResultKind = resultKind,
            dtiFlavor = NewtypeTyCon,
            dtiConstructors = constructors,
            dtiAnnotatedRoles = [],
            dtiCType = cTypePragma (newtypeDeclCTypePragma newtypeDecl),
            dtiTypeData = False
          }
      pure (maybeToList constructor <> selectorBindings)

-- | Give a newtype constructor the variables of the newtype, as GHC does.
-- A GADT constructor quantifies its own variables. The @r@ and @a@ of
-- @IO# :: forall r (a :: TYPE r). ... -> IO# a@ become the variables of
-- @newtype IO# :: forall r. TYPE r -> Type@. Thus the newtype axiom
-- relates the type and the field with one set of binders. The new scheme
-- is the same scheme with other names.
--
-- The first argument gives the variables of the kind scheme of the
-- newtype. A kind argument of the constructor result is at the position
-- of one of them. In @MkT :: forall r. Any \@(TYPE r) -> T \@r@ for
-- @type T :: TYPE r@, only the kind argument gives the @r@ of the newtype.
--
-- The second argument gives the parameters that only the inline kind gives.
-- They have no written name, so they take the names that the constructor
-- writes. The result also gives all parameters of the newtype.
alignNewtypeConstructor :: [TyVarId] -> [TyVarId] -> [TyVarId] -> TcBindingResult -> TcM (TcBindingResult, [TyVarId])
alignNewtypeConstructor schemeKindVars implicitTyVars writtenTyVars result = do
  -- The renaming below does not enter a meta variable. A kind argument of
  -- a field, as the @k@ of @Sing \@k a@, can still be a solved meta
  -- variable. Thus the binder is zonked first.
  maybeBinder <- lookupTermKey (tbKey result) >>= traverse zonkBinder
  -- The kind of a scheme variable can still be a solved meta variable.
  zonkedSchemeKindVars <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) schemeKindVars
  case maybeBinder of
    Just (TcIdBinder (Scheme inferred specified predicates body) closedness)
      | (_, resultType) <- splitFunctionType body,
        -- A bare constructor with kind arguments, as @T \@r@, is not a
        -- 'TcTyCon'. Thus match the full application.
        TcTyConApp _ kindArguments arguments <- resultType,
        Just constructorTyVars <- mapM asTyVar arguments,
        length constructorTyVars == length unnamedHeadTyVars -> do
          let headTyVars =
                writtenTyVars
                  <> zipWith (\implicitTyVar constructorTyVar -> mkTyVarId (tvName constructorTyVar) (tvUnique implicitTyVar) (tvKind implicitTyVar)) implicitTyVars (drop (length writtenTyVars) constructorTyVars)
          constructorKinds <- mapM (zonkKind . tvKind) constructorTyVars
          headKinds <- mapM (zonkKind . tvKind) headTyVars
          let quantified = map tvUnique (inferred <> specified)
              pairs =
                zip constructorTyVars headTyVars
                  <> concat (zipWith matchKindVariables constructorKinds headKinds)
                  <> kindArgumentPairs zonkedSchemeKindVars kindArguments
              renaming =
                Map.fromList
                  [ (tvUnique constructorTyVar, headTyVar)
                  | (constructorTyVar, headTyVar) <- pairs,
                    tvUnique constructorTyVar `elem` quantified
                  ]
              substitution = Map.map TcTyVar renaming
              renameBinder tyVar =
                fromMaybe (setTyVarKind (applySubst substitution (tvKind tyVar)) tyVar) (Map.lookup (tvUnique tyVar) renaming)
              scheme =
                Scheme
                  (map renameBinder inferred)
                  (map renameBinder specified)
                  (map (applySubstPred substitution) predicates)
                  (applySubst substitution body)
          if Map.null renaming
            then pure (result, headTyVars)
            else do
              replaceTermKeyEnvPermanent (tbKey result) (TcIdBinder scheme closedness)
              -- The visible binders of a GADT constructor are binders of
              -- its scheme, thus they get the same names. Without this, a
              -- visible type application of @L :: forall label a. a -> L
              -- label a@ finds no binder of the scheme.
              visible <- lookupConVisibleTyVars (tbKey result)
              forM_ visible (setConVisibleTyVars (tbKey result) . map renameBinder)
              zonkedType <- zonkType (applySubst substitution body)
              pure (result {tbType = zonkedType}, headTyVars)
    _ -> pure (result, unnamedHeadTyVars)
  where
    zonkBinder binder = case binder of
      TcIdBinder (Scheme inferred specified predicates body) closedness -> do
        predicates' <- mapM zonkPred predicates
        body' <- zonkType body
        pure (TcIdBinder (Scheme inferred specified predicates' body') closedness)
      _ -> pure binder
    unnamedHeadTyVars = writtenTyVars <> implicitTyVars
    -- The kind arguments of the result are in the order of the variables
    -- of the kind scheme. A variable at the position of a scheme variable
    -- is that variable.
    kindArgumentPairs kindVars kindArguments
      | length kindArguments == length kindVars =
          concat (zipWith matchKindVariables kindArguments (map TcTyVar kindVars))
      | otherwise = []
    asTyVar argument = case argument of
      TcTyVar tyVar -> Just tyVar
      _ -> Nothing
    -- The variables of the constructor kind at the positions of variables of
    -- the header kind.
    -- A variable also pairs the variables of its kind. In @SWrapSing ::
    -- forall k (a :: k) (ws :: WrappedSing a)@, only the kind of @a@ names
    -- @k@, and a kind argument of a field can name it too.
    matchKindVariables constructorKind headKind =
      case (constructorKind, headKind) of
        (TcTyVar constructorTyVar, TcTyVar headTyVar) ->
          (constructorTyVar, headTyVar) : matchKindVariables (tvKind constructorTyVar) (tvKind headTyVar)
        (TcTyConApp left leftKinds leftArguments, TcTyConApp right rightKinds rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              concat (zipWith matchKindVariables (pairedLeft leftKinds rightKinds) (pairedRight leftKinds rightKinds))
                <> concat (zipWith matchKindVariables leftArguments rightArguments)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          matchKindVariables leftArgument rightArgument <> matchKindVariables leftResult rightResult
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
          matchKindVariables leftFunction rightFunction <> matchKindVariables leftArgument rightArgument
        _ -> []
    pairedLeft leftKinds rightKinds = map fst (pairedKindArguments leftKinds rightKinds)
    pairedRight leftKinds rightKinds = map snd (pairedKindArguments leftKinds rightKinds)

-- | The source span of a newtype's constructor, if the parser gave one.
-- | The reasons that a newtype constructor is not valid, as GHC gives
-- them. A newtype and its field have one representation, so the
-- constructor cannot force the field, store a dictionary, hide a type, or
-- refine the result type.
newtypeConstructorErrors :: DataConInfo -> [String]
newtypeConstructorErrors constructor =
  [ "a newtype constructor cannot have a strictness annotation, but " <> name <> " has one"
  | any (\field -> dcfiBang field || dcfiLazy field) (dciFields constructor)
  ]
    <> [ "a newtype constructor cannot have a context in its type, but " <> name <> " has one"
       | not (null (dciTheta constructor))
       ]
    <> [ "a newtype constructor cannot have existential type variables, but " <> name <> " has some"
       | not (null existentials)
       ]
    <> [ "the result type of the newtype constructor " <> name <> " must be the newtype applied to distinct type variables"
       | not refinesNothing
       ]
  where
    name = T.unpack (dciName constructor)
    -- A kind variable of a universal variable is not in the result type
    -- but it is not existential.
    existentials =
      [ tyVar
      | tyVar <- dciExTyVars constructor,
        not (any (typeMentionsTyVar tyVar . tvKind) (dciUnivTyVars constructor))
      ]
    refinesNothing =
      case collectTypeApplications (dciResTy constructor) of
        (TcTyConApp _ _ arguments, applied) ->
          let variables = [tvUnique tyVar | TcTyVar tyVar <- arguments <> applied]
           in length variables == length (arguments <> applied) && length (nub variables) == length variables
        _ -> True

newtypeConstructorSpan :: NewtypeDecl -> Maybe SourceSpan
newtypeConstructorSpan = dataConSpan <=< newtypeDeclConstructor
  where
    dataConSpan (DataConSourceSpan annotation inner) = knownSourceSpan annotation <|> dataConSpan inner
    dataConSpan _ = Nothing

-- | The C type a @CTYPE@ pragma names.
--
-- The parser keeps the pragma as its source text, which holds one or two
-- string literals: the C type, optionally preceded by the header that
-- declares it.  A pragma with any other shape names nothing.
cTypePragma :: Maybe Pragma -> Maybe CType
cTypePragma maybePragma = do
  pragma <- maybePragma
  let text = case pragmaType pragma of
        PragmaUnknown raw -> raw
        _ -> pragmaRawText pragma
  case quotedStrings text of
    [name] -> Just CType {cTypeHeader = Nothing, cTypeName = name}
    [header, name] -> Just CType {cTypeHeader = Just header, cTypeName = name}
    _ -> Nothing
  where
    quotedStrings text =
      case T.breakOn "\"" text of
        (_, rest)
          | T.null rest -> []
          | otherwise ->
              let (literal, remaining) = T.breakOn "\"" (T.drop 1 rest)
               in if T.null remaining then [] else literal : quotedStrings (T.drop 1 remaining)

registerTypeLevelDataCon :: DataConInfo -> TcM ()
registerTypeLevelDataCon constructor = do
  isFamily <- isTypeFamilyTyCon
  let name = dciName constructor
      fieldTypes = dataConArgTypes constructor
      arity = length fieldTypes
      (packageId, moduleName') = dciOrigin constructor
      dataConTyCon = mkTyConWithNamespace ResolutionNamespaceTerm packageId moduleName' name arity
      -- An equality of the context that gives a universal variable its
      -- value goes into the kind, as in GHC. The GADT constructor @M1 :: M
      -- 'A 'KR@ has the context @(f ~ 'A, t ~ 'KR)@, and the promoted
      -- @'M1@ has the kind @M 'A 'KR@, not @forall f t. M f t@. A use of a
      -- kind does not solve its context, thus without this step a match on
      -- @'M1@ cannot refine the kind variables of the index.
      --
      -- An equality of two applications of one constructor gives the
      -- equalities of its arguments. The constructor @VZ :: TyVar (x -> xs)
      -- x@ of @data TyVar (d :: Type) (k :: TYPE r)@ has the context @TYPE r
      -- ~ Type@, and the promoted @'VZ@ has the kind @TyVar \@LiftedRep (x
      -- -> xs) x@. A type family is not injective, thus @F a ~ F b@ does
      -- not give @a ~ b@, and the equality stays in the context.
      (values, theta) = List.foldl' universalValue (Map.empty, []) (dciTheta constructor)
      universalValue (found, kept) predicate =
        case applySubstPred found predicate of
          EqPred left right
            | Just value <- universalEquality left right -> bindValue found kept value
            | Just value <- universalEquality right left -> bindValue found kept value
            | Just pairs <- argumentEqualities left right,
              all (\(a, b) -> a == b || isJust (universalEquality a b) || isJust (universalEquality b a)) pairs ->
                List.foldl' universalValue (found, kept) [EqPred a b | (a, b) <- pairs, a /= b]
          other -> (found, kept <> [other])
      universalEquality left value = case left of
        TcTyVar variable
          | any (sameTyVar variable) (dciUnivTyVars constructor),
            not (typeMentionsTyVar variable value) ->
              Just (variable, value)
        _ -> Nothing
      bindValue found kept (variable, value) =
        let single = Map.singleton (tvUnique variable) value
         in (Map.insert (tvUnique variable) value (Map.map (applySubst single) found), map (applySubstPred single) kept)
      argumentEqualities left right = case (left, right) of
        (TcTyConApp leftCon leftKinds leftArguments, TcTyConApp rightCon rightKinds rightArguments)
          | leftCon == rightCon,
            not (isFamily leftCon),
            length leftKinds == length rightKinds,
            length leftArguments == length rightArguments ->
              Just (zip (leftKinds <> leftArguments) (rightKinds <> rightArguments))
        _ -> Nothing
      univTyVars = filter (\tyVar -> Map.notMember (tvUnique tyVar) values) (dciUnivTyVars constructor)
  -- A kept binder can have a kind that names a variable with a value, as
  -- the @a :: TYPE r@ of a constructor with the context @TYPE r ~ Type@.
  let substituteKind tyVar = setTyVarKind (applySubst values (tvKind tyVar)) tyVar
      kindScheme =
        specifiedScheme
          (map substituteKind (univTyVars <> dciExTyVars constructor))
          theta
          (applySubst values (foldr TcFunTy (dciResTy constructor) fieldTypes))
      info =
        TyConInfo
          { tciName = name,
            tciArity = arity,
            tciTyCon = dataConTyCon,
            tciKindScheme = kindScheme,
            tciFlavor = DataTyCon,
            tciTypeSynonym = Nothing,
            tciInjectivity = Nothing
          }
  storeTyConInfo info

-- | Register the selector of each record field. The resolver gives the
-- selector name of a duplicate record field, and any other label is its
-- own selector name.
registerRecordSelectors :: (Text, Text) -> [DataConDecl] -> [DataConInfo] -> TcM [TcBindingResult]
registerRecordSelectors origin declarations constructors = do
  family <- isTypeFamilyTyCon
  let -- The existential variables that the result type fixes after the
      -- equalities of the context are applied. A variable is fixed when a
      -- constructor argument or a type application reaches it, and no
      -- occurrence of it is under a type family application: @F x@ does
      -- not fix @x@, as in GHC. The System FC desugarer projects each
      -- fixed variable out of the context equality along such a path.
      determinedExistentials constructor =
        filter (fixedBy family (selectorResultType constructor)) (dciExTyVars constructor)
  forM_ (Map.toList (selectors determinedExistentials)) $ \(label, fields) ->
    checkSharedFieldResults label [(constructor, selectorResultType constructor) | (constructor, _) <- reverse fields]
  mapM (registerSelector determinedExistentials) (Map.toList (selectors determinedExistentials))
  where
    -- A field whose type mentions an existential variable has no selector.
    -- The constructor context does not reach the selector type. An
    -- equality of the context that gives a universal variable its value
    -- does reach it, as in GHC: @WithSetup :: { wsSetup :: ModelConc n x }
    -- -> Program (WithSetup x) n a@ of @dejafu@ has the context @pty ~
    -- WithSetup x@. The result type @Program (WithSetup x) n a@ then
    -- names @x@, and the selector has the type @Program (WithSetup x) n a
    -- -> ModelConc n x@.
    --
    -- Only a GADT result type gives such an equality. An equality that the
    -- source writes in the context of a constructor with the usual syntax
    -- does not reach the selector type, as in GHC. In @data ExprBuilder t
    -- st fs = forall fm. (fs ~ Flags fm) => SB {sbExprCounter :: ...}@ of
    -- @what4@, the selector has the type @ExprBuilder t st fs -> ...@.
    selectors determinedExistentials =
      Map.fromListWith
        (++)
        [ (label, [(constructor, field)])
        | constructor <- constructors,
          let determined = determinedExistentials constructor,
          field <- dciFields constructor,
          not (any (\tyVar -> typeMentionsTyVar tyVar (dcfiType field) && not (any (sameTyVar tyVar) determined)) (dciExTyVars constructor)),
          Just label <- [dcfiLabel field]
        ]
    selectorNames = recordSelectorNames declarations
    gadtSyntax = any (isGadtCon . peelDataConSourceSpan) declarations
    isGadtCon declaration = case declaration of
      GadtCon {} -> True
      _ -> False
    -- The value that an equality of the context gives a universal variable.
    --
    -- A universal variable that the signature writes is not a variable of
    -- the GADT result: its equality is a written context. In @CustomEq ::
    -- (m1 ~ 'Custom s, ..) => .. -> CustomEq m1 m2@ of @lsp-types@, the
    -- selector has the type @CustomEq m1 m2 -> ..@, as in GHC.
    universalValues constructor =
      Map.fromList
        [ (tvUnique variable, value)
        | gadtSyntax,
          EqPred (TcTyVar variable) value <- dciTheta constructor,
          any (sameTyVar variable) (dciUnivTyVars constructor),
          not (any (sameTyVar variable) (fromMaybe [] (dciVisibleTyVars constructor)))
        ]
    selectorResultType constructor = applySubst (universalValues constructor) (dciResTy constructor)
    registerSelector determinedExistentials (label, (constructor, field) : _) = do
      let values = universalValues constructor
      -- The selector quantifies its own variable for each existential
      -- variable that the result type names. The variable of the
      -- constructor belongs to a match on it, and the desugared selector
      -- relates the two by the equality of the context.
      renamed <- forM (determinedExistentials constructor) $ \tyVar -> freshSkolemTvOfKind (tvName tyVar) (tvKind tyVar)
      let renaming = Map.fromList (zip (map tvUnique (determinedExistentials constructor)) (map TcTyVar renamed))
          universals = filter (\tyVar -> Map.notMember (tvUnique tyVar) values) (dciUnivTyVars constructor)
          -- A visible type application of the selector skips the variables
          -- that the constructor signature does not write, as for the
          -- constructor. In @Field :: {unField :: Interpret t x} -> Field t
          -- x@ with @t :: Atom d Type@, the variable @d@ is inferred.
          (inferred, specified) = case dciVisibleTyVars constructor of
            Just visible -> break (`elem` map tvUnique visible) (map tvUnique universals)
            Nothing -> ([], map tvUnique universals)
          scheme =
            Scheme
              (filter ((`elem` inferred) . tvUnique) universals)
              (filter ((`elem` specified) . tvUnique) universals <> renamed)
              []
              (applySubst renaming (TcFunTy (selectorResultType constructor) (dcfiType field)))
      let binder = TcIdBinder scheme Closed
          selector = Map.findWithDefault label label selectorNames
          selectorKey = originTermKey origin selector
      extendTermKeyEnvPermanent selectorKey binder
      zonkedType <- zonkType (schemeToType scheme)
      pure (TcBindingResult selectorKey selector zonkedType)
    registerSelector _ (label, []) =
      abortTc ("record selector has no fields: " <> T.unpack label)

-- | Whether a type fixes a variable: a constructor argument or a type
-- application reaches it, and no occurrence of it is under a type family
-- application. See 'registerRecordSelectors'.
fixedBy :: (TyCon -> Bool) -> TcType -> TyVarId -> Bool
fixedBy family ty variable = reached ty && not (underFamily ty)
  where
    reached current =
      case current of
        TcTyVar other -> sameTyVar variable other
        TcTyCon tyCon arguments -> not (family tyCon) && any reached arguments
        TcAppTy function argument -> reached function || reached argument
        _ -> False
    underFamily current =
      case current of
        TcTyCon tyCon arguments
          | family tyCon -> typeMentionsTyVar variable current
          | otherwise -> any underFamily arguments
        TcAppTy function argument -> underFamily function || underFamily argument
        TcFunTy argument result -> underFamily argument || underFamily result
        _ -> False

-- | Register a single data constructor as a polymorphic binding.
-- Returns the binding result for the constructor.
registerDataCon :: Bool -> TyCon -> [ParamInfo] -> [ParamInfo] -> DataConDecl -> TcM TcBindingResult
registerDataCon isNewtype tc kindParams paramInfos =
  -- The variables of the header do not scope over a GADT constructor
  -- signature, as in GHC. In @data C m where N :: C (m :: Method D 'N)@,
  -- the @m@ of the signature is a new variable, not the header @m@.
  registerDataConWithResult isNewtype (map paramName (kindParams <> paramInfos)) (kindParams <> paramInfos) (TcTyCon tc (map (TcTyVar . paramTyVar) paramInfos))

-- | The first argument is 'True' for a newtype constructor. The second
-- argument gives the parameter names that a GADT constructor signature
-- cannot see.
registerDataConWithResult :: Bool -> [Text] -> [ParamInfo] -> TcType -> DataConDecl -> TcM TcBindingResult
registerDataConWithResult isNewtype gadtHiddenNames paramInfos resTy con = case con of
  DataConSourceSpan _ inner -> registerDataConWithResult isNewtype gadtHiddenNames paramInfos resTy inner
  PrefixCon _ forallVars context conName args ->
    registerH98DataCon forallVars context (Just conName) (unqualifiedNameText conName) (map bangType args)
  InfixCon _ forallVars context lhs conName rhs ->
    registerH98DataCon forallVars context (Just conName) (unqualifiedNameText conName) (map bangType [lhs, rhs])
  RecordCon _ forallVars context conName fields ->
    registerH98DataCon forallVars context (Just conName) (unqualifiedNameText conName) (map bangType (recordBangFields fields))
  TupleCon _ forallVars context flavor fields ->
    registerBuiltinDataCon forallVars context (BuiltinTupleCon flavor (length fields)) (map bangType fields)
  UnboxedSumCon _ forallVars context alternative arity field ->
    registerBuiltinDataCon forallVars context (BuiltinUnboxedSumCon alternative arity) [bangType field]
  ListCon _ forallVars context _ ->
    registerBuiltinDataCon forallVars context BuiltinNilCon []
  GadtCon _ forallBinders context names body -> do
    explicitParams <- makeParamEnv (concatMap forallTelescopeBinders forallBinders)
    -- The kind variables of a GADT header do not scope over the
    -- constructor signatures. Thus, the @x@ of
    -- @Cons :: p x -> All p (x ': xs)@ is a new variable, also when
    -- @data All :: (x -> Type) -> [x] -> Type@ names a kind variable @x@.
    let explicitNames = map paramName (explicitParams <> gadtVisibleParams)
        implicitNames = filter (`notElem` explicitNames) (nub (concatMap freeTypeVars (gadtBodyResultType body : gadtBodyArgTypes body <> context)))
    implicitParams <- forM implicitNames $ \name -> do
      variable <- freshSkolemTv name
      kind <- freshKindMeta
      pure (ParamInfo name (setTyVarKind kind variable) kind)
    let constructorParams = explicitParams <> implicitParams
        constructorEnv =
          Map.fromList
            [ (paramName param, (paramTyVar param, paramKind param))
            | param <- constructorParams
            ]
            <> gadtVisibleEnv
        rawConstructorTyVars = map paramTyVar constructorParams
    let resultSurfTy = gadtBodyResultType body
        argSurfTys = gadtBodyArgTypes body
    -- The written result is the declared type, so its kind follows from
    -- the kind of that type. An UnliftedNewtypes result, as @W :: Word# -> W@
    -- for @newtype W :: TYPE 'WordRep@, is not of kind Type. The kind
    -- variables of the result are the constructor's own variables, as the
    -- @r@ of @Maybe# :: forall r (a :: TYPE r). (# (# #) | a #) -> Maybe# a@.
    writtenResultKind <- freshKindMeta
    rawGadtResTy <- checkSurfaceType constructorEnv resultSurfTy writtenResultKind
    -- A polytype field has the prenex form of a signature (see
    -- 'checkedFieldType').
    rawGadtArgTys <- mapM (checkedFieldType constructorEnv) argSurfTys
    rawPredicates <- surfaceContextToPreds constructorEnv context
    -- A field must have a fixed runtime representation, as in GHC. An
    -- open representation of a field thus becomes LiftedRep before the
    -- result claims it. In @Kon :: k -> Atom d k@ for @data Atom (d ::
    -- Type) (k :: TYPE r)@, the field @k@ gets the kind 'Type', and the
    -- result is @Atom \@LiftedRep d k@. Otherwise the result gives @k@ the
    -- kind @TYPE r@ of the declaration, and the field has no fixed
    -- representation.
    --
    -- A newtype field has the representation of the newtype, as with
    -- UnliftedNewtypes. In @MkN :: a -> N a@ for @newtype N (a :: TYPE r)
    -- :: TYPE r@, the field keeps the representation @r@.
    unless isNewtype (mapM_ defaultFieldRepresentation rawGadtArgTys)
    renaming <- claimResultKinds rawConstructorTyVars resTy rawGadtResTy
    -- The renaming does not enter a solved meta variable, as the kind
    -- argument of @Sing \@k a@ in a field. Thus the parts are zonked first.
    zonkedResTy <- zonkType rawGadtResTy
    zonkedArgTys <- mapM zonkType rawGadtArgTys
    zonkedPredicates <- mapM Zonk.zonkPred rawPredicates
    constructorTyVars <-
      forM [tyVar | tyVar <- rawConstructorTyVars, tvUnique tyVar `Map.notMember` renaming] $ \tyVar -> do
        kind <- zonkKind (tvKind tyVar)
        pure (setTyVarKind (applySubst renaming kind) tyVar)
    let gadtResTy = applySubst renaming zonkedResTy
        gadtArgTys = map (applySubst renaming) zonkedArgTys
        writtenPredicates = map (applySubstPred renaming) zonkedPredicates
    -- Under PolyKinds, the signature can leave the kind of a variable open.
    -- An example is @GEQ :: GOrdering t t@ for
    -- @type GOrdering :: k -> k -> Type@. GHC quantifies such a kind as an
    -- inferred binder, @forall {k} (t :: k)@, and does not default it.
    -- This applies only when the head kinds are complete. Without a kind
    -- signature, the open kinds can belong to the kind of the data type,
    -- which the rest of the declaration group can still change.
    polyKinds <- constructorPolyKinds names
    headKinds <- mapM (zonkKind . paramKind) paramInfos
    when (polyKinds && all (null . collectMetaVars) headKinds) (generalizeKindMetas AllKindMetas constructorTyVars)
    constructorTyVars' <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) constructorTyVars
    (universalTyVars, refinementPredicates, universalResTy) <- rejigGadtResult resTy gadtResTy
    keptResTy <- nestedResultKindArguments universalResTy
    let predicates = refinementPredicates <> writtenPredicates
        conTy = foldr TcFunTy keptResTy gadtArgTys
        candidateTyVars = filter (`notElem` universalTyVars) (paramVarIds <> constructorTyVars')
        quantifiedTyVars = universalTyVars <> filter (\tyVar -> typeMentionsTyVar tyVar conTy || any (predicateMentionsTyVar tyVar) predicates) candidateTyVars
        -- GHC gives a GADT constructor the binders its own signature
        -- writes: the explicit forall, or else the free variables of the
        -- signature. The data head is not part of that signature, so a
        -- head variable that the signature does not name (the @k1@ of
        -- @data (a :: k1) :~~: (b :: k2) where HRefl :: a :~~: a@) is
        -- inferred, and a visible type application skips it.
        --
        -- The binders keep their dependency order (see
        -- 'withInventedKindVariables'), because System FC applies the
        -- constructor to its type arguments in this order. Thus only the
        -- unwritten binders in front of the first written one become
        -- inferred.
        writtenNames
          | null forallBinders = concatMap freeTypeVars (context <> argSurfTys <> [resultSurfTy])
          | otherwise = map paramName explicitParams
        writtenUniques = [tvUnique tyVar | name <- writtenNames, Just (tyVar, _) <- [Map.lookup name constructorEnv]]
        (inferredTyVars, unslottedTyVars) = break ((`elem` writtenUniques) . tvUnique) (closeKindVariables quantifiedTyVars)
        -- The binder of a visible @forall@ takes a required type argument.
        -- All such binders come before the fields, thus the slot of a
        -- binder is the number of visible binders before it (see
        -- 'tvRequiredSlot').
        requiredSlots =
          Map.fromList
            ( zip
                [ tvUnique (paramTyVar param)
                | (param, ForallVisible) <- zip explicitParams (concatMap (\telescope -> map (const (forallTelescopeVisibility telescope)) (forallTelescopeBinders telescope)) forallBinders)
                ]
                [0 :: Int ..]
            )
        withRequiredSlot tyVar = setTyVarRequiredSlot (Map.lookup (tvUnique tyVar) requiredSlots) tyVar
        specifiedTyVars = map withRequiredSlot unslottedTyVars
        gadtScheme = Scheme inferredTyVars specifiedTyVars predicates conTy
        -- A visible type application instantiates the written binders in
        -- the written order, as in GHC. The scheme can have them in
        -- another order, and it can have unwritten universal variables
        -- among them.
        schemeTyVars = inferredTyVars <> specifiedTyVars
        visibleTyVars = [tyVar | unique <- nub writtenUniques, tyVar <- schemeTyVars, tvUnique tyVar == unique]
    mapM_ (\n -> extendResolvedTermEnvPermanent n (TcIdBinder gadtScheme Closed)) names
    -- Each GADT constructor keeps its visible binders, also when they are
    -- the specified binders. Template Haskell uses them to find the
    -- universal variables that the signature does not write.
    forM_ names $ \n -> do
      constructorKey <- resolvedUnqualifiedTermKey n
      setConVisibleTyVars constructorKey visibleTyVars
    case names of
      (n : _) -> do
        constructorKey <- resolvedUnqualifiedTermKey n
        zonkedTy <- zonkType conTy
        pure (TcBindingResult constructorKey (unqualifiedNameText n) zonkedTy)
      [] -> abortTc "a GADT constructor form declares no constructor name"
  where
    paramEnv =
      Map.fromList
        [ (paramName param, (paramTyVar param, paramKind param))
        | param <- paramInfos
        ]
    paramVarIds = map paramTyVar paramInfos
    gadtVisibleParams = filter ((`notElem` gadtHiddenNames) . paramName) paramInfos
    gadtVisibleEnv =
      Map.fromList
        [ (paramName param, (paramTyVar param, paramKind param))
        | param <- gadtVisibleParams
        ]
    -- The module that declares the constructor decides on PolyKinds.
    constructorPolyKinds names = case names of
      name : _
        | Just Resolved {resolutionTarget = EntityGlobal global} <- binderResolved name ->
            isPolyKindOrigin (packageIdText (globalNamePackage global), globalNameModule global)
      _ -> pure False
    -- A built-in form declares the constructor the wiring already names,
    -- so the declaration binds that name rather than spelling one.
    registerBuiltinDataCon forallVars context builtin fieldTypes = do
      wired <- wiredBuiltinDataCon builtin
      registerH98DataCon forallVars context Nothing (tyConName wired) fieldTypes

    -- A constructor the source names is keyed by its resolver identity.
    -- A built-in form spells no name of its own, so the wiring names the
    -- constructor and the declared type gives it its identity.
    registerH98DataCon forallVars context maybeName name fieldTypes = do
      constructorParams <- makeParamEnv forallVars
      let constructorEnv =
            Map.fromList
              [ (paramName param, (paramTyVar param, paramKind param))
              | param <- constructorParams
              ]
              <> paramEnv
          rawConstructorTyVars = map paramTyVar constructorParams
      rawArgTys <- mapM (checkedFieldType constructorEnv) fieldTypes
      rawPredicates <- surfaceContextToPreds constructorEnv context
      -- Under PolyKinds, the fields can leave the kind of an existential
      -- variable open. An example is the @m@ of @forall m. C (SMethod m)@
      -- for @data SMethod (m :: Method f t)@. GHC quantifies the open kind
      -- variables, as for a GADT constructor: @C :: forall {f} {t} (m ::
      -- Method f t). SMethod m -> T@. Without a kind signature, the open
      -- kinds can belong to the kind of the data type, so they stay open.
      polyKinds <- maybe (pure False) (constructorPolyKinds . pure) maybeName
      headKinds <- mapM (zonkKind . paramKind) paramInfos
      when (polyKinds && all (null . collectMetaVars) headKinds) (generalizeKindMetas AllKindMetas rawConstructorTyVars)
      constructorTyVars <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) rawConstructorTyVars
      argTys <- mapM zonkType rawArgTys
      predicates <- mapM Zonk.zonkPred rawPredicates
      keptResTy <- nestedResultKindArguments resTy
      let conTy = foldr TcFunTy keptResTy argTys
          scheme = specifiedScheme (closeKindVariables (paramVarIds <> constructorTyVars)) predicates conTy
      constructorKey <-
        case maybeName of
          Just sourceName -> do
            extendResolvedTermEnvPermanent sourceName (TcIdBinder scheme Closed)
            resolvedUnqualifiedTermKey sourceName
          Nothing ->
            case resTy of
              TcTyCon resultTyCon _ -> do
                extendTyConTermEnvPermanent resultTyCon name (TcIdBinder scheme Closed)
                pure (tyConMemberTermKey resultTyCon name)
              _ -> abortTc ("a built-in constructor form declares no type constructor: " <> T.unpack name)
      zonkedTy <- zonkType (schemeToType scheme)
      pure (TcBindingResult constructorKey name zonkedTy)

-- | Give an open representation of a field the representation LiftedRep.
-- See the GADT case of 'registerDataConWithResult'.
defaultFieldRepresentation :: TcType -> TcM ()
defaultFieldRepresentation field = do
  kind <- tcTypeKind field >>= zonkKind
  case kind of
    KTYPE (TcMetaTv meta) -> do
      kinds <- getKinds
      writeMetaTv meta (liftedRep kinds)
    _ -> pure ()

-- | Give the open kinds of a written GADT result the kind variables of the
-- declared result, as GHC does. In @SCons :: SList (x ': xs)@ for @data
-- SList :: [k] -> Type@, the written result is @SList \@k1 (x ': xs)@ with
-- an open @k1@. The kind argument is a variable, thus it is the kind
-- variable @k@ of the declaration, and @x :: k@. Otherwise the constructor
-- gets a kind variable of its own and the kind equality @[k] ~ [k1]@. A
-- match then gives a heterogeneous equality, and the type of a recursive
-- call in the alternative is ill-kinded.
--
-- Only an open kind meta takes a declared kind variable, and each declared
-- kind variable is taken one time. In @HRefl :: a :~~: a@ for @data (a ::
-- k1) :~~: (b :: k2)@, the first @a@ takes @k1@. The second position then
-- has the kind @k1@, not a meta, and the kind equality @k2 ~ k1@ stays.
--
-- A variable of the constructor's own signature takes a declared kind
-- variable in the same way, as the @s@ and @t@ of @(:%&:) :: forall s t
-- ... . SSigma (sfst ':&: snd :: Sigma s t)@ for @data SSigma :: forall s
-- t. Sigma s t -> Type@. The result renames such a variable to the
-- declared one. Otherwise a match gives the kind equality @Sigma s t ~
-- Sigma s1 t1@ that no given states.
claimResultKinds :: [TyVarId] -> TcType -> TcType -> TcM (Map.Map Unique TcType)
claimResultKinds constructorTyVars declaredResTy writtenResTy =
  case (declaredResTy, writtenResTy) of
    (TcTyCon declaredCon declaredArgs, TcTyCon writtenCon writtenArgs)
      | declaredCon == writtenCon,
        length declaredArgs == length writtenArgs ->
          snd <$> foldM claimArgument (Set.empty, Map.empty) (zip declaredArgs writtenArgs)
    _ -> pure Map.empty
  where
    constructorUniques = Set.fromList (map tvUnique constructorTyVars)
    claimArgument claimed (declaredArg, writtenArg) = do
      declaredKind <- tcTypeKind declaredArg >>= zonkKind
      writtenKind <- tcTypeKind writtenArg >>= zonkKind
      claimKind claimed declaredKind (applySubst (snd claimed) writtenKind)
    claimKind claimed@(taken, renaming) declared written =
      case (declared, written) of
        (TcTyVar kindVariable, TcMetaTv meta)
          | tvUnique kindVariable `Set.notMember` taken -> do
              writeMetaTv meta declared
              pure (Set.insert (tvUnique kindVariable) taken, renaming)
        (TcTyVar kindVariable, TcTyVar constructorVariable)
          | tvUnique kindVariable `Set.notMember` taken,
            tvUnique constructorVariable `Set.member` constructorUniques,
            tvUnique constructorVariable `Map.notMember` renaming,
            tvUnique constructorVariable /= tvUnique kindVariable -> do
              -- The kinds of the two variables pair too: the @k@ of @(a ::
              -- k)@ in @SWrapSing@ is the declared @k@.
              let renamed = (Set.insert (tvUnique kindVariable) taken, Map.insert (tvUnique constructorVariable) declared renaming)
              declaredKind <- zonkKind (tvKind kindVariable)
              writtenKind <- zonkKind (tvKind constructorVariable)
              claimKind renamed declaredKind (applySubst (snd renamed) writtenKind)
        -- Kind arguments pair when both sides keep them.
        (TcTyConApp left leftKinds leftArgs, TcTyConApp right rightKinds rightArgs)
          | left == right,
            length leftArgs == length rightArgs ->
              foldM (\current (leftArg, rightArg) -> claimKind current leftArg rightArg) claimed (pairedKindArguments leftKinds rightKinds <> zip leftArgs rightArgs)
        (TcFunTy leftArg leftResult, TcFunTy rightArg rightResult) -> do
          afterArg <- claimKind claimed leftArg rightArg
          left' <- zonkKind leftResult
          right' <- zonkKind rightResult
          claimKind afterArg left' right'
        _ -> pure claimed

-- | Give a GADT constructor the GHC representation: the result type is the
-- data type applied to distinct universal variables, and every index that the
-- declaration refines becomes an equality predicate. @Refl :: Equal a a@
-- therefore has the type @forall a b. (b ~ a) => Equal a b@, so a match on the
-- constructor binds the equality that the alternative body casts with.
--
-- The declared result of a data family instance is the instance head, which
-- can have indices that are not variables. Each variable of the head is then
-- a parameter, and the matching part of the written result is its index.
-- Thus, @Scale :: a -> M Scale () a@ in @data instance M Scale xl a@ has the
-- type @forall xl a. (xl ~ ()) => a -> M Scale xl a@, as in GHC.
--
-- The rejig applies when each head variable occurs once and the written
-- result matches the head. Otherwise the constructor keeps the written
-- result type.
rejigGadtResult :: TcType -> TcType -> TcM ([TyVarId], [Pred], TcType)
rejigGadtResult declaredResTy writtenResTy =
  case (declaredResTy, writtenResTy) of
    (TcTyCon declaredTyCon declaredArgs, TcTyCon writtenTyCon writtenArgs)
      | declaredTyCon == writtenTyCon,
        length declaredArgs == length writtenArgs,
        Just params <- concat <$> mapM headTyVars declaredArgs,
        distinctTyVars params,
        Just matched <- matchTypes declaredArgs writtenArgs,
        Just indices <- mapM (\param -> (,) param <$> Map.lookup (tvUnique param) matched) params -> do
          (universals, predicates) <- rejigIndices [] indices
          let renaming = Map.fromList (zip (map tvUnique params) (map TcTyVar universals))
          pure (universals, predicates, TcTyCon writtenTyCon (map (applySubst renaming) declaredArgs))
    _ -> pure ([], [], writtenResTy)
  where
    -- The variables of a head argument, from left to right. A head
    -- argument with a quantified or qualified type has no such list.
    headTyVars ty = case ty of
      TcTyVar tyVar -> Just [tyVar]
      TcTyConApp _ kindArgs args -> concat <$> mapM headTyVars (kindArgs <> args)
      TcFunTy argument result -> (<>) <$> headTyVars argument <*> headTyVars result
      TcAppTy function argument -> (<>) <$> headTyVars function <*> headTyVars argument
      TcArrowTy -> Just []
      TcTyLit _ -> Just []
      TcMetaTv _ -> Nothing
      TcForAllTy _ _ -> Nothing
      TcQualTy _ _ -> Nothing
    distinctTyVars tyVars = length (nub (map tvUnique tyVars)) == length tyVars

-- | Walk the written result indices left to right. An index that is a variable
-- no earlier index has claimed becomes the universal variable for that
-- position. Every other index becomes a fresh universal variable and an
-- equality with the written index.
--
-- The fresh variable takes the kind the data type declares for the
-- position, with the type's kind parameters read off the claimed positions.
-- @HRefl :: forall k (a :: k). a :~~: a@ over @data (a :: k1) :~~: (b :: k2)@
-- therefore gets @b :: k2@ rather than @b :: k@, and the kind equality
-- @k2 ~ k@ joins the index equality @b ~ a@, so a match at two different
-- kinds still instantiates the constructor.
--
-- The kind parameters of the data type come before the positions, as in
-- GHC. Thus a kind parameter claims its variable first, and each variable
-- belongs to one kind parameter at most. In @P :: forall k (a :: k). P k a@
-- for @data P j (a :: k)@, the variable @k@ is the kind parameter. The
-- position @j@ gets a fresh universal variable and the equality @j ~ k@.
-- In @E :: forall k (a :: k) (b :: k). E a b@ for @data E (a :: k1) (b ::
-- k2)@, the variable @k@ is @k1@, and @b@ gets the equality @k2 ~ k@.
rejigIndices :: [TyVarId] -> [(TyVarId, TcType)] -> TcM ([TyVarId], [Pred])
rejigIndices initialClaimed indices = do
  -- Read the kind parameters from all claimed indices first. An earlier
  -- index can have a kind that only a later index fixes, as the @[x]@ of
  -- @Zero :: Index (x ': xs) x@ for @data Index :: [x] -> x -> Type@.
  initialKindParams <- foldM claimIndex Map.empty (claimedIndices (map tvUnique initialClaimed) indices)
  go initialKindParams initialKindParams initialClaimed indices
  where
    claimedIndices _ [] = []
    claimedIndices seen ((param, writtenArg) : rest) =
      case writtenArg of
        TcTyVar tyVar
          | tvUnique tyVar `notElem` seen -> (param, tyVar) : claimedIndices (tvUnique tyVar : seen) rest
        _ -> claimedIndices seen rest

    claimIndex kindParams (param, tyVar) = do
      declaredKind <- zonkKind (tvKind param)
      writtenKind <- zonkKind (tvKind tyVar)
      pure $
        if fixesKindParam declaredKind writtenKind || sharesKindVariable kindParams declaredKind writtenKind
          then kindParams
          else claimKindParams kindParams declaredKind writtenKind

    -- The kind of the index gives a kind parameter a variable that another
    -- kind parameter has.
    sharesKindVariable kindParams declaredKind writtenKind =
      not (distinctValues (Map.elems (claimKindParams kindParams declaredKind writtenKind)))
    distinctValues values =
      let uniques = [tvUnique tyVar | TcTyVar tyVar <- values]
       in length (nub uniques) == length uniques

    -- A variable index is the universal variable of its position only if
    -- the variable is not a different kind parameter, and only if the kind
    -- of the index agrees with the claimed kind parameters.
    ownsVariable kindOwners param declaredKind tyVar writtenKind =
      and [owner == tvUnique param | (owner, TcTyVar value) <- Map.toList kindOwners, tvUnique value == tvUnique tyVar]
        && not (fixesKindParam declaredKind writtenKind)
        && not (sharesKindVariable kindOwners declaredKind writtenKind)

    -- A variable index can fix a kind parameter of the data type to a type
    -- that is not a variable. In @IsNot :: C (m :: Method D 'N)@ for @type
    -- C :: forall t. Method D t -> Type@, the kind of @m@ fixes @t@ to
    -- @'N@. The index is then not a universal variable: it gets a fresh
    -- universal variable and equalities, as an index that is not a
    -- variable does. GHC also gives the constructor the equality @t ~ 'N@.
    fixesKindParam declaredKind writtenKind =
      any (not . isTyVarType) (Map.elems (claimKindParams Map.empty declaredKind writtenKind))
    isTyVarType ty =
      case ty of
        TcTyVar _ -> True
        _ -> False

    go _ _ _ [] = pure ([], [])
    go kindOwners kindParams claimed ((param, writtenArg) : rest) = do
      owned <- case writtenArg of
        TcTyVar tyVar -> do
          declaredKind <- zonkKind (tvKind param)
          ownsVariable kindOwners param declaredKind tyVar <$> zonkKind (tvKind tyVar)
        _ -> pure False
      (universal, predicates, kindParams') <- case writtenArg of
        TcTyVar tyVar
          | tvUnique tyVar `notElem` map tvUnique claimed,
            owned -> do
              declaredKind <- zonkKind (tvKind param)
              writtenKind <- zonkKind (tvKind tyVar)
              pure (tyVar, [], claimKindParams kindParams declaredKind writtenKind)
        _ -> do
          declaredKind <- zonkKind (substituteKindParams kindParams (tvKind param))
          -- The kind of a bare poly-kinded index, as @'[]@, has fresh
          -- metas. They are open, so they take the declared kind.
          -- Otherwise, the kind equality keeps a meta that no pass settles.
          openWrittenKind <- tcTypeKind writtenArg >>= zonkKind
          fillWrittenKindMetas declaredKind openWrittenKind
          writtenKind <- zonkKind openWrittenKind
          fresh <- setTyVarKind declaredKind <$> freshSkolemTv (tvName param)
          let kindPredicates = [EqPred declaredKind writtenKind | declaredKind /= writtenKind]
          pure (fresh, kindPredicates <> [EqPred (TcTyVar fresh) writtenArg], kindParams)
      -- A later parameter kind can name this parameter, as the @k@ of
      -- @data T (k :: Type) :: k -> Type@. That kind then names the
      -- universal variable of this position.
      let kindParams''
            | tvUnique universal == tvUnique param = kindParams'
            | otherwise = Map.insert (tvUnique param) (TcTyVar universal) kindParams'
      (universals, restPredicates) <- go kindOwners kindParams'' (universal : claimed) rest
      pure (universal : universals, predicates <> restPredicates)

    -- Bind each open meta of a written kind to the part of the declared
    -- kind at the same position. Different shapes stay as they are, and
    -- the kind equality records them.
    fillWrittenKindMetas declared written =
      case (declared, written) of
        (_, TcMetaTv {}) -> unifyKinds declared written
        (TcTyCon left leftArguments, TcTyCon right rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              zipWithM_ fillWrittenKindMetas leftArguments rightArguments
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) -> do
          fillWrittenKindMetas leftArgument rightArgument
          fillWrittenKindMetas leftResult rightResult
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) -> do
          fillWrittenKindMetas leftFunction rightFunction
          fillWrittenKindMetas leftArgument rightArgument
        _ -> pure ()

    -- A claimed index whose declared kind mentions a kind parameter of the
    -- data type fixes that parameter to the part of the written kind at the
    -- same position. Thus, @p :: k0 -> Type@ in the position of
    -- @(x -> Type)@ fixes @x@ to @k0@.
    claimKindParams kindParams declaredKind writtenKind =
      case (declaredKind, writtenKind) of
        (TcTyVar kindParam, _)
          | tvUnique kindParam `Map.notMember` kindParams -> Map.insert (tvUnique kindParam) writtenKind kindParams
        (TcTyCon left leftArguments, TcTyCon right rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              foldl (\current (declared, written) -> claimKindParams current declared written) kindParams (zip leftArguments rightArguments)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          claimKindParams (claimKindParams kindParams leftArgument rightArgument) leftResult rightResult
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
          claimKindParams (claimKindParams kindParams leftFunction rightFunction) leftArgument rightArgument
        _ -> kindParams

    substituteKindParams kindParams kind =
      case kind of
        TcTyVar tyVar -> fromMaybe kind (Map.lookup (tvUnique tyVar) kindParams)
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments (map (substituteKindParams kindParams) arguments)
        TcFunTy argument result -> TcFunTy (substituteKindParams kindParams argument) (substituteKindParams kindParams result)
        TcAppTy function argument -> TcAppTy (substituteKindParams kindParams function) (substituteKindParams kindParams argument)
        _ -> kind

-- | The type of a constructor field, in the prenex form of a signature.
--
-- A signature has the quantifiers of its result at the front (see
-- 'floatResultQuantifiers'). A field must have the same form, or a
-- binding with the same written type cannot be the field. With @type p
-- :-> q = forall x. R p x -> R q x@, the field @forall u. s :-> u -> r
-- :-> u@ is @forall u x. (forall x. R s x -> R u x) -> R r x -> R u x@,
-- as the signature @f :: s :-> u -> r :-> u@ is.
checkedFieldType :: TvKindEnv -> Type -> TcM TcType
checkedFieldType tvEnv ty = prenexPolytype <$> checkRuntimeType tvEnv ty

-- | Extract argument types from a GadtBody.
gadtBodyArgTypes :: GadtBody -> [Type]
gadtBodyArgTypes (GadtPrefixBody argsWithKinds _) = map (bangType . fst) argsWithKinds
gadtBodyArgTypes (GadtRecordBody fields _) = map bangType (recordBangFields fields)

recordBangFields :: [FieldDecl] -> [BangType]
recordBangFields = concatMap $ \field -> replicate (length (fieldNames field)) (fieldType field)

-- | The first argument is True for the constructor of a newtype.
-- StrictData has no effect on the field of a newtype.
checkedDataConInfos :: Bool -> TyCon -> DataConDecl -> TcM [DataConInfo]
checkedDataConInfos isNewtype tyCon declaration = do
  strictData <- (&& not isNewtype) <$> tcStrictData
  fixities <- getModuleFixities
  let sourceFields = dataConSourceFields declaration
      origin = (tyConPackageId tyCon, tyConModuleName tyCon)
      gadtSyntax = case peelDataConSourceSpan declaration of
        GadtCon {} -> True
        _ -> False
  constructorNames <- dataConNames declaration
  forM constructorNames $ \constructorName ->
    checkedDataConInfo strictData origin (dataConSourceForm fixities declaration constructorName) gadtSyntax sourceFields constructorName

checkedDataConInfo :: Bool -> (PackageId, Text) -> DataConSourceForm -> Bool -> [(Maybe Text, BangType)] -> Text -> TcM DataConInfo
checkedDataConInfo strictData origin@(originPackage, originModule) sourceForm gadtSyntax sourceFields constructorName = do
  maybeBinder <- lookupTermKey (GlobalTerm originPackage originModule constructorName)
  case maybeBinder of
    Just (TcIdBinder (ForAll tyVars predicates constructorType) _) -> do
      let (argumentTypes, resultType) = splitFunctionType constructorType
      visibleTyVars <- lookupConVisibleTyVars (GlobalTerm originPackage originModule constructorName)
      if length sourceFields /= length argumentTypes
        then abortTc ("constructor metadata arity disagrees with checked type for " <> T.unpack constructorName)
        else do
          -- The kind of a variable of the result type can be a kind
          -- meta-variable that has a solution. In @newtype instance F p (a ::
          -- j)@, the kind of @a@ is such a meta-variable, and its solution
          -- is @j@. Thus the result type is zonked: it then names @j@, and
          -- @j@ is a universal variable.
          zonkedResultType <- zonkType resultType
          let mentioned = typesMentionedUniques [zonkedResultType]
              (universalTyVars, existentialTyVars) = partition (`memberTyVar` mentioned) tyVars
          pure
            DataConInfo
              { dciName = constructorName,
                dciOrigin = origin,
                dciUnivTyVars = universalTyVars,
                dciExTyVars = existentialTyVars,
                dciVisibleTyVars = visibleTyVars,
                dciTheta = predicates,
                dciFields = zipWith (checkedFieldInfo strictData) sourceFields argumentTypes,
                dciResTy = resultType,
                dciSourceForm = sourceForm,
                dciGadtSyntax = gadtSyntax
              }
    Just TcMonoIdBinder {} ->
      abortTc ("data constructor has a monomorphic binder: " <> T.unpack constructorName)
    Nothing ->
      missingTypeInfo ("data constructor " <> T.unpack constructorName)

-- | The first argument is True when StrictData applies to the field. Then
-- a field without a tilde is strict, as if it has a bang.
checkedFieldInfo :: Bool -> (Maybe Text, BangType) -> TcType -> DataConFieldInfo
checkedFieldInfo strictData (label, bang) fieldType' =
  DataConFieldInfo
    { dcfiLabel = label,
      dcfiType = fieldType',
      dcfiStrict = strict,
      dcfiBang = bangStrict bang,
      dcfiLazy = bangLazy bang,
      dcfiUnpack = fieldUnpack bang,
      dcfiRep = RepStored fieldType' strict
    }
  where
    strict = bangStrict bang || (strictData && not (bangLazy bang))

fieldUnpack :: BangType -> DataConFieldUnpack
fieldUnpack bang =
  case [unpack | Pragma (PragmaUnpack unpack) _ <- bangPragmas bang] of
    UnpackPragma : _ -> UnpackField
    NoUnpackPragma : _ -> NoUnpackField
    [] -> NoFieldUnpack

-- | The source form of one constructor of a declaration, from the fixity
-- declarations of its module. A constructor in GADT syntax is infix if it is
-- an operator with a fixity declaration and two arguments, as in GHC.
dataConSourceForm :: Map Text OperatorFixity -> DataConDecl -> Text -> DataConSourceForm
dataConSourceForm fixities declaration constructorName =
  case declaration of
    DataConSourceSpan _ inner -> dataConSourceForm fixities inner constructorName
    PrefixCon {} -> PrefixDataCon
    InfixCon {} -> InfixDataCon (fromMaybe defaultOperatorFixity declaredFixity)
    RecordCon {} -> RecordDataCon
    TupleCon _ _ _ Boxed _ -> SyntaxDataCon
    TupleCon _ _ _ Unboxed _ -> UnboxedTupleDataCon
    UnboxedSumCon _ _ _ alternative arity _ -> UnboxedSumDataCon alternative arity
    ListCon {} -> SyntaxDataCon
    GadtCon _ _ _ _ body ->
      case body of
        GadtPrefixBody [_, _] _
          | ":" `T.isPrefixOf` constructorName, Just fixity <- declaredFixity -> InfixDataCon fixity
        GadtPrefixBody {} -> PrefixDataCon
        GadtRecordBody {} -> RecordDataCon
  where
    declaredFixity = Map.lookup constructorName fixities
