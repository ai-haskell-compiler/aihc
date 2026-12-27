{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Convert checked kinds and types into System FC types.
module Aihc.Fc.Convert
  ( ConvertEnv (..),
    emptyConvertEnv,
    withTyVar,
    withTyVars,
    withUnresolvedKindVars,
    unresolvedKindVarBinders,
    withKindEnv,
    withGivenKindEqualities,
    withClassTyCons,
    withClassTyConTest,
    withSynonymTyConTest,
    withKindLookup,
    convertNestedType,
    convertNestedTypeWithExpectedKind,
    convertApplicationFunction,
    withSynonymTyCons,
    withExportedNames,
    exportedFieldVis,
    exportedVis,
    convertKind,
    convertRep,
    convertType,
    convertTypeWithExpectedKind,
    applyConvertedArguments,
    plainTyConApplication,
    convertPred,
    tyVarBinder,
    tyConNameFc,
    classDictTypeName,
    classDictConName,
    classDictAxiomName,
    classHasNewtypeDictionary,
    lookupAxiomName,
    funType,
    liftedRepType,
    typeRep,
    extraKindVarsCovering,
    telescopeTyVars,
    tyConArguments,
    kindVarToType,
    visibleArgumentKinds,
    typeKindInEnv,
    evidenceArrows,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Wired
import Aihc.Resolve (PackageId, ResolutionNamespace (..), isFieldSelectorOf)
import Aihc.Tc.Types
  ( GlobalName,
    Pred (..),
    TcAxiomKey (..),
    TcKindEnv,
    TcKinds (..),
    TcType (..),
    TyCon,
    TyVarId (..),
    TypeScheme (..),
    Unique (..),
    runtimeRepFromKind,
    tvKind,
    tyConKey,
    tyConModuleName,
    tyConName,
    tyConNamespace,
    tyConPackageId,
    pattern AddrRep,
    pattern BoxedRep,
    pattern DoubleRep,
    pattern FloatRep,
    pattern Int16Rep,
    pattern Int32Rep,
    pattern Int64Rep,
    pattern Int8Rep,
    pattern IntRep,
    pattern KConstraint,
    pattern KFun,
    pattern KLevity,
    pattern KMeta,
    pattern KRuntimeRep,
    pattern KTYPE,
    pattern KVecCount,
    pattern KVecElem,
    pattern Lifted,
    pattern SumRep,
    pattern TupleRep,
    pattern Unlifted,
    pattern VecRep,
    pattern Word16Rep,
    pattern Word32Rep,
    pattern Word64Rep,
    pattern Word8Rep,
    pattern WordRep,
  )
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (zipWithM)
import Data.Either (fromRight)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data ConvertEnv = ConvertEnv
  { cePrimPackage :: PackageId,
    -- | The kind vocabulary of the compiler that produced these types.
    ceKinds :: TcKinds,
    ceTyVars :: Map Unique TyVarId,
    -- | The quantified kind variables of the type constructors in a type
    -- family equation. The visible arguments of an application can leave
    -- such a variable undetermined, as the @a@ of @'Right x :: Either a k@.
    -- 'Aihc.Tc.Types.typeKindInEnv' then gives the variable itself as the
    -- kind argument. The equation binds each of these variables that its
    -- types use, as GHC does.
    ceUnresolvedKindVars :: Map Unique TyVarId,
    -- | The kind scheme of a type constructor, by its identity.
    ceKindLookup :: Tc.KindLookup,
    -- | Whether a type constructor is a class.
    ceIsClassTyCon :: GlobalName -> Bool,
    -- | The type synonyms. A reference to one is a synonym name, which the
    -- lint unfolds, and not a type constructor name.
    -- | Whether a type constructor is a type synonym.
    ceIsSynonymTyCon :: GlobalName -> Bool,
    -- | The visible top-level names of the module, as
    -- 'Aihc.Resolve.exportedLocalNames' gives them. 'Nothing' comes from a
    -- caller that knows of no export list, and keeps every name public.
    ceExportedNames :: !(Maybe (Set (ResolutionNamespace, Text))),
    -- | The kinds that the given equalities in scope give to kind
    -- variables. A match on @HRefl@ can give @k1 ~ Type@. Then a type
    -- @x :: k1@ has a runtime representation, as in the argument of
    -- @x -> IO ()@.
    ceGivenKinds :: !(Map Unique TcType)
  }

emptyConvertEnv :: TcKinds -> PackageId -> ConvertEnv
emptyConvertEnv kinds package =
  ConvertEnv
    { cePrimPackage = package,
      ceKinds = kinds,
      ceTyVars = Map.empty,
      ceUnresolvedKindVars = Map.empty,
      ceKindLookup = const Nothing,
      ceIsClassTyCon = const False,
      ceIsSynonymTyCon = const False,
      ceExportedNames = Nothing,
      ceGivenKinds = Map.empty
    }

withClassTyCons :: [GlobalName] -> ConvertEnv -> ConvertEnv
withClassTyCons keys = withClassTyConTest (`Set.member` Set.fromList keys)

-- | Add a test for the type constructors that are classes.
withClassTyConTest :: (GlobalName -> Bool) -> ConvertEnv -> ConvertEnv
withClassTyConTest test env =
  env {ceIsClassTyCon = \key -> test key || ceIsClassTyCon env key}

withSynonymTyCons :: [GlobalName] -> ConvertEnv -> ConvertEnv
withSynonymTyCons keys = withSynonymTyConTest (`Set.member` Set.fromList keys)

-- | Add a test for the type constructors that are type synonyms.
withSynonymTyConTest :: (GlobalName -> Bool) -> ConvertEnv -> ConvertEnv
withSynonymTyConTest test env =
  env {ceIsSynonymTyCon = \key -> test key || ceIsSynonymTyCon env key}

withExportedNames :: Maybe (Set (ResolutionNamespace, Text)) -> ConvertEnv -> ConvertEnv
withExportedNames names env = env {ceExportedNames = names}

-- | Whether one top-level name of the module is visible to other modules.
-- The namespace is part of the question: a data constructor and the type
-- constructor beside it can share a name but never an export item.
exportedVis :: ConvertEnv -> ResolutionNamespace -> Text -> Vis
exportedVis env namespace name =
  case ceExportedNames env of
    Nothing -> Pub
    Just names -> if Set.member (namespace, name) names then Pub else Private

-- | Whether the selector of a record field label is visible to other
-- modules. A duplicate record field has a selector with its own name.
exportedFieldVis :: ConvertEnv -> Text -> Vis
exportedFieldVis env label =
  case ceExportedNames env of
    Nothing -> Pub
    Just names
      | Set.member (ResolutionNamespaceTerm, label) names -> Pub
      | any (\(namespace, name) -> namespace == ResolutionNamespaceTerm && isFieldSelectorOf label name) names -> Pub
      | otherwise -> Private

classDictTypeName :: TyCon -> Name
classDictTypeName tyCon =
  Name ("$Dict$" <> tyConName tyCon) SortTypeConstructor (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

classDictConName :: TyCon -> Name
classDictConName tyCon =
  Name ("$Dict$" <> tyConName tyCon) SortDataConstructor (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

-- | The axiom of a class with a newtype dictionary. See
-- 'classHasNewtypeDictionary'.
classDictAxiomName :: TyCon -> Name
classDictAxiomName tyCon =
  Name ("$ax$Dict$" <> tyConName tyCon) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

-- | Whether the dictionary of a class is a newtype of its one method, as in
-- GHC. A class with one method and no superclass has such a dictionary.
-- The dictionary type then has no constructor, and an axiom relates it to
-- the type of the method. Code such as the @give@ function of the package
-- reflection coerces a value into a dictionary and needs this
-- representation. The equality classes have no method. The dictionary of
-- the class @IP@ is already the value of the implicit parameter.
classHasNewtypeDictionary :: TcKinds -> TyCon -> Int -> Int -> Bool
classHasNewtypeDictionary kinds tyCon superClassCount methodCount =
  superClassCount == 0
    && methodCount == 1
    && not (Tc.isImplicitParamClass kinds tyCon)
    && not (Tc.isEqualityTyCon kinds tyCon)

lookupAxiomName :: TcAxiomKey -> Name
lookupAxiomName (TcAxiomKey package moduleName' name) =
  Name name SortAxiom (OriginTop package moduleName')

withTyVar :: TyVarId -> ConvertEnv -> ConvertEnv
withTyVar tyVar env =
  env {ceTyVars = Map.insert (tvUnique tyVar) tyVar (ceTyVars env)}

withTyVars :: [TyVarId] -> ConvertEnv -> ConvertEnv
withTyVars tyVars env = foldr withTyVar env tyVars

-- | Let the conversion use the quantified kind variables of the type
-- constructors in these types, when an application leaves one of them
-- undetermined. Use 'unresolvedKindVarBinders' to bind the variables
-- that the converted types then use.
withUnresolvedKindVars :: [TcType] -> ConvertEnv -> ConvertEnv
withUnresolvedKindVars types env =
  env {ceUnresolvedKindVars = foldMap typeConstructorKindVars types}
  where
    typeConstructorKindVars ty =
      case ty of
        TcKindedTyCon _ kindArguments -> foldMap typeConstructorKindVars kindArguments
        TcTyConApp tyCon kindArguments arguments -> schemeVars tyCon <> foldMap typeConstructorKindVars kindArguments <> foldMap typeConstructorKindVars arguments
        TcAppTy function argument -> typeConstructorKindVars function <> typeConstructorKindVars argument
        TcFunTy argument result -> typeConstructorKindVars argument <> typeConstructorKindVars result
        TcForAllTy _ body -> typeConstructorKindVars body
        TcQualTy _ body -> typeConstructorKindVars body
        _ -> Map.empty
    schemeVars tyCon =
      case ceKindLookup env (tyConKey tyCon) of
        Just (ForAll variables _ _) -> Map.fromList [(tvUnique tyVar, tyVar) | tyVar <- variables]
        Nothing -> Map.empty

-- | The binders of the unresolved kind variables (see
-- 'withUnresolvedKindVars') that these converted types use, and that are
-- not in the given binders. A variable comes after the variables of its
-- kind.
unresolvedKindVarBinders :: ConvertEnv -> [Binder] -> [Type] -> Either String [Binder]
unresolvedKindVarBinders env bound types =
  go [] (foldMap freeTypeVariables types)
  where
    boundNames = Set.fromList (map binderName bound)
    candidates = Map.fromList [(tyVarName tyVar, tyVar) | tyVar <- Map.elems (ceUnresolvedKindVars env)]
    -- Add the binders for the used names that have none, then the binders
    -- that their kinds use. Each pass puts the new binders in front.
    go found used = do
      let known = boundNames <> Set.fromList (map binderName found)
          missing = [tyVar | (name, tyVar) <- Map.toList candidates, Set.member name used, Set.notMember name known]
      if null missing
        then Right found
        else do
          new <- mapM (tyVarBinder env) missing
          go (new <> found) (foldMap (freeTypeVariables . binderType) new)

freeTypeVariables :: Type -> Set Name
freeTypeVariables ty =
  case ty of
    TyVar name -> Set.singleton name
    TyCon _ -> Set.empty
    TyApp function argument -> freeTypeVariables function <> freeTypeVariables argument
    TyFun r1 r2 argument result -> foldMap freeTypeVariables [r1, r2, argument, result]
    TyForAll binder body ->
      Set.delete (binderName binder) (freeTypeVariables body) <> freeTypeVariables (binderType binder)
    TyExists binder body ->
      Set.delete (binderName binder) (freeTypeVariables body) <> freeTypeVariables (binderType binder)
    TyEq left right -> freeTypeVariables left <> freeTypeVariables right
    TyLit _ _ -> Set.empty

withKindEnv :: TcKindEnv -> ConvertEnv -> ConvertEnv
withKindEnv kindEnv = withKindLookup (`Map.lookup` kindEnv)

-- | Add a lookup for the kind scheme of a type constructor. The new
-- lookup has priority.
withKindLookup :: Tc.KindLookup -> ConvertEnv -> ConvertEnv
withKindLookup lookupKind env =
  env {ceKindLookup = \key -> lookupKind key <|> ceKindLookup env key}

convertKind :: ConvertEnv -> TcType -> Either String Type
convertKind env kind =
  case kind of
    -- Match the lifted representation rather than comparing against a
    -- built one: the type checker builds it under a placeholder identity,
    -- so the two are equal only when the primitive package happens to be
    -- named the same as the placeholder.
    KTYPE runtimeRep
      | BoxedRep Lifted <- runtimeRep -> Right (typeSynonym (cePrimPackage env))
      | otherwise -> TyApp (TyCon (typeConstructor (cePrimPackage env))) <$> convertRep env runtimeRep
    -- System FC has no constraints: a dictionary is an ordinary lifted
    -- value and a class type constructor is a data type of kind 'Type'. A
    -- constraint-kinded type family -- @Assert :: Bool -> Constraint ->
    -- Constraint@ -- therefore has to erase to 'Type' too, or its equations
    -- relate an axiom whose sides the lint reads at different kinds.
    KConstraint -> Right (typeSynonym (cePrimPackage env))
    KRuntimeRep -> Right (TyCon (runtimeRepConstructor (cePrimPackage env)))
    KLevity -> Right (TyCon (levityConstructor (cePrimPackage env)))
    KVecCount -> Right (TyCon (wiredGhcTypes (cePrimPackage env) "VecCount" SortTypeConstructor))
    KVecElem -> Right (TyCon (wiredGhcTypes (cePrimPackage env) "VecElem" SortTypeConstructor))
    KFun argument result ->
      funType env <$> convertKind env argument <*> convertKind env result
    KMeta {} -> Left "kind still has a meta variable"
    _ -> convertType env kind

convertRep :: ConvertEnv -> TcType -> Either String Type
convertRep env runtimeRep =
  case runtimeRep of
    BoxedRep Lifted -> Right (TyCon (liftedRepName (cePrimPackage env)))
    BoxedRep Unlifted -> Right (TyCon (unliftedRepName (cePrimPackage env)))
    IntRep -> Right (repCon env "IntRep")
    Int8Rep -> Right (repCon env "Int8Rep")
    Int16Rep -> Right (repCon env "Int16Rep")
    Int32Rep -> Right (repCon env "Int32Rep")
    Int64Rep -> Right (repCon env "Int64Rep")
    WordRep -> Right (repCon env "WordRep")
    Word8Rep -> Right (repCon env "Word8Rep")
    Word16Rep -> Right (repCon env "Word16Rep")
    Word32Rep -> Right (repCon env "Word32Rep")
    Word64Rep -> Right (repCon env "Word64Rep")
    AddrRep -> Right (repCon env "AddrRep")
    FloatRep -> Right (repCon env "FloatRep")
    DoubleRep -> Right (repCon env "DoubleRep")
    TupleRep fields -> convertTuple fields
    SumRep fields -> do
      converted <- mapM (convertRep env) fields
      Right (TyApp (repCon env "SumRep") (runtimeRepList env converted))
    VecRep count element ->
      Right
        ( TyApp
            (TyApp (repCon env "VecRep") (repCon env (T.pack (show count))))
            (repCon env (T.pack (show element)))
        )
    TcTyVar tyVar ->
      let unique@(Unique uniqueValue) = tvUnique tyVar
       in case Map.lookup unique (ceTyVars env) of
            Just found -> Right (tyVarType found)
            Nothing
              | Just unresolved <- Map.lookup unique (ceUnresolvedKindVars env),
                tvName unresolved == tvName tyVar ->
                  Right (tyVarType unresolved)
            Nothing -> Left ("unbound runtime-representation variable: rep" <> show uniqueValue)
    TcMetaTv {} -> Left "runtime representation still has a meta variable"
    _ -> convertType env runtimeRep
  where
    convertTuple fields = do
      converted <- mapM (convertRep env) fields
      Right (TyApp (repCon env "TupleRep") (runtimeRepList env converted))

runtimeRepList :: ConvertEnv -> [Type] -> Type
runtimeRepList env =
  foldr cons nil
  where
    runtimeRep = TyCon (runtimeRepConstructor (cePrimPackage env))
    nil = TyApp (repCon env "[]") runtimeRep
    cons item = TyApp (TyApp (TyApp (repCon env ":") runtimeRep) item)

repCon :: ConvertEnv -> Text -> Type
repCon env name = TyCon (wiredGhcTypes (cePrimPackage env) name SortDataConstructor)

convertType :: ConvertEnv -> TcType -> Either String Type
convertType env = convertTypeWithExpectedKind env Nothing

convertTypeWithExpectedKind :: ConvertEnv -> Maybe TcType -> TcType -> Either String Type
convertTypeWithExpectedKind env expectedKind ty =
  case ty of
    -- A representation and a kind in a type argument take the same forms
    -- as in a kind: the synonyms 'LiftedRep', 'UnliftedRep' and 'Type'.
    -- Thus one type has one form in the whole program.
    BoxedRep Lifted -> Right (TyCon (liftedRepName (cePrimPackage env)))
    BoxedRep Unlifted -> Right (TyCon (unliftedRepName (cePrimPackage env)))
    KTYPE _ -> convertKind env ty
    TcTyVar tyVar -> Right (tyVarType tyVar)
    TcTyLit literal ->
      Right (TyLit (tyConNameFc env (Tc.tyLitKindTyCon (ceKinds env) literal)) (convertTyLit literal))
    TcMetaTv {} -> Left "type still has a meta variable"
    -- A kind is also a type argument: @Proxy \@(Type -> Constraint)@. A
    -- constraint erases to 'Type' there, as it does in 'convertKind'.
    KConstraint -> Right (typeSynonym (cePrimPackage env))
    -- The constraint type @IP x a@ of an implicit parameter is the type
    -- of its value, as in GHC, where @IP@ is a newtype class.
    TcTyCon tyCon [_, payload]
      | Tc.isImplicitParamClass (ceKinds env) tyCon -> convertType env payload
    TcTyCon tyCon [left, right]
      | Tc.isEqualityTyCon (ceKinds env) tyCon -> convertPred env (EqPred left right)
    -- The type checker kept the kind arguments of this application,
    -- because its visible arguments do not give them.
    --
    -- A visible dependent binder that a visible argument covers is that
    -- argument, not a kind argument too. See 'extraKindVarsCovering'.
    TcTyConApp tyCon kindArguments@(_ : _) arguments
      | Just converted <- convertKindedApplication env 0 tyCon kindArguments arguments -> converted
    TcTyCon tyCon arguments -> convertTyConApplication env expectedKind tyCon arguments
    -- The type checker recorded the kind arguments of a bare constructor,
    -- because no visible argument tells them.
    TcKindedTyCon tyCon kindArguments
      | Just converted <- convertKindedApplication env 0 tyCon kindArguments [] -> converted
      | otherwise -> do
          converted <- mapM (convertKindArgument env) kindArguments
          pure (foldl TyApp (TyCon (tyConNameFc env tyCon)) converted)
    TcFunTy argument result -> do
      convertedArgument <- convertType env argument
      convertedResult <- convertType env result
      r1 <- typeRep env argument
      r2 <- typeRep env result
      pure (TyFun r1 r2 convertedArgument convertedResult)
    -- A type abstraction is a partial application whose next argument is a
    -- kind argument, as @HetEqual \@ka a :: forall kb. kb -> Type@ (see
    -- 'Tc.typeAbstraction'). System FC has no type-level functions, thus
    -- the application loses its last argument.
    TcForAllTy tyVar body
      | hasKindArguments body,
        Right kind <- typeKindInEnv env ty,
        Tc.isAbstractionKind kind -> do
          converted <- convertType (withTyVar tyVar env) body
          case converted of
            TyApp function (TyVar name)
              | name == tyVarName tyVar,
                Set.notMember name (freeTypeVariables function) ->
                  Right function
            _ -> Left ("type abstraction is not a partial application: " <> show ty)
    TcForAllTy tyVar body -> do
      binder <- tyVarBinder env tyVar
      convertedBody <- convertType (withTyVar tyVar env) body
      pure (TyForAll binder convertedBody)
    TcQualTy predicates body -> do
      convertedPredicates <- mapM (convertPred env) predicates
      convertedBody <- convertType env body
      pure (evidenceArrows env body convertedPredicates convertedBody)
    -- The type checker can apply a constructor with recorded kind
    -- arguments to its visible arguments one at a time, as the partial
    -- application @Wrapper g 'Request@ in @Box (Wrapper g 'Request)@. The
    -- spine gives the visible arguments, and thus the visible dependent
    -- binders that they cover.
    TcAppTy {}
      | (TcTyConApp tyCon kindArguments@(_ : _) arguments, spine@(_ : _)) <- appSpine ty [] ->
          convertTypeWithExpectedKind env expectedKind (TcTyConApp tyCon kindArguments (arguments <> spine))
    TcAppTy function argument ->
      TyApp <$> convertNestedType env function <*> convertNestedType env argument
    -- A saturated arrow is 'TcFunTy'; only a partial one reaches here, and
    -- the desugarer names it as it names any other type constructor.
    TcArrowTy -> Right (TyCon (tyConNameFc env (kindsArrowTyCon (ceKinds env))))
  where
    hasKindArguments body =
      case body of
        TcTyConApp _ (_ : _) _ -> True
        TcForAllTy _ inner -> hasKindArguments inner
        _ -> False

-- | Convert an application with the kind arguments that the type checker
-- kept. The visible dependent binders at the positions of the visible
-- arguments and at the given number of positions after them are not kind
-- arguments. Nothing when the kind arguments do not match the kind scheme.
convertKindedApplication :: ConvertEnv -> Int -> TyCon -> [TcType] -> [TcType] -> Maybe (Either String Type)
convertKindedApplication env extra tyCon kindArguments arguments =
  case kindScheme env tyCon of
    Right scheme@(ForAll variables _ body)
      | length variables == length kindArguments -> Just $ do
          let byVariable = Map.fromList (zip (map tvUnique variables) kindArguments)
              kindArgument variable = maybe (Left ("no kind argument for " <> show (tvUnique variable))) (convertKindArgument env) (Map.lookup (tvUnique variable) byVariable)
              argumentKinds = formalKinds (Tc.applySubst byVariable body)
          converted <- zipWithM (convertNestedTypeWithExpectedKind env) (map Just argumentKinds <> repeat Nothing) arguments
          ordered <- sequence (Tc.telescopeArguments scheme (length arguments + extra) kindArgument (map Right converted))
          pure (foldl TyApp (TyCon (tyConNameFc env tyCon)) ordered)
    _ -> Nothing
  where
    formalKinds (KFun formal result) = formal : formalKinds result
    formalKinds _ = []

-- | Convert the function of a type application whose argument comes
-- separately, as the function of an application coercion. A visible
-- dependent binder at the position of that argument is the argument. The
-- coercion @app-co (refl (ClientMessageHandler IO)) co@ for
-- @newtype ClientMessageHandler f (t :: MessageKind) (m :: Method
-- ClientToServer t)@ gives @t@ by @co@, so the function does not give it.
--
-- The function can also be a chain of type applications on the
-- constructor, as the application of @ClientMessageHandler \@t@ to @IO@.
-- The spine gives its visible arguments, as in 'convertTypeWithExpectedKind'.
convertApplicationFunction :: ConvertEnv -> Maybe TcType -> TcType -> Either String Type
convertApplicationFunction env expectedKind ty =
  case appSpine ty [] of
    (TcTyConApp tyCon kindArguments@(_ : _) arguments, spine)
      | Just converted <- convertKindedApplication env 1 tyCon kindArguments (arguments <> spine) -> converted
    _ -> convertNestedTypeWithExpectedKind env expectedKind ty

-- | The head of a chain of type applications and its arguments.
appSpine :: TcType -> [TcType] -> (TcType, [TcType])
appSpine ty arguments =
  case ty of
    TcAppTy function argument -> appSpine function (argument : arguments)
    _ -> (ty, arguments)

-- | Convert a saturated or partial application of a type constructor. The
-- arguments are nested types.
convertTyConApplication :: ConvertEnv -> Maybe TcType -> TyCon -> [TcType] -> Either String Type
convertTyConApplication env expectedKind tyCon arguments = do
  argumentKinds <- visibleArgumentKinds env tyCon arguments expectedKind
  converted <- zipWithM (convertNestedTypeWithExpectedKind env) (map Just argumentKinds <> repeat Nothing) arguments
  applyConvertedArguments env expectedKind tyCon arguments converted

-- | Apply a type constructor to its visible arguments, which the caller
-- gives before and after their conversion. The kinds of the arguments give
-- the kind arguments.
applyConvertedArguments :: ConvertEnv -> Maybe TcType -> TyCon -> [TcType] -> [Type] -> Either String Type
applyConvertedArguments env expectedKind tyCon arguments converted = do
  ordered <- tyConArguments env tyCon (length arguments) (kindVarToType env tyCon arguments expectedKind) converted
  pure (foldl TyApp (TyCon (tyConNameFc env tyCon)) ordered)

-- | The type constructor and the arguments of a type that
-- 'convertTypeWithExpectedKind' and 'convertNestedTypeWithExpectedKind'
-- both convert with 'convertTyConApplication'. The types with a special
-- form in System FC give nothing.
plainTyConApplication :: ConvertEnv -> TcType -> Maybe (TyCon, [TcType])
plainTyConApplication env ty =
  case ty of
    BoxedRep _ -> Nothing
    KTYPE _ -> Nothing
    KConstraint -> Nothing
    TcTyConApp _ (_ : _) _ -> Nothing
    TcTyCon tyCon arguments@(_ : _)
      | not (Tc.isImplicitParamClass (ceKinds env) tyCon),
        not (Tc.isEqualityTyCon (ceKinds env) tyCon) ->
          Just (tyCon, arguments)
    _ -> Nothing

-- | Convert a type that stands inside another type: an argument of a
-- type constructor, or the right-hand side of a family equation.
--
-- At the top of a context @a ~ b@ is a coercion, whose evidence is erased
-- to the empty unboxed tuple. Inside a type it is a value of kind
-- 'Constraint', which erases to 'Type', and a lifted value of that type
-- is the dictionary of the class @~@: a family equation such as
-- @NatWithinBound ty n = If (...) (() ~ ()) (TypeError ...)@ reduces to
-- that dictionary type, and the solver builds the dictionary.
convertNestedType :: ConvertEnv -> TcType -> Either String Type
convertNestedType env = convertNestedTypeWithExpectedKind env Nothing

convertNestedTypeWithExpectedKind :: ConvertEnv -> Maybe TcType -> TcType -> Either String Type
convertNestedTypeWithExpectedKind env expectedKind ty =
  case ty of
    TcTyCon tyCon arguments@[_, _]
      | Tc.isEqualityTyCon (ceKinds env) tyCon -> convertTyConApplication env expectedKind tyCon arguments
    _ -> convertTypeWithExpectedKind env expectedKind ty

-- | A type-level literal keeps its value across the boundary; the two
-- representations differ only in which module declares them.
convertTyLit :: Tc.TyLit -> TyLit
convertTyLit literal =
  case literal of
    Tc.TyLitNat value -> TyLitNat value
    Tc.TyLitSymbol value -> TyLitSymbol value
    Tc.TyLitChar value -> TyLitChar value

convertPred :: ConvertEnv -> Pred -> Either String Type
convertPred env predicate =
  case predicate of
    -- The dictionary of @IP x a@ is the value of the implicit parameter.
    -- An @IP@ dictionary with a name that is not a literal has this
    -- representation too, so a function of type @IP x a => r@ is a
    -- function of type @a -> r@, as in GHC.
    ClassPred tyCon [_, payload]
      | Tc.isImplicitParamClass (ceKinds env) tyCon -> convertType env payload
    ClassPred tyCon arguments -> do
      argumentKinds <- visibleArgumentKinds env tyCon arguments Nothing
      converted <- zipWithM (convertNestedTypeWithExpectedKind env) (map Just argumentKinds <> repeat Nothing) arguments
      ordered <- tyConArguments env tyCon (length arguments) (kindVarToType env tyCon arguments Nothing) converted
      pure (foldl TyApp (TyCon (classDictTypeName tyCon)) ordered)
    -- The two sides of an equality have one kind. A side whose kind
    -- cannot be found alone gets it from the other side: in
    -- @TypeError msg ~ '()@ the result kind of 'TypeError' is the kind
    -- of @'()@.
    EqPred left right ->
      let sideKind side = either (const Nothing) Just (typeKindInEnv env side)
       in TyEq
            <$> convertTypeWithExpectedKind env (sideKind right) left
            <*> convertTypeWithExpectedKind env (sideKind left) right
    -- The evidence for an implicit parameter is a plain value of its type.
    IParamPred _ payload -> convertType env payload
    -- A stuck constraint is a dictionary whose type is the constraint
    -- itself: the family application stands until it reduces, and the type
    -- it reduces to is the dictionary type of whatever it becomes.
    -- The constraint is known to be of kind 'Constraint', which is what
    -- supplies the invisible kind argument of a family that is polymorphic
    -- in its result kind: @TypeError :: forall b. ErrorMessage -> b@ used
    -- in a context is @TypeError \@Constraint msg@.
    IrredPred constraint ->
      convertNestedTypeWithExpectedKind env (Just (Tc.constraintKind (ceKinds env))) constraint
    QuantifiedPred variables antecedents consequent -> do
      let quantifiedEnv = withTyVars variables env
      binders <- mapM (tyVarBinder quantifiedEnv) variables
      convertedAntecedents <- mapM (convertPred quantifiedEnv) antecedents
      convertedConsequent <- convertPred quantifiedEnv consequent
      pure (foldr TyForAll (foldr (funType quantifiedEnv) convertedConsequent convertedAntecedents) binders)

typeRep :: ConvertEnv -> TcType -> Either String Type
typeRep env ty = do
  kind <- refineGivenKind env <$> typeKindInEnv env ty
  case runtimeRepFromKind kind of
    Left message -> Left (message <> " for " <> show ty)
    Right runtimeRep ->
      case convertRep env runtimeRep of
        Left message -> Left (message <> " for " <> show ty)
        Right converted -> Right converted

-- | Record the kinds that given equalities give to kind variables. The
-- type checker gives the kind equality of a GADT match as a given, as the
-- @(k2 ~ k1, b ~ a)@ of @HRefl@. Each equality splits into the equalities
-- of its parts. A part with a variable on one side and another type on
-- the other side gives the kind of the variable. A heterogeneous equality
-- of two variables also equates their kinds: the given @m ~~ m'@ with
-- @m :: k -> TYPE rep@ and @m' :: Type -> Type@ gives @k ~ Type@ and
-- @rep ~ LiftedRep@, as in the instances of @Control.Monad.Codensity@.
withGivenKindEqualities :: [(TcType, TcType)] -> ConvertEnv -> ConvertEnv
withGivenKindEqualities equalities env =
  env {ceGivenKinds = Map.union (Map.fromList (concatMap (uncurry split) equalities)) (ceGivenKinds env)}
  where
    split left right
      | left == right = []
    split (TcFunTy leftArgument leftResult) (TcFunTy rightArgument rightResult) =
      split leftArgument rightArgument <> split leftResult rightResult
    split (TcTyConApp left leftKinds leftArguments) (TcTyConApp right rightKinds rightArguments)
      | left == right,
        length leftKinds == length rightKinds,
        length leftArguments == length rightArguments =
          concat (zipWith split (leftKinds <> leftArguments) (rightKinds <> rightArguments))
    split (TcTyVar left) (TcTyVar right) = split (tvKind left) (tvKind right)
    split (TcTyVar variable) other = [(tvUnique variable, other)]
    split other (TcTyVar variable) = [(tvUnique variable, other)]
    split _ _ = []

-- | Rewrite a kind variable with the kind that a given equality gives it.
-- The number of steps has a limit, so a cyclic given cannot stop the
-- rewrite from ending.
refineGivenKind :: ConvertEnv -> TcType -> TcType
refineGivenKind env = go (Map.size (ceGivenKinds env))
  where
    go fuel kind@(TcTyVar variable)
      | fuel > 0,
        Just refined <- Map.lookup (tvUnique variable) (ceGivenKinds env) =
          go (fuel - 1) refined
      | otherwise = kind
    go _ kind = kind

-- | The kind of a type. The type checker can give a type whose variables
-- have kinds that agree only through a given equality: under the given
-- @m ~~ m'@ with @m :: k -> TYPE rep@, a type @m b@ can have @b :: Type@.
-- If the kinds do not agree, the given kind equalities in scope rewrite
-- the kinds of the variables. A type whose kinds agree keeps its kind, so
-- its representation stays the variable @rep@.
typeKindInEnv :: ConvertEnv -> TcType -> Either String TcType
typeKindInEnv env ty =
  case kindOf ty of
    Left message
      | refined /= ty -> either (const (Left message)) Right (kindOf refined)
    result -> result
  where
    kindOf = Tc.typeKindWith (ceKinds env) (ceKindLookup env)
    refined = refineGivenTyVarKinds env ty

-- | Rewrite the kind of each variable in a type with the given kind
-- equalities in scope.
refineGivenTyVarKinds :: ConvertEnv -> TcType -> TcType
refineGivenTyVarKinds env
  | Map.null (ceGivenKinds env) = id
  | otherwise = go
  where
    refineKind = Tc.applySubst (ceGivenKinds env)
    go ty =
      case ty of
        TcTyVar tyVar -> TcTyVar (Tc.setTyVarKind (refineKind (tvKind tyVar)) tyVar)
        -- A kept kind argument is a kind, and it gets the same rewrite as
        -- the kinds of the variables in the arguments.
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon (map refineKind kindArguments) (map go arguments)
        TcFunTy argument result -> TcFunTy (go argument) (go result)
        TcForAllTy tyVar body -> TcForAllTy (Tc.setTyVarKind (refineKind (tvKind tyVar)) tyVar) (go body)
        TcQualTy predicates body -> TcQualTy predicates (go body)
        TcAppTy function argument -> TcAppTy (go function) (go argument)
        _ -> ty

-- | The evidence arrows of a qualified type.
--
-- The innermost arrow returns the body, which can have a
-- representation-polymorphic kind, as in @HasCallStack => a@.
evidenceArrows :: ConvertEnv -> TcType -> [Type] -> Type -> Type
evidenceArrows env body convertedPredicates convertedBody = go convertedPredicates
  where
    bodyRep = fromRight (liftedRepType env) (typeRep env body)
    go [] = convertedBody
    go [predicate] = TyFun (evidenceRep env predicate) bodyRep predicate convertedBody
    go (predicate : rest) = funType env predicate (go rest)

funType :: ConvertEnv -> Type -> Type -> Type
funType env argument result = TyFun (evidenceRep env argument) (evidenceRep env result) argument result

evidenceRep :: ConvertEnv -> Type -> Type
evidenceRep env TyEq {} = equalityRep (cePrimPackage env)
evidenceRep env _ = liftedRepType env

liftedRepType :: ConvertEnv -> Type
liftedRepType env = TyCon (liftedRepName (cePrimPackage env))

tyVarBinder :: ConvertEnv -> TyVarId -> Either String Binder
tyVarBinder env tyVar = do
  kind <- convertKind (withTyVar tyVar env) (tvKind tyVar)
  pure (Binder (tyVarName tyVar) kind)

tyVarName :: TyVarId -> Name
tyVarName tyVar =
  Name (tvName tyVar) SortTypeVariable (OriginLocal (tvUnique tyVar))

tyVarType :: TyVarId -> Type
tyVarType tyVar = TyVar (tyVarName tyVar)

tyConNameFc :: ConvertEnv -> TyCon -> Name
tyConNameFc env tyCon
  | ceIsClassTyCon env (tyConKey tyCon) = classDictTypeName tyCon
  | otherwise =
      Name
        (tyConName tyCon)
        sort
        (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
  where
    sort
      | ceIsSynonymTyCon env (tyConKey tyCon) = SortSynonym
      | otherwise = namespaceSort (tyConNamespace tyCon)
    namespaceSort ResolutionNamespaceTerm = SortDataConstructor
    namespaceSort ResolutionNamespaceType = SortTypeConstructor
    namespaceSort ResolutionNamespaceModule = SortTypeConstructor

-- | The parameters of the declaration of a type constructor: its kind
-- variables and the given visible parameters, in the order of
-- 'Tc.kindTelescope'. A kind variable that is also a visible parameter is
-- only a visible parameter.
telescopeTyVars :: ConvertEnv -> TyCon -> [TyVarId] -> Either String [TyVarId]
telescopeTyVars env tyCon visible = do
  scheme <- kindScheme env tyCon
  let visibleUniques = map tvUnique visible
  pure
    [ tyVar
    | parameter <- Tc.telescopeArguments scheme (length visible) Left (map Right visible),
      tyVar <- case parameter of
        Left kindVariable
          | tvUnique kindVariable `elem` visibleUniques -> []
          | otherwise -> [kindVariable]
        Right visibleVariable -> [visibleVariable]
    ]

-- | The arguments of an application of a type constructor to the given
-- visible arguments, in the order of 'Tc.kindTelescope'. The function
-- gives the argument of a kind variable.
tyConArguments :: ConvertEnv -> TyCon -> Int -> (TyVarId -> Either String a) -> [a] -> Either String [a]
tyConArguments env tyCon covered kindArgument visible = do
  scheme <- kindScheme env tyCon
  sequence (Tc.telescopeArguments scheme covered kindArgument (map Right visible))

-- | The invisible kind variables of a type constructor whose first visible
-- arguments the count gives. A visible dependent binder, as the @s@ of
-- @Sigma :: forall s -> (s ~> Type) -> Type@, is a visible argument when
-- an argument is at its position. Otherwise, as for a bare @Sigma@ or the
-- synonym @type Σ = Sigma@, it is an invisible kind argument.
extraKindVarsCovering :: ConvertEnv -> TyCon -> Int -> [TyVarId] -> Either String [TyVarId]
extraKindVarsCovering env tyCon count visible = do
  scheme <- kindScheme env tyCon
  let ForAll vars _ _ = scheme
      covered = [tvUnique binder | (position, binder) <- Tc.visibleDependentBinders scheme, position < count]
      seen = map tvUnique visible <> covered
  pure (filter (\tyVar -> tvUnique tyVar `notElem` seen) vars)

-- | The type of one invisible kind argument. Inside the declaration of
-- the type constructor its kind variable is in scope, so the variable
-- itself is the argument. Otherwise the argument is inferred from the
-- kinds of the visible arguments and the expected kind.
--
-- A unique alone does not identify the in-scope variable: uniques from an
-- installed interface can repeat the current module's, so a signature
-- variable of the module may share the unique of a kind variable of an
-- imported type constructor. The names must agree as well.
kindVarToType :: ConvertEnv -> TyCon -> [TcType] -> Maybe TcType -> TyVarId -> Either String Type
kindVarToType env tyCon arguments expectedKind tyVar =
  case Map.lookup (tvUnique tyVar) (ceTyVars env) of
    Just found
      | tvName found == tvName tyVar -> Right (tyVarType found)
    _ -> do
      checkedKinds <- Tc.typeApplicationKindsWith (ceKinds env) (ceKindLookup env) tyCon arguments expectedKind
      let substitution = Tc.tcInvisibleKindSubstitution checkedKinds
      case Map.lookup (tvUnique tyVar) substitution of
        Just argument -> convertKindArgument env argument
        -- A constructor whose kind is only its kind variable, such as
        -- @Any :: forall k. k@, gets no kind from its arguments. When the
        -- place that the type fills does not give a kind either, it is a
        -- constructor field, an arrow side, or the type of a term, and
        -- the kind is 'Type', as GHC defaults it.
        Nothing
          | Nothing <- expectedKind,
            null arguments,
            Right (ForAll _ _ (TcTyVar resultKind)) <- kindScheme env tyCon,
            tvUnique resultKind == tvUnique tyVar ->
              Right (typeSynonym (cePrimPackage env))
        Nothing ->
          Left
            ( "cannot infer the invisible kind argument "
                <> show (tvUnique tyVar)
                <> " for "
                <> T.unpack (tyConName tyCon)
                <> " with arguments "
                <> show arguments
                -- An argument whose kind could not be worked out binds
                -- nothing, and is the usual reason a variable is left
                -- over. Name those arguments: the variable alone does
                -- not say which part of the type to look at.
                <> concatMap ("\n  " <>) (Tc.tcSkippedArguments checkedKinds)
            )

-- | Spell one invisible kind argument. An invisible argument is almost
-- always a representation, of a levity-polymorphic constructor, and
-- 'convertRep' is what spells one. A constraint is the exception: it is a
-- kind in its own right -- the @b@ of @TypeError :: forall b. ErrorMessage
-- -> b@ applied in a context -- and it has to erase to 'Type' here as it
-- does everywhere else, or the lint reads the two spellings of one kind as
-- two kinds.
convertKindArgument :: ConvertEnv -> TcType -> Either String Type
convertKindArgument env argument =
  case argument of
    KConstraint -> Right (typeSynonym (cePrimPackage env))
    _ -> convertRep env argument

visibleArgumentKinds :: ConvertEnv -> TyCon -> [TcType] -> Maybe TcType -> Either String [TcType]
visibleArgumentKinds env tyCon arguments expectedKind =
  Tc.tcVisibleArgumentKinds <$> Tc.typeApplicationKindsWith (ceKinds env) (ceKindLookup env) tyCon arguments expectedKind

kindScheme :: ConvertEnv -> TyCon -> Either String TypeScheme
kindScheme env tyCon =
  case ceKindLookup env (tyConKey tyCon) of
    Just scheme -> Right scheme
    Nothing -> Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon))
