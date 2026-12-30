{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}

-- | The conversion of evidence terms and coercions to System FC.
module Aihc.Fc.Desugar.Value.Evidence
  ( nameCastProof,
    desugarRecordSelection,
    desugarUtf8AddrLiteral,
    countUses,
    substituteVar,
    repIsStored,
    leafNames,
    rebuildField,
    castNewtype,
    newtypeFieldTypeOf,
    constructorSubstitution,
    isIdentifierText,
    familyInstanceArguments,
    familyAxiomArguments,
    familyAxiomName,
    familyRepresentationAxiomName,
    convertNewtypeAxiomArguments,
    runtimeErrorCall,
    castByName,
    desugarEvidence,
    buildDictionary,
    matchDictionary,
    desugarStringValue,
    desugarStringCharacters,
    desugarPackedString,
    isSurrogate,
    desugarTypeableIntHash,
    desugarIntegerLiteral,
    withCoercion,
    freshDictionaryBinder,
    freshEvidenceBinder,
    freshDictionaryFields,
    withDictionaryScope,
    withAlternativeScope,
    withDictionaries,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (Dictionary (..), EvidenceScope (..), PreparedValueInterface (..), RuntimeErrorFunctions (..), ValueM, ValueState (..), boxedCharConstructor, classMethodsOf, classSuperClassesOf, constructorInfoByName, constructorsAt, convertCheckedType, convertCheckedTypeArguments, convertNestedCached, convertRuntimeRep, convertTyConApplicationArguments, convertTypeBinder, convertTypeBinders, factOf, failValue, familyConstructorOf, freshBinder, freshUnique, globalFcName, globalOrigin, liftEither, lookupBindingType, lookupNewtypeTyCon, newtypeConstructorOf, newtypeOfAxiom, peelConstraints, peelForAlls, peelFunctions, predicateKey, primitiveName, topName, typeApplicationArguments, valueKinds, withTypeVariables)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Resolve (Entity (..), GlobalName (..), PackageId (..), packageIdText)
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), applySubstRep, repLeaves)
import Aihc.Tc.Annotations
  ( TcCastAnnotation (..),
  )
import Aihc.Fc.Traverse (foldlSubexpressions, mapSubexpressions)
import Aihc.Tc.Evidence qualified as Ev
import Aihc.Tc.Kind (typeVariableUniques)
import Aihc.Tc.Match (matchConstructorResult, matchTypes)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (Exact (..), Pred (..), TcType (..), TyCon, TyVarId, Unique (..), addrRep, applySubst, applySubstPred, intRep, mkTyConWithOrigin, tvUnique, tyConModuleName, tyConName, tyConPackageId, word64Rep, wordRep)
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (unless, zipWithM)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)

-- | The proof of the cast of a name, if the name has a cast that needs
-- one.
nameCastProof :: Syn.Name -> Maybe Ev.Coercion
nameCastProof name =
  case Syn.nameCast name of
    Just (TcCastAnnotation (Just proof) _) -> Just proof
    _ -> Nothing

desugarRecordSelection :: Int -> Text -> TcType -> TcType -> Binder -> [DataConInfo] -> ValueM Expr
desugarRecordSelection constructorCount label scrutineeType fieldType argument constructors = do
  facts <- gets vsFacts
  let constructorKey constructor =
        let (package, moduleName') = dciOrigin constructor
         in GlobalTerm package moduleName' (dciName constructor)
      newtypeInfos = [dataType | constructor <- constructors, Just dataType <- [newtypeConstructorOf (constructorKey constructor) facts]]
      familyInfos = [info | constructor <- constructors, Just info <- [familyConstructorOf (constructorKey constructor) facts]]
  case (newtypeInfos, familyInfos) of
    -- A data-family constructor matches the representation type: cast the
    -- record with the family axiom first, as a pattern on it does. A
    -- newtype instance has no constructor in System FC, so its field is
    -- the record cast with the representation axiom as well.
    ([], info : _) -> do
      instanceArguments <- familyInstanceArguments info scrutineeType
      axiomArguments <- familyAxiomArguments info instanceArguments
      let familyCoercion = CoAxiom (familyAxiomName info) axiomArguments
          record = ExVar (binderName argument)
      if dfiiIsNewtype info
        then pure (ExCast record (CoTrans familyCoercion (CoAxiom (familyRepresentationAxiomName info) axiomArguments)))
        else do
          caseBinder <- freshBinder "$record_scrut" (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
          fieldType' <- convertCheckedType fieldType
          alternatives <- concat <$> mapM (recordSelectorAlternative label scrutineeType fieldType) constructors
          failure <- recordSelectorFailure constructorCount label fieldType constructors
          pure (caseFromList (ExCast record familyCoercion) (Just caseBinder) fieldType' (alternatives <> failure))
    (dataType : _, _) -> do
      typeArguments <-
        case scrutineeType of
          TcTyCon _ arguments -> pure arguments
          _ -> failValue ("newtype record selector does not select from a type constructor: " <> T.unpack label)
      convertedArguments <- convertNewtypeAxiomArguments dataType typeArguments
      let tyCon = dtiTyCon dataType
          axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
      pure (ExCast (ExVar (binderName argument)) (CoAxiom axiom convertedArguments))
    ([], []) -> do
      caseBinder <- freshBinder "$record_scrut" scrutineeType
      fieldType' <- convertCheckedType fieldType
      alternatives <- concat <$> mapM (recordSelectorAlternative label scrutineeType fieldType) constructors
      failure <- recordSelectorFailure constructorCount label fieldType constructors
      pure (caseFromList (ExVar (binderName argument)) (Just caseBinder) fieldType' (alternatives <> failure))

-- | The default alternative of a record selector, when a constructor of
-- the type does not have the field. The count is the number of all
-- constructors of the type, also those that are not records. As in GHC,
-- the alternative calls @recSelError@, which throws a 'RecSelError' that a
-- program can catch.
recordSelectorFailure :: Int -> Text -> TcType -> [DataConInfo] -> ValueM [Alt]
recordSelectorFailure constructorCount label fieldType constructors
  | length (filter (any ((== Just label) . dcfiLabel) . dciFields) constructors) >= constructorCount = pure []
  | otherwise = do
      function <- gets (recordSelectorErrorFunction . vsRuntimeErrors)
      case function of
        Nothing -> pure []
        Just global -> do
          call <- runtimeErrorCall global fieldType label
          pure [Alt AltDefault [] [] body | Just body <- [call]]

recordSelectorAlternative :: Text -> TcType -> TcType -> DataConInfo -> ValueM [Alt]
recordSelectorAlternative label scrutineeType fieldType constructor =
  case List.findIndex ((== Just label) . dcfiLabel) (dciFields constructor) of
    Nothing -> pure []
    Just index -> do
      substitution <- fromMaybe Map.empty <$> constructorSubstitution constructor scrutineeType
      let (package, moduleName') = dciOrigin constructor
          constructorNameOf = Name (dciName constructor) SortDataConstructor (OriginTop package moduleName')
          existentials = dciExTyVars constructor
          reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields constructor]
      typeBinders <- convertTypeBinders existentials
      withTypeVariables existentials $ do
        -- The match of the result type gives each universal variable its
        -- type in the selector, also one that an equality of the context
        -- fixes: the selector of @wsSetup@ in @dejafu@ selects from
        -- @Program (WithSetup x) n a@, and the context @pty ~ WithSetup x@
        -- of the constructor becomes @WithSetup x ~ WithSetup x@.
        let theta = map (applySubstPred substitution) (dciTheta constructor)
        dictionaries <- mapM freshDictionaryBinder theta
        leafGroups <- freshLeafBinders "$field" (zip (map dcfiLabel (dciFields constructor)) reps)
        let leaves = concat leafGroups
            before = sum (map length (take index leafGroups))
            selectedLeaves = take (length (leafGroups !! index)) (drop before leaves)
            -- An existential variable that an equality of the context
            -- fixes is a variable of the selector type too, under another
            -- name. Each one gets a proof @selector variable ~ existential
            -- variable@ from the projection of that equality.
            projections =
              Map.fromList
                [ (tvUnique variable, List.foldl' (\proof project -> project proof) (Ev.GivenCo predicate) path)
                | predicate@(EqPred left right) <- theta,
                  variable <- existentials,
                  Just path <- [argumentPath variable left right]
                ]
            ownFieldType = applySubst substitution (dcfiType (dciFields constructor !! index))
        if Map.null projections
          then do
            selected <- rebuildField fieldType (reps !! index) (map (ExVar . binderName) selectedLeaves)
            pure [Alt (AltData constructorNameOf) typeBinders (dictionaries <> leaves) selected]
          else do
            selected <- rebuildField ownFieldType (reps !! index) (map (ExVar . binderName) selectedLeaves)
            saved <- gets vsDictionaries
            kinds <- valueKinds
            modify' (\state -> state {vsDictionaries = foldr (\(predicate, binder) -> Map.insert (predicateKey kinds predicate) binder) (vsDictionaries state) (zip theta dictionaries)})
            (proof, bindings) <- convertCoercion (Ev.Sym (liftThrough projections ownFieldType))
            modify' (\state -> state {vsDictionaries = saved})
            unless (null bindings) (failValue ("record selector cast needs evidence bindings: " <> T.unpack label))
            pure [Alt (AltData constructorNameOf) typeBinders (dictionaries <> leaves) (ExCast selected proof)]

-- | The projections that lead from two equal types to the place where the
-- right one has a variable, outermost first. A projection goes into an
-- argument of a type constructor ('Ev.NthCo', which counts the arguments
-- from the last one) or into a side of a type application ('Ev.LeftCo',
-- 'Ev.RightCo'). The type checker gives a selector only when such a path
-- reaches the variable and no type family application holds it.
argumentPath :: TyVarId -> TcType -> TcType -> Maybe [Ev.Coercion -> Ev.Coercion]
argumentPath variable left right =
  case (left, right) of
    (_, TcTyVar other) | Tc.sameTyVar variable other -> Just []
    (TcTyCon leftCon leftArguments, TcTyCon rightCon rightArguments)
      | leftCon == rightCon && length leftArguments == length rightArguments ->
          listToMaybe
            [ Ev.NthCo index : path
            | (index, (leftArgument, rightArgument)) <- zip [0 ..] (reverse (zip leftArguments rightArguments)),
              Just path <- [argumentPath variable leftArgument rightArgument]
            ]
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      listToMaybe
        ( [Ev.LeftCo : path | Just path <- [argumentPath variable leftFunction rightFunction]]
            <> [Ev.RightCo : path | Just path <- [argumentPath variable leftArgument rightArgument]]
        )
    _ -> Nothing

-- | A proof that a type with each variable of the map replaced by the left
-- side of its proof equals the type itself.
liftThrough :: Map.Map Unique Ev.Coercion -> TcType -> Ev.Coercion
liftThrough proofs ty
  | not (mentions ty) = Ev.Refl ty
  | otherwise =
      case ty of
        TcTyVar variable -> Map.findWithDefault (Ev.Refl ty) (tvUnique variable) proofs
        TcTyCon tyCon arguments -> Ev.TyConAppCo tyCon arguments (map (liftThrough proofs) arguments) []
        TcFunTy argument result -> Ev.FunCo (liftThrough proofs argument) (liftThrough proofs result)
        TcAppTy function argument -> Ev.AppCo (liftThrough proofs function) (liftThrough proofs argument)
        _ -> Ev.Refl ty
  where
    mentions current =
      case current of
        TcTyVar variable -> Map.member (tvUnique variable) proofs
        TcTyCon _ arguments -> any mentions arguments
        TcFunTy argument result -> mentions argument || mentions result
        TcAppTy function argument -> mentions function || mentions argument
        TcForAllTy _ body -> mentions body
        TcQualTy _ body -> mentions body
        _ -> False

-- | A UTF-8 @Addr#@ literal, as GHC gives to the run-time error functions.
desugarUtf8AddrLiteral :: Text -> ValueM Expr
desugarUtf8AddrLiteral text = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (addrRep kinds)
  pure (ExLit (LitAddr representation (TE.encodeUtf8 text)) addrHashType)

-- | The number of times an expression names a variable, counted up to two.
countUses :: Name -> Expr -> Int
countUses name = go 0
  where
    go total expression
      | total >= 2 = total
      | otherwise =
          case expression of
            ExVar other -> if other == name then total + 1 else total
            ExRec bindings inner -> go (foldl' go total (map bindRhs bindings)) inner
            ExCase scrutinee _ (NE.toList -> alternatives) -> foldl' go (go total scrutinee) (map altRhs alternatives)
            _ -> foldlSubexpressions go total expression

-- | Replace every use of a variable with an expression. The name is fresh, so
-- no binder in the body shadows it.
substituteVar :: Name -> Expr -> Expr -> Expr
substituteVar name value = go
  where
    go expression =
      case expression of
        ExVar other | other == name -> value
        _ -> mapSubexpressions go expression

-- | Whether the field is one stored argument of the field type.
repIsStored :: FieldRep -> Bool
repIsStored rep =
  case rep of
    RepStored {} -> True
    _ -> False

-- | The binders of the representation leaves of the fields of a
-- constructor. Each field has a name or no name. See 'leafNames'.
freshLeafBinders :: Text -> [(Maybe Text, FieldRep)] -> ValueM [[Binder]]
freshLeafBinders prefix fields =
  zipWithM
    (zipWithM freshBinder)
    (leafNames prefix [(name, length (repLeaves rep)) | (name, rep) <- fields])
    [map fst (repLeaves rep) | (_, rep) <- fields]

-- | The names of the representation leaves of the fields of a constructor,
-- from the name and the leaf count of each field. The leaves of a field
-- with a name take that name. When such a field has more than one leaf,
-- each leaf name also has the index of the leaf in the field. The leaves
-- of a field without a name take the prefix and an index. This index
-- counts over all such leaves of the constructor, so no two leaves of the
-- constructor get the same name.
leafNames :: Text -> [(Maybe Text, Int)] -> [[Text]]
leafNames prefix = go (0 :: Int)
  where
    go next fields =
      case fields of
        [] -> []
        (Just name, count) : rest
          | isIdentifierText name,
            count == 1 ->
              [name] : go next rest
          | isIdentifierText name ->
              [name <> T.pack (show index) | index <- [0 .. count - 1]] : go next rest
        (_, count) : rest ->
          [prefix <> T.pack (show index) | index <- [next .. next + count - 1]] : go (next + count) rest

-- | Rebuild one source field from its representation leaves.
-- An unpacked product uses the representation constructor, not the source wrapper.
rebuildField :: TcType -> FieldRep -> [Expr] -> ValueM Expr
rebuildField sourceType rep leaves =
  case rep of
    RepStored _ _ ->
      case leaves of
        [leaf] -> pure leaf
        _ -> failValue "a stored field does not have one representation argument"
    RepUnpack key _ ->
      applyWorker key sourceType leaves
    RepCast tyCon arguments inner -> do
      innerType <- newtypeFieldTypeOf tyCon arguments
      innerExpr <- rebuildField innerType inner leaves
      castNewtype CoSym tyCon arguments innerExpr

applyWorker :: (PackageId, Text, Text) -> TcType -> [Expr] -> ValueM Expr
applyWorker (package, moduleName', constructorName) resultType leaves = do
  (tyCon, arguments) <-
    case resultType of
      TcTyCon tyCon arguments -> pure (tyCon, arguments)
      _ -> failValue ("representation constructor result is not a type constructor: " <> show resultType)
  types <- convertTyConApplicationArguments tyCon arguments
  let name = Name constructorName SortDataConstructor (OriginTop package moduleName')
  pure (foldl ExApp (foldl ExTyApp (ExVar name) types) leaves)

castNewtype :: (Coercion -> Coercion) -> TyCon -> [TcType] -> Expr -> ValueM Expr
castNewtype direction tyCon arguments expr = do
  dataType <- lookupNewtypeTyCon tyCon
  converted <- convertNewtypeAxiomArguments dataType arguments
  let axiom = Name ("$ax$" <> tyConName tyCon) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
  pure (ExCast expr (direction (CoAxiom axiom converted)))

newtypeFieldTypeOf :: TyCon -> [TcType] -> ValueM TcType
newtypeFieldTypeOf tyCon arguments = do
  dataType <- lookupNewtypeTyCon tyCon
  case dtiConstructors dataType of
    [constructor]
      | [field] <- dciFields constructor ->
          instantiateStored constructor (TcTyCon tyCon arguments) (dcfiType field)
    _ -> failValue ("newtype " <> T.unpack (tyConName tyCon) <> " does not have one field")

instantiateStored :: DataConInfo -> TcType -> TcType -> ValueM TcType
instantiateStored info useTy fieldTy =
  maybe fieldTy (`applySubst` fieldTy) <$> constructorSubstitution info useTy

-- | The arguments of the universal variables and of the kind variables of a
-- constructor at a use of its type.
constructorSubstitution :: DataConInfo -> TcType -> ValueM (Maybe (Map.Map Unique TcType))
constructorSubstitution info useType = do
  env <- gets vsConvertEnv
  pure (matchConstructorResult (ceKinds env) (ceKindLookup env) (dciUnivTyVars info) (dciResTy info) useType)

-- | Whether a name is an identifier, and not an operator. Only an
-- identifier names a representation leaf.
isIdentifierText :: Text -> Bool
isIdentifierText name =
  case T.uncons name of
    Just (first, rest) -> (isAlpha first || first == '_') && T.all (\character -> isAlphaNum character || character `elem` ("_'" :: String)) rest
    Nothing -> False

-- | Match the instance head against a family type. The result gives the
-- instance type variables in declaration order.
familyInstanceArguments :: DataFamilyInstanceInfo -> TcType -> ValueM [TcType]
familyInstanceArguments info familyType =
  case matchTypes [dfiiFamilyType info] [familyType] of
    Nothing -> failValue ("data-family instance " <> T.unpack (dfiiFamilyName info) <> " does not match the type " <> show familyType)
    Just substitution ->
      mapM
        ( \tyVar ->
            maybe
              (failValue ("data-family instance " <> T.unpack (dfiiFamilyName info) <> " has an unbound type variable"))
              pure
              (Map.lookup (tvUnique tyVar) substitution)
        )
        (dfiiTyVars info)

-- | The type arguments of the family axiom and the representation axiom
-- of one instance. A kind-polymorphic instance, such as
-- @Vector (Const a b)@ with @b :: k@, binds the kind variables of its
-- representation type constructor before its own type variables. The
-- conversion of the representation type application infers those kind
-- arguments, so the axiom takes all the arguments of that application.
familyAxiomArguments :: DataFamilyInstanceInfo -> [TcType] -> ValueM [Type]
familyAxiomArguments info instanceArguments = do
  representationType <- convertCheckedType (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
  pure (typeApplicationArguments representationType)

familyAxiomName :: DataFamilyInstanceInfo -> Name
familyAxiomName info =
  let tyCon = dfiiRepresentationTyCon info
   in Name (dfiiAxiomName info) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

familyRepresentationAxiomName :: DataFamilyInstanceInfo -> Name
familyRepresentationAxiomName info =
  let tyCon = dfiiRepresentationTyCon info
   in Name ("$ax$" <> T.drop 1 (tyConName tyCon)) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

-- | The type arguments of the newtype axiom of one wrap or unwrap. Each
-- visible argument is converted at the kind of its axiom binder. An
-- argument that nothing determines is @Any@ without a kind argument, and
-- the binder kind is what gives it one: a parameter of kind @Nat@ gets
-- @Any Nat@, not @Any Type@.
convertNewtypeAxiomArguments :: DataTypeInfo -> [TcType] -> ValueM [Type]
convertNewtypeAxiomArguments dataType arguments =
  if length arguments > length (dtiTyVars dataType)
    then mapM convertCheckedType arguments
    else convertTyConApplicationArguments (dtiTyCon dataType) arguments

-- | A call of a run-time error function of type @forall a. Addr# -> a@ at
-- the result type. The result type must be a lifted type with no
-- quantifier, because the function has one lifted type variable.
runtimeErrorCall :: GlobalName -> TcType -> Text -> ValueM (Maybe Expr)
runtimeErrorCall global resultType text = do
  kinds <- valueKinds
  kindEnv <- gets (ceKindLookup . vsConvertEnv)
  let lifted = Tc.runtimeRepOfTypeWith kinds kindEnv resultType == Right (Tc.liftedRep kinds)
      quantified =
        case resultType of
          TcForAllTy {} -> True
          TcQualTy {} -> True
          _ -> False
  if not lifted || quantified
    then pure Nothing
    else do
      resultType' <- convertCheckedType resultType
      coded <- desugarUtf8AddrLiteral text
      pure (Just (ExApp (ExTyApp (ExVar (globalFcName global)) resultType') coded))

-- | Cast an expression with the cast of a name, if the name has a cast that
-- needs a proof.
castByName :: Syn.Name -> Expr -> ValueM Expr
castByName name expression =
  case nameCastProof name of
    Just proof -> withCoercion proof (pure . ExCast expression)
    Nothing -> pure expression

desugarEvidence :: Ev.EvTerm -> ValueM Expr
desugarEvidence evidence =
  case evidence of
    Ev.EvVarTerm variable -> failValue ("unresolved evidence variable: " <> show variable)
    Ev.EvGiven predicate -> do
      dictionaries <- gets vsDictionaries
      kinds <- valueKinds
      case Map.lookup (predicateKey kinds predicate) dictionaries of
        Just binder -> pure (ExVar (binderName binder))
        Nothing -> failValue ("missing given dictionary for " <> show predicate)
    Ev.EvDict origin dictionaryName types subEvidence -> do
      let (packageName, moduleName') = origin
          package = PackageId packageName
          name = Name dictionaryName SortValue (OriginTop package moduleName')
      declaredType <- lookupBindingType (GlobalTerm package moduleName' dictionaryName)
      let build = do
            convertedTypes <- convertCheckedTypeArguments declaredType types
            evidenceArguments <- mapM desugarEvidence subEvidence
            pure (foldl ExApp (foldl ExTyApp (ExVar name) convertedTypes) evidenceArguments)
      -- A dictionary function applied to dictionaries builds a new
      -- dictionary each time the application runs. Each occurrence of a
      -- class method has its own evidence term, so a module builds the
      -- same dictionary at many sites. A dictionary without sub-evidence
      -- is a global already.
      case instantiatedDictionaryType declaredType types subEvidence of
        Just dictionaryType -> shareDictionary evidence dictionaryType build
        Nothing -> build
    Ev.EvCoercible constructor left right -> do
      -- The class can be kind-polymorphic, as @~@ is, so the constructor
      -- takes the kind arguments before the two types.
      arguments <- convertTyConApplicationArguments constructor [left, right]
      pure (foldl ExTyApp (ExVar (classDictConName constructor)) arguments)
    Ev.EvWithDict adapter arguments fieldType target targetArguments proof -> withoutEvidenceScope $ do
      let (variables, methodBody) = peelForAlls fieldType
          (argumentTypes, _) = peelFunctions 2 methodBody
      withTypeVariables variables $ do
        typeBinders <- convertTypeBinders variables
        binders <- mapM (freshBinder "$with_dict") argumentTypes
        case binders of
          [value, continuation] -> do
            targetTypes <- convertTyConApplicationArguments target targetArguments
            valueExpression <- withCoercion proof (pure . ExCast (ExVar (binderName value)))
            dictionary <- buildDictionary target targetTypes [valueExpression]
            let body = ExApp (ExVar (binderName continuation)) dictionary
                method = foldr ExTyLam (foldr ExLam body binders) typeBinders
            adapterTypes <- convertTyConApplicationArguments adapter arguments
            buildDictionary adapter adapterTypes [method]
          _ -> failValue "invalid checked dictionary adapter type"
    Ev.EvEqualityDict constructor left right proof -> do
      arguments <- convertTyConApplicationArguments constructor [left, right]
      withCoercion proof $ \coercion ->
        pure (ExApp (foldl ExTyApp (ExVar (classDictConName constructor)) arguments) (ExCoercion coercion))
    Ev.EvCoercion coercion -> withCoercion coercion (pure . ExCoercion)
    Ev.EvSuperClass _ _ sourcePredicate fieldTypes fieldIndex -> do
      resultType <- superClassResultType sourcePredicate fieldTypes fieldIndex
      shareSuperClass evidence resultType (desugarSuperClass evidence)
    Ev.EvCast inner coercion -> do
      expression <- desugarEvidence inner
      withCoercion coercion (pure . ExCast expression)
    Ev.EvTypeable origin ty constructor kindArguments arguments -> desugarTypeableEvidence origin ty constructor kindArguments arguments
    Ev.EvTypeableLiteral origin ty helperOrigin helper singleton -> desugarTypeableLiteral origin ty helperOrigin helper singleton
    Ev.EvTypeableApp origin function argument functionEvidence argumentEvidence -> desugarTypeableApp origin function argument functionEvidence argumentEvidence
    Ev.EvTypeLit origin ty literal -> desugarTypeLitEvidence origin ty literal
    Ev.EvTypeLam variable body ->
      withoutEvidenceScope (ExTyLam <$> convertTypeBinder variable <*> desugarEvidence body)
    Ev.EvDictLam predicate _ body -> withoutEvidenceScope $ do
      binder <- freshDictionaryBinder predicate
      body' <- withDictionaries [Dictionary predicate binder] (desugarEvidence body)
      pure (ExLam binder body')
    Ev.EvTypeApp function argument ->
      ExTyApp <$> desugarEvidence function <*> convertCheckedType argument
    Ev.EvDictApp function argument ->
      ExApp <$> desugarEvidence function <*> desugarEvidence argument
    Ev.EvCallStackPush (packageName, moduleName') function site parent -> desugarCallStackPush (packageName, moduleName') function site parent
    Ev.EvCallStackEmpty origin -> desugarCallStackEmpty origin
    Ev.EvExceptionContextEmpty (packageName, moduleName') ->
      pure (ExVar (Name "emptyExceptionContext" SortValue (OriginTop (PackageId packageName) moduleName')))
    Ev.EvHasField classTyCon classArguments recordType fieldType label constructorKeys -> withoutEvidenceScope $ do
      -- The dictionary of the one-method class holds a function that
      -- selects the field from the record.
      facts <- gets vsFacts
      let constructors =
            [ constructor
            | (package, moduleName', name) <- constructorKeys,
              constructor <- constructorsAt (PackageId package, moduleName') name facts
            ]
      argument <- freshBinder "$record" recordType
      selection <- desugarRecordSelection (length constructors) label recordType fieldType argument constructors
      classTypes <- convertTyConApplicationArguments classTyCon classArguments
      buildDictionary classTyCon classTypes [ExLam argument selection]
    Ev.EvRecursive predicate dictionaryType body -> withoutEvidenceScope $ do
      -- The body names the dictionary as a given of its own predicate.
      binder <- freshEvidenceBinder dictionaryType
      body' <- withDictionaries [Dictionary predicate binder] (desugarEvidence body)
      pure (ExRec [Bind binder body'] (ExVar (binderName binder)))
    Ev.EvRecursiveGroup bindings body -> withoutEvidenceScope $ do
      -- Each binding and the body name the dictionaries of the group as
      -- givens of their predicates.
      binders <- mapM (\(_, dictionaryType, _) -> freshEvidenceBinder dictionaryType) bindings
      withDictionaries (zipWith (\(predicate, _, _) binder -> Dictionary predicate binder) bindings binders) $ do
        dictionaries <- mapM (\(_, _, dictionary) -> desugarEvidence dictionary) bindings
        body' <- desugarEvidence body
        pure (ExRec (zipWith Bind binders dictionaries) body')

-- | Build the case chain that selects one superclass field.
desugarSuperClass :: Ev.EvTerm -> ValueM Expr
desugarSuperClass evidence =
  case evidence of
    Ev.EvSuperClass source _ sourcePredicate fieldTypes fieldIndex -> do
      sourceExpression <- desugarEvidence source
      classTyCon <-
        case sourcePredicate of
          ClassPred classTyCon _ -> pure classTyCon
          EqPred {} -> failValue "cannot select a superclass from equality evidence"
          QuantifiedPred {} -> failValue "cannot select a superclass from quantified evidence before application"
          IParamPred {} -> failValue "cannot select a superclass from implicit-parameter evidence"
          IrredPred constraint
            | (TcTyCon constructor _, _) <- Tc.collectTypeApplications constraint -> pure constructor
          IrredPred {} -> failValue "cannot select a superclass from an irreducible constraint before it reduces"
      sourceBinder <- freshDictionaryBinder sourcePredicate
      fieldBinders <- freshDictionaryFields classTyCon fieldTypes
      selected <-
        case drop fieldIndex fieldBinders of
          field : _ -> pure field
          [] -> failValue "superclass field index is outside the dictionary layout"
      resultType <- superClassResultType sourcePredicate fieldTypes fieldIndex
      pure
        ( caseFromList
            sourceExpression
            (Just sourceBinder)
            resultType
            [Alt (AltData (classDictConName classTyCon)) [] fieldBinders (ExVar (binderName selected))]
        )
    _ -> failValue "superclass projection expects superclass evidence"

-- | The type of the superclass field that a projection selects.
superClassResultType :: Pred -> [TcType] -> Int -> ValueM Type
superClassResultType sourcePredicate fieldTypes fieldIndex = do
  fields <-
    case sourcePredicate of
      ClassPred classTyCon _ -> dictionaryFieldTypes classTyCon fieldTypes
      _ -> mapM convertCheckedType fieldTypes
  case drop fieldIndex fields of
    fieldType : _ -> pure fieldType
    [] -> failValue "superclass field type index is outside the dictionary layout"

-- | The System FC types of the fields of a class dictionary.
--
-- A superclass that the class declares as an equality, such as @a ~ b@ in
-- @class (a ~ b) => C a b@, is a bare proof. A superclass that the class
-- declares in a different form, such as @c1@ of the constraint tuple
-- @(c1, c2)@, is a lifted value of the type that the class argument
-- gives. When that argument is @a ~ b@, the field is the dictionary of the
-- class @~@, and not the proof itself.
dictionaryFieldTypes :: TyCon -> [TcType] -> ValueM [Type]
dictionaryFieldTypes classTyCon fieldTypes = do
  declared <- gets (classSuperClassesOf (Tc.tyConKey classTyCon) . vsFacts)
  env <- gets vsConvertEnv
  let isEquality ty =
        case Tc.collectTypeApplications ty of
          (TcTyCon tyCon _, _) -> Tc.isEqualityTyCon (ceKinds env) tyCon
          _ -> False
      convert (Just declaredType) fieldType
        | not (isEquality declaredType) =
            case convertNestedType env fieldType of
              Left message -> failValue (message <> " while converting " <> show fieldType)
              Right converted -> pure converted
      convert _ fieldType = convertCheckedType fieldType
  zipWithM convert (map Just declared <> repeat Nothing) fieldTypes

-- | Whether the dictionary of a class is a newtype of its one method. See
-- 'classHasNewtypeDictionary'. The facts of the class must be known: a
-- wrong guess makes a dictionary that the other modules read wrongly.
dictionaryIsNewtype :: TyCon -> ValueM Bool
dictionaryIsNewtype classTyCon = do
  facts <- gets vsFacts
  kinds <- valueKinds
  let key = Tc.tyConKey classTyCon
  case factOf preparedClassMethods (globalOrigin key) key facts of
    Just methods -> pure (classHasNewtypeDictionary kinds classTyCon (length (classSuperClassesOf key facts)) (length methods))
    Nothing -> failValue ("missing class facts for the dictionary of " <> T.unpack (Tc.tyConName classTyCon))

-- | Build a class dictionary from the type arguments of the class and the
-- fields. A newtype dictionary is its one field, cast to the dictionary
-- type.
buildDictionary :: TyCon -> [Type] -> [Expr] -> ValueM Expr
buildDictionary classTyCon typeArguments fields = do
  isNewtype <- dictionaryIsNewtype classTyCon
  pure $ case fields of
    [field]
      | isNewtype -> ExCast field (CoSym (CoAxiom (classDictAxiomName classTyCon) typeArguments))
    _ -> foldl ExApp (foldl ExTyApp (ExVar (classDictConName classTyCon)) typeArguments) fields

-- | Bind the fields of a class dictionary in the body. The case binder has
-- the dictionary type. A newtype dictionary is not evaluated: its field is
-- the dictionary, cast to the field type, as in GHC.
matchDictionary :: TyCon -> Expr -> Binder -> Type -> [Binder] -> Expr -> ValueM Expr
matchDictionary classTyCon scrutinee caseBinder resultType fields body = do
  isNewtype <- dictionaryIsNewtype classTyCon
  case fields of
    [field]
      | isNewtype ->
          case dictionaryTypeArguments (binderType caseBinder) of
            Just typeArguments ->
              pure (ExLet (Bind field (ExCast scrutinee (CoAxiom (classDictAxiomName classTyCon) typeArguments))) body)
            Nothing -> failValue ("the dictionary of " <> T.unpack (Tc.tyConName classTyCon) <> " does not have its class type")
    _ -> pure (caseFromList scrutinee (Just caseBinder) resultType [Alt (AltData (classDictConName classTyCon)) [] fields body])
  where
    dictionaryTypeArguments = go []
      where
        go arguments ty =
          case ty of
            TyApp function argument -> go (argument : arguments) function
            TyCon name
              | name == classDictTypeName classTyCon -> Just arguments
            _ -> Nothing

-- | One entry of the call stack of an occurrence with @HasCallStack@. The
-- site is two literals, and the pushCallSite# function of
-- @GHC.Internal.Stack.Types@ reads them. The occurrences of a module share
-- the second literal. A program has many occurrences, so an expression that
-- makes the location here would be a large part of its code.
desugarCallStackPush :: (Text, Text) -> Text -> Ev.CallSite -> Ev.EvTerm -> ValueM Expr
desugarCallStackPush (packageName, moduleName') function site parent = do
  parent' <- desugarEvidence parent
  (currentPackage, currentModule) <- gets vsModuleOrigin
  let number select = T.pack (show (select site))
  siteLiteral <- desugarUtf8AddrLiteral (T.intercalate "\n" [function, number Ev.callSiteStartLine, number Ev.callSiteStartColumn, number Ev.callSiteEndLine, number Ev.callSiteEndColumn])
  fileLiteral <- desugarUtf8AddrLiteral (T.intercalate "\n" [packageIdText currentPackage, currentModule, Ev.callSiteFile site])
  pure (foldl ExApp (ExVar (Name "pushCallSite#" SortValue (OriginTop (PackageId packageName) moduleName'))) [siteLiteral, fileLiteral, parent'])

-- | The call stack of an occurrence that starts a new stack.
desugarCallStackEmpty :: (Text, Text) -> ValueM Expr
desugarCallStackEmpty (packageName, moduleName') =
  pure (ExVar (Name "emptyCallStack" SortValue (OriginTop (PackageId packageName) moduleName')))

-- | A boxed string literal, for source literals and compiler-generated code
-- alike.
--
-- Like GHC, a literal of at most one character is a spelled-out list, and a
-- longer literal is unpacked at run time from a NUL-terminated @Addr#@
-- literal. A literal made only of characters between @\\1@ and @\\127@ is
-- stored as Latin-1; any other literal is stored as modified UTF-8, where
-- the NUL character is encoded as the overlong two-byte sequence
-- @0xC0 0x80@ so that it never terminates the string.
desugarStringValue :: Text -> ValueM Expr
desugarStringValue = desugarStringCharacters . T.unpack

-- | As 'desugarStringValue', for characters that can be surrogates.
desugarStringCharacters :: [Char] -> ValueM Expr
desugarStringCharacters value = do
  charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
  kinds <- valueKinds
  case value of
    _ : _ : _ -> desugarPackedString value Nothing
    _ -> do
      charName <- primitiveName "GHC.Types" "Char" SortTypeConstructor
      charConstructor <- boxedCharConstructor
      representation <- convertRuntimeRep (wordRep kinds)
      desugarFcList
        (TyCon charName)
        [ExApp (ExVar charConstructor) (ExLit (LitChar representation character) charHashType) | character <- value]

-- | Encode a string literal, with an optional list suffix that stays lazy.
desugarPackedString :: [Char] -> Maybe Expr -> ValueM Expr
desugarPackedString characters suffix = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  let (encoding, bytes)
        | all latin1Safe characters = ("", BS.pack (map (fromIntegral . fromEnum) characters))
        | otherwise = ("Utf8", BS.concat (map modifiedUtf8 characters))
      prefix = if isJust suffix then "unpackAppendCString" else "unpackCString"
  unpackName <- primitiveName "GHC.CString" (prefix <> encoding <> "#") SortValue
  representation <- convertRuntimeRep (addrRep kinds)
  let unpacked = ExApp (ExVar unpackName) (ExLit (LitAddr representation bytes) addrHashType)
  pure (maybe unpacked (ExApp unpacked) suffix)
  where
    latin1Safe character = character >= '\1' && character <= '\127'
    modifiedUtf8 '\0' = BS.pack [0xC0, 0x80]
    -- A 'Text' cannot hold a surrogate, thus encode its three bytes here.
    modifiedUtf8 character
      | isSurrogate character = BS.pack [0xED, 0x80 + fromIntegral (code `div` 64 `mod` 64), 0x80 + fromIntegral (code `mod` 64)]
      | otherwise = TE.encodeUtf8 (T.singleton character)
      where
        code = fromEnum character

isSurrogate :: Char -> Bool
isSurrogate character = character >= '\xD800' && character <= '\xDFFF'

-- | The dictionary of a @KnownNat@, @KnownSymbol@, or @KnownChar@
-- constraint.
--
-- The class has one field, which is the literal's value, so the dictionary
-- is its constructor applied to the literal type and that value. A natural
-- goes through the 'Integer' builder, which already spells a value past
-- @maxWord@, and then through the primitive conversion.
desugarTypeLitEvidence :: Maybe (Text, Text) -> TcType -> Tc.TyLit -> ValueM Expr
desugarTypeLitEvidence origin ty literal = do
  charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
  (className, value) <-
    case literal of
      Tc.TyLitNat natural -> do
        integer <- desugarIntegerLiteral natural
        convert <- primitiveName "GHC.Prim.Natural" "naturalFromInteger#" SortValue
        pure ("KnownNat", ExApp (ExVar convert) integer)
      Tc.TyLitSymbol symbol -> ("KnownSymbol",) <$> desugarStringValue symbol
      Tc.TyLitChar character -> do
        kinds <- valueKinds
        constructor <- boxedCharConstructor
        representation <- convertRuntimeRep (wordRep kinds)
        pure ("KnownChar", ExApp (ExVar constructor) (ExLit (LitChar representation character) charHashType))
  classOrigin <-
    case origin of
      Just (packageName, moduleName') -> pure (PackageId packageName, moduleName')
      Nothing -> failValue ("type-literal evidence has no origin for " <> T.unpack className)
  let (package, moduleName') = classOrigin
      classTyCon = mkTyConWithOrigin package moduleName' className 1
  typeArguments <- convertTyConApplicationArguments classTyCon [ty]
  buildDictionary classTyCon typeArguments [value]

desugarTypeableLiteral :: Maybe (Text, Text) -> TcType -> Maybe (Text, Text) -> Text -> Ev.EvTerm -> ValueM Expr
desugarTypeableLiteral origin ty helperOrigin helper evidence = do
  singleton <- desugarEvidence evidence
  function <- case helperOrigin of
    Just (packageName, moduleName') -> pure (Name helper SortValue (OriginTop (PackageId packageName) moduleName'))
    Nothing -> typeableName origin "Type.Reflection.Literal" helper SortValue
  argument <- convertCheckedType ty
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  typeArguments <- typeableTypeArguments className ty
  let representation = ExApp (ExTyApp (ExVar function) argument) singleton
  typeableDictionary className typeArguments representation

-- | The representation of @f x@ is @mkTrApp@ of the representations of
-- @f@ and @x@.
desugarTypeableApp :: Maybe (Text, Text) -> TcType -> TcType -> Ev.EvTerm -> Ev.EvTerm -> ValueM Expr
desugarTypeableApp origin function argument functionEvidence argumentEvidence = do
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  selector <- typeableName origin "Type.Reflection" "typeRep#" SortValue
  application <- typeableName origin "Type.Reflection" "mkTrApp" SortValue
  let ty = Tc.mkAppTy function argument
  functionArguments <- typeableTypeArguments className function
  argumentArguments <- typeableTypeArguments className argument
  resultArguments <- typeableTypeArguments className ty
  case (functionArguments, argumentArguments, resultArguments) of
    ([_, functionType], [argumentKind, argumentType], [resultKind, _]) -> do
      functionDictionary <- desugarEvidence functionEvidence
      argumentDictionary <- desugarEvidence argumentEvidence
      let functionRep = ExApp (foldl ExTyApp (ExVar selector) functionArguments) functionDictionary
          argumentRep = ExApp (foldl ExTyApp (ExVar selector) argumentArguments) argumentDictionary
          representation =
            ExApp (ExApp (foldl ExTyApp (ExVar application) [argumentKind, resultKind, functionType, argumentType]) functionRep) argumentRep
      typeableDictionary className resultArguments representation
    _ -> failValue "Typeable evidence for an application has no kind arguments"

desugarTypeableEvidence :: Maybe (Text, Text) -> TcType -> Ev.TypeableTyCon -> [(TcType, Ev.EvTerm)] -> [Ev.EvTerm] -> ValueM Expr
desugarTypeableEvidence origin rawTy constructor kindArguments argumentEvidence = do
  let ty = kindedTypeableType rawTy kindArguments
  (_, _, _, argumentTypes) <- typeableTypeView ty
  unless (length argumentTypes == length argumentEvidence) (failValue "Typeable evidence argument count does not match its type")
  argumentRepresentations <- zipWithM (desugarTypeableArgument origin) argumentTypes argumentEvidence
  kindRepresentations <- mapM (uncurry (desugarTypeableArgument origin)) kindArguments
  representation <- desugarTypeRepresentation origin ty constructor kindRepresentations argumentRepresentations
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  typeArguments <- typeableTypeArguments className ty
  typeableDictionary className typeArguments representation

desugarTypeableArgument :: Maybe (Text, Text) -> TcType -> Ev.EvTerm -> ValueM Expr
desugarTypeableArgument origin rawTy evidence = do
  dictionary <- desugarEvidence evidence
  selector <- typeableName origin "Type.Reflection" "typeRep#" SortValue
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  someTypeRepConstructor <- typeableName origin "Type.Reflection" "SomeTypeRep" SortDataConstructor
  let ty = case evidence of
        Ev.EvTypeable _ _ _ kindArguments _ -> kindedTypeableType rawTy kindArguments
        _ -> rawTy
  typeArguments <- typeableTypeArguments className ty
  let typeRepValue = ExApp (foldl ExTyApp (ExVar selector) typeArguments) dictionary
  pure (ExApp (foldl ExTyApp (ExVar someTypeRepConstructor) typeArguments) typeRepValue)

-- | A type constructor application with the kind arguments that the
-- @Typeable@ evidence of the application records. A saturated application
-- has no kind arguments of its own. Its argument types do not always fix
-- them: in @Location (Tok "base")@ with @data family Tok (arg :: Symbol) ::
-- k@, only the position of @Tok "base"@ fixes @k@. The type checker records
-- that kind in the evidence.
kindedTypeableType :: TcType -> [(TcType, Ev.EvTerm)] -> TcType
kindedTypeableType ty kindArguments =
  case Tc.collectTypeApplications ty of
    (TcTyCon tyCon arguments, appliedArguments)
      | not (null kindArguments) ->
          foldl TcAppTy (TcKindedTyCon tyCon (map fst kindArguments)) (arguments <> appliedArguments)
    _ -> ty

desugarTypeRepresentation :: Maybe (Text, Text) -> TcType -> Ev.TypeableTyCon -> [Expr] -> [Expr] -> ValueM Expr
desugarTypeRepresentation origin ty constructor kindRepresentations arguments = do
  someTypeRepName <- typeableName origin "Type.Reflection" "SomeTypeRep" SortTypeConstructor
  typeRepConstructor <- typeableName origin "Type.Reflection" "TypeRep" SortDataConstructor
  tyCon <- desugarTypeableTyCon constructor
  argumentList <- desugarFcList (TyCon someTypeRepName) arguments
  typeArguments <- typeableTypeArguments typeRepConstructor ty
  kindArguments <- desugarFcList (TyCon someTypeRepName) kindRepresentations
  pure (ExApp (ExApp (ExApp (foldl ExTyApp (ExVar typeRepConstructor) typeArguments) tyCon) kindArguments) argumentList)

-- | Convert the checked constructor metadata into runtime values.
desugarTypeableTyCon :: Ev.TypeableTyCon -> ValueM Expr
desugarTypeableTyCon (Ev.TypeableTyCon constructor arity kind) = do
  tyConConstructor <- primitiveName "GHC.Types" "TyCon" SortDataConstructor
  moduleConstructor <- primitiveName "GHC.Types" "Module" SortDataConstructor
  packageName <- desugarTrName (packageIdText (tyConPackageId constructor))
  moduleValue <- desugarTrName (tyConModuleName constructor)
  nameValue <- desugarTrName (tyConName constructor)
  kindArgs <- desugarTypeableIntHash arity
  kindRep <- desugarTypeableKind kind
  word64Type <- TyCon <$> primitiveName "GHC.Prim" "Word64#" SortTypeConstructor
  word64Representation <- convertRuntimeRep . word64Rep =<< valueKinds
  let modul = foldl ExApp (ExVar moduleConstructor) [packageName, moduleValue]
      word value = ExLit (LitInt word64Representation (toInteger value)) word64Type
      (high, low) = typeableFingerprint constructor
  pure (foldl ExApp (ExVar tyConConstructor) [word high, word low, modul, nameValue, kindArgs, kindRep])

-- | The fingerprint of a type constructor. It must be the same as the
-- fingerprint that @mkTyCon@ of @Type.Reflection.Unsafe@ makes at run time:
-- the hash of @GHC.Fingerprint@ on the UTF-8 text of the three names, with a
-- NUL between them. The hash is FNV-1a from two offset bases.
typeableFingerprint :: Tc.TyCon -> (Word64, Word64)
typeableFingerprint constructor = (lane offsetBasis, lane (offsetBasis `xor` 0x9e3779b97f4a7c15))
  where
    bytes = TE.encodeUtf8 (T.intercalate "\NUL" [packageIdText (tyConPackageId constructor), tyConModuleName constructor, tyConName constructor])
    lane basis = BS.foldl' (\hash byte -> (hash `xor` fromIntegral byte) * 0x100000001b3) basis bytes
    offsetBasis = 0xcbf29ce484222325

desugarTypeableInt :: Int -> ValueM Expr
desugarTypeableInt value = do
  constructor <- primitiveName "GHC.Types" "I#" SortDataConstructor
  ExApp (ExVar constructor) <$> desugarTypeableIntHash value

desugarTypeableIntHash :: Int -> ValueM Expr
desugarTypeableIntHash value = do
  intHashType <- TyCon <$> primitiveName "GHC.Prim" "Int#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (intRep kinds)
  pure (ExLit (LitInt representation (fromIntegral value)) intHashType)

desugarTypeableKind :: Ev.TypeableKind -> ValueM Expr
desugarTypeableKind kind =
  case kind of
    Ev.TypeableKindVar index -> do
      -- The field of 'KindRepVar' is a strict 'Int', which aihc-tc can
      -- unpack. The argument then is the 'Int#' itself.
      constructor <- primitiveName "GHC.Types" "KindRepVar" SortDataConstructor
      info <- constructorInfoByName constructor
      argument <- case info of
        Just constructorInfo' | not (all (repIsStored . dcfiRep) (dciFields constructorInfo')) -> desugarTypeableIntHash index
        _ -> desugarTypeableInt index
      pure (ExApp (ExVar constructor) argument)
    Ev.TypeableKindType representation -> construct "KindRepTYPE" . (: []) =<< runtimeValue representation
    Ev.TypeableKindFun argument result -> do
      left <- desugarTypeableKind argument
      right <- desugarTypeableKind result
      construct "KindRepFun" [left, right]
    Ev.TypeableKindApp function argument -> do
      left <- desugarTypeableKind function
      right <- desugarTypeableKind argument
      construct "KindRepApp" [left, right]
    Ev.TypeableKindCon constructor arguments -> do
      con <- desugarTypeableTyCon constructor
      args <- mapM desugarTypeableKind arguments
      kindName <- primitiveName "GHC.Types" "KindRep" SortTypeConstructor
      argList <- desugarFcList (TyCon kindName) args
      construct "KindRepTyConApp" [con, argList]
    Ev.TypeableKindLit literal -> do
      -- The text is the source text of the literal.
      let (sort, text) = case literal of
            Tc.TyLitNat natural -> ("TypeLitNat", show natural)
            Tc.TyLitSymbol symbol -> ("TypeLitSymbol", show (T.unpack symbol))
            Tc.TyLitChar character -> ("TypeLitChar", show character)
      sortValue <- construct sort []
      textValue <- desugarStringValue (T.pack text)
      construct "KindRepTypeLitD" [sortValue, textValue]
  where
    construct name arguments = do
      constructor <- primitiveName "GHC.Types" name SortDataConstructor
      pure (foldl ExApp (ExVar constructor) arguments)
    runtimeValue (TcTyCon constructor arguments) = do
      values <- mapM runtimeValue arguments
      construct (tyConName constructor) values
    runtimeValue ty = failValue ("runtime representation is not concrete: " <> show ty)

-- | A @GHC.Types.TrName@ holding a name. A name of ASCII characters other
-- than NUL is a static C string, thus a Typeable comparison reads its bytes
-- and allocates no list. Any other name uses the dynamic form with a list,
-- which is what 'desugarStringValue' builds.
desugarTrName :: Text -> ValueM Expr
desugarTrName value
  | T.all (\character -> character >= '\1' && character <= '\127') value = do
      constructor <- primitiveName "GHC.Types" "TrNameS" SortDataConstructor
      addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
      representation <- convertRuntimeRep . addrRep =<< valueKinds
      let bytes = BS.pack (map (fromIntegral . fromEnum) (T.unpack value))
      pure (ExApp (ExVar constructor) (ExLit (LitAddr representation bytes) addrHashType))
  | otherwise = do
      constructor <- primitiveName "GHC.Types" "TrNameD" SortDataConstructor
      ExApp (ExVar constructor) <$> desugarStringValue value

desugarFcList :: Type -> [Expr] -> ValueM Expr
desugarFcList elementType elements = do
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) elementType
      cons item = ExApp (ExApp (ExTyApp (ExVar consName) elementType) item)
  pure (foldr cons nil elements)

-- | A name of the Typeable machinery, in the module that the evidence came
-- from or in the fallback module.
--
-- A name reached this way does not go through the export list of the module
-- that defines it, so the module has to keep it public.
typeableName :: Maybe (Text, Text) -> Text -> Text -> Sort -> ValueM Name
typeableName origin fallbackModule name sort =
  case origin of
    Just (packageName, moduleName') ->
      let selectedModule = if fallbackModule == "Type.Reflection" then moduleName' else fallbackModule
       in pure (Name name sort (OriginTop (PackageId packageName) selectedModule))
    Nothing -> failValue ("Typeable evidence has no origin for " <> T.unpack name)

-- | The @Typeable@ dictionary of a type representation.
typeableDictionary :: Name -> [Type] -> Expr -> ValueM Expr
typeableDictionary className typeArguments representation = case nameOrigin className of
  OriginTop package moduleName' ->
    buildDictionary (mkTyConWithOrigin package moduleName' (nameText className) 1) typeArguments [representation]
  _ -> failValue "Typeable class has no module origin"

-- | Use the checked kind scheme of a Typeable support type.
typeableTypeArguments :: Name -> TcType -> ValueM [Type]
typeableTypeArguments name argument = case nameOrigin name of
  OriginTop package moduleName' ->
    convertTyConApplicationArguments (mkTyConWithOrigin package moduleName' (nameText name) 1) [argument]
  _ -> failValue "Typeable support type has no module origin"

-- | The type constructor of a type and its arguments, with the package and
-- the module that name the constructor.
typeableTypeView :: TcType -> ValueM (Text, Text, Text, [TcType])
typeableTypeView ty =
  case Tc.collectTypeApplications ty of
    (TcTyCon tyCon arguments, appliedArguments) ->
      pure (packageIdText (tyConPackageId tyCon), tyConModuleName tyCon, tyConName tyCon, arguments <> appliedArguments)
    -- The evidence contains the kind arguments of a partial application.
    (TcKindedTyCon tyCon _, arguments) ->
      pure (packageIdText (tyConPackageId tyCon), tyConModuleName tyCon, tyConName tyCon, arguments)
    (TcFunTy argument result, []) -> do
      package <- gets (cePrimPackage . vsConvertEnv)
      pure (packageIdText package, "GHC.Types", "(->)", [argument, result])
    -- The bare arrow, or the arrow applied to its argument type only.
    (TcArrowTy, arguments) -> do
      package <- gets (cePrimPackage . vsConvertEnv)
      pure (packageIdText package, "GHC.Types", "(->)", arguments)
    _ -> failValue ("cannot construct Typeable evidence for " <> show ty)

desugarIntegerLiteral :: Integer -> ValueM Expr
desugarIntegerLiteral value = do
  intHashType <- TyCon <$> primitiveName "GHC.Prim" "Int#" SortTypeConstructor
  wordHashType <- TyCon <$> primitiveName "GHC.Prim" "Word#" SortTypeConstructor
  constructor <- primitiveName "GHC.Prim.Integer" "IS" SortDataConstructor
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  intRepresentation <- convertRuntimeRep (intRep kinds)
  wordRepresentation <- convertRuntimeRep (wordRep kinds)
  addrRepresentation <- convertRuntimeRep (addrRep kinds)
  let small integer = ExApp (ExVar constructor) (ExLit (LitInt intRepresentation integer) intHashType)
      int integer = ExLit (LitInt intRepresentation integer) intHashType
      coreName text = Name text SortValue (nameOrigin constructor)
      apply name = foldl ExApp (ExVar (coreName name))
      word integer = ExLit (LitInt wordRepresentation integer) wordHashType
      sign = if value < 0 then 0 else 1
      magnitude = abs value
      limbs = magnitudeLimbs magnitude
      -- A literal above two words is static data and one call, not code for each limb.
      limbBytes = BS.pack (concatMap limbLittleEndianBytes limbs)
  pure
    ( if value >= minInt && value <= maxInt
        then small value
        else
          if magnitude <= maxWord
            then apply "integerFromTwoWords#" [int sign, word 0, word magnitude]
            else
              apply
                "integerFromLimbs#"
                [ int sign,
                  ExLit (LitAddr addrRepresentation limbBytes) addrHashType,
                  int (fromIntegral (length limbs))
                ]
    )
  where
    wordBase = 18446744073709551616
    maxWord = wordBase - 1
    magnitudeLimbs 0 = []
    magnitudeLimbs integer =
      let (high, low) = integer `quotRem` wordBase
       in low : magnitudeLimbs high
    limbLittleEndianBytes limb =
      [fromIntegral ((limb `div` (256 ^ index)) `mod` 256) | index <- [0 .. 7 :: Int]]
    maxInt = 9223372036854775807
    minInt = -9223372036854775808

-- | Give dictionary evidence a local binder before the cast.
withCoercion :: Ev.Coercion -> (Coercion -> ValueM Expr) -> ValueM Expr
withCoercion proof use = do
  (converted, bindings) <- convertCoercion proof
  body <- use converted
  pure (foldr ExLet body bindings)

convertCoercion :: Ev.Coercion -> ValueM (Coercion, [Bind])
convertCoercion = convertCoercionWithExpectedKind Nothing

-- | Convert a coercion at the kind of its two sides. When the place of the
-- coercion does not give the kind, a side of the coercion gives it. The
-- kind arguments of a partial application such as @M1 (K1 a)@ need it:
-- the arguments alone do not determine them.
convertCoercionWithExpectedKind :: Maybe TcType -> Ev.Coercion -> ValueM (Coercion, [Bind])
convertCoercionWithExpectedKind expectedKind coercion = do
  sideKind <- coercionKind coercion
  convertCoercionAtKind (expectedKind <|> sideKind) coercion

-- | The kind of the two sides of a coercion, when a side gives it. A kind
-- that contains a kind variable of a constructor in the side is not
-- determined, and it is no kind.
coercionKind :: Ev.Coercion -> ValueM (Maybe TcType)
coercionKind coercion = do
  env <- gets vsConvertEnv
  pure $ do
    side <- coercionSideType coercion
    kind <- either (const Nothing) Just (typeKindInEnv env side)
    let open = Tc.argumentKindVariablesWith (ceKindLookup env) side
    if any (`elem` open) (typeVariableUniques kind) then Nothing else Just kind

convertCoercionAtKind :: Maybe TcType -> Ev.Coercion -> ValueM (Coercion, [Bind])
convertCoercionAtKind expectedKind coercion =
  case coercion of
    Ev.EvidenceCo predicate evidence -> do
      expression <- desugarEvidence evidence
      binder <- freshDictionaryBinder predicate
      pure (CoVar (binderName binder), [Bind binder expression])
    Ev.GivenCo predicate -> do
      dictionaries <- gets vsDictionaries
      kinds <- valueKinds
      case Map.lookup (predicateKey kinds predicate) dictionaries of
        Just binder -> pure (CoVar (binderName binder), [])
        Nothing -> failValue ("missing given equality for " <> show predicate)
    Ev.CoVar (Ev.EvVar unique) -> pure (CoVar (Name "c" SortValue (OriginLocal unique)), [])
    -- A coercion relates types, not contexts. Thus an equality in the
    -- type is the dictionary type of the class @~@, as in an argument of
    -- a constraint tuple, and not the type of a bare proof.
    Ev.Refl ty -> (,[]) . CoRefl <$> convertNestedCached True expectedKind ty
    Ev.Sym inner -> unary CoSym inner
    Ev.Trans left right -> binary CoTrans left right
    -- A projection, an application, and an arrow have parts whose kinds
    -- are not the kind of the whole. Each part gets its own kind.
    Ev.NthCo index proof -> part (CoNth index) proof
    Ev.LeftCo proof -> part CoLeft proof
    Ev.RightCo proof -> part CoRight proof
    Ev.KindCo proof -> part CoKind proof
    -- The function of an application has an arrow kind from the kind of
    -- the argument to the kind of the application.
    Ev.AppCo function argument -> do
      argumentKind <- coercionKind argument
      let functionKind = Tc.KFun <$> argumentKind <*> expectedKind
      -- The argument proof gives a visible dependent binder at its
      -- position. See 'convertApplicationFunction'.
      (functionProof, functionBindings) <- case function of
        Ev.Refl ty -> do
          env <- gets vsConvertEnv
          (,[]) . CoRefl <$> liftEither (convertApplicationFunction env functionKind ty)
        _ -> convertCoercionWithExpectedKind functionKind function
      (argumentProof, argumentBindings) <- convertCoercionWithExpectedKind argumentKind argument
      pure (CoApp functionProof argumentProof, functionBindings <> argumentBindings)
    Ev.FunCo domain range -> do
      (domainProof, domainBindings) <- convertCoercion domain
      (rangeProof, rangeBindings) <- convertCoercion range
      pure (CoFun domainProof rangeProof, domainBindings <> rangeBindings)
    Ev.ForAllCo tyVar body ->
      withTypeVariables [tyVar] $ do
        binder <- convertTypeBinder tyVar
        (converted, bindings) <- convertCoercion body
        pure (CoForAll binder converted, bindings)
    Ev.TyConAppCo tyCon types arguments kindProofs -> do
      env <- gets vsConvertEnv
      argumentKinds <- liftEither (visibleArgumentKinds env tyCon types expectedKind)
      converted <- zipWithM convertCoercionWithExpectedKind (map Just argumentKinds <> repeat Nothing) arguments
      -- The type checker gives a proof for each kind argument when the two
      -- sides have different kind arguments, and when the application keeps
      -- kind arguments that the visible arguments do not give, as the
      -- promoted @'Custom \@t s@. Otherwise the arguments give the kinds.
      -- The proofs include one for each visible dependent binder, as the
      -- @k@ of @data V k (a :: k)@. The proof of the visible argument
      -- replaces it.
      ordered <-
        if null kindProofs
          then liftEither (tyConArguments env tyCon (length types) (\variable -> (\kind -> (CoRefl kind, [])) <$> kindVarToType env tyCon types expectedKind variable) converted)
          else do
            variables <- liftEither (extraKindVarsCovering env tyCon 0 [])
            if length kindProofs == length variables
              then do
                proofsConverted <- mapM convertCoercion kindProofs
                let byVariable = Map.fromList (zip (map tvUnique variables) proofsConverted)
                    kindProof variable = maybe (Left ("no kind argument proof for " <> T.unpack (tyConName tyCon))) Right (Map.lookup (tvUnique variable) byVariable)
                liftEither (tyConArguments env tyCon (length types) kindProof converted)
              else failValue ("kind argument proofs do not match the kind arguments of " <> T.unpack (tyConName tyCon))
      typeEnv <- gets vsTypeEnv
      let name = tyConNameFc env tyCon
          proofs = map fst ordered
          headerArity header = case TypeOf.viewForAll typeEnv header of
            Just (_, body) -> 1 + headerArity body
            Nothing -> case TypeOf.viewFun typeEnv header of
              Just (_, _, _, result) -> 1 + headerArity result
              Nothing -> 0
          arity = maybe (length proofs) headerArity (TypeOf.lookupHeaderType typeEnv name)
          proof
            | length types < Tc.tyConArity tyCon || length proofs < arity = foldl CoApp (CoRefl (TyCon name)) proofs
            | otherwise = CoTyConApp name proofs
      pure (proof, concatMap snd ordered)
    Ev.AxiomInstCo key arguments -> do
      let name = lookupAxiomName key
      facts <- gets vsFacts
      let axiomNewtype =
            case (name, T.stripPrefix "$ax$" (nameText name)) of
              (Name _ SortAxiom (OriginTop package moduleName'), Just typeName) -> newtypeOfAxiom package moduleName' typeName facts
              _ -> Nothing
      converted <- case axiomNewtype of
        Just info -> do
          env <- gets vsConvertEnv
          variables <- liftEither (telescopeTyVars env (dtiTyCon info) (dtiTyVars info))
          let result = TcTyCon (dtiTyCon info) (map TcTyVar (dtiTyVars info))
          convertCheckedTypeArguments (foldr TcForAllTy result variables) arguments
        Nothing -> mapM convertCheckedType arguments
      pure (CoAxiom name converted, [])
  where
    part constructor proof = do
      (converted, bindings) <- convertCoercion proof
      pure (constructor converted, bindings)
    unary constructor proof = do
      (converted, bindings) <- convertCoercionWithExpectedKind expectedKind proof
      pure (constructor converted, bindings)
    binary constructor left right = do
      (leftProof, leftBindings) <- convertCoercionWithExpectedKind expectedKind left
      (rightProof, rightBindings) <- convertCoercionWithExpectedKind expectedKind right
      pure (constructor leftProof rightProof, leftBindings <> rightBindings)

-- | The type on one side of a coercion, when the coercion tells it
-- without a solver. The two sides of a coercion have the same kind, thus
-- either side gives the kind of the coercion.
coercionSideType :: Ev.Coercion -> Maybe TcType
coercionSideType coercion =
  case coercion of
    Ev.Refl ty -> Just ty
    Ev.GivenCo (EqPred left _) -> Just left
    Ev.EvidenceCo (EqPred left _) _ -> Just left
    Ev.Sym inner -> coercionSideType inner
    Ev.Trans left right -> coercionSideType left <|> coercionSideType right
    Ev.TyConAppCo tyCon types _ _ -> Just (TcTyCon tyCon types)
    -- An application of a type constructor stays one application, because
    -- a later argument can determine the kind of an earlier one.
    Ev.AppCo function argument -> applyType <$> coercionSideType function <*> coercionSideType argument
    Ev.FunCo domain range -> TcFunTy <$> coercionSideType domain <*> coercionSideType range
    _ -> Nothing
  where
    applyType function argument =
      case function of
        TcKindedTyCon {} -> TcAppTy function argument
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments (arguments <> [argument])
        _ -> TcAppTy function argument

-- | A binder of the evidence for a predicate. See 'evidenceBinderText'.
freshDictionaryBinder :: Pred -> ValueM Binder
freshDictionaryBinder predicate = do
  unique <- freshUnique
  env <- gets vsConvertEnv
  ty <- liftEither (convertPred env predicate)
  pure (Binder (Name (evidenceBinderText ty) SortValue (OriginLocal unique)) ty)

-- | A binder of evidence that has the checked type. See 'evidenceBinderText'.
freshEvidenceBinder :: TcType -> ValueM Binder
freshEvidenceBinder ty = do
  unique <- freshUnique
  converted <- convertCheckedType ty
  pure (Binder (Name (evidenceBinderText converted) SortValue (OriginLocal unique)) converted)

-- | The name of a binder of evidence, from its System FC type. All
-- evidence binders use this one scheme. A class dictionary is @$d@ and
-- the class name, such as @$dOrd@. An equality proof is @$co@. Other
-- evidence is @$d@. A quantified constraint takes the name of its head.
evidenceBinderText :: Type -> Text
evidenceBinderText ty =
  case ty of
    TyForAll _ body -> evidenceBinderText body
    TyFun _ _ _ result -> evidenceBinderText result
    TyEq {} -> "$co"
    _
      | Just name <- TypeOf.typeHead ty,
        Just className <- T.stripPrefix "$Dict$" (nameText name) ->
          "$d" <> className
      | otherwise -> "$d"

-- | The binders of the fields of a class dictionary in a dictionary match.
-- A superclass field is evidence, see 'evidenceBinderText'. A method
-- field is @$c@ and the method name, such as @$ccompare@. This is the
-- method name in the name of an instance method, such as @$fOrdInt$ccompare@.
freshDictionaryFields :: TyCon -> [TcType] -> ValueM [Binder]
freshDictionaryFields classTyCon fieldTypes = do
  methods <- gets (classMethodsOf (Tc.tyConKey classTyCon) . vsFacts)
  let superClassCount = length fieldTypes - length methods
      methodNames
        | superClassCount >= 0 = replicate superClassCount Nothing <> map Just methods
        | otherwise = map (const Nothing) fieldTypes
  convertedTypes <- dictionaryFieldTypes classTyCon fieldTypes
  zipWithM field [0 :: Int ..] (zip convertedTypes methodNames)
  where
    field index (converted, methodName) = do
      unique <- freshUnique
      let text =
            case methodName of
              Just name -> "$c" <> name
              Nothing
                | isEvidenceType converted -> evidenceBinderText converted
                | otherwise -> "$c" <> T.pack (show index)
      pure (Binder (Name text SortValue (OriginLocal unique)) converted)
    isEvidenceType converted = evidenceBinderText converted /= "$d" || isDictionaryHead converted
    isDictionaryHead converted = maybe False (T.isPrefixOf "$Dict$" . nameText) (TypeOf.typeHead converted)

-- | Run an action with more dictionaries in scope and bind the superclass
-- projections that it shares inside its result.
--
-- The new dictionaries are in scope only inside the result, so the action
-- gets a scope of its own. A projection that names one of them then stays
-- inside the result.
withDictionaryScope :: [Dictionary] -> ValueM Expr -> ValueM Expr
withDictionaryScope additions action = withDictionaries additions (evidenceScope action)

-- | Run the body of a case alternative, or of another construct that can
-- bind evidence.
--
-- The body gets a scope of its own only when the construct binds something
-- that an evidence term can name: a dictionary, or a type variable. Most
-- alternatives bind neither, and then the body keeps the scope of the
-- enclosing binding. A projection in an alternative can therefore share the
-- binding that the body around the case already has.
withAlternativeScope :: Bool -> [Dictionary] -> ValueM Expr -> ValueM Expr
withAlternativeScope bindsTypeVariables additions action
  | not bindsTypeVariables && null additions = action
  | otherwise = withDictionaryScope additions action

-- | Give an expression its own evidence scope. A superclass projection that
-- the expression selects more than once becomes one @let@ around it.
evidenceScope :: ValueM Expr -> ValueM Expr
evidenceScope action = do
  previous <- gets vsEvidenceScope
  modify' (\state -> state {vsEvidenceScope = Just (EvidenceScope Map.empty [])})
  result <- action
  binds <- gets (maybe [] (reverse . evidenceBindsRev) . vsEvidenceScope)
  modify' (\state -> state {vsEvidenceScope = previous})
  pure (bindSharedEvidence binds result)

-- | Bind the shared projections around a body.
--
-- A projection is a short case chain, and a binding for it costs a closure.
-- A name therefore pays only from the second use, so put a projection back
-- where it stands when the body names it once, and drop it when the body
-- does not name it at all.
--
-- A later binding can name an earlier one. 'foldr' decides the innermost
-- binding first, so each decision counts the uses in every binding that
-- stays inside it.
bindSharedEvidence :: [Bind] -> Expr -> Expr
bindSharedEvidence binds result = foldr step result binds
  where
    step binding body =
      let name = binderName (bindBinder binding)
       in case countUses name body of
            0 -> body
            1 -> substituteVar name (bindRhs binding) body
            _ -> ExLet binding body

-- | Run an action with evidence sharing off. A binder inside an evidence
-- term has no place outside that term, so a projection under it stays where
-- the type checker put it.
withoutEvidenceScope :: ValueM a -> ValueM a
withoutEvidenceScope action = do
  previous <- gets vsEvidenceScope
  modify' (\state -> state {vsEvidenceScope = Nothing})
  result <- action
  modify' (\state -> state {vsEvidenceScope = previous})
  pure result

-- | The type of the dictionary that a dictionary function builds from the
-- given type arguments and sub-evidence. There is no type when the
-- application has no sub-evidence, or when the declared type does not
-- take exactly these arguments.
instantiatedDictionaryType :: TcType -> [TcType] -> [Ev.EvTerm] -> Maybe TcType
instantiatedDictionaryType declaredType types subEvidence
  | null subEvidence = Nothing
  | otherwise = instantiate declaredType types
  where
    instantiate (TcForAllTy variable body) (argument : rest) =
      instantiate (applySubst (Map.singleton (tvUnique variable) argument) body) rest
    instantiate TcForAllTy {} [] = Nothing
    instantiate _ (_ : _) = Nothing
    instantiate ty [] =
      case peelConstraints ty of
        (predicates, result)
          | length predicates == length subEvidence,
            not (isQuantified result) ->
              Just result
        _ -> Nothing
    isQuantified ty =
      case ty of
        TcForAllTy {} -> True
        TcQualTy {} -> True
        _ -> False

-- | Give a closed dictionary application a name.
--
-- A dictionary that names no local variable and no type variable is the
-- same value everywhere in the module. It becomes one private top-level
-- value, as GHC does at @-O0@, and each occurrence names that value. The
-- dictionary is built once for the whole program run. The value is
-- @INLINE@: the optimizer puts the application back at each use before it
-- decides anything, see 'Aihc.Fc.Inline.expandDictionaries'. Any other
-- dictionary stays where the type checker put it.
--
-- The build runs without an evidence scope. Then the sub-evidence of the
-- dictionary is a top-level value or a global, not a local binding of the
-- scope.
shareDictionary :: Ev.EvTerm -> TcType -> ValueM Expr -> ValueM Expr
shareDictionary evidence dictionaryType build
  | not (closedEvidence evidence) = build
  | otherwise = do
      known <- gets (Map.lookup (evidence, Exact dictionaryType) . vsModuleDictionaries)
      case known of
        Just name -> pure (ExVar name)
        Nothing -> do
          expression <- withoutEvidenceScope build
          if closedDictionary expression
            then do
              converted <- convertCheckedType dictionaryType
              origin <- gets vsModuleOrigin
              count <- gets (Map.size . vsModuleDictionaries)
              let name = topName origin (evidenceBinderText converted <> "$" <> T.pack (show (count + 1)))
                  declaration = ValDecl Private name converted expression (InlineAlways AlwaysActive)
              modify' $ \state ->
                state
                  { vsModuleDictionaries = Map.insert (evidence, Exact dictionaryType) name (vsModuleDictionaries state),
                    vsModuleDictionaryDeclsRev = declaration : vsModuleDictionaryDeclsRev state
                  }
              pure (ExVar name)
            else pure expression

-- | Whether an evidence term is a dictionary application of closed types
-- and closed sub-dictionaries only. A type form that this does not know
-- counts as open.
closedEvidence :: Ev.EvTerm -> Bool
closedEvidence evidence =
  case evidence of
    Ev.EvDict _ _ types subEvidence -> all closedEvidenceType types && all closedEvidence subEvidence
    _ -> False
  where
    closedEvidenceType ty =
      case ty of
        TcTyCon _ arguments -> all closedEvidenceType arguments
        TcArrowTy -> True
        TcFunTy argument result -> closedEvidenceType argument && closedEvidenceType result
        TcAppTy function argument -> closedEvidenceType function && closedEvidenceType argument
        TcTyLit _ -> True
        _ -> False

-- | Whether a dictionary expression is an application of globals to
-- closed types and closed dictionaries only.
closedDictionary :: Expr -> Bool
closedDictionary expression =
  case expression of
    ExVar name -> isTopName name
    ExApp function argument -> closedDictionary function && closedDictionary argument
    ExTyApp function argument -> closedDictionary function && closedFcType argument
    _ -> False
  where
    closedFcType ty =
      case ty of
        TyVar _ -> False
        TyCon name -> isTopName name
        TyApp function argument -> closedFcType function && closedFcType argument
        TyFun r1 r2 argument result -> all closedFcType [r1, r2, argument, result]
        TyEq left right -> closedFcType left && closedFcType right
        TyLit {} -> True
        _ -> False

-- | Give a superclass projection a name, and reuse the name when the same
-- projection appears again in the same scope.
shareSuperClass :: Ev.EvTerm -> Type -> ValueM Expr -> ValueM Expr
shareSuperClass evidence resultType build = do
  scope <- gets vsEvidenceScope
  case scope of
    Nothing -> build
    Just current ->
      case Map.lookup (evidence, resultType) (evidenceCache current) of
        Just binder -> pure (ExVar (binderName binder))
        Nothing -> do
          expression <- build
          unique <- freshUnique
          let binder = Binder (Name (evidenceBinderText resultType) SortValue (OriginLocal unique)) resultType
          -- The build step can open and close scopes of its own, so read the
          -- scope again rather than extending the one from before.
          modify' $ \state ->
            state
              { vsEvidenceScope =
                  fmap
                    ( \latest ->
                        latest
                          { evidenceCache = Map.insert (evidence, resultType) binder (evidenceCache latest),
                            evidenceBindsRev = Bind binder expression : evidenceBindsRev latest
                          }
                    )
                    (vsEvidenceScope state)
              }
          pure (ExVar (binderName binder))

withDictionaries :: [Dictionary] -> ValueM a -> ValueM a
withDictionaries additions action = do
  previous <- gets vsDictionaries
  previousEqualities <- gets vsGivenEqualities
  kinds <- valueKinds
  let updated = foldr (insertDictionary kinds) previous additions
      equalities =
        [ (left, right, dictionaryBinder dictionary)
        | dictionary <- additions,
          EqPred left right <- [dictionaryPredicate dictionary]
        ]
  previousGivenKinds <- gets (ceGivenKinds . vsConvertEnv)
  -- A given kind equality can give a runtime representation to a type
  -- whose kind is a variable (see 'withGivenKindEqualities').
  modify' $ \state ->
    state
      { vsDictionaries = updated,
        vsGivenEqualities = equalities <> previousEqualities,
        vsConvertEnv = withGivenKindEqualities [(left, right) | (left, right, _) <- equalities] (vsConvertEnv state)
      }
  result <- action
  modify' $ \state ->
    state
      { vsDictionaries = previous,
        vsGivenEqualities = previousEqualities,
        vsConvertEnv = (vsConvertEnv state) {ceGivenKinds = previousGivenKinds}
      }
  pure result
  where
    insertDictionary kinds dictionary =
      Map.insert (predicateKey kinds (dictionaryPredicate dictionary)) (dictionaryBinder dictionary)
