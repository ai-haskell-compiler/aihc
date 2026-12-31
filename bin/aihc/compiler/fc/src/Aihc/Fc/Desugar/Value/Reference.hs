{-# LANGUAGE OverloadedStrings #-}

-- | References to terms that are not local: ordinary terms, primitives and
-- foreign calls.
module Aihc.Fc.Desugar.Value.Reference
  ( foreignImportPlanDependencies,
    foreignConstructorField,
    convertCAbiType,
    convertForeignEffect,
    seqTermArgumentTypes,
    desugarTermReference,
    desugarPrimitiveCoerce,
    desugarResolvedOccurrence,
  )
where

import Aihc.Capi (capiWrapperSymbol)
import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (ValueM, ValueState (..), constructorsNamed, convertCheckedType, convertRuntimeRep, failValue, familyInstancesOf, foreignImportOf, freshBinder, freshBinderFromType, freshUnique, globalFcName, instantiateForeignType, lookupBindingType, lookupLocal, newtypeConstructorOf, newtypeOfTyCon, peelConstraints, peelForAlls, peelFunctions, tagDataTypeOf, typeApplicationArguments, typeApplicationHead, valueKinds)
import Aihc.Fc.Desugar.Value.Evidence (desugarEvidence, familyAxiomName)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Resolve (Entity (..), GlobalName (..), Resolved (..), displayIdentifier)
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..))
import Aihc.Tc.Annotations
  ( TcAnnotation (..),
    TcForeignAbiType (..),
    TcForeignEffect (..),
    TcForeignImportAnnotation (..),
    TcForeignImportInfo (..),
    TcForeignMarshal (..),
    TcForeignSafety (..),
    TcForeignTarget (..),
  )
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Types (TcModuleIdentity (..), TcType (..), TyVarId, applySubst, intRep, mkTyConWithOrigin, tvKind, tvUnique, tyConModuleName, tyConPackageId)
import Control.Monad (unless)
import Control.Monad.Trans.State.Strict (gets)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The System FC facts of a foreign import: its calling convention and the
-- axioms and constructors that its marshalling needs.
--
-- A @capi@ import of a function or a value does not call its entity: the
-- entity is reached through the C API of a header, so the call names the C
-- wrapper the compiler generates for it instead.  The key is the one of the
-- module that declares the import, so every use spells the same symbol.
foreignCallFacts :: Entity -> TcType -> TcForeignImportInfo -> ValueM (CallingConvention, [ForeignImportDependency])
foreignCallFacts key ty info =
  case info of
    TcForeignPrimImport _ -> pure (Prim, [])
    TcForeignCCallImport safety plan -> do
      convertedSafety <- convertForeignSafetyMark safety
      dependencies <- foreignImportPlanDependencies ty plan
      let symbol = case tcForeignCApi plan of
            Just _ -> capiWrapperSymbol key
            Nothing -> tcForeignSymbol plan
          convention =
            CCall
              CCallSpec
                { ccallSymbol = symbol,
                  ccallTarget = convertForeignTarget (tcForeignTarget plan),
                  ccallSafety = convertedSafety,
                  ccallArgumentTypes = map (convertCAbiType . tcForeignAbiType) (tcForeignArguments plan),
                  ccallResultType = convertCAbiType (tcForeignAbiType (tcForeignResult plan)),
                  ccallEffect = convertForeignEffect (tcForeignEffect plan)
                }
      pure (convention, dependencies)

-- | Desugar a use of a foreign import. The use becomes a saturated foreign
-- call under one lambda for each argument, so a partial use is a function
-- and a full application reduces to the call.
desugarForeignReference :: Name -> Entity -> TcForeignImportInfo -> [Type] -> [Expr] -> ValueM Expr
desugarForeignReference variable key info types evidence = do
  unless (null evidence) (failValue ("foreign import " <> T.unpack (nameText variable) <> " has unexpected evidence arguments"))
  ty <- lookupBindingType key
  foreignType <- convertCheckedType ty
  (convention, dependencies) <- foreignCallFacts key ty info
  let call =
        ForeignCall
          { foreignCallName = primitiveCallName variable info,
            foreignCallConvention = convention,
            foreignCallDependencies = dependencies,
            foreignCallType = foreignType
          }
  instantiated <- instantiateForeignType variable foreignType types
  -- The declared type gives the arity. A type argument can be a function
  -- type, and the call must not take the arguments of that function.
  env <- gets vsTypeEnv
  let arity = length (TypeOf.foreignArgumentTypes env (TypeOf.foreignTypeBody env foreignType))
  binders <- mapM (freshBinderFromType "_foreign_argument") (take arity (TypeOf.foreignArgumentTypes env instantiated))
  pure (foldr ExLam (ExForeignCall call types (map (ExVar . binderName) binders)) binders)

-- | The name of a foreign call. The entity string of a primitive import
-- selects the primitive, as in GHC. Then the name of the import is only an
-- alias of the primitive.
primitiveCallName :: Name -> TcForeignImportInfo -> Name
primitiveCallName variable info =
  case info of
    TcForeignPrimImport (Just entity) -> variable {nameText = entity}
    _ -> variable

convertForeignSafetyMark :: TcForeignSafety -> ValueM ForeignSafety
convertForeignSafetyMark safety =
  case safety of
    TcForeignUnsafe -> pure ForeignUnsafe
    TcForeignSafe -> pure ForeignSafe
    TcForeignInterruptible -> pure ForeignInterruptible

foreignImportPlanDependencies :: TcType -> TcForeignImportAnnotation -> ValueM [ForeignImportDependency]
foreignImportPlanDependencies ty plan = do
  typeDependencies <- foreignTypeNewtypeDependencies ty
  let pointerMarshals = case tcForeignTarget plan of
        TcForeignWrapper pointer -> [pointer]
        TcForeignFunctionAddress pointer -> [pointer]
        _ -> []
  marshalDependencies <- concat <$> mapM foreignMarshalDependencies (pointerMarshals <> tcForeignArguments plan <> [tcForeignResult plan])
  pure (List.nub (typeDependencies <> marshalDependencies))

foreignTypeNewtypeDependencies :: TcType -> ValueM [ForeignImportDependency]
foreignTypeNewtypeDependencies ty = do
  facts <- gets vsFacts
  pure (go facts ty)
  where
    go newtypes current =
      case current of
        TcTyVar {} -> []
        TcMetaTv {} -> []
        TcArrowTy -> []
        TcTyLit {} -> []
        TcTyCon tyCon arguments ->
          [foreignNewtypeDependency dataType | Just dataType <- [newtypeOfTyCon tyCon newtypes], dtiTyCon dataType == tyCon]
            <> concatMap (go newtypes) arguments
        -- A bare constructor has no value to marshal.
        TcKindedTyCon {} -> []
        TcFunTy argument result -> go newtypes argument <> go newtypes result
        TcForAllTy _ body -> go newtypes body
        TcQualTy _ body -> go newtypes body
        TcAppTy function argument -> go newtypes function <> go newtypes argument

-- | The constructors a foreign value marshals through, outermost first.  A
-- unary constructor continues to its field type; a nullary constructor, of a
-- unit result or of an enumeration such as @Bool@, has no field, so the
-- constructors after it belong to the same type.
foreignMarshalDependencies :: TcForeignMarshal -> ValueM [ForeignImportDependency]
foreignMarshalDependencies marshal = go (tcForeignSourceType marshal) (tcForeignConstructors marshal)
  where
    go _ [] = pure []
    go sourceType (constructorName : rest) = do
      facts <- gets vsFacts
      -- The source gives the constructor name and no origin, so this reads
      -- the constructors of that name in each visible module.
      let constructors = constructorsNamed constructorName facts
          constructorKey constructor =
            let TcModuleIdentity package moduleName' = dciOrigin constructor
             in GlobalTerm package moduleName' (dciName constructor)
          newtypes = List.nub [dataType | constructor <- constructors, Just dataType <- [newtypeConstructorOf (constructorKey constructor) facts]]
      case [(dataType, constructor, fieldType) | dataType <- newtypes, constructor <- dtiConstructors dataType, dciName constructor == constructorName, Just fieldType <- [foreignConstructorField sourceType constructor]] of
        [(dataType, _, fieldType)] ->
          (foreignNewtypeDependency dataType :) <$> continue sourceType fieldType rest
        [] ->
          case [(constructor, fieldType) | constructor <- constructors, Just fieldType <- [foreignConstructorField sourceType constructor]] of
            [(constructor, fieldType)] ->
              let TcModuleIdentity package moduleName = dciOrigin constructor
                  dependency = ForeignConstructor (Name constructorName SortDataConstructor (OriginTop package moduleName))
               in (dependency :) <$> continue sourceType fieldType rest
            [] -> failValue ("missing checked foreign constructor " <> T.unpack constructorName)
            _ -> failValue ("ambiguous checked foreign constructor " <> T.unpack constructorName)
        _ -> failValue ("ambiguous checked foreign newtype constructor " <> T.unpack constructorName)
    continue _ (Just fieldType) rest = go fieldType rest
    continue sourceType Nothing rest = go sourceType rest

-- | The field type of a unary constructor at the source type, or 'Nothing'
-- inside for a nullary constructor.
foreignConstructorField :: TcType -> DataConInfo -> Maybe (Maybe TcType)
foreignConstructorField sourceType constructor = do
  substitution <- matchTypes [dciResTy constructor] [sourceType]
  case dciFields constructor of
    [field] -> pure (Just (applySubst substitution (dcfiType field)))
    [] -> pure Nothing
    _ -> Nothing

foreignNewtypeDependency :: DataTypeInfo -> ForeignImportDependency
foreignNewtypeDependency dataType =
  let tyCon = dtiTyCon dataType
   in ForeignAxiom (Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)))

-- | Whether the import calls the C symbol or takes its address
-- (@foreign import ccall "&sym"@).  The type checker reads the entity string
-- and gives this fact in the checked plan.
convertForeignTarget :: TcForeignTarget -> CCallTarget
convertForeignTarget target =
  case target of
    TcForeignCall -> CCallFunction
    TcForeignAddress -> CCallAddress
    TcForeignDynamic -> CCallDynamic
    TcForeignWrapper _ -> CCallWrapper
    TcForeignFunctionAddress _ -> CCallFunctionAddress

convertCAbiType :: TcForeignAbiType -> CAbiType
convertCAbiType abiType =
  case abiType of
    TcForeignInt -> CAbiInt
    TcForeignInt8 -> CAbiInt8
    TcForeignInt16 -> CAbiInt16
    TcForeignInt32 -> CAbiInt32
    TcForeignInt64 -> CAbiInt64
    TcForeignWord -> CAbiWord
    TcForeignWord8 -> CAbiWord8
    TcForeignWord16 -> CAbiWord16
    TcForeignWord32 -> CAbiWord32
    TcForeignWord64 -> CAbiWord64
    TcForeignFloat -> CAbiFloat
    TcForeignDouble -> CAbiDouble
    TcForeignAddr -> CAbiAddr
    TcForeignHeapObject -> CAbiHeapObject
    TcForeignVoid -> CAbiVoid

convertForeignEffect :: TcForeignEffect -> ForeignEffect
convertForeignEffect effect =
  case effect of
    TcForeignPure -> ForeignPure
    TcForeignRealWorld -> ForeignRealWorld

seqTermArgumentTypes :: TcAnnotation -> [TcType]
seqTermArgumentTypes annotation
  | null (tcAnnTermArgTypes annotation) =
      let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
          (_, bodyType) = peelConstraints afterForAlls
       in fst (peelFunctions 2 bodyType)
  | otherwise = tcAnnTermArgTypes annotation

desugarTermReference :: Name -> [Type] -> [Expr] -> [TcType] -> ValueM Expr
desugarTermReference variable types evidence termArgumentTypes = do
  magic <- isPrimitiveTerm variable "tagToEnum#"
  dataTag <- or <$> mapM (isPrimitiveTerm variable) ["dataToTagSmall#", "dataToTagLarge#", "aihcDataField#"]
  if magic
    then desugarTagToEnum types
    else
      if dataTag
        then desugarDataToTag variable types evidence termArgumentTypes
        else desugarOrdinaryTermReference variable types evidence termArgumentTypes

-- | Whether the occurrence is of the named term of the wired-in @GHC.Prim@.
isPrimitiveTerm :: Name -> Text -> ValueM Bool
isPrimitiveTerm variable text
  | nameText variable == text,
    OriginTop package moduleName' <- nameOrigin variable = do
      primitivePackage <- gets (cePrimPackage . vsConvertEnv)
      pure ((package, moduleName') == (primitivePackage, "GHC.Prim"))
  | otherwise = pure False

-- | @tagToEnum#@ builds the constructor of an enumeration type from its
-- tag. The tag is only known at run time, so the use becomes a case over
-- the tag with one alternative per constructor. The last constructor is
-- the default alternative: GHC leaves an out-of-range tag undefined, and
-- this keeps the case exhaustive without a failure branch.
--
-- An instance of a data family can be an enumeration type, as in GHC. Then
-- the case builds the constructors of the representation type, and a cast
-- with the family axiom gives the family type.
desugarTagToEnum :: [Type] -> ValueM Expr
desugarTagToEnum types =
  case types of
    [resultType] -> do
      Enumeration constructors arguments caseType coercion <- enumerationOf resultType
      package <- gets (cePrimPackage . vsConvertEnv)
      kinds <- valueKinds
      representation <- convertRuntimeRep (intRep kinds)
      tag <- freshBinder "_tagToEnum_tag" (TcTyCon (mkTyConWithOrigin package "GHC.Prim" "Int#" 0) [])
      scrutinee <- freshBinderFromType "_tagToEnum_scrut" (binderType tag)
      let build constructor =
            let TcModuleIdentity constructorPackage constructorModule = dciOrigin constructor
             in foldl
              ExTyApp
              (ExVar (Name (dciName constructor) SortDataConstructor (OriginTop constructorPackage constructorModule)))
              arguments
          alternatives =
            [ Alt (AltLit (LitInt representation (toInteger index))) [] [] (build constructor)
            | (index, constructor) <- zip [0 :: Int ..] (init constructors)
            ]
              <> [Alt AltDefault [] [] (build (last constructors))]
          body = caseFromList (ExVar (binderName tag)) (Just scrutinee) caseType alternatives
      pure (ExLam tag (maybe body (ExCast body) coercion))
    _ -> failValue ("GHC.Prim.tagToEnum# has " <> show (length types) <> " type arguments")

-- | Return the zero-based constructor index after the argument is
-- evaluated. The primitive call reads the index of an evaluated value, so
-- the use evaluates the argument in a case first. @aihcDataField#@ also
-- reads an evaluated value, and it has one more argument.
desugarDataToTag :: Name -> [Type] -> [Expr] -> [TcType] -> ValueM Expr
desugarDataToTag variable types evidence termArgumentTypes = do
  reference <- desugarOrdinaryTermReference variable types evidence termArgumentTypes
  case lambdaBinders reference of
    (evaluated : others, body@(ExForeignCall call _ _)) -> do
      env <- gets vsTypeEnv
      instantiated <- instantiateForeignType variable (foreignCallType call) types
      let resultType = callResult env instantiated
      argument <- freshBinderFromType "_dataToTag_argument" (binderType evaluated)
      pure (foldr ExLam (caseFromList (ExVar (binderName argument)) (Just evaluated) resultType [Alt AltDefault [] [] body]) (argument : others))
    _ -> failValue ("GHC.Prim." <> T.unpack (nameText variable) <> " needs a term argument")
  where
    callResult env ty = maybe ty (\(_, _, _, result) -> callResult env result) (TypeOf.viewFun env ty)
    lambdaBinders expr =
      case expr of
        ExLam binder body -> let (binders, inner) = lambdaBinders body in (binder : binders, inner)
        _ -> ([], expr)

-- | The enumeration type that @tagToEnum#@ builds: its constructors, the
-- type arguments of each constructor, the type of the case that builds a
-- constructor, and the cast from that type to the result type.
data Enumeration = Enumeration ![DataConInfo] ![Type] !Type !(Maybe Coercion)

-- | The enumeration type of the result type of @tagToEnum#@. The result
-- type is a data type, or an instance of a data family.
enumerationOf :: Type -> ValueM Enumeration
enumerationOf resultType =
  case typeApplicationHead resultType of
    TyCon name
      | OriginTop package moduleName' <- nameOrigin name -> do
          facts <- gets vsFacts
          case tagDataTypeOf (package, moduleName', nameText name) facts of
            Just dataType
              | enumeration (dtiConstructors dataType) ->
                  pure (Enumeration (dtiConstructors dataType) (typeApplicationArguments resultType) resultType Nothing)
            Just _ -> unsupported
            Nothing -> do
              matches <- catMaybes <$> mapM familyInstance (familyInstancesOf (package, moduleName', nameText name) facts)
              case matches of
                [found] -> pure found
                _ -> unsupported
    _ -> unsupported
  where
    unsupported = failValue "GHC.Prim.tagToEnum# needs an enumeration result type"
    enumeration constructors = not (null constructors) && all (null . dciFields) constructors
    -- The instance of the family whose head matches the result type.
    familyInstance info
      | dfiiIsNewtype info || not (enumeration (dfiiConstructors info)) = pure Nothing
      | otherwise = do
          -- The variables of the instance are not in scope here. Each
          -- type is converted under a forall of the variables, and the
          -- binders of the result are the parameters. A kind variable of
          -- the instance, as @k@ of @P (a :: k) k@, thus has its binder.
          (binders, template) <- underInstanceForAll (dfiiFamilyType info)
          (_, representation) <- underInstanceForAll (TcTyCon (dfiiRepresentationTyCon info) (map TcTyVar (dfiiTyVars info)))
          let names = Set.fromList (map binderName binders)
          pure $ do
            substitution <- matchParameters names template resultType
            let caseType = TypeOf.substTypes substitution representation
                arguments = typeApplicationArguments caseType
            Just (Enumeration (dfiiConstructors info) arguments caseType (Just (CoSym (CoAxiom (familyAxiomName info) arguments))))
      where
        underInstanceForAll ty = peelBinders <$> convertCheckedType (foldr TcForAllTy ty (instanceBinders (dfiiTyVars info)))
        peelBinders ty =
          case ty of
            TyForAll binder body -> let (binders, inner) = peelBinders body in (binder : binders, inner)
            _ -> ([], ty)

-- | The variables of a data family instance and the variables of their
-- kinds, with each kind variable before the variables whose kinds use it.
-- The instance @Shape (a :: k)@ has the variable @a@ and the kind variable
-- @k@.
instanceBinders :: [TyVarId] -> [TyVarId]
instanceBinders = foldl add []
  where
    add bound variable
      | known bound variable = bound
      | otherwise = foldl add bound (kindVariables (tvKind variable)) <> [variable]
    known bound variable = tvUnique variable `elem` map tvUnique bound
    kindVariables ty =
      case ty of
        TcTyVar variable -> [variable]
        TcTyConApp _ kindArguments arguments -> concatMap kindVariables (kindArguments <> arguments)
        TcFunTy argument result -> kindVariables argument <> kindVariables result
        TcAppTy function argument -> kindVariables function <> kindVariables argument
        _ -> []

-- | Match a type with parameters against a type. Each parameter gets one
-- type.
matchParameters :: Set Name -> Type -> Type -> Maybe (Map Name Type)
matchParameters parameters = go Map.empty
  where
    go substitution template target =
      case (template, target) of
        (TyVar name, _)
          | Set.member name parameters ->
              case Map.lookup name substitution of
                Just bound
                  | bound == target -> Just substitution
                  | otherwise -> Nothing
                Nothing -> Just (Map.insert name target substitution)
        (TyApp function argument, TyApp function' argument') -> go substitution function function' >>= \next -> go next argument argument'
        _
          | template == target -> Just substitution
          | otherwise -> Nothing

desugarOrdinaryTermReference :: Name -> [Type] -> [Expr] -> [TcType] -> ValueM Expr
desugarOrdinaryTermReference variable types evidence termArgumentTypes = do
  primitivePackage <- gets (cePrimPackage . vsConvertEnv)
  -- Only the entity GHC.Prim.seq is the built-in seq.
  -- A user function with the name seq is an ordinary function.
  case nameOrigin variable of
    OriginTop package moduleName'
      | nameText variable == "seq",
        (package, moduleName') == (primitivePackage, "GHC.Prim") -> do
          unless (null evidence) (failValue "GHC.Prim.seq has unexpected evidence arguments")
          desugarPrimitiveSeq termArgumentTypes
      | nameText variable == "coerce",
        (package, moduleName') == (primitivePackage, "GHC.Prim") ->
          desugarPrimitiveCoerce variable (GlobalTerm package moduleName' (nameText variable)) types
      | otherwise -> do
          ignoredAssert <- gets vsIgnoredAssert
          facts <- gets vsFacts
          case foreignImportOf (GlobalTerm package moduleName' (nameText variable)) facts of
            _
              | Just global <- ignoredAssert,
                (globalNamePackage global, globalNameModule global, globalNameText global) == (package, moduleName', nameText variable) ->
                  desugarIgnoredAssert (GlobalTerm package moduleName' (nameText variable)) types evidence
            Just info -> desugarForeignReference variable (GlobalTerm package moduleName' (nameText variable)) info types evidence
            Nothing -> pure ordinaryReference
    _ -> pure ordinaryReference
  where
    ordinaryReference = foldl ExApp (foldl ExTyApp (ExVar variable) types) evidence

-- | A use of @assert@ in a module that ignores assertions, as GHC does with
-- @-fignore-asserts@. The use becomes @\\_ x -> x@ at the types of the use.
-- Thus, the program does not examine the condition, and it does not build
-- the call stack of the use. A partial use, such as @assert c $ x@, also
-- gives @x@.
desugarIgnoredAssert :: Entity -> [Type] -> [Expr] -> ValueM Expr
desugarIgnoredAssert key types evidence = do
  assertType <- lookupBindingType key >>= convertCheckedType
  env <- gets vsTypeEnv
  let instantiate ty [] = Just ty
      instantiate ty (argument : rest) = do
        (binder, body) <- TypeOf.viewForAll env ty
        instantiate (TypeOf.substType (binderName binder) argument body) rest
      arguments ty count
        | count <= (0 :: Int) = Just []
        | otherwise = do
            (_, _, argument, result) <- TypeOf.viewFun env ty
            (argument :) <$> arguments result (count - 1)
  case instantiate assertType types >>= \ty -> arguments ty (length evidence + 2) of
    Just argumentTypes
      | [conditionType, valueType] <- drop (length evidence) argumentTypes -> do
          condition <- freshBinderFromType "_assert_condition" conditionType
          value <- freshBinderFromType "assert_value" valueType
          pure (ExLam condition (ExLam value (ExVar (binderName value))))
    _ -> failValue "assert needs its evidence, a condition, and a value"

-- | Desugar a use of @GHC.Prim.coerce@. Its argument can have any runtime
-- representation, and no function can bind such an argument. Thus, as GHC
-- does with a compulsory unfolding, each use becomes a saturated
-- @unsafeCoerce#@ under one lambda, at the representation of the use. The
-- run time does not need the 'Coercible' evidence, so the use drops it.
desugarPrimitiveCoerce :: Name -> Entity -> [Type] -> ValueM Expr
desugarPrimitiveCoerce variable key types = do
  coerceType <- lookupBindingType key >>= convertCheckedType
  case (coerceType, types) of
    (TyForAll repBinder (TyForAll sourceBinder (TyForAll targetBinder _)), [rep, source, target]) -> do
      sourceRepUnique <- freshUnique
      let repName = binderName repBinder
          sourceRepName = Name "q" SortTypeVariable (OriginLocal sourceRepUnique)
          renameRep ty =
            case ty of
              TyVar name | name == repName -> TyVar sourceRepName
              TyApp function argument -> TyApp (renameRep function) (renameRep argument)
              _ -> ty
          sourceName = binderName sourceBinder
          targetName = binderName targetBinder
          -- The type of @unsafeCoerce#@: two representations, then a value
          -- at each of them.
          unsafeCoerceType =
            TyForAll (Binder sourceRepName (binderType repBinder)) $
              TyForAll repBinder $
                TyForAll (Binder sourceName (renameRep (binderType sourceBinder))) $
                  TyForAll targetBinder $
                    TyFun (TyVar sourceRepName) (TyVar repName) (TyVar sourceName) (TyVar targetName)
          call =
            ForeignCall
              { foreignCallName = variable {nameText = "unsafeCoerce#"},
                foreignCallConvention = Prim,
                foreignCallDependencies = [],
                foreignCallType = unsafeCoerceType
              }
      value <- freshBinderFromType "coerce_value" source
      pure (ExLam value (ExForeignCall call [rep, rep, source, target] [ExVar (binderName value)]))
    _ -> failValue "GHC.Prim.coerce needs a representation, a source type, and a target type"

desugarPrimitiveSeq :: [TcType] -> ValueM Expr
desugarPrimitiveSeq termArgumentTypes =
  case termArgumentTypes of
    [firstType, secondType] -> do
      first <- freshBinder "seq_first" firstType
      second <- freshBinder "seq_second" secondType
      evaluated <- freshBinder "seq_evaluated" firstType
      resultType <- convertCheckedType secondType
      pure
        ( ExLam
            first
            ( ExLam
                second
                ( caseFromList
                    (ExVar (binderName first))
                    (Just evaluated)
                    resultType
                    [Alt AltDefault [] [] (ExVar (binderName second))]
                )
            )
        )
    argumentTypes -> failValue ("GHC.Prim.seq has " <> show (length argumentTypes) <> " checked term argument types")

desugarResolvedOccurrence :: TcAnnotation -> Resolved -> ValueM Expr
desugarResolvedOccurrence annotation resolution = do
  name <- resolvedAnnotationName resolution
  types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
  evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
  desugarTermReference name types evidence (seqTermArgumentTypes annotation)

resolvedAnnotationName :: Resolved -> ValueM Name
resolvedAnnotationName resolution =
  case resolutionTarget resolution of
    EntityGlobal global -> pure (globalFcName global)
    local@EntityLocal {} ->
      binderName . fst <$> lookupLocal local (displayIdentifier (resolutionIdentifier resolution))
    EntitySyntax -> failValue ("syntax identifier reached ordinary occurrence " <> T.unpack (displayIdentifier (resolutionIdentifier resolution)))
