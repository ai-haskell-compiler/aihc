{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The wrappers of data constructors, and the constructors of newtypes and
-- data families.
module Aihc.Fc.Desugar.Value.Constructor
  ( barePatternBinder,
    freshPatternBinder,
    convertOccurrenceTypeArguments,
    constructorNeedsWrapper,
    desugarUnpackConstructor,
    desugarConstructorWrappers,
    prepareRebuiltFields,
    desugarFamilyConstructor,
    desugarNewtypeConstructor,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (PreparedValueInterface (..), ValueFacts (..), ValueM, ValueState (..), convertCheckedType, convertCheckedTypeArguments, convertTypeBinders, failValue, familyConstructorOf, freshBinder, lookupBindingType, peelConstraints, peelForAlls, requiredNameTermKey, resolvedTermName, splitFunctionType, valueKinds, withTypeVariables)
import Aihc.Fc.Desugar.Value.Evidence (castNewtype, constructorSubstitution, convertNewtypeAxiomArguments, desugarEvidence, familyAxiomArguments, familyAxiomName, familyInstanceArguments, familyRepresentationAxiomName, freshDictionaryBinder, isIdentifierText, leafNames, newtypeFieldTypeOf, rebuildField, repIsStored)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), applySubstRep, repLeaves)
import Aihc.Tc.Annotations
  ( TcAnnotation (..),
  )
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcModuleIdentity (..), TcType (..), tyConModuleName, tyConPackageId)
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (filterM, mfilter, when, zipWithM)
import Control.Monad.Trans.State.Strict (gets)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

barePatternName :: Syn.Pattern -> Maybe Text
barePatternName pattern' = Syn.unqualifiedNameText <$> barePatternBinder pattern'

barePatternBinder :: Syn.Pattern -> Maybe Syn.UnqualifiedName
barePatternBinder pattern' =
  case pattern' of
    Syn.PVar name -> Just name
    Syn.PSourceSpan _ inner -> barePatternBinder inner
    Syn.PTc _ inner -> barePatternBinder inner
    Syn.PParen inner -> barePatternBinder inner
    _ -> Nothing

freshPatternBinder :: Syn.Pattern -> TcType -> ValueM Binder
freshPatternBinder pattern' = freshBinder (fromMaybe "_pat" (barePatternName pattern'))

-- | Preserve each checked binder kind at a type application.
convertOccurrenceTypeArguments :: Syn.Name -> [TcType] -> ValueM [Type]
convertOccurrenceTypeArguments _ [] = pure []
convertOccurrenceTypeArguments name arguments = do
  declaredType <- lookupBindingType =<< requiredNameTermKey name
  convertCheckedTypeArguments declaredType arguments

-- | A wrapper is required when a field is unpacked, cast, or a strict lifted value.
constructorNeedsWrapper :: DataConInfo -> ValueM Bool
constructorNeedsWrapper info = do
  flags <- mapM (repNeedsWrapper . dcfiRep) (dciFields info)
  pure (or flags)

repNeedsWrapper :: FieldRep -> ValueM Bool
repNeedsWrapper rep =
  case rep of
    RepUnpack {} -> pure True
    RepCast {} -> pure True
    RepStored ty strict
      | not strict -> pure False
      | otherwise -> do
          kinds <- valueKinds
          kindEnv <- gets (ceKindLookup . vsConvertEnv)
          pure (not (Tc.isUnliftedTypeWith kinds kindEnv ty))

-- | Build a use of a data constructor that needs a wrapper. A data-family
-- constructor builds the wrapper body at the use, because its result is
-- cast with the family axiom of the use. Any other constructor calls the
-- one wrapper @$W@ that the declaring module makes.
-- 'resultCast' wraps a data-family result.
desugarUnpackConstructor :: Syn.Name -> TcAnnotation -> DataConInfo -> Maybe Coercion -> ValueM Expr
desugarUnpackConstructor name annotation info resultCast = do
  constructor <- resolvedTermName name
  types <- convertOccurrenceTypeArguments name (tcAnnTypeArgs annotation)
  evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
  case resultCast of
    Nothing ->
      pure (foldl ExApp (foldl ExTyApp (ExVar (constructorWrapperName constructor)) types) evidence)
    Just _ -> do
      let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
          (_, bodyType) = peelConstraints afterForAlls
      constructorWrapperBody constructor info bodyType types evidence resultCast

-- | Make one wrapper function @$W@ for each data constructor of the module
-- that needs a wrapper. Each saturated use calls the wrapper and does not
-- get a copy of its body. A data-family constructor has no wrapper.
desugarConstructorWrappers :: ValueM [Decl]
desugarConstructorWrappers = do
  moduleOrigin <- gets vsModuleOrigin
  facts <- gets vsFacts
  let TcModuleIdentity package moduleName' = moduleOrigin
      -- The constructors of the module are facts of its unit.
      constructors =
        [ constructor
        | constructor <- concat (Map.elems (preparedConstructorInfos (valueFactsLocal facts))),
          dciOrigin constructor == moduleOrigin,
          isNothing (familyConstructorOf (GlobalTerm package moduleName' (dciName constructor)) facts)
        ]
  wrapped <- filterM constructorNeedsWrapper constructors
  mapM desugarConstructorWrapper wrapped

-- | The wrapper function of one data constructor. It has the checked type
-- of the constructor. A use of the constructor in another module calls the
-- wrapper, so the wrapper is public when the constructor is public.
desugarConstructorWrapper :: DataConInfo -> ValueM Decl
desugarConstructorWrapper info = do
  let TcModuleIdentity package moduleName' = dciOrigin info
      constructor = Name (dciName info) SortDataConstructor (OriginTop package moduleName')
  constructorType <- lookupBindingType (GlobalTerm package moduleName' (dciName info))
  let (typeVariables, afterForAlls) = peelForAlls constructorType
      (predicates, bodyType) = peelConstraints afterForAlls
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    types <- mapM (convertCheckedType . TcTyVar) typeVariables
    dictionaries <- mapM freshDictionaryBinder predicates
    body <- constructorWrapperBody constructor info bodyType types (map (ExVar . binderName) dictionaries) Nothing
    wrapperType <- convertCheckedType constructorType
    env <- gets vsConvertEnv
    let visibilities = exportedVis env ResolutionNamespaceTerm (dciName info) : map (exportedFieldVis env) (mapMaybe dcfiLabel (dciFields info))
    pure
      ( DeclVal
          ValDecl
            { valVis = if Pub `elem` visibilities then Pub else Private,
              valInline = InlineDefault,
              valName = constructorWrapperName constructor,
              valType = wrapperType,
              valBody = foldr ExTyLam (foldr ExLam body dictionaries) typeBinders
            }
      )

-- | The body of a constructor wrapper, from its source fields.
-- The body forces each strict lifted leaf, matches each unpacked product,
-- and casts each newtype. It then applies the representation constructor.
constructorWrapperBody :: Name -> DataConInfo -> TcType -> [Type] -> [Expr] -> Maybe Coercion -> ValueM Expr
constructorWrapperBody constructor info bodyType types evidence resultCast = do
  let (fieldTypes, resultType) = splitFunctionType bodyType
  when (length fieldTypes /= length (dciFields info)) $
    failValue ("constructor " <> T.unpack (nameText constructor) <> " has an unexpected field count")
  substitution <- fromMaybe Map.empty <$> constructorSubstitution info resultType
  let reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
      labels = map dcfiLabel (dciFields info)
      names = leafNames "_unpack_leaf" (zip labels (map (length . repLeaves) reps))
  fields <- mapM bindSourceField (zip3 labels fieldTypes reps)
  convertedResult <- convertCheckedType resultType
  body <-
    lowerFields convertedResult (List.zip4 fields fieldTypes reps names) $ \leaves ->
      pure (buildWorker constructor types evidence leaves resultCast)
  pure (foldr ExLam body fields)

-- | A source field takes its record label. A field without a label keeps
-- the historical strict-wrapper name.
bindSourceField :: (Maybe Text, TcType, FieldRep) -> ValueM Binder
bindSourceField (label, fieldType, rep) =
  freshBinder (fromMaybe (if forcesField rep then "_strict_field" else "_field") (mfilter isIdentifierText label)) fieldType

forcesField :: FieldRep -> Bool
forcesField rep =
  case rep of
    RepStored _ strict -> strict
    RepUnpack {} -> True
    RepCast {} -> True

buildWorker :: Name -> [Type] -> [Expr] -> [Expr] -> Maybe Coercion -> Expr
buildWorker constructor types evidence leaves resultCast =
  let applied = foldl ExApp (foldl ExApp (foldl ExTyApp (ExVar constructor) types) evidence) leaves
   in case resultCast of
        Nothing -> applied
        Just coercion -> ExCast applied coercion

lowerFields :: Type -> [(Binder, TcType, FieldRep, [Text])] -> ([Expr] -> ValueM Expr) -> ValueM Expr
lowerFields _ [] continue = continue []
lowerFields result ((binder, fieldType, rep, names) : rest) continue =
  lowerRep result (ExVar (binderName binder)) fieldType rep names $ \leaves ->
    lowerFields result rest $ \more ->
      continue (leaves <> more)

-- | The names are the names of the representation leaves of the field.
lowerRep :: Type -> Expr -> TcType -> FieldRep -> [Text] -> ([Expr] -> ValueM Expr) -> ValueM Expr
lowerRep result source sourceType rep names continue =
  case rep of
    RepStored _ strict ->
      forceLifted result source sourceType strict (continue [source])
    RepUnpack key _ ->
      caseStoredProduct result source sourceType key rep names continue
    RepCast tyCon arguments inner -> do
      innerType <- newtypeFieldTypeOf tyCon arguments
      unwrapped <- castNewtype id tyCon arguments source
      lowerRep result unwrapped innerType inner names continue

forceLifted :: Type -> Expr -> TcType -> Bool -> ValueM Expr -> ValueM Expr
forceLifted result source sourceType strict inner
  | not strict = inner
  | otherwise = do
      kinds <- valueKinds
      kindEnv <- gets (ceKindLookup . vsConvertEnv)
      if Tc.isUnliftedTypeWith kinds kindEnv sourceType
        then inner
        else do
          evaluated <- freshBinder "_strict_forced" sourceType
          body <- inner
          pure (caseFromList source (Just evaluated) result [Alt AltDefault [] [] body])

caseStoredProduct :: Type -> Expr -> TcType -> (PackageId, Text, Text) -> FieldRep -> [Text] -> ([Expr] -> ValueM Expr) -> ValueM Expr
caseStoredProduct result source sourceType (package, moduleName', constructorName) rep names continue = do
  let types = map fst (repLeaves rep)
  binders <- zipWithM freshBinder names types
  body <- continue (map (ExVar . binderName) binders)
  scrutinee <- freshBinder "_unpack_scrut" sourceType
  let name = Name constructorName SortDataConstructor (OriginTop package moduleName')
  pure (caseFromList source (Just scrutinee) result [Alt (AltData name) [] binders body])

-- | Prepare the fields of a constructor pattern. The representation leaves
-- of a field take the name of the variable that matches the field, else
-- the record label of the field. See 'leafNames'.
prepareRebuiltFields :: [(Syn.Pattern, Maybe Text)] -> [TcType] -> [FieldRep] -> ValueM [([Binder], Binder, Maybe Bind)]
prepareRebuiltFields patterns fieldTypes reps =
  sequence (List.zipWith4 prepareRebuiltField (map fst patterns) fieldTypes reps names)
  where
    names = leafNames "_unpack_leaf" [(barePatternName pattern' <|> label, length (repLeaves rep)) | ((pattern', label), rep) <- zip patterns reps]

prepareRebuiltField :: Syn.Pattern -> TcType -> FieldRep -> [Text] -> ValueM ([Binder], Binder, Maybe Bind)
prepareRebuiltField pattern' fieldType rep names
  | repIsStored rep = do
      binder <- freshPatternBinder pattern' fieldType
      pure ([binder], binder, Nothing)
  | otherwise = do
      let types = map fst (repLeaves rep)
      leaves <- zipWithM freshBinder names types
      source <- freshPatternBinder pattern' fieldType
      rebuilt <- rebuildField fieldType rep (map (ExVar . binderName) leaves)
      pure (leaves, source, Just (Bind source rebuilt))

-- | A data-family constructor builds the representation type. The source
-- program sees the family type. Cast the built value with the family axiom.
-- A newtype instance has no constructor in System FC. Cast its field with
-- the representation axiom and then with the family axiom.
desugarFamilyConstructor :: Syn.Name -> TcAnnotation -> DataFamilyInstanceInfo -> ValueM Expr
desugarFamilyConstructor name annotation info = do
  let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
      (_, bodyType) = peelConstraints afterForAlls
      (fieldTypes, resultType) = splitFunctionType bodyType
  instanceArguments <- familyInstanceArguments info resultType
  axiomArguments <- familyAxiomArguments info instanceArguments
  let familyCoercion = CoSym (CoAxiom (familyAxiomName info) axiomArguments)
  if dfiiIsNewtype info
    then do
      fields <- mapM (freshBinder "_field") fieldTypes
      body <-
        case fields of
          [field] ->
            pure (ExCast (ExVar (binderName field)) (CoTrans (CoSym (CoAxiom (familyRepresentationAxiomName info) axiomArguments)) familyCoercion))
          _ -> failValue ("newtype family constructor does not have one field: " <> T.unpack (Syn.nameText name))
      pure (foldr ExLam body fields)
    else do
      constructor <-
        case List.find (\item -> dciName item == Syn.nameText name) (dfiiConstructors info) of
          Just item -> pure item
          Nothing -> failValue ("missing data-family constructor " <> T.unpack (Syn.nameText name))
      desugarUnpackConstructor name annotation constructor (Just familyCoercion)

desugarNewtypeConstructor :: TcAnnotation -> DataTypeInfo -> ValueM Expr
desugarNewtypeConstructor annotation dataType = do
  let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
      (_, bodyType) = peelConstraints afterForAlls
  (argumentType, resultType) <-
    case bodyType of
      TcFunTy argument result -> pure (argument, result)
      _ -> failValue ("newtype constructor does not have a function type: " <> T.unpack (dtiName dataType))
  argument <- freshBinder "_newtype" argumentType
  let resultArguments =
        case resultType of
          TcTyCon _ arguments -> arguments
          _ -> []
      tyCon = dtiTyCon dataType
      axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
  convertedArguments <- convertNewtypeAxiomArguments dataType resultArguments
  pure (ExLam argument (ExCast (ExVar (binderName argument)) (CoSym (CoAxiom axiom convertedArguments))))
