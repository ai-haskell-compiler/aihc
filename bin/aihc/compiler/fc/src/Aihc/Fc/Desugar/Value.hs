{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}

-- | Direct value desugaring from checked source syntax to System FC.
module Aihc.Fc.Desugar.Value
  ( desugarValues,
    RuntimeErrorFunctions (..),
    noRuntimeErrorFunctions,
    prepareValueInterface,
    PreparedValueInterface,
    ValueFacts (..),
    spanSourceLocation,
    joinSourceLocations,
    entityOrigin,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (CoverageState (..), Dictionary (..), PreparedValueInterface (..), RuntimeErrorFunctions (..), ValueFacts (..), ValueM, ValueState (..), binderTermKey, constructorsAt, convertCheckedType, convertTyConApplicationArguments, convertTypeBinders, entityOrigin, failValue, freshBinder, freshUnique, joinSourceLocations, lookupBindingType, lookupLocal, noRuntimeErrorFunctions, patSynOf, peelConstraints, peelForAlls, peelFunctions, prepareValueInterface, renderSpan, requiredBinderKey, spanSourceLocation, topName, valueKinds, withLocals, withTypeVariables)
import Aihc.Fc.Desugar.Value.Evidence (buildDictionary, desugarEvidence, desugarRecordSelection, desugarUtf8AddrLiteral, freshDictionaryBinder, freshDictionaryFields, freshEvidenceBinder, matchDictionary, withCoercion, withDictionaries, withDictionaryScope)
import Aihc.Fc.Desugar.Value.Reference (convertCAbiType, convertForeignEffect, desugarPrimitiveCoerce, desugarResolvedOccurrence, foreignImportPlanDependencies)
import Aihc.Fc.Desugar.Value.Literal (compactStringValues)
import Aihc.Fc.Desugar.Value.Constructor (desugarConstructorWrappers)
import Aihc.Fc.Desugar.Value.Pattern (patSynHelperName, patternBinderSpecs)
import Aihc.Fc.Desugar.Value.Occurrence (patSynHelperKey)
import Aihc.Fc.Desugar.Value.Coverage (coveringSpan, patternBindingSpan, rhsSourceSpan, tickExpr, withFunctionMatchContext, withMatchContext, withoutCoverage)
import Aihc.Fc.Desugar.Value.Match (emptyMatch)
import Aihc.Fc.Desugar.Value.Group (PatternSelector (..), TopPatternGroup (..), ValueGroup (..), groupName, groupType, groupValues)
import Aihc.Fc.Desugar.Value.Expr (desugarBindingPattern, desugarExpr, desugarMatches, patternSelector)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Resolve (Entity (..), GlobalName (..), PackageId (..), ResolutionNamespace (..), packageIdText)
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), PatSynInfo (..), TcBindingResult (..), defaultMethodName)
import Aihc.Tc.Annotations
  ( TcAnnotation (..),
    TcClassAnnotation (..),
    TcClassMethodAnnotation (..),
    TcCoercedInstance (..),
    TcCoercedMethod (..),
    TcDictBinderAnnotation (..),
    TcForeignImportAnnotation (..),
    TcForeignMarshal (..),
    TcInstanceAnnotation (..),
    TcInstanceMethodAnnotation (..),
    TcMethodCast (..),
    typeAnnotation,
  )
import Aihc.Fc.Coverage (BoxLabel (..), CoverageModule, finishCoverage)
import Aihc.Parser.Syntax (mergeSourceSpans, sourceSpanEndOffset, sourceSpanStartOffset)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Syntax.Traverse (sourceSpanList)
import Aihc.Tc.Types (Pred (..), TcType (..), TyCon, TyVarId, Unique (..), applySubst, applySubstPred, setTyVarKind, tvKind, tvUnique, tyConName)
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (forM, mapAndUnzipM, unless, zipWithM)
import Control.Monad.Trans.State.Strict (gets, runStateT)
import Data.Char (isDigit)
import Data.List (maximumBy, minimumBy)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe, maybeToList)
import Data.Ord (comparing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data TopValue = TopValue
  { topCoreName :: !Name,
    topType :: !TcType,
    topGroup :: !ValueGroup
  }

-- | With a module name for coverage, the desugarer puts tick boxes in the
-- values, and the result has the boxes. See "Aihc.Fc.Coverage".
desugarValues :: RuntimeErrorFunctions -> Maybe GlobalName -> Maybe Text -> ConvertEnv -> TypeOf.TypeEnv -> [TcBindingResult] -> ValueFacts -> (PackageId, Text) -> Syn.Module -> Either String ([Decl], Maybe CoverageModule)
desugarValues runtimeErrors ignoredAssert coverage convertEnv typeEnv bindings interface moduleOrigin checked = do
  let -- Bindings carry the key they are registered under, so this indexes
      -- them without reattaching a module of its own.
      localTypes =
        Map.fromList
          [ (tbKey binding, tbType binding)
          | binding <- bindings
          ]
      initialState =
        ValueState
          { vsNextUnique = 1000,
            vsRuntimeErrors = runtimeErrors,
            vsIgnoredAssert = ignoredAssert,
            vsMatchContext = Nothing,
            vsExprSpan = Nothing,
            vsModuleOrigin = moduleOrigin,
            vsModuleSource = Syn.moduleSource checked,
            vsConvertEnv = convertEnv,
            vsBindingTypes = localTypes,
            vsFacts = interface,
            vsLocals = Map.empty,
            vsDictionaries = Map.empty,
            vsGivenEqualities = [],
            vsEvidenceScope = Nothing,
            vsModuleDictionaries = Map.empty,
            vsModuleDictionaryDeclsRev = [],
            vsTypeEnv = typeEnv,
            vsJoinArgument = Nothing,
            vsMatchers = Set.empty,
            vsCmdBranches = Map.empty,
            vsClosedTypes = Map.empty,
            vsCoverage = (\name -> CoverageState name [] 0 True) <$> coverage
          }
  (declarations, final) <- runStateT (desugarModuleValues checked) initialState
  pure $ case vsCoverage final of
    Nothing -> (declarations, Nothing)
    Just state ->
      let (module', finished) = finishCoverage (coverageModule state) (reverse (coverageBoxesRev state)) declarations
       in (finished, Just module')

desugarModuleValues :: Syn.Module -> ValueM [Decl]
desugarModuleValues checked = do
  phaseOne <- concat <$> mapM desugarEarlyDecl (Syn.moduleDecls checked)
  instances <- concat <$> mapM desugarInstanceDecl (Syn.moduleDecls checked)
  patSyns <- concat <$> mapM desugarPatSynDecl (Syn.moduleDecls checked)
  (groups, patternGroups) <- groupValues (Syn.moduleDecls checked)
  tops <- mapM allocateTopValue groups
  let specs = inlinePragmaSpecs (Syn.moduleDecls checked)
  values <- mapM (desugarTopValue specs) tops
  patternValues <- concat <$> mapM desugarTopPatternGroup patternGroups
  rules <- concat <$> mapM desugarRulesDecl (Syn.moduleDecls checked)
  wrappers <- desugarConstructorWrappers
  dictionaries <- gets (reverse . vsModuleDictionaryDeclsRev)
  compactStringValues (phaseOne <> wrappers <> instances <> patSyns <> map DeclVal (dictionaries <> values <> patternValues) <> rules)

-- | The rules of a @RULES@ pragma. Any other declaration gives none.
desugarRulesDecl :: Syn.Decl -> ValueM [Decl]
desugarRulesDecl declaration =
  case Syn.peelDeclSourceSpan declaration of
    Syn.DeclRules rules -> concat <$> mapM desugarRule rules
    _ -> pure []

-- | One rewrite rule. The type checker annotated the rule with the type
-- of the function from its pattern variables to its sides, closed over its
-- type variables and residual constraints; the rule abstracts over those
-- type variables, the dictionaries of those constraints, and the pattern
-- variables, in that order. A rule the checker rejected has no annotation
-- and gives nothing: its error was reported.
desugarRule :: Syn.RuleDecl -> ValueM [Decl]
desugarRule rule =
  case Syn.ruleTc rule of
    Nothing -> pure []
    Just ruleType -> do
      let (typeVariables, afterForAlls) = peelForAlls ruleType
          (predicates, bodyType) = peelConstraints afterForAlls
          (binderTypes, resultType) = peelFunctions (length (Syn.ruleBinders rule)) bodyType
      typeBinders <- convertTypeBinders typeVariables
      withTypeVariables typeVariables $ do
        dictionaries <- mapM freshDictionaryBinder predicates
        binders <- zipWithM ruleBinder (Syn.ruleBinders rule) binderTypes
        ty <- convertCheckedType resultType
        let side expression =
              withoutCoverage $
                withDictionaryScope (zipWith Dictionary predicates dictionaries) $
                  withLocals [(key, (binder, binderType)) | (key, binder, binderType) <- binders] (desugarExpr expression)
        lhs <- side (Syn.ruleLhs rule)
        rhs <- side (Syn.ruleRhs rule)
        pure
          [ DeclRule
              RuleDecl
                { ruleName = Syn.ruleName rule,
                  ruleActivation = convertRuleActivation (Syn.ruleActivation rule),
                  ruleTypeBinders = typeBinders,
                  ruleBinders = dictionaries <> [binder | (_, binder, _) <- binders],
                  ruleType = ty,
                  ruleLhs = lhs,
                  ruleRhs = rhs
                }
          ]
  where
    ruleBinder binder binderType =
      case binderTermKey (Syn.ruleBinderName binder) of
        Nothing -> failValue ("rule binder without a resolved name: " <> T.unpack (Syn.unqualifiedNameText (Syn.ruleBinderName binder)))
        Just key -> do
          fcBinder <- freshBinder (Syn.unqualifiedNameText (Syn.ruleBinderName binder)) binderType
          pure (key, fcBinder, binderType)

convertRuleActivation :: Maybe Syn.RuleActivation -> RuleActivation
convertRuleActivation activation =
  case activation of
    Nothing -> AlwaysActive
    Just (Syn.RuleActiveAfter phase) -> ActiveAfter phase
    Just (Syn.RuleActiveBefore phase) -> ActiveBefore phase
    Just Syn.RuleNeverActive -> NeverActive

-- | Whether one top-level term of the module is visible to other modules.
--
-- Only an exported name needs a symbol that other modules can reach; a
-- private one is the module's own business. Synthesised names that no
-- export list can mention decide their visibility at the site that builds
-- them.
termVisibility :: Text -> ValueM Vis
termVisibility name = gets (\state -> exportedVis (vsConvertEnv state) ResolutionNamespaceTerm name)

-- | Make the matcher and the builder of a pattern synonym. The matcher
-- @$mP@ takes the scrutinee, a success continuation with the argument
-- values, and a failure value. The builder @$bP@ is an ordinary function
-- from the checked builder equations. The type checker registers both
-- types.
desugarPatSynDecl :: Syn.Decl -> ValueM [Decl]
desugarPatSynDecl declaration =
  case patSynDeclAnnotation declaration of
    Just (annotation, patSyn) -> do
      moduleOrigin <- gets vsModuleOrigin
      key <- requiredBinderKey (Syn.patSynDeclName patSyn)
      facts <- gets vsFacts
      info <-
        case patSynOf key facts of
          Just info -> pure info
          Nothing -> failValue ("pattern synonym does not have checked information: " <> T.unpack (Syn.unqualifiedNameText (Syn.patSynDeclName patSyn)))
      matcher <- desugarPatSynHelper moduleOrigin "$m" info [Syn.patSynMatcher annotation]
      builder <- traverse (desugarPatSynHelper moduleOrigin "$b" info) (Syn.patSynBuilder annotation)
      selectors <- mapM (desugarPatSynSelector moduleOrigin) (Syn.patSynSelectors annotation)
      pure (matcher : maybeToList builder <> selectors)
    Nothing -> pure []

patSynDeclAnnotation :: Syn.Decl -> Maybe (Syn.PatSynEquations, Syn.PatSynDecl)
patSynDeclAnnotation = go
  where
    go declaration =
      case declaration of
        Syn.DeclSourceSpan _ inner -> go inner
        Syn.DeclError _ inner -> go inner
        Syn.DeclTc _ inner -> go inner
        Syn.DeclPatSyn patSyn -> (,patSyn) <$> Syn.patSynDeclEquations patSyn
        _ -> Nothing

-- | The matcher or the builder of a pattern synonym as an ordinary
-- top-level function. The type checker registers its type.
desugarPatSynHelper :: (PackageId, Text) -> Text -> PatSynInfo -> [Syn.Match] -> ValueM Decl
desugarPatSynHelper moduleOrigin prefix info matches = do
  helperType <- lookupBindingType (patSynHelperKey moduleOrigin prefix info)
  body <- desugarMatches helperType matches
  ty <- convertCheckedType helperType
  -- No export list mentions a @$m@ or @$b@ name, so the helper follows the
  -- synonym that it belongs to.
  vis <- termVisibility (psiName info)
  pure (DeclVal (ValDecl vis (topName moduleOrigin (patSynHelperName prefix info)) ty body InlineDefault))

-- | The field selector of a record pattern synonym as an ordinary
-- top-level function. The type checker checks its equation against the
-- pattern of the synonym and registers its type.
desugarPatSynSelector :: (PackageId, Text) -> (Text, Syn.Match) -> ValueM Decl
desugarPatSynSelector moduleOrigin (label, match) = do
  let (package, moduleName') = moduleOrigin
  selectorType <- lookupBindingType (GlobalTerm package moduleName' label)
  body <- desugarMatches selectorType [match]
  ty <- convertCheckedType selectorType
  vis <- termVisibility label
  pure (DeclVal (ValDecl vis (topName moduleOrigin label) ty body InlineDefault))

desugarEarlyDecl :: Syn.Decl -> ValueM [Decl]
desugarEarlyDecl declaration =
  case annotatedForeignDecl declaration of
    Just (annotation, foreignPlan, foreignDecl)
      | Syn.foreignDirection foreignDecl == Syn.ForeignExport -> desugarForeignExport annotation foreignPlan foreignDecl
      | otherwise -> desugarForeign foreignPlan foreignDecl
    Nothing ->
      case declaration of
        Syn.DeclClass classDecl
          | Just classAnnotation <- Syn.classDeclTc classDecl ->
              (<>)
                <$> desugarClassSelectors classDecl classAnnotation
                <*> desugarClassDefaults classDecl
        Syn.DeclTc _ inner -> desugarEarlyDecl inner
        Syn.DeclSourceSpan _ inner -> desugarEarlyDecl inner
        Syn.DeclError _ inner -> desugarEarlyDecl inner
        Syn.DeclData dataDecl -> desugarRecordSelectors (Syn.dataDeclConstructors dataDecl)
        Syn.DeclNewtype newtypeDecl -> desugarRecordSelectors (maybeToList (Syn.newtypeDeclConstructor newtypeDecl))
        Syn.DeclDataFamilyInst familyInst -> desugarRecordSelectors (Syn.dataFamilyInstConstructors familyInst)
        _ -> pure []

-- | Make one selector function for each record label of a data or newtype
-- declaration. The type checker registers the selector type. A data
-- selector matches each constructor that has the label. A newtype selector
-- casts with the representation axiom.
desugarRecordSelectors :: [Syn.DataConDecl] -> ValueM [Decl]
desugarRecordSelectors declarations = do
  moduleOrigin <- gets vsModuleOrigin
  facts <- gets vsFacts
  let constructors =
        [ constructor
        | name <- concatMap recordConstructorNames declarations,
          constructor <- constructorsAt moduleOrigin name facts
        ]
      labels =
        List.nub
          [ label
          | constructor <- constructors,
            field <- dciFields constructor,
            Just label <- [dcfiLabel field]
          ]
  bindingTypes <- gets vsBindingTypes
  -- A field whose type mentions an existential variable has no selector,
  -- so the type checker gives it no binding type.
  -- A duplicate record field has a selector with its own name.
  let (package, moduleName') = moduleOrigin
      selectorNames = Syn.recordSelectorNames declarations
      selectorOf label = Map.findWithDefault label label selectorNames
      selectable label = Map.member (GlobalTerm package moduleName' (selectorOf label)) bindingTypes
      constructorCount = sum (map dataConDeclCount declarations)
  mapM (\label -> desugarRecordSelector constructorCount constructors label (selectorOf label)) (filter selectable labels)

-- | The number of constructors that one constructor declaration declares.
dataConDeclCount :: Syn.DataConDecl -> Int
dataConDeclCount declaration =
  case declaration of
    Syn.DataConSourceSpan _ inner -> dataConDeclCount inner
    Syn.GadtCon _ _ _ constructors _ -> length constructors
    _ -> 1

recordConstructorNames :: Syn.DataConDecl -> [Text]
recordConstructorNames declaration =
  case declaration of
    Syn.DataConSourceSpan _ inner -> recordConstructorNames inner
    Syn.RecordCon _ _ _ constructor _ -> [Syn.unqualifiedNameText constructor]
    Syn.GadtCon _ _ _ constructors (Syn.GadtRecordBody _ _) -> map Syn.unqualifiedNameText constructors
    _ -> []

desugarRecordSelector :: Int -> [DataConInfo] -> Text -> Text -> ValueM Decl
desugarRecordSelector constructorCount constructors label selector = do
  moduleOrigin <- gets vsModuleOrigin
  let (package, moduleName') = moduleOrigin
  bindingTypes <- gets vsBindingTypes
  selectorType <-
    case Map.lookup (GlobalTerm package moduleName' selector) bindingTypes of
      Just ty -> pure ty
      Nothing -> failValue ("record selector does not have a checked type: " <> T.unpack selector)
  let (typeVariables, afterForAlls) = peelForAlls selectorType
      (predicates, body) = peelConstraints afterForAlls
  (scrutineeType, fieldType) <-
    case body of
      TcFunTy argument result -> pure (argument, result)
      _ -> failValue ("record selector does not have a function type: " <> T.unpack selector)
  withTypeVariables typeVariables $ do
    dictionaries <- mapM freshDictionaryBinder predicates
    argument <- freshBinder "$record" scrutineeType
    selection <- desugarRecordSelection constructorCount label scrutineeType fieldType argument constructors
    typeBinders <- convertTypeBinders typeVariables
    selectorType' <- convertCheckedType selectorType
    vis <- termVisibility selector
    pure
      ( DeclVal
          ValDecl
            { valVis = vis,
              valInline = InlineDefault,
              valName = topName moduleOrigin selector,
              valType = selectorType',
              valBody = foldr ExTyLam (foldr ExLam selection (dictionaries <> [argument])) typeBinders
            }
      )

annotatedForeignDecl :: Syn.Decl -> Maybe (TcAnnotation, Maybe TcForeignImportAnnotation, Syn.ForeignDecl)
annotatedForeignDecl = go Nothing
  where
    go maybeType declaration =
      case declaration of
        Syn.DeclTc info inner -> go (Just (typeAnnotation info) <|> maybeType) inner
        Syn.DeclSourceSpan _ inner -> go maybeType inner
        Syn.DeclError _ inner -> go maybeType inner
        Syn.DeclForeign foreignDecl -> (,Syn.foreignPlan foreignDecl,foreignDecl) <$> maybeType
        _ -> Nothing

-- | A foreign import declares no System FC value. Each use of the import
-- desugars to a foreign call, so this only validates the declaration.
desugarForeign :: Maybe TcForeignImportAnnotation -> Syn.ForeignDecl -> ValueM [Decl]
desugarForeign foreignPlan foreignDecl =
  case Syn.foreignCallConv foreignDecl of
    Syn.CPrim -> pure []
    -- A capi import is called like a ccall import once the type checker has
    -- accepted its entity, see 'checkForeignEntity' in
    -- "Aihc.Tc.Generate.Decl".
    callConv | callConv == Syn.CCall || callConv == Syn.CApi -> do
      unless (Syn.foreignDirection foreignDecl == Syn.ForeignImport) (failValue "System FC does not accept foreign exports")
      unless (isJust foreignPlan) (failValue "missing checked foreign import plan")
      _ <- convertForeignSafety (Syn.foreignSafety foreignDecl)
      pure []
    callConv -> failValue ("unsupported System FC foreign calling convention: " <> show callConv)

-- | A foreign export becomes a public value whose body is a foreign call
-- with the 'CCallExport' target. The call takes the exported value as its
-- argument and gives it, so the value of the declaration is the exported
-- value, and each pass that walks references sees the exported value.
-- Lowering emits the C function from the call. The value is public, so
-- that no pass drops it as unused.
desugarForeignExport :: TcAnnotation -> Maybe TcForeignImportAnnotation -> Syn.ForeignDecl -> ValueM [Decl]
desugarForeignExport annotation foreignPlan foreignDecl = do
  plan <- maybe (failValue "missing checked foreign export plan") pure foreignPlan
  key <- maybe (failValue "foreign export without a resolved value") pure (binderTermKey (Syn.foreignName foreignDecl))
  exported <- case key of
    GlobalTerm package moduleName' name -> pure (Name name SortValue (OriginTop package moduleName'))
    _ -> failValue "a foreign export must name a top-level value"
  let ty = tcAnnType annotation
  foreignType <- convertCheckedType ty
  dependencies <- foreignImportPlanDependencies ty plan
  moduleOrigin <- gets vsModuleOrigin
  convertEnv <- gets vsConvertEnv
  let symbol = tcForeignSymbol plan
      call =
        ForeignCall
          { foreignCallName = exported,
            foreignCallConvention =
              CCall
                CCallSpec
                  { ccallSymbol = symbol,
                    ccallTarget = CCallExport,
                    ccallSafety = ForeignSafe,
                    ccallArgumentTypes = map (convertCAbiType . tcForeignAbiType) (tcForeignArguments plan),
                    ccallResultType = convertCAbiType (tcForeignAbiType (tcForeignResult plan)),
                    ccallEffect = convertForeignEffect (tcForeignEffect plan)
                  },
            foreignCallDependencies = dependencies,
            foreignCallType = funType convertEnv foreignType foreignType
          }
  pure
    [ DeclVal
        ValDecl
          { valVis = Pub,
            valName = topName moduleOrigin ("$fexport$" <> symbol),
            valType = foreignType,
            valBody = ExForeignCall call [] [ExVar exported],
            valInline = InlineDefault
          }
    ]

-- | An omitted safety mark means @safe@, as in the Haskell report. The runtime
-- is single-threaded, so every mark lowers to the same call. An
-- @interruptible@ call only allows an asynchronous exception to interrupt
-- the blocked thread; with one thread nothing can raise one during the call.
convertForeignSafety :: Maybe Syn.ForeignSafety -> ValueM ForeignSafety
convertForeignSafety safety =
  case safety of
    Just Syn.Unsafe -> pure ForeignUnsafe
    Just Syn.Safe -> pure ForeignSafe
    Nothing -> pure ForeignSafe
    Just Syn.Interruptible -> pure ForeignInterruptible

desugarClassSelectors :: Syn.ClassDecl -> TcClassAnnotation -> ValueM [Decl]
desugarClassSelectors classDecl classAnnotation = do
  let classTyVars = tcClassKindTyVars classAnnotation <> tcClassTyVars classAnnotation
      className = Syn.unqualifiedNameText (Syn.binderHeadName (Syn.classDeclHead classDecl))
  methodTypes <- mapM (methodFieldType className classTyVars) (tcClassMethods classAnnotation)
  let fieldTypes = map tcDictBinderType (tcClassSuperClasses classAnnotation) <> methodTypes
      superClassCount = length (tcClassSuperClasses classAnnotation)
  mapM (desugarSelector (tcClassTyCon classAnnotation) classTyVars fieldTypes superClassCount) (tcClassMethods classAnnotation)

desugarClassDefaults :: Syn.ClassDecl -> ValueM [Decl]
desugarClassDefaults classDecl = do
  equations <- concat <$> mapM defaultItem (Syn.classDeclItems classDecl)
  -- A default method with several equations parses as one item per equation,
  -- so the equations are collected before the worker is emitted: one worker
  -- per method, not one per equation.
  -- An @INLINE@ pragma in the class body is for the default method, so the
  -- worker takes it: an instance that leaves the method out calls the
  -- worker, and a copy at that call knows the instance.
  let specs = classInlineSpecs (Syn.classDeclItems classDecl)
  mapM (\(annotation, matches) -> desugarDefaultWorker (Map.findWithDefault InlineDefault (tcInstanceMethodName annotation) specs) annotation matches) (groupDefaultEquations equations)
  where
    defaultItem item =
      case item of
        Syn.ClassItemSourceSpan _ inner -> defaultItem inner
        Syn.ClassItemError _ inner -> defaultItem inner
        Syn.ClassItemDefault tc valueDecl ->
          case tc of
            Just annotation -> pure [(annotation, valueDeclMatches valueDecl)]
            Nothing -> failValue "class default method does not have a checked annotation"
        _ -> pure []

-- | Merge the equations of each default method, keeping both the methods and
-- their equations in source order.
groupDefaultEquations :: [(TcInstanceMethodAnnotation, [Syn.Match])] -> [(TcInstanceMethodAnnotation, [Syn.Match])]
groupDefaultEquations equations =
  [ (annotation, concat [matches | (candidate, matches) <- equations, sameMethod candidate annotation])
  | (seen, (annotation, _)) <- zip (List.inits equations) equations,
    not (any (\(candidate, _) -> sameMethod candidate annotation) seen)
  ]
  where
    sameMethod left right = tcInstanceMethodName left == tcInstanceMethodName right

valueDeclMatches :: Syn.ValueDecl -> [Syn.Match]
valueDeclMatches valueDecl =
  case valueDecl of
    Syn.FunctionBind _ sourceMatches -> sourceMatches
    Syn.PatternBind _ _ rhs -> [emptyMatch rhs]

desugarDefaultWorker :: InlineSpec -> TcInstanceMethodAnnotation -> [Syn.Match] -> ValueM Decl
desugarDefaultWorker spec annotation matches = do
  let workerType = tcInstanceMethodType annotation
      methodName = tcInstanceMethodName annotation
  body <- desugarMatches workerType matches
  convertedType <- convertCheckedType workerType
  moduleOrigin <- gets vsModuleOrigin
  pure
    ( DeclVal
        ValDecl
          { -- An instance in another module that leaves the method out calls
            -- the worker by name, and no export list mentions @$dm@ names,
            -- so a default worker is always public.
            valVis = Pub,
            valInline = spec,
            valName = topName moduleOrigin (defaultMethodName methodName),
            valType = convertedType,
            valBody = body
          }
    )

desugarSelector :: TyCon -> [TyVarId] -> [TcType] -> Int -> TcClassMethodAnnotation -> ValueM Decl
desugarSelector classTyCon classTyVars fieldTypes superClassCount method = do
  _ <- freshUnique
  let (typeVariables, afterForAlls) = peelForAlls (tcClassMethodType method)
      (predicates, resultType) = peelConstraints afterForAlls
  withTypeVariables typeVariables $ do
    dictionaries <- mapM freshDictionaryBinder predicates
    classDictionary <-
      case dictionaries of
        dictionary : _ -> pure dictionary
        [] -> freshEvidenceBinder (tcClassMethodDictType method)
    caseBinder <- freshEvidenceBinder (tcClassMethodDictType method)
    fields <- freshDictionaryFields classTyCon fieldTypes
    selected <-
      case drop (superClassCount + tcClassMethodIndex method) fields of
        field : _ -> pure field
        [] -> failValue ("invalid class method index for " <> T.unpack (tcClassMethodName method))
    extraTypes <- mapM (convertCheckedType . TcTyVar) (filter (\variable -> not (any (Tc.sameTyVar variable) classTyVars)) (tcClassMethodTyVars method))
    resultType' <- convertCheckedType resultType
    let extraDictionaries = drop 1 dictionaries
        selectedExpr =
          foldl
            ExApp
            (foldl ExTyApp (ExVar (binderName selected)) extraTypes)
            (map (ExVar . binderName) extraDictionaries)
    selection <- matchDictionary classTyCon (ExVar (binderName classDictionary)) caseBinder resultType' fields selectedExpr
    typeBinders <- convertTypeBinders typeVariables
    methodType' <- convertCheckedType (tcClassMethodType method)
    moduleOrigin <- gets vsModuleOrigin
    vis <- termVisibility (tcClassMethodName method)
    kinds <- valueKinds
    -- The dictionary of the class @IP@ is the value of the implicit
    -- parameter, so its method @ip@ gives the dictionary itself.
    let body
          | Tc.isImplicitParamClass kinds classTyCon = ExVar (binderName classDictionary)
          | otherwise = selection
    pure
      ( DeclVal
          ValDecl
            { valVis = vis,
              valInline = InlineDefault,
              valName = topName moduleOrigin (tcClassMethodName method),
              valType = methodType',
              valBody = foldr ExTyLam (foldr ExLam body dictionaries) typeBinders
            }
      )

methodFieldType :: Text -> [TyVarId] -> TcClassMethodAnnotation -> ValueM TcType
methodFieldType className classTyVars method = do
  remaining <-
    case removeClassPredicate predicates of
      Just result -> pure result
      Nothing -> failValue ("class method lacks its class predicate for " <> T.unpack className)
  let extraVariables = filter (\variable -> not (any (Tc.sameTyVar variable) classTyVars)) methodVariables
      qualifiedBody = if null remaining then body else TcQualTy remaining body
  pure (foldr TcForAllTy qualifiedBody extraVariables)
  where
    (methodVariables, afterForAlls) = peelForAlls (tcClassMethodType method)
    (predicates, body) = peelConstraints afterForAlls
    removeClassPredicate [] = Nothing
    removeClassPredicate (predicate : rest) =
      case predicate of
        ClassPred predicateClass _
          | tyConName predicateClass == className -> Just rest
        _ -> (predicate :) <$> removeClassPredicate rest

desugarInstanceDecl :: Syn.Decl -> ValueM [Decl]
desugarInstanceDecl declaration =
  case declaration of
    Syn.DeclTc _ inner -> desugarInstanceDecl inner
    Syn.DeclSourceSpan _ inner -> desugarInstanceDecl inner
    Syn.DeclError _ inner -> desugarInstanceDecl inner
    Syn.DeclInstance instanceDecl ->
      case Syn.instanceDeclTc instanceDecl of
        -- The code of a derived instance has the span of its @deriving@
        -- clause, and the user did not write it. Thus it gets no tick
        -- boxes.
        Just instanceAnnotation
          | Just _ <- Syn.instanceDeclDerived instanceDecl -> withoutCoverage (desugarInstance instanceAnnotation instanceDecl)
          | otherwise -> desugarInstance instanceAnnotation instanceDecl
        Nothing -> failValue "missing type-checker annotation for instance declaration"
    _ -> pure []

-- | The dictionary of one instance, and one worker for each of its
-- methods. The dictionary never holds a method body itself: every field it
-- fills is a call of a worker at the instance's own type variables and
-- context dictionaries. A method selection on a known dictionary then
-- reduces to a direct call, which is what the inliner needs to see.
desugarInstance :: TcInstanceAnnotation -> Syn.InstanceDecl -> ValueM [Decl]
desugarInstance annotation instanceDecl = withTypeVariables (tcInstanceTyVars annotation) $ do
  let methods = Map.fromListWith appendMatches (instanceMethods instanceDecl)
  contextDictionaries <- mapM makeContextDictionary (tcInstanceContextDicts annotation)
  (dictionaryBody, workers) <- withDictionaries contextDictionaries $ do
    case tcInstanceCoerced annotation of
      Just derived
        | Just proof <- tcCoercedDictionaryCast derived,
          Just evidence <- tcCoercedEvidence derived ->
            (,[]) <$> withCoercion proof (\converted -> (`ExCast` converted) <$> desugarEvidence evidence)
      derived -> do
        superClasses <- mapM (desugarEvidence . snd) (tcInstanceSuperClasses annotation)
        let specs = instanceInlineSpecs (Syn.instanceDeclItems instanceDecl)
        (bindShared, methodFields, workers) <- case derived of
          Nothing -> do
            methodBodies <-
              mapM
                (\name -> (name,) <$> desugarInstanceMethod annotation (instanceHeadSpan (Syn.instanceDeclHead instanceDecl)) contextDictionaries methods name)
                (tcInstanceMethodOrder annotation)
            (fields, workers) <- mapAndUnzipM (uncurry (hoistInstanceMethod annotation contextDictionaries specs)) methodBodies
            pure (id, fields, workers)
          Just body -> desugarCoercedFields annotation contextDictionaries specs body
        headTypes <- convertTyConApplicationArguments (tcInstanceClassTyCon annotation) (tcInstanceHeadTypes annotation)
        dictionary <- buildDictionary (tcInstanceClassTyCon annotation) headTypes (superClasses <> methodFields)
        pure (bindShared dictionary, workers)
  _ <- freshUnique
  _ <- freshUnique
  typeBinders <- convertTypeBinders (tcInstanceTyVars annotation)
  dictionaryType <- convertCheckedType (tcInstanceDictType annotation)
  let dictionaryBinders = map dictionaryBinder contextDictionaries
      body = foldr ExTyLam (foldr ExLam dictionaryBody dictionaryBinders) typeBinders
  moduleOrigin <- gets vsModuleOrigin
  pure
    ( DeclVal
        ValDecl
          { -- Instances are global: any module that solves the constraint
            -- names the dictionary, whatever the export list says.
            valVis = Pub,
            valInline = InlineDefault,
            valName = topName moduleOrigin (tcInstanceDictName annotation),
            valType = dictionaryType,
            valBody = body
          }
        : workers
    )
  where
    appendMatches (newType, newMatches) (_, oldMatches) = (newType, oldMatches <> newMatches)

-- | Move one method body out of the dictionary into a top-level worker,
-- and give back the call that takes its place in the dictionary. The
-- worker repeats the instance's own type and dictionary parameters, so the
-- call passes them straight back.
--
-- Only this module names a worker, so it stays private.
hoistInstanceMethod :: TcInstanceAnnotation -> [Dictionary] -> Map Text InlineSpec -> Text -> Expr -> ValueM (Expr, Decl)
hoistInstanceMethod annotation contextDictionaries specs methodName methodBody = do
  method <- requiredClassMethod annotation methodName
  workerType <- convertCheckedType (instanceWorkerType (tcInstanceDictType annotation) (instanceMethodFieldType annotation method))
  typeBinders <- convertTypeBinders (tcInstanceTyVars annotation)
  instanceTypes <- mapM (convertCheckedType . TcTyVar) (tcInstanceTyVars annotation)
  moduleOrigin <- gets vsModuleOrigin
  let dictionaryBinders = map dictionaryBinder contextDictionaries
      workerName = topName moduleOrigin (instanceMethodWorkerName (tcInstanceDictName annotation) methodName)
      worker =
        ValDecl
          { valVis = Private,
            valInline = Map.findWithDefault InlineDefault methodName specs,
            valName = workerName,
            valType = workerType,
            valBody = foldr ExTyLam (foldr ExLam methodBody dictionaryBinders) typeBinders
          }
      call =
        foldl
          ExApp
          (foldl ExTyApp (ExVar workerName) instanceTypes)
          (map (ExVar . binderName) dictionaryBinders)
  pure (call, DeclVal worker)

-- | The name of the worker that holds one method body of an instance.
instanceMethodWorkerName :: Text -> Text -> Text
instanceMethodWorkerName dictName methodName = dictName <> "$c" <> methodName

requiredClassMethod :: TcInstanceAnnotation -> Text -> ValueM TcClassMethodAnnotation
requiredClassMethod annotation methodName =
  case [candidate | candidate <- tcInstanceClassMethods annotation, tcClassMethodName candidate == methodName] of
    candidate : _ -> pure candidate
    [] -> failValue ("missing checked class method layout for " <> T.unpack methodName)

-- | The type of one dictionary field at an instance head: the method's own
-- type with its class constraint dropped and the class variables fixed to
-- the head types.
instanceMethodFieldType :: TcInstanceAnnotation -> TcClassMethodAnnotation -> TcType
instanceMethodFieldType annotation method = foldr TcForAllTy qualified extraTyVars
  where
    classTyVars = tcInstanceClassTyVars annotation
    extraTyVars = instanceMethodTyVars annotation method
    substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]
    (_, afterForAlls) = peelForAlls (tcClassMethodType method)
    (predicates, methodBody) = peelConstraints afterForAlls
    extraPredicates = map (applySubstPred substitution) (dropClassPredicate (tcInstanceClassTyCon annotation) predicates)
    resultType = applySubst substitution methodBody
    qualified = if null extraPredicates then resultType else TcQualTy extraPredicates resultType

-- | The method's own type variables at an instance head. The class
-- variables are fixed to the head types in their kinds too, as @r@ in the
-- kind of @a@ in @class C (r :: RuntimeRep) where m :: forall (a :: TYPE r). a@.
instanceMethodTyVars :: TcInstanceAnnotation -> TcClassMethodAnnotation -> [TyVarId]
instanceMethodTyVars annotation method =
  [ setTyVarKind (applySubst substitution (tvKind variable)) variable
  | variable <- tcClassMethodTyVars method,
    not (any (Tc.sameTyVar variable) classTyVars)
  ]
  where
    classTyVars = tcInstanceClassTyVars annotation
    substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]

-- | The type of a method worker: the dictionary's own quantifiers and
-- context in front of the field type, so the worker takes exactly the
-- parameters the dictionary passes it.
instanceWorkerType :: TcType -> TcType -> TcType
instanceWorkerType dictType fieldType =
  case dictType of
    TcForAllTy tyVar body -> TcForAllTy tyVar (instanceWorkerType body fieldType)
    TcQualTy predicates _ -> TcQualTy predicates fieldType
    _ -> fieldType

-- | The method fields of an instance that coerces the methods of another
-- instance, and the workers that some of them call.
--
-- When the class is in this module, a method without a context of its own
-- needs no worker. Its field is the class method selector, applied to the
-- reused dictionary. A cast changes it to the method type of the derived
-- instance. All such fields share one binding of the reused dictionary.
-- The binding is lazy. Thus the derived dictionary does not evaluate the
-- reused dictionary before a method does.
--
-- Each other method gets a worker. A selector of another module can be
-- private, because its module does not export the method. A selector
-- takes the dictionaries of the context of its method after all its type
-- arguments.
desugarCoercedFields :: TcInstanceAnnotation -> [Dictionary] -> Map Text InlineSpec -> TcCoercedInstance -> ValueM (Expr -> Expr, [Expr], [Decl])
desugarCoercedFields annotation contextDictionaries specs derived = do
  (modulePackage, moduleName') <- gets vsModuleOrigin
  let localClass = tcInstanceClassOrigin annotation == Just (packageIdText modulePackage, moduleName')
      selectorOf method
        | localClass = tcCoercedMethodSelectorTypes method
        | otherwise = Nothing
      methods = tcCoercedMethods derived
  (bindShared, shared) <-
    if any (isJust . selectorOf) methods
      then do
        evidence <- maybe (failValue "newtype method lacks representation evidence") desugarEvidence (tcCoercedEvidence derived)
        case evidence of
          ExVar _ -> pure (id, Just evidence)
          _ -> do
            binder <- freshEvidenceBinder (TcTyCon (tcInstanceClassTyCon annotation) (tcCoercedHeadTypes derived))
            pure (ExLet (Bind binder evidence), Just (ExVar (binderName binder)))
      else pure (id, Nothing)
  results <-
    forM methods $ \method ->
      case (,) <$> selectorOf method <*> shared of
        Just (selectorTypes, shared') -> do
          field <- selectorField (topName (modulePackage, moduleName') (tcCoercedMethodName method)) selectorTypes shared' method
          pure (field, Nothing)
        Nothing -> do
          body <- desugarCoercedMethod annotation derived method
          (call, worker) <- hoistInstanceMethod annotation contextDictionaries specs (tcCoercedMethodName method) body
          pure (call, Just worker)
  pure (bindShared, map fst results, mapMaybe snd results)
  where
    selectorField selector selectorTypes shared method = withTypeVariables (tcCoercedMethodTyVars method) $ do
      typeBinders <- convertTypeBinders (tcCoercedMethodTyVars method)
      types <- mapM convertCheckedType selectorTypes
      let applied = ExApp (foldl ExTyApp (ExVar selector) types) shared
      -- The evidence bindings of the coercion can mention the type
      -- variables of the method. Thus they go inside the type lambdas.
      cast <- castCoercedMethod method applied
      pure (foldr ExTyLam cast typeBinders)

-- | Select the field of the reused dictionary without a reference to a
-- public method, and cast it to the derived instance's method type.
desugarCoercedMethod :: TcInstanceAnnotation -> TcCoercedInstance -> TcCoercedMethod -> ValueM Expr
desugarCoercedMethod annotation derived method = withTypeVariables (tcCoercedMethodTyVars method) $ do
  typeBinders <- convertTypeBinders (tcCoercedMethodTyVars method)
  extraTypes <- mapM (convertCheckedType . TcTyVar) (tcCoercedMethodTyVars method)
  dictionaries <- mapM freshDictionaryBinder (tcCoercedMethodPredicates method)
  evidence <- maybe (failValue "newtype method lacks representation evidence") desugarEvidence (tcCoercedEvidence derived)
  let classTyCon = tcInstanceClassTyCon annotation
  sourceBinder <- freshEvidenceBinder (TcTyCon classTyCon (tcCoercedHeadTypes derived))
  fields <- freshDictionaryFields classTyCon (tcCoercedFieldTypes derived)
  selected <- case drop (tcCoercedMethodIndex method) fields of
    field : _ -> pure field
    [] -> failValue "newtype method index is outside the dictionary layout"
  projection <- matchDictionary classTyCon evidence sourceBinder (binderType selected) fields (ExVar (binderName selected))
  let instantiated = foldl ExTyApp projection extraTypes
  -- A dictionary of the derived method can have a different type from the
  -- dictionary that the reused method needs. Then the type checker gives a
  -- cast between the two types.
  arguments <-
    zipWithM
      ( \dictionary maybeProof -> case maybeProof of
          Nothing -> pure (ExVar (binderName dictionary))
          Just proof -> withCoercion proof (pure . ExCast (ExVar (binderName dictionary)))
      )
      dictionaries
      (tcCoercedMethodPredicateCasts method <> repeat Nothing)
  let applied = foldl ExApp instantiated arguments
  -- The coercion's evidence bindings may mention the method's own dictionary
  -- binders, so they belong inside the lambdas.
  cast <- castCoercedMethod method applied
  pure (foldr ExTyLam (foldr ExLam cast dictionaries) typeBinders)

-- | Change the reused method to the method type of the derived instance.
-- A proof gives a cast. When the context of the instance gives the proof,
-- the @Coercible@ evidence has no proof term. Then the method changes its
-- type as a use of @GHC.Prim.coerce@ does. A method is a lifted value.
castCoercedMethod :: TcCoercedMethod -> Expr -> ValueM Expr
castCoercedMethod method applied =
  case tcCoercedMethodCast method of
    TcMethodProof proof -> withCoercion proof (pure . ExCast applied)
    TcMethodCoercible source target -> do
      primitivePackage <- gets (cePrimPackage . vsConvertEnv)
      kinds <- valueKinds
      types <- mapM convertCheckedType [Tc.liftedRep kinds, source, target]
      function <- desugarPrimitiveCoerce (topName (primitivePackage, "GHC.Prim") "coerce") (GlobalTerm primitivePackage "GHC.Prim" "coerce") types
      pure (ExApp function applied)

desugarInstanceMethod :: TcInstanceAnnotation -> Maybe Syn.SourceSpan -> [Dictionary] -> Map Text (TcType, [Syn.Match]) -> Text -> ValueM Expr
desugarInstanceMethod annotation headSpan dictionaries methods methodName =
  case Map.lookup methodName methods of
    Just (methodType, matches) -> withDictionaries dictionaries (withFunctionMatchContext methodName matches (desugarMatches methodType matches))
    Nothing
      | methodName `elem` tcInstanceDefaultMethods annotation -> desugarDefaultMethod annotation dictionaries methodName
      | otherwise -> desugarMissingMethod annotation headSpan methodName

-- | The source span of an instance head, for the message of a missing
-- method. The span goes from the first part of the head to its last part.
instanceHeadSpan :: Syn.Type -> Maybe Syn.SourceSpan
instanceHeadSpan ty =
  case mapMaybe Syn.knownSourceSpan (sourceSpanList ty) of
    [] -> Nothing
    spans ->
      Just
        ( mergeSourceSpans
            (minimumBy (comparing sourceSpanStartOffset) spans)
            (maximumBy (comparing sourceSpanEndOffset) spans)
        )

-- | A method the instance leaves out and the class gives no default for.
-- GHC warns and fills the slot with a body that raises when it is forced,
-- so a program that never calls the method still compiles and runs. As in
-- GHC, the body is @noMethodBindingError "location|method"#@. The function
-- throws a 'NoMethodError' that a program can catch.
desugarMissingMethod :: TcInstanceAnnotation -> Maybe Syn.SourceSpan -> Text -> ValueM Expr
desugarMissingMethod annotation headSpan methodName = do
  method <-
    case [candidate | candidate <- tcInstanceClassMethods annotation, tcClassMethodName candidate == methodName] of
      candidate : _ -> pure candidate
      [] -> failValue ("missing checked class method layout for " <> T.unpack methodName)
  let classTyCon = tcInstanceClassTyCon annotation
      classTyVars = tcInstanceClassTyVars annotation
      extraTyVars = instanceMethodTyVars annotation method
      substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]
      (_, methodAfterForAlls) = peelForAlls (tcClassMethodType method)
      (methodPredicates, methodBody) = peelConstraints methodAfterForAlls
      extraPredicates = map (applySubstPred substitution) (dropClassPredicate classTyCon methodPredicates)
      resultType = applySubst substitution methodBody
  headLocation <- renderSpan headSpan
  resolution <-
    maybe
      ( failValue
          ( maybe "" ((<> ": ") . T.unpack) headLocation
              <> "the instance leaves out "
              <> T.unpack methodName
              <> ", and the class gives no default, but noMethodBindingError of Control.Exception.Base is not visible"
          )
      )
      pure
      (tcInstanceNoMethodError annotation)
  withTypeVariables extraTyVars $ do
    extraTypeBinders <- convertTypeBinders extraTyVars
    extraDictionaries <- mapM freshDictionaryBinder extraPredicates
    -- The function has the type @forall a. Addr# -> a@. The one type
    -- argument is the type of the method.
    let occurrence =
          TcAnnotation
            { tcAnnType = resultType,
              tcAnnTypeBinders = [],
              tcAnnTypeArgs = [resultType],
              tcAnnEvidenceTerms = [],
              tcAnnEvidenceBinders = [],
              tcAnnTermArgTypes = [],
              tcAnnInferredTypeArgs = 0
            }
    function <- desugarResolvedOccurrence occurrence resolution
    coded <- desugarUtf8AddrLiteral (fromMaybe "<unknown>" headLocation <> "|" <> methodName)
    pure (foldr ExTyLam (foldr ExLam (ExApp function coded) extraDictionaries) extraTypeBinders)

desugarDefaultMethod :: TcInstanceAnnotation -> [Dictionary] -> Text -> ValueM Expr
desugarDefaultMethod annotation dictionaries methodName = do
  method <-
    case [candidate | candidate <- tcInstanceClassMethods annotation, tcClassMethodName candidate == methodName] of
      candidate : _ -> pure candidate
      [] -> failValue ("missing checked class method layout for " <> T.unpack methodName)
  convertedInstanceTypes <- mapM (convertCheckedType . TcTyVar) (tcInstanceTyVars annotation)
  let classTyVars = tcInstanceClassTyVars annotation
      extraTyVars = instanceMethodTyVars annotation method
      substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]
      (_, methodAfterForAlls) = peelForAlls (tcClassMethodType method)
      (methodPredicates, _) = peelConstraints methodAfterForAlls
      extraPredicates = map (applySubstPred substitution) (dropClassPredicate (tcInstanceClassTyCon annotation) methodPredicates)
  withTypeVariables extraTyVars $ do
    extraTypeBinders <- convertTypeBinders extraTyVars
    extraDictionaries <- mapM freshDictionaryBinder extraPredicates
    -- A default signature gives the worker its own constraints, which the
    -- type checker solved at the instance head.
    signatureEvidence <-
      withDictionaries (zipWith Dictionary extraPredicates extraDictionaries) $
        traverse (mapM desugarEvidence) (lookup methodName (tcInstanceDefaultMethodEvidence annotation))
    -- Only the type checker knows the order of the worker's binders, and the
    -- type of a binder that only a default signature has.
    workerTypes <-
      case lookup methodName (tcInstanceDefaultMethodTypes annotation) of
        Just types -> mapM convertCheckedType types
        Nothing -> failValue ("missing checked type arguments of the default method " <> T.unpack methodName)
    let workerOrigin =
          case tcInstanceClassOrigin annotation of
            Just (packageName, moduleName') -> OriginTop (PackageId packageName) moduleName'
            Nothing -> OriginLocal (Unique 0)
        worker = foldl ExTyApp (ExVar (Name (defaultMethodName methodName) SortValue workerOrigin)) workerTypes
        dictionaryArguments = map (ExVar . binderName . dictionaryBinder) dictionaries
    moduleOrigin <- gets vsModuleOrigin
    let selfName = topName moduleOrigin (tcInstanceDictName annotation)
        self = foldl ExApp (foldl ExTyApp (ExVar selfName) convertedInstanceTypes) dictionaryArguments
        workerDictionaries = fromMaybe (map (ExVar . binderName) extraDictionaries) signatureEvidence
        body = foldl ExApp (ExApp worker self) workerDictionaries
    pure (foldr ExTyLam (foldr ExLam body extraDictionaries) extraTypeBinders)

dropClassPredicate :: TyCon -> [Pred] -> [Pred]
dropClassPredicate classTyCon predicates =
  case predicates of
    [] -> []
    ClassPred predicateClass _ : rest
      | predicateClass == classTyCon -> rest
    predicate : rest -> predicate : dropClassPredicate classTyCon rest

-- | The binder of one context dictionary of an instance. The predicate
-- decides how the binder's type is spelled: a stuck constraint such as
-- @TypeError msg@ is polymorphic in its result kind, and only the
-- predicate says that the context fixes that kind to @Constraint@.
makeContextDictionary :: TcDictBinderAnnotation -> ValueM Dictionary
makeContextDictionary annotation = do
  let predicate = tcDictBinderPred annotation
  binder <- freshDictionaryBinder predicate
  pure (Dictionary predicate binder)

instanceMethods :: Syn.InstanceDecl -> [(Text, (TcType, [Syn.Match]))]
instanceMethods instanceDecl = concatMap itemMethods (Syn.instanceDeclItems instanceDecl)
  where
    itemMethods item =
      case item of
        Syn.InstanceItemSourceSpan _ inner -> itemMethods inner
        Syn.InstanceItemError _ inner -> itemMethods inner
        Syn.InstanceItemBind (Just methodAnnotation) valueDecl -> methodItem methodAnnotation valueDecl
        _ -> []
    methodItem methodAnnotation valueDecl =
      case valueDecl of
        Syn.FunctionBind _ matches ->
          [(tcInstanceMethodName methodAnnotation, (tcInstanceMethodType methodAnnotation, matches))]
        Syn.PatternBind _ _ rhs ->
          [(tcInstanceMethodName methodAnnotation, (tcInstanceMethodType methodAnnotation, [emptyMatch rhs]))]

allocateTopValue :: ValueGroup -> ValueM TopValue
allocateTopValue group = do
  _ <- freshUnique
  let name = groupName group
      ty = groupType group
  moduleOrigin <- gets vsModuleOrigin
  pure (TopValue (topName moduleOrigin name) ty group)

-- | The inline pragmas among declarations, by the name each mentions. A
-- pragma the source spells in a way the compiler does not read gives
-- nothing: it is a hint.
inlinePragmaSpecs :: [Syn.Decl] -> Map Text InlineSpec
inlinePragmaSpecs decls = Map.fromList (mapMaybe declSpec decls)
  where
    declSpec decl =
      case Syn.peelDeclSourceSpan decl of
        Syn.DeclPragma pragma -> inlinePragmaSpec pragma
        _ -> Nothing

-- | The inline pragmas among the items of a class, by method name.
classInlineSpecs :: [Syn.ClassDeclItem] -> Map Text InlineSpec
classInlineSpecs items = Map.fromList (mapMaybe itemSpec items)
  where
    itemSpec item =
      case item of
        Syn.ClassItemSourceSpan _ inner -> itemSpec inner
        Syn.ClassItemError _ inner -> itemSpec inner
        Syn.ClassItemPragma pragma -> inlinePragmaSpec pragma
        _ -> Nothing

-- | The inline pragmas among the items of an instance, by method name.
instanceInlineSpecs :: [Syn.InstanceDeclItem] -> Map Text InlineSpec
instanceInlineSpecs items = Map.fromList (mapMaybe itemSpec items)
  where
    itemSpec item =
      case item of
        Syn.InstanceItemSourceSpan _ inner -> itemSpec inner
        Syn.InstanceItemError _ inner -> itemSpec inner
        Syn.InstanceItemPragma pragma -> inlinePragmaSpec pragma
        _ -> Nothing

-- | The name and the inline spec of an @INLINE@, @INLINABLE@ or
-- @NOINLINE@ pragma: @INLINE [1] f@, @NOINLINE CONLIKE (<>)@.
--
-- The space before the phase is optional. The parser gives @INLINE[1] f@ as
-- an unknown pragma, because the phase is part of the first word.
inlinePragmaSpec :: Syn.Pragma -> Maybe (Text, InlineSpec)
inlinePragmaSpec pragma =
  case Syn.pragmaType pragma of
    Syn.PragmaInline kind body -> inlineSpec kind (pragmaWords body)
    Syn.PragmaUnknown rawText
      | Just body <- T.stripPrefix "{-#" (T.strip rawText) >>= T.stripSuffix "#-}",
        kind : arguments <- pragmaWords body ->
          inlineSpec kind arguments
    _ -> Nothing
  where
    -- A phase is a word of its own, also when it has no space beside it.
    pragmaWords = T.words . T.replace "[" " [" . T.replace "]" "] "
    inlineSpec kind arguments = do
      let (activations, names) = List.partition (T.isPrefixOf "[") (filter (/= "CONLIKE") arguments)
      name <- case names of
        [single] -> Just (T.dropAround (`elem` ("()" :: String)) single)
        _ -> Nothing
      -- The activation says when inlining is allowed. Without one, INLINE
      -- and INLINABLE allow every phase and NOINLINE allows none.
      explicit <- case activations of
        [] -> Just Nothing
        [single] -> Just <$> pragmaActivation single
        _ -> Nothing
      let activation fallback = fromMaybe fallback explicit
      spec <- case T.toUpper kind of
        "INLINE" -> Just (InlineAlways (activation AlwaysActive))
        "INLINABLE" -> Just (InlineWhenUseful (activation AlwaysActive))
        "INLINEABLE" -> Just (InlineWhenUseful (activation AlwaysActive))
        "NOINLINE" -> Just (InlineNever (activation NeverActive))
        "NOINLINABLE" -> Just (InlineNever (activation NeverActive))
        "NOINLINEABLE" -> Just (InlineNever (activation NeverActive))
        _ -> Nothing
      pure (name, spec)

-- | @[2]@, @[~2]@ or @[~]@.
pragmaActivation :: Text -> Maybe RuleActivation
pragmaActivation text = do
  inner <- T.stripPrefix "[" text >>= T.stripSuffix "]"
  case T.stripPrefix "~" inner of
    Just "" -> Just NeverActive
    Just phase -> ActiveBefore <$> readPhase phase
    Nothing -> ActiveAfter <$> readPhase inner
  where
    readPhase phase
      | not (T.null phase) && T.all isDigit phase = Just (read (T.unpack phase))
      | otherwise = Nothing

desugarTopValue :: Map Text InlineSpec -> TopValue -> ValueM ValDecl
desugarTopValue specs top = do
  body <-
    case topGroup top of
      FunctionGroup _ name matches _ ->
        tickExpr (coveringSpan (mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches)) (TopLevelBox [name])
          =<< withFunctionMatchContext name matches (desugarMatches (topType top) matches)
      PatternGroup _ name rhs _ ->
        tickExpr (Syn.knownSourceSpan (rhsSourceSpan rhs)) (TopLevelBox [name])
          =<< withMatchContext ("function " <> name) (Syn.knownSourceSpan (rhsSourceSpan rhs)) (desugarMatches (topType top) [emptyMatch rhs])
  ty <- convertCheckedType (topType top)
  vis <- termVisibility (nameText (topCoreName top))
  pure
    ValDecl
      { valVis = vis,
        valInline = Map.findWithDefault InlineDefault (groupName (topGroup top)) specs,
        valName = topCoreName top,
        valType = ty,
        valBody = body
      }

-- | A top-level pattern binding becomes one hidden value for the
-- right-hand side and one public value per binder that selects its part.
-- A binder is lazy, as in GHC: the right-hand side is a thunk that the
-- first selection forces.
--
-- The binding may be polymorphic, in which case the right-hand side
-- abstracts over the type variables of the whole group and a binder
-- abstracts only over the ones its own type mentions. The selection then
-- goes through a hidden function that is generic in every type variable of
-- the group, because the pattern gives the /other/ binders types that the
-- value cannot mention. The type checker records on each binder the type
-- arguments that instantiate the group, one per type variable. The type
-- checker gives a variable that a binder does not mention the unit type at
-- kind @Type@ and @Any@ at each other kind.
desugarTopPatternGroup :: TopPatternGroup -> ValueM [ValDecl]
desugarTopPatternGroup (TopPatternGroup pattern' rhs rhsType) = do
  specs <- patternBinderSpecs pattern'
  moduleOrigin <- gets vsModuleOrigin
  let rhsName = topName moduleOrigin ("$pat$" <> T.intercalate "$" [name | (_, name, _) <- specs])
      (rhsTyVars, rhsBodyType) = peelForAlls rhsType
  rhsBody <- desugarMatches rhsType [emptyMatch rhs]
  convertedRhsType <- convertCheckedType rhsType
  selectors <-
    if null rhsTyVars
      then mapM (monomorphicSelector rhsName) specs
      else concat <$> mapM (polymorphicSelector rhsName rhsTyVars rhsBodyType) specs
  pure
    ( ValDecl
        { -- The right-hand side of a pattern binding has a made-up name that
          -- no export list can mention; only its own selectors read it.
          valVis = Private,
          valInline = InlineDefault,
          valName = rhsName,
          valType = convertedRhsType,
          valBody = rhsBody
        }
        : selectors
    )
  where
    monomorphicSelector rhsName (key, name, ty) = do
      moduleOrigin <- gets vsModuleOrigin
      rhsBinder <- freshBinder "_pat_rhs" rhsType
      body <- desugarBindingPattern (patternBindingSpan pattern' rhs) ty rhsBinder rhsType pattern' $ do
        (field, _) <- lookupLocal key name
        pure (ExVar (binderName field))
      convertedType <- convertCheckedType ty
      vis <- termVisibility name
      pure
        ValDecl
          { valVis = vis,
            valInline = InlineDefault,
            valName = topName moduleOrigin name,
            valType = convertedType,
            valBody = ExLet (Bind rhsBinder (ExVar rhsName)) body
          }

    polymorphicSelector rhsName rhsTyVars rhsBodyType (key, name, ty) = do
      moduleOrigin <- gets vsModuleOrigin
      selector <- patternSelector (patternBindingSpan pattern' rhs) pattern' rhsTyVars rhsBodyType (key, name, ty)
      let selectName = topName moduleOrigin ("$patsel$" <> name)
      selectType <- convertCheckedType (selectorType selector)
      convertedType <- convertCheckedType (selectorBinderType selector)
      vis <- termVisibility name
      pure
        [ ValDecl
            { valVis = Private,
              valInline = InlineDefault,
              valName = selectName,
              valType = selectType,
              valBody = selectorExpr selector
            },
          ValDecl
            { valVis = vis,
              valInline = InlineDefault,
              valName = topName moduleOrigin name,
              valType = convertedType,
              valBody = selectorUse selector (ExVar selectName) (ExVar rhsName)
            }
        ]
