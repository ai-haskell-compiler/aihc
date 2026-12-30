{-# LANGUAGE OverloadedStrings #-}

-- | The check and the registration of pattern synonyms.
module Aihc.Tc.Generate.Decl.PatSyn
  ( tcPatSynDecl,
    checkBundledPatSyns,
    registerDeclaredRecordPatSyn,
    registerCompletePatSyn,
    registerCompleteSet,
  )
where

import Aihc.Resolve (Identifier (..), PackageId (..), ResolutionNamespace (..), Resolved (..), displayIdentifier)
import Aihc.Tc.Constraint
import Aihc.Tc.Env (CompleteSet (..), PatSynDirection (..), PatSynInfo (..), RecordHead (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generalize (generalizeAndCommit)
import Aihc.Tc.Generate.Decl.Common (CheckedSig (..), TcBindingResult (..), TcDeclGroupResult (..), patSynBinderSpan, patSynRecordFields, patternSpan, registerCheckedSig, zonkPred)
import Aihc.Tc.Generate.Decl.Function (generalizableResidualPreds, tcFunctionWithSig)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Generate.PatternBranch (solvePatternBranch)
import Aihc.Tc.Kind (floatResultQuantifiers, tcTypeKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (solveWanteds)
import Aihc.Tc.Syntax
  ( noSourceSpan,
    SourceSpan,
    BuiltinCon (..),
    CaseAlt (..),
    Decl (..),
    ExportSpec (..),
    Expr (..),
    ExprTc (..),
    IEBundledMember (..),
    ListMatch (..),
    Literal (..),
    LiteralMatch (..),
    LiteralSyntax (..),
    Match (..),
    MatchHeadForm (..),
    Module (..),
    Name (..),
    NameType (..),
    OverloadedLiteralMatch (..),
    PatSynArgs (..),
    PatSynDecl (..),
    PatSynDir (..),
    PatSynEquations (..),
    Pattern (..),
    PatternTc (..),
    RecordField (..),
    ResolutionResult (..),
    Rhs (..),
    TupleFlavor (..),
    UnqualifiedName (..),
    knownSourceSpan,
    moduleExports,
    nameText,
    peelDeclSourceSpan,
    qualifyName,
    termResolved,
    typeResolved,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Applicative ((<|>))
import Control.Monad (forM_, when)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

typeToScheme :: TcType -> TypeScheme
typeToScheme ty =
  let (tyVars, body) = collectForAllTypes ty
   in case body of
        TcQualTy predicates result -> specifiedScheme tyVars predicates result
        result -> specifiedScheme tyVars [] result

-- | Split a function type into argument types and result type.
splitFunTy :: TcType -> Int -> ([TcType], TcType)
splitFunTy ty 0 = ([], ty)
splitFunTy (TcFunTy a rest) n =
  let (args, res) = splitFunTy rest (n - 1)
   in (a : args, res)
splitFunTy ty _ = ([], ty)

-- | Type-check a pattern synonym declaration.
--
-- The matcher @$mP scrutinee continue fail = case scrutinee of { pat ->
-- continue x1 .. xn; _ -> fail }@ is a synthesized function. Its type
-- gives the pattern synonym type @x1 -> .. -> xn -> scrutinee@. The
-- builder @$bP@ is the right-hand side pattern as an expression, or the
-- explicit builder equations. It is checked against the pattern synonym
-- type. The checked pattern and the checked builder equations replace the
-- source forms in the declaration.
tcPatSynDecl :: Map Entity CheckedSig -> Int -> Decl -> PatSynDecl -> TcM TcDeclGroupResult
tcPatSynDecl sigs groupId decl patSyn = do
  let binder = patSynDeclName patSyn
      name = unqualifiedNameText binder
      displayName = renderBinderName binder
      nameSpan = patSynBinderSpan binder
      argNames = patSynArgNames (patSynDeclArgs patSyn)
      arity = length argNames
      pat = patSynDeclPat patSyn
      failedResult = TcDeclGroupResult groupId [] Nothing
  key <- resolvedUnqualifiedTermKey binder
  (package, moduleName') <-
    case key of
      EntityGlobal global -> pure (globalNamePackage global, globalNameModule global)
      _ -> abortTc ("pattern synonym " <> T.unpack name <> " is not a top-level binder")
  completeAt <- declaredCompletePatSyn key
  case mapM (`patternVarBinder` pat) argNames of
    Nothing -> do
      emitError nameSpan (OtherError ("pattern synonym " <> T.unpack name <> " has an argument that its pattern does not bind"))
      pure failedResult
    Just argBinders -> do
      let matcherName = "$m" <> name
          builderName = "$b" <> name
          matcherKey = GlobalTerm package moduleName' matcherName
          builderKey = GlobalTerm package moduleName' builderName
          matcherMatch = patSynMatcherMatch pat argBinders
      maybeLayout <-
        case Map.lookup key sigs of
          Just sig -> patSynLayoutFromSig name arity sig
          Nothing -> inferPatSynLayout nameSpan name pat argBinders
      case maybeLayout of
        Nothing -> pure failedResult
        Just layout -> do
          let scheme = patSynLayoutScheme layout
          when (Map.notMember key sigs) $
            registerCheckedSig key (CheckedSig name scheme nameSpan [] False False)
          -- As in GHC, the universal variables of the explicit @forall@ of
          -- the signature scope over the pattern, and all its variables
          -- scope over the builder equations.
          let explicitNames = maybe [] checkedSigScopedNames (Map.lookup key sigs)
              universalNames = filter (`elem` map tvName (patSynLayoutUniversals layout)) explicitNames
          matcherSig <- (\sig -> sig {checkedSigScopedNames = universalNames}) <$> patSynMatcherSig matcherName nameSpan layout
          registerCheckedSig matcherKey matcherSig
          (maybeMatcherMatches, matcherResults) <- tcFunctionWithSig matcherKey matcherName matcherSig [matcherMatch]
          commitCheckedHelper matcherKey matcherResults
          case maybeMatcherMatches of
            Just [matcherMatch'] -> do
              checkedPat <- maybe (abortTc ("pattern synonym " <> T.unpack name <> " lost its checked pattern")) pure (matcherPattern matcherMatch')
              -- A builder with no arguments and an unlifted result, as
              -- the builder of @pattern ZW = MkZW (# #)@, takes a unit:
              -- a top-level binding cannot have an unlifted type. GHC
              -- gives it a @Void#@ argument for the same reason. The
              -- desugarer applies the builder to the unit at each use.
              voidBuilder <- if arity == 0 then patSynSchemeUnlifted scheme else pure False
              builderScheme <-
                if voidBuilder
                  then do
                    kinds <- getKinds
                    unitTyCon <- flip mkWiredTyCon (typeKind kinds) =<< wiredTupleTyCon Boxed 0
                    let Scheme inferred specified predicates body = patSynLayoutBuilderScheme layout
                    pure (Scheme inferred specified predicates (TcFunTy (TcTyCon unitTyCon []) body))
                  else pure (patSynLayoutBuilderScheme layout)
              let builderSig = CheckedSig builderName builderScheme nameSpan explicitNames False False
                  withVoidArgument matches
                    | voidBuilder = [match {matchPats = PWildcard : matchPats match} | match <- matches]
                    | otherwise = matches
              (direction, sourceBuilder) <-
                case patSynDeclDir patSyn of
                  PatSynUnidirectional -> pure (PatSynUnidirectionalInfo, Just Nothing)
                  PatSynExplicitBidirectional matches -> pure (PatSynExplicitBidirectionalInfo, Just (Just (withVoidArgument matches)))
                  PatSynBidirectional ->
                    case patternToExpr pat of
                      Just expr ->
                        pure (PatSynImplicitBidirectionalInfo, Just (Just (withVoidArgument [Match noSourceSpan Nothing MatchHeadPrefix (map PVar argBinders) (UnguardedRhs noSourceSpan [] expr Nothing)])))
                      Nothing -> do
                        emitError nameSpan (OtherError ("the pattern of the bidirectional pattern synonym " <> T.unpack name <> " is not an expression; give explicit builder equations"))
                        pure (PatSynImplicitBidirectionalInfo, Nothing)
              case sourceBuilder of
                Nothing -> pure failedResult
                Just builderMatches -> do
                  (maybeBuilderMatches, builderResults) <-
                    case builderMatches of
                      Nothing -> pure (Nothing, [])
                      Just matches -> do
                        registerCheckedSig builderKey builderSig
                        checked <- tcFunctionWithSig builderKey builderName builderSig matches
                        commitCheckedHelper builderKey (snd checked)
                        pure checked
                  case (builderMatches, maybeBuilderMatches) of
                    (Just _, Nothing) -> pure failedResult
                    _ -> do
                      -- The selectors use the pattern synonym, so it must be
                      -- known before they are checked.
                      addPatSyn
                        PatSynInfo
                          { psiName = name,
                            psiOrigin = (package, moduleName'),
                            psiArity = arity,
                            psiFields = patSynRecordFields (patSynDeclArgs patSyn),
                            psiDirection = direction,
                            psiScheme = scheme,
                            psiReqTheta = patSynLayoutRequired layout,
                            psiProvTheta = patSynLayoutProvided layout,
                            psiCompleteAt = completeAt
                          }
                      (selectorMatches, selectorResults) <-
                        tcPatSynRecordSelectors sigs package moduleName' nameSpan layout (patSynDeclArgs patSyn) (patSynUse key name argBinders) argBinders
                      zonkedTy <- zonkType (schemeToType scheme)
                      -- The source keeps the explicit builder equations for the
                      -- annotated output. The synthesized builder of an
                      -- implicit pattern synonym stays in the annotation.
                      let dir' =
                            case (patSynDeclDir patSyn, maybeBuilderMatches) of
                              (PatSynExplicitBidirectional {}, Just matches) -> PatSynExplicitBidirectional matches
                              (dir, _) -> dir
                          -- The annotated output needs a span on the checked pattern.
                          spannedPat =
                            case patternSpan checkedPat of
                              Nothing -> checkedPat
                              Just patSpan -> PSourceSpan patSpan checkedPat
                          equations = PatSynEquations matcherMatch' maybeBuilderMatches selectorMatches
                          patSyn' = patSyn {patSynDeclPat = spannedPat, patSynDeclDir = dir', patSynDeclEquations = Just equations}
                          decl' = replacePatSynDecl patSyn' decl
                          results = TcBindingResult key displayName zonkedTy : matcherResults <> builderResults <> selectorResults
                      pure (TcDeclGroupResult groupId results (Just [decl']))
            _ -> pure failedResult

-- | Whether the type of a pattern synonym has an unlifted result.
patSynSchemeUnlifted :: TypeScheme -> TcM Bool
patSynSchemeUnlifted (ForAll _ _ body) = do
  kind <- tcTypeKind =<< zonkType body
  pure $ case runtimeRepFromKind kind of
    Right (BoxedRep Lifted) -> False
    Right _ -> True
    Left _ -> False

-- | A pattern synonym bundled with a type in an export list must have that
-- type as its scrutinee type.
checkBundledPatSyns :: Module -> TcM ()
checkBundledPatSyns modu =
  mapM_ (go Nothing) (fromMaybe [] (moduleExports modu))
  where
    go sp spec =
      case spec of
        ExportSourceSpan ann inner -> go (knownSourceSpan ann <|> sp) inner
        ExportWith _ _ typeName members -> mapM_ (checkMember sp (nameText typeName)) members
        ExportWithAll _ _ typeName _ members -> mapM_ (checkMember sp (nameText typeName)) members
        _ -> pure ()
    -- The resolver gives the entity of the member. An imported pattern
    -- synonym can have the same name, thus the name text is not sufficient.
    checkMember sp typeName member = do
      let memberName = nameText (ieBundledMemberName member)
      patSyn <- maybe (pure Nothing) (lookupPatSynTarget . resolutionTarget) (termResolved (ieBundledMemberName member))
      forM_ patSyn $ \info ->
        case patSynResultTyConName info of
          Just resultName
            | resultName /= typeName ->
                emitError sp (OtherError ("pattern synonym " <> T.unpack memberName <> " has the scrutinee type " <> T.unpack resultName <> " and cannot be bundled with " <> T.unpack typeName))
          _ -> pure ()
    patSynResultTyConName info =
      let ForAll _ _ body = psiScheme info
       in case resultType body of
            TcTyCon tyCon _ -> Just (tyConName tyCon)
            TcKindedTyCon tyCon _ -> Just (tyConName tyCon)
            _ -> Nothing
    resultType ty =
      case ty of
        TcFunTy _ result -> resultType result
        _ -> ty

-- | The parts of a pattern synonym type
-- @forall univ. req => forall ex. prov => x1 -> .. -> xn -> scrutinee@.
data PatSynLayout = PatSynLayout
  { patSynLayoutUniversals :: ![TyVarId],
    patSynLayoutExistentials :: ![TyVarId],
    patSynLayoutRequired :: ![Pred],
    patSynLayoutProvided :: ![Pred],
    patSynLayoutArgTypes :: ![TcType],
    patSynLayoutResultType :: !TcType,
    -- | All type variables in the order of the signature. An expression
    -- use instantiates them in this order, thus the builder takes them in
    -- this order too. Without a signature, the universal variables come
    -- first.
    patSynLayoutSignatureOrder :: ![TyVarId]
  }

-- | The constructor-like scheme of a pattern synonym. The predicates are
-- the required predicates and then the provided predicates.
patSynLayoutScheme :: PatSynLayout -> TypeScheme
patSynLayoutScheme layout =
  specifiedScheme
    (patSynLayoutUniversals layout <> patSynLayoutExistentials layout)
    (patSynLayoutRequired layout <> patSynLayoutProvided layout)
    (foldr TcFunTy (patSynLayoutResultType layout) (patSynLayoutArgTypes layout))

-- | The scheme of the builder of a pattern synonym. It is the
-- constructor-like scheme with the type variables in the order of the
-- signature, because an expression use instantiates the signature.
patSynLayoutBuilderScheme :: PatSynLayout -> TypeScheme
patSynLayoutBuilderScheme layout =
  specifiedScheme
    (patSynLayoutSignatureOrder layout)
    (patSynLayoutRequired layout <> patSynLayoutProvided layout)
    (foldr TcFunTy (patSynLayoutResultType layout) (patSynLayoutArgTypes layout))

-- | The layout of a pattern synonym signature. A signature
-- @req => prov => body@ gives a scheme with the required context and a
-- qualified body with the provided context. A variable that the scrutinee
-- type or the required context mentions is universal, as in GHC. The other
-- variables are existential.
patSynLayoutFromSig :: Text -> Int -> CheckedSig -> TcM (Maybe PatSynLayout)
patSynLayoutFromSig name arity sig = do
  let ForAll tyVars required qualifiedBody = checkedSigScheme sig
      (explicitExistentials, innerBody) = collectForAllTypes qualifiedBody
      (provided, body) =
        case innerBody of
          TcQualTy predicates inner -> (predicates, inner)
          _ -> ([], innerBody)
      (argTys, resultType) = splitFunTy body arity
      isUniversal tyVar = typeMentionsTyVar tyVar resultType || any (predicateMentionsTyVar tyVar) required
      (universals, implicitExistentials) = partition isUniversal tyVars
      existentials = implicitExistentials <> explicitExistentials
  if length argTys /= arity
    then do
      emitError (checkedSigSpan sig) (OtherError ("pattern synonym signature for " <> T.unpack name <> " does not have " <> show arity <> " arguments"))
      pure Nothing
    else
      pure
        ( Just
            PatSynLayout
              { patSynLayoutUniversals = universals,
                patSynLayoutExistentials = existentials,
                patSynLayoutRequired = required,
                patSynLayoutProvided = provided,
                patSynLayoutArgTypes = argTys,
                patSynLayoutResultType = resultType,
                patSynLayoutSignatureOrder = tyVars <> explicitExistentials
              }
        )

-- | Infer the layout of a pattern synonym from its pattern. The pattern
-- binds the argument types. The unsolved constraints of the pattern are
-- required. The constraints that constructors in the pattern give are
-- provided, and their skolems are existential.
inferPatSynLayout :: Maybe SourceSpan -> Text -> Pattern -> [UnqualifiedName] -> TcM (Maybe PatSynLayout)
inferPatSynLayout sp name pat argBinders = pushTcLevel $ do
  scrutTy <- freshMetaTv
  ((patCheck, argTys, residual), failed) <-
    withErrorTracking $ do
      -- The existential variables of the pattern are in a scope below the
      -- pattern synonym, as those of a match are.
      patCheck <- pushTcLevel (checkPattern sp pat scrutTy)
      argTys <- mapM (argumentType patCheck) argBinders
      residual <-
        if null (pcGivenCts patCheck) && null (pcSkolems patCheck)
          then do
            solveResult <- solveWanteds (patternWanteds patCheck)
            -- The scrutinee and the argument types carry every meta-variable
            -- that the pattern synonym quantifies over.
            generalizableResidualPreds (foldr TcFunTy scrutTy argTys) solveResult
          else do
            -- A wanted of the pattern that the givens of a constructor do
            -- not solve is also required, as the class constraint of the
            -- view function in @pattern Id <- (match_id -> IsId)@.
            solveResult <- solveWanteds =<< pushTcLevel (solvePatternBranch sp patCheck mempty)
            generalizableResidualPreds (foldr TcFunTy scrutTy argTys) solveResult
      pure (patCheck, argTys, residual)
  if failed
    then pure Nothing
    else do
      generalized <- generalizeAndCommit (foldr TcFunTy scrutTy argTys) residual
      let ForAll universals required body = generalized
      -- Each given of the pattern is provided, as in GHC: a class
      -- constraint, an equality of a GADT constructor, and a constraint
      -- whose head is a type family. An equality of two equal types says
      -- nothing.
      provided <- filter (not . isReflexive) <$> mapM (zonkPred . ctPred) (pcGivenCts patCheck)
      let (argTys', resultType) = splitFunTy body (length argTys)
      pure
        ( Just
            PatSynLayout
              { patSynLayoutUniversals = universals,
                patSynLayoutExistentials = pcSkolems patCheck,
                patSynLayoutRequired = required,
                patSynLayoutProvided = provided,
                patSynLayoutArgTypes = argTys',
                patSynLayoutResultType = resultType,
                patSynLayoutSignatureOrder = universals <> pcSkolems patCheck
              }
        )
  where
    argumentType patCheck binder =
      case [ty | (bound, ty) <- pcBindings patCheck, unqualifiedNameText bound == unqualifiedNameText binder] of
        ty : _ -> pure ty
        [] -> abortTc ("pattern synonym " <> T.unpack name <> " does not bind " <> T.unpack (unqualifiedNameText binder))
    isReflexive predicate =
      case predicate of
        EqPred left right -> sameType left right
        _ -> False

-- | The matcher signature
-- @forall univ rep (r :: TYPE rep). req => scrutinee ->
-- (forall ex. prov => x1 -> .. -> xn -> r) -> (() -> r) -> r@.
--
-- The result is representation-polymorphic, as it is in GHC, so a pattern
-- synonym can match where the result is unlifted or unboxed: a strict
-- pattern binding selects one binder per match through the matcher, so
-- @let !(SBS arr) = ..@ of "Data.ByteString.Short" gives the matcher the
-- result @ByteArray#@.
--
-- A representation-polymorphic result is sound because a matcher never
-- materialises one: every branch tail-calls a continuation, so the values
-- are produced by the continuation and consumed by the caller of the
-- matcher, and the matcher only jumps. GRIN calls that shape
-- 'Aihc.Grin.Syntax.ResultForwarded'.
patSynMatcherSig :: Text -> Maybe SourceSpan -> PatSynLayout -> TcM CheckedSig
patSynMatcherSig matcherName sp layout = do
  kinds <- getKinds
  unitTyCon <- flip mkWiredTyCon (typeKind kinds) =<< wiredTupleTyCon Boxed 0
  representation <- freshSkolemTvOfKind "rep" (runtimeRepKind kinds)
  result <- freshSkolemTvOfKind "r" (mkTYPEKind kinds (TcTyVar representation))
  let resultTy = TcTyVar result
      unitTy = TcTyCon unitTyCon []
      -- Neither continuation can be a value of the result type, because a
      -- binder cannot have a representation-polymorphic type. A
      -- continuation with no arguments takes a unit, as it takes a @Void#@
      -- in GHC.
      continuationArgs =
        case patSynLayoutArgTypes layout of
          [] -> [unitTy]
          argTypes -> argTypes
      continuationBody = foldr TcFunTy resultTy continuationArgs
      qualifiedContinuation =
        case patSynLayoutProvided layout of
          [] -> continuationBody
          provided -> TcQualTy provided continuationBody
      continuation = foldr TcForAllTy qualifiedContinuation (patSynLayoutExistentials layout)
      failure = TcFunTy unitTy resultTy
      matcherTy = TcFunTy (patSynLayoutResultType layout) (TcFunTy continuation (TcFunTy failure resultTy))
  pure (CheckedSig matcherName (specifiedScheme (patSynLayoutUniversals layout <> [representation, result]) (patSynLayoutRequired layout) matcherTy) sp [] False False)

-- | Give a checked matcher or builder the type of its checked body. The
-- signature check closes the body over fresh skolems, and the desugarer
-- reads the exported type.
commitCheckedHelper :: Entity -> [TcBindingResult] -> TcM ()
commitCheckedHelper key results =
  case [tbType result | result <- results, tbKey result == key] of
    ty : _ -> do
      let binder = TcIdBinder (typeToScheme ty) Closed
      replaceTermKeyEnvPermanent key binder
    [] -> pure ()

-- | Register the record head of a record pattern synonym before any body
-- of the component is checked. A record update names only its field
-- labels, so nothing orders the binding group of the pattern synonym that
-- owns them first, and the update still has to find it.
registerDeclaredRecordPatSyn :: Decl -> TcM ()
registerDeclaredRecordPatSyn decl =
  case peelDeclSourceSpan decl of
    DeclPatSyn patSyn
      | fields@(_ : _) <- patSynRecordFields (patSynDeclArgs patSyn) -> do
          key <- resolvedUnqualifiedTermKey (patSynDeclName patSyn)
          case key of
            EntityGlobal global ->
              addDeclaredRecordPatSyn
                key
                RecordHead
                  { rhName = globalNameText global,
                    rhOrigin = (globalNamePackage global, globalNameModule global),
                    rhFields = map Just fields,
                    rhStrictFields = map (const False) fields
                  }
            _ -> pure ()
    _ -> pure ()

-- | Register a @COMPLETE@ pragma that names one pattern synonym alone. A
-- set of more than one name does not make one pattern irrefutable, so
-- only a set of one name is registered.
registerCompletePatSyn :: Decl -> TcM ()
registerCompletePatSyn decl =
  case peelDeclSourceSpan decl of
    DeclComplete [name] typeName
      | Just resolution <- termResolved name ->
          addDeclaredCompletePatSyn (resolutionTarget resolution) (resolutionTarget <$> (typeResolved =<< typeName))
    _ -> pure ()

-- | Register a @COMPLETE@ pragma for the check of incomplete patterns.
registerCompleteSet :: (Text, Text) -> Decl -> TcM ()
registerCompleteSet (package, moduleName') decl =
  case peelDeclSourceSpan decl of
    DeclComplete names typeName
      | Just members <- mapM (fmap resolutionTarget . termResolved) names ->
          addCompleteSet (CompleteSet (PackageId package, moduleName') members (resolvedGlobal =<< typeResolved =<< typeName))
    _ -> pure ()
  where
    resolvedGlobal resolution =
      case resolutionTarget resolution of
        EntityGlobal global -> Just global
        _ -> Nothing

-- | Check the field selectors of a record pattern synonym. The selector
-- of the field @f@ that the argument binder @x@ names is the function
-- @f $scrutinee = case $scrutinee of pat -> x@, where @pat@ uses the
-- pattern synonym. Its signature quantifies
-- the universal variables and keeps the required context, so it has the
-- type @req => scrutinee -> field@. A field whose type mentions an
-- existential variable has no selector.
--
-- A field can also have a type signature of its own, as
-- @bytes :: Integral n => Size -> n@ for @pattern B {bytes} <- ...@. Then
-- the selector has the type of that signature, which the module
-- registered with its other signatures.
tcPatSynRecordSelectors :: Map Entity CheckedSig -> PackageId -> Text -> Maybe SourceSpan -> PatSynLayout -> PatSynArgs -> Pattern -> [UnqualifiedName] -> TcM ([(Text, Match)], [TcBindingResult])
tcPatSynRecordSelectors sigs package moduleName' nameSpan layout args pat argBinders = do
  checked <- sequence (zipWith3 selector (patSynRecordFields args) argBinders (patSynLayoutArgTypes layout))
  pure (concatMap fst checked, concatMap snd checked)
  where
    selector field argBinder argType
      | any (`typeMentionsTyVar` argType) (patSynLayoutExistentials layout) = do
          emitError nameSpan (OtherError ("the field " <> T.unpack field <> " of a record pattern synonym has an existential type, so it has no selector"))
          pure ([], [])
      | otherwise = do
          let key = GlobalTerm package moduleName' field
              -- A field with a polytype, as @appP :: F -> (forall a. a ->
              -- a)@, gets its foralls in front, as a signature does.
              (floatedTyVars, floatedPredicates, selectorBody) = floatResultQuantifiers (TcFunTy (patSynLayoutResultType layout) argType)
              scheme = specifiedScheme (patSynLayoutUniversals layout <> floatedTyVars) (patSynLayoutRequired layout <> floatedPredicates) selectorBody
          sig <- case Map.lookup key sigs of
            Just userSig -> pure userSig
            Nothing -> do
              let sig = CheckedSig field scheme nameSpan [] False False
              registerCheckedSig key sig
              pure sig
          (maybeMatches, results) <- tcFunctionWithSig key field sig [patSynSelectorMatch pat argBinder]
          commitCheckedHelper key results
          case maybeMatches of
            Just [match] -> pure ([(field, match)], results)
            _ -> pure ([], results)

-- | The pattern that uses a pattern synonym with a variable for each
-- argument. A field selector matches its scrutinee with this pattern, as
-- in GHC. Thus, the type of each variable comes from the type of the
-- pattern synonym, and not from the pattern of the declaration. In the
-- pattern of the declaration, a variable that the selector does not
-- return can have an ambiguous type.
patSynUse :: Entity -> Text -> [UnqualifiedName] -> Pattern
patSynUse key name argBinders =
  PCon synonym [] (map PVar argBinders)
  where
    nameType'
      | ":" `T.isPrefixOf` name = NameConSym
      | otherwise = NameConId
    synonym = Name Nothing nameType' name noSourceSpan (Just (ResolutionOk (Resolved Nothing (IdentifierNamed name) ResolutionNamespaceTerm key))) Nothing Nothing

-- | The equation of a record pattern synonym field selector.
patSynSelectorMatch :: Pattern -> UnqualifiedName -> Match
patSynSelectorMatch pat argBinder =
  Match
    { matchSourceSpan = noSourceSpan,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = [PVar scrutinee],
      matchRhs =
        UnguardedRhs
          noSourceSpan
          []
          (ECase Nothing (localVar scrutinee) [CaseAlt noSourceSpan pat (UnguardedRhs noSourceSpan [] (localVar argBinder) Nothing)])
          Nothing
    }
  where
    scrutinee = synthesizedLocal (-1) "$scrutinee"

patSynArgNames :: PatSynArgs -> [Text]
patSynArgNames args =
  case args of
    PatSynPrefixArgs names -> names
    PatSynInfixArgs left right -> [left, right]
    PatSynRecordArgs fields -> fields

-- | The binder in a pattern that has the given name.
patternVarBinder :: Text -> Pattern -> Maybe UnqualifiedName
patternVarBinder target = go
  where
    go pat =
      case pat of
        PVar name
          | unqualifiedNameText name == target -> Just name
          | otherwise -> Nothing
        PAs name inner
          | unqualifiedNameText name == target -> Just name
          | otherwise -> go inner
        PSourceSpan _ inner -> go inner
        PTc _ inner -> go inner
        PParen inner -> go inner
        PStrict inner -> go inner
        PIrrefutable inner -> go inner
        PTypeSig inner _ -> go inner
        PView _ inner -> go inner
        PUnboxedSum _ _ inner -> go inner
        PList _ items -> firstJust items
        PTuple _ items -> firstJust items
        PCon _ _ items -> firstJust items
        PBuiltinCon _ _ items -> firstJust items
        PInfix left _ right -> firstJust [left, right]
        PRecord _ fields _ -> firstJust (map recordFieldValue fields)
        _ -> Nothing
    firstJust = listToMaybe . mapMaybe go

-- | A local binder that the type checker makes. The negative unique does
-- not collide with a resolver local.
synthesizedLocal :: Int -> Text -> UnqualifiedName
synthesizedLocal unique text =
  UnqualifiedName
    NameVarId
    text
    noSourceSpan
    (Just (ResolutionOk (Resolved Nothing (IdentifierNamed text) ResolutionNamespaceTerm (EntityLocal (LocalId unique)))))
    Nothing

localVar :: UnqualifiedName -> Expr
localVar = EVar . qualifyName Nothing

patSynMatcherMatch :: Pattern -> [UnqualifiedName] -> Match
patSynMatcherMatch pat argBinders =
  Match
    { matchSourceSpan = noSourceSpan,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = map PVar [scrutinee, continue, failure],
      matchRhs =
        UnguardedRhs
          noSourceSpan
          []
          ( ECase
              Nothing
              (localVar scrutinee)
              [ CaseAlt noSourceSpan pat (UnguardedRhs noSourceSpan [] success Nothing),
                CaseAlt noSourceSpan PWildcard (UnguardedRhs noSourceSpan [] failed Nothing)
              ]
          )
          Nothing
    }
  where
    scrutinee = synthesizedLocal (-1) "$scrutinee"
    continue = synthesizedLocal (-2) "$continue"
    failure = synthesizedLocal (-3) "$failure"
    -- Both continuations take a unit where they have no argument of their
    -- own, because the result of a matcher is representation-polymorphic
    -- and a binder of that type has no fixed representation.
    success = foldl EApp (localVar continue) (if null argBinders then [unit] else map localVar argBinders)
    failed = EApp (localVar failure) unit
    unit = ETuple Nothing (syntaxName (displayIdentifier (IdentifierTuple Boxed 0))) Boxed []

-- | The checked pattern inside a checked matcher equation.
matcherPattern :: Match -> Maybe Pattern
matcherPattern match =
  case matchRhs match of
    UnguardedRhs _ _ expr _ -> go expr
    GuardedRhss {} -> Nothing
  where
    go expr =
      case expr of
        ESourceSpan _ inner -> go inner
        ETc _ inner -> go inner
        EParen inner -> go inner
        EPragma _ inner -> go inner
        ECase _ _ (alt : _) -> Just (caseAltPattern alt)
        _ -> Nothing

-- | The pattern of an implicitly bidirectional pattern synonym as an
-- expression.
patternToExpr :: Pattern -> Maybe Expr
patternToExpr pat
  | Just expr <- literalPatternToExpr pat = Just expr
  | Just expr <- negatedLiteralPatternToExpr pat = Just expr
patternToExpr pat =
  case pat of
    PSourceSpan ann inner -> ESourceSpan ann <$> patternToExpr inner
    PTc info inner -> patternTcExpr info <$> patternToExpr inner
    PVar name -> Just (localVar name)
    PTuple flavor items -> ETuple Nothing (tupleSyntaxName flavor (length items)) flavor <$> mapM (fmap Just . patternToExpr) items
    -- Under OverloadedLists, the list expression gets @fromListN@. The
    -- @toList@ of the match goes.
    PList match items ->
      EList Nothing (syntaxName (displayIdentifier IdentifierList)) (listMatchFromListN <$> match) <$> mapM patternToExpr items
    PCon name _ items -> foldl EApp (EVar name) <$> mapM patternToExpr items
    PBuiltinCon (BuiltinTuple flavor arity) _ items
      | length items == arity -> ETuple Nothing (tupleSyntaxName flavor arity) flavor <$> mapM (fmap Just . patternToExpr) items
    PInfix left name right -> EApp . EApp (EVar name) <$> patternToExpr left <*> patternToExpr right
    PUnboxedSum alt arity inner -> EUnboxedSum Nothing alt arity <$> patternToExpr inner
    -- A record pattern with a wildcard has no expression: the wildcard
    -- binds the names of the fields.
    PRecord name fields False -> (\fields' -> ERecordCon name fields' False) <$> mapM recordField fields
    PParen inner -> EParen <$> patternToExpr inner
    PStrict inner -> patternToExpr inner
    PTypeSig inner ty -> (`ETypeSig` ty) <$> patternToExpr inner
    _ -> Nothing
  where
    -- A punned field becomes a field with an explicit value, because the
    -- value of the field is the converted pattern.
    recordField field = (\value -> field {recordFieldValue = value, recordFieldPun = False}) <$> patternToExpr (recordFieldValue field)
    tupleSyntaxName flavor arity = syntaxName (displayIdentifier (IdentifierTuple flavor arity))

-- | The name of built-in list or tuple syntax in an expression that the
-- type checker makes. The type checker does not read its resolution, so the
-- name has none.
syntaxName :: Text -> Name
syntaxName text = Name Nothing NameConSym text noSourceSpan Nothing Nothing Nothing

-- | An annotated literal pattern as an expression.
--
-- The resolver gives a literal pattern the names of its match: the type
-- of the unconverted literal, the conversion that an overloaded literal
-- applies, and the @==@ that compares the result to the scrutinee. The
-- literal expression keeps the type and the conversion. The @==@ goes.
-- The annotations of the pattern and of the literal go outside.
literalPatternToExpr :: Pattern -> Maybe Expr
literalPatternToExpr = go []
  where
    go wrappers pattern' =
      case pattern' of
        PSourceSpan ann inner -> go (ESourceSpan ann : wrappers) inner
        PTc info inner -> go (patternTcExpr info : wrappers) inner
        PLit match literal ->
          let (literalWrappers, bare) = peelLiteralAnns literal
           in wrapAll (wrappers <> literalWrappers) <$> literalMatchExpr match bare
        _ -> Nothing

-- | An annotated negated literal pattern as an expression.
--
-- A negated literal pattern has the same names as a literal one, and one
-- more: the @negate@ it applies to the converted literal. An expression
-- applies that @negate@ to the converted literal, as the resolver writes
-- for @-1@. The @==@ goes.
negatedLiteralPatternToExpr :: Pattern -> Maybe Expr
negatedLiteralPatternToExpr = go []
  where
    go wrappers pattern' =
      case pattern' of
        PSourceSpan ann inner -> go (ESourceSpan ann : wrappers) inner
        PTc info inner -> go (patternTcExpr info : wrappers) inner
        PNegLit match literal -> do
          let (literalWrappers, bare) = peelLiteralAnns literal
          converted <- wrapAll (wrappers <> literalWrappers) <$> literalMatchExpr match bare
          -- Only an overloaded literal has a negate. Without one, the name
          -- has no resolution, as a negation without a resolved negate.
          let negation = case match of
                LiteralMatchOverloaded overloaded -> overloadedLiteralNegate overloaded
                _ -> Nothing
          pure (ENegate Nothing (fromMaybe (Name Nothing NameVarId "negate" noSourceSpan Nothing Nothing Nothing) negation) converted)
        _ -> Nothing

-- | The information of a pattern wrapper as an expression wrapper. Only
-- a cast stays. The type checker checks the expression again, and that
-- check gives the expression its types.
patternTcExpr :: PatternTc -> Expr -> Expr
patternTcExpr item =
  case item of
    PatternType _ -> id
    PatternCast cast -> ETc (ExprCast cast)
    PatternInstantiation -> id

-- | Apply wrappers to an expression, the first wrapper innermost.
wrapAll :: [Expr -> Expr] -> Expr -> Expr
wrapAll wrappers expr = foldl (\inner wrap -> wrap inner) expr wrappers

-- | The wrappers of a literal as expression wrappers, outermost last, and
-- the literal itself.
peelLiteralAnns :: Literal -> ([Expr -> Expr], Literal)
peelLiteralAnns literal =
  case literal of
    LitSourceSpan ann inner -> let (wrappers, bare) = peelLiteralAnns inner in (wrappers <> [ESourceSpan ann], bare)
    LitTc _ inner -> peelLiteralAnns inner
    _ -> ([], literal)

-- | A bare literal of a literal pattern as an expression, with the names of
-- its match that the expression uses. The result is 'Nothing' when the
-- match does not have the names that the expression needs.
literalMatchExpr :: LiteralMatch -> Literal -> Maybe Expr
literalMatchExpr match literal =
  case literal of
    LitSourceSpan ann inner -> ESourceSpan ann <$> literalMatchExpr match inner
    LitTc _ inner -> literalMatchExpr match inner
    LitInt value numericType source -> (\syntax -> EInt Nothing syntax value numericType source) <$> numericSyntax
    LitFloat value floatType source -> (\syntax -> EFloat Nothing syntax value floatType source) <$> numericSyntax
    LitChar value source -> Just (EChar Nothing value source)
    LitCharHash value source -> (\typeName -> ECharHash Nothing typeName value source) <$> primitiveType
    LitString value source ->
      case match of
        LiteralMatchOverloaded overloaded -> Just (EString Nothing (Just (overloadedLiteralConversion overloaded)) value source)
        _ -> Just (EString Nothing Nothing value source)
    LitStringHash value source -> (\typeName -> EStringHash Nothing typeName value source) <$> primitiveType
  where
    numericSyntax =
      case match of
        LiteralMatchFixed -> Nothing
        LiteralMatchPrimitive typeName -> Just (LiteralSyntaxPrimitive typeName)
        LiteralMatchOverloaded overloaded ->
          Just (LiteralSyntaxOverloaded (overloadedLiteralType overloaded) (overloadedLiteralConversion overloaded))
    primitiveType =
      case match of
        LiteralMatchPrimitive typeName -> Just typeName
        _ -> Nothing

replacePatSynDecl :: PatSynDecl -> Decl -> Decl
replacePatSynDecl patSyn decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replacePatSynDecl patSyn inner)
    DeclTc ann inner -> DeclTc ann (replacePatSynDecl patSyn inner)
    DeclError ann inner -> DeclError ann (replacePatSynDecl patSyn inner)
    DeclPatSyn {} -> DeclPatSyn patSyn
    _ -> decl
