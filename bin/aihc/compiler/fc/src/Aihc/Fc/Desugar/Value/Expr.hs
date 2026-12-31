{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}

-- | The conversion of expressions, statements, commands and matches. These
-- forms contain each other, thus one module has all of them.
module Aihc.Fc.Desugar.Value.Expr
  ( patternSelector,
    desugarMatches,
    desugarExpr,
    desugarBindingPattern,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (Dictionary (..), RuntimeErrorFunctions (..), ValueM, ValueState (..), boxedCharConstructor, checkedRuntimeRep, convertCheckedType, convertCheckedTypeArguments, convertRuntimeRep, convertTypeBinders, failValue, freshArgument, freshBinder, freshBinderFromType, freshUnique, joinSourceLocations, liftEither, lookupLocal, nameTermKey, newtypeConstructorOf, patSynOf, peelConstraints, peelForAlls, peelFunctions, primitiveName, renderSpan, requiredBinderKey, spanSourceLocation, tupleConstructorText, valueKinds, withLocals, withTypeVariables)
import Aihc.Fc.Desugar.Value.Evidence (constructorSubstitution, convertNewtypeAxiomArguments, desugarEvidence, desugarStringValue, familyAxiomArguments, familyAxiomName, familyInstanceArguments, familyRepresentationAxiomName, freshDictionaryBinder, nameCastProof, repIsStored, runtimeErrorCall, withAlternativeScope, withCoercion, withDictionaryScope)
import Aihc.Fc.Desugar.Value.Reference (desugarResolvedOccurrence, desugarTermReference, foreignConstructorField, seqTermArgumentTypes)
import Aihc.Fc.Desugar.Value.Literal (desugarOverloadedInteger, desugarOverloadedString, desugarRationalLiteral, desugarString, negatableIntegerLiteral, negateFoldsIntoLiteral, primitiveFloatLiteral, stringLiteralCharacters, syntaxResolved)
import Aihc.Fc.Desugar.Value.Constructor (barePatternBinder, freshPatternBinder, prepareRebuiltFields)
import Aihc.Fc.Desugar.Value.Pattern (MatchLocals (..), MatchWork, OverloadedLiteral (..), annotatePattern, binderEntry, castPatternScrutinee, constructorResultType, desugarNPlusKPattern, desugarOverloadedLiteralPatternTest, desugarPatSynCall, firstFamilyPattern, flattenChildren, matchBinderLocals, nameAnnotation, numericRepresentation, overloadedListView, overloadedPatternValue, patternAnnotation, patternBelowScrutineeCast, patternBinderAnnotations, patternBinderSchemes, patternBinderSpecs, patternChildren, patternConstructor, patternConstructorSourceName, patternDataCon, patternFieldTypes, patternGivenPredicates, patternInfoType, patternIsDefault, patternIsIrrefutable, patternKey, patternMatchBindings, patternScrutineeCast, patternType, patternTypeVariables, peelPattern, requiredPatternMethodResultType, requiredPatternType, specializeFlattened, typePattern)
import Aihc.Fc.Desugar.Value.Occurrence (applyWrapper, desugarCastMethod, desugarFieldSelection, desugarGetFieldProjection, desugarInfixOperator, desugarVariable, familyConstructorData, requiredSyntaxAnnotation, sectionArgumentType)
import Aihc.Fc.Desugar.Value.Coverage (binaryTicks, expressionBox, patternBindingSpan, rhsSourceSpan, withExprMatchContext, withExprSpan, withFunctionMatchContext, withMatchContext, withTick)
import Aihc.Fc.Desugar.Value.Match (allRowsFlatten, emptyMatch, extendMatchWork, hasFixedRuntimeRep, isAtom, mergeRows, scrutineeRefinement, shareExpr, shareFailure, specializeMatchWork, takeMatchFallback, withMatchLocals)
import Aihc.Fc.Desugar.Value.Group (CmdVariable, LocalBindingComponent (..), LocalValueGroup (..), PatternForce (..), PatternSelector (..), ValueGroup (..), cmdBranchKey, cmdBranchPrefix, exprType, groupKey, groupLocalValues, groupName, groupType, localBindingComponents, localDeclSpecs, patternHasInstantiation, patternInstantiationAnnotation, requiredExprType)
import Aihc.Fc.Desugar.Value.Arrow (ArrowEnv (..), arrowMethod, arrowPairMatch, arrowPairType, cmdChecked, cmdChoice, cmdEnvironmentType, cmdFunction, cmdVariables, recTupleConstructor, recTupleSelections, recTupleValue, withCmdEnvironment)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Prim.Wiring (unboxedSumDataConName)
import Aihc.Resolve (Entity (..), Identifier (..), PackageId (..), RecKnotVariables (..), ResolutionNamespace (..), Resolved (..), packageIdText, spanLocation)
import Aihc.Resolve.Location qualified as Source
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), PatSynInfo (..), applySubstRep, repLeaves)
import Aihc.Tc.Annotations
  ( TcAbstraction (..),
    TcAnnotated (..),
    TcAnnotation (..),
    TcCastAnnotation (..),
    TcMatchArityCast (..),
    TcOccurrence (..),
    TcRecStmt (..),
    TcWrapped (..),
  )
import Aihc.Fc.Coverage (CondBox (..), tickPrimitive)
import Aihc.Tc.Bindings (compStmtBinderNames, recStmtBinderNames)
import Aihc.Tc.Evidence qualified as Ev
import Aihc.Tc.Match (matchTypes)
import Aihc.Parser.Syntax (floatValueToRational, noSourceSpan)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (Pred (..), TcModuleIdentity (..), TcType (..), TyCon, TyVarId, Unique (..), addrRep, applySubst, intRep, mkTyConWithOrigin, tvUnique, tyConModuleName, tyConName, tyConPackageId, wordRep)
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, mapAndUnzipM, unless, when, zipWithM)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.ByteString qualified as BS
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data LocalAllocation
  = LocalNamedAllocation !Entity !Binder !TcType !ValueGroup !(Maybe TcAnnotation)
  | LocalPatternAllocation !Syn.Pattern !(Syn.Rhs Syn.Expr) !Binder !TcType ![(Entity, Binder, TcType)] !PatternForce
  | LocalImplicitParamAllocation !Text !(Syn.Rhs Syn.Expr) !Binder !TcType

-- | The pattern synonym that a constructor pattern uses, with the checked
-- annotation of the use.
patternPatSyn :: Syn.Pattern -> ValueM (Maybe (PatSynInfo, TcAnnotation))
patternPatSyn pattern' = do
  facts <- gets vsFacts
  pure $ do
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    info <- patSynOf key facts
    annotation <- constructorPatternAnnotation pattern'
    pure (info, annotation)

-- | The annotation nearest to the constructor of a pattern. The type
-- checker puts the annotation of the use, with its type arguments, on the
-- constructor pattern. An outer annotation, as the one on a lambda
-- argument, has only the type of the pattern.
constructorPatternAnnotation :: Syn.Pattern -> Maybe TcAnnotation
constructorPatternAnnotation pattern' =
  case pattern' of
    Syn.PTc info inner -> constructorPatternAnnotation inner <|> patternInfoType info
    Syn.PSourceSpan _ inner -> constructorPatternAnnotation inner
    Syn.PParen inner -> constructorPatternAnnotation inner
    Syn.PStrict inner -> constructorPatternAnnotation inner
    Syn.PIrrefutable inner -> constructorPatternAnnotation inner
    Syn.PAs _ inner -> constructorPatternAnnotation inner
    Syn.PTypeSig inner _ -> constructorPatternAnnotation inner
    _ -> Nothing

firstPatternPatSyn :: Syn.Match -> ValueM (Maybe (PatSynInfo, TcAnnotation))
firstPatternPatSyn match =
  case Syn.matchPats match of
    pattern' : _ -> patternPatSyn pattern'
    [] -> pure Nothing

-- | The absurd expression that reports a failed match on one binder.
emptyCaseFailure :: TcType -> Binder -> ValueM Expr
emptyCaseFailure resultType binder = do
  resultType' <- convertCheckedType resultType
  pure (ExAbsurd (ExVar (binderName binder)) resultType')

-- | Compile a row whose first pattern uses a pattern synonym. The matcher
-- gets the argument, a continuation over the fields, and the failure. The
-- fields become new match columns.
desugarPatSynPattern :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> MatchWork -> [MatchWork] -> PatSynInfo -> TcAnnotation -> ValueM Expr
desugarPatSynPattern resultType fallback argument arguments argumentTypes (match, locals) rest info annotation = do
  (ty, restTypes) <- requiredArgumentTypes argumentTypes
  pattern' <-
    case Syn.matchPats match of
      pattern' : _ -> pure pattern'
      [] -> failValue "pattern synonym row has no pattern"
  failure <-
    if null rest
      then maybe (emptyCaseFailure resultType argument) pure fallback
      else desugarMatchArguments resultType fallback (argument : arguments) argumentTypes rest
  shareFailure resultType (Just failure) $ \shared -> do
    failureExpression <- maybe (emptyCaseFailure resultType argument) pure shared
    extra <- patternMatchBindings pattern' argument ty
    let match' = match {Syn.matchPats = patternChildren pattern' <> drop 1 (Syn.matchPats match)}
    desugarPatSynCall info annotation resultType argument pattern' failureExpression $ \fields fieldTypes ->
      desugarMatchArguments resultType (Just failureExpression) (fields <> arguments) (fieldTypes <> restTypes) [(match', locals <> matchBinderLocals extra)]

-- | Match one binder against a pattern synonym pattern with a success
-- continuation.
desugarPatSynWithFailure :: TcType -> Binder -> Syn.Pattern -> PatSynInfo -> TcAnnotation -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarPatSynWithFailure resultType binder pattern' info annotation success failure = do
  failure' <- maybe (emptyCaseFailure resultType binder) pure failure
  shareFailure resultType (Just failure') $ \shared -> do
    failureExpression <- maybe (emptyCaseFailure resultType binder) pure shared
    desugarPatSynCall info annotation resultType binder pattern' failureExpression $ \fields fieldTypes ->
      desugarDoChildPatterns resultType (zip3 fields fieldTypes (patternChildren pattern')) success (Just failureExpression)

patternSelector :: Maybe Syn.SourceSpan -> Syn.Pattern -> [TyVarId] -> TcType -> (Entity, Text, TcType) -> ValueM PatternSelector
patternSelector span' pattern' rhsTyVars rhsBodyType (key, name, ty) = do
  (tyVars, typeArgs) <- patternBinderInstantiation
  selectBinders <- convertTypeBinders rhsTyVars
  (argumentBinder, selectBody) <- withTypeVariables rhsTyVars $ do
    argumentBinder <- freshBinder "_pat_rhs" rhsBodyType
    body <- desugarBindingPattern span' ty argumentBinder rhsBodyType pattern' selectedBinder
    pure (argumentBinder, body)
  typeBinders <- convertTypeBinders tyVars
  -- A type argument can be @Any@, whose kind only the variable that it
  -- instantiates gives.
  convertedArgs <- withTypeVariables tyVars (convertCheckedTypeArguments (foldr TcForAllTy rhsBodyType rhsTyVars) typeArgs)
  let instantiate expression = foldl ExTyApp expression convertedArgs
  pure
    PatternSelector
      { selectorType = foldr TcForAllTy (TcFunTy rhsBodyType ty) rhsTyVars,
        selectorExpr = foldr ExTyLam (ExLam argumentBinder selectBody) selectBinders,
        selectorBinderType = foldr TcForAllTy ty tyVars,
        selectorUse = \select rhs -> foldr ExTyLam (ExApp (instantiate select) (instantiate rhs)) typeBinders
      }
  where
    selectedBinder = do
      (field, _) <- lookupLocal key name
      pure (ExVar (binderName field))

    -- The type variables the binder abstracts, and the type arguments that
    -- instantiate the right-hand side for it.
    patternBinderInstantiation =
      case [annotation | (binderName', annotation) <- patternBinderAnnotations pattern', binderName' == name] of
        annotation : _
          | length (tcAnnTypeArgs annotation) == length rhsTyVars ->
              pure (tcAnnTypeBinders annotation, tcAnnTypeArgs annotation)
        _ -> failValue ("pattern binding selector " <> T.unpack name <> " does not have checked type arguments")

-- | Desugar function equations. No equation is a lambda-case with no
-- alternative, @\\case {}@: a function of one argument that matches it with
-- an empty case.
desugarMatches :: TcType -> [Syn.Match] -> ValueM Expr
desugarMatches ty matches = do
  let (typeVariables, afterForAlls) = peelForAlls ty
      (predicates, bodyType) = peelConstraints afterForAlls
      argumentCount = maybe 1 (length . Syn.matchPats) (listToMaybe matches)
      (shownTypes, shownResult) = peelFunctions argumentCount bodyType
      -- The equations can bind more arguments than the checked type shows.
      -- The type checker then gives the arrow type of the other arguments
      -- and the proof that it is equal to the result that the type shows.
      arityCast =
        listToMaybe
          [ cast
          | length shownTypes < argumentCount,
            first <- take 1 matches,
            Just cast <- [Syn.matchArityCast first]
          ]
      (hiddenTypes, resultType, hiddenProof) =
        case arityCast of
          Just (TcMatchArityCast proof arrow) ->
            let (types, result) = peelFunctions (argumentCount - length shownTypes) arrow
             in (types, result, proof)
          Nothing -> ([], shownResult, Nothing)
      argumentTypes = shownTypes <> hiddenTypes
  typeBinders <- convertTypeBinders typeVariables
  (dictionaries, body) <-
    withTypeVariables typeVariables $ do
      dictionaries <- mapM freshDictionaryBinder predicates
      arguments <- zipWithM freshArgument [0 :: Int ..] argumentTypes
      matched <-
        withDictionaryScope (zipWith Dictionary predicates dictionaries) $
          case (matches, arguments) of
            ([], [argument]) -> emptyCaseFailure resultType argument
            ([], _) -> failValue "lambda-case with no alternative does not have a function type"
            _ -> do
              fallback <- takeMatchFallback resultType
              desugarMatchArguments resultType fallback arguments argumentTypes (map emptyMatchWork matches)
      -- The dictionary scope stays below each argument lambda, so the
      -- function keeps its arity.
      let (shownArguments, hiddenArguments) = splitAt (length shownTypes) arguments
          hiddenFunction = foldr ExLam matched hiddenArguments
      casted <- case hiddenProof of
        -- The proof can be a dictionary of the function, as the @cat ~
        -- (->)@ of @f :: (cat ~ (->)) => cat () Int@.
        Just proof -> withDictionaryScope (zipWith Dictionary predicates dictionaries) (withCoercion proof (pure . ExCast hiddenFunction))
        Nothing -> pure hiddenFunction
      pure (dictionaries, foldr ExLam casted shownArguments)
  pure (foldr ExTyLam (foldr ExLam body dictionaries) typeBinders)

-- | Compile match rows against argument binders. The fallback expression,
-- when given, runs when no row matches. Without a fallback, an empty case
-- reports the failure.
desugarMatchArguments :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarMatchArguments resultType fallback binders argumentTypes works = withJoinArgument (zip binders argumentTypes) $ do
  -- A lazy pattern never fails, so it must not reach the match compiler.
  -- Expand it first: its variables become selector thunks and the column
  -- itself becomes a wildcard.
  expanded <- mapM (expandLazyPatterns binders argumentTypes) works
  desugarMatchColumns resultType fallback binders argumentTypes expanded

-- | Whether a type quantifies type variables or has a context at the top.
isSigmaType :: TcType -> Bool
isSigmaType ty = case ty of
  TcForAllTy {} -> True
  TcQualTy {} -> True
  _ -> False

desugarMatchColumns :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarMatchColumns resultType fallback [] _ ((match, locals) : rest) = do
  failure <- matchFailure resultType fallback [] [] (Syn.matchRhs match) rest
  withMatchLocals locals (desugarRhsWithFailure resultType failure (Syn.matchRhs match))
desugarMatchColumns _ fallback [] _ [] = maybe (failValue "pattern match has no result") pure fallback
desugarMatchColumns resultType fallback binders@(argument : arguments) argumentTypes works
  | argumentType : restTypes <- argumentTypes,
    isSigmaType argumentType,
    representative : _ <- [pattern' | (match, _) <- works, pattern' : _ <- [Syn.matchPats match], patternHasInstantiation pattern'],
    Just annotation <- patternInstantiationAnnotation representative = do
      -- The type checker instantiated the scrutinee type for the match.
      types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
      evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
      let body = tcAnnType annotation
      field <- freshBinder "$pattern_value" body
      let applied = foldl ExApp (foldl ExTyApp (ExVar (binderName argument)) types) evidence
      -- The instantiated column matches the patterns under the
      -- instantiation. An annotation outside it has the polytype.
      result <- desugarMatchArguments resultType fallback (field : arguments) (body : restTypes) (map instantiatedMatchWork works)
      pure (ExLet (Bind field applied) result)
  -- Each existential pattern has its own type variables and dictionaries.
  -- Keep repeated constructors separate when they bind existential type variables.
  | first : rest@(_ : _) <- works,
    let existentialKeys = [patternKey pattern' | (match, _) <- works, pattern' : _ <- [Syn.matchPats match], not (null (patternTypeVariables pattern'))],
    length existentialKeys /= length (orderedUnique existentialKeys) = do
      failure <- desugarMatchArguments resultType fallback binders argumentTypes rest
      shareFailure resultType (Just failure) $ \shared ->
        desugarMatchArguments resultType shared binders argumentTypes [first]
  | any (firstPatternIsOverloadedLiteral . fst) works =
      desugarOverloadedLiteralMatches resultType fallback binders argumentTypes works
  | (first, firstLocals) : rest <- works,
    let firstPatterns = Syn.matchPats first,
    length firstPatterns == length binders,
    all patternIsIrrefutable firstPatterns = do
      extra <- matchArgumentBindings binders argumentTypes first
      failure <- matchFailure resultType fallback binders argumentTypes (Syn.matchRhs first) rest
      withMatchLocals (firstLocals <> matchBinderLocals extra) (desugarRhsWithFailure resultType failure (Syn.matchRhs first))
  | all (maybe False patternIsIrrefutable . listToMaybe . Syn.matchPats . fst) works = do
      (ty, restTypes) <- requiredArgumentTypes argumentTypes
      nextWorks <- mapM (extendMatchWork argument ty) works
      desugarMatchArguments resultType fallback arguments restTypes (map dropMatchWorkPattern nextWorks)
  | (prefix, viewWork : viewRest) <- break (firstPatternIsView . fst) works =
      if null prefix
        then desugarViewPattern resultType fallback argument arguments argumentTypes viewWork viewRest
        else do
          failure <- desugarMatchArguments resultType fallback binders argumentTypes (viewWork : viewRest)
          shareFailure resultType (Just failure) $ \shared ->
            desugarMatchArguments resultType shared binders argumentTypes prefix
  | otherwise = do
      patSynRows <- mapM (firstPatternPatSyn . fst) works
      case break (isJust . snd) (zip works patSynRows) of
        ([], (synWork, Just (info, annotation)) : synRest) ->
          desugarPatSynPattern resultType fallback argument arguments argumentTypes synWork (map fst synRest) info annotation
        (prefix, _ : _) -> do
          failure <- desugarMatchArguments resultType fallback binders argumentTypes (drop (length prefix) works)
          shareFailure resultType (Just failure) $ \shared ->
            desugarMatchArguments resultType shared binders argumentTypes (map fst prefix)
        _ -> do
          maybeFamily <- firstFamilyPattern (map fst works)
          maybeNewtype <- firstNewtypePattern (map fst works)
          case (maybeFamily, maybeNewtype) of
            (Just (pattern', info), _) -> desugarFamilyPatterns resultType fallback argument arguments argumentTypes works pattern' info
            (_, Just (pattern', dataType)) -> desugarNewtypePatterns resultType fallback argument arguments argumentTypes works pattern' dataType
            _
              -- Rows whose first pattern matches anything, after the last
              -- constructor row, are the failure of the constructor rows.
              -- When a constructor row can fail after its constructor
              -- matches, every alternative at every depth of the match
              -- would compile them again: a function of string literal
              -- equations and a final variable equation copied that
              -- equation once for each character of each literal. Compile
              -- them once and share them. Otherwise they occur once, in the
              -- default alternative, where they can use the case binder.
              | (constructorWorks@(_ : _), defaultWorks@(_ : _)) <- splitTrailingDefaults works,
                any rowCanFailAfterConstructor constructorWorks -> do
                  failure <- desugarMatchArguments resultType fallback binders argumentTypes defaultWorks
                  shareFailure resultType (Just failure) $ \shared ->
                    desugarDataPatterns resultType shared argument arguments argumentTypes constructorWorks
              | otherwise -> desugarDataPatterns resultType fallback argument arguments argumentTypes works

-- | Whether a row can still fail after its first constructor matches.
rowCanFailAfterConstructor :: MatchWork -> Bool
rowCanFailAfterConstructor (match, _) =
  case Syn.matchPats match of
    first : rest -> not (all patternIsIrrefutable (patternChildren first <> rest))
    [] -> False

-- | The rows before and after the last row whose first pattern is not a
-- default pattern.
splitTrailingDefaults :: [MatchWork] -> ([MatchWork], [MatchWork])
splitTrailingDefaults works =
  let (defaultsReversed, restReversed) = span (firstPatternIsDefault . fst) (reverse works)
   in (reverse restReversed, reverse defaultsReversed)

-- | Compile a row whose first pattern is a view pattern. The view function
-- is applied to the argument and the result is matched against the inner
-- pattern. The later rows are the failure of the inner match.
desugarViewPattern :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> MatchWork -> [MatchWork] -> ValueM Expr
desugarViewPattern resultType fallback argument arguments argumentTypes (match, locals) rest = do
  (ty, restTypes) <- requiredArgumentTypes argumentTypes
  (viewPattern, viewFunction, inner) <-
    case Syn.matchPats match of
      pattern' : _
        | Just (function, inner) <- patternView pattern' -> pure (pattern', function, inner)
      _ -> failValue "view pattern row does not start with a view pattern"
  failure <-
    if null rest
      then pure fallback
      else Just <$> desugarMatchArguments resultType fallback (argument : arguments) argumentTypes rest
  -- The view function sees the variables that the columns to its left
  -- bind, which the row has collected. Its type does too: a view function
  -- that is only such a variable, as @f@ in @g f (f -> x)@, has the type of
  -- that local. An as-pattern around the view pattern binds the argument,
  -- and the view function sees that alias too.
  extra <- patternMatchBindings viewPattern argument ty
  (applied, innerType) <-
    withLocals (matchLocalBinders (locals <> matchBinderLocals extra)) $
      desugarViewApplication viewFunction argument
  viewBinder <- freshPatternBinder inner innerType
  let match' = match {Syn.matchPats = inner : drop 1 (Syn.matchPats match)}
  body <-
    shareFailure resultType failure $ \shared ->
      desugarMatchArguments resultType shared (viewBinder : arguments) (innerType : restTypes) [(match', locals <> matchBinderLocals extra)]
  pure (ExLet (Bind viewBinder applied) body)

-- | Apply a checked view function to its argument, and give the type of
-- the result. The type checker can quantify the result of the view over
-- the type variables that only the result mentions. Then the view
-- function has a type abstraction, and the application goes under it:
-- @/\a. unF \@a x@ has the type @forall a. a -> a@.
desugarViewApplication :: Syn.Expr -> Binder -> ValueM (Expr, TcType)
desugarViewApplication viewFunction argument =
  case viewFunction of
    Syn.ETc (Syn.ExprAbs abstraction) inner
      | variables@(_ : _) <- tcAbsTypeBinders abstraction,
        null (tcAbsEvidenceBinders abstraction) -> do
          (function, result) <-
            withTypeVariables variables $
              (,) <$> desugarExpr inner <*> viewPatternResultType inner
          typeBinders <- convertTypeBinders variables
          pure (foldr ExTyLam (ExApp function (ExVar (binderName argument))) typeBinders, foldr TcForAllTy result variables)
    _ -> do
      function <- desugarExpr viewFunction
      result <- viewPatternResultType viewFunction
      pure (ExApp function (ExVar (binderName argument)), result)

-- | Read the result type of the checked view function.
viewPatternResultType :: Syn.Expr -> ValueM TcType
viewPatternResultType expression = do
  ty <- requiredExprType expression
  case ty of
    TcFunTy _ result -> pure result
    _ -> failValue "view pattern has no checked function type"

-- | Run an action with a join argument. The first argument with a fixed
-- representation becomes the join argument, unless an enclosing match
-- already gave one. An enclosing argument is in scope here too.
withJoinArgument :: [(Binder, TcType)] -> ValueM a -> ValueM a
withJoinArgument candidates action = do
  previous <- gets vsJoinArgument
  case previous of
    Just _ -> action
    Nothing -> do
      fixed <- filterM (hasFixedRuntimeRep . snd) candidates
      case fixed of
        [] -> action
        argument : _ -> do
          modify' (\state -> state {vsJoinArgument = Just argument})
          result <- action
          modify' (\state -> state {vsJoinArgument = previous})
          pure result

patternView :: Syn.Pattern -> Maybe (Syn.Expr, Syn.Pattern)
patternView pattern' =
  case peelPattern pattern' of
    Syn.PView function inner -> Just (function, inner)
    _ -> Nothing

firstPatternIsView :: Syn.Match -> Bool
firstPatternIsView match =
  case Syn.matchPats match of
    pattern' : _ -> isJust (patternView pattern')
    [] -> False

emptyMatchWork :: Syn.Match -> MatchWork
emptyMatchWork match = (match, mempty)

-- | Replace the lazy patterns of a row with wildcards and bind their
-- variables to selector thunks. A lazy pattern matches without forcing its
-- argument, so each of its variables instead forces the argument on its own
-- first use, exactly as a lazy @let@ pattern binding does.
expandLazyPatterns :: [Binder] -> [TcType] -> MatchWork -> ValueM MatchWork
expandLazyPatterns binders types (match, locals) = do
  let patterns = Syn.matchPats match
  expansions <- mapM expandColumn (zip3 binders types patterns)
  let expanded = map fst expansions <> drop (length expansions) patterns
  pure (match {Syn.matchPats = expanded}, locals <> mconcat (map snd expansions))
  where
    expandColumn (binder, ty, pattern') = expandLazyPattern binder ty pattern'

expandLazyPattern :: Binder -> TcType -> Syn.Pattern -> ValueM (Syn.Pattern, MatchLocals)
expandLazyPattern binder ty pattern' =
  case pattern' of
    Syn.PSourceSpan annotation inner -> rebuild (Syn.PSourceSpan annotation) inner
    Syn.PTc annotation inner -> rebuild (Syn.PTc annotation) inner
    Syn.PParen inner -> rebuild Syn.PParen inner
    Syn.PStrict inner -> rebuild Syn.PStrict inner
    Syn.PTypeSig inner signature -> rebuild (`Syn.PTypeSig` signature) inner
    Syn.PAs name inner -> rebuild (Syn.PAs name) inner
    Syn.PIrrefutable inner -> (Syn.PWildcard,) <$> lazyPatternSelectors binder ty inner
    _ -> pure (pattern', mempty)
  where
    rebuild wrap inner = do
      (expanded, selectors) <- expandLazyPattern binder ty inner
      pure (wrap expanded, selectors)

-- | One selector thunk per variable of a lazy pattern. Forcing a selector
-- matches the pattern against the argument and returns that variable.
lazyPatternSelectors :: Binder -> TcType -> Syn.Pattern -> ValueM MatchLocals
lazyPatternSelectors binder ty pattern' = do
  specs <- patternBinderSpecs pattern'
  mconcat <$> mapM selector specs
  where
    selector (key, name, variableType) = do
      variable <- freshBinder name variableType
      let body = desugarDoPattern variableType binder ty pattern' $ do
            (field, _) <- lookupLocal key name
            pure (ExVar (binderName field))
      pure (MatchLocals [(key, (variable, variableType))] [Bind variable <$> body])

dropMatchWorkPattern :: MatchWork -> MatchWork
dropMatchWorkPattern (match, locals) = (dropFirstPattern match, locals)

desugarOverloadedLiteralMatches :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarOverloadedLiteralMatches resultType fallback arguments argumentTypes works =
  case works of
    [] -> maybe (overloadedPatternFailure resultType arguments) pure fallback
    work : rest -> do
      failure <- desugarOverloadedLiteralMatches resultType fallback arguments argumentTypes rest
      -- A row with several literal patterns tests each one in turn, and each
      -- test names the failure. Bind the failure once so that the later rows
      -- are not copied into every test.
      shareExpr resultType failure $ \shared ->
        desugarOverloadedLiteralMatch resultType arguments argumentTypes work shared

desugarOverloadedLiteralMatch :: TcType -> [Binder] -> [TcType] -> MatchWork -> Expr -> ValueM Expr
desugarOverloadedLiteralMatch resultType arguments argumentTypes (match, locals) failure =
  compile locals (zip3 arguments argumentTypes (Syn.matchPats match))
  where
    compile current [] = withMatchLocals current (desugarRhsWithFailure resultType (Just failure) (Syn.matchRhs match))
    compile current ((argument, ty, pattern') : rest)
      | patternIsIrrefutable pattern' = do
          extra <- patternMatchBindings pattern' argument ty
          compile (current <> matchBinderLocals extra) rest
      | Just name <- nPlusKPatternBinder pattern' =
          desugarNPlusKPattern resultType argument ty name pattern' failure $ \entries ->
            compile (current <> matchBinderLocals entries) rest
      | isOverloadedLiteralPattern pattern' = do
          test <- desugarOverloadedLiteralPatternTest (ExVar (binderName argument)) pattern'
          testBinder <- literalTestBinder "_case_guard" pattern'
          resultType' <- convertCheckedType resultType
          trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
          falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
          extra <- patternMatchBindings pattern' argument ty
          success <- compile (current <> matchBinderLocals extra) rest
          pure
            ( caseFromList
                test
                (Just testBinder)
                resultType'
                [ Alt (AltData trueName) [] [] success,
                  Alt (AltData falseName) [] [] failure
                ]
            )
      | otherwise =
          let remainingBinders = argument : [binder | (binder, _, _) <- rest]
              remainingTypes = ty : [remainingType | (_, remainingType, _) <- rest]
              remainingMatch = match {Syn.matchPats = pattern' : [remainingPattern | (_, _, remainingPattern) <- rest]}
           in desugarMatchArguments resultType (Just failure) remainingBinders remainingTypes [(remainingMatch, current)]

requiredArgumentTypes :: [TcType] -> ValueM (TcType, [TcType])
requiredArgumentTypes types =
  case types of
    ty : rest -> pure (ty, rest)
    [] -> failValue "pattern match does not have a checked argument type"

firstPatternIsOverloadedLiteral :: Syn.Match -> Bool
firstPatternIsOverloadedLiteral match =
  case Syn.matchPats match of
    pattern' : _ -> isOverloadedLiteralPattern pattern' || isJust (nPlusKPatternBinder pattern')
    [] -> False

-- | The variable of an n+k pattern under the wrappers of the pattern.
--
-- The match of @n+k@ against @v@ is the test @v >= fromInteger k@, and then
-- @n@ binds to @v - fromInteger k@. The type checker gave each method its
-- checked occurrence.
nPlusKPatternBinder :: Syn.Pattern -> Maybe Syn.UnqualifiedName
nPlusKPatternBinder pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> nPlusKPatternBinder inner
    Syn.PTc _ inner -> nPlusKPatternBinder inner
    Syn.PParen inner -> nPlusKPatternBinder inner
    Syn.PStrict inner -> nPlusKPatternBinder inner
    Syn.PAs _ inner -> nPlusKPatternBinder inner
    Syn.PTypeSig inner _ -> nPlusKPatternBinder inner
    Syn.PNPlusK _ name _ -> Just name
    _ -> Nothing

overloadedPatternFailure :: TcType -> [Binder] -> ValueM Expr
overloadedPatternFailure resultType arguments = do
  resultType' <- convertCheckedType resultType
  case arguments of
    argument : _ -> do
      pure (ExAbsurd (ExVar (binderName argument)) resultType')
    [] -> failValue "overloaded literal match has no argument"

-- | The binder of the result of a literal test. An overloaded literal
-- compares with the equality method of its type, and a plain string literal
-- compares with @eqString@, which gives a @Bool@.
literalTestBinder :: Text -> Syn.Pattern -> ValueM Binder
literalTestBinder hint pattern' =
  case overloadedPatternValue pattern' of
    Just (PlainString _, _) -> do
      boolName <- primitiveName "GHC.Types" "Bool" SortTypeConstructor
      freshBinderFromType hint (TyCon boolName)
    _ -> freshBinder hint =<< requiredPatternMethodResultType "==" pattern'

isOverloadedLiteralPattern :: Syn.Pattern -> Bool
isOverloadedLiteralPattern = isJust . overloadedPatternValue

desugarDataPatterns :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarDataPatterns resultType fallback argument arguments argumentTypes works = do
  (scrutineeType, _) <- requiredArgumentTypes argumentTypes
  case listToMaybe [cast | (match, _) <- works, pattern' : _ <- [Syn.matchPats match], Just cast <- [patternScrutineeCast pattern']] of
    Just (target, proof) -> withCoercion proof (matchRefined target)
    Nothing -> do
      refinement <- scrutineeRefinement scrutineeType
      case refinement of
        Nothing -> do
          caseBinder <- freshBinderFromType "_scrut" (binderType argument)
          desugarScrutineePatterns resultType fallback (ExVar (binderName argument)) caseBinder caseBinder arguments argumentTypes works
        Just (refinedType, coercion) -> matchRefined refinedType coercion
  where
    matchRefined refinedType coercion = do
      caseBinder <- freshBinder "_scrut" refinedType
      desugarScrutineePatterns resultType fallback (ExCast (ExVar (binderName argument)) coercion) caseBinder argument arguments argumentTypes works

-- | Match a scrutinee expression against constructor patterns. The root
-- binder gets the variable bindings of the first pattern. It has the checked
-- scrutinee type. The case binder has the type of the scrutinee expression.
desugarScrutineePatterns :: TcType -> Maybe Expr -> Expr -> Binder -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarScrutineePatterns resultType fallback scrutinee caseBinder root arguments argumentTypes works = do
  (scrutineeType, restTypes) <- requiredArgumentTypes argumentTypes
  resultType' <- convertCheckedType resultType
  -- Each row is keyed once, and each group takes the rows of its key and
  -- the default rows, in their order. Keying the rows again for every
  -- group would render every literal of a function of thousands of
  -- literal equations once for each distinct literal.
  let keyedWorks = [(index, firstPatternKey match, work) | (index, work@(match, _)) <- zip [0 :: Int ..] works]
      keys = orderedUnique [key | (_, Just key, _) <- keyedWorks]
      defaultRows = [(index, work) | (index, Nothing, work) <- keyedWorks]
      defaultWorks = map snd defaultRows
      rowsByKey = Map.map reverse (Map.fromListWith (<>) [(key, [(index, work)]) | (index, Just key, work) <- keyedWorks])
      groupWorks key = map snd (mergeRows (Map.findWithDefault [] key rowsByKey) defaultRows)
  -- Every alternative can name the fallback, so bind it once outside the case
  -- instead of copying the later equations into each alternative.
  shareFailure resultType fallback $ \shared -> do
    constructorAlternatives <- mapM (\key -> desugarPatternGroup resultType shared arguments restTypes scrutineeType root (groupWorks key) key) keys
    defaultAlternatives <-
      case defaultWorks of
        [] -> pure [Alt AltDefault [] [] failure | Just failure <- [shared]]
        _ -> do
          updated <- mapM (extendMatchWork root scrutineeType) defaultWorks
          body <- desugarMatchArguments resultType shared arguments restTypes (map dropMatchWorkPattern updated)
          pure [Alt AltDefault [] [] body]
    pure (caseFromList scrutinee (Just caseBinder) resultType' (constructorAlternatives <> defaultAlternatives))

-- | A data-family pattern matches the representation type. Cast the
-- scrutinee with the family axiom. A newtype instance also casts with the
-- representation axiom, and then binds the field.
--
-- The instance arguments come from the type of the pattern, not from the
-- type of the scrutinee. The type checker gives the constructor result type
-- to the pattern. The scrutinee type can be a type family application, for
-- example @Mutable Vector s ()@, that reduces to the instance type.
desugarFamilyPatterns :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> Syn.Pattern -> DataFamilyInstanceInfo -> ValueM Expr
desugarFamilyPatterns resultType fallback argument remaining argumentTypes works representative info = do
  (scrutineeType, restTypes) <- requiredArgumentTypes argumentTypes
  instanceType <- requiredPatternType representative
  instanceArguments <- familyInstanceArguments info instanceType
  axiomArguments <- familyAxiomArguments info instanceArguments
  scrutinee <- castPatternScrutinee representative (ExVar (binderName argument))
  let familyCoercion = CoAxiom (familyAxiomName info) axiomArguments
  if dfiiIsNewtype info
    then do
      child <-
        case patternChildren representative of
          [pattern'] -> pure pattern'
          _ -> failValue ("newtype family pattern does not have one field: " <> T.unpack (dfiiFamilyName info))
      childType <- requiredPatternType child
      field <- freshPatternBinder child childType
      rooted <- mapM (extendMatchWork argument scrutineeType) works
      expanded <- mapMaybeM (specializeMatchWork (patternKey representative) 1 [field] [childType]) rooted
      let unwrapped = ExCast scrutinee (CoTrans familyCoercion (CoAxiom (familyRepresentationAxiomName info) axiomArguments))
      body <- desugarMatchArguments resultType fallback (field : remaining) (childType : restTypes) expanded
      pure (ExLet (Bind field unwrapped) body)
    else do
      representationType <- convertCheckedType (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
      caseBinder <- freshBinderFromType "_scrut" representationType
      desugarScrutineePatterns resultType fallback (ExCast scrutinee familyCoercion) caseBinder argument remaining argumentTypes works

firstNewtypePattern :: [Syn.Match] -> ValueM (Maybe (Syn.Pattern, DataTypeInfo))
firstNewtypePattern matches = do
  facts <- gets vsFacts
  pure $ do
    pattern' <-
      listToMaybe
        [ candidate
        | match <- matches,
          candidate : _ <- [Syn.matchPats match],
          not (patternIsDefault candidate)
        ]
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    dataType <- newtypeConstructorOf key facts
    pure (pattern', dataType)

desugarNewtypePatterns :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> Syn.Pattern -> DataTypeInfo -> ValueM Expr
desugarNewtypePatterns resultType fallback argument remaining argumentTypes works representative dataType = do
  (scrutineeType, restTypes) <- requiredArgumentTypes argumentTypes
  child <-
    case patternChildren representative of
      [pattern'] -> pure pattern'
      _ -> failValue ("newtype pattern does not have one field: " <> T.unpack (dtiName dataType))
  childType <- newtypeFieldType dataType scrutineeType child
  field <- freshPatternBinder child childType
  typeArguments <- newtypePatternArguments representative
  convertedArguments <- convertNewtypeAxiomArguments dataType typeArguments
  rooted <- mapM (extendMatchWork argument scrutineeType) works
  expanded <- mapMaybeM (specializeMatchWork (patternKey representative) 1 [field] [childType]) rooted
  scrutinee <- castPatternScrutinee representative (ExVar (binderName argument))
  let tyCon = dtiTyCon dataType
      axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
      unwrapped = ExCast scrutinee (CoAxiom axiom convertedArguments)
  body <- desugarMatchArguments resultType fallback (field : remaining) (childType : restTypes) expanded
  pure (ExLet (Bind field unwrapped) body)

mapMaybeM :: (a -> ValueM (Maybe b)) -> [a] -> ValueM [b]
mapMaybeM action values = catMaybes <$> mapM action values

-- | The field type of a newtype pattern at the scrutinee type. The kind
-- variables of a poly-kinded newtype are not arguments of the scrutinee
-- type, so the kinds of its arguments give them: a field
-- @forall x. p b x -> q a x@ quantifies @x@ at a kind variable.
newtypeFieldType :: DataTypeInfo -> TcType -> Syn.Pattern -> ValueM TcType
newtypeFieldType dataType scrutineeType child = do
  env <- gets vsConvertEnv
  let kindSubstitution =
        case scrutineeType of
          TcTyCon tyCon arguments ->
            either (const Map.empty) Tc.tcInvisibleKindSubstitution (Tc.typeApplicationKindsWith (ceKinds env) (ceKindLookup env) tyCon arguments Nothing)
          _ -> Map.empty
  case dtiConstructors dataType of
    [constructor]
      | Just (Just fieldType) <- foreignConstructorField scrutineeType constructor ->
          pure (applySubst kindSubstitution fieldType)
    _ -> requiredPatternType child

newtypePatternArguments :: Syn.Pattern -> ValueM [TcType]
newtypePatternArguments pattern' = do
  -- An as-pattern binder or a lambda parameter can have a type family type.
  -- Use the checked constructor annotation for the newtype axiom arguments.
  annotation <- maybe (failValue "missing checked newtype pattern type") pure (patternAnnotation (patternBelowScrutineeCast pattern'))
  case constructorResultType (length (patternChildren pattern')) (tcAnnType annotation) of
    TcTyCon _ arguments -> pure arguments
    ty -> failValue ("newtype pattern has an invalid checked type: " <> show ty)

desugarPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> ValueM Alt
desugarPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key = do
  pattern' <-
    case [candidate | (match, _) <- works, candidate : _ <- [Syn.matchPats match], not (patternIsDefault candidate), patternKey candidate == key] of
      candidate : _ -> pure candidate
      [] -> failValue ("missing representative pattern for " <> T.unpack key)
  maybeInfo <- patternDataCon pattern'
  case maybeInfo of
    Just info
      | not (all (repIsStored . dcfiRep) (dciFields info)) ->
          desugarUnpackedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' info
    _ -> sourceGroup pattern'
  where
    sourceGroup pattern' = do
      constructor <- patternConstructor pattern'
      let subpatterns = patternChildren pattern'
          predicates = patternGivenPredicates pattern'
          typeVariables = patternTypeVariables pattern'
      withTypeVariables typeVariables $ do
        typeBinders <- convertTypeBinders typeVariables
        fieldTypes <- patternFieldTypes pattern' subpatterns
        fields <- zipWithM freshPatternBinder subpatterns fieldTypes
        dictionaries <- mapM freshDictionaryBinder predicates
        rooted <- mapM (extendMatchWork caseBinder scrutineeType) works
        expanded <- mapMaybeM (specializeMatchWork key (length fields) fields fieldTypes) rooted
        body <-
          withAlternativeScope
            (not (null typeBinders))
            (zipWith Dictionary predicates dictionaries)
            (desugarMatchArguments resultType fallback (fields <> remaining) (fieldTypes <> restTypes) expanded)
        pure (Alt constructor typeBinders (dictionaries <> fields) body)

-- | Replace the first pattern of a match with the pattern under its
-- instantiation, when it has one. The annotation of the instantiation goes
-- too: its evidence is what the match applies the value to, not evidence
-- that the pattern binds (see 'patternGivenPredicates').
instantiatedMatchWork :: MatchWork -> MatchWork
instantiatedMatchWork (match, locals) =
  case Syn.matchPats match of
    pattern' : rest
      | Just inner <- underInstantiation pattern' -> (match {Syn.matchPats = inner : rest}, locals)
    _ -> (match, locals)
  where
    underInstantiation current = case current of
      Syn.PTc Syn.PatternInstantiation inner -> Just (skipApplication inner)
      Syn.PTc _ inner -> underInstantiation inner
      Syn.PSourceSpan _ inner -> underInstantiation inner
      Syn.PParen inner -> underInstantiation inner
      _ -> Nothing
    skipApplication current = case current of
      Syn.PTc (Syn.PatternType _) inner -> inner
      Syn.PSourceSpan annotation inner -> Syn.PSourceSpan annotation (skipApplication inner)
      _ -> current

-- | The key of the first pattern of a row, or nothing for a default row.
firstPatternKey :: Syn.Match -> Maybe Text
firstPatternKey match =
  case Syn.matchPats match of
    pattern' : _ | not (patternIsDefault pattern') -> Just (patternKey pattern')
    _ -> Nothing

-- | The distinct values in the order of their first occurrence.
orderedUnique :: (Ord a) => [a] -> [a]
orderedUnique = go Set.empty
  where
    go _ [] = []
    go seen (value : rest)
      | value `Set.member` seen = go seen rest
      | otherwise = value : go (Set.insert value seen) rest

firstPatternIsDefault :: Syn.Match -> Bool
firstPatternIsDefault match =
  case Syn.matchPats match of
    pattern' : _ -> patternIsDefault pattern'
    [] -> False

matchArgumentBindings :: [Binder] -> [TcType] -> Syn.Match -> ValueM [(Entity, (Binder, TcType))]
matchArgumentBindings binders types match =
  concat <$> mapM (\(pattern', binder, ty) -> patternMatchBindings pattern' binder ty) (zip3 (Syn.matchPats match) binders types)

dropFirstPattern :: Syn.Match -> Syn.Match
dropFirstPattern match = match {Syn.matchPats = drop 1 (Syn.matchPats match)}

-- | Desugar a right-hand side with the checked result type. The failure
-- expression runs when each guard of a guarded right-hand side fails.
-- Without a failure expression, a failed guard ends in an empty case on its
-- own test value.
desugarRhsWithFailure :: TcType -> Maybe Expr -> Syn.Rhs Syn.Expr -> ValueM Expr
desugarRhsWithFailure resultType failure rhs = do
  body <- desugarRhsBodyWithFailure resultType failure rhs
  let infos = case rhs of
        Syn.UnguardedRhs _ items _ _ -> items
        Syn.GuardedRhss _ items _ _ -> items
      proofs = [proof | TcCastAnnotation (Just proof) _ <- infos]
  foldM (\expression proof -> withCoercion proof (pure . ExCast expression)) body proofs

desugarRhsBodyWithFailure :: TcType -> Maybe Expr -> Syn.Rhs Syn.Expr -> ValueM Expr
desugarRhsBodyWithFailure resultType failure rhs =
  case rhs of
    Syn.UnguardedRhs _ _ expression Nothing -> desugarExpr expression
    Syn.UnguardedRhs _ _ expression (Just declarations) ->
      desugarLocalDecls declarations (requiredExprType expression) (desugarExpr expression)
    Syn.GuardedRhss _ _ alternatives maybeDecls ->
      let body = desugarGuardedRhss resultType failure alternatives
       in case maybeDecls of
            Nothing -> body
            Just declarations -> desugarLocalDecls declarations (pure resultType) body

rhsHasGuards :: Syn.Rhs Syn.Expr -> Bool
rhsHasGuards rhs =
  case rhs of
    Syn.GuardedRhss {} -> True
    Syn.UnguardedRhs {} -> False

-- | The expression that the remaining equations give when every guard of
-- the current equation fails. An equation without guards does not need it.
matchFailure :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> Syn.Rhs Syn.Expr -> [MatchWork] -> ValueM (Maybe Expr)
matchFailure resultType fallback binders argumentTypes rhs rest
  | rhsHasGuards rhs && not (null rest) = Just <$> desugarMatchArguments resultType fallback binders argumentTypes rest
  | rhsHasGuards rhs = pure fallback
  | otherwise = pure Nothing

-- | Desugar guarded alternatives in order. A later alternative is the
-- failure expression of the alternative before it. Each guard of an
-- alternative names that failure expression.
desugarGuardedRhss :: TcType -> Maybe Expr -> [Syn.GuardedRhs Syn.Expr] -> ValueM Expr
desugarGuardedRhss resultType failure alternatives = do
  resultType' <- convertCheckedType resultType
  result <- foldr (step resultType') (pure failure) alternatives
  maybe (failValue "guarded right-hand side has no alternative") pure result
  where
    -- Each guard that can fail names the failure, so bind it once.
    step resultType' alternative rest = do
      next <- rest
      let guards = Syn.guardedRhsGuards alternative
      Just
        <$> shareFailure
          resultType
          next
          ( \shared ->
              desugarGuardQualifiers
                resultType
                resultType'
                shared
                guards
                (desugarExpr (Syn.guardedRhsBody alternative))
          )

desugarGuardQualifiers :: TcType -> Type -> Maybe Expr -> [Syn.GuardQualifier] -> ValueM Expr -> ValueM Expr
desugarGuardQualifiers resultType resultType' next qualifiers success =
  case qualifiers of
    [] -> success
    Syn.GuardSourceSpan span' (Syn.GuardExpr condition) : rest -> guardExpression (Just span') condition rest
    Syn.GuardSourceSpan _ inner : rest -> desugarGuardQualifiers resultType resultType' next (inner : rest) success
    Syn.GuardExpr condition : rest -> guardExpression Nothing condition rest
    Syn.GuardPat pattern' scrutinee : rest -> do
      scrutinee' <- desugarExpr scrutinee
      scrutineeType <- requiredExprType scrutinee
      binder <- freshBinder "_guard_pat" scrutineeType
      failure <- guardFailure resultType' next binder
      body <-
        desugarPatternWithFailure
          resultType
          binder
          scrutineeType
          pattern'
          (desugarGuardQualifiers resultType resultType' next rest success)
          (Just failure)
      pure (ExLet (Bind binder scrutinee') body)
    Syn.GuardLet declarations : rest ->
      desugarLocalDecls declarations (pure resultType) (desugarGuardQualifiers resultType resultType' next rest success)
  where
    -- The span of a guard is on the guard, and the condition can have no
    -- span of its own. The boxes of the guard use the span of the guard.
    guardExpression span' condition rest = do
      condition' <- desugarExpr condition
      (onTrue, onFalse) <- binaryTicks GuardBinBox span' condition
      conditionType <- requiredExprType condition
      binder <- freshBinder "_guard" conditionType
      trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
      falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
      body <- desugarGuardQualifiers resultType resultType' next rest success
      failure <- guardFailure resultType' next binder
      pure
        ( caseFromList
            condition'
            (Just binder)
            resultType'
            [ Alt (AltData trueName) [] [] (onTrue body),
              Alt (AltData falseName) [] [] (onFalse failure)
            ]
        )

-- | The expression that runs when a guard fails. Without a later
-- alternative, an empty case on the guard value reports the failure.
guardFailure :: Type -> Maybe Expr -> Binder -> ValueM Expr
guardFailure resultType' next binder =
  case next of
    Just failure -> pure failure
    Nothing -> do
      pure (ExAbsurd (ExVar (binderName binder)) resultType')

desugarExpr :: Syn.Expr -> ValueM Expr
desugarExpr expression =
  case expression of
    -- A given equality made the expression fit where it stands, so the
    -- proof it carries is the cast that keeps the Core well typed.
    Syn.ETc (Syn.ExprCast (TcCastAnnotation (Just proof) _)) inner ->
      do
        inner' <- desugarExpr inner
        withCoercion proof (pure . ExCast inner')
    Syn.ETc (Syn.ExprInst occurrence) inner -> desugarInstantiatedExpr occurrence inner
    Syn.ETc (Syn.ExprAbs abstraction) inner -> desugarAbstractedExpr abstraction inner
    Syn.ETc (Syn.ExprWrap wrapped) inner -> desugarWrappedExpr wrapped inner
    Syn.ETc _ inner -> desugarExpr inner
    Syn.EIf resultType (Just method) condition thenExpression elseExpression
      | Just _ <- syntaxResolved method ->
          case resultType of
            Just _ -> desugarRebindableIf method condition thenExpression elseExpression
            Nothing -> failValue "rebindable if expression is missing its checked result type"
    -- A lambda keeps its span on its first binder. The info table of its
    -- closure then gives the span.
    Syn.ESourceSpan span' inner
      | isLambdaSyntax inner,
        Just known <- Syn.knownSourceSpan span' -> do
          location <- sourceLocationOf known
          expressionBox span' inner . maybe id noteLambda location =<< withExprSpan (Just known) (desugarExpr inner)
      | otherwise -> expressionBox span' inner =<< withExprSpan (Syn.knownSourceSpan span') (desugarExpr inner)
    Syn.EVar name
      | Just key <- cmdBranchKey name -> do
          branch <- Map.lookup key <$> gets vsCmdBranches
          maybe (failValue "the branch of a case command is not in scope") snd branch
    Syn.EVar name -> desugarVariable (nameAnnotation name) name
    Syn.EApp function argument -> desugarApplication function argument
    Syn.EInfix left operator right -> do
      operator' <- desugarInfixOperator operator
      (applyDesugared . applyDesugared operator' <$> desugarExpr left) <*> desugarExpr right
    Syn.EParen inner -> desugarExpr inner
    -- The compiler ignores expression pragmas such as SCC.
    Syn.EPragma _ inner -> desugarExpr inner
    Syn.ETypeSig inner _ -> desugarExpr inner
    Syn.ETypeApp function _ -> desugarExpr function
    -- An overloaded list applies fromListN to its length and to the
    -- ordinary list. The list syntax name has the annotation of the
    -- ordinary list.
    Syn.EList (Just _) syntax (Just method) elements
      | Just _ <- syntaxResolved method -> do
          method' <- desugarCastMethod method
          listAnnotation <- requiredSyntaxAnnotation syntax
          kinds <- valueKinds
          representation <- convertRuntimeRep (intRep kinds)
          constructor <- primitiveName "GHC.Types" "I#" SortDataConstructor
          intHashType <- TyCon <$> primitiveName "GHC.Prim" "Int#" SortTypeConstructor
          let size = ExApp (ExVar constructor) (ExLit (LitInt representation (toInteger (length elements))) intHashType)
          ExApp (ExApp method' size) <$> desugarList listAnnotation elements
    Syn.EArithSeq (Just _) (Just method) arithSeq
      | Just _ <- syntaxResolved method -> do
          method' <- desugarCastMethod method
          ExApp method' <$> desugarArithSeq arithSeq
    Syn.EList (Just (toTcAnnotation -> annotation)) _ _ elements -> desugarList annotation elements
    Syn.EListComp (Just (toTcAnnotation -> annotation)) element statements -> desugarListComp annotation element statements
    Syn.EListCompParallel (Just (toTcAnnotation -> annotation)) element branches -> desugarListCompParallel annotation element branches
    Syn.EArithSeq (Just _) _ arithSeq -> desugarArithSeq arithSeq
    Syn.ETuple (Just (toTcAnnotation -> annotation)) _ flavor elements -> desugarTuple annotation flavor elements
    Syn.EUnboxedSum (Just (toTcAnnotation -> annotation)) alternative arity payload -> desugarUnboxedSum annotation alternative arity payload
    Syn.EInt (Just (toTcAnnotation -> annotation)) (Syn.LiteralSyntaxOverloaded _ conversion) value Syn.TInteger _
      | Just resolution <- syntaxResolved conversion ->
          desugarOverloadedInteger annotation resolution value
    Syn.EFloat (Just (toTcAnnotation -> annotation)) (Syn.LiteralSyntaxOverloaded _ conversion) value Syn.TFractional _
      | Just resolution <- syntaxResolved conversion ->
          desugarOverloadedRational annotation resolution (floatValueToRational value)
    Syn.EString (Just (toTcAnnotation -> annotation)) (Just conversion) value source
      | Just resolution <- syntaxResolved conversion ->
          desugarOverloadedString annotation resolution (stringLiteralCharacters value source)
    Syn.ENegate (Just _) method operand
      | Just resolution <- syntaxResolved method,
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "negate" -> do
          methodAnnotation <- requiredSyntaxAnnotation method
          primPackage <- gets (cePrimPackage . vsConvertEnv)
          case negatableIntegerLiteral operand of
            -- A literal fold keeps the type of the literal. Thus, a negation
            -- with a cast does not fold.
            Just (literalAnnotation, literalResolution, value)
              | Nothing <- nameCastProof method,
                negateFoldsIntoLiteral primPackage methodAnnotation resolution literalResolution ->
                  desugarOverloadedInteger literalAnnotation literalResolution (negate value)
            _ -> do
              method' <- desugarCastMethod method
              ExApp method' <$> desugarExpr operand
    -- A static form applies the staticForm syntax term to its site and to
    -- the operand. The site gives the key of the static pointer.
    Syn.EStatic (Just _) method operand
      | Just resolution <- syntaxResolved method,
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "staticForm" -> do
          method' <- desugarCastMethod method
          site <- desugarStaticSite (resolutionSpan resolution)
          ExApp (ExApp method' site) <$> desugarExpr operand
    -- An overloaded label #x is the fromLabel occurrence at the label "x".
    -- The type checker puts the type argument of the label on the name.
    Syn.EOverloadedLabel (Just _) method _ _
      | Just resolution <- syntaxResolved method,
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "fromLabel" -> do
          methodAnnotation <- requiredSyntaxAnnotation method
          desugarResolvedOccurrence methodAnnotation resolution
    Syn.EGetField (Just _) method record field
      | Just resolution <- syntaxResolved method,
        isGetFieldResolution resolution ->
          ExApp <$> desugarFieldSelection resolution field <*> desugarExpr record
    Syn.EGetFieldProjection (Just (toTcAnnotation -> annotation)) method fields
      | Just resolution <- syntaxResolved method,
        isGetFieldResolution resolution ->
          desugarGetFieldProjection annotation resolution fields
    Syn.EInt (Just (toTcAnnotation -> annotation)) _ value numericType _
      | numericType /= Syn.TInteger -> do
          kinds <- valueKinds
          representation <- convertRuntimeRep (numericRepresentation kinds numericType)
          ExLit (LitInt representation value) <$> convertCheckedType (tcAnnType annotation)
    Syn.EFloat (Just (toTcAnnotation -> annotation)) _ value floatType _
      | Just (representation, bits) <- primitiveFloatLiteral floatType value -> do
          kinds <- valueKinds
          representation' <- convertRuntimeRep (representation kinds)
          ExLit (LitInt representation' bits) <$> convertCheckedType (tcAnnType annotation)
    Syn.EChar (Just _) value _ -> do
      charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
      kinds <- valueKinds
      constructor <- boxedCharConstructor
      representation <- convertRuntimeRep (wordRep kinds)
      pure (ExApp (ExVar constructor) (ExLit (LitChar representation value) charHashType))
    Syn.ECharHash (Just (toTcAnnotation -> annotation)) _ value _ -> do
      kinds <- valueKinds
      representation <- convertRuntimeRep (wordRep kinds)
      ExLit (LitChar representation value) <$> convertCheckedType (tcAnnType annotation)
    Syn.EString (Just (toTcAnnotation -> annotation)) _ value source -> desugarString annotation (stringLiteralCharacters value source)
    _
      | isTemplateHaskellQuote expression,
        Just quoteType <- exprType expression ->
          desugarTemplateHaskellQuote quoteType
    Syn.EQuasiQuote (Just quoteType) _ _ -> desugarQuasiQuote quoteType
    Syn.EStringHash (Just (toTcAnnotation -> annotation)) _ value _ -> do
      kinds <- valueKinds
      representation <- convertRuntimeRep (addrRep kinds)
      ExLit (LitAddr representation (BS.pack (map (fromIntegral . fromEnum) (T.unpack value)))) <$> convertCheckedType (tcAnnType annotation)
    Syn.ESectionL (Just (toTcAnnotation -> annotation)) operand operator -> desugarSectionL annotation operand operator
    Syn.ESectionR (Just (toTcAnnotation -> annotation)) operator operand -> desugarSectionR annotation operator operand
    Syn.EImplicitParam (Just (toTcAnnotation -> annotation)) name ->
      case tcAnnEvidenceTerms annotation of
        [evidence] -> desugarEvidence evidence
        _ -> failValue ("implicit parameter " <> T.unpack name <> " does not have exactly one evidence term")
    Syn.ELambdaPats functionType patterns body -> withExprMatchContext "lambda" (desugarLambda functionType patterns body)
    Syn.ELambdaCase (Just functionType) alternatives -> withExprMatchContext "\\case" (desugarMatches functionType (map caseAlternativeMatch alternatives))
    Syn.ELambdaCase Nothing _ -> failValue "\\case expression does not have a checked type"
    Syn.ELambdaCases (Just functionType) alternatives -> withExprMatchContext "\\cases" (desugarMatches functionType (map lambdaCaseAltMatch alternatives))
    Syn.ELambdaCases Nothing _ -> failValue "\\cases expression does not have a checked type"
    Syn.EIf (Just resultType) _ condition thenExpression elseExpression ->
      desugarIf resultType condition thenExpression elseExpression
    Syn.EIf Nothing _ condition thenExpression elseExpression -> do
      resultType <- requiredExprType thenExpression
      desugarIf resultType condition thenExpression elseExpression
    -- A multi-way if is a guarded right-hand side. A failed last guard
    -- ends in an empty case on its own test value.
    Syn.EMultiWayIf (Just resultType) alternatives ->
      desugarGuardedRhss resultType Nothing alternatives
    Syn.ECase (Just resultType) scrutinee alternatives -> withExprMatchContext "case" (desugarCase resultType scrutinee alternatives)
    Syn.ECase Nothing _ _ -> failValue "case expression does not have a checked result type"
    Syn.EDo (Just resultType) statements _ -> desugarDo resultType statements
    Syn.EProc (Just checked) (Just methods) pattern' command -> desugarProc checked methods pattern' command
    Syn.EProc {} -> failValue "proc expression does not have its checked types and methods"
    Syn.ELetDecls declarations body ->
      desugarLocalDecls declarations (requiredExprType body) (desugarExpr body)
    unsupported -> failValue ("unsupported System FC expression: " <> take 80 (show unsupported))

-- | Desugar an expression that the type checker checked against a
-- polytype. The expression becomes a function of the type variables and
-- of the dictionaries that it is abstracted over.
desugarAbstractedExpr :: TcAbstraction -> Syn.Expr -> ValueM Expr
desugarAbstractedExpr abstraction inner = do
  let evidencePredicates = [predicate | Ev.EvGiven predicate <- tcAbsEvidenceBinders abstraction]
  evidenceBinders <- mapM freshDictionaryBinder evidencePredicates
  if null (tcAbsTypeBinders abstraction) && null evidenceBinders
    then -- With no binder, the wrapper only gives the type of the expression.
      desugarInstantiatedExpr (TcOccurrence (tcAbsType abstraction) [] [] 0) inner
    else do
      -- The body can use a type binder where the conversion must find
      -- it in scope: the kind argument of @Any@ in @(f :: tag a -> tag
      -- Any)@ is the kind variable that the signature quantifies.
      body <-
        withTypeVariables (tcAbsTypeBinders abstraction) $
          withAlternativeScope (not (null (tcAbsTypeBinders abstraction))) (zipWith Dictionary evidencePredicates evidenceBinders) $
            desugarExpr inner
      typeBinders <- convertTypeBinders (tcAbsTypeBinders abstraction)
      pure (foldr ExTyLam (foldr ExLam body evidenceBinders) typeBinders)

-- | Desugar an expression that stands where a different type is expected.
-- The wrapper of the type checker changes it to the expected type.
--
-- An eta expansion is @\x1 ... xn -> e (x1 \@ts1 ds1) ... (xn \@tsn
-- dsn)@. Each binder has its polytype, and the body applies it to its type
-- arguments and its evidence.
--
-- An instantiation in the result of a function type is @\x -> e x \@ts
-- ds@.
--
-- These wrappers bind no type variable and no dictionary around the
-- expression. Thus the expression is desugared first, outside the wrapper.
desugarWrappedExpr :: TcWrapped -> Syn.Expr -> ValueM Expr
desugarWrappedExpr wrapped inner = do
  inner' <- desugarExpr inner
  applyWrapper (tcWrappedWrapper wrapped) (pure inner')

-- | Desugar an expression that the type checker instantiated: a variable,
-- an application, or an expression with a signature.
desugarInstantiatedExpr :: TcOccurrence -> Syn.Expr -> ValueM Expr
desugarInstantiatedExpr occurrence inner =
  case inner of
    expression
      | Just name <- annotatedVariable expression ->
          desugarVariable (Just annotation) name
    -- An expression signature that is a polytype desugars to a type
    -- lambda. The expression itself stands where a monotype is
    -- expected, so the annotation instantiates that polytype again.
    Syn.ETypeSig {}
      | instantiates -> instantiateAnnotated annotation inner
    -- An application with a polymorphic type is instantiated where it
    -- is applied. The annotation gives the type arguments and the
    -- evidence.
    _
      | isApplicationExpression inner,
        instantiates ->
          instantiateAnnotated annotation inner
    _ -> desugarExpr inner
  where
    annotation = toTcAnnotation occurrence
    instantiates = not (null (tcOccTypeArgs occurrence)) || not (null (tcOccEvidence occurrence))

-- | Apply the type arguments and the evidence of an annotation to the
-- expression it instantiates.
instantiateAnnotated :: TcAnnotation -> Syn.Expr -> ValueM Expr
instantiateAnnotated annotation inner = do
  inner' <- desugarExpr inner
  types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
  evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
  pure (foldl ExApp (foldl ExTyApp inner' types) evidence)

-- | RebindableSyntax applies the checked ifThenElse method to the
-- condition and the two branches.
desugarRebindableIf :: Syn.Name -> Syn.Expr -> Syn.Expr -> Syn.Expr -> ValueM Expr
desugarRebindableIf methodName condition thenExpression elseExpression = do
  method <- desugarCastMethod methodName
  arguments <- mapM desugarExpr [condition, thenExpression, elseExpression]
  pure (foldl ExApp method arguments)

desugarIf :: TcType -> Syn.Expr -> Syn.Expr -> Syn.Expr -> ValueM Expr
desugarIf resultType condition thenExpression elseExpression = do
  condition' <- desugarExpr condition
  (onTrue, onFalse) <- binaryTicks CondBinBox Nothing condition
  conditionType <- requiredExprType condition
  binder <- freshBinder "_if" conditionType
  resultType' <- convertCheckedType resultType
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  thenExpression' <- desugarExpr thenExpression
  elseExpression' <- desugarExpr elseExpression
  pure
    ( caseFromList
        condition'
        (Just binder)
        resultType'
        [ Alt (AltData trueName) [] [] (onTrue thenExpression'),
          Alt (AltData falseName) [] [] (onFalse elseExpression')
        ]
    )

annotatedVariable :: Syn.Expr -> Maybe Syn.Name
annotatedVariable expression =
  case expression of
    Syn.ESourceSpan _ inner -> annotatedVariable inner
    Syn.ETc _ inner -> annotatedVariable inner
    Syn.EParen inner -> annotatedVariable inner
    Syn.EPragma _ inner -> annotatedVariable inner
    Syn.EVar name -> Just name
    _ -> Nothing

-- | The type checker records no argument type for a PostfixOperators
-- section. That section is the application of the operator to the operand.
desugarSectionL :: TcAnnotation -> Syn.Expr -> Syn.Name -> ValueM Expr
desugarSectionL annotation operand operator
  | null (tcAnnTermArgTypes annotation) =
      ExApp <$> desugarInfixOperator operator <*> desugarExpr operand
  | otherwise = do
      binder <- freshBinder "_section" =<< sectionArgumentType annotation
      operator' <- desugarInfixOperator operator
      operand' <- desugarExpr operand
      shareSectionOperand operand operand' (\shared -> ExLam binder (ExApp (ExApp operator' shared) (ExVar (binderName binder))))

-- | Whether a resolution names the getField syntax term of record dot
-- syntax.
isGetFieldResolution :: Resolved -> Bool
isGetFieldResolution resolution =
  resolutionNamespace resolution == ResolutionNamespaceTerm
    && resolutionIdentifier resolution == IdentifierNamed "getField"

desugarSectionR :: TcAnnotation -> Syn.Name -> Syn.Expr -> ValueM Expr
desugarSectionR annotation operator operand = do
  binder <- freshBinder "_section" =<< sectionArgumentType annotation
  operator' <- desugarInfixOperator operator
  operand' <- desugarExpr operand
  shareSectionOperand operand operand' (ExLam binder . ExApp (ExApp operator' (ExVar (binderName binder))))

-- | Bind the operand of a section outside the lambda of the section, as
-- GHC does. Each application of the section then uses one value of the
-- operand, and does not evaluate the operand again.
shareSectionOperand :: Syn.Expr -> Expr -> (Expr -> Expr) -> ValueM Expr
shareSectionOperand operand operand' section
  | isAtom operand' = pure (section operand')
  | otherwise = do
      operandType <- requiredExprType operand
      fixed <- hasFixedRuntimeRep operandType
      if not fixed
        then pure (section operand')
        else do
          binder <- freshBinder "_operand" operandType
          pure (ExLet (Bind binder operand') (section (ExVar (binderName binder))))

desugarApplication :: Syn.Expr -> Syn.Expr -> ValueM Expr
desugarApplication function argument = do
  argument' <- desugarExpr argument
  applyDesugared <$> desugarExpr function <*> pure argument'

-- | Apply a desugared function to a desugared argument. As GHC does (see
-- its Note [Desugaring seq]), two applications get a direct form:
--
-- * @f $ x@ becomes @f x@. The library @($)@ is @($) f = f@.
--
-- * A saturated @seq a b@ becomes @case a of _ -> b@.
--
-- Thus @seq a $ b@ also becomes @case a of _ -> b@. Without these forms,
-- @b@ is the lazy argument of an unknown call. At -O0, no System FC pass
-- removes the call. Then @b@ is a thunk, and its evaluation is not a tail
-- call: each evaluation keeps an update frame on the stack. A loop in
-- continuation-passing style, such as the token parser of @parsec@
-- (@seq newpos $ seq newstate $ cok ...@), then uses stack in proportion to
-- its input.
--
-- With @--coverage@, a tick box can be around the operator. The direct
-- form then keeps the ticks of the operator around the result.
applyDesugared :: Expr -> Expr -> Expr
applyDesugared function argument =
  case function of
    ExApp (peelTicks -> (ticks, operator)) left
      | isLibraryDollar operator -> foldr withTick (applyDesugared left argument) ticks
    ExApp (peelTicks -> (ticks, ExLam first (ExLam second (peelTicks -> (innerTicks, ExCase (ExVar scrutinee) evaluated (Alt AltDefault [] [] (ExVar result) :| [])))))) value
      | scrutinee == binderName first,
        result == binderName second,
        nameText (binderName first) == "seq_first",
        nameText (binderName second) == "seq_second" ->
          foldr withTick (ExCase value evaluated (Alt AltDefault [] [] argument :| [])) (ticks <> innerTicks)
    _ -> ExApp function argument

-- | The tick calls around an expression, outermost first, and the
-- expression inside them.
peelTicks :: Expr -> ([Expr], Expr)
peelTicks expression =
  case expression of
    ExCase tick Nothing (Alt AltDefault [] [] inner :| [])
      | ExForeignCall call _ _ <- tick,
        nameText (foreignCallName call) == tickPrimitive ->
          let (ticks, rest) = peelTicks inner in (tick : ticks, rest)
    _ -> ([], expression)

-- | Whether the expression is a use of the library @($)@. Its type
-- arguments do not change it.
isLibraryDollar :: Expr -> Bool
isLibraryDollar expr =
  case expr of
    ExTyApp inner _ -> isLibraryDollar inner
    ExVar name
      | nameText name == "$",
        OriginTop _ moduleName' <- nameOrigin name ->
          moduleName' `elem` ["GHC.Base", "GHC.Internal.Base"]
    _ -> False

-- | The type arguments of a constructor pattern. The checked pattern type is
-- the constructor result type that the type checker instantiated. Do not use
-- the scrutinee type. It can be an unreduced family application or a GADT
-- type that the constructor result type refines.
constructorPatternSubstitution :: Syn.Pattern -> DataConInfo -> ValueM (Map.Map Unique TcType)
constructorPatternSubstitution pattern' info = do
  useType <- requiredPatternType pattern'
  universals <- constructorSubstitution info useType
  case universals of
    Just substitution -> do
      existentials <- existentialPatternSubstitution pattern' info
      pure (Map.union substitution existentials)
    Nothing -> failValue ("constructor " <> T.unpack (dciName info) <> " does not match its checked pattern type: " <> show useType)

-- | The pattern type variables of the existentials of a constructor. The
-- result type does not mention an existential, so only the field types of
-- the checked pattern supply it. The alternative binds the pattern type
-- variables, and an unpacked leaf type must use them.
existentialPatternSubstitution :: Syn.Pattern -> DataConInfo -> ValueM (Map.Map Unique TcType)
existentialPatternSubstitution pattern' info
  | null (dciExTyVars info) = pure Map.empty
  | otherwise = do
      let children = patternChildren pattern'
      fieldTypes <- patternFieldTypes pattern' children
      let declared = map dcfiType (dciFields info)
          existentials = Set.fromList (map tvUnique (dciExTyVars info))
      pure $ case matchTypes declared fieldTypes of
        Just substitution -> Map.restrictKeys substitution existentials
        Nothing -> Map.empty

desugarUnpackedPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> Syn.Pattern -> DataConInfo -> ValueM Alt
desugarUnpackedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' info = do
  substitution <- constructorPatternSubstitution pattern' info
  let reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
      fieldTypes = [applySubst substitution (dcfiType field) | field <- dciFields info]
  canFlatten <- allRowsFlatten key fieldTypes reps works
  if canFlatten
    then desugarFlattenedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' fieldTypes reps
    else desugarRebuiltPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' reps

desugarFlattenedPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> Syn.Pattern -> [TcType] -> [FieldRep] -> ValueM Alt
desugarFlattenedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' fieldTypes reps = do
  constructor <- patternConstructor pattern'
  flattened <- flattenChildren fieldTypes reps (patternChildren pattern')
  leaves <-
    case flattened of
      Just patterns' -> pure patterns'
      Nothing -> failValue ("unpacked pattern does not flatten: " <> T.unpack key)
  let leafTypes = concatMap (map fst . repLeaves) reps
      predicates = patternGivenPredicates pattern'
      typeVariables = patternTypeVariables pattern'
  when (length leaves /= length leafTypes) $
    failValue ("unpacked pattern leaf count does not match " <> T.unpack key)
  let annotated = zipWith annotatePattern leafTypes leaves
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    fields <- zipWithM freshPatternBinder annotated leafTypes
    dictionaries <- mapM freshDictionaryBinder predicates
    rooted <- mapM (extendMatchWork caseBinder scrutineeType) works
    expanded <- mapMaybeM (specializeFlattened key fieldTypes reps fields leafTypes) rooted
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        (desugarMatchArguments resultType fallback (fields <> remaining) (leafTypes <> restTypes) expanded)
    pure (Alt constructor typeBinders (dictionaries <> fields) body)

desugarRebuiltPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> Syn.Pattern -> [FieldRep] -> ValueM Alt
desugarRebuiltPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' reps = do
  constructor <- patternConstructor pattern'
  let subpatterns = patternChildren pattern'
      predicates = patternGivenPredicates pattern'
      typeVariables = patternTypeVariables pattern'
  when (length subpatterns /= length reps) $
    failValue ("unpacked pattern field count does not match " <> T.unpack key)
  fieldTypes <- patternFieldTypes pattern' subpatterns
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    labels <- patternFieldLabels pattern'
    prepared <- prepareRebuiltFields (withFieldLabels subpatterns labels) fieldTypes reps
    let leafBinders = concatMap (\(leaves, _, _) -> leaves) prepared
        sourceBinders = map (\(_, source, _) -> source) prepared
        rebuilds = mapMaybe (\(_, _, binding) -> binding) prepared
    dictionaries <- mapM freshDictionaryBinder predicates
    rooted <- mapM (extendMatchWork caseBinder scrutineeType) works
    expanded <- mapMaybeM (specializeMatchWork key (length sourceBinders) sourceBinders fieldTypes) rooted
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        $ do
          inner <- desugarMatchArguments resultType fallback (sourceBinders <> remaining) (fieldTypes <> restTypes) expanded
          pure (foldr ExLet inner rebuilds)
    pure (Alt constructor typeBinders (dictionaries <> leafBinders) body)

-- | Each subpattern with the record label of its field, if the field has one.
withFieldLabels :: [Syn.Pattern] -> [Maybe Text] -> [(Syn.Pattern, Maybe Text)]
withFieldLabels patterns labels = zip patterns (labels <> repeat Nothing)

-- | The record labels of the fields of the constructor of a pattern.
patternFieldLabels :: Syn.Pattern -> ValueM [Maybe Text]
patternFieldLabels pattern' = maybe [] (map dcfiLabel . dciFields) <$> patternDataCon pattern'

-- | Desugar a lambda. Variable, wildcard, and as-patterns bind their
-- argument directly. Any other pattern turns the lambda into a single
-- function equation so the match desugarer emits the constructor cases.
-- The checked lambda type, when the annotation supplies it, provides the
-- result type; otherwise the body's own annotation does.
--
-- The type checker can put a cast before a pattern, for example when a
-- given equality changes the type of the argument. Then the pattern type is
-- the cast target, and the binder has the argument type of the checked
-- lambda type.
desugarLambda :: Maybe TcType -> [Syn.Pattern] -> Syn.Expr -> ValueM Expr
desugarLambda lambdaType patterns body = do
  let argumentTypes = map Just (maybe [] (fst . peelFunctions (length patterns)) lambdaType) ++ repeat Nothing
      binderType pattern' argumentType =
        case (patternScrutineeCast pattern', argumentType) of
          (Just _, Just ty) -> pure ty
          (Just _, Nothing) -> failValue "lambda pattern has a cast but the lambda has no checked argument type"
          -- A parameter of a polytype keeps the polytype. The pattern can
          -- match an instance of it, as the list pattern of @\[x] -> ..@
          -- against @forall b. C b => [b]@. The match then applies the
          -- parameter to the type arguments and the evidence that the type
          -- checker gives (see 'desugarMatchColumns').
          (Nothing, Just ty) | isSigmaType ty -> pure ty
          (Nothing, _) -> requiredPatternType pattern'
  types <- zipWithM binderType patterns argumentTypes
  binders <- zipWithM freshPatternBinder patterns types
  direct <- sequence <$> mapM (\(pattern', binder, ty) -> directPatternBindings pattern' binder ty) (zip3 patterns binders types)
  case direct of
    Just locals -> do
      body' <- withLocals (concat locals) (desugarExpr body)
      pure (foldr ExLam body' binders)
    Nothing -> do
      resultType <-
        case lambdaType of
          Just ty -> pure (snd (peelFunctions (length patterns) ty))
          Nothing -> requiredExprType body
      desugarMatches (foldr TcFunTy resultType types) [lambdaMatch]
  where
    lambdaMatch =
      Syn.Match
        { Syn.matchSourceSpan = noSourceSpan,
          Syn.matchArityCast = Nothing,
          Syn.matchHeadForm = Syn.MatchHeadPrefix,
          Syn.matchPats = patterns,
          Syn.matchRhs = Syn.UnguardedRhs noSourceSpan [] body Nothing
        }

-- | Read the length of the ordinary list inside an overloaded list.
desugarList :: TcAnnotation -> [Syn.Expr] -> ValueM Expr
desugarList annotation elements = do
  elementType <-
    case tcAnnTypeArgs annotation of
      [ty] -> pure ty
      types -> failValue ("list annotation has " <> show (length types) <> " element types")
  convertedType <- convertCheckedType elementType
  elements' <- mapM desugarExpr elements
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) convertedType
      cons = ExTyApp (ExVar consName) convertedType
  pure (foldr (ExApp . ExApp cons) nil elements')

desugarListComp :: TcAnnotation -> Syn.Expr -> [Syn.CompStmt] -> ValueM Expr
desugarListComp annotation expression statements = do
  elementType <- listElementType "list comprehension result" (tcAnnType annotation)
  convertedElementType <- convertCheckedType elementType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) convertedElementType
      cons = ExTyApp (ExVar consName) convertedElementType
  desugarListCompStatements elementType cons (desugarExpr expression) statements nil

-- | Desugar a parallel list comprehension as
--
-- > let go (vs1 : t1) (vs2 : t2) = e : go t1 t2
-- >     go _ _ = []
-- > in go [vs1 | quals1] [vs2 | quals2]
--
-- where @vsi@ is the tuple of the variables of branch @i@ in the order of
-- 'compStmtBinderNames'. The type checker gives the tuple annotation of
-- each branch, see 'inferListCompParallel'. The variables come out of the
-- tuples through lazy bindings, as in a @rec@ statement.
desugarListCompParallel :: TcAnnotation -> Syn.Expr -> [[Syn.CompStmt]] -> ValueM Expr
desugarListCompParallel annotation expression branches = do
  elementType <- listElementType "list comprehension result" (tcAnnType annotation)
  resultListType <- listTypeFromElement elementType
  resultType <- convertCheckedType resultListType
  convertedElementType <- convertCheckedType elementType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) convertedElementType
      cons = ExTyApp (ExVar consName) convertedElementType
  parts <- mapM desugarBranch branches
  let branchListTypes = [listType | (_, listType, _, _) <- parts]
  function <- freshBinder "_list_comp_zip" (foldr TcFunTy resultListType branchListTypes)
  arguments <- mapM (freshBinder "_list_comp_zip_list") branchListTypes
  tails <- mapM (freshBinder "_list_comp_zip_tail") branchListTypes
  let recursiveCall = foldl ExApp (ExVar (binderName function)) (map (ExVar . binderName) tails)
      -- Match the next element of each branch list. The first empty list
      -- ends the result.
      matchLists matched remaining =
        case remaining of
          [] -> do
            (bindsList, localsList) <- mapAndUnzipM (\(item, (tupleType, _, variables, _)) -> recTupleSelections item tupleType variables) matched
            body <- withLocals (concat localsList) (desugarExpr expression)
            pure (foldr ExLet (ExApp (ExApp cons body) recursiveCall) (concat bindsList))
          (argument, items, part@(tupleType, listType, _, _)) : rest -> do
            item <- freshBinder "_list_comp_zip_item" tupleType
            caseBinder <- freshBinder "_list_comp_zip_scrut" listType
            success <- matchLists (matched <> [(item, part)]) rest
            pure
              ( caseFromList
                  (ExVar (binderName argument))
                  (Just caseBinder)
                  resultType
                  [ Alt (AltData nilName) [] [] nil,
                    Alt (AltData consName) [] [item, items] success
                  ]
              )
  loop <- matchLists [] (zip3 arguments tails parts)
  let branchLists = [list | (_, _, _, list) <- parts]
  pure (ExRec [Bind function (foldr ExLam loop arguments)] (foldl ExApp (ExVar (binderName function)) branchLists))
  where
    desugarBranch statements = do
      tupleAnnotation <-
        case statements of
          statement : _
            | Just checked <- Syn.compStmtTc statement -> pure (toTcAnnotation checked)
          _ -> failValue "parallel list comprehension branch has no checked tuple annotation"
      let tupleType = tcAnnType tupleAnnotation
          binderTypes = tcAnnTypeArgs tupleAnnotation
      keys <- mapM requiredBinderKey (compStmtBinderNames statements)
      unless (length keys == length binderTypes) $
        failValue ("parallel list comprehension branch has " <> show (length keys) <> " variables and " <> show (length binderTypes) <> " types")
      listType <- listTypeFromElement tupleType
      convertedTupleType <- convertCheckedType tupleType
      nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
      consName <- primitiveName "GHC.Types" ":" SortDataConstructor
      let variables = zip keys binderTypes
          nil = ExTyApp (ExVar nilName) convertedTupleType
          cons = ExTyApp (ExVar consName) convertedTupleType
          tuple = do
            locals <- gets vsLocals
            values <-
              mapM
                ( \(key, _) -> case Map.lookup key locals of
                    Just (binder, _) -> pure (ExVar (binderName binder))
                    Nothing -> failValue ("parallel list comprehension variable is not in scope: " <> show key)
                )
                variables
            recTupleValue tupleType binderTypes values
      list <- desugarListCompStatements tupleType cons tuple statements nil
      pure (tupleType, listType, variables, list)

-- | Desugar the statements of a list comprehension. The body action gives
-- one element of the result, in the scope of the variables of the
-- statements.
desugarListCompStatements :: TcType -> Expr -> ValueM Expr -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompStatements resultElementType cons body statements rest
  | Just (prefix, annotation, transform, suffix) <- splitLastTransform statements =
      desugarListCompTransform resultElementType cons body prefix annotation transform suffix rest
  | otherwise = desugarListCompPlain resultElementType cons body statements rest

-- | Split the statements at the last TransformListComp statement. The
-- result has the statements before it, its checked tuple annotation, the
-- statement, and the statements after it.
splitLastTransform :: [Syn.CompStmt] -> Maybe ([Syn.CompStmt], TcAnnotation, Syn.CompStmt, [Syn.CompStmt])
splitLastTransform statements =
  case [index | (index, statement) <- zip [0 :: Int ..] statements, Just _ <- [transformStatement Nothing statement]] of
    [] -> Nothing
    indices -> do
      let index = last indices
      (prefix, statement, suffix) <-
        case splitAt index statements of
          (before, statement : after) -> Just (before, statement, after)
          _ -> Nothing
      (annotation, transform) <- transformStatement Nothing statement
      checked <- annotation
      pure (prefix, checked, transform, suffix)
  where
    transformStatement :: Maybe TcAnnotation -> Syn.CompStmt -> Maybe (Maybe TcAnnotation, Syn.CompStmt)
    transformStatement annotation statement =
      case statement of
        Syn.CompSourceSpan _ inner -> transformStatement annotation inner
        Syn.CompThen {} -> Just (own, statement)
        Syn.CompThenBy {} -> Just (own, statement)
        Syn.CompGroupUsing {} -> Just (own, statement)
        Syn.CompGroupByUsing {} -> Just (own, statement)
        _ -> Nothing
      where
        own = annotation <|> (toTcAnnotation <$> Syn.compStmtTc statement)

-- | Desugar a TransformListComp statement. Let @vs@ be the tuple of the
-- variables of the statements before it, and @t@ its type. The desugaring
-- of @[body | Q, then f by e, R]@ is
--
-- > [body | vs <- f (\vs -> e) [vs | Q], R]
--
-- A group statement gives a list of groups. After it, each variable is the
-- list of its values in the group:
--
-- > [body | group <- f (\vs -> e) [vs | Q], let v1 = map sel1 group, ..., R]
--
-- The type checker gives the tuple annotation, see 'inferCompQuals'.
desugarListCompTransform :: TcType -> Expr -> ValueM Expr -> [Syn.CompStmt] -> TcAnnotation -> Syn.CompStmt -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompTransform resultElementType cons body prefix annotation transform suffix rest = do
  let tupleType = tcAnnType annotation
      binderTypes = tcAnnTypeArgs annotation
  (isGroup, maybeKey, function) <-
    case transform of
      Syn.CompThen _ function' -> pure (False, Nothing, function')
      Syn.CompThenBy _ function' key -> pure (False, Just key, function')
      Syn.CompGroupUsing _ function' -> pure (True, Nothing, function')
      Syn.CompGroupByUsing _ key function' -> pure (True, Just key, function')
      _ -> failValue ("statement is not a transform statement: " <> take 80 (show transform))
  keys <- mapM requiredBinderKey (compStmtBinderNames prefix)
  unless (length keys == length binderTypes) $
    failValue ("transform statement has " <> show (length keys) <> " variables and " <> show (length binderTypes) <> " types")
  let variables = zip keys binderTypes
  tupleListType <- listTypeFromElement tupleType
  convertedTupleType <- convertCheckedType tupleType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let tupleNil = ExTyApp (ExVar nilName) convertedTupleType
      tupleCons = ExTyApp (ExVar consName) convertedTupleType
      tuple = do
        locals <- gets vsLocals
        values <-
          mapM
            ( \(key, _) -> case Map.lookup key locals of
                Just (binder, _) -> pure (ExVar (binderName binder))
                Nothing -> failValue ("transform statement variable is not in scope: " <> show key)
            )
            variables
        recTupleValue tupleType binderTypes values
  prefixList <- desugarListCompStatements tupleType tupleCons tuple prefix tupleNil
  keyFunctions <-
    case maybeKey of
      Nothing -> pure []
      Just key -> do
        argument <- freshBinder "_list_comp_key" tupleType
        (binds, locals) <- recTupleSelections argument tupleType variables
        key' <- withLocals locals (desugarExpr key)
        pure [ExLam argument (foldr ExLet key' binds)]
  function' <- desugarExpr function
  let transformed = foldl ExApp function' (keyFunctions <> [prefixList])
      itemType
        | isGroup = tupleListType
        | otherwise = tupleType
  transformedType <- listTypeFromElement itemType
  resultListType <- listTypeFromElement resultElementType
  resultType <- convertCheckedType resultListType
  loopFunction <- freshBinder "_list_comp" (TcFunTy transformedType resultListType)
  argument <- freshBinder "_list_comp_list" transformedType
  item <- freshBinder "_list_comp_item" itemType
  items <- freshBinder "_list_comp_tail" transformedType
  caseBinder <- freshBinder "_list_comp_scrut" transformedType
  let recursiveCall = ExApp (ExVar (binderName loopFunction)) (ExVar (binderName items))
  (binds, locals) <-
    if isGroup
      then mapAndUnzipM (groupVariable item tupleType variables) [0 .. length variables - 1]
      else recTupleSelections item tupleType variables
  success <- withLocals locals (desugarListCompStatements resultElementType cons body suffix recursiveCall)
  let loop =
        caseFromList
          (ExVar (binderName argument))
          (Just caseBinder)
          resultType
          [ Alt (AltData nilName) [] [] rest,
            Alt (AltData consName) [] [item, items] (foldr ExLet success binds)
          ]
  pure (ExRec [Bind loopFunction (ExLam argument loop)] (ExApp (ExVar (binderName loopFunction)) transformed))

-- | Bind one variable after a group statement to the list of its values in
-- the group: @v = map sel group@.
groupVariable :: Binder -> TcType -> [(Entity, TcType)] -> Int -> ValueM (Bind, (Entity, (Binder, TcType)))
groupVariable group tupleType variables index = do
  let (key, ty) = variables !! index
  tupleListType <- listTypeFromElement tupleType
  valueListType <- listTypeFromElement ty
  convertedType <- convertCheckedType ty
  convertedListType <- convertCheckedType valueListType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  mapFunction <- freshBinder "_list_comp_map" (TcFunTy tupleListType valueListType)
  argument <- freshBinder "_list_comp_group" tupleListType
  element <- freshBinder "_list_comp_element" tupleType
  elements <- freshBinder "_list_comp_elements" tupleListType
  caseBinder <- freshBinder "_list_comp_group_scrut" tupleListType
  (selectionBinds, selectionLocals) <- recTupleSelections element tupleType variables
  selected <-
    case lookup key selectionLocals of
      Just (binder, _) -> pure (foldr ExLet (ExVar (binderName binder)) selectionBinds)
      Nothing -> failValue ("group variable has no selection: " <> show key)
  let nil = ExTyApp (ExVar nilName) convertedType
      cons = ExTyApp (ExVar consName) convertedType
      recursiveCall = ExApp (ExVar (binderName mapFunction)) (ExVar (binderName elements))
      body =
        caseFromList
          (ExVar (binderName argument))
          (Just caseBinder)
          convertedListType
          [ Alt (AltData nilName) [] [] nil,
            Alt (AltData consName) [] [element, elements] (ExApp (ExApp cons selected) recursiveCall)
          ]
  variable <- freshBinder "_list_comp_var" valueListType
  let value = ExRec [Bind mapFunction (ExLam argument body)] (ExApp (ExVar (binderName mapFunction)) (ExVar (binderName group)))
  pure (Bind variable value, (key, (variable, valueListType)))

desugarListCompPlain :: TcType -> Expr -> ValueM Expr -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompPlain resultElementType cons body statements rest =
  case statements of
    [] -> do
      body' <- body
      pure (ExApp (ExApp cons body') rest)
    statement : remaining ->
      case statement of
        Syn.CompSourceSpan _ inner -> desugarListCompStatements resultElementType cons body (inner : remaining) rest
        Syn.CompGen _ pattern' source ->
          desugarListCompGenerator resultElementType cons body pattern' source remaining rest
        Syn.CompGuard _ guard -> do
          success <- desugarListCompStatements resultElementType cons body remaining rest
          desugarListCompGuard resultElementType guard success rest
        Syn.CompLetDecls _ declarations ->
          desugarLocalDecls declarations (listTypeFromElement resultElementType) (desugarListCompStatements resultElementType cons body remaining rest)
        unsupported -> failValue ("unsupported list comprehension statement: " <> take 80 (show unsupported))

desugarListCompGenerator :: TcType -> Expr -> ValueM Expr -> Syn.Pattern -> Syn.Expr -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompGenerator resultElementType cons body pattern' source remaining rest = do
  sourceType <- requiredExprType source
  sourceElementType <- listElementType "list comprehension generator" sourceType
  resultListType <- listTypeFromElement resultElementType
  function <- freshBinder "_list_comp" (TcFunTy sourceType resultListType)
  argument <- freshBinder "_list_comp_list" sourceType
  item <- freshPatternBinder pattern' sourceElementType
  items <- freshBinder "_list_comp_tail" sourceType
  caseBinder <- freshBinder "_list_comp_scrut" sourceType
  resultType <- convertCheckedType resultListType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let recursiveCall = ExApp (ExVar (binderName function)) (ExVar (binderName items))
  -- A generator matches its pattern like any other pattern. An element
  -- that does not match goes on to the rest of the list.
  success <-
    desugarPatternWithFailure
      resultListType
      item
      sourceElementType
      pattern'
      (desugarListCompStatements resultElementType cons body remaining recursiveCall)
      (Just recursiveCall)
  source' <- desugarExpr source
  let loop =
        caseFromList
          (ExVar (binderName argument))
          (Just caseBinder)
          resultType
          [ Alt (AltData nilName) [] [] rest,
            Alt (AltData consName) [] [item, items] success
          ]
  pure (ExRec [Bind function (ExLam argument loop)] (ExApp (ExVar (binderName function)) source'))

desugarListCompGuard :: TcType -> Syn.Expr -> Expr -> Expr -> ValueM Expr
desugarListCompGuard resultElementType guard success failure = do
  guard' <- desugarExpr guard
  guardType <- requiredExprType guard
  binder <- freshBinder "_list_comp_guard" guardType
  resultType <- convertCheckedType =<< listTypeFromElement resultElementType
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  pure
    ( caseFromList
        guard'
        (Just binder)
        resultType
        [ Alt (AltData trueName) [] [] success,
          Alt (AltData falseName) [] [] failure
        ]
    )

listElementType :: String -> TcType -> ValueM TcType
listElementType label ty =
  case ty of
    TcTyCon tyCon [elementType]
      | tyConName tyCon == "[]" -> pure elementType
    _ -> failValue (label <> " does not have a checked list type: " <> show ty)

listTypeFromElement :: TcType -> ValueM TcType
listTypeFromElement elementType = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (TcTyCon (mkTyConWithOrigin package "GHC.Types" "[]" 1) [elementType])

-- | An arithmetic sequence applies its checked enumeration method to its
-- items. The type checker puts the checked type on the method name.
desugarArithSeq :: Syn.ArithSeq -> ValueM Expr
desugarArithSeq arithSeq =
  case Syn.arithSeqMethod arithSeq of
    Just method | Just _ <- syntaxResolved method -> do
      method' <- desugarCastMethod method
      arguments <- mapM desugarExpr (arithSeqArguments arithSeq)
      pure (foldl ExApp method' arguments)
    _ -> failValue "arithmetic sequence is missing its resolved method"

arithSeqArguments :: Syn.ArithSeq -> [Syn.Expr]
arithSeqArguments arithSeq =
  case arithSeq of
    Syn.ArithSeqSourceSpan _ inner -> arithSeqArguments inner
    Syn.ArithSeqFrom _ from -> [from]
    Syn.ArithSeqFromThen _ from thenExpression -> [from, thenExpression]
    Syn.ArithSeqFromTo _ from to -> [from, to]
    Syn.ArithSeqFromThenTo _ from thenExpression to -> [from, thenExpression, to]

-- | A Template Haskell quote such as @[| e |]@, @[t| ty |]@, or @'name@.
isTemplateHaskellQuote :: Syn.Expr -> Bool
isTemplateHaskellQuote expression =
  case expression of
    Syn.ETHExpQuote {} -> True
    Syn.ETHTypedQuote {} -> True
    Syn.ETHDeclQuote {} -> True
    Syn.ETHTypeQuote {} -> True
    Syn.ETHPatQuote {} -> True
    Syn.ETHNameQuote {} -> True
    Syn.ETHTypeNameQuote {} -> True
    _ -> False

-- | Template Haskell is not supported. A quote compiles to a call of
-- @raise#@ with a message, so code that only defines quotes still
-- compiles.
desugarTemplateHaskellQuote :: TcType -> ValueM Expr
desugarTemplateHaskellQuote quoteType = raiseErrorValue quoteType "TH is unsupported"

-- | Quasi-quotes are not supported. A quasi-quote expression compiles to
-- a call of @raise#@ with a message, so code that only defines
-- quasi-quotes still compiles.
desugarQuasiQuote :: TcType -> ValueM Expr
desugarQuasiQuote quoteType = raiseErrorValue quoteType "quasi-quoting is unsupported"

-- | @raise# \@rep \@String \@ty message@: a value of any type that throws
-- when it is forced.
raiseErrorValue :: TcType -> Text -> ValueM Expr
raiseErrorValue resultType message = do
  convertedResult <- convertCheckedType resultType
  representation <- checkedRuntimeRep resultType
  raiseName <- primitiveName "GHC.Prim" "raise#" SortValue
  listName <- primitiveName "GHC.Types" "[]" SortTypeConstructor
  charName <- primitiveName "GHC.Types" "Char" SortTypeConstructor
  messageValue <- desugarStringValue message
  let stringType = TyApp (TyCon listName) (TyCon charName)
      raise = foldl ExTyApp (ExVar raiseName) [representation, stringType, convertedResult]
  pure (ExApp raise messageValue)

desugarUnboxedSum :: TcAnnotation -> Int -> Int -> Syn.Expr -> ValueM Expr
desugarUnboxedSum annotation alternative arity payload = do
  let types = tcAnnTypeArgs annotation
  unless (length types == arity) $
    failValue "unboxed sum annotation has an invalid alternative count"
  representations <- mapM checkedRuntimeRep types
  converted <- mapM convertCheckedType types
  constructor <- primitiveName "GHC.Types" (unboxedSumDataConName (alternative + 1) arity) SortDataConstructor
  argument <- desugarExpr payload
  pure (ExApp (foldl ExTyApp (ExVar constructor) (representations <> converted)) argument)

desugarTuple :: TcAnnotation -> Syn.TupleFlavor -> [Maybe Syn.Expr] -> ValueM Expr
desugarTuple annotation flavor elements = do
  let elementTypes = tcAnnTypeArgs annotation
  unless (length elementTypes == length elements) $
    failValue ("tuple annotation has " <> show (length elementTypes) <> " element types for " <> show (length elements) <> " fields")
  convertedTypes <- mapM convertCheckedType elementTypes
  convertedElements <- zipWithM desugarTupleElement elementTypes elements
  representationTypes <-
    case flavor of
      Syn.Boxed -> pure []
      Syn.Unboxed -> mapM checkedRuntimeRep elementTypes
  let arity = length elements
  constructorName <- tupleConstructorName annotation flavor arity
  let constructor = ExVar constructorName
      applied = foldl ExApp (foldl ExTyApp constructor (representationTypes <> convertedTypes)) (map fst convertedElements)
  pure (foldr ExLam applied (concatMap snd convertedElements))

desugarTupleElement :: TcType -> Maybe Syn.Expr -> ValueM (Expr, [Binder])
desugarTupleElement _ (Just expression) = (,[]) <$> desugarExpr expression
desugarTupleElement ty Nothing = do
  binder <- freshBinder "_tuple_section" ty
  pure (ExVar (binderName binder), [binder])

tupleConstructorName :: TcAnnotation -> Syn.TupleFlavor -> Int -> ValueM Name
tupleConstructorName annotation flavor arity = do
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  pure (Name constructorText SortDataConstructor (origin primPackage))
  where
    constructorText = tupleConstructorText flavor arity
    origin primPackage =
      case sectionResultType (tcAnnType annotation) of
        TcTyCon tyCon _ -> OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)
        _ ->
          case flavor of
            Syn.Boxed -> OriginTop (PackageId "") "GHC.Tuple"
            Syn.Unboxed -> OriginTop primPackage "GHC.Types"
    -- A tuple section has a function type whose result is the tuple.
    sectionResultType ty =
      case ty of
        TcFunTy _ result -> sectionResultType result
        _ -> ty

-- | Desugar @proc pat -> cmd@ as
--
-- > arr (\x -> case x of pat -> (env, ())) >>> cmd'
--
-- The value of the arrow @cmd'@ cannot depend on the variables of the
-- pattern, because an arrow is a value and not a function of its input.
-- Thus the variables go through the arrows as a value: the environment.
-- For the arrow type @a@, a command with the environment type @env@, the
-- stack type @stk@, and the result type @c@ becomes an arrow of the type
-- @a (env, stk) c@. Each expression of the command becomes a function of
-- the environment.
--
-- The environment has all the variables of the command that are in scope,
-- as nested pairs that end in a unit value. GHC keeps only the variables
-- that the subsequent commands use.
desugarProc :: Syn.TcProc -> Syn.ProcMethods -> Syn.Pattern -> Syn.Cmd -> ValueM Expr
desugarProc checked methods pattern' command = do
  outer <- Map.keysSet <$> gets vsLocals
  env <- arrowEnv outer (Syn.tcProcArrow checked) (Syn.tcProcUnit checked) (Syn.tcProcPair checked) (Syn.tcProcEither checked) methods
  inputType <- requiredPatternType pattern'
  resultType <- cmdResultType command
  input <- freshPatternBinder pattern' inputType
  specs <- patternBinderSpecs pattern'
  withCmdVariables specs $ do
    variables <- cmdVariables env
    let commandInput = cmdInputType env variables (arrowUnitType env)
    entry <-
      desugarDoPattern commandInput input inputType pattern' $ do
        environment <- cmdEnvironmentValue env variables
        unit <- arrowUnitValue env
        arrowPairValue env (environment, cmdEnvironmentType env variables) (unit, arrowUnitType env)
    entryArrow <- arrowArrValue env inputType commandInput (ExLam input entry)
    command' <- desugarCmd env command
    arrowComposeValue env inputType commandInput resultType entryArrow command'

-- | Desugar the checked methods of one arrow type.
arrowEnv :: Set Entity -> TcType -> TcType -> TyCon -> Maybe TyCon -> Syn.ProcMethods -> ValueM ArrowEnv
arrowEnv outer arrowTy unitTy pairTyCon eitherTyCon methods = do
  arr <- desugarExpr (Syn.procArr methods)
  compose <- desugarExpr (Syn.procCompose methods)
  first <- desugarExpr (Syn.procFirst methods)
  app <- traverse desugarExpr (Syn.procApp methods)
  loop <- traverse desugarExpr (Syn.procLoop methods)
  choice <-
    case (Syn.procChoice methods, eitherTyCon) of
      (Just (Syn.ProcChoice method left right), Just tyCon) ->
        Just <$> ((,,,tyCon) <$> desugarExpr method <*> desugarExpr left <*> desugarExpr right)
      _ -> pure Nothing
  pure
    ArrowEnv
      { arrowType = arrowTy,
        arrowUnitType = unitTy,
        arrowPairTyCon = pairTyCon,
        arrowArr = arr,
        arrowCompose = compose,
        arrowFirst = first,
        arrowApp = app,
        arrowLoop = loop,
        arrowChoice = choice,
        arrowOuterLocals = outer
      }

-- | The type @a input output@.
arrowOfType :: ArrowEnv -> TcType -> TcType -> TcType
arrowOfType env input = Tc.mkAppTy (Tc.mkAppTy (arrowType env) input)

arrowPairValue :: ArrowEnv -> (Expr, TcType) -> (Expr, TcType) -> ValueM Expr
arrowPairValue env (left, leftType) (right, rightType) =
  recTupleValue (arrowPairType env leftType rightType) [leftType, rightType] [left, right]

arrowUnitValue :: ArrowEnv -> ValueM Expr
arrowUnitValue env = ExVar <$> recTupleConstructor (arrowUnitType env) 0

-- | @arr f@ for @f :: input -> output@.
arrowArrValue :: ArrowEnv -> TcType -> TcType -> Expr -> ValueM Expr
arrowArrValue env input output function = do
  method <- arrowMethod (arrowArr env) [input, output]
  pure (ExApp method function)

-- | @left >>> right@ for @left :: a input middle@ and @right :: a middle output@.
arrowComposeValue :: ArrowEnv -> TcType -> TcType -> TcType -> Expr -> Expr -> ValueM Expr
arrowComposeValue env input middle output left right = do
  method <- arrowMethod (arrowCompose env) [input, middle, output]
  pure (ExApp (ExApp method left) right)

-- | @first arrow@ for @arrow :: a input output@ beside a value of the type
-- @other@.
arrowFirstValue :: ArrowEnv -> TcType -> TcType -> TcType -> Expr -> ValueM Expr
arrowFirstValue env input output other arrow = do
  method <- arrowMethod (arrowFirst env) [input, output, other]
  pure (ExApp method arrow)

-- | Put variables of a command in scope for the code that makes the arrows
-- after their binder. That code is not in the scope of the binder itself.
-- Thus each function of the environment binds the variables again, and no
-- expression uses the binders that this function makes.
withCmdVariables :: [CmdVariable] -> ValueM a -> ValueM a
withCmdVariables specs action = do
  locals <- mapM (\(key, name, ty) -> (\binder -> (key, (binder, ty))) <$> freshBinder name ty) specs
  withLocals locals action

-- | The type @(env, stk)@ of the input of the arrow of a command.
cmdInputType :: ArrowEnv -> [CmdVariable] -> TcType -> TcType
cmdInputType env variables = arrowPairType env (cmdEnvironmentType env variables)

-- | The environment value of the variables, from the binders in scope.
cmdEnvironmentValue :: ArrowEnv -> [CmdVariable] -> ValueM Expr
cmdEnvironmentValue env variables =
  case variables of
    [] -> arrowUnitValue env
    (key, name, ty) : rest -> do
      (binder, _) <- lookupLocal key name
      rest' <- cmdEnvironmentValue env rest
      arrowPairValue env (ExVar (binderName binder), ty) (rest', cmdEnvironmentType env rest)

cmdResultType :: Syn.Cmd -> ValueM TcType
cmdResultType command = Syn.tcCmdResult . fst <$> cmdChecked command

-- | Desugar a command to an arrow of the type @a (env, stk) c@. The
-- environment has the variables of the command that are in scope.
desugarCmd :: ArrowEnv -> Syn.Cmd -> ValueM Expr
desugarCmd env command =
  case command of
    Syn.CmdSourceSpan _ inner -> desugarCmd env inner
    -- An operand of a control operator has the methods of its arrow type.
    Syn.CmdTop (Syn.TcCmdTop arrowTy methods eitherTyCon) inner -> do
      operandEnv <- arrowEnv (arrowOuterLocals env) arrowTy (arrowUnitType env) (arrowPairTyCon env) eitherTyCon methods
      desugarCmd operandEnv inner
    _ -> desugarCheckedCmd env command

desugarCheckedCmd :: ArrowEnv -> Syn.Cmd -> ValueM Expr
desugarCheckedCmd env command = do
  (Syn.TcCmd stackType resultType, inner) <- cmdChecked command
  variables <- cmdVariables env
  let inputType = cmdInputType env variables stackType
  case inner of
    Syn.CmdPar body -> desugarCmd env body
    -- > arr (\(env, _) -> argument) >>> arrow
    Syn.CmdArrApp arrow Syn.HsFirstOrderApp argument -> do
      argumentType <- requiredExprType argument
      function <- cmdFunction env variables stackType argumentType (\_ _ -> desugarExpr argument)
      argumentArrow <- arrowArrValue env inputType argumentType function
      arrow' <- desugarExpr arrow
      arrowComposeValue env inputType argumentType resultType argumentArrow arrow'
    -- > arr (\(env, _) -> (arrow, argument)) >>> app
    Syn.CmdArrApp arrow Syn.HsHigherOrderApp argument -> do
      app <- maybe (failValue "arrow application with -<< does not have its checked app method") pure (arrowApp env)
      argumentType <- requiredExprType argument
      let arrowValueType = arrowOfType env argumentType resultType
          pairType = arrowPairType env arrowValueType argumentType
      function <-
        cmdFunction env variables stackType pairType $ \_ _ -> do
          arrow' <- desugarExpr arrow
          argument' <- desugarExpr argument
          arrowPairValue env (arrow', arrowValueType) (argument', argumentType)
      pairArrow <- arrowArrValue env inputType pairType function
      app' <- arrowMethod app [argumentType, resultType]
      arrowComposeValue env inputType pairType resultType pairArrow app'
    Syn.CmdLet declarations body ->
      desugarCmdLet env variables stackType resultType declarations (desugarCmd env body)
    Syn.CmdDo statements -> desugarCmdStatements env resultType Nothing statements
    -- > arr (\input@(env, _) -> if condition then Left input else Right input) >>> (then' ||| else')
    Syn.CmdIf condition thenCommand elseCommand -> do
      thenCommand' <- desugarCmd env thenCommand
      elseCommand' <- desugarCmd env elseCommand
      (sumType, injections, branches) <- cmdChoice env resultType [(inputType, thenCommand'), (inputType, elseCommand')]
      (injectThen, injectElse) <-
        case injections of
          [injectThen, injectElse] -> pure (injectThen, injectElse)
          _ -> failValue "the choice of an if command does not have two branches"
      function <-
        cmdFunction env variables stackType sumType $ \input _ -> do
          condition' <- desugarExpr condition
          conditionType <- requiredExprType condition
          binder <- freshBinder "_if" conditionType
          sumType' <- convertCheckedType sumType
          trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
          falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
          thenInput <- injectThen (ExVar (binderName input))
          elseInput <- injectElse (ExVar (binderName input))
          pure (caseFromList condition' (Just binder) sumType' [Alt (AltData trueName) [] [] thenInput, Alt (AltData falseName) [] [] elseInput])
      choiceArrow <- arrowArrValue env inputType sumType function
      arrowComposeValue env inputType sumType resultType choiceArrow branches
    Syn.CmdCase scrutinee alternatives -> desugarCmdCase env variables stackType resultType scrutinee alternatives
    -- > arr (\(env, stk) -> (env, (argument, stk))) >>> inner'
    Syn.CmdApp body argument -> do
      argumentType <- requiredExprType argument
      let bodyStackType = arrowPairType env argumentType stackType
          bodyInputType = cmdInputType env variables bodyStackType
      function <-
        cmdFunction env variables stackType bodyInputType $ \_ stack -> do
          argument' <- desugarExpr argument
          environment <- cmdEnvironmentValue env variables
          bodyStack <- arrowPairValue env (argument', argumentType) (ExVar (binderName stack), stackType)
          arrowPairValue env (environment, cmdEnvironmentType env variables) (bodyStack, bodyStackType)
      pushArrow <- arrowArrValue env inputType bodyInputType function
      body' <- desugarCmd env body
      arrowComposeValue env inputType bodyInputType resultType pushArrow body'
    Syn.CmdLam patterns body -> desugarCmdLambda env variables stackType resultType patterns body
    -- The operator gets the arrow of each operand. Each operand has the
    -- environment of the command, so the operator gets that type.
    Syn.CmdInfix left operator right -> do
      operator' <- desugarExpr operator
      environmentType <- convertCheckedType (cmdEnvironmentType env variables)
      left' <- desugarCmd env left
      right' <- desugarCmd env right
      pure (ExApp (ExApp (ExTyApp operator' environmentType) left') right')
    unsupported -> failValue ("unsupported System FC arrow command: " <> take 80 (show unsupported))

-- | Desugar a command lambda. Each pattern takes one argument from the
-- stack:
--
-- > arr (\(env, (x, stk)) -> case x of pat -> (env', stk)) >>> body'
--
-- The environment @env'@ also has the variables of the pattern.
desugarCmdLambda :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> [Syn.Pattern] -> Syn.Cmd -> ValueM Expr
desugarCmdLambda env variables stackType resultType patterns body =
  case patterns of
    [] -> desugarCmd env body
    pattern' : rest -> do
      (argumentType, restType) <-
        case stackType of
          TcTyCon _ [argumentType, restType] -> pure (argumentType, restType)
          _ -> failValue ("command lambda does not have an argument on its stack: " <> show stackType)
      specs <- patternBinderSpecs pattern'
      withCmdVariables specs $ do
        variables' <- cmdVariables env
        let inputType = cmdInputType env variables stackType
            outputType = cmdInputType env variables' restType
        function <-
          cmdFunction env variables stackType outputType $ \_ stack ->
            arrowPairMatch env stack ("_cmd_argument", argumentType) ("_cmd_stack", restType) outputType $ \argument restStack ->
              desugarDoPattern outputType argument argumentType pattern' $ do
                environment <- cmdEnvironmentValue env variables'
                arrowPairValue env (environment, cmdEnvironmentType env variables') (ExVar (binderName restStack), restType)
        bindArrow <- arrowArrValue env inputType outputType function
        rest' <- desugarCmdLambda env variables' restType resultType rest body
        arrowComposeValue env inputType outputType resultType bindArrow rest'

-- | Desugar a case command as
--
-- > arr (\(env, stk) -> case scrutinee of pat1 -> In1 (env1, stk); ..) >>> (cmd1 ||| ..)
--
-- Each command of the alternatives is one branch. The variables of the
-- pattern, of the guards, and of the local declarations of a branch are
-- in its environment. The function @In@ of a branch makes the value of
-- the type @Either@ that selects the branch.
--
-- The match compiler makes the case expression. In the alternatives that
-- it gets, a variable stands for each command. See 'vsCmdBranches'.
desugarCmdCase :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> Syn.Expr -> [Syn.CaseAlt Syn.Cmd] -> ValueM Expr
desugarCmdCase env variables stackType resultType scrutinee alternatives = do
  results <- mapM alternativeBranches alternatives
  let alternatives' = map fst results
      leaves = concatMap snd results
      inputType = cmdInputType env variables stackType
  case leaves of
    -- With no command, the case expression gives the result.
    [] -> do
      function <- cmdFunction env variables stackType resultType (\_ _ -> desugarCase resultType scrutinee alternatives')
      arrowArrValue env inputType resultType function
    _ -> do
      branches <-
        mapM
          ( \(key, specs, command) ->
              withCmdVariables specs $ do
                branchVariables <- cmdVariables env
                command' <- desugarCmd env command
                pure (key, branchVariables, command')
          )
          leaves
      (sumType, injections, joined) <-
        cmdChoice env resultType [(cmdInputType env branchVariables stackType, command') | (_, branchVariables, command') <- branches]
      function <-
        cmdFunction env variables stackType sumType $ \_ stack -> do
          let branchValue (_, branchVariables, _) inject = do
                environment <- cmdEnvironmentValue env branchVariables
                input <- arrowPairValue env (environment, cmdEnvironmentType env branchVariables) (ExVar (binderName stack), stackType)
                inject input
              additions = Map.fromList [(key, (sumType, branchValue entry inject)) | (entry@(key, _, _), inject) <- zip branches injections]
          previous <- gets vsCmdBranches
          modify' (\state -> state {vsCmdBranches = Map.union additions previous})
          body <- desugarCase sumType scrutinee alternatives'
          modify' (\state -> state {vsCmdBranches = previous})
          pure body
      choiceArrow <- arrowArrValue env inputType sumType function
      arrowComposeValue env inputType sumType resultType choiceArrow joined
  where
    alternativeBranches (Syn.CaseAlt annotations pattern' rhs) = do
      patternSpecs <- patternBinderSpecs pattern'
      (rhs', leaves) <-
        case rhs of
          Syn.UnguardedRhs span' infos command maybeDecls -> do
            declSpecs <- maybe (pure []) localDeclSpecs maybeDecls
            (placeholder, leaf) <- branch (patternSpecs <> declSpecs) command
            pure (Syn.UnguardedRhs span' infos placeholder maybeDecls, [leaf])
          Syn.GuardedRhss span' infos guardedRhss maybeDecls -> do
            declSpecs <- maybe (pure []) localDeclSpecs maybeDecls
            guarded <-
              mapM
                ( \guardedRhs -> do
                    guardSpecs <- concat <$> mapM guardQualifierSpecs (Syn.guardedRhsGuards guardedRhs)
                    (placeholder, leaf) <- branch (patternSpecs <> declSpecs <> guardSpecs) (Syn.guardedRhsBody guardedRhs)
                    pure (guardedRhs {Syn.guardedRhsBody = placeholder}, leaf)
                )
                guardedRhss
            pure (Syn.GuardedRhss span' infos (map fst guarded) maybeDecls, map snd guarded)
      pure (Syn.CaseAlt annotations pattern' rhs', leaves)
    branch specs command = do
      Unique unique <- freshUnique
      let key = cmdBranchPrefix <> T.pack (show unique)
      pure (Syn.EVar (Syn.Name Nothing Syn.NameVarId key noSourceSpan Nothing Nothing Nothing), (key, specs, command))
    guardQualifierSpecs qualifier =
      case qualifier of
        Syn.GuardSourceSpan _ inner -> guardQualifierSpecs inner
        Syn.GuardExpr _ -> pure []
        Syn.GuardPat pattern' _ -> patternBinderSpecs pattern'
        Syn.GuardLet declarations -> localDeclSpecs declarations

-- | Desugar local declarations before a command as
--
-- > arr (\(env, stk) -> let decls in (env', stk)) >>> rest
--
-- where @env'@ also has the variables of the declarations.
desugarCmdLet :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> [Syn.Decl] -> ValueM Expr -> ValueM Expr
desugarCmdLet env variables stackType resultType declarations rest = do
  specs <- localDeclSpecs declarations
  withCmdVariables specs $ do
    variables' <- cmdVariables env
    let inputType = cmdInputType env variables stackType
        outputType = cmdInputType env variables' stackType
    function <-
      cmdFunction env variables stackType outputType $ \_ stack ->
        desugarLocalDecls declarations (pure outputType) $ do
          environment <- cmdEnvironmentValue env variables'
          arrowPairValue env (environment, cmdEnvironmentType env variables') (ExVar (binderName stack), stackType)
    bindArrow <- arrowArrValue env inputType outputType function
    rest' <- rest
    arrowComposeValue env inputType outputType resultType bindArrow rest'

-- | Desugar the statements of a do command. The stack of a do command is
-- empty.
--
-- Without an end, the last statement gives the result. With an end, the
-- end gives the arrow that comes after the last statement. Its input has
-- the environment of that point. A @rec@ statement uses the end.
desugarCmdStatements :: ArrowEnv -> TcType -> Maybe (ValueM Expr) -> [Syn.DoStmt Syn.Cmd] -> ValueM Expr
desugarCmdStatements env resultType end statements =
  case (statements, end) of
    ([], Just finish) -> finish
    ([], Nothing) -> failValue "do command has no statements"
    ([statement], Nothing) ->
      case peelDoStatement statement of
        Syn.DoExpr _ body -> desugarCmd env body
        other -> failValue ("invalid final statement of a do command: " <> take 80 (show other))
    (statement : rest, _) -> do
      let continue = desugarCmdStatements env resultType end rest
      case peelDoStatement statement of
        Syn.DoLetDecls declarations -> do
          variables <- cmdVariables env
          desugarCmdLet env variables (arrowUnitType env) resultType declarations continue
        Syn.DoExpr _ body -> desugarCmdBind env resultType Nothing body continue
        Syn.DoBind _ pattern' body -> desugarCmdBind env resultType (Just pattern') body continue
        Syn.DoRecStmt _ _ inner -> desugarCmdRec env resultType inner continue
        other -> failValue ("unsupported statement of a do command: " <> take 80 (show other))

-- | Desugar a @rec@ statement of a do command as
--
-- > loop (arr (\((env, ()), ~knot) -> (env', ())) >>> stmts' >>> arr (\input@(env', ()) -> (input, knot))) >>> rest
--
-- The environment @env'@ also has the variables of the group. The value
-- @knot@ has the variables of the group. The @loop@ method gives the knot
-- of the end back to the start. The first arrow takes each variable from
-- the knot through a lazy binding, so it does not force the knot.
desugarCmdRec :: ArrowEnv -> TcType -> [Syn.DoStmt Syn.Cmd] -> ValueM Expr -> ValueM Expr
desugarCmdRec env resultType inner rest = do
  loop <- maybe (failValue "rec statement of a do command does not have its checked loop method") pure (arrowLoop env)
  variables <- cmdVariables env
  specs <- List.nubBy (\(left, _, _) (right, _, _) -> left == right) <$> cmdRecSpecs inner
  let unitType = arrowUnitType env
      environmentType = cmdEnvironmentType env variables
      inputType = cmdInputType env variables unitType
      groupKeys = Set.fromList [key | (key, _, _) <- specs]
  withCmdVariables specs $ do
    groupVariables <- cmdVariables env
    let knotVariables = [variable | variable@(key, _, _) <- groupVariables, Set.member key groupKeys]
        knotType = cmdEnvironmentType env knotVariables
        groupInput = cmdInputType env groupVariables unitType
        loopInput = arrowPairType env inputType knotType
        loopOutput = arrowPairType env groupInput knotType
        groupInputValue = do
          environment <- cmdEnvironmentValue env groupVariables
          unit <- arrowUnitValue env
          arrowPairValue env (environment, cmdEnvironmentType env groupVariables) (unit, unitType)
    entry <- do
      loopBinder <- freshBinder "_rec_input" loopInput
      matched <-
        arrowPairMatch env loopBinder ("_cmd_input", inputType) ("_rec_knot", knotType) groupInput $ \input knot ->
          arrowPairMatch env input ("_cmd_env", environmentType) ("_cmd_stack", unitType) groupInput $ \environment _ ->
            withCmdEnvironment env variables environment groupInput $ do
              (binds, locals) <- cmdKnotSelections env knot knotVariables
              value <- withLocals locals groupInputValue
              pure (foldr ExLet value binds)
      pure (ExLam loopBinder matched)
    entryArrow <- arrowArrValue env loopInput groupInput entry
    let finish = do
          function <-
            cmdFunction env groupVariables unitType loopOutput $ \input _ -> do
              knot <- cmdEnvironmentValue env knotVariables
              arrowPairValue env (ExVar (binderName input), groupInput) (knot, knotType)
          arrowArrValue env groupInput loopOutput function
    body <- desugarCmdStatements env loopOutput (Just finish) inner
    looped <- arrowComposeValue env loopInput groupInput loopOutput entryArrow body
    loop' <- arrowMethod loop [inputType, groupInput, knotType]
    rest' <- rest
    arrowComposeValue env inputType groupInput resultType (ExApp loop' looped) rest'

-- | The variables that the statements of a @rec@ statement bind.
cmdRecSpecs :: [Syn.DoStmt Syn.Cmd] -> ValueM [CmdVariable]
cmdRecSpecs statements = concat <$> mapM statementSpecs statements
  where
    statementSpecs statement =
      case peelDoStatement statement of
        Syn.DoBind _ pattern' _ -> patternBinderSpecs pattern'
        Syn.DoLetDecls declarations -> localDeclSpecs declarations
        Syn.DoRecStmt _ _ inner -> cmdRecSpecs inner
        _ -> pure []

-- | Bind each variable of a knot lazily to its field of the knot value.
-- The knot value has the type of an environment of the variables.
cmdKnotSelections :: ArrowEnv -> Binder -> [CmdVariable] -> ValueM ([Bind], [(Entity, (Binder, TcType))])
cmdKnotSelections env knot variables =
  case variables of
    [] -> pure ([], [])
    (key, name, ty) : rest -> do
      let restType = cmdEnvironmentType env rest
          select resultType field = arrowPairMatch env knot (name, ty) ("_rec_knot", restType) resultType (\value restKnot -> pure (ExVar (binderName (field value restKnot))))
      variable <- freshBinder name ty
      restKnot <- freshBinder "_rec_knot" restType
      variableValue <- select ty const
      restValue <- select restType (\_ second -> second)
      (binds, locals) <- cmdKnotSelections env restKnot rest
      pure (Bind variable variableValue : Bind restKnot restValue : binds, (key, (variable, ty)) : locals)

-- | Desugar a bind statement or an expression statement of a do command as
--
-- > arr (\input@(env, ()) -> (input, env))
-- >   >>> first cmd'
-- >   >>> arr (\(value, env) -> case value of pat -> (env', ()))
-- >   >>> rest
--
-- The first arrow keeps a copy of the environment beside the input of the
-- command. The third arrow binds the pattern and makes the environment
-- @env'@, which also has the variables of the pattern.
desugarCmdBind :: ArrowEnv -> TcType -> Maybe Syn.Pattern -> Syn.Cmd -> ValueM Expr -> ValueM Expr
desugarCmdBind env resultType pattern' body rest = do
  variables <- cmdVariables env
  itemType <- cmdResultType body
  let unitType = arrowUnitType env
      environmentType = cmdEnvironmentType env variables
      inputType = cmdInputType env variables unitType
      keptType = arrowPairType env inputType environmentType
      boundType = arrowPairType env itemType environmentType
  keep <- do
    input <- freshBinder "_cmd_input" inputType
    matched <-
      arrowPairMatch env input ("_cmd_env", environmentType) ("_cmd_stack", unitType) keptType $ \environment _ ->
        arrowPairValue env (ExVar (binderName input), inputType) (ExVar (binderName environment), environmentType)
    pure (ExLam input matched)
  keepArrow <- arrowArrValue env inputType keptType keep
  body' <- desugarCmd env body
  bodyArrow <- arrowFirstValue env inputType itemType environmentType body'
  specs <- maybe (pure []) patternBinderSpecs pattern'
  withCmdVariables specs $ do
    variables' <- cmdVariables env
    let outputType = cmdInputType env variables' unitType
    bind <- do
      bound <- freshBinder "_cmd_bound" boundType
      matched <-
        arrowPairMatch env bound ("_cmd_value", itemType) ("_cmd_env", environmentType) outputType $ \value environment ->
          withCmdEnvironment env variables environment outputType $ do
            let output = do
                  environment' <- cmdEnvironmentValue env variables'
                  unit <- arrowUnitValue env
                  arrowPairValue env (environment', cmdEnvironmentType env variables') (unit, unitType)
            case pattern' of
              Just bindPattern -> desugarDoPattern outputType value itemType bindPattern output
              Nothing -> output
      pure (ExLam bound matched)
    bindArrow <- arrowArrValue env boundType outputType bind
    rest' <- rest
    afterBody <- arrowComposeValue env boundType outputType resultType bindArrow rest'
    afterKeep <- arrowComposeValue env keptType boundType resultType bodyArrow afterBody
    arrowComposeValue env inputType keptType resultType keepArrow afterKeep

-- | Desugar the statements of a @do@ block whose type the type checker
-- annotated on the block. The type of the block is the type of every
-- statement suffix, so a @let@ statement takes it as the type of its body.
-- Inferring that type from the final statement instead would look up locals
-- that later statements bind and that are not in scope yet.
desugarDo :: TcType -> [Syn.DoStmt Syn.Expr] -> ValueM Expr
desugarDo resultType = desugarDoStatements resultType Nothing

-- | Desugar do statements. When the end is given, the statements are the
-- body of a recursive group and the end follows the last statement.
desugarDoStatements :: TcType -> Maybe (ValueM Expr) -> [Syn.DoStmt Syn.Expr] -> ValueM Expr
desugarDoStatements resultType end statements =
  case (statements, end) of
    ([], Just finish) -> finish
    ([], Nothing) -> failValue "do block has no statements"
    ([statement], Nothing) ->
      case peelDoStatement statement of
        Syn.DoExpr _ body -> desugarExpr body
        other -> failValue ("invalid final do statement: " <> take 80 (show other))
    (statement : rest, _) ->
      case peelDoStatement statement of
        Syn.DoLetDecls declarations -> do
          desugarLocalDecls declarations (pure resultType) continue
        Syn.DoBind methods pattern' action -> do
          Syn.DoBindMethods methodName failName <- maybe (failValue "bind statement has no checked >>= method") pure methods
          annotation <- requiredSyntaxAnnotation methodName
          bind <- desugarCastMethod methodName
          action' <- desugarExpr action
          failure <- doBindFailure statement pattern' failName
          continuation <- desugarDoPatternContinuation methodName annotation pattern' failure continue
          pure (ExApp (ExApp bind action') continuation)
        Syn.DoExpr maybeMethod action -> do
          methodName <- maybe (failValue "expression statement has no checked >> method") pure maybeMethod
          method <- desugarCastMethod methodName
          action' <- desugarExpr action
          ExApp (ExApp method action') <$> continue
        Syn.DoRecStmt _ methods inner -> desugarRecStmt statement methods inner continue
        Syn.DoSourceSpan {} -> failValue "do statement keeps an annotation after peeling"
        Syn.DoRecKnot {} -> failValue "do statement keeps an annotation after peeling"
      where
        continue = desugarDoStatements resultType end rest

-- | The continuation of a bind statement. The failure expression, when the
-- type checker gives one, is the default alternative of the pattern match.
--
-- The lambda binder has the argument type of the continuation that the
-- method takes. The type checker can put a cast before the pattern, for
-- example when a given equality changes the type of the bound value. Then
-- the pattern type is the cast target. The pattern type is also not always
-- the type of the value: in @~P{ f = x } <- m@ with a record pattern
-- synonym @P@, the lazy pattern has the type of the builder of @P@.
desugarDoPatternContinuation :: Syn.Name -> TcAnnotation -> Syn.Pattern -> Maybe Expr -> ValueM Expr -> ValueM Expr
desugarDoPatternContinuation methodName annotation pattern' failure rest = do
  ty <- doBindArgumentType methodName annotation
  binder <- freshPatternBinder pattern' ty
  locals <- directPatternBindings pattern' binder ty
  case locals of
    Just bindings -> ExLam binder <$> withLocals bindings rest
    Nothing -> do
      resultType <- doBindResultType annotation
      body <- desugarPatternWithFailure resultType binder ty pattern' rest failure
      pure (ExLam binder body)

-- | The call of @fail@ that a bind statement makes when its pattern does
-- not match, when the type checker kept the method. The message has the
-- text and the span of GHC 9.2 and later: the span of the pattern, or else
-- the span of the statement.
doBindFailure :: Syn.DoStmt Syn.Expr -> Syn.Pattern -> Maybe Syn.Name -> ValueM (Maybe Expr)
doBindFailure statement pattern' failName =
  case failName of
    Just name
      | Just _ <- nameAnnotation name,
        Just _ <- syntaxResolved name -> do
          method' <- desugarCastMethod name
          location <- renderSpan (patternSourceSpan pattern' <|> doStmtSourceSpan statement)
          message <- desugarStringValue ("Pattern match failure in 'do' block" <> maybe "" (" at " <>) location)
          pure (Just (ExApp method' message))
    _ -> pure Nothing

patternSourceSpan :: Syn.Pattern -> Maybe Syn.SourceSpan
patternSourceSpan pattern' =
  case pattern' of
    Syn.PSourceSpan span' _ -> Syn.knownSourceSpan span'
    _ -> Nothing

doStmtSourceSpan :: Syn.DoStmt body -> Maybe Syn.SourceSpan
doStmtSourceSpan statement =
  case statement of
    Syn.DoSourceSpan annotation inner -> Syn.knownSourceSpan annotation <|> doStmtSourceSpan inner
    Syn.DoRecKnot _ inner -> doStmtSourceSpan inner
    _ -> Nothing

-- | Desugar a @rec@ statement as
--
-- > mfix (\knot -> let vs = knot in do { stmts; return vs }) >>= \result -> let vs = result in rest
--
-- where @vs@ are the knot variables in the order of 'recStmtBinderNames'.
-- The knot variables are all the group variables, but a
-- 'RecKnotVariables' annotation can give fewer.
-- The type checker gives the checked methods and a tuple annotation, see
-- 'inferRecStmt'. The variables come out of the tuple through lazy
-- bindings, so the knot is not forced before a variable is used. A let
-- statement can generalize a variable. Then @return vs@ applies it to the
-- types and the evidence of its knot occurrence.
desugarRecStmt :: Syn.DoStmt Syn.Expr -> Maybe Syn.DoRecMethods -> [Syn.DoStmt Syn.Expr] -> ValueM Expr -> ValueM Expr
desugarRecStmt statement methods inner rest = do
  let (maybeTuple, knotOccurrences) = recStmtAnnotations statement
  tupleAnnotation <- maybe (failValue "rec statement has no checked tuple annotation") pure maybeTuple
  Syn.DoRecMethods mfixName returnName bindName <- maybe (failValue "rec statement has no checked methods") pure methods
  mfix <- desugarCastMethod mfixName
  returnMethod <- desugarCastMethod returnName
  bind <- desugarCastMethod bindName
  innerType <-
    case tcAnnTermArgTypes tupleAnnotation of
      [ty] -> pure ty
      _ -> failValue "rec statement tuple annotation has no block type"
  let tupleType = tcAnnType tupleAnnotation
      binderTypes = tcAnnTypeArgs tupleAnnotation
  groupKeys <- mapM requiredBinderKey (recStmtBinderNames inner)
  let keys = maybe groupKeys (\knotKeys -> filter (`Set.member` knotKeys) groupKeys) (recStmtKnotVariables statement)
  unless (length keys == length binderTypes) $
    failValue ("rec statement has " <> show (length keys) <> " variables and " <> show (length binderTypes) <> " types")
  let variables = zip keys binderTypes
      finish = do
        locals <- gets vsLocals
        values <-
          mapM
            ( \(key, _) -> case Map.lookup key locals of
                Just (binder, _) -> case lookup key knotOccurrences of
                  Nothing -> pure (ExVar (binderName binder))
                  Just annotation -> do
                    types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
                    evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
                    desugarTermReference (binderName binder) types evidence (seqTermArgumentTypes annotation)
                Nothing -> failValue ("rec statement variable is not in scope: " <> show key)
            )
            variables
        tuple <- recTupleValue tupleType binderTypes values
        pure (ExApp returnMethod tuple)
  knot <- freshBinder "_rec_knot" tupleType
  (knotBinds, knotLocals) <- recTupleSelections knot tupleType variables
  body <- withLocals knotLocals (desugarDoStatements innerType (Just finish) inner)
  result <- freshBinder "_rec_result" tupleType
  (resultBinds, resultLocals) <- recTupleSelections result tupleType variables
  continuation <- withLocals resultLocals rest
  let knotFunction = ExLam knot (foldr ExLet body knotBinds)
      resultFunction = ExLam result (foldr ExLet continuation resultBinds)
  pure (ExApp (ExApp bind (ExApp mfix knotFunction)) resultFunction)

-- | The tuple annotation of a @rec@ statement, and the knot occurrence of
-- each generalized group variable.
recStmtAnnotations :: Syn.DoStmt Syn.Expr -> (Maybe TcAnnotation, [(Entity, TcAnnotation)])
recStmtAnnotations statement =
  case Syn.peelDoStmtSourceSpan statement of
    Syn.DoRecStmt (Just checked) _ _ ->
      (Just (toTcAnnotation (tcRecTuple checked)), [(key, toTcAnnotation occurrence) | (key, occurrence) <- tcRecKnotOccurrences checked])
    _ -> (Nothing, [])

-- | The knot variables that a 'RecKnotVariables' annotation of a @rec@
-- statement gives.
recStmtKnotVariables :: Syn.DoStmt Syn.Expr -> Maybe (Set.Set Entity)
recStmtKnotVariables statement =
  case statement of
    Syn.DoRecKnot (RecKnotVariables variables) _ -> Just variables
    Syn.DoSourceSpan _ inner -> recStmtKnotVariables inner
    _ -> Nothing

desugarDoPattern :: TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> ValueM Expr
desugarDoPattern resultType binder ty pattern' success =
  desugarPatternWithFailure resultType binder ty pattern' success Nothing

-- | Match the right-hand side of a pattern binding. A failed match raises
-- 'PatternMatchFail' with the span of the binding, as in GHC.
desugarBindingPattern :: Maybe Syn.SourceSpan -> TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> ValueM Expr
desugarBindingPattern span' resultType binder ty pattern' success = do
  failure <- withMatchContext "pattern binding" span' (takeMatchFallback resultType)
  desugarPatternWithFailure resultType binder ty pattern' success failure

-- | Match one binder against a pattern. The failure expression, when given,
-- is the default alternative of each constructor case.
desugarPatternWithFailure :: TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarPatternWithFailure resultType binder ty pattern' success failure = do
  (expanded, locals) <- expandLazyPattern binder ty pattern'
  withMatchLocals locals (desugarExpandedPatternWithFailure resultType binder ty expanded success failure)

-- | Expand lazy patterns before constructor and literal checks. Their
-- selectors force the scrutinee only when the body uses a bound variable.
desugarExpandedPatternWithFailure :: TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarExpandedPatternWithFailure resultType binder ty pattern' success failure =
  case pattern' of
    _
      | Just view <- overloadedListView pattern' ->
          desugarExpandedPatternWithFailure resultType binder ty view success failure
    _
      | Just name <- nPlusKPatternBinder pattern' -> do
          resultType' <- convertCheckedType resultType
          let failure' = fromMaybe (ExAbsurd (ExVar (binderName binder)) resultType') failure
          desugarNPlusKPattern resultType binder ty name pattern' failure' (`withLocals` success)
      | isOverloadedLiteralPattern pattern' -> do
          -- An overloaded literal compares with the equality
          -- method of its type, as in a function equation.
          test <- desugarOverloadedLiteralPatternTest (ExVar (binderName binder)) pattern'
          testBinder <- literalTestBinder "_literal_guard" pattern'
          resultType' <- convertCheckedType resultType
          trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
          falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
          -- An as-pattern around the literal, as @flag\@1@, binds the
          -- scrutinee.
          extra <- patternMatchBindings pattern' binder ty
          success' <- withMatchLocals (matchBinderLocals extra) success
          failure' <-
            case failure of
              Just failureExpression -> pure failureExpression
              Nothing -> do
                pure (ExAbsurd (ExVar (binderName binder)) resultType')
          pure
            ( caseFromList
                test
                (Just testBinder)
                resultType'
                [ Alt (AltData trueName) [] [] success',
                  Alt (AltData falseName) [] [] failure'
                ]
            )
    Syn.PTc (Syn.PatternType _) _
      | isJust (patternConstructorSourceName pattern') -> do
          -- A pattern synonym use keeps its own annotation, which has the
          -- type arguments of the use, even when it binds no type variables
          -- or evidence.
          maybePatSyn <- patternPatSyn pattern'
          case maybePatSyn of
            Just (info, checkedSynonym) -> desugarPatSynWithFailure resultType binder pattern' info checkedSynonym success failure
            -- A constructor keeps its annotation, which has the constructor
            -- result type. The scrutinee type can be an unreduced family
            -- application, and its arguments are not the arguments of a
            -- newtype axiom.
            Nothing -> desugarDoConstructorPattern resultType binder pattern' success failure
    -- The type checker can put a cast before a constructor pattern, for
    -- example when a given equality changes the scrutinee type. The match
    -- uses the cast target, as 'desugarDataPatterns' does.
    Syn.PTc (Syn.PatternCast (TcCastAnnotation (Just proof) target)) inner -> do
      casted <- freshBinder "_cast_scrut" target
      body <- desugarPatternWithFailure resultType casted target inner success failure
      withCoercion proof (\coercion -> pure (ExLet (Bind casted (ExCast (ExVar (binderName binder)) coercion)) body))
    Syn.PSourceSpan _ inner -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PTc _ inner -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PParen inner -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PStrict inner -> do
      body <- desugarPatternWithFailure resultType binder ty inner success failure
      forceDefaultPattern resultType binder inner body
    Syn.PTypeSig inner _ -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PVar name -> do
      locals <- binderEntry name binder ty
      withLocals locals success
    Syn.PWildcard -> success
    Syn.PAs name inner -> do
      locals <- binderEntry name binder ty
      withLocals locals (desugarPatternWithFailure resultType binder ty inner success failure)
    Syn.PView viewFunction inner -> do
      (applied, innerType) <- desugarViewApplication viewFunction binder
      viewBinder <- freshPatternBinder inner innerType
      body <- desugarPatternWithFailure resultType viewBinder innerType inner success failure
      pure (ExLet (Bind viewBinder applied) body)
    _ -> do
      -- The wrappers above are peeled off, so the pattern can have lost
      -- its checked type. A list pattern needs it for its synthesized
      -- tail.
      let typed =
            case patternType pattern' of
              Just _ -> pattern'
              Nothing -> Syn.PTc (Syn.PatternType (typePattern ty)) pattern'
      maybePatSyn <- patternPatSyn typed
      case maybePatSyn of
        Just (info, annotation) -> desugarPatSynWithFailure resultType binder typed info annotation success failure
        Nothing -> desugarDoConstructorPattern resultType binder typed success failure

desugarDoConstructorPattern :: TcType -> Binder -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoConstructorPattern resultType binder pattern' success failure = do
  maybeFamily <- doPatternFamily pattern'
  maybeNewtype <- doPatternNewtype pattern'
  case (maybeFamily, maybeNewtype) of
    (Just info, _) -> desugarDoFamilyPattern resultType binder pattern' info success failure
    (_, Just dataType) -> desugarDoNewtypePattern resultType binder pattern' dataType success failure
    _ -> desugarDoDataPattern resultType binder pattern' success failure

-- | A data-family pattern in a @do@ bind matches the representation type,
-- as in 'desugarFamilyPatterns': cast the bound value with the family
-- axiom, and for a newtype instance also with the representation axiom.
desugarDoFamilyPattern :: TcType -> Binder -> Syn.Pattern -> DataFamilyInstanceInfo -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoFamilyPattern resultType binder pattern' info success failure = do
  instanceType <- requiredPatternType pattern'
  instanceArguments <- familyInstanceArguments info instanceType
  axiomArguments <- familyAxiomArguments info instanceArguments
  let familyCoercion = CoAxiom (familyAxiomName info) axiomArguments
      scrutinee = ExVar (binderName binder)
  if dfiiIsNewtype info
    then do
      child <-
        case patternChildren pattern' of
          [fieldPattern] -> pure fieldPattern
          _ -> failValue ("newtype family do pattern does not have one field: " <> T.unpack (dfiiFamilyName info))
      childType <- requiredPatternType child
      field <- freshPatternBinder child childType
      let unwrapped = ExCast scrutinee (CoTrans familyCoercion (CoAxiom (familyRepresentationAxiomName info) axiomArguments))
      body <- desugarPatternWithFailure resultType field childType child success failure
      pure (ExLet (Bind field unwrapped) body)
    else do
      representationType <- convertCheckedType (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
      representation <- freshBinderFromType "_do_family" representationType
      body <- desugarDoDataPattern resultType representation pattern' success failure
      pure (ExLet (Bind representation (ExCast scrutinee familyCoercion)) body)

desugarDoDataPattern :: TcType -> Binder -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoDataPattern resultType binder pattern' success failure = do
  maybeInfo <- patternDataCon pattern'
  case maybeInfo of
    Just info
      | not (all (repIsStored . dcfiRep) (dciFields info)) ->
          desugarDoUnpackedPattern resultType binder pattern' info success failure
    _ -> desugarDoStoredPattern resultType binder pattern' success failure

-- | A constructor pattern in a @do@ bind or a pattern binding, where a
-- field is unpacked or cast. The alternative binds the representation
-- leaves, rebuilds each source field from them, and matches the subpatterns
-- against the rebuilt fields, as 'desugarRebuiltPatternGroup' does.
desugarDoUnpackedPattern :: TcType -> Binder -> Syn.Pattern -> DataConInfo -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoUnpackedPattern resultType binder pattern' info success failure = do
  substitution <- constructorPatternSubstitution pattern' info
  let reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
      children = patternChildren pattern'
      predicates = patternGivenPredicates pattern'
      typeVariables = patternTypeVariables pattern'
  when (length children /= length reps) $
    failValue ("unpacked do pattern field count does not match " <> T.unpack (dciName info))
  fieldTypes <- patternFieldTypes pattern' children
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    prepared <- prepareRebuiltFields (withFieldLabels children (map dcfiLabel (dciFields info))) fieldTypes reps
    let leafBinders = concatMap (\(leaves, _, _) -> leaves) prepared
        sourceBinders = map (\(_, source, _) -> source) prepared
        rebuilds = mapMaybe (\(_, _, binding) -> binding) prepared
    dictionaries <- mapM freshDictionaryBinder predicates
    constructor <- patternConstructor pattern'
    resultType' <- convertCheckedType resultType
    caseBinder <- freshBinderFromType "_do_scrut" (binderType binder)
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        $ do
          inner <- desugarDoChildPatterns resultType (zip3 sourceBinders fieldTypes children) success failure
          pure (foldr ExLet inner rebuilds)
    let defaultAlternatives = [Alt AltDefault [] [] failureExpression | Just failureExpression <- [failure]]
    pure (caseFromList (ExVar (binderName binder)) (Just caseBinder) resultType' (Alt constructor typeBinders (dictionaries <> leafBinders) body : defaultAlternatives))

desugarDoStoredPattern :: TcType -> Binder -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoStoredPattern resultType binder pattern' success failure = do
  let children = patternChildren pattern'
      predicates = patternGivenPredicates pattern'
  let typeVariables = patternTypeVariables pattern'
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    fieldTypes <- patternFieldTypes pattern' children
    fields <- zipWithM freshPatternBinder children fieldTypes
    dictionaries <- mapM freshDictionaryBinder predicates
    constructor <- patternConstructor pattern'
    resultType' <- convertCheckedType resultType
    caseBinder <- freshBinderFromType "_do_scrut" (binderType binder)
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        (desugarDoChildPatterns resultType (zip3 fields fieldTypes children) success failure)
    let defaultAlternatives = [Alt AltDefault [] [] failureExpression | Just failureExpression <- [failure]]
    pure (caseFromList (ExVar (binderName binder)) (Just caseBinder) resultType' (Alt constructor typeBinders (dictionaries <> fields) body : defaultAlternatives))

desugarDoChildPatterns :: TcType -> [(Binder, TcType, Syn.Pattern)] -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoChildPatterns resultType children success failure =
  case children of
    [] -> success
    (binder, ty, pattern') : rest ->
      desugarPatternWithFailure resultType binder ty pattern' (desugarDoChildPatterns resultType rest success failure) failure

doPatternFamily :: Syn.Pattern -> ValueM (Maybe DataFamilyInstanceInfo)
doPatternFamily pattern' =
  case patternConstructorSourceName pattern' of
    Just name -> familyConstructorData name
    Nothing -> pure Nothing

doPatternNewtype :: Syn.Pattern -> ValueM (Maybe DataTypeInfo)
doPatternNewtype pattern' = do
  facts <- gets vsFacts
  pure $ do
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    newtypeConstructorOf key facts

desugarDoNewtypePattern :: TcType -> Binder -> Syn.Pattern -> DataTypeInfo -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoNewtypePattern resultType binder pattern' dataType success failure = do
  child <-
    case patternChildren pattern' of
      [fieldPattern] -> pure fieldPattern
      _ -> failValue ("newtype do pattern does not have one field: " <> T.unpack (dtiName dataType))
  childType <- requiredPatternType child
  field <- freshPatternBinder child childType
  typeArguments <- newtypePatternArguments pattern'
  convertedArguments <- convertNewtypeAxiomArguments dataType typeArguments
  let tyCon = dtiTyCon dataType
      axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
      unwrapped = ExCast (ExVar (binderName binder)) (CoAxiom axiom convertedArguments)
  body <- desugarPatternWithFailure resultType field childType child success failure
  pure (ExLet (Bind field unwrapped) body)

-- | Force the value of a binder for a strict pattern. A refutable pattern
-- makes its own case, which forces the value. A default pattern makes no
-- case, so a case with one default alternative forces the value. This is
-- the same form that the match compiler makes for a strict lambda pattern.
forceDefaultPattern :: TcType -> Binder -> Syn.Pattern -> Expr -> ValueM Expr
forceDefaultPattern resultType binder pattern' body
  | not (patternIsDefault pattern') = pure body
  | otherwise = do
      resultType' <- convertCheckedType resultType
      caseBinder <- freshBinderFromType "_strict_scrut" (binderType binder)
      pure (caseFromList (ExVar (binderName binder)) (Just caseBinder) resultType' [Alt AltDefault [] [] body])

directPatternBindings :: Syn.Pattern -> Binder -> TcType -> ValueM (Maybe [(Entity, (Binder, TcType))])
directPatternBindings pattern' binder ty =
  case pattern' of
    Syn.PSourceSpan _ inner -> directPatternBindings inner binder ty
    Syn.PTc _ inner -> directPatternBindings inner binder ty
    Syn.PParen inner -> directPatternBindings inner binder ty
    Syn.PIrrefutable inner -> directPatternBindings inner binder ty
    Syn.PTypeSig inner _ -> directPatternBindings inner binder ty
    Syn.PVar name -> Just <$> binderEntry name binder ty
    Syn.PWildcard -> pure (Just [])
    Syn.PAs name inner -> do
      outer <- binderEntry name binder ty
      innerResult <- directPatternBindings inner binder ty
      pure ((outer <>) <$> innerResult)
    _ -> pure Nothing

peelDoStatement :: Syn.DoStmt body -> Syn.DoStmt body
peelDoStatement statement =
  case statement of
    Syn.DoSourceSpan _ inner -> peelDoStatement inner
    Syn.DoRecKnot _ inner -> peelDoStatement inner
    _ -> statement

-- | The argument type of the continuation of a checked @>>=@ method. When a
-- given equality made the method fit, the method name has a cast, and the
-- cast target has the type that the statement uses.
doBindArgumentType :: Syn.Name -> TcAnnotation -> ValueM TcType
doBindArgumentType methodName annotation =
  case Syn.nameCast methodName of
    Just (TcCastAnnotation (Just _) target) -> argumentOf target
    _ -> argumentOf (tcAnnType annotation)
  where
    argumentOf ty =
      case ty of
        TcFunTy _ (TcFunTy (TcFunTy argument _) _) -> pure argument
        _ -> failValue ("invalid checked >>= type: " <> show ty)

doBindResultType :: TcAnnotation -> ValueM TcType
doBindResultType annotation =
  case tcAnnType annotation of
    TcFunTy _ (TcFunTy (TcFunTy _ resultType) _) -> pure resultType
    ty -> failValue ("invalid checked >>= result type: " <> show ty)

desugarCase :: TcType -> Syn.Expr -> [Syn.CaseAlt Syn.Expr] -> ValueM Expr
desugarCase resultType scrutinee alternatives = do
  -- Take the context first: the scrutinee can have matches of its own.
  fallback <- takeMatchFallback resultType
  scrutinee' <- desugarExpr scrutinee
  scrutineeType <- requiredExprType scrutinee
  convertedType <- convertCheckedType scrutineeType
  case alternatives of
    [] -> do
      missingField <- missingFieldCall resultType scrutinee
      case missingField of
        Just call -> pure call
        Nothing -> do
          resultType' <- convertCheckedType resultType
          pure (ExAbsurd scrutinee' resultType')
    _ -> do
      let matches = map caseAlternativeMatch alternatives
      case scrutinee' of
        ExVar name -> desugarMatchArguments resultType fallback [Binder name convertedType] [scrutineeType] (map emptyMatchWork matches)
        _ -> do
          binder <- freshBinder "_case" scrutineeType
          body <- desugarMatchArguments resultType fallback [binder] [scrutineeType] (map emptyMatchWork matches)
          pure (ExLet (Bind binder scrutinee') body)

-- | The value of a field that a record construction leaves out. The type
-- checker gives it as an empty case on the character @\\0@, and the source
-- text of the character is the name of the field. A character literal of a
-- program always has a source text that starts with a quote. As in GHC, the
-- value calls @recConError@ with the location of the construction and the
-- name of the field.
missingFieldCall :: TcType -> Syn.Expr -> ValueM (Maybe Expr)
missingFieldCall resultType scrutinee =
  case peel scrutinee of
    Syn.EChar _ '\0' label
      | not ("'" `T.isPrefixOf` label) -> do
          function <- gets (recordConstructionErrorFunction . vsRuntimeErrors)
          location <- renderSpan =<< gets vsExprSpan
          case function of
            Just global -> runtimeErrorCall global resultType (fromMaybe "<unknown>" location <> "|" <> label)
            Nothing -> pure Nothing
    _ -> pure Nothing
  where
    peel expr =
      case expr of
        Syn.ESourceSpan _ inner -> peel inner
        Syn.ETc _ inner -> peel inner
        Syn.EParen inner -> peel inner
        _ -> expr

caseAlternativeMatch :: Syn.CaseAlt Syn.Expr -> Syn.Match
caseAlternativeMatch alternative =
  case alternative of
    Syn.CaseAlt annotations pattern' rhs ->
      (emptyMatch rhs)
        { Syn.matchSourceSpan = annotations,
          Syn.matchPats = [pattern']
        }

lambdaCaseAltMatch :: Syn.LambdaCaseAlt -> Syn.Match
lambdaCaseAltMatch alternative =
  (emptyMatch (Syn.lambdaCaseAltRhs alternative))
    { Syn.matchSourceSpan = Syn.lambdaCaseAltSourceSpan alternative,
      Syn.matchPats = Syn.lambdaCaseAltPats alternative
    }

desugarLocalDecls :: [Syn.Decl] -> ValueM TcType -> ValueM Expr -> ValueM Expr
desugarLocalDecls declarations bodyType body = do
  groups <- groupLocalValues declarations
  allocated <- mapM allocateLocal groups
  if all isImplicitParamAllocation allocated && not (null allocated)
    then desugarImplicitParamDecls allocated body
    else withLocals (concatMap allocationLocals allocated) $ do
      resultType <- bodyType
      bindGroups <- mapM desugarLocal allocated
      unlifted <- mapM allocationHasUnliftedBinder allocated
      forcedBody <- foldr (forceStrictPattern resultType) body allocated
      components <- liftEither (localBindingComponents (zip bindGroups unlifted))
      foldr wrapComponent (pure forcedBody) components
  where
    -- The span of the binder of each local binding without arguments.
    nameSpans =
      Map.fromList
        [ (Syn.unqualifiedNameText name, span')
        | declaration <- declarations,
          Syn.DeclValue (Syn.PatternBind _ pattern' _) <- [Syn.peelDeclSourceSpan declaration],
          Just name <- [barePatternBinder pattern'],
          Just span' <- [Syn.knownSourceSpan (Syn.unqualifiedNameSourceSpan name)]
        ]
    isImplicitParamAllocation allocation =
      case allocation of
        LocalImplicitParamAllocation {} -> True
        _ -> False
    wrapComponent component inner = do
      innerExpression <- inner
      case component of
        LocalRecursiveBinds binds -> pure (ExRec binds innerExpression)
        LocalLazyBinds binds -> pure (foldr ExLet innerExpression binds)
        LocalStrictBinds binds -> pure (foldr ExLet innerExpression binds)
    allocationHasUnliftedBinder allocation = do
      kinds <- valueKinds
      kindEnv <- gets (ceKindLookup . vsConvertEnv)
      let types =
            case allocation of
              LocalNamedAllocation _ _ ty _ _ -> [ty]
              LocalPatternAllocation _ _ _ rhsType binders _ -> rhsType : [ty | (_, _, ty) <- binders]
              LocalImplicitParamAllocation _ _ _ ty -> [ty]
      pure (any (Tc.isUnliftedTypeWith kinds kindEnv) types)
    allocateLocal (LocalNamedGroup group) = do
      let key = groupKey group
          name = groupName group
          ty = groupType group
      binder <- noteBinder (valueGroupSpans nameSpans group) =<< freshBinder name ty
      pure (LocalNamedAllocation key binder ty group Nothing)
    allocateLocal (LocalForcedGroup group force) = do
      binder <- noteBinder (valueGroupSpans nameSpans group) =<< freshBinder (groupName group) (groupType group)
      pure (LocalNamedAllocation (groupKey group) binder (groupType group) group (Just force))
    allocateLocal (LocalPatternGroup pattern' rhs rhsType strict) = do
      rhsBinder <- noteBinder (maybeToList (Syn.knownSourceSpan (rhsSourceSpan rhs))) =<< freshBinder "_pat_rhs" rhsType
      specs <- patternBinderSchemes pattern'
      binders <- mapM (\(key, name, ty) -> (key,,ty) <$> freshBinder name ty) specs
      pure (LocalPatternAllocation pattern' rhs rhsBinder rhsType binders strict)
    allocateLocal (LocalImplicitParamGroup name rhs rhsType) = do
      binder <- freshBinder ("$ip" <> T.drop 1 name) rhsType
      pure (LocalImplicitParamAllocation name rhs binder rhsType)
    desugarLocal (LocalNamedAllocation _ binder ty group _) = do
      rhs <-
        case group of
          FunctionGroup _ name matches _ -> withFunctionMatchContext name matches (desugarMatches ty matches)
          PatternGroup _ name sourceRhs _ -> withMatchContext ("function " <> name) (Syn.knownSourceSpan (rhsSourceSpan sourceRhs)) (desugarMatches ty [emptyMatch sourceRhs])
      pure [Bind binder rhs]
    desugarLocal (LocalPatternAllocation pattern' sourceRhs rhsBinder rhsType binders _) = do
      rhs <- desugarMatches rhsType [emptyMatch sourceRhs]
      selectors <-
        case peelForAlls rhsType of
          ([], _) -> mapM (desugarPatternSelector sourceRhs pattern' rhsBinder rhsType) binders
          (rhsTyVars, rhsBodyType) -> do
            specs <- patternBinderSpecs pattern'
            concat <$> mapM (polymorphicPatternSelector sourceRhs pattern' rhsBinder rhsTyVars rhsBodyType specs) binders
      pure (Bind rhsBinder rhs : selectors)
    desugarLocal (LocalImplicitParamAllocation name _ _ _) =
      failValue ("implicit parameter binding " <> T.unpack name <> " in a mixed local group")
    -- A binder of a generalized pattern binding selects through a local
    -- function that is generic in the type variables of the right-hand
    -- side, as at the top level.
    polymorphicPatternSelector sourceRhs pattern' rhsBinder rhsTyVars rhsBodyType specs (key, binder, _) = do
      spec <- case [spec | spec@(specKey, _, _) <- specs, specKey == key] of
        spec : _ -> pure spec
        [] -> failValue ("pattern binding selector " <> T.unpack (nameText (binderName binder)) <> " is not a binder of its pattern")
      let (_, name, _) = spec
      selector <- patternSelector (patternBindingSpan pattern' sourceRhs) pattern' rhsTyVars rhsBodyType spec
      selectBinder <- freshBinder ("$patsel$" <> name) (selectorType selector)
      pure
        [ Bind selectBinder (selectorExpr selector),
          Bind binder (selectorUse selector (ExVar (binderName selectBinder)) (ExVar (binderName rhsBinder)))
        ]
    desugarPatternSelector sourceRhs pattern' rhsBinder rhsType (key, binder, ty) = do
      selector <- desugarBindingPattern (patternBindingSpan pattern' sourceRhs) ty rhsBinder rhsType pattern' $ do
        (field, _) <- lookupLocal key (nameText (binderName binder))
        pure (ExVar (binderName field))
      pure (Bind binder selector)
    forceStrictPattern resultType allocation success =
      case allocation of
        LocalPatternAllocation pattern' sourceRhs rhsBinder rhsType binders (StrictPattern forceArgs) -> do
          -- The selector of an unlifted binder matches the whole pattern
          -- when it is bound, because a value of an unlifted type is not
          -- lazy. Then a second match before the body does nothing, but
          -- it keeps the right-hand side live up to the body. In the 64
          -- rounds of @let !(R a b c d e f g h) = step# ...@ of
          -- @ppad-sha256@, each round then kept its 8 words live, and at
          -- -O0 a continuation frame became larger than a stack chunk.
          kinds <- valueKinds
          kindEnv <- gets (ceKindLookup . vsConvertEnv)
          if any (\(_, _, ty) -> Tc.isUnliftedTypeWith kinds kindEnv ty) binders
            then success
            else case peelForAlls rhsType of
              ([], _) -> desugarBindingPattern (patternBindingSpan pattern' sourceRhs) resultType rhsBinder rhsType pattern' success
              (rhsTyVars, rhsBodyType) -> do
                -- The body uses the polymorphic binders, not the fields of
                -- this match, thus it is not in the scope of the match.
                body' <- success
                typeBinders <- convertTypeBinders rhsTyVars
                matched <- withTypeVariables rhsTyVars $ do
                  types <- mapM (convertCheckedType . TcTyVar) rhsTyVars
                  value <- freshBinder "_strict_value" rhsBodyType
                  match <- desugarBindingPattern (patternBindingSpan pattern' sourceRhs) resultType value rhsBodyType pattern' (pure body')
                  pure (ExLet (Bind value (foldl ExTyApp (ExVar (binderName rhsBinder)) types)) match)
                arguments <- convertCheckedTypeArguments rhsType forceArgs
                pure (foldl ExTyApp (foldr ExTyLam matched typeBinders) arguments)
        LocalNamedAllocation _ binder _ _ (Just force) -> do
          -- Apply the binder to the instance of its signature, then force
          -- the value of that instance.
          types <- mapM convertCheckedType (tcAnnTypeArgs force)
          evidence <- mapM desugarEvidence (tcAnnEvidenceTerms force)
          forced <- freshBinder "_strict_value" (tcAnnType force)
          let applied = foldl ExApp (foldl ExTyApp (ExVar (binderName binder)) types) evidence
          forcedValue <- forceDefaultPattern resultType forced Syn.PWildcard =<< success
          pure (ExLet (Bind forced applied) forcedValue)
        _ -> success

-- | The spans of the equations of a local binding, or of the binder and
-- the right-hand side of a binding without arguments. The map gives the
-- span of the binder of each binding without arguments.
valueGroupSpans :: Map Text Syn.SourceSpan -> ValueGroup -> [Syn.SourceSpan]
valueGroupSpans nameSpans group =
  case group of
    FunctionGroup _ _ matches _ -> mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches
    PatternGroup _ name rhs _ -> maybeToList (Map.lookup name nameSpans) <> maybeToList (Syn.knownSourceSpan (rhsSourceSpan rhs))

-- | Give a local binder the place in the source that covers the spans. A
-- binder without a known span keeps no place.
noteBinder :: [Syn.SourceSpan] -> Binder -> ValueM Binder
noteBinder spans binder = do
  locations <- catMaybes <$> mapM sourceLocationOf spans
  pure $ case locations of
    [] -> binder
    _ -> binder {binderSource = SourceNote (Just (foldr1 joinSourceLocations locations))}

-- | Whether an expression is a lambda below its wrappers.
isLambdaSyntax :: Syn.Expr -> Bool
isLambdaSyntax expression =
  case expression of
    Syn.ELambdaPats {} -> True
    Syn.ELambdaCase {} -> True
    Syn.ELambdaCases {} -> True
    Syn.ETc _ inner -> isLambdaSyntax inner
    Syn.EParen inner -> isLambdaSyntax inner
    Syn.ESourceSpan _ inner -> isLambdaSyntax inner
    _ -> False

-- | Give the first value binder of a desugared lambda a place in the
-- source, if it has none. An inner span of the same lambda is more exact,
-- so it stays.
noteLambda :: SourceLocation -> Expr -> Expr
noteLambda location expression =
  case expression of
    ExTyLam binder body -> ExTyLam binder (noteLambda location body)
    ExCast inner coercion -> ExCast (noteLambda location inner) coercion
    ExPack package witness inner -> ExPack package witness (noteLambda location inner)
    ExLam binder body
      | Nothing <- sourceNoteLocation (binderSource binder) ->
          ExLam binder {binderSource = SourceNote (Just location)} body
    _ -> expression

-- | The place in the source of a span in the module that desugaring works
-- on.
sourceLocationOf :: Syn.SourceSpan -> ValueM (Maybe SourceLocation)
sourceLocationOf span' = do
  moduleName' <- gets (Tc.moduleIdentityName . vsModuleOrigin)
  source <- gets vsModuleSource
  pure (spanSourceLocation moduleName' source span')

allocationLocals :: LocalAllocation -> [(Entity, (Binder, TcType))]
allocationLocals allocation =
  case allocation of
    LocalNamedAllocation key binder ty _ _ -> [(key, (binder, ty))]
    LocalPatternAllocation _ _ _ _ binders _ -> [(key, (binder, ty)) | (key, binder, ty) <- binders]
    LocalImplicitParamAllocation {} -> []

-- | Desugar a group of implicit-parameter bindings.
--
-- Each right-hand side sees only the enclosing bindings, so the group is a
-- chain of non-recursive lets. The body sees each new binding as the
-- evidence for its implicit parameter.
desugarImplicitParamDecls :: [LocalAllocation] -> ValueM Expr -> ValueM Expr
desugarImplicitParamDecls allocated body = do
  binds <- mapM desugarBinding allocated
  let dictionaries = [Dictionary (IParamPred name ty) binder | LocalImplicitParamAllocation name _ binder ty <- allocated]
  body' <- withDictionaryScope dictionaries body
  pure (foldr ExLet body' binds)
  where
    desugarBinding allocation =
      case allocation of
        LocalImplicitParamAllocation _ sourceRhs binder rhsType -> do
          rhs <- desugarMatches rhsType [emptyMatch sourceRhs]
          pure (Bind binder rhs)
        _ -> failValue "implicit-parameter group contains another binding"

-- | The site of a static form, as an @Addr#@ literal with four lines: the
-- unit, the module, the line, and the column. The staticForm function of
-- @GHC.StaticPtr.Internal@ reads it. A process that runs the same program
-- gets the same site, thus the static pointer gets the same key.
desugarStaticSite :: Maybe Syn.SourceSpan -> ValueM Expr
desugarStaticSite span' = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (addrRep kinds)
  TcModuleIdentity currentPackage currentModule <- gets vsModuleOrigin
  source <- gets vsModuleSource
  let (line, column) = maybe (0, 0) (\at -> (Source.locationStartLine at, Source.locationStartCol at)) (span' >>= spanLocation source)
      site = T.intercalate "\n" [packageIdText currentPackage, currentModule, T.pack (show line), T.pack (show column)]
      bytes = BS.pack (map (fromIntegral . fromEnum) (T.unpack site))
  pure (ExLit (LitAddr representation bytes) addrHashType)

desugarOverloadedRational :: TcAnnotation -> Resolved -> Rational -> ValueM Expr
desugarOverloadedRational annotation resolution value = do
  fromRationalExpression <- desugarResolvedOccurrence annotation resolution
  rational <- desugarRationalLiteral value
  pure (ExApp fromRationalExpression rational)

-- | Whether an expression is an application, whose type the type checker
-- can instantiate at an enclosing application.
isApplicationExpression :: Syn.Expr -> Bool
isApplicationExpression expression =
  case expression of
    Syn.ESourceSpan _ inner -> isApplicationExpression inner
    Syn.ETc _ inner -> isApplicationExpression inner
    Syn.EParen inner -> isApplicationExpression inner
    Syn.EPragma _ inner -> isApplicationExpression inner
    Syn.EApp {} -> True
    Syn.EInfix {} -> True
    _ -> False
