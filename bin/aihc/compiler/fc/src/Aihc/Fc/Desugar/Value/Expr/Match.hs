{-# LANGUAGE OverloadedStrings #-}

-- | The rows of a pattern match, and the questions about their first
-- patterns.
module Aihc.Fc.Desugar.Value.Expr.Match
  ( patternPatSyn,
    firstPatternPatSyn,
    emptyCaseFailure,
    rowCanFailAfterConstructor,
    splitTrailingDefaults,
    viewPatternResultType,
    withJoinArgument,
    patternView,
    firstPatternIsView,
    emptyMatchWork,
    dropMatchWorkPattern,
    firstPatternIsOverloadedLiteral,
    nPlusKPatternBinder,
    overloadedPatternFailure,
    literalTestBinder,
    isOverloadedLiteralPattern,
    firstNewtypePattern,
    mapMaybeM,
    newtypeFieldType,
    newtypePatternArguments,
    instantiatedMatchWork,
    firstPatternKey,
    matchArgumentBindings,
    rhsHasGuards,
    guardFailure,
    constructorPatternSubstitution,
    withFieldLabels,
    patternFieldLabels,
    forceDefaultPattern,
    directPatternBindings,
    caseAlternativeMatch,
    lambdaCaseAltMatch,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Evidence (constructorSubstitution)
import Aihc.Fc.Desugar.Value.Group (requiredExprType)
import Aihc.Fc.Desugar.Value.Match (emptyMatch, hasFixedRuntimeRep)
import Aihc.Fc.Desugar.Value.Monad
  ( ValueM,
    ValueState (..),
    convertCheckedType,
    failValue,
    freshBinder,
    freshBinderFromType,
    nameTermKey,
    newtypeConstructorOf,
    patSynOf,
    primitiveName,
  )
import Aihc.Fc.Desugar.Value.Pattern
  ( MatchColumn,
    MatchWork,
    OverloadedLiteral (..),
    binderEntry,
    constructorResultType,
    overloadedPatternValue,
    patternAnnotation,
    patternBelowScrutineeCast,
    patternBelowWrapper,
    patternChildren,
    patternConstructorSourceName,
    patternDataCon,
    patternFieldTypes,
    patternInfoType,
    patternIsDefault,
    patternIsIrrefutable,
    patternKey,
    patternMatchBindings,
    peelPattern,
    requiredPatternMethodResultType,
    requiredPatternType,
  )
import Aihc.Fc.Desugar.Value.Reference (foreignConstructorField)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..))
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..), PatSynInfo (..))
import Aihc.Tc.Annotations (TcAnnotation (..))
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..), Unique (..), applySubst, tvUnique)
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (filterM, zipWithM)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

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
    _ -> constructorPatternAnnotation =<< patternBelowWrapper pattern'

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

dropMatchWorkPattern :: MatchWork -> MatchWork
dropMatchWorkPattern (match, locals) = (dropFirstPattern match, locals)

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

overloadedPatternFailure :: TcType -> [MatchColumn] -> ValueM Expr
overloadedPatternFailure resultType columns = do
  resultType' <- convertCheckedType resultType
  case columns of
    (argument, _) : _ ->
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

firstPatternIsDefault :: Syn.Match -> Bool
firstPatternIsDefault match =
  case Syn.matchPats match of
    pattern' : _ -> patternIsDefault pattern'
    [] -> False

matchArgumentBindings :: [MatchColumn] -> Syn.Match -> ValueM [(Entity, (Binder, TcType))]
matchArgumentBindings columns match =
  concat <$> zipWithM (\pattern' (binder, ty) -> patternMatchBindings pattern' binder ty) (Syn.matchPats match) columns

dropFirstPattern :: Syn.Match -> Syn.Match
dropFirstPattern match = match {Syn.matchPats = drop 1 (Syn.matchPats match)}

rhsHasGuards :: Syn.Rhs Syn.Expr -> Bool
rhsHasGuards rhs =
  case rhs of
    Syn.GuardedRhss {} -> True
    Syn.UnguardedRhs {} -> False

-- | The expression that runs when a guard fails. Without a later
-- alternative, an empty case on the guard value reports the failure.
guardFailure :: Type -> Maybe Expr -> Binder -> Expr
guardFailure resultType' next binder = fromMaybe (ExAbsurd (ExVar (binderName binder)) resultType') next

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

-- | Each subpattern with the record label of its field, if the field has one.
withFieldLabels :: [Syn.Pattern] -> [Maybe Text] -> [(Syn.Pattern, Maybe Text)]
withFieldLabels patterns labels = zip patterns (labels <> repeat Nothing)

-- | The record labels of the fields of the constructor of a pattern.
patternFieldLabels :: Syn.Pattern -> ValueM [Maybe Text]
patternFieldLabels pattern' = maybe [] (map dcfiLabel . dciFields) <$> patternDataCon pattern'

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
