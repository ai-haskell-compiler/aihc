{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Views and types of checked patterns, and the tests of literal patterns.
module Aihc.Fc.Desugar.Value.Pattern
  ( MatchColumn,
    MatchWork,
    MatchLocals (..),
    matchBinderLocals,
    patSynHelperName,
    typePattern,
    patternInfoType,
    patternAnnotation,
    nameAnnotation,
    desugarPatSynCall,
    patternBinderSpecs,
    patternBinderSchemes,
    patternBinderAnnotations,
    desugarNPlusKPattern,
    desugarOverloadedLiteralPatternTest,
    requiredPatternMethodResultType,
    OverloadedLiteral (..),
    overloadedPatternValue,
    patternScrutineeCast,
    patternBelowScrutineeCast,
    castPatternScrutinee,
    firstFamilyPattern,
    patternConstructorSourceName,
    constructorResultType,
    patternGivenPredicates,
    patternTypeVariables,
    patternKey,
    patternIsIrrefutable,
    patternIsDefault,
    patternChildren,
    patternConstructor,
    patternFieldTypes,
    patternMatchBindings,
    binderEntry,
    peelPattern,
    overloadedListView,
    requiredPatternType,
    patternType,
    patternDataCon,
    flattenChildren,
    annotatePattern,
    specializeFlattened,
    numericRepresentation,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (Dictionary (..), ValueM, ValueState (..), applicationResultType, boxedCharConstructor, checkedRuntimeRep, constructorByKey, constructorInfoByName, convertCheckedType, convertRuntimeRep, convertTypeBinders, failValue, familyConstructorOf, freshBinder, lookupBindingType, lookupNewtypeTyCon, nameTermKey, peelConstraints, peelForAlls, primitiveName, requiredBinderKey, resolvedTermName, splitFunctionType, tupleConstructorText, valueKinds, withTypeVariables)
import Aihc.Fc.Desugar.Value.Evidence (castByName, constructorSubstitution, desugarEvidence, desugarIntegerLiteral, desugarStringCharacters, freshDictionaryBinder, nameCastProof, newtypeFieldTypeOf, withAlternativeScope, withCoercion)
import Aihc.Fc.Desugar.Value.Reference (desugarResolvedOccurrence)
import Aihc.Fc.Desugar.Value.Literal (desugarRationalLiteral, knownIntegerLiteral, stringLiteralCharacters)
import Aihc.Fc.Desugar.Value.Constructor (freshPatternBinder)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Prim.Wiring (unboxedSumDataConName)
import Aihc.Resolve (Entity (..), Identifier (..), ResolutionNamespace (..), ResolutionResult (..), Resolved (..))
import Aihc.Tc (DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), PatSynInfo (..), applySubstRep)
import Aihc.Tc.Annotations
  ( TcAnnotated (..),
    TcAnnotation (..),
    TcBinderAnnotation (..),
    TcCastAnnotation (..),
    TcPatternAnnotation,
    typeAnnotation,
  )
import Aihc.Tc.Evidence qualified as Ev
import Aihc.Parser.Syntax (floatValueToRational)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (Pred (..), TcKinds, TcModuleIdentity (..), TcType (..), TyVarId, TypeScheme (..), applySubst, int16Rep, int32Rep, int64Rep, int8Rep, intRep, mkTyConWithOrigin, tvUnique, tyConName, word16Rep, word32Rep, word64Rep, word8Rep, wordRep)
import Control.Applicative ((<|>))
import Control.Monad (unless, zipWithM)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

type MatchWork = (Syn.Match, MatchLocals)

-- | An argument of a match and its checked type. Each pattern of a row
-- belongs to one column.
type MatchColumn = (Binder, TcType)

-- | What a match row has collected while the match compiler consumed its
-- columns: the variables its patterns bind, and the selector thunks that
-- its lazy patterns need around the body.
data MatchLocals = MatchLocals
  { matchLocalBinders :: [(Entity, (Binder, TcType))],
    -- | The selector thunks of lazy patterns. Each body is desugared only
    -- where the bindings are placed, after the match has taken the earlier
    -- columns apart: in @evalRP (RApp r) ~(f :< rest)@ of @yi-core@, the
    -- lazy pattern needs the given equality of the match on @RApp@.
    matchLocalSelectors :: [ValueM Bind]
  }

instance Semigroup MatchLocals where
  left <> right =
    MatchLocals
      (matchLocalBinders left <> matchLocalBinders right)
      (matchLocalSelectors left <> matchLocalSelectors right)

instance Monoid MatchLocals where
  mempty = MatchLocals [] []

matchBinderLocals :: [(Entity, (Binder, TcType))] -> MatchLocals
matchBinderLocals entries = MatchLocals entries []

patSynHelperName :: Text -> PatSynInfo -> Text
patSynHelperName prefix info = prefix <> psiName info

-- Type checker information

-- | The annotation of a pattern that has only a type.
typePattern :: TcType -> TcPatternAnnotation
typePattern = fromTcAnnotation . typeAnnotation

-- | The checked type of the information of a pattern wrapper, if it is
-- one.
patternInfoType :: Syn.PatternTc -> Maybe TcAnnotation
patternInfoType item =
  case item of
    Syn.PatternType annotation -> Just (toTcAnnotation annotation)
    _ -> Nothing

patternAnnotation :: Syn.Pattern -> Maybe TcAnnotation
patternAnnotation pattern' =
  case pattern' of
    Syn.PTc info inner -> patternInfoType info <|> patternAnnotation inner
    Syn.PSourceSpan _ inner -> patternAnnotation inner
    Syn.PParen inner -> patternAnnotation inner
    Syn.PStrict inner -> patternAnnotation inner
    Syn.PIrrefutable inner -> patternAnnotation inner
    Syn.PAs _ inner -> patternAnnotation inner
    Syn.PTypeSig inner _ -> patternAnnotation inner
    Syn.PLit match _ -> literalMatchAnnotation match
    Syn.PNegLit match _ -> literalMatchAnnotation match
    Syn.PNPlusK match _ _ -> nameAnnotation (Syn.nPlusKFromInteger match)
    _ -> Nothing

-- | The checked type of an overloaded literal pattern. The type checker
-- gives the conversion of the literal the scrutinee type as its type.
literalMatchAnnotation :: Syn.LiteralMatch -> Maybe TcAnnotation
literalMatchAnnotation match =
  case match of
    Syn.LiteralMatchOverloaded overloaded -> nameAnnotation (Syn.overloadedLiteralConversion overloaded)
    _ -> Nothing

-- | The first checked type of a name.
nameAnnotation :: Syn.Name -> Maybe TcAnnotation
nameAnnotation = fmap toTcAnnotation . Syn.nameTc

-- | The matcher of a pattern synonym applied to the type arguments of one
-- use. The matcher quantifies the pattern synonym variables, the
-- representation of its result and the result variable. The use gives the
-- pattern synonym arguments, and the result type gives the last two.
patSynMatcherReference :: PatSynInfo -> TcAnnotation -> TcType -> ValueM Expr
patSynMatcherReference info annotation resultType = do
  let TcModuleIdentity package moduleName' = psiOrigin info
      matcherKey = GlobalTerm package moduleName' (patSynHelperName "$m" info)
      ForAll patternVariables _ _ = psiScheme info
      typeArguments = tcAnnTypeArgs annotation
  matcherType <- lookupBindingType matcherKey
  unless (length patternVariables == length typeArguments) $
    failValue ("pattern synonym use does not have the type arguments of its declaration: " <> T.unpack (psiName info))
  -- The matcher quantifies the universal variables and then the
  -- representation of the result and the result variable. The use gives the
  -- universal arguments and then the existential arguments.
  let (matcherVariables, _) = peelForAlls matcherType
      universalCount = length matcherVariables - 2
  unless (universalCount >= 0 && universalCount <= length typeArguments) $
    failValue ("pattern synonym matcher does not quantify the universal variables, the result representation and the result: " <> T.unpack (psiName info))
  universalTypes <- mapM convertCheckedType (take universalCount typeArguments)
  -- The matcher is polymorphic in the representation of its result, so a
  -- use gives that representation before the result type itself.
  resultRepresentation <- checkedRuntimeRep resultType
  convertedResultType <- convertCheckedType resultType
  let types = universalTypes <> [resultRepresentation, convertedResultType]
      matcherName = Name (patSynHelperName "$m" info) SortValue (OriginTop package moduleName')
  modify' (\state -> state {vsMatchers = Set.insert matcherName (vsMatchers state)})
  pure (foldl ExTyApp (ExVar matcherName) types)

-- | Call the matcher of a pattern synonym on one binder. The matcher gets
-- the type arguments, the required dictionaries, the scrutinee, the
-- continuation, and the failure. The continuation binds the existential
-- type variables, the provided dictionaries, and the fields. The body
-- function gets the field binders and their types.
desugarPatSynCall :: PatSynInfo -> TcAnnotation -> TcType -> Binder -> Syn.Pattern -> Expr -> ([Binder] -> [TcType] -> ValueM Expr) -> ValueM Expr
desugarPatSynCall info annotation resultType scrutinee pattern' failureExpression body = do
  let children = patternChildren pattern'
      (requiredTerms, providedTerms) = splitAt (length (psiReqTheta info)) (tcAnnEvidenceTerms annotation)
      providedPredicates = [predicate | Ev.EvGiven predicate <- providedTerms]
      typeVariables = tcAnnTypeBinders annotation
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    fieldTypes <- mapM requiredPatternType children
    fields <- zipWithM freshPatternBinder children fieldTypes
    dictionaries <- mapM freshDictionaryBinder providedPredicates
    requiredArguments <- mapM desugarEvidence requiredTerms
    matcher <- patSynMatcherReference info annotation resultType
    castScrutinee <- castPatternScrutinee pattern' (ExVar (binderName scrutinee))
    body' <- withAlternativeScope (not (null typeBinders)) (zipWith Dictionary providedPredicates dictionaries) (body fields fieldTypes)
    unitType <- patSynMatcherUnitType info
    -- Neither continuation can be a value of the result type, which may be
    -- unlifted, so one with no argument of its own takes a unit.
    successBinders <- if null fields then pure <$> freshBinder "_pattern_success" unitType else pure fields
    failureBinder <- freshBinder "_pattern_failure" unitType
    let continuation = foldr ExTyLam (foldr ExLam (foldr ExLam body' successBinders) dictionaries) typeBinders
        failure = ExLam failureBinder failureExpression
    pure (ExApp (ExApp (ExApp (foldl ExApp matcher requiredArguments) castScrutinee) continuation) failure)

-- | The unit a pattern synonym matcher hands a continuation that has no
-- argument of its own. Reading the type from the matcher's own signature
-- keeps the call in step with the declaration.
patSynMatcherUnitType :: PatSynInfo -> ValueM TcType
patSynMatcherUnitType info = do
  let TcModuleIdentity package moduleName' = psiOrigin info
  matcherType <- lookupBindingType (GlobalTerm package moduleName' (patSynHelperName "$m" info))
  let (_, qualified) = peelForAlls matcherType
      (_, body) = peelConstraints qualified
  case body of
    TcFunTy _ (TcFunTy _ (TcFunTy (TcFunTy domain _) _)) -> pure domain
    _ -> failValue ("pattern synonym matcher does not take a failure continuation: " <> T.unpack (psiName info))

patternBinderSpecs :: Syn.Pattern -> ValueM [(Entity, Text, TcType)]
patternBinderSpecs pattern' =
  case pattern' of
    Syn.PVar name -> do
      key <- requiredBinderKey name
      ty <- requiredPatternType pattern'
      pure [(key, Syn.unqualifiedNameText name, ty)]
    Syn.PNPlusK _ name _ -> do
      key <- requiredBinderKey name
      ty <- requiredPatternType pattern'
      pure [(key, Syn.unqualifiedNameText name, ty)]
    Syn.PSourceSpan _ inner -> patternBinderSpecs inner
    Syn.PTc _ inner -> patternBinderSpecs inner
    Syn.PParen inner -> patternBinderSpecs inner
    Syn.PAs name inner -> do
      key <- requiredBinderKey name
      ty <- requiredPatternType pattern'
      ((key, Syn.unqualifiedNameText name, ty) :) <$> patternBinderSpecs inner
    Syn.PStrict inner -> patternBinderSpecs inner
    Syn.PIrrefutable inner -> patternBinderSpecs inner
    Syn.PTypeSig inner _ -> patternBinderSpecs inner
    Syn.PView _ inner -> patternBinderSpecs inner
    Syn.PCon _ _ children -> concat <$> mapM patternBinderSpecs children
    Syn.PInfix left _ right -> (<>) <$> patternBinderSpecs left <*> patternBinderSpecs right
    Syn.PList _ children -> concat <$> mapM patternBinderSpecs children
    Syn.PUnboxedSum _ _ inner -> patternBinderSpecs inner
    Syn.PTuple _ children -> concat <$> mapM patternBinderSpecs children
    _ -> pure []

-- | The binders of a local pattern binding with their complete types. A
-- binder of a generalized pattern binding abstracts the type variables
-- that the type checker records on it.
patternBinderSchemes :: Syn.Pattern -> ValueM [(Entity, Text, TcType)]
patternBinderSchemes pattern' = do
  specs <- patternBinderSpecs pattern'
  let binderVariables = Map.fromList [(name, tcAnnTypeBinders annotation) | (name, annotation) <- patternBinderAnnotations pattern']
  pure [(key, name, foldr TcForAllTy ty (Map.findWithDefault [] name binderVariables)) | (key, name, ty) <- specs]

-- | The checked annotation of each named binder of a pattern.
patternBinderAnnotations :: Syn.Pattern -> [(Text, TcAnnotation)]
patternBinderAnnotations pattern' =
  case pattern' of
    Syn.PVar name -> binderAnnotation name
    Syn.PNPlusK _ name _ -> binderAnnotation name
    Syn.PAs name inner -> binderAnnotation name <> patternBinderAnnotations inner
    Syn.PSourceSpan _ inner -> patternBinderAnnotations inner
    Syn.PTc _ inner -> patternBinderAnnotations inner
    Syn.PParen inner -> patternBinderAnnotations inner
    Syn.PStrict inner -> patternBinderAnnotations inner
    Syn.PIrrefutable inner -> patternBinderAnnotations inner
    Syn.PTypeSig inner _ -> patternBinderAnnotations inner
    Syn.PView _ inner -> patternBinderAnnotations inner
    Syn.PCon _ _ children -> concatMap patternBinderAnnotations children
    Syn.PInfix left _ right -> patternBinderAnnotations left <> patternBinderAnnotations right
    Syn.PList _ children -> concatMap patternBinderAnnotations children
    Syn.PUnboxedSum _ _ inner -> patternBinderAnnotations inner
    Syn.PTuple _ children -> concatMap patternBinderAnnotations children
    _ -> []
  where
    binderAnnotation name =
      [ (Syn.unqualifiedNameText name, toTcAnnotation annotation)
      | Just annotation <- [Syn.unqualifiedNameTc name]
      ]

-- | The match of an n+k pattern against a binder.
--
-- The continuation gets the bindings of the pattern: the variable of the
-- pattern, and each as-pattern binder around it.
desugarNPlusKPattern :: TcType -> Binder -> TcType -> Syn.UnqualifiedName -> Syn.Pattern -> Expr -> ([(Entity, (Binder, TcType))] -> ValueM Expr) -> ValueM Expr
desugarNPlusKPattern resultType binder ty name pattern' failure success = do
  let scrutinee = ExVar (binderName binder)
  literal <- nPlusKLiteral pattern'
  comparison <- desugarPatternMethod ">=" pattern'
  minus <- desugarPatternMethod "-" pattern'
  testBinder <- freshBinder "_npk_guard" =<< requiredPatternMethodResultType ">=" pattern'
  valueBinder <- freshBinder "_npk" ty
  resultType' <- convertCheckedType resultType
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  valueEntry <- binderEntry name valueBinder ty
  aliases <- patternMatchBindings pattern' binder ty
  body <- success (aliases <> valueEntry)
  pure
    ( caseFromList
        (ExApp (ExApp comparison scrutinee) literal)
        (Just testBinder)
        resultType'
        [ Alt (AltData trueName) [] [] (ExLet (Bind valueBinder (ExApp (ExApp minus scrutinee) literal)) body),
          Alt (AltData falseName) [] [] failure
        ]
    )

-- | The value @fromInteger k@ of an n+k pattern.
nPlusKLiteral :: Syn.Pattern -> ValueM Expr
nPlusKLiteral pattern' =
  case peelLiteral pattern' of
    Just integer -> ExApp <$> desugarPatternMethod "fromInteger" pattern' <*> desugarIntegerLiteral integer
    Nothing -> failValue ("invalid n+k pattern: " <> take 80 (show pattern'))
  where
    peelLiteral inner =
      case inner of
        Syn.PSourceSpan _ next -> peelLiteral next
        Syn.PTc _ next -> peelLiteral next
        Syn.PParen next -> peelLiteral next
        Syn.PStrict next -> peelLiteral next
        Syn.PAs _ next -> peelLiteral next
        Syn.PTypeSig next _ -> peelLiteral next
        Syn.PNPlusK _ _ literal
          | Syn.LitInt value Syn.TInteger _ <- Syn.peelLiteralSourceSpan literal -> Just value
        _ -> Nothing

-- | The test of a literal pattern. An overloaded literal converts with
-- fromInteger, fromRational or fromString, and the equality method compares
-- it with the scrutinee. A plain string literal compares with @eqString@.
desugarOverloadedLiteralPatternTest :: Expr -> Syn.Pattern -> ValueM Expr
desugarOverloadedLiteralPatternTest scrutinee pattern' = do
  (value, negative) <-
    maybe
      (failValue ("invalid overloaded literal pattern: " <> take 80 (show pattern')))
      pure
      (overloadedPatternValue pattern')
  case value of
    PlainString string -> do
      eqString <- primitiveName "GHC.Prim.String" "eqString" SortValue
      literal <- desugarStringCharacters string
      castScrutinee <- castPatternScrutinee pattern' scrutinee
      pure (ExApp (ExApp (ExVar eqString) castScrutinee) literal)
    _ -> do
      positive <-
        case value of
          OverloadedInteger integer -> do
            (method, annotation, resolution) <- requiredPatternOccurrence "fromInteger" pattern'
            known <-
              case nameCastProof method of
                Nothing -> knownIntegerLiteral annotation resolution integer
                Just _ -> pure Nothing
            case known of
              Just literal -> pure literal
              Nothing -> ExApp <$> desugarPatternMethod "fromInteger" pattern' <*> desugarIntegerLiteral integer
          OverloadedRational rational ->
            ExApp <$> desugarPatternMethod "fromRational" pattern' <*> desugarRationalLiteral rational
          OverloadedString string ->
            ExApp <$> desugarPatternMethod "fromString" pattern' <*> desugarStringCharacters string
      patternValue <-
        if negative
          then (`ExApp` positive) <$> desugarPatternMethod "negate" pattern'
          else pure positive
      equality <- desugarPatternMethod "==" pattern'
      pure (ExApp (ExApp equality scrutinee) patternValue)

-- | A method of the match of a pattern, cast onto the type that the match
-- uses when a given equality made it fit. The type checker puts the cast on
-- the method name.
desugarPatternMethod :: Text -> Syn.Pattern -> ValueM Expr
desugarPatternMethod name pattern' = do
  (method, annotation, resolution) <- requiredPatternOccurrence name pattern'
  castByName method =<< desugarResolvedOccurrence annotation resolution

requiredPatternMethodResultType :: Text -> Syn.Pattern -> ValueM TcType
requiredPatternMethodResultType name pattern' = do
  (_, annotation, _) <- requiredPatternOccurrence name pattern'
  case applicationResultType (tcAnnType annotation) >>= applicationResultType of
    Just result -> pure result
    Nothing -> failValue ("invalid checked pattern method type for " <> T.unpack name)

requiredPatternOccurrence :: Text -> Syn.Pattern -> ValueM (Syn.Name, TcAnnotation, Resolved)
requiredPatternOccurrence name pattern' =
  maybe
    (failValue ("missing checked " <> T.unpack name <> " occurrence for overloaded literal pattern"))
    pure
    (patternOccurrence name pattern')

patternOccurrence :: Text -> Syn.Pattern -> Maybe (Syn.Name, TcAnnotation, Resolved)
patternOccurrence target pattern' =
  listToMaybe
    [ (name, checked, resolution)
    | name <- patternMatchNames pattern',
      Just (ResolutionOk resolution) <- [Syn.nameResolution name],
      resolutionIdentifier resolution == IdentifierNamed target,
      resolutionNamespace resolution == ResolutionNamespaceTerm,
      Just checked <- [nameAnnotation name]
    ]

-- | The names of the match of a pattern, below its wrappers.
patternMatchNames :: Syn.Pattern -> [Syn.Name]
patternMatchNames pattern' =
  case pattern' of
    Syn.PTc _ inner -> patternMatchNames inner
    Syn.PSourceSpan _ inner -> patternMatchNames inner
    Syn.PParen inner -> patternMatchNames inner
    Syn.PStrict inner -> patternMatchNames inner
    Syn.PIrrefutable inner -> patternMatchNames inner
    Syn.PAs _ inner -> patternMatchNames inner
    Syn.PTypeSig inner _ -> patternMatchNames inner
    Syn.PLit match _ -> Syn.literalMatchNames match
    Syn.PNegLit match _ -> Syn.literalMatchNames match
    Syn.PNPlusK match _ _ -> Syn.nPlusKMatchNames match
    Syn.PList match _ -> foldMap Syn.listMatchNames match
    _ -> []

-- | The value of a literal pattern that compares with an equality test.
data OverloadedLiteral
  = OverloadedInteger Integer
  | OverloadedRational Rational
  | OverloadedString [Char]
  | -- | A string literal of two or more characters without
    -- OverloadedStrings. It compares with @eqString@, as in GHC, and not
    -- character by character: one test per equation makes much less code
    -- than a match on each character of each literal.
    PlainString [Char]

-- | The literal of an overloaded literal pattern, with a flag for a negated literal.
overloadedPatternValue :: Syn.Pattern -> Maybe (OverloadedLiteral, Bool)
overloadedPatternValue pattern' = go pattern'
  where
    -- OverloadedStrings converts a string pattern with fromString. Without
    -- the extension the resolver leaves the pattern alone. A literal of two
    -- or more characters then compares with eqString, and a shorter one
    -- matches as the list of its characters, as in GHC.
    overloadedString = isJust (patternOccurrence "fromString" pattern')
    go inner' =
      case inner' of
        Syn.PSourceSpan _ inner -> go inner
        Syn.PTc _ inner -> go inner
        Syn.PParen inner -> go inner
        Syn.PStrict inner -> go inner
        Syn.PIrrefutable inner -> go inner
        Syn.PAs _ inner -> go inner
        Syn.PTypeSig inner _ -> go inner
        Syn.PLit _ literal -> (,False) <$> overloadedLiteralValue overloadedString literal
        Syn.PNegLit _ literal -> (,True) <$> overloadedLiteralValue overloadedString literal
        _ -> Nothing

overloadedLiteralValue :: Bool -> Syn.Literal -> Maybe OverloadedLiteral
overloadedLiteralValue overloadedString literal =
  case Syn.peelLiteralSourceSpan literal of
    Syn.LitInt value Syn.TInteger _ -> Just (OverloadedInteger value)
    Syn.LitFloat value Syn.TFractional _ -> Just (OverloadedRational (floatValueToRational value))
    Syn.LitString value source
      | overloadedString -> Just (OverloadedString (stringLiteralCharacters value source))
      | T.compareLength value 2 /= LT -> Just (PlainString (stringLiteralCharacters value source))
    _ -> Nothing

-- | The type checker supplies the cast before a constructor pattern match.
patternScrutineeCast :: Syn.Pattern -> Maybe (TcType, Ev.Coercion)
patternScrutineeCast pattern' = case pattern' of
  Syn.PTc (Syn.PatternCast (TcCastAnnotation (Just proof) target)) _ -> Just (target, proof)
  Syn.PTc _ inner -> patternScrutineeCast inner
  Syn.PSourceSpan _ inner -> patternScrutineeCast inner
  Syn.PParen inner -> patternScrutineeCast inner
  Syn.PStrict inner -> patternScrutineeCast inner
  Syn.PAs _ inner -> patternScrutineeCast inner
  Syn.PTypeSig inner _ -> patternScrutineeCast inner
  _ -> Nothing

-- | The pattern below its scrutinee cast, or the pattern itself when it has
-- no cast. A wrapper above the cast, for example the parentheses of
-- @\\(W v) -> ..@, has the scrutinee type. The pattern below the cast has
-- the constructor result type. A cast without a proof also counts: the
-- type checker gives no proof when the two types are equal after type
-- family reductions, as @EffectRep (DispatchOf (W w)) (W w)@ and
-- @StaticRep (W w)@ are.
patternBelowScrutineeCast :: Syn.Pattern -> Syn.Pattern
patternBelowScrutineeCast pattern' = fromMaybe pattern' (go pattern')
  where
    go current = case current of
      Syn.PTc (Syn.PatternCast _) inner -> Just inner
      Syn.PTc _ inner -> go inner
      Syn.PSourceSpan _ inner -> go inner
      Syn.PParen inner -> go inner
      Syn.PStrict inner -> go inner
      Syn.PAs _ inner -> go inner
      Syn.PTypeSig inner _ -> go inner
      _ -> Nothing

castPatternScrutinee :: Syn.Pattern -> Expr -> ValueM Expr
castPatternScrutinee pattern' expression =
  case patternScrutineeCast pattern' of
    Just (_, proof) -> withCoercion proof (pure . ExCast expression)
    Nothing -> pure expression

firstFamilyPattern :: [Syn.Match] -> ValueM (Maybe (Syn.Pattern, DataFamilyInstanceInfo))
firstFamilyPattern matches = do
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
    info <- familyConstructorOf key facts
    pure (pattern', info)

patternConstructorSourceName :: Syn.Pattern -> Maybe Syn.Name
patternConstructorSourceName pattern' =
  case peelPattern pattern' of
    Syn.PCon name _ _ -> Just name
    Syn.PInfix _ name _ -> Just name
    _ -> Nothing

constructorResultType :: Int -> TcType -> TcType
constructorResultType arity ty =
  case ty of
    TcForAllTy _ body -> constructorResultType arity body
    TcQualTy _ body -> constructorResultType arity body
    TcFunTy _ result
      | arity > 0 -> constructorResultType (arity - 1) result
    _ -> ty

patternGivenPredicates :: Syn.Pattern -> [Pred]
patternGivenPredicates = go
  where
    go pattern' =
      case pattern' of
        Syn.PTc Syn.PatternInstantiation inner -> skipApplication inner
        Syn.PTc info inner -> infoPredicates info <> go inner
        Syn.PSourceSpan _ inner -> go inner
        Syn.PParen inner -> go inner
        Syn.PStrict inner -> go inner
        Syn.PIrrefutable inner -> go inner
        Syn.PAs _ inner -> go inner
        Syn.PTypeSig inner _ -> go inner
        Syn.PCon name _ _ -> namePredicates name
        Syn.PInfix _ name _ -> namePredicates name
        _ -> []
    skipApplication (Syn.PTc (Syn.PatternType _) inner) = go inner
    skipApplication (Syn.PTc _ inner) = skipApplication inner
    skipApplication (Syn.PSourceSpan _ inner) = skipApplication inner
    skipApplication inner = go inner
    infoPredicates info =
      maybe [] evidencePredicates (patternInfoType info)
    namePredicates name =
      concat
        [ evidencePredicates checked
        | Just checked <- [nameAnnotation name]
        ]
    evidencePredicates checked = [predicate | Ev.EvGiven predicate <- tcAnnEvidenceTerms checked]

patternTypeVariables :: Syn.Pattern -> [TyVarId]
patternTypeVariables = go
  where
    go pattern' =
      case pattern' of
        Syn.PTc info inner -> infoTypeVariables info <> go inner
        Syn.PSourceSpan _ inner -> go inner
        Syn.PParen inner -> go inner
        Syn.PStrict inner -> go inner
        Syn.PIrrefutable inner -> go inner
        Syn.PAs _ inner -> go inner
        Syn.PTypeSig inner _ -> go inner
        _ -> []
    infoTypeVariables info =
      maybe [] tcAnnTypeBinders (patternInfoType info)

patternKey :: Syn.Pattern -> Text
patternKey pattern' =
  case peelPattern pattern' of
    Syn.PCon name _ _ -> Syn.nameText name
    Syn.PInfix _ name _ -> Syn.nameText name
    Syn.PList _ [] -> "[]"
    Syn.PList _ (_ : _) -> ":"
    Syn.PUnboxedSum alternative arity _ -> unboxedSumDataConName (alternative + 1) arity
    Syn.PTuple _ fields -> "(" <> T.replicate (max 0 (length fields - 1)) "," <> ")"
    Syn.PLit _ literal
      | isBoxedCharacterLiteral literal -> "C#"
      | otherwise -> T.pack (show (literalValueKey (Syn.peelLiteralSourceSpan literal)))
    _ -> "_"

-- | A literal without its source text. Two spellings of the same value, for
-- example the character of the string literal @"-"@ and the character
-- literal @'-'@, must have the same key. Otherwise each spelling gets its
-- own alternative, and the rows of the second alternative never match.
literalValueKey :: Syn.Literal -> Syn.Literal
literalValueKey literal =
  case literal of
    Syn.LitInt value numericType _ -> Syn.LitInt value numericType T.empty
    Syn.LitFloat value floatType _ -> Syn.LitFloat value floatType T.empty
    Syn.LitChar value _ -> Syn.LitChar value T.empty
    Syn.LitCharHash value _ -> Syn.LitCharHash value T.empty
    -- Two literals with different surrogates have the same text.
    Syn.LitString value source
      | T.any (== '\xFFFD') value -> Syn.LitString value (T.pack (show (stringLiteralCharacters value source)))
      | otherwise -> Syn.LitString value T.empty
    Syn.LitStringHash value _ -> Syn.LitStringHash value T.empty
    _ -> literal

patternIsIrrefutable :: Syn.Pattern -> Bool
patternIsIrrefutable pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternIsIrrefutable inner
    Syn.PTc _ inner -> patternIsIrrefutable inner
    Syn.PParen inner -> patternIsIrrefutable inner
    Syn.PAs _ inner -> patternIsIrrefutable inner
    Syn.PIrrefutable {} -> True
    Syn.PTypeSig inner _ -> patternIsIrrefutable inner
    Syn.PVar {} -> True
    Syn.PWildcard -> True
    _ -> False

patternIsDefault :: Syn.Pattern -> Bool
patternIsDefault pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternIsDefault inner
    Syn.PTc _ inner -> patternIsDefault inner
    Syn.PParen inner -> patternIsDefault inner
    Syn.PAs _ inner -> patternIsDefault inner
    Syn.PStrict inner -> patternIsDefault inner
    Syn.PIrrefutable {} -> True
    Syn.PTypeSig inner _ -> patternIsDefault inner
    Syn.PVar {} -> True
    Syn.PWildcard -> True
    _ -> False

patternChildren :: Syn.Pattern -> [Syn.Pattern]
patternChildren pattern' =
  case peelPattern pattern' of
    Syn.PCon _ _ children -> children
    Syn.PInfix left _ right -> [left, right]
    Syn.PList _ [] -> []
    Syn.PList _ (item : items) ->
      let tailPattern = Syn.PList Nothing items
          -- The tail has the list type. An alias above the scrutinee cast,
          -- as @xs@ in @xs\@[_, _]@, has the scrutinee type.
          checkedTail =
            case patternType (patternBelowScrutineeCast pattern') of
              Just ty -> Syn.PTc (Syn.PatternType (typePattern ty)) tailPattern
              Nothing -> tailPattern
       in [item, checkedTail]
    Syn.PUnboxedSum _ _ inner -> [inner]
    Syn.PTuple _ children -> children
    Syn.PLit _ literal
      | Syn.LitChar value source <- Syn.peelLiteralSourceSpan literal -> [Syn.PLit Syn.LiteralMatchFixed (Syn.LitCharHash value source)]
    _ -> []

patternConstructor :: Syn.Pattern -> ValueM AltCon
patternConstructor pattern' =
  case peelPattern pattern' of
    Syn.PCon name _ _ -> AltData <$> resolvedTermName name
    Syn.PInfix _ name _ -> AltData <$> resolvedTermName name
    Syn.PList _ [] -> AltData <$> primitiveName "GHC.Types" "[]" SortDataConstructor
    Syn.PList _ (_ : _) -> AltData <$> primitiveName "GHC.Types" ":" SortDataConstructor
    Syn.PUnboxedSum alternative arity _ ->
      AltData <$> primitiveName "GHC.Types" (unboxedSumDataConName (alternative + 1) arity) SortDataConstructor
    Syn.PTuple flavor fields ->
      let arity = length fields
          constructor = tupleConstructorText flavor arity
          moduleName' =
            case flavor of
              Syn.Boxed -> "GHC.Tuple"
              Syn.Unboxed -> "GHC.Types"
       in AltData <$> primitiveName moduleName' constructor SortDataConstructor
    Syn.PLit _ literal
      | isBoxedCharacterLiteral literal -> AltData <$> boxedCharConstructor
      | otherwise -> AltLit <$> patternLiteral literal
    Syn.PWildcard -> pure AltDefault
    Syn.PVar {} -> pure AltDefault
    unsupported -> failValue ("unsupported System FC pattern: " <> take 80 (show unsupported))

patternLiteral :: Syn.Literal -> ValueM Literal
patternLiteral literal = do
  kinds <- valueKinds
  case Syn.peelLiteralSourceSpan literal of
    Syn.LitInt value numericType _ -> LitInt <$> convertRuntimeRep (numericRepresentation kinds numericType) <*> pure value
    Syn.LitChar value _ -> LitChar <$> convertRuntimeRep (wordRep kinds) <*> pure value
    Syn.LitCharHash value _ -> LitChar <$> convertRuntimeRep (wordRep kinds) <*> pure value
    unsupported -> failValue ("unsupported System FC pattern literal: " <> show unsupported)

isBoxedCharacterLiteral :: Syn.Literal -> Bool
isBoxedCharacterLiteral literal =
  case Syn.peelLiteralSourceSpan literal of
    Syn.LitChar {} -> True
    _ -> False

patternFieldTypes :: Syn.Pattern -> [Syn.Pattern] -> ValueM [TcType]
patternFieldTypes parent children
  | Syn.PLit _ literal <- peelPattern parent,
    isBoxedCharacterLiteral literal =
      (: []) <$> boxedCharFieldType
  -- A nested GADT pattern can refine a child annotation. The parent
  -- alternative must bind the fields before that refinement takes effect.
  -- Its checked constructor type supplies the unrefined field types.
  | Just annotation <- patternAnnotation parent,
    let (_, body) = peelForAlls (tcAnnType annotation)
        (_, constructorType) = peelConstraints body
        (fields, _) = splitFunctionType constructorType,
    length fields == length children =
      pure fields
  -- A child with a cast has the cast target as its checked type. The field
  -- has the type that the constructor declares, and the match on the child
  -- casts the field to the target. A given equality can make the two types
  -- different: a tuple pattern can get @(Int, Wrap p)@ for the field type
  -- @(Int, Key p)@ when @Key p ~ Wrap p@ is a given.
  --
  -- The checked pattern type supplies the universal variables. The
  -- alternative binds the pattern type variables in the order of the
  -- existential variables, thus these supply the existential variables. The
  -- child types cannot supply them, because a child with a cast does not
  -- have the field type.
  | any (isJust . patternScrutineeCast) children = do
      maybeInfo <- patternDataCon parent
      useType <- requiredPatternType parent
      maybeUniversals <- maybe (pure Nothing) (`constructorSubstitution` useType) maybeInfo
      let typeVariables = patternTypeVariables parent
      case maybeInfo of
        Just info
          | length (dciFields info) == length children,
            length (dciExTyVars info) == length typeVariables,
            Just universals <- maybeUniversals -> do
              let existentials = Map.fromList (zip (map tvUnique (dciExTyVars info)) (map TcTyVar typeVariables))
                  substitution = Map.union universals existentials
              pure [applySubst substitution (dcfiType field) | field <- dciFields info]
        _ -> mapM requiredPatternType children
  | otherwise = mapM requiredPatternType children

patternMatchBindings :: Syn.Pattern -> Binder -> TcType -> ValueM [(Entity, (Binder, TcType))]
patternMatchBindings pattern' binder ty =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternMatchBindings inner binder ty
    Syn.PTc _ inner -> patternMatchBindings inner binder ty
    Syn.PParen inner -> patternMatchBindings inner binder ty
    Syn.PStrict inner -> patternMatchBindings inner binder ty
    Syn.PIrrefutable inner -> patternMatchBindings inner binder ty
    Syn.PTypeSig inner _ -> patternMatchBindings inner binder ty
    Syn.PVar name -> binderEntry name binder ty
    Syn.PAs name inner -> (<>) <$> binderEntry name binder ty <*> patternMatchBindings inner binder ty
    _ -> pure []

binderEntry :: Syn.UnqualifiedName -> Binder -> TcType -> ValueM [(Entity, (Binder, TcType))]
binderEntry name binder ty = do
  key <- requiredBinderKey name
  pure [(key, (binder, ty))]

-- | The constructor pattern under the wrappers of a pattern. A string literal
-- pattern peels to the list pattern of its characters.
peelPattern :: Syn.Pattern -> Syn.Pattern
peelPattern pattern' = go pattern'
  where
    go inner =
      case inner of
        _
          | Just view <- overloadedListView inner -> view
        Syn.PSourceSpan _ next -> go next
        Syn.PTc _ next -> go next
        Syn.PParen next -> go next
        Syn.PStrict next -> go next
        Syn.PIrrefutable next -> go next
        Syn.PAs _ next -> go next
        Syn.PTypeSig next _ -> go next
        Syn.PLit _ literal
          | Just expanded <- stringLiteralListPattern (patternType (patternBelowScrutineeCast pattern')) literal -> expanded
        _ -> inner

-- | Under OverloadedLists, the type checker gives the @toList@ name of a
-- list pattern its checked type, from the scrutinee type to the list type.
-- The pattern is then the view pattern @(toList -> [p1, ..., pn])@, as in
-- GHC. The view function is the method occurrence, with the cast that the
-- type checker put on the method name.
overloadedListView :: Syn.Pattern -> Maybe Syn.Pattern
overloadedListView pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> overloadedListView inner
    Syn.PTc _ inner -> overloadedListView inner
    Syn.PList (Just match) items
      | toList <- Syn.listMatchToList match,
        Just checked <- nameAnnotation toList,
        TcFunTy _ listType <- tcAnnType checked ->
          let method = maybe id (Syn.ETc . Syn.ExprCast) (Syn.nameCast toList) (Syn.EVar toList)
              listPattern = Syn.PTc (Syn.PatternType (typePattern listType)) (Syn.PList Nothing items)
           in Just (Syn.PView method listPattern)
    _ -> Nothing

-- | A string literal pattern as the list pattern of its characters. The
-- element type comes from the checked list type of the pattern, so every
-- character pattern carries the type that the match compiler needs.
stringLiteralListPattern :: Maybe TcType -> Syn.Literal -> Maybe Syn.Pattern
stringLiteralListPattern patternTy literal =
  case (Syn.peelLiteralSourceSpan literal, patternTy) of
    (Syn.LitString value source, Just (TcTyCon tyCon [elementType]))
      | tyConName tyCon == "[]" ->
          Just (Syn.PList Nothing [characterPattern elementType source char | char <- stringLiteralCharacters value source])
    _ -> Nothing
  where
    characterPattern elementType source char =
      Syn.PTc (Syn.PatternType (typePattern elementType)) (Syn.PLit Syn.LiteralMatchFixed (Syn.LitChar char source))

requiredPatternType :: Syn.Pattern -> ValueM TcType
requiredPatternType pattern' =
  case checkedType of
    Just ty
      | not (patternIsDefault pattern') -> pure (constructorResultType (length (patternChildren pattern')) ty)
      | otherwise -> pure ty
    Nothing -> failValue ("missing checked pattern type: " <> take 80 (show pattern'))
  where
    checkedType
      | patternIsDefault pattern' = patternType pattern'
      | otherwise = (tcAnnType <$> patternAnnotation (patternBelowScrutineeCast pattern')) <|> patternType pattern'

patternType :: Syn.Pattern -> Maybe TcType
patternType pattern' =
  case pattern' of
    Syn.PVar name -> nameTcType name
    Syn.PTc info inner -> (tcAnnType <$> patternInfoType info) <|> patternType inner
    Syn.PSourceSpan _ inner -> patternType inner
    Syn.PLit match literal -> literalType literal <|> (tcAnnType <$> literalMatchAnnotation match)
    Syn.PNegLit match literal -> literalType literal <|> (tcAnnType <$> literalMatchAnnotation match)
    Syn.PNPlusK _ name _ -> nameTcType name
    Syn.PParen inner -> patternType inner
    Syn.PStrict inner -> patternType inner
    Syn.PIrrefutable inner -> patternType inner
    Syn.PAs name inner -> nameTcType name <|> patternType inner
    Syn.PTypeSig inner _ -> patternType inner
    _ -> Nothing

literalType :: Syn.Literal -> Maybe TcType
literalType literal =
  case literal of
    Syn.LitTc info _ -> Just info
    Syn.LitSourceSpan _ inner -> literalType inner
    _ -> Nothing

nameTcType :: Syn.UnqualifiedName -> Maybe TcType
nameTcType name =
  tcBinderAnnType <$> Syn.unqualifiedNameTc name

patternDataCon :: Syn.Pattern -> ValueM (Maybe DataConInfo)
patternDataCon pattern' = do
  constructor <- patternConstructor pattern'
  case constructor of
    AltData name -> constructorInfoByName name
    _ -> pure Nothing

flattenChildren :: [TcType] -> [FieldRep] -> [Syn.Pattern] -> ValueM (Maybe [Syn.Pattern])
flattenChildren fieldTypes reps patterns
  | length fieldTypes /= length reps || length reps /= length patterns = pure Nothing
  | otherwise = do
      parts <- sequence (zipWith3 flattenField fieldTypes reps patterns)
      pure (concat <$> sequence parts)

-- | The checked type of a nested constructor, or the type of its field.
-- A nested unboxed constructor often has no annotation of its own.
patternUseType :: Syn.Pattern -> TcType -> TcType
patternUseType pattern' fieldType =
  case patternType pattern' of
    Just ty -> constructorResultType (length (patternChildren pattern')) ty
    Nothing -> fieldType

flattenField :: TcType -> FieldRep -> Syn.Pattern -> ValueM (Maybe [Syn.Pattern])
flattenField fieldType rep pattern' =
  case rep of
    RepStored ty _ ->
      pure (Just [annotatePattern ty pattern'])
    RepUnpack key _ ->
      case peelUnpackPattern pattern' of
        Nothing -> pure Nothing
        Just inner -> do
          info <- constructorByKey key
          actual <- patternConstructor inner
          let (package, moduleName', constructorName) = key
              expected = Name constructorName SortDataConstructor (OriginTop package moduleName')
          if actual == AltData expected
            then do
              substitution <- fromMaybe Map.empty <$> constructorSubstitution info (patternUseType inner fieldType)
              let innerTypes = [applySubst substitution (dcfiType field) | field <- dciFields info]
                  innerReps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
              flattenChildren innerTypes innerReps (patternChildren inner)
            else pure Nothing
    RepCast tyCon arguments innerRep ->
      case peelUnpackPattern pattern' of
        Nothing -> pure Nothing
        Just inner -> do
          dataType <- lookupNewtypeTyCon tyCon
          case dtiConstructors dataType of
            [constructor] -> do
              let TcModuleIdentity package moduleName' = dciOrigin constructor
                  expected = Name (dciName constructor) SortDataConstructor (OriginTop package moduleName')
              actual <- patternConstructor inner
              case (actual == AltData expected, patternChildren inner) of
                (True, [child]) -> do
                  innerType <- newtypeFieldTypeOf tyCon arguments
                  flattenField innerType innerRep child
                _ -> pure Nothing
            _ -> pure Nothing

-- | The constructor pattern under the wrappers of one subpattern.
-- 'Nothing' means the subpattern does not flatten, so the alternative
-- rebuilds the field and matches the subpattern against it.
peelUnpackPattern :: Syn.Pattern -> Maybe Syn.Pattern
peelUnpackPattern pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> peelUnpackPattern inner
    Syn.PTc _ inner -> peelUnpackPattern inner
    Syn.PParen inner -> peelUnpackPattern inner
    Syn.PStrict inner -> peelUnpackPattern inner
    Syn.PTypeSig inner _ -> peelUnpackPattern inner
    Syn.PCon {} -> Just pattern'
    Syn.PInfix {} -> Just pattern'
    Syn.PTuple {} -> Just pattern'
    _ -> Nothing

annotatePattern :: TcType -> Syn.Pattern -> Syn.Pattern
annotatePattern ty pattern'
  | isJust (patternType pattern') = pattern'
  | otherwise = Syn.PTc (Syn.PatternType (typePattern ty)) pattern'

specializeFlattened :: Text -> [TcType] -> [FieldRep] -> [MatchColumn] -> MatchWork -> ValueM (Maybe MatchWork)
specializeFlattened key sourceTypes reps fields (match, locals) =
  case Syn.matchPats match of
    pattern' : rest
      | patternIsDefault pattern' ->
          let wildcards = map ((`annotatePattern` Syn.PWildcard) . snd) fields
           in pure (Just (match {Syn.matchPats = wildcards <> rest}, locals))
      | patternKey pattern' == key -> do
          flattened <- flattenChildren sourceTypes reps (patternChildren pattern')
          case flattened of
            Nothing -> pure Nothing
            Just leaves -> do
              let annotated = zipWith (annotatePattern . snd) fields leaves
              extra <-
                concat
                  <$> mapM
                    (\(child, (field, fieldType)) -> patternMatchBindings child field fieldType)
                    (zip annotated fields)
              pure (Just (match {Syn.matchPats = annotated <> rest}, locals <> matchBinderLocals extra))
      | otherwise -> pure Nothing
    [] -> pure Nothing

boxedCharFieldType :: ValueM TcType
boxedCharFieldType = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (TcTyCon (mkTyConWithOrigin package "GHC.Prim" "Char#" 0) [])

numericRepresentation :: TcKinds -> Syn.NumericType -> TcType
numericRepresentation kinds numericType =
  case numericType of
    Syn.TInteger -> intRep kinds
    Syn.TIntHash -> intRep kinds
    Syn.TWordHash -> wordRep kinds
    Syn.TInt8Hash -> int8Rep kinds
    Syn.TInt16Hash -> int16Rep kinds
    Syn.TInt32Hash -> int32Rep kinds
    Syn.TInt64Hash -> int64Rep kinds
    Syn.TWord8Hash -> word8Rep kinds
    Syn.TWord16Hash -> word16Rep kinds
    Syn.TWord32Hash -> word32Rep kinds
    Syn.TWord64Hash -> word64Rep kinds
