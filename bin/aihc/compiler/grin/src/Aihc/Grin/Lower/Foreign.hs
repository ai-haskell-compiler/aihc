{-# LANGUAGE OverloadedStrings #-}

-- | The lowering of foreign calls, foreign exports, and compiler primitives
-- to GRIN.
module Aihc.Grin.Lower.Foreign
  ( lowerForeignCallBody,
    lowerForeignExport,
    foreignFunction,
    foreignDependencies,
    lowerRunRW,
    splitOperationalFunctionType,
    splitOperationalArrows,
    splitForAlls,
  )
where

import Aihc.Fc qualified as Fc
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Grin.Lower.Env (LowerEnv (..), LowerM, LowerState (..), applyArgumentGroups, applySubstitution, constructorTag, declarePrimitive, emitFunction, extendTypeBinder, freshFunction, freshVar, liftEither, reduce, stableGlobalName, throwLower, valueGlobalName)
import Aihc.Grin.Lower.Representation (dataAlt, freshVarsForType, runtimeRep, splitFunctionType)
import Aihc.Grin.Syntax
import Control.Monad (unless, zipWithM)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The body of a foreign call with the values of every argument.
lowerForeignCallBody :: LowerEnv -> Fc.ForeignCall -> ForeignDependencies -> [Fc.Type] -> [[GrinValue]] -> Fc.Type -> GrinRep -> LowerM GrinExpr
lowerForeignCallBody env call dependencies argumentTypes valueGroups resultType resultRep = do
  let name = Fc.foreignCallName call
      arity = length argumentTypes
  case Fc.foreignCallConvention call of
    Fc.Prim -> do
      unless (Fc.nameText name `elem` compilerPrimitives) $
        declarePrimitive (Fc.nameText name) arity resultRep
      lowerPrimitiveBody resultRep (Fc.nameText name) valueGroups
    Fc.CCall specification
      | Fc.CCallWrapper <- Fc.ccallTarget specification ->
          lowerForeignWrapper env call specification dependencies argumentTypes valueGroups resultType
    Fc.CCall specification -> do
      let foreignCall = lowerForeignCall name specification
      declareForeignCall foreignCall
      lowerForeignBody env dependencies foreignCall argumentTypes valueGroups resultType

-- | Reverse the checked foreign adapters for a callback.
lowerForeignWrapper :: LowerEnv -> Fc.ForeignCall -> Fc.CCallSpec -> ForeignDependencies -> [Fc.Type] -> [[GrinValue]] -> Fc.Type -> LowerM GrinExpr
lowerForeignWrapper env call specification dependencies argumentTypes valueGroups resultType = do
  callbackType <- case argumentTypes of
    first : _ -> pure first
    _ -> throwLower "a wrapper needs a callback"
  let descriptor = lowerForeignCall (Fc.foreignCallName call) specification
      callbackSignature = grinForeignCallSignature descriptor
      rawReps = grinForeignOperandReps callbackSignature
      wrapper = descriptor {grinForeignCallSignature = GrinForeignSignature [GrinForeignClosure] GrinForeignAddr GrinForeignRealWorld}
  declareForeignCall wrapper
  adapter <- foreignCallbackAdapter env dependencies callbackType callbackSignature
  closure <- freshVar "callback_adapter" liftedGrinRep
  callback <- case concat valueGroups of
    [one] -> pure one
    _ -> throwLower "a wrapper needs one runtime callback value"
  outputTypes <- sourceValueTypes env resultType
  output <- case outputTypes of
    [(source, representation)] -> adaptForeignResult env dependencies source representation AddrRep (GrinForeignCallExpr wrapper [GrinVarValue closure])
    _ -> throwLower "a wrapper must produce a function pointer"
  pure (GrinBind [closure] (GrinStore (GrinNode (GrinClosure adapter [rawReps]) [callback])) output)

-- | The function that a C callback runs: it takes the captured Haskell
-- function and the raw C arguments, boxes the arguments, applies the
-- function, and gives the raw C result. A @wrapper@ import and a foreign
-- export both use it.
foreignCallbackAdapter :: LowerEnv -> ForeignDependencies -> Fc.Type -> GrinForeignSignature -> LowerM FunctionName
foreignCallbackAdapter env dependencies callbackType callbackSignature = do
  (sourceArguments, sourceResult) <- splitOperationalFunctionType env dependencies callbackType
  let rawReps = grinForeignOperandReps callbackSignature
      resultRep = foreignTypeRuntimeRep (grinForeignResultType callbackSignature)
  adapter <- freshFunction "foreign_callback"
  captured <- freshVar "callback" liftedGrinRep
  raw <- mapM (freshVar "callback_argument") rawReps
  resultTypes <- sourceValueTypes env sourceResult
  (resultSource, resultSourceRep) <- case resultTypes of
    [one] -> pure one
    _ -> throwLower "a callback must produce one source value"
  sourceGroups <- mapM (freshVarsForType env . ("callback_box",)) sourceArguments
  let sourceValues' = map (map GrinVarValue) sourceGroups
  result <- freshVar "callback_result" resultSourceRep
  finish <-
    if resultRep == TupleRep []
      then do
        forced <- freshVar "callback_unit" resultSourceRep
        pure (GrinBind [forced] (GrinEval EvalUpdate resultSourceRep (GrinVarValue result)) (GrinConstant []))
      else adaptForeignOperands env dependencies [((resultSource, GrinVarValue result), resultRep)] (pure . GrinConstant)
  body <- applyCallback (GrinVarValue captured) sourceValues' result resultSourceRep finish
  boxedBody <- boxArguments (zip sourceArguments sourceGroups) raw body
  emitFunction (GrinFunction adapter (captured : raw) (ResultRep resultRep) boxedBody)
  pure adapter
  where
    boxArguments [] [] body = pure body
    boxArguments ((_, []) : rest) raw body = boxArguments rest raw body
    boxArguments ((source, [boxed]) : rest) (raw : remaining) body = do
      inner <- boxArguments rest remaining body
      expression <- adaptForeignResult env dependencies source (grinVarRuntimeRep boxed) (grinVarRuntimeRep raw) (GrinConstant [GrinVarValue raw])
      pure (GrinBind [boxed] expression inner)
    boxArguments _ _ _ = throwLower "callback argument layouts do not match the C ABI"
    applyCallback function [] result representation finish = pure (GrinBind [result] (GrinEval EvalUpdate representation function) finish)
    applyCallback function groups result representation finish = do
      evaluated <- freshVar "callback_function" liftedGrinRep
      applied <- applyArgumentGroups (ResultRep representation) (GrinVarValue evaluated) groups
      pure (GrinBind [evaluated] (GrinEval EvalUpdate liftedGrinRep function) (GrinBind [result] applied finish))


-- | Lower a foreign export. The C function of the export applies a static
-- closure: the callback adapter with the exported value. The closure is a
-- public global, so no pass drops it, and the foreign call record with the
-- 'GrinForeignExport' target names it. The expression gives the exported
-- value.
lowerForeignExport :: LowerEnv -> Fc.ForeignCall -> Fc.CCallSpec -> [Fc.Expr] -> LowerM GrinExpr
lowerForeignExport env call specification arguments = do
  name <- case arguments of
    [argument] | Just variable <- exportedVariable argument -> pure variable
    _ -> throwLower ("a foreign export must give one top-level value: " <> T.unpack (Fc.ccallSymbol specification))
  exportedType <- case Fc.foreignCallType call of
    Fc.TyFun _ _ argumentType _ -> pure argumentType
    _ -> throwLower "a foreign export call must have a function type"
  dependencies <- foreignDependencies env call
  let descriptor = lowerForeignCall name specification
      signature = grinForeignCallSignature descriptor
      globalName = "$fexport$" <> Fc.ccallSymbol specification
  exported <- valueGlobalName env name
  adapter <- foreignCallbackAdapter env dependencies exportedType signature
  let node = GrinNode (GrinClosure adapter [grinForeignOperandReps signature]) [GrinGlobalValue exported]
  modify' (\state -> state {lowerExportGlobals = Map.insert globalName node (lowerExportGlobals state)})
  declareForeignCall descriptor {grinForeignCallName = globalName}
  pure (GrinEval EvalUpdate liftedGrinRep (GrinGlobalValue exported))
  where
    exportedVariable expression =
      case expression of
        Fc.ExVar variable -> Just variable
        Fc.ExTyApp inner _ -> exportedVariable inner
        Fc.ExCast inner _ -> exportedVariable inner
        Fc.ExPack _ _ inner -> exportedVariable inner
        _ -> Nothing

-- | The function of a foreign import that takes every argument of the
-- import. The module has one such function for each import that it applies
-- to too few arguments.
foreignFunction :: LowerEnv -> Fc.ForeignCall -> ForeignDependencies -> [Fc.Type] -> Fc.Type -> GrinRep -> LowerM FunctionName
foreignFunction env call dependencies argumentTypes resultType resultRep = do
  let name = Fc.foreignCallName call
      key = stableGlobalName name
  known <- gets (Map.lookup key . lowerForeignFunctions)
  case known of
    Just functionName -> pure functionName
    Nothing -> do
      functionName <- freshFunction (Fc.nameText name <> "_foreign")
      modify' (\state -> state {lowerForeignFunctions = Map.insert key functionName (lowerForeignFunctions state)})
      argumentGroups <-
        mapM
          (\(index, argumentType) -> freshVarsForType env ("foreign_argument_" <> T.pack (show index), argumentType))
          (zip [0 :: Int ..] argumentTypes)
      body <- lowerForeignCallBody env call dependencies argumentTypes (map (map GrinVarValue) argumentGroups) resultType resultRep
      emitFunction
        GrinFunction
          { grinFunctionName = functionName,
            grinFunctionParameters = concat argumentGroups,
            grinFunctionResultRep = ResultRep resultRep,
            grinFunctionBody = body
          }
      pure functionName

declareForeignCall :: GrinForeignCall -> LowerM ()
declareForeignCall foreignCall = do
  known <- gets (Map.lookup (grinForeignCallName foreignCall) . lowerForeignCalls)
  case known of
    Just existing
      | existing /= foreignCall ->
          throwLower ("GRIN module calls two different C functions under one name: " <> T.unpack (grinForeignCallName foreignCall))
    _ -> modify' (\state -> state {lowerForeignCalls = Map.insert (grinForeignCallName foreignCall) foreignCall (lowerForeignCalls state)})

-- | The declarations that a foreign import names, which lowering uses to
-- look through newtypes and to box and unbox the values of the import.
data ForeignDependencies = ForeignDependencies
  { foreignAxioms :: ![Fc.AxiomDecl],
    foreignConstructors :: ![Fc.Name]
  }

foreignDependencies :: LowerEnv -> Fc.ForeignCall -> LowerM ForeignDependencies
foreignDependencies env call = do
  axioms <- mapM lookupAxiom [name | Fc.ForeignAxiom name <- dependencies]
  pure (ForeignDependencies axioms [name | Fc.ForeignConstructor name <- dependencies])
  where
    dependencies = Fc.foreignCallDependencies call
    lookupAxiom name =
      case Map.lookup name (TypeOf.teAxioms (lowerTypes env)) of
        Just axiom -> pure axiom
        Nothing -> throwLower ("GRIN cannot find an explicit foreign axiom: " <> show name)

compilerPrimitives :: [Text]
compilerPrimitives = ["aihcExit#", "unsafeCoerce#", "raise#", "raiseIO#", "catch#", "runRW#", "keepAlive#", "seq#"]

-- | A primitive call with the values of every argument. A compiler primitive
-- never comes here: its call is always saturated, so 'lowerSpecialApplication'
-- lowers it from its argument expressions.
lowerPrimitiveBody :: GrinRep -> Text -> [[GrinValue]] -> LowerM GrinExpr
lowerPrimitiveBody resultRep name valueGroups
  | name == "proxy#", null valueGroups = pure (GrinConstant [])
  | name `elem` compilerPrimitives = throwLower ("GRIN cannot lower a compiler primitive from values: " <> T.unpack name)
  | otherwise = pure (GrinPrimitiveCall resultRep name (concat valueGroups))

-- | Apply a state transformer to the real world token. The token has no
-- runtime value, so the transformer gets no argument.
lowerRunRW :: GrinResultRep -> GrinValue -> LowerM GrinExpr
lowerRunRW resultRep action = do
  evaluatedAction <- freshVar "run_rw_action" liftedGrinRep
  pure
    ( GrinBind
        [evaluatedAction]
        (GrinEval EvalUpdate liftedGrinRep action)
        (GrinApply resultRep (GrinVarValue evaluatedAction) [[]])
    )

-- | Lower a foreign call body. Each adapter declares the primitive it
-- emits, so the module carries a declaration for every one of them.
lowerForeignBody :: LowerEnv -> ForeignDependencies -> GrinForeignCall -> [Fc.Type] -> [[GrinValue]] -> Fc.Type -> LowerM GrinExpr
lowerForeignBody env dependencies foreignCall argumentTypes valueGroups resultType = do
  operands <- concat <$> zipWithM (sourceValues env) argumentTypes valueGroups
  resultValues <- sourceValueTypes env resultType
  let signature = grinForeignCallSignature foreignCall
      expectedOperands = grinForeignOperandReps signature
      resultReps = grinForeignCallResultReps signature
  if length operands /= length expectedOperands
    then throwLower ("GRIN foreign source arguments do not match the C ABI: " <> T.unpack (grinForeignCallName foreignCall))
    else case (resultValues, resultReps) of
      ([(resultValueType, resultValueRep)], [foreignResultRep]) ->
        adaptForeignOperands env dependencies (zip operands expectedOperands) $ \values ->
          adaptForeignResult env dependencies resultValueType resultValueRep foreignResultRep (GrinForeignCallExpr foreignCall values)
      -- A C procedure gives no value; the Haskell result is the nullary
      -- constructor of its type, which is the unit type in practice.
      ([(resultValueType, resultValueRep)], [])
        | isLiftedRuntimeRep resultValueRep -> do
            tag <- findNullaryConstructor env dependencies resultValueType
            adaptForeignOperands env dependencies (zip operands expectedOperands) $ \values ->
              pure (GrinBind [] (GrinForeignCallExpr foreignCall values) (GrinStore (GrinNode (GrinConstructor tag 0) [])))
      _ -> throwLower ("GRIN foreign result does not match the C ABI: " <> T.unpack (grinForeignCallName foreignCall))

-- | The primitive that gives the payload address of a byte array.
byteArrayContentsPrimitive :: Text
byteArrayContentsPrimitive = "byteArrayContents#"

-- | The primitives that rewrite a value from one runtime representation to
-- the other, each with the representation it gives, for a foreign type that
-- GRIN and the C ABI hold at different widths.
--
-- Only @Char#@ is such a type: a code point lives in a word slot, which is
-- what the @Char#@ primops read and write, while C sees a code point as the
-- 32-bit @HsChar@. It is also the only entry of the type checker's
-- @primitiveForeignTypes@ whose C representation differs from its GRIN one,
-- so this pair of representations identifies it. The conversion goes through
-- @Int#@ because that is the representation a @Char#@ converts to.
widthAdapter :: GrinRep -> GrinRep -> Maybe [(Text, GrinRep)]
widthAdapter from to =
  lookup
    (from, to)
    [ ((WordRep, Word32Rep), [("ord#", IntRep), ("wordToWord32#", Word32Rep)]),
      ((Word32Rep, WordRep), [("word32ToWord#", WordRep), ("chr#", WordRep)])
    ]

-- | Whether a value of one representation can cross the C boundary as the
-- other.
adaptableReps :: GrinRep -> GrinRep -> Bool
adaptableReps left right = left == right || isJust (widthAdapter left right) || isJust (widthAdapter right left)

-- | Hand a value to the continuation at the target representation,
-- converting it first when the two differ in width, and declare the
-- primitive that converts it.
adaptForeignWidth :: GrinRep -> GrinRep -> GrinValue -> (GrinValue -> LowerM GrinExpr) -> LowerM GrinExpr
adaptForeignWidth valueRep targetRep value continuation
  | valueRep == targetRep = continuation value
  | otherwise = case widthAdapter valueRep targetRep of
      Nothing -> throwLower ("GRIN cannot convert the foreign representation " <> show valueRep <> " to " <> show targetRep)
      Just steps -> convert value steps
  where
    convert current [] = continuation current
    convert current ((primitive, stepRep) : rest) = do
      declarePrimitive primitive 1 stepRep
      converted <- freshVar "foreign_width" stepRep
      body <- convert (GrinVarValue converted) rest
      pure (GrinBind [converted] (GrinPrimitiveCall stepRep primitive [current]) body)

-- | A byte array value that a foreign call receives as an address.
isByteArrayOperand :: GrinValue -> GrinRep -> Bool
isByteArrayOperand value expectedRep =
  grinValueRuntimeRep value == BoxedRep Unlifted && expectedRep == AddrRep

sourceValues :: LowerEnv -> Fc.Type -> [GrinValue] -> LowerM [(Fc.Type, GrinValue)]
sourceValues env sourceType values = do
  types <- sourceValueTypes env sourceType
  if length types == length values
    then pure (zip (map fst types) values)
    else throwLower ("GRIN cannot match source values to type: " <> show sourceType)

sourceValueTypes :: LowerEnv -> Fc.Type -> LowerM [(Fc.Type, GrinRep)]
sourceValueTypes env sourceType = do
  representation <- liftEither (runtimeRep env sourceType)
  case representation of
    TupleRep fields -> do
      let (_, arguments) = collectTypeApplications (reduce env sourceType)
          fieldTypes = drop (length arguments - length fields) arguments
      if length fieldTypes /= length fields
        then throwLower ("GRIN cannot find unboxed tuple fields for type: " <> show sourceType)
        else fmap concat (zipWithM sourceFieldTypes fieldTypes fields)
    _ -> pure [(sourceType, component) | component <- runtimeRepComponents representation]
  where
    sourceFieldTypes fieldType fieldRep =
      case runtimeRepComponents fieldRep of
        [] -> pure []
        [component] -> pure [(fieldType, component)]
        _ -> throwLower ("GRIN does not support a nested tuple foreign value: " <> show fieldType)

adaptForeignOperands :: LowerEnv -> ForeignDependencies -> [((Fc.Type, GrinValue), GrinRep)] -> ([GrinValue] -> LowerM GrinExpr) -> LowerM GrinExpr
adaptForeignOperands env dependencies operands continuation = go [] operands
  where
    go values [] = extract [] (reverse values)
    go values (((sourceType, value), expectedRep) : rest)
      | grinValueRuntimeRep value == expectedRep = go ((value, False) : values) rest
      -- Defer payload addresses until all other operands are ready.
      | isByteArrayOperand value expectedRep = go ((value, True) : values) rest
      -- An unboxed argument that C takes at another width, such as a Char#.
      | isJust (widthAdapter (grinValueRuntimeRep value) expectedRep) =
          adaptForeignWidth (grinValueRuntimeRep value) expectedRep value $ \converted ->
            go ((converted, False) : values) rest
      -- A Bool argument is the index of its constructor: False is 0 and
      -- True is 1.
      | isLiftedRuntimeRep (grinValueRuntimeRep value),
        Just (falseName, trueName) <- findBoolConstructors env dependencies sourceType = do
          falseAlt <- dataAlt env falseName
          trueAlt <- dataAlt env trueName
          evaluated <- freshVar "foreign_box" liftedGrinRep
          caseBinder <- freshVar "foreign_box_case" liftedGrinRep
          index <- freshVar "foreign_index" expectedRep
          body <- go ((GrinVarValue index, False) : values) rest
          let literal = GrinConstant . pure . GrinLitValue . GrinLitInt expectedRep
          pure
            ( GrinBind
                [evaluated]
                (GrinEval EvalUpdate liftedGrinRep value)
                ( GrinBind
                    [index]
                    ( GrinCase
                        (GrinVarValue evaluated)
                        caseBinder
                        [GrinAlt falseAlt [] (literal 0), GrinAlt trueAlt [] (literal 1)]
                    )
                    body
                )
            )
      | isLiftedRuntimeRep (grinValueRuntimeRep value) = do
          (constructor, fieldRep) <- findUnaryConstructor env dependencies sourceType expectedRep
          alternative <- dataAlt env constructor
          evaluated <- freshVar "foreign_box" liftedGrinRep
          caseBinder <- freshVar "foreign_box_case" liftedGrinRep
          field <- freshVar "foreign_field" fieldRep
          body <- adaptForeignWidth fieldRep expectedRep (GrinVarValue field) $ \converted ->
            go ((converted, False) : values) rest
          pure
            ( GrinBind
                [evaluated]
                (GrinEval EvalUpdate liftedGrinRep value)
                ( GrinCase
                    (GrinVarValue evaluated)
                    caseBinder
                    [GrinAlt alternative [field] body]
                )
            )
      | otherwise = throwLower ("GRIN cannot adapt a foreign argument representation: " <> show sourceType)
    extract addresses [] = continuation (reverse addresses)
    -- A byte array gives the address of its payload. Another unlifted heap
    -- object, such as a ThreadId#, is already the value that C takes.
    extract addresses ((value, payload) : rest)
      | payload = do
          declarePrimitive byteArrayContentsPrimitive 1 AddrRep
          contents <- freshVar "foreign_contents" AddrRep
          body <- extract (GrinVarValue contents : addresses) rest
          pure (GrinBind [contents] (GrinPrimitiveCall AddrRep byteArrayContentsPrimitive [value]) body)
      | otherwise = extract (value : addresses) rest

adaptForeignResult :: LowerEnv -> ForeignDependencies -> Fc.Type -> GrinRep -> GrinRep -> GrinExpr -> LowerM GrinExpr
adaptForeignResult env dependencies sourceType sourceRep foreignRep foreignExpression
  | sourceRep == foreignRep = pure foreignExpression
  -- An unboxed result that C gives at another width, such as a Char#.
  | isJust (widthAdapter foreignRep sourceRep) = do
      result <- freshVar "foreign_result" foreignRep
      body <- adaptForeignWidth foreignRep sourceRep (GrinVarValue result) (pure . GrinConstant . (: []))
      pure (GrinBind [result] foreignExpression body)
  -- A Bool result is False for 0 and True for every other value, as GHC
  -- reads an HsBool.
  | isLiftedRuntimeRep sourceRep,
    Just (falseTag, trueTag) <- findBoolConstructors env dependencies sourceType = do
      result <- freshVar "foreign_result" foreignRep
      caseBinder <- freshVar "foreign_result_case" foreignRep
      let store name = GrinStore (GrinNode (GrinConstructor (constructorTag name) 0) [])
      pure
        ( GrinBind
            [result]
            foreignExpression
            ( GrinCase
                (GrinVarValue result)
                caseBinder
                [GrinAlt (GrinLitAlt (GrinLitInt foreignRep 0)) [] (store falseTag), GrinAlt GrinDefaultAlt [] (store trueTag)]
            )
        )
  | isLiftedRuntimeRep sourceRep = do
      (tag, fieldRep) <- findUnaryConstructor env dependencies sourceType foreignRep
      result <- freshVar "foreign_result" foreignRep
      body <- adaptForeignWidth foreignRep fieldRep (GrinVarValue result) $ \converted ->
        pure (GrinStore (GrinNode (GrinConstructor (constructorTag tag) 0) [converted]))
      pure (GrinBind [result] foreignExpression body)
  | otherwise = throwLower ("GRIN cannot adapt a foreign result representation: " <> show sourceType)

findUnaryConstructor :: LowerEnv -> ForeignDependencies -> Fc.Type -> GrinRep -> LowerM (Fc.Name, GrinRep)
findUnaryConstructor env dependencies resultType expectedRep =
  case candidates of
    result : _ -> pure result
    [] -> throwLower ("GRIN cannot find a unary constructor adapter for type: " <> show resultType <> " among the constructors " <> show (foreignConstructors dependencies))
  where
    candidates =
      [ (name, fieldRep)
      | (name, [fieldType]) <- foreignConstructorFields env dependencies resultType,
        Right fieldRep <- [runtimeRep env fieldType],
        adaptableReps fieldRep expectedRep
      ]

-- | The two nullary constructors of a @Bool@ value, in declaration order,
-- when the foreign dependencies name them for the type.
findBoolConstructors :: LowerEnv -> ForeignDependencies -> Fc.Type -> Maybe (Fc.Name, Fc.Name)
findBoolConstructors env dependencies sourceType =
  case nullaryConstructors env dependencies sourceType of
    [falseName, trueName] -> Just (falseName, trueName)
    _ -> Nothing

-- | The constructor of a type with no fields, such as the unit constructor.
findNullaryConstructor :: LowerEnv -> ForeignDependencies -> Fc.Type -> LowerM Text
findNullaryConstructor env dependencies resultType =
  case nullaryConstructors env dependencies resultType of
    name : _ -> pure (constructorTag name)
    [] -> throwLower ("GRIN cannot find a nullary constructor adapter for type: " <> show resultType)

nullaryConstructors :: LowerEnv -> ForeignDependencies -> Fc.Type -> [Fc.Name]
nullaryConstructors env dependencies sourceType =
  [name | (name, []) <- foreignConstructorFields env dependencies sourceType]

-- | The data constructors of a type that the foreign dependencies name, each
-- with the types of its fields.
foreignConstructorFields :: LowerEnv -> ForeignDependencies -> Fc.Type -> [(Fc.Name, [Fc.Type])]
foreignConstructorFields env dependencies targetType =
  [ (name, fieldTypes)
  | name <- foreignConstructors dependencies,
    Fc.nameSort name == Fc.SortDataConstructor,
    Just constructorType <- [Map.lookup name (TypeOf.teHeaders (lowerTypes env))],
    Just fieldTypes <- [instantiateConstructorFields env dependencies constructorType targetType]
  ]

instantiateConstructorFields :: LowerEnv -> ForeignDependencies -> Fc.Type -> Fc.Type -> Maybe [Fc.Type]
instantiateConstructorFields env dependencies constructorType targetType = do
  let (binders, monotype) = splitForAlls constructorType
  (fieldTypes, constructorResult) <- either (const Nothing) Just (splitFunctionType monotype)
  -- The constructor binders are local to the constructor type. A type
  -- argument of the enclosing code can have the same name, so remove those
  -- names from the substitution before the match.
  let binderNames = map Fc.binderName binders
      matchEnv = env {lowerTypeSubstitution = foldr Map.delete (lowerTypeSubstitution env) binderNames}
  substitution <- matchTypeBinders matchEnv (Map.fromList [(name, Nothing) | name <- binderNames]) constructorResult (applySubstitution env (applyForeignAxioms env dependencies targetType))
  resolved <- sequenceA substitution
  pure (map (TypeOf.substTypes resolved) fieldTypes)

matchTypeBinders :: LowerEnv -> Map Fc.Name (Maybe Fc.Type) -> Fc.Type -> Fc.Type -> Maybe (Map Fc.Name (Maybe Fc.Type))
matchTypeBinders env substitution patternType actualType =
  case (reduce env patternType, reduce env actualType) of
    (Fc.TyVar name, actual)
      | Just current <- Map.lookup name substitution ->
          case current of
            Nothing -> Just (Map.insert name (Just actual) substitution)
            Just previous
              | TypeOf.typesEqual (lowerTypes env) previous actual -> Just substitution
              | otherwise -> Nothing
    (Fc.TyVar name, Fc.TyVar actualName)
      | name == actualName -> Just substitution
    (Fc.TyCon name, Fc.TyCon actualName)
      | name == actualName -> Just substitution
    (Fc.TyApp function argument, Fc.TyApp actualFunction actualArgument) ->
      matchTypeBinders env substitution function actualFunction
        >>= \next -> matchTypeBinders env next argument actualArgument
    (Fc.TyFun r1 r2 argument result, Fc.TyFun actualR1 actualR2 actualArgument actualResult) ->
      matchTypeBinders env substitution r1 actualR1
        >>= \s1 ->
          matchTypeBinders env s1 r2 actualR2
            >>= \s2 ->
              matchTypeBinders env s2 argument actualArgument
                >>= \s3 -> matchTypeBinders env s3 result actualResult
    (Fc.TyEq left right, Fc.TyEq actualLeft actualRight) ->
      matchTypeBinders env substitution left actualLeft
        >>= \next -> matchTypeBinders env next right actualRight
    _ -> Nothing

collectTypeApplications :: Fc.Type -> (Fc.Type, [Fc.Type])
collectTypeApplications = go []
  where
    go arguments (Fc.TyApp function argument) = go (argument : arguments) function
    go arguments function = (function, arguments)

lowerForeignCall :: Fc.Name -> Fc.CCallSpec -> GrinForeignCall
lowerForeignCall name specification =
  GrinForeignCall
    { grinForeignCallName = stableGlobalName name,
      grinForeignCallSymbol = Fc.ccallSymbol specification,
      grinForeignCallTarget = case Fc.ccallTarget specification of
        Fc.CCallWrapper -> GrinForeignWrapper signature
        Fc.CCallFunction -> if unsafe then GrinForeignUnsafeFunction else GrinForeignFunction
        Fc.CCallDynamic -> if unsafe then GrinForeignUnsafeDynamic else GrinForeignDynamic
        Fc.CCallAddress -> GrinForeignAddress
        Fc.CCallFunctionAddress -> GrinForeignFunctionAddress signature
        Fc.CCallExport -> GrinForeignExport,
      grinForeignCallSignature = case Fc.ccallTarget specification of
        -- The call takes no argument and gives the address.
        Fc.CCallFunctionAddress -> GrinForeignSignature [] GrinForeignAddr GrinForeignPure
        _ -> signature
    }
  where
    unsafe = Fc.ccallSafety specification == Fc.ForeignUnsafe
    signature =
      GrinForeignSignature
        { grinForeignArgumentTypes = map lowerForeignType (Fc.ccallArgumentTypes specification),
          grinForeignResultType = lowerForeignType (Fc.ccallResultType specification),
          grinForeignEffect = case Fc.ccallEffect specification of
            Fc.ForeignPure -> GrinForeignPure
            Fc.ForeignRealWorld -> GrinForeignRealWorld
        }

lowerForeignType :: Fc.CAbiType -> GrinForeignType
lowerForeignType foreignType =
  case foreignType of
    Fc.CAbiInt -> GrinForeignInt
    Fc.CAbiInt8 -> GrinForeignInt8
    Fc.CAbiInt16 -> GrinForeignInt16
    Fc.CAbiInt32 -> GrinForeignInt32
    Fc.CAbiInt64 -> GrinForeignInt64
    Fc.CAbiWord -> GrinForeignWord
    Fc.CAbiWord8 -> GrinForeignWord8
    Fc.CAbiWord16 -> GrinForeignWord16
    Fc.CAbiWord32 -> GrinForeignWord32
    Fc.CAbiWord64 -> GrinForeignWord64
    Fc.CAbiFloat -> GrinForeignFloat
    Fc.CAbiDouble -> GrinForeignDouble
    Fc.CAbiAddr -> GrinForeignAddr
    Fc.CAbiHeapObject -> GrinForeignHeapObject
    Fc.CAbiVoid -> GrinForeignVoid

splitOperationalFunctionType :: LowerEnv -> ForeignDependencies -> Fc.Type -> LowerM ([Fc.Type], Fc.Type)
splitOperationalFunctionType env dependencies sourceType =
  case reduce env sourceType of
    Fc.TyForAll binder body -> splitOperationalFunctionType (extendTypeBinder env binder) dependencies body
    Fc.TyFun _ _ argument result -> do
      (arguments, finalResult) <- splitOperationalFunctionType env dependencies result
      pure (argument : arguments, finalResult)
    other ->
      let unwrapped = applyForeignAxioms env dependencies other
       in if TypeOf.typesEqual (lowerTypes env) other unwrapped
            then pure ([], other)
            else splitOperationalFunctionType env dependencies unwrapped

-- | Split a fixed number of arrows off an instantiated type. A newtype
-- around a function, such as @IO@, unwraps through its axiom.
splitOperationalArrows :: LowerEnv -> ForeignDependencies -> Int -> Fc.Type -> LowerM ([Fc.Type], Fc.Type)
splitOperationalArrows env dependencies count sourceType
  | count <= 0 = pure ([], sourceType)
  | otherwise =
      case reduce env sourceType of
        Fc.TyFun _ _ argument result -> do
          (arguments, finalResult) <- splitOperationalArrows env dependencies (count - 1) result
          pure (argument : arguments, finalResult)
        other ->
          let unwrapped = applyForeignAxioms env dependencies other
           in if TypeOf.typesEqual (lowerTypes env) other unwrapped
                then throwLower ("GRIN foreign call type has too few arrows: " <> show sourceType)
                else splitOperationalArrows env dependencies count unwrapped

applyForeignAxioms :: LowerEnv -> ForeignDependencies -> Fc.Type -> Fc.Type
applyForeignAxioms env dependencies = go Set.empty
  where
    go visited sourceType
      | sourceType `Set.member` visited = sourceType
      | otherwise =
          case listToMaybe (mapMaybe (\axiom -> TypeOf.applyRepresentationalAxiom (lowerTypes env) axiom sourceType) (foreignAxioms dependencies)) of
            Just target -> go (Set.insert sourceType visited) target
            Nothing -> sourceType

splitForAlls :: Fc.Type -> ([Fc.Binder], Fc.Type)
splitForAlls sourceType =
  case sourceType of
    Fc.TyForAll binder body ->
      let (binders, result) = splitForAlls body
       in (binder : binders, result)
    _ -> ([], sourceType)
