{-# LANGUAGE OverloadedStrings #-}

-- | The types and the runtime representations of System FC expressions in
-- the lowering to GRIN.
module Aihc.Grin.Lower.Representation
  ( binderRep,
    expressionRuntimeRep,
    expressionResultRep,
    expressionType,
    runtimeRep,
    typeResultRep,
    runtimeComponents,
    lowerLiteral,
    splitFunctionType,
    constructorArgumentTypes,
    constructorResultType,
    dataAlt,
    defaultRuntimeReps,
    freshVarsForBinder,
    freshVarsForType,
  )
where

import Aihc.Fc qualified as Fc
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Fc.Wired qualified as Wired
import Aihc.Grin.Lower.Env (LowerEnv (..), LowerM, applySubstitution, constructorTag, freshVars, liftEither, reduce, throwLower)
import Aihc.Grin.Syntax
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

binderRep :: LowerEnv -> Fc.Binder -> LowerM GrinRep
binderRep env binder = liftEither (runtimeRep env (applySubstitution env (Fc.binderType binder)))

-- | The layout of a value an expression places: one that is bound, stored
-- in a node, scrutinised, or passed as an argument.
expressionRuntimeRep :: LowerEnv -> Fc.Expr -> LowerM GrinRep
expressionRuntimeRep env expression =
  case expression of
    Fc.ExLit literal _ -> literalRep env literal
    _ -> expressionType env expression >>= liftEither . runtimeRep env

-- | What an expression in result position produces: the body of a function,
-- or the call that a body may be. A representation that is still a type
-- variable is a result the function forwards; see 'GrinResultRep'.
expressionResultRep :: LowerEnv -> Fc.Expr -> LowerM GrinResultRep
expressionResultRep env expression =
  case expression of
    Fc.ExLit literal _ -> ResultRep <$> literalRep env literal
    _ -> expressionType env expression >>= liftEither . typeResultRep env

expressionType :: LowerEnv -> Fc.Expr -> LowerM Fc.Type
expressionType env expression =
  case TypeOf.exprTypeWith (lowerTypeSubstitution env) (lowerTypes env) expression of
    Just ty -> pure ty
    Nothing -> throwLower "GRIN cannot determine the checked FC expression type"

-- | The layout of a value of a type. A representation that is still a type
-- variable has no layout, and a value of such a type is never placed: the
-- FC lint rejects the binder, and this refuses the rest.
runtimeRep :: LowerEnv -> Fc.Type -> Either String GrinRep
runtimeRep env sourceType = typeRuntimeRep env sourceType >>= convertRep env

-- | What a function with a result of a type produces where it returns. A
-- representation that contains a type variable, also inside a tuple or a
-- sum, has no fixed layout. Thus, the function forwards the result.
typeResultRep :: LowerEnv -> Fc.Type -> Either String GrinResultRep
typeResultRep env sourceType = do
  representation <- typeRuntimeRep env sourceType
  if repHasVariable env representation
    then Right ResultForwarded
    else ResultRep <$> convertRep env representation

-- | Whether a runtime representation contains a type variable. This reads
-- the same structure as 'convertRep'.
repHasVariable :: LowerEnv -> Fc.Type -> Bool
repHasVariable env sourceRep =
  case reduce env sourceRep of
    Fc.TyVar _ -> True
    Fc.TyApp (Fc.TyCon name) fields
      | Fc.nameText name `elem` ["TupleRep", "SumRep"] -> listHasVariable fields
    _ -> False
  where
    listHasVariable list =
      case reduce env list of
        Fc.TyVar _ -> True
        Fc.TyApp (Fc.TyApp (Fc.TyApp (Fc.TyCon name) _) item) rest
          | Fc.nameText name == ":" -> repHasVariable env item || listHasVariable rest
        _ -> False

typeRuntimeRep :: LowerEnv -> Fc.Type -> Either String Fc.Type
typeRuntimeRep env sourceType =
  maybe
    (Left ("GRIN cannot find a runtime representation for type: " <> show appliedType))
    pure
    (TypeOf.repOf (lowerTypes env) appliedType)
  where
    appliedType = applySubstitution env sourceType

runtimeComponents :: LowerEnv -> Fc.Type -> Either String [GrinRep]
runtimeComponents env sourceType = runtimeRepComponents <$> runtimeRep env sourceType

convertRep :: LowerEnv -> Fc.Type -> Either String GrinRep
convertRep env sourceRep =
  case reduce env sourceRep of
    Fc.TyVar name -> Left ("GRIN does not support a variable runtime representation: " <> show name)
    Fc.TyCon name -> simpleRep (Fc.nameText name)
    Fc.TyApp (Fc.TyCon name) levity
      | Fc.nameText name == "BoxedRep" -> BoxedRep <$> convertLevity levity
    Fc.TyApp (Fc.TyCon name) fields
      | Fc.nameText name == "TupleRep" -> TupleRep <$> convertRepList env fields
      | Fc.nameText name == "SumRep" -> SumRep <$> convertRepList env fields
    Fc.TyApp (Fc.TyApp (Fc.TyCon name) count) element
      | Fc.nameText name == "VecRep" -> VecRep <$> readNamed "vector count" count <*> readNamed "vector element" element
    other -> Left ("GRIN does not support runtime representation: " <> show other)

simpleRep :: Text -> Either String GrinRep
simpleRep name =
  case name of
    "LiftedRep" -> pure liftedGrinRep
    "UnliftedRep" -> pure (BoxedRep Unlifted)
    "IntRep" -> pure IntRep
    "Int8Rep" -> pure Int8Rep
    "Int16Rep" -> pure Int16Rep
    "Int32Rep" -> pure Int32Rep
    "Int64Rep" -> pure Int64Rep
    "WordRep" -> pure WordRep
    "Word8Rep" -> pure Word8Rep
    "Word16Rep" -> pure Word16Rep
    "Word32Rep" -> pure Word32Rep
    "Word64Rep" -> pure Word64Rep
    "AddrRep" -> pure AddrRep
    "FloatRep" -> pure FloatRep
    "DoubleRep" -> pure DoubleRep
    _ -> Left ("GRIN does not know runtime representation: " <> T.unpack name)

convertLevity :: Fc.Type -> Either String GrinLevity
convertLevity levity =
  case levity of
    Fc.TyCon name
      | Fc.nameText name == "Lifted" -> pure Lifted
      | Fc.nameText name == "Unlifted" -> pure Unlifted
    _ -> Left ("GRIN does not support levity: " <> show levity)

convertRepList :: LowerEnv -> Fc.Type -> Either String [GrinRep]
convertRepList env list =
  case reduce env list of
    Fc.TyApp (Fc.TyCon name) _
      | Fc.nameText name == "[]" -> pure []
    Fc.TyApp (Fc.TyApp (Fc.TyApp (Fc.TyCon name) _) item) rest
      | Fc.nameText name == ":" -> (:) <$> convertRep env item <*> convertRepList env rest
    other -> Left ("GRIN does not support this runtime representation list: " <> show other)

readNamed :: (Read value) => String -> Fc.Type -> Either String value
readNamed label ty =
  case ty of
    Fc.TyCon name ->
      maybe (Left ("GRIN does not know " <> label <> ": " <> T.unpack (Fc.nameText name))) pure (readMaybe (T.unpack (Fc.nameText name)))
    _ -> Left ("GRIN does not support " <> label <> ": " <> show ty)

literalRep :: LowerEnv -> Fc.Literal -> LowerM GrinRep
literalRep env literal =
  case literal of
    Fc.LitInt representation _ -> liftEither (convertRep env representation)
    Fc.LitChar representation _ -> liftEither (convertRep env representation)
    Fc.LitAddr {} -> pure AddrRep

lowerLiteral :: LowerEnv -> Fc.Literal -> LowerM GrinLiteral
lowerLiteral env literal =
  case literal of
    Fc.LitInt representation value -> GrinLitInt <$> liftEither (convertRep env representation) <*> pure value
    Fc.LitChar representation value -> GrinLitChar <$> liftEither (convertRep env representation) <*> pure value
    Fc.LitAddr _ value -> pure (GrinLitAddr value)

splitFunctionType :: Fc.Type -> Either String ([Fc.Type], Fc.Type)
splitFunctionType sourceType =
  case sourceType of
    Fc.TyForAll _ body -> splitFunctionType body
    Fc.TyFun _ _ argument result -> do
      (arguments, finalResult) <- splitFunctionType result
      pure (argument : arguments, finalResult)
    _ -> pure ([], sourceType)

constructorArgumentTypes :: Fc.Type -> Either String [Fc.Type]
constructorArgumentTypes sourceType = fst <$> splitFunctionType sourceType

constructorResultType :: Fc.Type -> Either String Fc.Type
constructorResultType sourceType = snd <$> splitFunctionType sourceType

-- | The case alternative of one constructor.
dataAlt :: LowerEnv -> Fc.Name -> LowerM GrinAltCon
dataAlt env name =
  case Map.lookup name (lowerConstructorIndices env) of
    Just index -> pure (GrinDataAlt (constructorTag name) index)
    Nothing -> throwLower ("GRIN does not know the data declaration of the constructor " <> show name)

defaultRuntimeReps :: LowerEnv -> [Fc.Binder] -> LowerEnv
defaultRuntimeReps = foldl defaultOne
  where
    defaultOne env binder =
      case reduce env (Fc.binderType binder) of
        Fc.TyCon name
          | Fc.nameText name == "RuntimeRep" ->
              env
                { lowerTypeSubstitution =
                    Map.insert
                      (Fc.binderName binder)
                      (Fc.TyCon (Wired.liftedRepName (TypeOf.tePrimPackage (lowerTypes env))))
                      (lowerTypeSubstitution env)
                }
        _ -> env

freshVarsForBinder :: LowerEnv -> Fc.Binder -> LowerM [GrinVar]
freshVarsForBinder env binder = freshVarsForType env (Fc.nameText (Fc.binderName binder), applySubstitution env (Fc.binderType binder))

freshVarsForType :: LowerEnv -> (Text, Fc.Type) -> LowerM [GrinVar]
freshVarsForType env (hint, sourceType) = liftEither (runtimeRep env sourceType) >>= freshVars hint
