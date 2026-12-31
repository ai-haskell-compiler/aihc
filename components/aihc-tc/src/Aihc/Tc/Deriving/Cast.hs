{-# LANGUAGE OverloadedStrings #-}

-- | Check the method casts of a derived instance that coerces the methods
-- of another type's instance, before FC conversion.
module Aihc.Tc.Deriving.Cast (checkCoercedInstance) where

import Aihc.Tc.Annotations
import Aihc.Tc.Deriving.Coerce (coercionBetween, nominalCoercionBetween)
import Aihc.Tc.Deriving.Context (newtypeRepresentation)
import Aihc.Tc.Env
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (tcTypeKind, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Types
import Control.Monad (zipWithM)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

checkCoercedInstance :: TcModuleIdentity -> (Text -> [Pred] -> Pred -> TcM EvTerm) -> ([Pred] -> TcType -> TcType -> TcM Bool) -> (ClassInfo -> [TcType] -> Text -> TcM TypeScheme) -> (ClassInfo -> [TcType] -> Text -> TcM (Maybe [TcType])) -> TcDerivingPlan -> ClassInfo -> [Pred] -> TcInstanceAnnotation -> TcM TcInstanceAnnotation
checkCoercedInstance origin solve proveCoercible methodScheme selectorTypes original info context annotation = do
  let parameters = [(old, new) | old <- tcDerivingTyVars original, new <- tcInstanceTyVars annotation, tvName old == tvName new]
  oldKinds <- mapM (zonkKind . tvKind . fst) parameters
  newKinds <- mapM (zonkKind . tvKind . snd) parameters
  -- The instance checker generalizes the kinds of the header again. Thus a
  -- kind variable of the plan, as the @k@ of @a :: k@ in @deriving via W
  -- (Tag a) instance C (Tag a)@, is a different variable in the instance.
  -- The kinds of the parameters give the map from the plan to the
  -- instance, and the via type then uses the kinds of the instance.
  let parameterKinds = fromMaybe Map.empty (matchTypes oldKinds newKinds)
      substitution = Map.fromList [(tvUnique old, TcTyVar new) | (old, new) <- parameters] <> parameterKinds
      plan = original {tcDerivingHeadTypes = tcInstanceHeadTypes annotation}
  case coercedSource plan of
    Left message -> reject message >> pure annotation
    Right rawSource -> do
      let sourceType = applySubst substitution rawSource
          headTypes = init (tcInstanceHeadTypes annotation) <> [sourceType]
      sourceSchemes <- mapM (methodScheme info headTypes . fst) (ciMethods info)
      headKinds <- mapM tcTypeKind headTypes
      let kindSubstitution = fromMaybe Map.empty (matchTypes (map tvKind (ciTyVars info)) headKinds)
          classSubstitution = Map.fromList (zip (map tvUnique (ciTyVars info)) headTypes) <> kindSubstitution
          superclassFields = map (applySubst classSubstitution) (ciSuperClassTypes info)
          fieldTypes = superclassFields <> map fieldType sourceSchemes
      methods <- zipWithM (checkMethod headTypes) [length superclassFields ..] (map fst (ciMethods info))
      evidence <- if null methods then pure Nothing else Just <$> solve (ciName info) context (ClassPred (ciTyCon info) headTypes)
      case evidence of
        Just term | mentionsSelf term -> reject (mechanism <> " requires evidence that does not stand on the instance being derived")
        _ -> pure ()
      dictionaryCast <- case (tcDerivingDataType plan, tcInstanceSuperClasses annotation, evidence) of
        (Just _, [], Just _) | null (ciKindTyVars info) -> do
          proof <- coercionBetween (tcInstanceAssociatedTypes annotation) sourceType (last (tcInstanceHeadTypes annotation))
          pure ((\lastProof -> TyConAppCo (ciTyCon info) headTypes (map Refl (init headTypes) <> [lastProof]) []) <$> proof)
        _ -> pure Nothing
      pure annotation {tcInstanceCoerced = Just (TcCoercedInstance headTypes evidence fieldTypes dictionaryCast (catMaybes methods))}
  where
    reject = emitError (tcDerivingSourceSpan original) . OtherError
    mechanism =
      case tcDerivingStrategy original of
        TcDerivingVia {} -> "deriving via"
        _ -> "newtype deriving"
    fieldType (ForAll variables predicates body) =
      foldr TcForAllTy (if null predicates then body else TcQualTy predicates body) variables
    checkMethod headTypes index name = do
      sourceScheme <- methodScheme info headTypes name
      targetScheme <- methodScheme info (tcInstanceHeadTypes annotation) name
      let ForAll variables sourcePredicates source = sourceScheme
          ForAll _ targetPredicates target = targetScheme
      -- The coercion search finds the newtypes it needs itself, so a plan
      -- needs no datatype metadata of its own to prove a method cast.
      -- A context can mention the head, as @Eq (Element mono)@ does. Then the
      -- derived method gets a dictionary of the target predicate, and the
      -- reused method needs a dictionary of the source predicate. A nominal
      -- proof between the two lets the derived method cast the dictionary.
      dictionaryProofs <- predicateProofs targetPredicates sourcePredicates
      proof <- case dictionaryProofs of
        Just _ -> do
          direct <- coercionBetween (tcInstanceAssociatedTypes annotation) source target
          case direct of
            Just coercion -> pure (Just (TcMethodProof coercion))
            -- The context of the instance can give the proof, as in GHC.
            -- In @deriving via t2 (t1 m) instance (forall x. Coercible (m
            -- x) (t2 (t1 m) x), C (t2 (t1 m))) => C ((t2 :.: t1) m)@, only
            -- the given relates @m x@ and @t2 (t1 m) x@. The solver then
            -- proves @Coercible source target@ with the context and the
            -- predicates of the method as givens.
            Nothing -> do
              proved <- proveCoercible (context <> targetPredicates) source target
              pure (if proved then Just (TcMethodCoercible source target) else Nothing)
        Nothing -> pure Nothing
      case (proof, dictionaryProofs) of
        (Just coercion, Just dictionaryCasts) -> do
          -- A method without a context of its own uses the selector of
          -- the class. Then the method needs no worker.
          selector <- if null sourcePredicates then selectorTypes info headTypes name else pure Nothing
          pure (Just (TcCoercedMethod name index variables targetPredicates dictionaryCasts coercion selector))
        _ -> reject (mechanism <> " cannot prove a safe coercion for method " <> T.unpack name) >> pure Nothing
    -- One cast for each predicate, from the target dictionary to the source
    -- dictionary. An equal predicate needs no cast.
    predicateProofs targetPredicates sourcePredicates
      | length targetPredicates /= length sourcePredicates = pure Nothing
      | otherwise = sequence <$> zipWithM predicateProof targetPredicates sourcePredicates
    predicateProof targetPredicate sourcePredicate
      | targetPredicate == sourcePredicate = pure (Just Nothing)
      | otherwise =
          case (targetPredicate, sourcePredicate) of
            (ClassPred targetClass targetArguments, ClassPred sourceClass sourceArguments)
              | targetClass == sourceClass ->
                  fmap Just
                    <$> nominalCoercionBetween
                      (tcInstanceAssociatedTypes annotation)
                      (TcTyCon targetClass targetArguments)
                      (TcTyCon sourceClass sourceArguments)
            -- A context such as @a ~ Element c@ gives an equality whose
            -- types differ only by a type family application of the head.
            -- System FC reduces the family in the type of the equality
            -- evidence, thus the evidence needs no cast after a proof.
            (EqPred targetLeft targetRight, EqPred sourceLeft sourceRight) -> do
              left <- nominalCoercionBetween (tcInstanceAssociatedTypes annotation) targetLeft sourceLeft
              right <- nominalCoercionBetween (tcInstanceAssociatedTypes annotation) targetRight sourceRight
              pure (Nothing <$ (left *> right))
            -- A context such as @Dom f a@, with a constraint family of the
            -- head, gives a predicate that the family keeps whole. The two
            -- constraints reduce to the same constraint. Then a nominal
            -- proof between them casts the dictionary.
            (IrredPred targetConstraint, IrredPred sourceConstraint) ->
              fmap Just
                <$> nominalCoercionBetween
                  (tcInstanceAssociatedTypes annotation)
                  targetConstraint
                  sourceConstraint
            _ -> pure Nothing
    -- Whether the evidence is the instance being derived, without a
    -- dictionary function of a different instance between them. Such a
    -- function builds a new dictionary from its arguments, so the instance
    -- can be an argument of it. In @newtype S = S (Int, [S]) deriving
    -- newtype C@, the evidence @C (Int, [S])@ applies the instances of
    -- tuples and lists to the instance being derived, as in GHC.
    mentionsSelf term = case term of
      EvDict dictionaryOrigin name _ _ -> dictionaryOrigin == origin && name == tcInstanceDictName annotation
      EvSuperClass inner _ _ _ _ -> mentionsSelf inner
      EvCast inner _ -> mentionsSelf inner
      EvTypeLam _ inner -> mentionsSelf inner
      EvDictLam _ _ inner -> mentionsSelf inner
      EvTypeApp inner _ -> mentionsSelf inner
      EvDictApp function _ -> mentionsSelf function
      EvRecursive _ _ inner -> mentionsSelf inner
      EvRecursiveGroup bindings inner -> any (\(_, _, dictionary) -> mentionsSelf dictionary) bindings || mentionsSelf inner
      _ -> False

-- | The type whose instance the plan reuses, and whose methods the generated
-- instance coerces: the representation for a newtype, the via type for a via.
coercedSource :: TcDerivingPlan -> Either String TcType
coercedSource plan =
  case tcDerivingStrategy plan of
    TcDerivingVia viaType -> Right viaType
    _ -> newtypeRepresentation plan
