{-# LANGUAGE OverloadedStrings #-}

-- | The derived methods of Functor, Foldable, and Traversable.
module Aihc.Tc.Deriving.Generate.Functorial
  ( functorialItems,
    functorItems,
    foldableItems,
    traversableItems,
  )
where

import Aihc.Tc.Annotations (TcDerivingPlan (..))
import Aihc.Tc.Deriving.Context (functorialFieldUses)
import Aihc.Tc.Deriving.Functorial (FieldUse (..))
import Aihc.Tc.Deriving.Generate.Syntax
  ( Gen (..),
    applyN,
    atPattern,
    caseOf,
    constructorExpr,
    constructorPattern,
    fieldLocals,
    freshLocal,
    lambda,
    localExpr,
    methodApp,
    methodBind,
    referenceExpr,
    simpleMatch,
    tupleExpr,
    tupleLocals,
    tuplePattern,
  )
import Aihc.Tc.Deriving.References
import Aihc.Tc.Deriving.StockClass (StockObligations (..), stockClassObligationsOf)
import Aihc.Tc.Env (DataConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Monad
import Aihc.Tc.Syntax (Expr (..), InstanceDeclItem (..), Pattern (..), UnqualifiedName (..))
import Aihc.Tc.Types
import Control.Monad (zipWithM)
import Data.Foldable (foldrM)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text qualified as T

-- * Functor, Foldable and Traversable

-- | The equations of a functor-like class, or 'Nothing' after reporting a
-- field that uses the last datatype parameter somewhere no instance can
-- reach.
functorialItems :: Gen -> (Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]) -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
functorialItems gen build constructors =
  case functorialUses (genKinds gen) (genPlan gen) constructors of
    Left message -> do
      emitError (genSpan gen) (OtherError message)
      pure Nothing
    Right uses -> Just <$> build gen uses

-- | What every field of every constructor does with the last parameter.
functorialUses :: TcKinds -> TcDerivingPlan -> [DataConInfo] -> Either String [(DataConInfo, [FieldUse])]
functorialUses kinds plan constructors =
  case stockClassObligationsOf (tcDerivingClassName plan) of
    Just (FunctorialObligations functions) -> zip constructors <$> functorialFieldUses kinds functions plan
    _ -> Left ("stock " <> T.unpack (tcDerivingClassName plan) <> " deriving is not functor-like")

functorItems :: Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]
functorItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no constructor to match. As in GHC, @fmap@
        -- takes its argument apart with an empty case.
        value <- freshLocal gen "x"
        pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar value)] (caseOf gen (localExpr gen value) [])]
      else mapM constructorMatch constructors
  pure [methodBind gen "fmap" matches]
  where
    constructorMatch (constructor, uses) = do
      function <- freshLocal gen "f"
      fields <- fieldLocals gen "a" constructor
      mapped <- zipWithM (mapField function) uses (map (localExpr gen) fields)
      pure
        ( simpleMatch
            gen
            [atPattern gen (PVar function), constructorPattern gen constructor (map Just fields)]
            (applyN gen (constructorExpr gen constructor) mapped)
        )
    -- A position in a domain maps with the same code as a position in a
    -- result. The two differ only at the parameter itself, and the
    -- analysis rejects the parameter in a domain.
    mapField function use value =
      case use of
        FieldAbsent -> pure value
        FieldParameter -> pure (applyN gen (localExpr gen function) [value])
        FieldContainer _ inner -> do
          step <- fieldFunction gen (mapField function) function inner
          pure (methodApp gen "fmap" [step, value])
        FieldTuple uses -> do
          components <- tupleLocals gen uses
          mapped <- zipWithM (mapField function) uses (map (localExpr gen) components)
          pure (caseOf gen value [(tuplePattern gen components, tupleExpr gen mapped)])
        FieldFunction domain result -> do
          argument <- freshLocal gen "x"
          mappedArgument <- mapField function domain (localExpr gen argument)
          body <- mapField function result (applyN gen value [mappedArgument])
          pure (lambda gen argument body)
        FieldForAll _ inner -> mapField function inner value

foldableItems :: Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]
foldableItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no elements, so the fold gives its
        -- initial value.
        initial <- freshLocal gen "z"
        pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar initial), atPattern gen PWildcard] (localExpr gen initial)]
      else mapM constructorMatch constructors
  pure [methodBind gen "foldr" matches]
  where
    constructorMatch (constructor, uses) = do
      function <- freshLocal gen "f"
      initial <- freshLocal gen "z"
      fields <- fieldLocals gen "a" constructor
      -- The fields fold from the right, so each one wraps what the fields
      -- after it have already folded.
      body <-
        foldrM
          (\(use, field) rest -> foldField function use (localExpr gen field) rest)
          (localExpr gen initial)
          (zip uses fields)
      pure
        ( simpleMatch
            gen
            [ atPattern gen (PVar function),
              atPattern gen (PVar initial),
              constructorPattern gen constructor (map Just fields)
            ]
            body
        )
    foldField function use value rest =
      case use of
        FieldAbsent -> pure rest
        FieldParameter -> pure (applyN gen (localExpr gen function) [value, rest])
        FieldContainer _ inner -> do
          step <- foldStep function inner
          pure (methodApp gen "foldr" [step, rest, value])
        FieldTuple uses -> do
          components <- tupleLocals gen uses
          body <-
            foldrM
              (\(componentUse, component) folded -> foldField function componentUse (localExpr gen component) folded)
              rest
              (zip uses components)
          pure (caseOf gen value [(tuplePattern gen components, body)])
        FieldFunction {} -> unvisitableField gen rest
        FieldForAll {} -> unvisitableField gen rest
    -- The step of a nested fold takes the element and what follows it.
    foldStep function inner =
      case inner of
        FieldParameter -> pure (localExpr gen function)
        _ -> do
          element <- freshLocal gen "y"
          rest <- freshLocal gen "r"
          body <- foldField function inner (localExpr gen element) (localExpr gen rest)
          pure (lambda gen element (lambda gen rest body))

traversableItems :: Gen -> [(DataConInfo, [FieldUse])] -> TcM [InstanceDeclItem]
traversableItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no constructor to match. As in GHC,
        -- @traverse@ gives the empty case of its argument in @pure@.
        value <- freshLocal gen "x"
        pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar value)] (applyN gen (referenceExpr gen derivingPure) [caseOf gen (localExpr gen value) []])]
      else mapM constructorMatch constructors
  pure [methodBind gen "traverse" matches]
  where
    constructorMatch (constructor, uses) = do
      function <- freshLocal gen "f"
      fields <- fieldLocals gen "a" constructor
      -- A field that does not use the parameter goes into the constructor
      -- as it is, as in GHC. The field can have an unlifted type, as
      -- @Int#@, and then @pure@ cannot take it. Only the visited fields
      -- are parameters of the function that @pure@ takes.
      visited <-
        zipWithM
          ( \use field -> case use of
              FieldAbsent -> pure Nothing
              _ -> Just <$> visitField function use (localExpr gen field)
          )
          uses
          fields
      results <- mapM (traverse (const (freshLocal gen "b"))) visited
      let arguments = zipWith (\field result -> localExpr gen (fromMaybe field result)) fields results
          -- When each field is visited, @pure@ takes the constructor itself.
          rebuild
            | all isJust visited = constructorExpr gen constructor
            | otherwise = foldr (lambda gen) (applyN gen (constructorExpr gen constructor) arguments) (catMaybes results)
          applied = applyN gen (referenceExpr gen derivingPure) [rebuild]
      pure
        ( simpleMatch
            gen
            [atPattern gen (PVar function), constructorPattern gen constructor (map Just fields)]
            (foldl (\left right -> applyN gen (referenceExpr gen derivingApply) [left, right]) applied (catMaybes visited))
        )
    visitField function use value =
      case use of
        FieldAbsent -> pure (applyN gen (referenceExpr gen derivingPure) [value])
        FieldParameter -> pure (applyN gen (localExpr gen function) [value])
        FieldContainer _ inner -> do
          step <- fieldFunction gen (visitField function) function inner
          pure (methodApp gen "traverse" [step, value])
        FieldTuple uses -> do
          components <- tupleLocals gen uses
          visited <- zipWithM (visitField function) uses (map (localExpr gen) components)
          results <- tupleLocals gen uses
          let rebuild = foldr (lambda gen) (tupleExpr gen (map (localExpr gen) results)) results
              applied = applyN gen (referenceExpr gen derivingPure) [rebuild]
          pure
            ( caseOf
                gen
                value
                [ ( tuplePattern gen components,
                    foldl (\left right -> applyN gen (referenceExpr gen derivingApply) [left, right]) applied visited
                  )
                ]
            )
        FieldFunction {} -> unvisitableField gen value
        FieldForAll {} -> unvisitableField gen value

-- | Report a function or polymorphic field in a class that visits
-- elements. The analysis does not give these uses to @Foldable@ or
-- @Traversable@, so this is a defect in the compiler.
unvisitableField :: Gen -> Expr -> TcM Expr
unvisitableField gen value = do
  emitError (genSpan gen) (OtherError "internal error: a derived element visit reached a function or polymorphic field")
  pure value

-- | The function a nested position is visited with: the function the method
-- was given when the position is the parameter itself, and a lambda that
-- goes one level deeper otherwise.
fieldFunction :: Gen -> (FieldUse -> Expr -> TcM Expr) -> UnqualifiedName -> FieldUse -> TcM Expr
fieldFunction gen visit function inner =
  case inner of
    FieldParameter -> pure (localExpr gen function)
    _ -> do
      element <- freshLocal gen "y"
      body <- visit inner (localExpr gen element)
      pure (lambda gen element body)
