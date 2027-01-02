-- | What the head of a type tells about its reduction and its parts.
module Aihc.Fc.TypeOf.Head
  ( builtinFamilyName,
    builtinFamily,
    projectApplication,
    headerKindArrows,
    splitKinds,
    headCanReduce,
    dependentArgumentPositions,
    injectiveParts,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf.Env (TypeEnv (..), isFamilyName, isSaturatedFamily, lookupHeaderType, typeHead)
import Aihc.Fc.TypeOf.Substitute (typeUsesName)
import Aihc.Fc.Wired
import Aihc.Tc.TypeLitFamily (TypeLitValue (..), evaluateTypeLitFamily, isTypeLitFamilyModule, simplifyTypeLitFamily)
import Aihc.Tc.Types qualified as Tc
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T

-- | Whether a reduced type has no parts that an equality can give. It is a
-- saturated family application, or its head is not an injective constructor.
-- An application of a family to more arguments than it takes has parts.
hasNoInjectiveParts :: TypeEnv -> Type -> Bool
hasNoInjectiveParts env ty
  | maybe False (isFamilyName env) (typeHead ty) = isSaturatedFamily env ty
  | otherwise = headCanReduce env ty

-- | Whether a name is the head of a built-in type-literal family.
builtinFamilyName :: Name -> Bool
builtinFamilyName name =
  case nameOrigin name of
    OriginTop _ moduleName -> isTypeLitFamilyModule moduleName
    _ -> False

-- | The value of a built-in type-literal family -- the comparisons and the
-- arithmetic on naturals -- at literal arguments. The solver computes the
-- same functions, so a type it reduced compares equal to its result here.
-- The kind arguments of the family, if any, come before the literals.
--
-- An ordering result is a constructor of the family's result type, named
-- through the family's header so that it carries the package identity the
-- rest of the module uses, which is not the wired-in one.
builtinFamily :: TypeEnv -> Type -> Maybe Type
builtinFamily env ty =
  case spine [] ty of
    (TyCon family, arguments)
      | builtinFamilyName family,
        Just header <- Map.lookup family (teHeaders env),
        TyCon kindName <- resultType header,
        Just simplified <- simplifyTypeLitFamily (nameText family) literal (buildLiteral kindName) arguments ->
          Just simplified
      | builtinFamilyName family,
        (_, literalArguments@(TyLit _ _ : _)) <- break isLiteral arguments,
        Just literals <- traverse literal literalArguments -> do
          value <- evaluateTypeLitFamily (nameText family) literals
          header <- lookupHeaderType env family
          TyCon kindName <- pure (resultType header)
          case value of
            TypeLitSymbol symbol -> pure (TyLit kindName (TyLitSymbol symbol))
            TypeLitChar char -> pure (TyLit kindName (TyLitChar char))
            TypeLitNatural natural -> pure (TyLit kindName (TyLitNat natural))
            TypeLitOrdering ordering -> pure (TyCon (Name (T.show ordering) SortDataConstructor (nameOrigin kindName)))
    _ -> Nothing
  where
    buildLiteral kindName value = TyLit kindName $ case value of
      Tc.TyLitNat number -> TyLitNat number
      Tc.TyLitSymbol symbol -> TyLitSymbol symbol
      Tc.TyLitChar char -> TyLitChar char
    resultType header =
      case header of
        TyForAll _ body -> resultType body
        TyFun _ _ _ result -> resultType result
        result -> result
    spine arguments (TyApp function argument) = spine (argument : arguments) function
    spine arguments headType = (headType, arguments)
    isLiteral TyLit {} = True
    isLiteral _ = False
    literal argument =
      case argument of
        TyLit _ (TyLitNat value) -> Just (Tc.TyLitNat value)
        TyLit _ (TyLitSymbol value) -> Just (Tc.TyLitSymbol value)
        TyLit _ (TyLitChar value) -> Just (Tc.TyLitChar value)
        _ -> Nothing

-- | Split both sides of an application equality into the function parts
-- and the argument parts. A saturated application of a family is not
-- injective, so it does not split. A family application with more
-- arguments than the family takes is an application of the saturated
-- part, and it splits: with @OpC :: Type -> Type -> Type@ of arity one,
-- @OpC rep rep ~ MemOp inner rep@ gives @OpC rep ~ MemOp inner@.
projectApplication :: TypeEnv -> (Type, Type) -> Maybe ((Type, Type), (Type, Type))
projectApplication env (left, right) =
  case (asApplication left, asApplication right) of
    (TyApp leftFunction leftArgument, TyApp rightFunction rightArgument)
      | not (isSaturatedFamily env left),
        not (isSaturatedFamily env right) ->
          Just ((leftFunction, rightFunction), (leftArgument, rightArgument))
    _ -> Nothing
  where
    -- A function type is an application of the arrow constructor. See
    -- 'saturatedArrow'.
    asApplication ty = case ty of
      TyFun _ _ argument result -> TyApp (TyApp (TyCon (wiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor)) argument) result
      _ -> ty

-- | A header binds every parameter with a quantifier, so a partial
-- application has a kind like @forall (a : k). Type@. When the quantified
-- variable is not used, this kind is @k -> Type@ ('kindFunctionsEqual'),
-- which is the form the axioms use.
headerKindArrows :: TypeEnv -> Type -> Type
headerKindArrows env = asArrows
  where
    asArrows kind =
      case kind of
        TyForAll quantified body
          | not (typeUsesName (binderName quantified) body) ->
              TyFun liftedRep liftedRep (binderType quantified) (asArrows body)
        TyFun r1 r2 argument result -> TyFun r1 r2 argument (asArrows result)
        _ -> kind
    liftedRep =
      TyApp
        (TyCon (wiredGhcTypes (tePrimPackage env) "BoxedRep" SortDataConstructor))
        (TyCon (wiredGhcTypes (tePrimPackage env) "Lifted" SortDataConstructor))

-- | The equalities of the parts of two equal kinds. A type family is not
-- injective, so @G x ~ G y@ gives no equality of @x@ and @y@.
splitKinds :: TypeEnv -> Type -> Type -> [(Type, Type)]
splitKinds env = split
  where
    split first second
      | first == second = []
    split (TyFun r1 r2 argument1 result1) (TyFun r1' r2' argument2 result2) =
      concat (zipWith split [r1, r2, argument1, result1] [r1', r2', argument2, result2])
    split first@(TyApp function1 argument1) second@(TyApp function2 argument2)
      | not (hasNoInjectiveParts env first || hasNoInjectiveParts env second) =
          split function1 function2 <> split argument1 argument2
    split first second = [(first, second)]

-- | Whether the reduction of a type can change the outermost form of the
-- type or its head: the head is a synonym, a family, the arrow constructor
-- or an applied type lambda. The test reads only the head of the type and
-- reduces nothing.
headCanReduce :: TypeEnv -> Type -> Bool
headCanReduce env ty =
  case ty of
    TyCon name -> canReduce name
    TyApp function _ -> reducibleHead function
    _ -> False
  where
    canReduce name =
      Map.member name (teReducibleHeads env)
        || builtinFamilyName name
        || isWiredGhcTypes (tePrimPackage env) "(->)" SortTypeConstructor name
    reducibleHead function =
      case function of
        TyApp inner _ -> reducibleHead inner
        TyCon name -> canReduce name
        TyForAll {} -> True
        _ -> False

-- | Which of the first @count@ parameters of a type constructor header
-- are dependent: a later binder's kind or the result kind mentions them.
-- Those positions take kinds, the others take types.
dependentArgumentPositions :: Type -> Int -> [Bool]
dependentArgumentPositions = go
  where
    go _ 0 = []
    go (TyForAll binder body) remaining = typeUsesName (binderName binder) body : go body (remaining - 1)
    go (TyFun _ _ _ result) remaining = False : go result (remaining - 1)
    go _ remaining = replicate remaining False

-- | The equalities of the parts of two equal applications of one injective
-- type constructor, or of two equal arrows. Two other types give no
-- equality.
injectiveParts :: TypeEnv -> Type -> Type -> [(Type, Type)]
injectiveParts env left right
  | hasNoInjectiveParts env left || hasNoInjectiveParts env right = []
  | otherwise = fromMaybe [] (parts left right)
  where
    -- The saturated part of an application of a family to more arguments
    -- than it takes has no parts.
    parts left' right'
      | isSaturatedFamily env left' || isSaturatedFamily env right' = Just [(left', right') | left' /= right']
    parts (TyCon leftName) (TyCon rightName)
      | leftName == rightName = Just []
    parts (TyApp leftFunction leftArgument) (TyApp rightFunction rightArgument) =
      (<> argumentParts leftArgument rightArgument) <$> parts leftFunction rightFunction
    parts (TyFun r1 r2 argument result) (TyFun r1' r2' argument' result') =
      Just (concat (zipWith argumentParts [r1, r2, argument, result] [r1', r2', argument', result']))
    parts _ _ = Nothing
    argumentParts leftArgument rightArgument
      | leftArgument == rightArgument = []
      | isOpen leftArgument || isOpen rightArgument = [(leftArgument, rightArgument)]
      -- The arguments @f n@ and @f m@ have a variable at the head. The caller
      -- splits their equality with 'applicationEqualities'.
      | otherwise = fromMaybe [(leftArgument, rightArgument)] (parts leftArgument rightArgument)
    isOpen ty =
      case ty of
        TyVar {} -> True
        _ -> hasNoInjectiveParts env ty
