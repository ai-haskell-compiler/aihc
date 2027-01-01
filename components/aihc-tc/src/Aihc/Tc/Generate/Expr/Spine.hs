{-# LANGUAGE OverloadedStrings #-}

-- | The parts of an application: its head, its arguments, and the
-- questions about them that select how to check each argument.
module Aihc.Tc.Generate.Expr.Spine
  ( syntaxResolution,
    checksExpectedResult,
    SpineFrame (..),
    SpineHead (..),
    collectSpine,
    requiredTypeFrames,
    isGuardedArgument,
    ArgState (..),
    ArgPlan (..),
    SpineStep (..),
    guidedArgument,
    frameNeedsExpectedType,
    spineResultType,
    spineHasQualifiedParameter,
    isConstructorArgument,
    isSectionArgument,
    mentionsOpenFamily,
    mentionsPolyType,
    qualifiedArgument,
    hasQualifiedGivens,
    uniqueKey,
    nameTypeArgs,
    prefixOperatorHead,
    isTypeArgFrame,
    visibleTypeArgs,
    pendingTypeArgs,
    instantiatedTypeArgs,
    isMonadicDoFlavor,
    isVariableApplication,
    isBareVariable,
  )
where

import Aihc.Resolve (Resolved (..), resolvedOf)
import Aihc.Tc.Annotations (TcAnnotation (..), TcOccurrence (..))
import Aihc.Tc.Constraint
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (EvVar)
import Aihc.Tc.Generate.Expr.Subsume (atSpan)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Monad
import Aihc.Tc.QuickLook (metaVariables)
import Aihc.Tc.Syntax
  ( ArrowKind (..),
    DoFlavor (..),
    Expr (..),
    ExprTc (..),
    Name (..),
    NameType (..),
    NumericType (..),
    Pragma,
    SourceSpan,
    TupleFlavor (..),
    Type (..),
    TypeLiteral (..),
    TypePromotion (..),
    knownSourceSpan,
    mkUnqualifiedName,
    nameResolved,
    renderName,
  )
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Data.Char (isUpper)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text qualified as T

-- | The resolution of a syntax name, when the resolver found it.
syntaxResolution :: Name -> Maybe Resolved
syntaxResolution name = nameResolution name >>= resolvedOf

-- | Whether 'checkExpr' gives the expected type to this expression.
-- Keep this list of constructors the same as the list in 'checkExpr'.
checksExpectedResult :: Expr -> Bool
checksExpectedResult expression = case expression of
  ESourceSpan _ inner -> checksExpectedResult inner
  ETc _ inner -> checksExpectedResult inner
  EParen inner -> checksExpectedResult inner
  EPragma _ inner -> checksExpectedResult inner
  ECase {} -> True
  EMultiWayIf {} -> True
  ELetDecls {} -> True
  EDo _ _ flavor -> isMonadicDoFlavor flavor
  ELambdaPats {} -> True
  ELambdaCase {} -> True
  ELambdaCases {} -> True
  -- An overloaded list does not give the expected type to its list.
  EList _ _ method _ -> isNothing method
  _ -> False

-- | An application spine is a head and the frames applied to it, from the
-- head outwards. A source span, a parenthesis, or a pragma between the
-- head and an argument is a frame, so @(f x) y@ is one spine and the
-- quick look at @y@ can use what @x@ revealed.
data SpineFrame
  = SpineValueArg (Maybe SourceSpan) Expr
  | -- | The right operand of an infix operator. The frame rebuilds the
    -- infix node, so the partial application cannot be instantiated.
    SpineInfixRhs (Maybe SourceSpan) Expr
  | SpineTypeArg (Maybe SourceSpan) Type
  | SpineParen
  | SpinePragma Pragma
  | SpineAnn SourceSpan

data SpineHead
  = SpineHeadExpr Expr
  | -- | An infix operator. Its operands are the first two frames.
    SpineHeadOperator (Maybe SourceSpan) Name

collectSpine :: Maybe SourceSpan -> Expr -> (SpineHead, [SpineFrame])
collectSpine = go []
  where
    go frames sp expr =
      case expr of
        ESourceSpan ann inner
          | Just nodeSpan <- knownSourceSpan ann ->
              go (SpineAnn ann : frames) (Just nodeSpan) inner
        EApp fun arg -> go (SpineValueArg sp arg : frames) sp fun
        ETypeApp fun tyArg -> go (SpineTypeArg sp tyArg : frames) sp fun
        EParen inner -> go (SpineParen : frames) sp inner
        EPragma pragma inner -> go (SpinePragma pragma : frames) sp inner
        -- GHC types @f $ x@ as the application @f x@. Thus the argument
        -- can have an unlifted type, as in @wordToWord32# $ case ...@,
        -- and the function can have a type of higher rank, as in @runST $
        -- do ...@. The type of @$@ itself permits only a lifted argument.
        EInfix lhs op rhs
          | isDollarOperator op -> go (SpineValueArg sp rhs : frames) sp lhs
          | otherwise ->
              (SpineHeadOperator sp op, SpineValueArg sp lhs : SpineInfixRhs sp rhs : frames)
        _ -> (SpineHeadExpr expr, frames)

-- | Change each required type argument of an application into a visible type
-- application. With @f :: forall k. forall (a :: k) -> Int@, the application
-- @f t@ is the same as @f \@_ \@t@.
--
-- The argument is a type variable, a constructor, a string, a natural
-- number, a type after the keyword @type@, or an application, a list, a
-- tuple, a function type or a kind signature of these.
--
-- An infix application with a required type argument becomes a prefix
-- application: @a =: v@ is @(=:) \@a v@.
requiredTypeFrames :: SpineHead -> [SpineFrame] -> TcM (SpineHead, [SpineFrame])
requiredTypeFrames spineHead frames =
  case spineHead of
    SpineHeadExpr (EVar name) -> namedFrames name frames
    SpineHeadOperator _ name -> namedFrames name (map prefixFrame frames)
    _ -> unchanged
  where
    unchanged = pure (spineHead, frames)
    prefixFrame frame =
      case frame of
        SpineInfixRhs sp argument -> SpineValueArg sp argument
        _ -> frame
    namedFrames name prefixFrames =
      case nameResolved name of
        Just resolved -> do
          required <- headRequiredTypeArguments name (resolutionTarget resolved)
          if null required then unchanged else (SpineHeadExpr (EVar name),) . typeArgumentsFirst <$> go required 0 0 prefixFrames
        Nothing -> unchanged
    -- Each frame has a mark: 'True' for a type argument that comes from a
    -- required type argument.
    -- A visible type application of a data constructor gives the visible
    -- binders of the constructor, which can be other binders than the
    -- specified binders of its scheme (see 'visibleTypeArgs'). Thus the
    -- type index of a required argument is its place between them.
    headRequiredTypeArguments name target
      | nameType name `elem` [NameConId, NameConSym] = do
          binder <- lookupResolvedTerm (renderName name) target
          case binder of
            Just (TcIdBinder scheme@(ForAll _ _ body) _) -> do
              visible <- constructorVisibleTyVars target body
              pure [(slot, index) | (index, tyVar) <- zip [0 ..] (fromMaybe (typeSchemeSpecified scheme) visible), Just slot <- [tvRequiredSlot tyVar]]
            _ -> pure []
      | otherwise = lookupRequiredTypeArguments target
    go _ _ _ [] = pure []
    go required position typeIndex (frame : rest) =
      case frame of
        SpineTypeArg {} -> ((False, frame) :) <$> go required position (typeIndex + 1) rest
        SpineValueArg sp argument
          | Just index <- lookup position required -> do
              ty <- maybe (TWildcard <$ emitError sp unsupported) pure (typeOfArgument argument)
              (map (True,) (replicate (index - typeIndex) (SpineTypeArg sp TWildcard) <> [SpineTypeArg sp ty]) <>)
                <$> go required (position + 1) (index + 1) rest
          | otherwise -> ((False, frame) :) <$> go required (position + 1) typeIndex rest
        SpineInfixRhs {} -> ((False, frame) :) <$> go required (position + 1) typeIndex rest
        _ -> ((False, frame) :) <$> go required position typeIndex rest
    -- The scheme of the function has all its binders at the front. Thus
    -- the type argument of @Int -> forall a -> a@ comes before the value
    -- argument: @f 1 t@ is @f \@t 1@.
    typeArgumentsFirst marked =
      let (front, back) = break (isValueFrame . snd) marked
       in map snd front <> [frame | (True, frame) <- back] <> [frame | (False, frame) <- back]
    isValueFrame frame =
      case frame of
        SpineValueArg {} -> True
        SpineInfixRhs {} -> True
        _ -> False
    unsupported = OtherError "unsupported: a required type argument can only be a name, a literal, a type after the keyword type, or an application, a list, a tuple, a function type or a kind signature of these"
    typeOfArgument argument =
      case argument of
        ESourceSpan _ inner -> typeOfArgument inner
        EParen inner -> typeOfArgument inner
        ETypeSyntax _ ty -> Just ty
        -- The parser gives the arrow of @(a -> b)@ in a term as the arrow
        -- of a view pattern.
        EViewPat domain result -> TFun ArrowUnrestricted <$> typeOfArgument domain <*> typeOfArgument result
        ETypeSig inner kind -> (`TKindSig` kind) <$> typeOfArgument inner
        EApp function inner -> TApp <$> typeOfArgument function <*> typeOfArgument inner
        EInfix left name right | nameType name `elem` [NameConId, NameConSym] -> typeOfArgument (EApp (EApp (EVar name) left) right)
        EList _ name _ elements -> TList name Promoted <$> mapM typeOfArgument elements
        ETuple _ name Boxed elements -> TTuple name Boxed Promoted <$> mapM (typeOfArgument =<<) elements
        EString _ _ value text -> Just (TTypeLit (TypeLitSymbol value text))
        EInt _ _ value TInteger text -> Just (TTypeLit (TypeLitInteger value text))
        EVar name | nameType name `elem` [NameConId, NameConSym] -> Just (TCon name Promoted)
        EVar name | Nothing <- nameQualifier name -> Just (TVar (mkUnqualifiedName (nameType name) (nameText name)))
        _ -> Nothing

-- | Whether an argument's type is known without inferring it: the
-- argument is a variable, an application of a variable, or an expression
-- with a type signature. The quick look reads such an argument before any
-- argument is checked, so a later rank-2 argument sees the instantiation
-- it fixes: in @gdeciding (Proxy :: Proxy Eq) (\b -> b == b)@ the given
-- @q b@ of the lambda is @Eq b@ only after the signature fixes @q@.
isGuardedArgument :: Expr -> Bool
isGuardedArgument expr =
  case expr of
    EVar {} -> True
    ETypeSig {} -> True
    EApp fun _ -> isGuardedArgument fun
    ETypeApp fun _ -> isGuardedArgument fun
    EInfix {} -> True
    ESectionL {} -> True
    ESectionR {} -> True
    EParen inner -> isGuardedArgument inner
    EPragma _ inner -> isGuardedArgument inner
    ESourceSpan ann inner
      | Just _ <- knownSourceSpan ann -> isGuardedArgument inner
    _ -> False

-- | A value argument after the quick look, before it is checked.
data ArgState
  = ArgDeferred Expr
  | -- | The argument was inferred by the quick look. The unique boundary
    -- was taken before the inference, for the escape check.
    ArgInferred Unique Expr TcType WantedConstraints

data ArgPlan = ArgPlan
  { argPlanSpan :: Maybe SourceSpan,
    -- | The instantiation of the function's polymorphic type before this
    -- argument, with its wanted constraints.
    argPlanInstantiation :: Maybe (TcAnnotation, [Ct]),
    -- | The wanted equality that gives an unknown function type an arrow.
    argPlanArrowCts :: [Ct],
    -- | The arrow type the function is cast to, and the evidence of the
    -- equality that proves the cast. Only set when the function's type was
    -- not already an arrow.
    argPlanArrowCast :: Maybe (TcType, EvVar),
    argPlanExpected :: TcType,
    argPlanArgument :: ArgState,
    argPlanIsInfixRhs :: Bool
  }

data SpineStep
  = StepArg ArgPlan
  | StepTypeArg Type [Ct]
  | StepParen
  | StepPragma Pragma
  | StepAnn SourceSpan

guidedArgument :: SpineStep -> Bool
guidedArgument (StepArg plan) = case argPlanArgument plan of
  ArgDeferred argument -> checksExpectedResult argument
  ArgInferred {} -> False
guidedArgument _ = False

frameNeedsExpectedType :: SpineFrame -> Bool
frameNeedsExpectedType (SpineValueArg _ argument) = containsCheckedArgument argument
frameNeedsExpectedType (SpineInfixRhs _ argument) = containsCheckedArgument argument
frameNeedsExpectedType _ = False

-- | Whether an argument checks against its expected type, or is an
-- application that has such an argument. In @Comp . (\ns -> case ns of Z
-- fx -> Some fx) . unK@, the operand @(\ns -> ...) . unK@ is an
-- application, but its lambda checks a case under the givens of @Z@.
-- Thus the result type must fix the types before that lambda.
containsCheckedArgument :: Expr -> Bool
containsCheckedArgument expression
  | checksExpectedResult expression = True
  | otherwise = case expression of
      EInfix lhs _ rhs -> containsCheckedArgument lhs || containsCheckedArgument rhs
      EApp function argument -> containsCheckedArgument function || containsCheckedArgument argument
      EParen inner -> containsCheckedArgument inner
      EPragma _ inner -> containsCheckedArgument inner
      ESourceSpan _ inner -> containsCheckedArgument inner
      ETc _ inner -> containsCheckedArgument inner
      _ -> False

spineResultType :: TcType -> [SpineFrame] -> Maybe TcType
spineResultType ty [] = Just ty
spineResultType ty (frame : rest) = case frame of
  SpineTypeArg {} -> Nothing
  SpineValueArg {} -> resultAfterArgument
  SpineInfixRhs {} -> resultAfterArgument
  _ -> spineResultType ty rest
  where
    resultAfterArgument = case ty of
      TcFunTy _ result -> spineResultType result rest
      _ -> Nothing

-- | Whether a value argument of the spine has a qualified parameter type,
-- as the @a ~ b => OrderingF c d@ of @joinOrderingF@. The planning pass
-- can infer such an argument, as the nested call of @joinOrderingF o1
-- (joinOrderingF o2 EQF)@, under the givens of the parameter. The result
-- type must fix @c@ and @d@ first. If not, the inner @EQF@ makes them
-- equal under the givens, and the outer result then does not hold.
spineHasQualifiedParameter :: TcType -> [SpineFrame] -> Bool
spineHasQualifiedParameter ty frames = case frames of
  [] -> False
  frame : rest -> case frame of
    SpineTypeArg {} -> False
    SpineValueArg {} -> parameter rest
    SpineInfixRhs {} -> parameter rest
    _ -> spineHasQualifiedParameter ty rest
  where
    parameter rest = case ty of
      TcFunTy argument result -> hasQualifiedGivens argument || spineHasQualifiedParameter result rest
      _ -> False

-- | Whether an argument gives its fresh type variables to the quick look of
-- the spine: a bare data constructor, as @Comp@, or an operator section,
-- as @(<$ ctx)@. In @(<$ ctx) <$> case accum of Add w -> ...@ of
-- @fused-effects@, the section fixes the element type of @<$>@ at the
-- type @a@ of the result before the GADT branches are checked. The name
-- of a data constructor starts with an upper-case letter or a colon.
isConstructorArgument :: Expr -> Bool
isConstructorArgument expr =
  case expr of
    EVar name -> case T.uncons (nameText name) of
      Just (first, _) -> isUpper first || first == ':'
      Nothing -> False
    ESectionL {} -> True
    ESectionR {} -> True
    EParen inner -> isConstructorArgument inner
    EPragma _ inner -> isConstructorArgument inner
    ESourceSpan _ inner -> isConstructorArgument inner
    ETc _ inner -> isConstructorArgument inner
    _ -> False

-- | Whether a name is the operator @$@ of the base library. It is in
-- @GHC.Internal.Base@, and a test can declare it in @GHC.Base@.
isDollarOperator :: Name -> Bool
isDollarOperator name =
  case syntaxResolution name of
    Just Resolved {resolutionTarget = EntityGlobal global} ->
      globalNameText global == "$" && globalNameModule global `elem` ["GHC.Base", "GHC.Internal.Base"]
    _ -> False

-- | Whether an argument is an operator section.
isSectionArgument :: Expr -> Bool
isSectionArgument expr =
  case expr of
    ESectionL {} -> True
    ESectionR {} -> True
    EParen inner -> isSectionArgument inner
    EPragma _ inner -> isSectionArgument inner
    ESourceSpan _ inner -> isSectionArgument inner
    ETc _ inner -> isSectionArgument inner
    _ -> False

-- | Whether a type has a type family application with an unknown type in
-- its arguments, as @Element t@ with an unsolved @t@. A later unification
-- can make such an application reducible.
mentionsOpenFamily :: (TyCon -> Bool) -> TcType -> Bool
mentionsOpenFamily family = go
  where
    go ty = case ty of
      TcTyCon tyCon arguments
        | family tyCon -> any (not . null . metaVariables) arguments
        | otherwise -> any go arguments
      TcFunTy argument result -> go argument || go result
      TcAppTy function argument -> go function || go argument
      TcForAllTy _ body -> go body
      TcQualTy _ body -> go body
      _ -> False

-- | Whether a polytype is part of a type.
mentionsPolyType :: TcType -> Bool
mentionsPolyType ty = case ty of
  TcForAllTy {} -> True
  TcQualTy {} -> True
  TcFunTy argument result -> mentionsPolyType argument || mentionsPolyType result
  TcAppTy function argument -> mentionsPolyType function || mentionsPolyType argument
  TcTyCon _ arguments -> any mentionsPolyType arguments
  _ -> False

-- | Whether a step is an argument whose expected type has givens.
qualifiedArgument :: SpineStep -> TcM Bool
qualifiedArgument step =
  case step of
    StepArg plan -> hasQualifiedGivens <$> zonkType (argPlanExpected plan)
    _ -> pure False

-- | Whether a type has givens, under its quantifiers.
hasQualifiedGivens :: TcType -> Bool
hasQualifiedGivens ty =
  case ty of
    TcForAllTy _ body -> hasQualifiedGivens body
    TcQualTy (_ : _) _ -> True
    _ -> False

uniqueKey :: Unique -> Int
uniqueKey (Unique key) = key

nameTypeArgs :: Name -> [TcType]
nameTypeArgs name =
  case nameTc name of
    Just pending -> tcOccTypeArgs pending
    Nothing -> []

-- | Give the operator at the head of an application the form of a prefix
-- variable. The instantiation annotation of the operator name moves to an
-- expression annotation on the variable.
prefixOperatorHead :: Expr -> Expr
prefixOperatorHead expr =
  case expr of
    EApp fun arg -> EApp (prefixOperatorHead fun) arg
    ESourceSpan ann inner -> ESourceSpan ann (prefixOperatorHead inner)
    ETc ann inner -> ETc ann (prefixOperatorHead inner)
    EVar name ->
      case nameTc name of
        Just _ -> atSpan (knownSourceSpan (nameSourceSpan name)) expr
        Nothing -> expr
    _ -> expr

isTypeArgFrame :: SpineFrame -> Bool
isTypeArgFrame frame = case frame of
  SpineTypeArg {} -> True
  _ -> False

-- | The type arguments that the visible type applications of a spine head
-- instantiate, in order. For most heads these are the arguments of the
-- specified binders ('pendingTypeArgs'). A GADT constructor can have
-- other visible binders (see 'Aihc.Tc.Env.dciVisibleTyVars').
visibleTypeArgs :: Expr -> TcM [TcType]
visibleTypeArgs expr =
  case occurrenceName expr of
    Just (name, pending) -> do
      let typeArgs = tcOccTypeArgs pending
          defaultArgs = drop (tcOccInferredTypeArgs pending) typeArgs
      target <- resolvedTermTarget name
      binder <- lookupResolvedTerm (renderName name) target
      case binder of
        Just (TcIdBinder (ForAll tyVars _ body) _)
          | length tyVars == length typeArgs -> do
              visible <- constructorVisibleTyVars target body
              let argumentOf = Map.fromList (zip (map tvUnique tyVars) typeArgs)
              pure $ case visible of
                Just visibleTyVars -> mapMaybe ((`Map.lookup` argumentOf) . tvUnique) visibleTyVars
                Nothing -> defaultArgs
        _ -> pure defaultArgs
    Nothing -> pure (pendingTypeArgs expr)
  where
    occurrenceName current = case current of
      ESourceSpan _ inner -> occurrenceName inner
      ETc (ExprCast _) inner -> occurrenceName inner
      EVar name -> (name,) <$> nameTc name
      EParen inner -> occurrenceName inner
      EPragma _ inner -> occurrenceName inner
      _ -> Nothing

pendingTypeArgs :: Expr -> [TcType]
pendingTypeArgs = occurrenceTypeArgs (\pending -> drop (tcOccInferredTypeArgs pending) (tcOccTypeArgs pending))

-- | All the type arguments of the instantiation of an expression, with the
-- inferred arguments.
instantiatedTypeArgs :: Expr -> [TcType]
instantiatedTypeArgs = occurrenceTypeArgs tcOccTypeArgs

occurrenceTypeArgs :: (TcOccurrence -> [TcType]) -> Expr -> [TcType]
occurrenceTypeArgs select = go
  where
    go expr =
      case expr of
        ESourceSpan _ inner -> go inner
        ETc info inner ->
          case info of
            ExprInst pending -> select pending
            ExprAbs _ -> []
            ExprWrap _ -> []
            ExprCast _ -> go inner
        -- The name of a variable holds the annotation of the occurrence.
        EVar name -> maybe [] select (nameTc name)
        ETypeApp fun _ -> go fun
        EParen inner -> go inner
        EPragma _ inner -> go inner
        _ -> []

-- | Whether a do block uses the methods that its statements name. The
-- resolver puts each recursive segment of an @mdo@ block into a @rec@
-- statement, so an @mdo@ block is the same as a plain do block here. The
-- resolver gives each statement of a qualified do block the methods of
-- its module qualifier.
isMonadicDoFlavor :: DoFlavor -> Bool
isMonadicDoFlavor flavor =
  case flavor of
    DoPlain -> True
    DoMdo -> True
    DoQualified _ -> True
    DoQualifiedMdo _ -> True
    _ -> False

-- | A variable, or an application with a variable at its head, as @flip
-- fmap m@. GHC's quick look also looks into such an argument.
isVariableApplication :: Expr -> Bool
isVariableApplication expr =
  case expr of
    EApp fun _ -> isVariableApplication fun
    ETypeApp fun _ -> isVariableApplication fun
    EParen inner -> isVariableApplication inner
    EPragma _ inner -> isVariableApplication inner
    ESourceSpan _ inner -> isVariableApplication inner
    ETc _ inner -> isVariableApplication inner
    _ -> isBareVariable expr

-- | Whether an argument is a variable, without an application.
isBareVariable :: Expr -> Bool
isBareVariable expr =
  case expr of
    EVar {} -> True
    EParen inner -> isBareVariable inner
    EPragma _ inner -> isBareVariable inner
    ESourceSpan _ inner -> isBareVariable inner
    ETc _ inner -> isBareVariable inner
    _ -> False
