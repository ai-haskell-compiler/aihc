{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The binding groups of a declaration list, and the types of expressions.
module Aihc.Fc.Desugar.Value.Group
  ( ValueGroup (..),
    TopPatternGroup (..),
    LocalValueGroup (..),
    PatternForce (..),
    groupValues,
    groupLocalValues,
    groupKey,
    groupName,
    groupType,
    PatternSelector (..),
    patternHasInstantiation,
    patternInstantiationAnnotation,
    CmdVariable,
    cmdBranchPrefix,
    cmdBranchKey,
    localDeclSpecs,
    LocalBindingComponent (..),
    localBindingComponents,
    requiredExprType,
    exprType,
  )
where

import Aihc.Fc.Desugar.Value.Monad (ValueM, ValueState (..), applicationResultType, binderTermKey, failValue, lookupBindingType, lookupNamedBindingType, requiredNameTermKey, withBindingTypes)
import Aihc.Fc.Desugar.Value.Constructor (barePatternBinder)
import Aihc.Fc.Desugar.Value.Pattern (nameAnnotation, patternAnnotation, patternBinderSchemes, requiredPatternType)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..))
import Aihc.Tc.Annotations
  ( TcAbstraction (..),
    TcAnnotated (..),
    TcAnnotation (..),
    TcCastAnnotation (..),
    TcOccurrence (..),
    TcWrapped (..),
  )
import Aihc.Parser.Syntax (noSourceSpan)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..))
import Control.Applicative ((<|>))
import Control.Monad.Trans.State.Strict (gets)
import Data.Bifunctor qualified as Bifunctor
import Data.Graph qualified as Graph
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data ValueGroup
  = FunctionGroup !Entity !Text ![Syn.Match] !TcType
  | PatternGroup !Entity !Text !(Syn.Rhs Syn.Expr) !TcType

-- | A top-level pattern binding with several binders, such as
-- @(low, high) = range x@, with the checked type of its right-hand side.
data TopPatternGroup = TopPatternGroup !Syn.Pattern !(Syn.Rhs Syn.Expr) !TcType

data LocalValueGroup
  = LocalNamedGroup !ValueGroup
  | -- | @!x = e@ where @x@ has a signature or a polymorphic type. The
    -- annotation gives the instance of the type that forces the value.
    LocalForcedGroup !ValueGroup !TcAnnotation
  | LocalPatternGroup !Syn.Pattern !(Syn.Rhs Syn.Expr) !TcType !PatternForce
  | -- | @?x = e@ with the checked type of @e@.
    LocalImplicitParamGroup !Text !(Syn.Rhs Syn.Expr) !TcType

-- | How a local pattern binding is matched before the body.
data PatternForce
  = LazyPattern
  | -- | A strict pattern. The types instantiate the type variables of the
    -- right-hand side, when the type checker generalized the binding.
    StrictPattern ![TcType]

groupValues :: [Syn.Decl] -> ValueM ([ValueGroup], [TopPatternGroup])
groupValues [] = pure ([], [])
groupValues (declaration : rest) =
  case functionBinding declaration of
    Just (Just key, name, matches, Just checkedType) ->
      let (same, remaining) = span (sameFunction key) rest
          moreMatches = concatMap (maybe [] functionMatches . functionBinding) same
       in Bifunctor.first (FunctionGroup key name (matches <> moreMatches) checkedType :) <$> groupValues remaining
    Just (Nothing, name, _, _) -> failValue ("function " <> T.unpack name <> " does not have a resolved binder")
    Just (_, name, _, Nothing) -> failValue ("function " <> T.unpack name <> " does not have a checked type annotation")
    Nothing ->
      case patternBinding declaration of
        Just (Just key, name, rhs, Just checkedType) -> Bifunctor.first (PatternGroup key name rhs checkedType :) <$> groupValues rest
        Just (Nothing, name, _, _) -> failValue ("pattern binding " <> T.unpack name <> " does not have a resolved binder")
        Just (_, name, _, Nothing) -> failValue ("pattern binding " <> T.unpack name <> " does not have a checked type annotation")
        Nothing ->
          case Syn.peelDeclSourceSpan declaration of
            Syn.DeclValue (Syn.PatternBind _ pattern' rhs)
              | Just checkedType <- declarationType declaration ->
                  Bifunctor.second (TopPatternGroup pattern' rhs checkedType :) <$> groupValues rest
              | otherwise -> failValue "top-level pattern binding does not have a checked type annotation"
            _ -> groupValues rest

groupLocalValues :: [Syn.Decl] -> ValueM [LocalValueGroup]
groupLocalValues [] = pure []
groupLocalValues (declaration : rest) =
  case functionBinding declaration of
    Just (Just key, name, matches, Just checkedType) -> do
      let (same, remaining) = span (sameFunction key) rest
          moreMatches = concatMap (maybe [] functionMatches . functionBinding) same
      (LocalNamedGroup (FunctionGroup key name (matches <> moreMatches) checkedType) :) <$> groupLocalValues remaining
    Just (Nothing, name, _, _) -> failValue ("function " <> T.unpack name <> " does not have a resolved binder")
    Just (_, name, _, Nothing) -> failValue ("function " <> T.unpack name <> " does not have a checked type annotation")
    Nothing ->
      case patternBinding declaration of
        Just (Just key, name, rhs, Just checkedType) ->
          (LocalNamedGroup (PatternGroup key name rhs checkedType) :) <$> groupLocalValues rest
        Just (Nothing, name, _, _) -> failValue ("pattern binding " <> T.unpack name <> " does not have a resolved binder")
        Just (_, name, _, Nothing) -> failValue ("pattern binding " <> T.unpack name <> " does not have a checked type annotation")
        Nothing ->
          case Syn.peelDeclSourceSpan declaration of
            Syn.DeclValue (Syn.PatternBind _ pattern' rhs)
              | Just (name, force) <- forcedPatternBinder pattern' ->
                  case (binderTermKey name, declarationType declaration) of
                    (Just key, Just checkedType) ->
                      (LocalForcedGroup (PatternGroup key (Syn.unqualifiedNameText name) rhs checkedType) force :) <$> groupLocalValues rest
                    _ -> failValue ("strict binding " <> T.unpack (Syn.unqualifiedNameText name) <> " does not have a resolved binder and a checked type")
            Syn.DeclValue (Syn.PatternBind _ pattern' rhs) -> do
              -- The declaration gives the type of the right-hand side,
              -- which is polymorphic when the type checker generalized the
              -- binding.
              checkedType <- maybe (requiredPatternType pattern') pure (declarationType declaration)
              (LocalPatternGroup pattern' rhs checkedType (patternForce pattern') :) <$> groupLocalValues rest
            Syn.DeclImplicitParam name expr whereDecls ->
              case declarationType declaration of
                Just checkedType ->
                  (LocalImplicitParamGroup name (Syn.UnguardedRhs noSourceSpan [] expr whereDecls) checkedType :) <$> groupLocalValues rest
                Nothing -> failValue ("implicit parameter binding " <> T.unpack name <> " does not have a checked type annotation")
            _ -> groupLocalValues rest

-- | The binder of a pattern @!x@ that the type checker instantiated, with
-- the instance that forces the value. Only a binder with a signature or
-- with a polymorphic type has the instance.
forcedPatternBinder :: Syn.Pattern -> Maybe (Syn.UnqualifiedName, TcAnnotation)
forcedPatternBinder pattern'
  | patternHasInstantiation pattern',
    Just force <- patternAnnotation pattern',
    Just name <- strictBinder pattern' =
      Just (name, force)
  | otherwise = Nothing
  where
    strictBinder current =
      case current of
        Syn.PSourceSpan _ inner -> strictBinder inner
        Syn.PTc _ inner -> strictBinder inner
        Syn.PParen inner -> strictBinder inner
        Syn.PStrict inner -> barePatternBinder inner
        _ -> Nothing

patternForce :: Syn.Pattern -> PatternForce
patternForce pattern'
  | patternIsStrict pattern' = StrictPattern (maybe [] tcAnnTypeArgs (patternInstantiationAnnotation pattern'))
  | otherwise = LazyPattern

patternIsStrict :: Syn.Pattern -> Bool
patternIsStrict pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternIsStrict inner
    Syn.PTc _ inner -> patternIsStrict inner
    Syn.PParen inner -> patternIsStrict inner
    Syn.PStrict _ -> True
    _ -> False

functionBinding :: Syn.Decl -> Maybe (Maybe Entity, Text, [Syn.Match], Maybe TcType)
functionBinding declaration =
  case Syn.peelDeclSourceSpan declaration of
    Syn.DeclValue (Syn.FunctionBind name matches) ->
      Just (binderTermKey name, Syn.unqualifiedNameText name, matches, declarationType declaration)
    _ -> Nothing

sameFunction :: Entity -> Syn.Decl -> Bool
sameFunction key declaration = maybe False (\(value, _, _, _) -> value == Just key) (functionBinding declaration)

functionMatches :: (Maybe Entity, Text, [Syn.Match], Maybe TcType) -> [Syn.Match]
functionMatches (_, _, matches, _) = matches

patternBinding :: Syn.Decl -> Maybe (Maybe Entity, Text, Syn.Rhs Syn.Expr, Maybe TcType)
patternBinding declaration =
  case Syn.peelDeclSourceSpan declaration of
    Syn.DeclValue (Syn.PatternBind _ pattern' rhs) -> do
      name <- barePatternBinder pattern'
      Just (binderTermKey name, Syn.unqualifiedNameText name, rhs, declarationType declaration)
    _ -> Nothing

declarationType :: Syn.Decl -> Maybe TcType
declarationType declaration =
  case declaration of
    Syn.DeclTc info _ -> Just info
    Syn.DeclSourceSpan _ inner -> declarationType inner
    Syn.DeclError _ inner -> declarationType inner
    _ -> Nothing

groupKey :: ValueGroup -> Entity
groupKey group =
  case group of
    FunctionGroup key _ _ _ -> key
    PatternGroup key _ _ _ -> key

groupName :: ValueGroup -> Text
groupName group =
  case group of
    FunctionGroup _ name _ _ -> name
    PatternGroup _ name _ _ -> name

groupType :: ValueGroup -> TcType
groupType group =
  case group of
    FunctionGroup _ _ _ ty -> ty
    PatternGroup _ _ _ ty -> ty

-- | The selection of one binder of a polymorphic pattern binding.
--
-- The selection goes through a hidden function that is generic in every
-- type variable of the right-hand side, so the pattern keeps the types that
-- the type checker gave it. The binder applies this function and the
-- right-hand side to the type arguments that the type checker records on
-- the binder, one for each type variable of the right-hand side.
data PatternSelector = PatternSelector
  { -- | The checked type of the selection function.
    selectorType :: !TcType,
    -- | The selection function.
    selectorExpr :: !Expr,
    -- | The checked type of the binder.
    selectorBinderType :: !TcType,
    -- | The value of the binder, from a reference to the selection function
    -- and a reference to the right-hand side.
    selectorUse :: Expr -> Expr -> Expr
  }

patternHasInstantiation :: Syn.Pattern -> Bool
patternHasInstantiation pattern' = case pattern' of
  Syn.PTc info inner -> info == Syn.PatternInstantiation || patternHasInstantiation inner
  Syn.PSourceSpan _ inner -> patternHasInstantiation inner
  Syn.PParen inner -> patternHasInstantiation inner
  _ -> False

-- | The annotation of the instantiation of a pattern: its type arguments,
-- its evidence and the instantiated type. A lambda parameter has the
-- polytype as an annotation outside the instantiation, thus the outermost
-- annotation is not always the instantiation.
patternInstantiationAnnotation :: Syn.Pattern -> Maybe TcAnnotation
patternInstantiationAnnotation pattern' = case pattern' of
  Syn.PTc Syn.PatternInstantiation inner -> patternAnnotation inner
  Syn.PTc _ inner -> patternInstantiationAnnotation inner
  Syn.PSourceSpan _ inner -> patternInstantiationAnnotation inner
  Syn.PParen inner -> patternInstantiationAnnotation inner
  _ -> Nothing

-- | A variable that the pattern or the command of a @proc@ expression
-- binds: its key, its name, and its type.
type CmdVariable = (Entity, Text, TcType)

-- | The prefix of the name of a variable that stands for the command of a
-- branch of a case command. A source name cannot start with this prefix.
cmdBranchPrefix :: Text
cmdBranchPrefix = "$cmd_branch$"

-- | The key of the branch of a case command, when a name stands for one.
cmdBranchKey :: Syn.Name -> Maybe Text
cmdBranchKey name
  | isNothing (Syn.nameResolution name), cmdBranchPrefix `T.isPrefixOf` Syn.nameText name = Just (Syn.nameText name)
  | otherwise = Nothing

-- | The variables that local declarations bind.
localDeclSpecs :: [Syn.Decl] -> ValueM [CmdVariable]
localDeclSpecs declarations = do
  groups <- groupLocalValues declarations
  concat <$> mapM localGroupSpecs groups
  where
    localGroupSpecs group =
      case group of
        LocalNamedGroup named -> pure [(groupKey named, groupName named, groupType named)]
        LocalForcedGroup named _ -> pure [(groupKey named, groupName named, groupType named)]
        LocalPatternGroup pattern' _ _ _ -> patternBinderSchemes pattern'
        LocalImplicitParamGroup {} -> pure []

-- | One dependency component of a local binding group.
data LocalBindingComponent
  = -- | Lifted bindings that can refer to each other.
    LocalRecursiveBinds [Bind]
  | -- | Lifted bindings of which each refers only to the ones before it.
    -- They are lazy but not recursive, so each gets a plain let: the
    -- inliner substitutes and drops a plain let, and GRIN allocates it in
    -- place, where a recursive group hides its right-hand side from both.
    LocalLazyBinds [Bind]
  | -- | Bindings with an unlifted binder. They are strict and not recursive.
    LocalStrictBinds [Bind]

-- | Order local bindings by their dependencies. The result lists the
-- bindings that other bindings use first. A binding group with an unlifted
-- binder must not be recursive.
localBindingComponents :: [([Bind], Bool)] -> Either String [LocalBindingComponent]
localBindingComponents groups =
  mapM component (Graph.stronglyConnComp nodes)
  where
    indexed = zip [0 :: Int ..] groups
    definitions =
      Map.fromList
        [ (binderName (bindBinder bind), index)
        | (index, (binds, _)) <- indexed,
          bind <- binds
        ]
    -- A binding group lists its own binders in order, so a reference to an
    -- earlier binder of the same group is not a dependency cycle.
    nodes =
      [ (group, index, filter (/= index) (Set.toList (Set.fromList (concatMap dependencies binds))))
      | (index, group@(binds, _)) <- indexed
      ]
    dependencies bind = mapMaybe (`Map.lookup` definitions) (Set.toList (expressionFreeNames (bindRhs bind)))
    component scc =
      case scc of
        Graph.AcyclicSCC (binds, unlifted)
          | unlifted -> Right (LocalStrictBinds binds)
          | refersOnlyBackwards binds -> Right (LocalLazyBinds binds)
          | otherwise -> Right (LocalRecursiveBinds binds)
        Graph.CyclicSCC members
          | any snd members -> Left ("System FC does not accept a recursive local binding with an unlifted binder: " <> show [binderName (bindBinder bind) | (binds, _) <- members, bind <- binds])
          | otherwise -> Right (LocalRecursiveBinds (concatMap fst members))

-- | Whether each binding of a group refers to no binder of the group but
-- the ones listed before it, so that a chain of plain lets in the listed
-- order scopes every reference.
refersOnlyBackwards :: [Bind] -> Bool
refersOnlyBackwards binds = go Set.empty binds
  where
    names = Set.fromList (map (binderName . bindBinder) binds)
    go earlier remaining =
      case remaining of
        [] -> True
        bind : rest ->
          Set.null ((expressionFreeNames (bindRhs bind) `Set.intersection` names) `Set.difference` earlier)
            && go (Set.insert (binderName (bindBinder bind)) earlier) rest

-- | The free value names of a System FC expression.
expressionFreeNames :: Expr -> Set Name
expressionFreeNames expression =
  case expression of
    ExVar name -> Set.singleton name
    ExLit _ _ -> Set.empty
    ExApp function argument -> expressionFreeNames function <> expressionFreeNames argument
    ExTyApp function _ -> expressionFreeNames function
    ExLam binder inner -> Set.delete (binderName binder) (expressionFreeNames inner)
    ExTyLam _ inner -> expressionFreeNames inner
    ExLet binding inner -> expressionFreeNames (bindRhs binding) <> Set.delete (binderName (bindBinder binding)) (expressionFreeNames inner)
    ExRec bindings inner ->
      let names = Set.fromList (map (binderName . bindBinder) bindings)
       in (foldMap (expressionFreeNames . bindRhs) bindings <> expressionFreeNames inner) `Set.difference` names
    ExCase scrutinee binder (NE.toList -> alternatives) ->
      expressionFreeNames scrutinee
        <> (foldMap alternativeFreeNames alternatives `Set.difference` foldMap (Set.singleton . binderName) binder)
    ExCoercion _ -> Set.empty
    ExAbsurd scrutinee _ -> expressionFreeNames scrutinee
    ExCast inner _ -> expressionFreeNames inner
    ExPack _ _ inner -> expressionFreeNames inner
    ExUnpack _ binder package inner -> expressionFreeNames package <> Set.delete (binderName binder) (expressionFreeNames inner)
    ExForeignCall _ _ arguments -> foldMap expressionFreeNames arguments
  where
    alternativeFreeNames alternative =
      expressionFreeNames (altRhs alternative)
        `Set.difference` Set.fromList (map binderName (altBinders alternative))

-- | The checked types of the binders a local declaration group introduces.
localGroupBinderTypes :: LocalValueGroup -> ValueM [(Entity, TcType)]
localGroupBinderTypes group =
  case group of
    LocalNamedGroup named -> pure [(groupKey named, groupType named)]
    LocalForcedGroup named _ -> pure [(groupKey named, groupType named)]
    LocalPatternGroup pattern' _ _ _ -> map (\(key, _, ty) -> (key, ty)) <$> patternBinderSchemes pattern'
    LocalImplicitParamGroup {} -> pure []

requiredExprType :: Syn.Expr -> ValueM TcType
requiredExprType expression =
  case exprType expression of
    Just ty -> pure ty
    Nothing -> inferExprType expression

inferExprType :: Syn.Expr -> ValueM TcType
inferExprType expression =
  case expression of
    Syn.ETc (Syn.ExprCast (TcCastAnnotation _ target)) _ -> pure target
    Syn.ETc _ inner -> inferExprType inner
    Syn.ESourceSpan _ inner -> inferExprType inner
    Syn.EVar name
      | Just key <- cmdBranchKey name -> do
          branch <- Map.lookup key <$> gets vsCmdBranches
          maybe (failValue "the branch of a case command is not in scope") (pure . fst) branch
    Syn.EVar name -> lookupNamedBindingType name
    Syn.EApp function _ -> do
      functionType <- inferExprType function
      case applicationResultType functionType of
        Just result -> pure result
        Nothing -> failValue ("application head is not a checked function: " <> show functionType)
    Syn.EInfix _ operator _ -> do
      operatorType <-
        maybe
          (lookupBindingType =<< requiredNameTermKey operator)
          (pure . tcAnnType)
          (nameAnnotation operator)
      case applicationResultType operatorType >>= applicationResultType of
        Just result -> pure result
        Nothing -> failValue ("infix operator is not a checked binary function: " <> show operatorType)
    Syn.EParen inner -> inferExprType inner
    Syn.EPragma _ inner -> inferExprType inner
    Syn.ETypeSig inner _ -> inferExprType inner
    Syn.ETypeApp inner _ -> inferExprType inner
    -- A let expression has the type of its body, which may apply one of
    -- the let's own binders, so their checked types are in scope for it.
    Syn.ELetDecls declarations body -> do
      groups <- groupLocalValues declarations
      types <- concat <$> mapM localGroupBinderTypes groups
      withBindingTypes types (inferExprType body)
    -- An if expression has the type of its branches.
    Syn.EIf _ _ _ thenExpression _ -> inferExprType thenExpression
    unsupported -> failValue ("missing checked expression type: " <> take 80 (show unsupported))

exprType :: Syn.Expr -> Maybe TcType
exprType expression =
  case expression of
    Syn.ETc info inner -> infoExprType info <|> exprType inner
    Syn.ESourceSpan _ inner -> exprType inner
    Syn.EApp function _ -> exprType function >>= applicationResultType
    Syn.EParen inner -> exprType inner
    Syn.EPragma _ inner -> exprType inner
    Syn.ELetDecls _ body -> exprType body
    Syn.EIf resultType _ _ thenExpression _ -> resultType <|> exprType thenExpression
    Syn.EMultiWayIf resultType _ -> resultType
    Syn.ELambdaPats functionType _ _ -> functionType
    Syn.ELambdaCase functionType _ -> functionType
    Syn.ELambdaCases functionType _ -> functionType
    Syn.ECase resultType _ _ -> resultType
    Syn.EDo resultType _ _ -> resultType
    Syn.EProc checked _ _ _ -> Syn.tcProcType <$> checked
    Syn.EArithSeq resultType _ _ -> resultType
    Syn.EVar name -> tcAnnType <$> nameAnnotation name
    Syn.EList annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EInt annotation _ _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EFloat annotation _ _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EChar annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ECharHash annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EString annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EStringHash annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EImplicitParam annotation _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EQuasiQuote quoteType _ _ -> quoteType
    Syn.ETHExpQuote quoteType _ -> quoteType
    Syn.ETHTypedQuote quoteType _ -> quoteType
    Syn.ETHDeclQuote quoteType _ -> quoteType
    Syn.ETHTypeQuote quoteType _ -> quoteType
    Syn.ETHPatQuote quoteType _ -> quoteType
    Syn.ETHNameQuote quoteType _ -> quoteType
    Syn.ETHTypeNameQuote quoteType _ -> quoteType
    Syn.ENegate resultType _ _ -> resultType
    Syn.EStatic resultType _ _ -> resultType
    Syn.EGetField resultType _ _ _ -> resultType
    Syn.EOverloadedLabel resultType _ _ _ -> resultType
    Syn.EGetFieldProjection annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ESectionL annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ESectionR annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ETuple annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EUnboxedSum annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EListComp annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EListCompParallel annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ETypeSig inner _ -> exprType inner
    Syn.ETypeApp inner _ -> exprType inner
    _ -> Nothing

-- | The type that an item of expression information gives. A cast gives the type
-- after the cast, so a function whose type is a family application has
-- the arrow type that the type checker proved for it.
infoExprType :: Syn.ExprTc -> Maybe TcType
infoExprType info =
  case info of
    Syn.ExprCast (TcCastAnnotation _ target) -> Just target
    Syn.ExprInst annotation -> Just (tcOccType annotation)
    Syn.ExprAbs annotation -> Just (tcAbsType annotation)
    Syn.ExprWrap wrapped -> Just (tcWrappedType wrapped)
