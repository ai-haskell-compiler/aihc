{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- | The binders of a quote, and the new names that they get.
module Aihc.Th.Quote.Binder
  ( quotedName,
    bindFreshName,
    usesEntity,
    usesNameOfSplice,
    QuoteBinders (..),
    typeVariableName,
    quoteBinder,
    quoteBinderName,
    quoteFieldName,
    isQuoteBinder,
    localBinders,
    localBindersWith,
    newNameBinders,
    patternNewNameBinders,
    newNameVariable,
    withNewNames,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse qualified as RWalk
import Aihc.Resolve.Types (Entity (..), LocalId (..), PackageId (..))
import Aihc.Th.Quote.Library (call, quoteBaseAlias, stringLiteral)
import Aihc.Th.Quote.Name (builtinDataName, dynamicName, isDynamicResolvedName, resolvedGlobalName)
import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The Template Haskell name of the term of a name quote. A top-level
-- term gives a name that is bound to its package and module. A local
-- variable gives a name with no module.
--
-- A name quote in a splice of a quote can refer to a variable that a
-- pattern of the quote binds. Such a variable has a name from @newName@,
-- and the name quote gives that name.
quotedName :: Set Text -> QuoteBinders -> R.Expr -> Maybe Expr
quotedName dynamic binders expr =
  case expr of
    R.ESourceSpan _ inner -> quotedName dynamic binders inner
    R.EParen inner -> quotedName dynamic binders inner
    R.EVar name ->
      case R.resolvedNameEntity name of
        Just (EntityGlobal global)
          | isDynamicResolvedName dynamic name -> Just (dynamicName (R.nameText name))
          | otherwise -> Just (resolvedGlobalName name global)
        Just entity@(EntityLocal local)
          | Just True <- quoteBinder entity binders -> Just (newNameVariable local)
          | otherwise -> Just (dynamicName (R.nameText name))
        _ -> Nothing
    R.EList _ _ [] -> builtinDataName (EList [])
    R.ETuple _ Boxed fields | all isNothing fields -> builtinDataName (ETuple Boxed (map (const Nothing) fields))
    _ -> Nothing

-- | Bind a variable of the new expression to a name from @newName@:
-- @newName "a" >>= \variable -> rest@.
bindFreshName :: (Text, Text) -> Expr -> Expr
bindFreshName (name, variable) rest =
  EApp
    (EApp (EVar (mkName (Just quoteBaseAlias) NameVarSym ">>=")) (EParen (call "newName" [stringLiteral name])))
    (EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId variable)] rest))

-- | Whether a resolved syntax tree uses or binds an entity of the set.
usesEntity :: (RWalk.Walkable syntax) => Set Entity -> syntax -> Bool
usesEntity entities syntax
  | Set.null entities = False
  | otherwise = any (`Set.member` entities) (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkName = visitName, RWalk.walkUnqualifiedName = visitBinder}) syntax)
  where
    visitName children name = RWalk.collected (maybeToList (R.resolvedNameEntity name)) *> children name
    visitBinder children binder = RWalk.collected (maybeToList (R.resolvedBinderEntity binder)) *> children binder

-- | Whether the body of a typed quote in a splice body uses a name that
-- only the module of the splice has: a top-level name of that module, a
-- variable that a local binder around the splice can bind, or a name that
-- does not resolve because a declaration splice above declares it. The
-- compiler runs the splice in a different module, before it compiles the
-- module of the splice. Thus, that body cannot be in the splice body. The
-- type checker checks the result of the splice at the splice.
usesNameOfSplice :: (RWalk.Walkable syntax) => Set Text -> QuoteBinders -> syntax -> Bool
usesNameOfSplice dynamic binders syntax =
  case quoteSpliceHome binders of
    Nothing -> False
    Just home -> or (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkName = visitName home, RWalk.walkExpr = visitExpr, RWalk.walkType = visitType}) syntax)
  where
    visitName home children name =
      RWalk.collected [R.resolvedNameOrigin name == Just home || (isJust (R.resolvedNameOrigin name) && isDynamicResolvedName dynamic name)] *> children name
    visitExpr children expr =
      case expr of
        R.EVar name -> RWalk.collected [isUnresolved name] *> children expr
        _ -> children expr
    visitType children ty =
      case ty of
        R.TCon name _ -> RWalk.collected [isUnresolved name] *> children ty
        _ -> children ty
    isUnresolved name = isNothing (R.resolvedNameEntity name) && isNothing (R.nameQualifier name)

-- | The binders that are in scope in a part of a quote.
data QuoteBinders = QuoteBinders
  { -- | The binders that the quotes around a syntax tree bind. The value is
    -- true for a binder that has a name from @newName@.
    quoteEntities :: !(Map Entity Bool),
    -- | The type variables that can be in scope from a declaration or a
    -- pattern of the quote around the syntax tree. A signature does not
    -- quantify these variables.
    quoteScopedTypeVariables :: !(Set Text),
    -- | The type variables of the class head or the instance head around the
    -- syntax tree, with the variables of the new expression that hold their
    -- names from @newName@.
    quoteTypeVariableNames :: !(Map Text Expr),
    -- | The fields of the constructors that the quote declares, by their
    -- text. The use of a field in a construction or in a pattern has no
    -- entity.
    quoteFields :: !(Map Text LocalId),
    -- | The package and the module of the splice, for a quote in a splice
    -- body.
    quoteSpliceHome :: !(Maybe (PackageId, Text))
  }

instance Semigroup QuoteBinders where
  left <> right =
    QuoteBinders
      { quoteEntities = quoteEntities left <> quoteEntities right,
        quoteScopedTypeVariables = quoteScopedTypeVariables left <> quoteScopedTypeVariables right,
        quoteTypeVariableNames = quoteTypeVariableNames left <> quoteTypeVariableNames right,
        quoteFields = quoteFields left <> quoteFields right,
        quoteSpliceHome = quoteSpliceHome left <|> quoteSpliceHome right
      }

instance Monoid QuoteBinders where
  mempty = QuoteBinders Map.empty Set.empty Map.empty Map.empty Nothing

-- | The name of a type variable of a declaration quote: the variable that
-- holds the name of a variable of a head, or a name with no module.
typeVariableName :: QuoteBinders -> Text -> Expr
typeVariableName binders text = fromMaybe (dynamicName text) (Map.lookup text (quoteTypeVariableNames binders))

quoteBinder :: Entity -> QuoteBinders -> Maybe Bool
quoteBinder entity = Map.lookup entity . quoteEntities

-- | The name of an occurrence of a binder of a quote: the variable that
-- 'withNewNames' binds, or a name with no module.
quoteBinderName :: Entity -> R.Name -> QuoteBinders -> Expr
quoteBinderName entity name binders =
  case entity of
    EntityLocal local | Just True <- quoteBinder entity binders -> newNameVariable local
    _ -> dynamicName (R.nameText name)

-- | The name of a field of a constructor that the quote declares.
quoteFieldName :: QuoteBinders -> R.Name -> Expr
quoteFieldName binders name =
  maybe (dynamicName (R.nameText name)) newNameVariable (Map.lookup (R.nameText name) (quoteFields binders))

isQuoteBinder :: Entity -> QuoteBinders -> Bool
isQuoteBinder entity = Map.member entity . quoteEntities

-- | The local binders of a resolved syntax tree.
--
-- As in GHC, a variable that a pattern of an expression binds gets a name
-- from @newName@ each time the quote runs. Thus, a function can call
-- itself in a splice of its quote, and each level binds a different
-- variable. Such a variable is a parameter of a lambda expression or of a
-- function, or a variable of a case alternative or of a statement.
-- A variable that the pattern of a pattern binding binds keeps its name
-- with no module. The code outside a declaration quote can refer to such
-- a variable.
--
-- In GHC, each binder of a declaration quote has a different unique number.
-- Thus, the type and the constructor of @newtype T a = T a@ have different
-- names. The package singletons-th gives a promoted constructor as 'ConT'
-- with the name of the constructor, and only the unique number tells the two
-- apart. Here, a data constructor with the text of a type of the quote gets a
-- name from @newName@. A record field also gets a name from @newName@. The
-- package structs gives a function the name of a field, and uses it below a
-- variable from @newName@ with the same text. The conversion of the splice
-- result removes the unique number, see "Aihc.Th.Convert".
localBinders :: (RWalk.Walkable syntax) => syntax -> QuoteBinders
localBinders syntax = localBindersWith (newNameBinders syntax) syntax

-- | 'localBinders' with the variables that get a name from @newName@.
localBindersWith :: (RWalk.Walkable syntax) => [(Entity, Text)] -> syntax -> QuoteBinders
localBindersWith named syntax =
  mempty
    { quoteEntities = Map.fromSet (`Set.member` newNames) binders,
      quoteFields = Map.mapMaybe id (Map.fromListWith (\_ _ -> Nothing) [(text, Just local) | (EntityLocal local, text) <- fieldBinders syntax])
    }
  where
    binders = Set.fromList (RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkUnqualifiedName = visit})) syntax)
    newNames = Set.fromList (map fst named)
    visit children binder =
      case R.resolvedBinderEntity binder of
        Just entity@(EntityLocal _) -> RWalk.collected [entity] *> children binder
        _ -> children binder

-- | The variables of a resolved syntax tree that get a name from
-- @newName@, with their text, in source order. 'localBinders' tells which
-- variables these are.
newNameBinders :: (RWalk.Walkable syntax) => syntax -> [(Entity, Text)]
newNameBinders syntax = filter ((`Set.notMember` kept) . fst) (patternVariables syntax) <> filter ((`elem` typeNames) . snd) constructors <> fieldBinders syntax
  where
    constructors = RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDataConDecl = visitConstructor})) syntax
    visitConstructor children dataCon = RWalk.collected (concatMap localBinder (declaredBinders dataCon)) *> children dataCon
    declaredBinders dataCon =
      case dataCon of
        R.PrefixCon _ _ name _ -> [name]
        R.InfixCon _ _ _ name _ -> [name]
        R.RecordCon _ _ name _ -> [name]
        R.GadtCon _ _ names _ -> names
        _ -> []
    typeNames = RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDecl = visitTypeDecl})) syntax
    visitTypeDecl children decl = RWalk.collected (typeName decl) *> children decl
    typeName decl =
      case decl of
        R.DeclData dataDecl -> [headText (R.dataDeclHead dataDecl)]
        R.DeclNewtype newtypeDecl -> [headText (R.newtypeDeclHead newtypeDecl)]
        R.DeclTypeSyn synonym -> [headText (R.typeSynHead synonym)]
        R.DeclClass classDecl -> [headText (R.classDeclHead classDecl)]
        _ -> []
    headText = R.unqualifiedNameText . R.binderHeadName
    kept = Set.fromList (map fst (RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDecl = visitDecl, RWalk.walkClassDeclItem = visitClassItem, RWalk.walkInstanceDeclItem = visitInstanceItem})) syntax))
    visitDecl children decl =
      case decl of
        R.DeclValue valueDecl -> keptVariables valueDecl *> children decl
        _ -> children decl
    -- A method with no argument, as in @(<>) = (++)@, is also a pattern
    -- binding. Its name must agree with the name in the class.
    visitClassItem children item =
      case item of
        R.ClassItemDefault valueDecl -> keptVariables valueDecl *> children item
        _ -> children item
    visitInstanceItem children item =
      case item of
        R.InstanceItemBind valueDecl -> keptVariables valueDecl *> children item
        _ -> children item
    keptVariables valueDecl =
      case valueDecl of
        R.PatternBind _ pattern' _ -> RWalk.collected (patternVariables pattern')
        _ -> pure ()

-- | The variables of a pattern quote that get a name from @newName@: the
-- variables that an expression in a view pattern binds. As in GHC, the
-- variables of the pattern itself keep their names with no module, so the
-- code around the pattern can refer to them.
patternNewNameBinders :: R.Pattern -> [(Entity, Text)]
patternNewNameBinders pattern' = filter ((`Set.notMember` own) . fst) (newNameBinders pattern')
  where
    own = Set.fromList (map fst (variablesOfPatterns (const pure) pattern'))

-- | The variables that the patterns of a syntax tree bind, with their
-- text, in source order.
patternVariables :: (RWalk.Walkable tree) => tree -> [(Entity, Text)]
patternVariables = variablesOfPatterns visitExpr
  where
    -- As in GHC, a variable of a pattern quote keeps its name with no
    -- module.
    visitExpr children expr =
      case expr of
        R.ETHPatQuote _ -> pure expr
        _ -> children expr

variablesOfPatterns :: (RWalk.Walkable tree) => (forall f. (Applicative f) => (R.Expr -> f R.Expr) -> R.Expr -> f R.Expr) -> tree -> [(Entity, Text)]
variablesOfPatterns visitExpr = RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkPattern = visitPattern, RWalk.walkExpr = visitExpr}))
  where
    visitPattern children pattern' =
      case pattern' of
        R.PVar binder -> RWalk.collected (localBinder binder) *> children pattern'
        R.PAs binder _ -> RWalk.collected (localBinder binder) *> children pattern'
        _ -> children pattern'

-- | The entity and the text of a binder, if the binder is local.
localBinder :: R.UnqualifiedName -> [(Entity, Text)]
localBinder binder =
  case R.resolvedBinderEntity binder of
    Just entity@(EntityLocal _) -> [(entity, R.unqualifiedNameText binder)]
    _ -> []

-- | The record fields that the constructors of a syntax tree declare. Two
-- constructors of a type can have the same field.
fieldBinders :: (RWalk.Walkable syntax) => syntax -> [(Entity, Text)]
fieldBinders syntax = Map.toList (Map.fromList (RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDataConDecl = visit})) syntax))
  where
    visit children dataCon = RWalk.collected (concatMap localBinder (concatMap R.fieldNames (fields dataCon))) *> children dataCon
    fields dataCon =
      case dataCon of
        R.RecordCon _ _ _ found -> found
        R.GadtCon _ _ _ (R.GadtRecordBody found _) -> found
        _ -> []

-- | Do not go into the splices of a quote. The body of a splice is code of
-- the level outside the quote. Thus, a binder in the body is not a binder of
-- the quote: a nested quote that uses it gets its value with @lift@. A
-- nested quote in the body finds its own binders.
quoteLevel :: (Applicative f) => RWalk.Walk f -> RWalk.Walk f
quoteLevel visitor =
  visitor
    { RWalk.walkExpr = \children expr ->
        case expr of
          R.ETHSplice _ -> pure expr
          R.ETHTypedSplice _ -> pure expr
          _ -> RWalk.walkExpr visitor children expr,
      RWalk.walkPattern = \children pattern' ->
        case pattern' of
          R.PSplice _ -> pure pattern'
          _ -> RWalk.walkPattern visitor children pattern',
      RWalk.walkType = \children ty ->
        case ty of
          R.TSplice _ -> pure ty
          _ -> RWalk.walkType visitor children ty,
      RWalk.walkDecl = \children decl ->
        case decl of
          R.DeclSplice _ -> pure decl
          _ -> RWalk.walkDecl visitor children decl
    }

-- | The variable of the new expression that has the name from @newName@
-- of a binder.
newNameVariable :: LocalId -> Expr
newNameVariable local = EVar (mkName Nothing NameVarId (newNameVariableText local))

newNameVariableText :: LocalId -> Text
newNameVariableText local = "aihcQuoteName" <> T.show (localIdUnique local)

-- | Get a name from @newName@ for each variable of the list, and
-- bind the names around the new expression of a quote:
-- @newName "x" >>= \variable -> rest@.
withNewNames :: [(Entity, Text)] -> Expr -> Expr
withNewNames named body = foldr bind body [(text, local) | (EntityLocal local, text) <- named]
  where
    bind (text, local) rest =
      EApp
        (EApp (EVar (mkName (Just quoteBaseAlias) NameVarSym ">>=")) (EParen (call "newName" [stringLiteral text])))
        (EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId (newNameVariableText local))] rest))
