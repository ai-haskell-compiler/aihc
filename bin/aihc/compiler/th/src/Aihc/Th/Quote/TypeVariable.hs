{-# LANGUAGE RankNTypes #-}

-- | The type variables of a declaration in a quote.
module Aihc.Th.Quote.TypeVariable
  ( typeVariableScope,
    withoutTypeSpan,
    headTypeVariables,
    declarationTypeVariables,
    valueBoundNames,
    implicitTypeVariables,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse qualified as RWalk
import Aihc.Th.Quote.Binder (QuoteBinders (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The expressions for the names of type variables, from the variables of
-- the new expression that hold these names.
typeVariableScope :: [(Text, Text)] -> Map Text Expr
typeVariableScope variables = Map.fromList [(name, EVar (mkName Nothing NameVarId variable)) | (name, variable) <- variables]

-- | A type without the source spans at its head.
withoutTypeSpan :: R.Type -> R.Type
withoutTypeSpan ty =
  case ty of
    R.TSourceSpan _ inner -> withoutTypeSpan inner
    R.TParen inner -> withoutTypeSpan inner
    _ -> ty

-- | The type variables of the head of a class or an instance.
--
-- As in GHC, these variables get names from @newName@. The package
-- singletons-th makes its own variables with @newName "t"@. A variable @t@ of
-- the class with no unique number would then be a use of such a variable.
headTypeVariables :: R.Decl -> Set Text
headTypeVariables decl =
  case decl of
    R.DeclSourceSpan _ inner -> headTypeVariables inner
    R.DeclError _ inner -> headTypeVariables inner
    R.DeclClass classDecl -> Set.fromList (map R.tyVarBinderName (R.binderHeadParams (R.classDeclHead classDecl)))
    R.DeclInstance instanceDecl -> foldMap typeVariables (R.instanceDeclHead instanceDecl : R.instanceDeclContext instanceDecl)
    _ -> Set.empty

-- | The type variables that a declaration of a group can bring into scope
-- for the signatures in it. These are the variables of a class head or an
-- instance head, the variables of the explicit foralls of the signature of
-- the binding or of the methods, and the variables of the patterns in it.
declarationTypeVariables :: [R.Decl] -> R.Decl -> Set Text
declarationTypeVariables decls = go
  where
    go decl =
      case decl of
        R.DeclSourceSpan _ inner -> go inner
        R.DeclError _ inner -> go inner
        R.DeclValue valueDecl -> bodyTypeVariables valueDecl <> foldMap (signatureTypeVariables (valueBoundNames valueDecl)) decls
        R.DeclClass classDecl -> Set.fromList (map R.tyVarBinderName (R.binderHeadParams (R.classDeclHead classDecl))) <> bodyTypeVariables decl <> foldMap forallTypeVariables (itemTypes decl)
        R.DeclInstance instanceDecl -> typeVariables (R.instanceDeclHead instanceDecl) <> bodyTypeVariables decl <> foldMap forallTypeVariables (itemTypes decl)
        _ -> Set.empty
    signatureTypeVariables bound decl =
      case decl of
        R.DeclSourceSpan _ inner -> signatureTypeVariables bound inner
        R.DeclError _ inner -> signatureTypeVariables bound inner
        R.DeclTypeSig names ty | any ((`Set.member` bound) . R.unqualifiedNameText) names -> forallTypeVariables ty
        _ -> Set.empty
    itemTypes = RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkClassDeclItem = visitClassItem, RWalk.walkInstanceDeclItem = visitInstanceItem})
    visitClassItem children item =
      case item of
        R.ClassItemTypeSig _ ty -> item <$ RWalk.collected [ty]
        _ -> children item
    visitInstanceItem children item =
      case item of
        R.InstanceItemTypeSig _ ty -> item <$ RWalk.collected [ty]
        _ -> children item
    bodyTypeVariables :: (RWalk.Walkable syntax) => syntax -> Set Text
    bodyTypeVariables = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkPattern = visitPattern, RWalk.walkExpr = visitExpr})
    visitPattern children pattern' = RWalk.collected (Set.toList (patternTypeVariables pattern')) *> children pattern'
    visitExpr children expr =
      case expr of
        R.ETypeSig _ ty -> RWalk.collected (Set.toList (forallTypeVariables ty)) *> children expr
        _ -> children expr
    patternTypeVariables pattern' =
      case pattern' of
        R.PTypeSig _ ty -> typeVariables ty
        R.PTypeSyntax _ ty -> typeVariables ty
        R.PTypeBinder tyVarBinder -> Set.insert (R.tyVarBinderName tyVarBinder) (foldMap typeVariables (R.tyVarBinderKind tyVarBinder))
        R.PCon _ types _ -> foldMap typeVariables types
        R.PBuiltinCon _ types _ -> foldMap typeVariables types
        _ -> Set.empty

-- | The names that a value binding binds.
valueBoundNames :: R.ValueDecl -> Set Text
valueBoundNames valueDecl =
  case valueDecl of
    R.FunctionBind name _ -> Set.singleton (R.unqualifiedNameText name)
    R.PatternBind _ pattern' _ -> Set.fromList (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkPattern = visitBinder}) pattern')
  where
    visitBinder children pattern' =
      case pattern' of
        R.PVar binder -> pattern' <$ RWalk.collected [R.unqualifiedNameText binder]
        R.PAs binder _ -> RWalk.collected [R.unqualifiedNameText binder] *> children pattern'
        _ -> children pattern'

-- | The type variables that a type uses.
typeVariables :: R.Type -> Set Text
typeVariables = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkType = visit})
  where
    visit children ty =
      case ty of
        R.TVar name -> ty <$ RWalk.collected [R.unqualifiedNameText name]
        _ -> children ty

-- | The variables that the foralls of a type bind.
forallTypeVariables :: R.Type -> Set Text
forallTypeVariables = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkType = visit})
  where
    visit children ty =
      case ty of
        R.TForall telescope _ -> RWalk.collected (map R.tyVarBinderName (R.forallTelescopeBinders telescope)) *> children ty
        _ -> children ty

-- | The variables that a signature quantifies with no forall. A signature
-- with a splice has none here: the type of the splice can use a variable of
-- the signature by its occurrence name.
implicitTypeVariables :: QuoteBinders -> R.Type -> [Text]
implicitTypeVariables binders ty
  | hasSplice = []
  | otherwise = Set.toList (typeVariables ty `Set.difference` (forallTypeVariables ty <> quoteScopedTypeVariables binders))
  where
    hasSplice = or (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkType = visit}) ty)
    visit children inner =
      case inner of
        R.TSplice _ -> inner <$ RWalk.collected [True]
        _ -> children inner
