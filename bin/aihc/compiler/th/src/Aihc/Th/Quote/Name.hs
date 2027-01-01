{-# LANGUAGE OverloadedStrings #-}

-- | The names in a quote: names of modules, names with no module, and
-- names that the compiler knows.
module Aihc.Th.Quote.Name
  ( ownQuotedName,
    ownQuotedTypeName,
    builtinDataName,
    quotedTypeName,
    builtinTypeName,
    builtinConstructorName,
    globalName,
    resolvedGlobalName,
    globalNameParts,
    isDynamicName,
    isDynamicResolvedName,
    dynamicName,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Types (Entity (..), GlobalName (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Th.Quote.Library (call, integer, isConstructorType, stringLiteral)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The Template Haskell name of a name quote whose name does not resolve
-- and has no qualifier. The function makes the top-level name of the
-- module, as 'desugarSpliceBody' tells.
ownQuotedName :: (ResolutionNamespace -> Text -> GlobalName) -> R.Expr -> Maybe Expr
ownQuotedName ownName expr =
  case expr of
    R.ESourceSpan _ inner -> ownQuotedName ownName inner
    R.EParen inner -> ownQuotedName ownName inner
    R.EVar name
      | isNothing (R.resolvedNameEntity name),
        isNothing (R.nameQualifier name) ->
          Just (resolvedGlobalName name (ownName ResolutionNamespaceTerm (R.nameText name)))
    _ -> Nothing

-- | The Template Haskell name of a type name quote whose name does not
-- resolve, as 'ownQuotedName' gives it.
ownQuotedTypeName :: (ResolutionNamespace -> Text -> GlobalName) -> R.Type -> Maybe Expr
ownQuotedTypeName ownName ty =
  case ty of
    R.TSourceSpan _ inner -> ownQuotedTypeName ownName inner
    R.TParen inner -> ownQuotedTypeName ownName inner
    R.TCon name _
      | isNothing (R.resolvedNameEntity name),
        isNothing (R.nameQualifier name) ->
          Just (call "mkNameG_tc" (globalNameParts (ownName ResolutionNamespaceType (R.nameText name))))
    _ -> Nothing

-- | The Template Haskell name of a built-in data constructor: the unit
-- constructor @()@, a boxed tuple constructor, such as @(,)@, or the empty
-- list @[]@. As with 'builtinTypeName', the name is in the package
-- @ghc-prim@, and the compiler changes that package.
builtinDataName :: Expr -> Maybe Expr
builtinDataName expr =
  case expr of
    EList [] -> Just (call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", "[]"]))
    ETuple Boxed fields
      | all isNothing fields,
        length fields /= 1 ->
          Just (call "tupleDataName" [integer (toInteger (length fields))])
    _ -> Nothing

-- | The Template Haskell name of the type or class of a type name quote.
quotedTypeName :: R.Type -> Maybe Expr
quotedTypeName ty =
  case ty of
    R.TSourceSpan _ inner -> quotedTypeName inner
    R.TParen inner -> quotedTypeName inner
    R.TCon name _ ->
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> Just (call "mkNameG_tc" (globalNameParts global))
        _ -> Nothing
    _ -> resolvedBuiltinTypeName ty

-- | The Template Haskell name of a built-in type constructor: a boxed
-- tuple type, such as @()@ or @(,)@, the list type @[]@, or the function
-- type @(->)@. The resolver gives these types no package. Thus, the name
-- is in the package @ghc-prim@, as in GHC. A tuple name comes from
-- @tupleTypeName@ of the library. The list name has the text @[]@,
-- because the type facts of the compiler give that text to the list type.
-- The compiler changes the package of these names to the package that has
-- the built-in types. GHC gives the function type the name @->@ of
-- @GHC.Types@. A splice result changes that name to @ArrowT@.
builtinTypeName :: Type -> Maybe Expr
builtinTypeName ty =
  case ty of
    TTuple Boxed Unpromoted [] -> Just (arity 0)
    TBuiltinCon (BuiltinTuple Boxed size) Unpromoted -> Just (arity (toInteger size))
    TList Unpromoted [] -> Just list
    TBuiltinCon BuiltinList Unpromoted -> Just list
    TBuiltinCon BuiltinArrow Unpromoted -> Just (call "mkNameG_tc" (map stringLiteral ["ghc-prim", "GHC.Types", "->"]))
    _ -> Nothing
  where
    arity size = call "tupleTypeName" [integer size]
    list = call "mkNameG_tc" (map stringLiteral ["ghc-prim", "GHC.Types", "[]"])

-- | The Template Haskell name of a built-in type constructor of a resolved
-- type, as 'builtinTypeName' gives it.
resolvedBuiltinTypeName :: R.Type -> Maybe Expr
resolvedBuiltinTypeName ty =
  case ty of
    R.TTuple _ Boxed Unpromoted [] -> builtinTypeName (TTuple Boxed Unpromoted [])
    R.TBuiltinCon builtin Unpromoted -> builtinTypeName (TBuiltinCon builtin Unpromoted)
    R.TList _ Unpromoted [] -> builtinTypeName (TList Unpromoted [])
    _ -> Nothing

-- | The Template Haskell name of a built-in data constructor of a
-- pattern, as 'builtinDataName' gives it.
builtinConstructorName :: BuiltinCon -> Maybe Expr
builtinConstructorName builtin =
  case builtin of
    BuiltinTuple Boxed size | size /= 1 -> Just (call "tupleDataName" [integer (toInteger size)])
    BuiltinList -> Just (call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", "[]"]))
    BuiltinCons -> Just (call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", ":"]))
    _ -> Nothing

-- | The Template Haskell name of a top-level term.
globalName :: Name -> GlobalName -> Expr
globalName name = globalNameOfType (nameType name)

-- | The Template Haskell name of a top-level term of a resolved name.
resolvedGlobalName :: R.Name -> GlobalName -> Expr
resolvedGlobalName name = globalNameOfType (R.nameType name)

globalNameOfType :: NameType -> GlobalName -> Expr
globalNameOfType nameType' global =
  call (if isConstructorType nameType' then "mkNameG_d" else "mkNameG_v") (globalNameParts global)

-- | The package, the module, and the text of a top-level name, as the
-- arguments of the functions that make a bound Template Haskell name.
globalNameParts :: GlobalName -> [Expr]
globalNameParts global =
  map stringLiteral [packageIdText (globalNamePackage global), globalNameModule global, globalNameText global]

-- | Whether a name is a variable with no qualifier in the set of names. A
-- binder around a splice can bind such a variable.
isDynamicName :: Set Text -> Name -> Bool
isDynamicName dynamic name =
  isNothing (nameQualifier name) && not (isConstructorType (nameType name)) && nameText name `Set.member` dynamic

-- | Whether a resolved name is a variable with no qualifier in the set of
-- names, as 'isDynamicName' tells for a parsed name.
isDynamicResolvedName :: Set Text -> R.Name -> Bool
isDynamicResolvedName dynamic name =
  isNothing (R.nameQualifier name) && not (isConstructorType (R.nameType name)) && R.nameText name `Set.member` dynamic

-- | The Template Haskell name of a variable that the quote binds.
dynamicName :: Text -> Expr
dynamicName text = call "mkName" [stringLiteral text]
