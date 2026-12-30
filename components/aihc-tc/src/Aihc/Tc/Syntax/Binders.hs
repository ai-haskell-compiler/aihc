{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The names that the declarations, patterns, and statements of the tree
-- of "Aihc.Tc.Syntax" bind.
module Aihc.Tc.Syntax.Binders
  ( -- * Patterns and statements
    patternBinderName,
    patternBinderNames,
    recStmtBinderNames,
    compStmtBinderNames,

    -- * Data constructors
    DataConIdentity (..),
    dataConIdentities,
    dataConIdentityName,
    dataConSourceFields,

    -- * Binding names
    binderBindingName,
    renderBinderName,
    originTermKey,
    resolvedModuleOrigin,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Annotations (TcModuleIdentity (..))
import Aihc.Tc.Syntax
import Aihc.Tc.Types (Entity (..), TyCon (..))
import Aihc.Tc.Wiring (BuiltinDataCon (..), TcWiring, builtinDataCon)
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | The binder of a pattern that is only a variable. The variable can have
-- parentheses and annotations. A tuple or a constructor pattern gives
-- 'Nothing'.
patternBinderName :: Pattern -> Maybe UnqualifiedName
patternBinderName (PVar n) = Just n
patternBinderName (PParen inner) = patternBinderName inner
patternBinderName (PSourceSpan _ inner) = patternBinderName inner
patternBinderName (PTc _ inner) = patternBinderName inner
patternBinderName _ = Nothing

-- | The variables that a pattern binds, in source order. Every pattern form
-- that can hold a sub-pattern is walked, so a tuple, list, record, view,
-- or signature pattern in a binding position lists the same binders as a
-- constructor pattern.
patternBinderNames :: Pattern -> [UnqualifiedName]
patternBinderNames pat =
  case pat of
    PSourceSpan _ inner -> patternBinderNames inner
    PTc _ inner -> patternBinderNames inner
    PVar name -> [name]
    PTypeBinder _ -> []
    PTypeSyntax _ _ -> []
    PWildcard -> []
    PLit _ _ -> []
    PQuasiQuote _ _ -> []
    PTuple _ items -> concatMap patternBinderNames items
    PUnboxedSum _ _ inner -> patternBinderNames inner
    PList _ items -> concatMap patternBinderNames items
    PCon _ _ pats -> concatMap patternBinderNames pats
    PBuiltinCon _ _ pats -> concatMap patternBinderNames pats
    PInfix lhs _ rhs -> patternBinderNames lhs <> patternBinderNames rhs
    PView _ inner -> patternBinderNames inner
    PAs name inner -> name : patternBinderNames inner
    PStrict inner -> patternBinderNames inner
    PIrrefutable inner -> patternBinderNames inner
    PNegLit _ _ -> []
    PNPlusK _ name _ -> [name]
    PParen inner -> patternBinderNames inner
    PRecord _ fields _ -> concatMap (patternBinderNames . recordFieldValue) fields
    PTypeSig inner _ -> patternBinderNames inner
    PSplice _ -> []
    -- The alternatives of an or-pattern must not bind a term variable.
    POr _ -> []

-- | The variables that the statements of a recursive @do@ group bind, in
-- source order and without repeats. The knot of the group is a tuple of
-- these variables. The type checker and the desugarer both use this order.
recStmtBinderNames :: [DoStmt body] -> [UnqualifiedName]
recStmtBinderNames =
  List.nubBy (\left right -> unqualifiedNameText left == unqualifiedNameText right) . concatMap stmtBinders
  where
    stmtBinders stmt =
      case stmt of
        DoSourceSpan _ inner -> stmtBinders inner
        DoRecKnot _ inner -> stmtBinders inner
        DoBind _ pat _ -> patternBinderNames pat
        DoLetDecls decls -> concatMap declBinders decls
        DoExpr _ _ -> []
        DoRecStmt _ _ stmts -> concatMap stmtBinders stmts
    declBinders decl =
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind name _) -> [name]
        DeclValue (PatternBind _ pat _) -> patternBinderNames pat
        _ -> []

-- | The variables that the statements of one branch of a parallel list
-- comprehension bind, in source order and without repeats. The branch
-- gives a list of tuples of these variables. The type checker and the
-- desugarer both use this order.
compStmtBinderNames :: [CompStmt] -> [UnqualifiedName]
compStmtBinderNames =
  List.nubBy (\left right -> unqualifiedNameText left == unqualifiedNameText right) . concatMap stmtBinders
  where
    stmtBinders stmt =
      case stmt of
        CompSourceSpan _ inner -> stmtBinders inner
        CompGen _ pat _ -> patternBinderNames pat
        CompLetDecls _ decls -> concatMap declBinders decls
        _ -> []
    declBinders decl =
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind name _) -> [name]
        DeclValue (PatternBind _ pat _) -> patternBinderNames pat
        _ -> []

-- | One data constructor that a declaration binds: a constructor the
-- source names, or a built-in form such as @(,)@, @(# | _ #)@ or @[]@,
-- which names nothing and whose identity the wiring supplies.
data DataConIdentity
  = DeclaredDataCon UnqualifiedName
  | BuiltinDataConIdentity BuiltinDataCon

dataConIdentities :: DataConDecl -> [DataConIdentity]
dataConIdentities dataConDecl =
  case dataConDecl of
    DataConSourceSpan _ inner -> dataConIdentities inner
    PrefixCon _ _ _ name _ -> [DeclaredDataCon name]
    InfixCon _ _ _ _ name _ -> [DeclaredDataCon name]
    RecordCon _ _ _ name _ -> [DeclaredDataCon name]
    GadtCon _ _ _ names _ -> map DeclaredDataCon names
    TupleCon _ _ _ flavor fields -> [BuiltinDataConIdentity (BuiltinTupleCon flavor (length fields))]
    UnboxedSumCon _ _ _ alternative arity _ -> [BuiltinDataConIdentity (BuiltinUnboxedSumCon alternative arity)]
    ListCon {} -> [BuiltinDataConIdentity BuiltinNilCon]

-- | The name a constructor has in the term environment. A declared
-- constructor is named by its source. A built-in one is named by the
-- identity the wiring gives it, which is the name every use of the form
-- looks up.
dataConIdentityName :: TcWiring -> DataConIdentity -> Text
dataConIdentityName wiring identity =
  case identity of
    DeclaredDataCon name -> unqualifiedNameText name
    BuiltinDataConIdentity builtin -> tyConName (builtinDataCon wiring builtin)

-- | The fields of the constructors that one declaration makes, each with its
-- label.
dataConSourceFields :: DataConDecl -> [(Maybe Text, BangType)]
dataConSourceFields declaration =
  case declaration of
    DataConSourceSpan _ inner -> dataConSourceFields inner
    PrefixCon _ _ _ _ fields -> map (Nothing,) fields
    InfixCon _ _ _ left _ right -> map (Nothing,) [left, right]
    RecordCon _ _ _ _ fields -> recordSourceFields fields
    TupleCon _ _ _ _ fields -> map (Nothing,) fields
    UnboxedSumCon _ _ _ _ _ field -> [(Nothing, field)]
    ListCon {} -> []
    GadtCon _ _ _ _ body ->
      case body of
        GadtPrefixBody fields _ -> map ((Nothing,) . fst) fields
        GadtRecordBody fields _ -> recordSourceFields fields

recordSourceFields :: [FieldDecl] -> [(Maybe Text, BangType)]
recordSourceFields = concatMap $ \field ->
  [(Just (unqualifiedNameText label), fieldType field) | label <- fieldNames field]

binderBindingName :: UnqualifiedName -> (Text, Text)
binderBindingName name =
  (unqualifiedNameText name, renderBinderName name)

-- | Render an unqualified name for display.
-- Operators (NameVarSym, NameConSym) are wrapped in parentheses.
renderBinderName :: UnqualifiedName -> Text
renderBinderName uname =
  case unqualifiedNameType uname of
    NameVarSym -> "(" <> unqualifiedNameText uname <> ")"
    NameConSym -> "(" <> unqualifiedNameText uname <> ")"
    _ -> unqualifiedNameText uname

-- | The key a binding of this module gets. The module a binding is
-- recovered from is the module that declares it, so its origin is the
-- identity every consumer indexes it by.
originTermKey :: (Text, Text) -> Text -> Entity
originTermKey (package, moduleName') = GlobalTerm (PackageId package) moduleName'

-- | The package and the name of a checked module.
resolvedModuleOrigin :: Module -> (Text, Text)
resolvedModuleOrigin resolvedModule =
  case moduleIdentity resolvedModule of
    Just (TcModuleIdentity packageId moduleName') -> (packageIdText packageId, moduleName')
    Nothing -> ("", fromMaybe "Main" (moduleName resolvedModule))
