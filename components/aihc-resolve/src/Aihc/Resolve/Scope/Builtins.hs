{-# LANGUAGE OverloadedStrings #-}

-- | The names that the compiler knows, and the syntax that is in scope
-- with no import.
module Aihc.Resolve.Scope.Builtins
  ( Builtins (..),
    builtins,
    builtinTerm,
    builtinType,
    withSyntaxScopes,
  )
where

import Aihc.Resolve.Scope.Member (firstEntry)
import Aihc.Resolve.Scope.ModuleExports (ModuleExports (..), lookupImportedModule)
import Aihc.Resolve.Scope.Names (OperatorFixity (..), Scope (..), builtinTypes)
import Aihc.Resolve.Types
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The names that every module sees without an import: the terms that
-- desugared syntax applies, such as @fromInteger@, the types of primitive
-- literals, the list constructor @:@ and the equality type @~@.
--
-- The builtins keep the scope of each module, in order of priority. A unit
-- uses only some names of them, and a union of the scopes copies all the
-- names for each unit. The other fields keep the results for the names that
-- the syntax uses most.
data Builtins = Builtins
  { builtinScopes :: [Scope],
    -- | The resolution of each name in 'builtinSyntaxTermNames'.
    builtinSyntaxTerms :: LazyMap.Map Text Resolution,
    -- | The resolution of the type @Integer@.
    builtinIntegerType :: Resolution,
    -- | The names that the syntax adds to the scope of each module.
    builtinImplicitSyntax :: ImplicitSyntax
  }

-- | The builtins that some modules export, read as the given package
-- sees them. A module that is not visible, or that more than one package
-- defines, adds nothing.
builtins :: Package -> ModuleExports -> [Text] -> Builtins
builtins currentPackage visibleExports names = found
  where
    scopes = [lookupImportedModule currentPackage Nothing name visibleExports | name <- names]
    found =
      Builtins
        { builtinScopes = scopes,
          builtinSyntaxTerms = LazyMap.fromSet (`builtinTerm` found) builtinSyntaxTermNames,
          builtinIntegerType = builtinType "Integer" found,
          builtinImplicitSyntax = implicitSyntax scopes
        }

-- | The entity of a term name of the builtins. The first module that
-- exports the name gives the entity.
builtinTerm :: Text -> Builtins -> Resolution
builtinTerm name = firstBuiltin name scopeTerms

-- | The same as 'builtinTerm', for type names.
builtinType :: Text -> Builtins -> Resolution
builtinType name = firstBuiltin name scopeTypes

firstBuiltin :: Text -> (Scope -> Map.Map Text Entity) -> Builtins -> Resolution
firstBuiltin name entries wired =
  case mapMaybe (Map.lookup name . entries) (builtinScopes wired) of
    entity : _ -> Found entity
    [] -> NotFound "unbound"

-- | The terms that the syntax applies, and the function that a missing
-- instance method calls.
builtinSyntaxTermNames :: Set Text
builtinSyntaxTermNames =
  Set.fromList
    [ "fromInteger",
      "fromRational",
      "fromString",
      "fromList",
      "fromListN",
      "toList",
      "getField",
      "fromLabel",
      "negate",
      "staticForm",
      "==",
      ">=",
      "-",
      ">>=",
      ">>",
      "return",
      "fail",
      "mfix",
      "guard",
      "fmap",
      "<*>",
      "enumFrom",
      "enumFromThen",
      "enumFromTo",
      "enumFromThenTo",
      "arr",
      ">>>",
      "first",
      "app",
      "|||",
      "loop",
      "noMethodBindingError"
    ]

-- | A top-level scope with the names that the syntax and the builtins
-- give.
withSyntaxScopes :: Builtins -> Scope -> Scope
withSyntaxScopes wired topLevel =
  topLevel
    { scopeTerms = maybe id (addName ":" . fst) consName (scopeTerms topLevel),
      scopeTypes = maybe id (addName "~" . fst) equalityName (scopeTypes topLevel) `Map.union` builtinTypes,
      scopeFixities = maybe id (addName ":") (snd =<< consName) (scopeFixities topLevel),
      scopeTypeFixities = maybe id (addName "~") (snd =<< equalityName) (scopeTypeFixities topLevel)
    }
  where
    ImplicitSyntax consName equalityName = builtinImplicitSyntax wired
    addName :: Text -> value -> Map.Map Text value -> Map.Map Text value
    addName = Map.insertWith (\_ known -> known)

-- | The names from the builtins that the syntax reaches without an
-- import, each with its fixity.
--
-- The list constructor @:@ is an ordinary infix constructor. The empty list
-- is built-in syntax and needs no scope entry. Equality syntax uses the type
-- @~@. Imported and local names shadow these names.
data ImplicitSyntax = ImplicitSyntax (Maybe (Entity, Maybe OperatorFixity)) (Maybe (Entity, Maybe OperatorFixity))

implicitSyntax :: [Scope] -> ImplicitSyntax
implicitSyntax scopes =
  ImplicitSyntax (select ":" scopeTerms scopeFixities) (select "~" scopeTypes scopeTypeFixities)
  where
    select name entities fixities = (,firstEntry fixities name scopes) <$> firstEntry entities name scopes
