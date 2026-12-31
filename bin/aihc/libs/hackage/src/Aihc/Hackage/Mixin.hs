{-# LANGUAGE OverloadedStrings #-}

-- | The @mixins@ field of a Cabal component. It selects and renames the
-- modules that the component sees of a dependency.
module Aihc.Hackage.Mixin
  ( PackageMixin,
    ComponentMixins (..),
    combineMixins,
    renderMixin,
    PackageView (..),
    applyMixins,
  )
where

import Aihc.Cabal (LibraryTarget (..), Mixin (..), ModuleRenaming (..))
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | A view of the modules of a package. More than one view of a package
-- shows the modules of each view.
type PackageMixin = (Text, ModuleRenaming)

-- | The dependencies and the mixins of a component.
data ComponentMixins = ComponentMixins
  { componentDependencies :: ![Text],
    componentMixins :: ![Mixin]
  }
  deriving (Eq, Show)

-- | The mixins of components that compile as one unit. The function gives
-- the name of the package that a dependency resolves to. A component
-- without a mixin for its dependency sees all modules of the dependency,
-- thus the unit also sees them.
--
-- A package builds all its libraries as one unit, thus a mixin of a
-- sub-library applies to the package. The modules that such a mixin selects
-- must not hide the modules of the other libraries.
combineMixins :: (Text -> Text) -> [ComponentMixins] -> [PackageMixin]
combineMixins canonical components =
  nub [(canonical package, renaming) | component <- components, (package, renaming) <- own component <> others component]
  where
    mixed = Set.fromList (concatMap mixedIn components)
    mixedIn = map (canonical . mixinPackage) . componentMixins
    own component =
      concat
        [ [(mixinPackage mixin, DefaultRenaming) | NamedLibrary _ <- [mixinLibrary mixin], ModuleRenaming _ <- [mixinProvides mixin]]
            <> [(mixinPackage mixin, mixinProvides mixin)]
        | mixin <- componentMixins component
        ]
    others component =
      [ (dependency, DefaultRenaming)
      | dependency <- componentDependencies component,
        canonical dependency `Set.member` mixed,
        canonical dependency `notElem` mixedIn component
      ]

-- | The text of a mixin in a @mixins@ field.
renderMixin :: PackageMixin -> Text
renderMixin (package, renaming) =
  case renaming of
    DefaultRenaming -> package
    HidingRenaming names -> package <> " hiding (" <> T.intercalate ", " names <> ")"
    ModuleRenaming names -> package <> " (" <> T.intercalate ", " [original <> " as " <> name | (original, name) <- names] <> ")"

-- | What a unit sees of a dependency: its modules, and the original package
-- unit and module of each reexport.
data PackageView = PackageView
  { viewPackage :: !Text,
    viewUnit :: !Text,
    viewModules :: ![Text],
    viewReexports :: !(Map Text (Text, Text))
  }
  deriving (Eq, Show)

-- | Apply mixins to the dependencies of a unit. A new name of a module is a
-- reexport. A package without a mixin does not change.
--
-- The desugared syntax uses the modules of the first argument without an
-- import. Thus a mixin does not hide them, unless a different package gives
-- a module of the same name.
applyMixins :: Set Text -> [PackageMixin] -> [PackageView] -> [PackageView]
applyMixins implicit mixins views
  | null mixins = views
  | otherwise = zipWith keepImplicit views mixed
  where
    mixed = map mix views
    given = Set.fromList (concatMap viewModules mixed)
    mix view =
      case [renaming | (package, renaming) <- mixins, package == viewPackage view] of
        [] -> view
        renamings -> select view (nub (concatMap (selected view) renamings))
    selected view renaming =
      case renaming of
        DefaultRenaming -> [(name, name) | name <- viewModules view]
        HidingRenaming hidden -> [(name, name) | name <- viewModules view, name `notElem` hidden]
        ModuleRenaming names -> [(name, original) | (original, name) <- names, original `elem` viewModules view]
    -- The view with only the given modules, each with its original.
    select view names =
      view
        { viewModules = Set.toAscList (Set.fromList (map fst names)),
          viewReexports = Map.fromList [(name, origin) | (name, original) <- names, Just origin <- [originOf view name original]]
        }
    originOf view name original =
      case Map.lookup original (viewReexports view) of
        Nothing | name /= original -> Just (viewUnit view, original)
        origin -> origin
    keepImplicit before after =
      let kept = select before [(name, name) | name <- viewModules before, name `Set.member` implicit, name `Set.notMember` given]
       in after {viewModules = viewModules after <> viewModules kept, viewReexports = viewReexports after <> viewReexports kept}
