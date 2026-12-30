-- | Merge the System FC programs of many modules into one program.
module Aihc.Fc.Merge
  ( mergePrograms,
  )
where

import Aihc.Fc.Syntax
import Aihc.Fc.Views (declaredNames)
import Data.Map.Strict qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set

-- | One program that holds the declarations of every given program.
--
-- A name carries its full origin, so the declarations do not change. The
-- merged program imports
-- only the facts that none of its declarations supplies.
mergePrograms :: [Program] -> Program
mergePrograms programs =
  Program
    { programImports = imports,
      programDecls = decls,
      programLocations = Map.unions (map programLocations programs)
    }
  where
    decls = concatMap programDecls programs
    declared = Set.fromList (concatMap declaredNames decls)
    notDeclared = Map.filterWithKey (\name _ -> name `Set.notMember` declared)
    imports =
      Imports
        { importConRepresentations = notDeclared (Map.unions (map (importConRepresentations . programImports) programs)),
          importConStrictFields = MonoidMap.nullifyKeysIn declared (foldMap (importConStrictFields . programImports) programs),
          importDataCons = notDeclared (Map.unions (map (importDataCons . programImports) programs)),
          importHeaders = notDeclared (Map.unions (map (importHeaders . programImports) programs)),
          importSynonyms = notDeclared (Map.unions (map (importSynonyms . programImports) programs)),
          importAxioms = notDeclared (Map.unions (map (importAxioms . programImports) programs)),
          importBinders = Map.unions (map (importBinders . programImports) programs),
          importStrictParameters = notDeclared (Map.unions (map (importStrictParameters . programImports) programs)),
          importFamilies = notDeclared (Map.unions (map (importFamilies . programImports) programs))
        }

