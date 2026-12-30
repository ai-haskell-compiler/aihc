-- | Merge the System FC programs of many modules into one program.
module Aihc.Fc.Merge
  ( mergePrograms,
  )
where

import Aihc.Fc.Imports (emptyImports, mergeImports, selectImports)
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
    merged = foldr (mergeImports . programImports) emptyImports programs
    -- The binders stay complete.
    imports = (selectImports (`Map.withoutKeys` declared) (MonoidMap.nullifyKeysIn declared) merged) {importBinders = importBinders merged}
