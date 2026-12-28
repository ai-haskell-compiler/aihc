-- | Drop the declarations of a System FC program that nothing reaches.
module Aihc.Fc.Prune
  ( pruneProgram,
    dropRules,
    foreignExportNames,
  )
where

import Aihc.Fc.Imports (axiomReferences, declReferences, typeReferences)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (typeHead)
import Data.Map.Lazy (Map)
import Data.Map.Lazy qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | Keep the declarations that one of the roots reaches, and drop the rest.
-- A root that the program does not declare has no effect.
--
-- Reachability is over every declared name, not only the names of values.
-- A type declaration carries one name for the type and one for each of its
-- constructors, and the two are reached apart: a value whose type mentions
-- @Maybe@ needs the header of @Maybe@, because that is where the kind that
-- decides the runtime representation lives, and needs no constructor of it.
-- A constructor is reached only where an expression builds it or a case
-- alternative matches it, so a type whose constructors nothing names keeps
-- its header alone and its constructor info tables go away.
--
-- Two references are not written in the program and hold all the same:
-- a constructor keeps the type it belongs to, and a type family keeps every
-- equation of the family, because 'Aihc.Fc.TypeOf.reduceType' finds an
-- equation by matching the head of its left side and never by name.
--
-- A constructor also keeps the constructor before it. The position of a
-- constructor in its type is its index for @dataToTag#@, and a pass can
-- fold that index to a literal before the prune. If the prune removed a
-- constructor before a kept one, the index of the kept constructor would
-- change, and a folded literal would then name a different constructor.
-- A constructor after the last kept constructor can go, because the
-- indices before it do not change.
--
-- The imports are pruned the same way. An import is kept only when a kept
-- declaration or a kept import reaches it, and a kept import keeps each
-- declaration that its type mentions. An import that only a dropped
-- declaration used goes with that declaration, so the lint finds no unused
-- import in the result.
pruneProgram :: [Name] -> Program -> Program
pruneProgram roots program =
  program
    { programImports = pruneImportEntries reaches imports,
      programDecls = concatMap keep (programDecls program)
    }
  where
    decls = programDecls program
    imports = programImports program
    reachable = close Set.empty roots
    keep decl =
      case decl of
        DeclType declaration ->
          let constructors = filter (reaches . conName) (typeCons declaration)
           in [ DeclType declaration {typeCons = constructors}
              | reaches (typeName declaration) || not (null constructors)
              ]
        DeclSynonym declaration -> [decl | reaches (synName declaration)]
        DeclAxiom declaration -> [decl | reaches (axiomName declaration)]
        DeclVal declaration -> [decl | reaches (valName declaration)]
        -- A rule stays while the head of its left-hand side does.
        DeclRule declaration -> [decl | Just headName <- [ruleHead declaration], reaches headName]
    reaches name = Set.member name reachable
    close :: Set Name -> [Name] -> Set Name
    close visited pending =
      case pending of
        [] -> visited
        name : rest
          | Set.member name visited -> close visited rest
          | otherwise ->
              let references =
                    Map.findWithDefault Set.empty name declaredReferences
                      <> Map.findWithDefault Set.empty name familyEquations
               in close (Set.insert name visited) (Set.toList references <> rest)
    -- What each declared name refers to. A name carries its sort, so the
    -- name of a type never collides with the name of a value. The map is
    -- lazy: only the declarations that the walk reaches compute their
    -- references, and a whole program usually reaches a small part of the
    -- core libraries.
    declaredReferences :: Map Name (Set Name)
    declaredReferences = Map.fromListWith (<>) (concatMap declaredEntries decls <> importEntries imports)
    declaredEntries decl =
      case decl of
        DeclType declaration ->
          ( typeName declaration,
            foldMap binderReferences (typeBinders declaration)
              <> typeReferences (typeResult declaration)
          )
            : [ (conName constructor, Set.insert (typeName declaration) (typeReferences (conType constructor) <> previous))
              | (constructor, previous) <- zip (typeCons declaration) (Set.empty : map (Set.singleton . conName) (typeCons declaration))
              ]
        DeclSynonym declaration ->
          [ ( synName declaration,
              foldMap binderReferences (synBinders declaration)
                <> typeReferences (synResult declaration)
                <> typeReferences (synBody declaration)
            )
          ]
        DeclAxiom declaration -> [(axiomName declaration, axiomReferences declaration)]
        DeclVal declaration -> [(valName declaration, declReferences decl)]
        -- What a rule refers to is reached through its head, so that a
        -- kept rule keeps its right-hand side alive.
        DeclRule declaration -> [(headName, declReferences decl) | Just headName <- [ruleHead declaration]]
    -- The equations of each type family, under the name of the family.
    -- An imported equation is an equation of its family too.
    familyEquations :: Map Name (Set Name)
    familyEquations =
      Map.fromListWith
        (<>)
        [ (family, Set.singleton name)
        | (name, declaration) <- [(axiomName declaration, declaration) | DeclAxiom declaration <- decls] <> Map.toList (importAxioms imports),
          axiomRole declaration == Nominal,
          Just family <- [typeHead (axiomLeft declaration)]
        ]

-- | What each imported name refers to.
importEntries :: Imports -> [(Name, Set Name)]
importEntries imports =
  [(name, typeReferences ty) | (name, ty) <- Map.toList (importHeaders imports)]
    <> [(name, typeReferences ty) | (name, ty) <- Map.toList (importSynonyms imports)]
    <> [(name, axiomReferences declaration) | (name, declaration) <- Map.toList (importAxioms imports)]
    <> [(name, typeReferences ty) | (name, ty) <- Map.toList (importBinders imports)]

-- | Keep the imports whose names are reachable.
pruneImportEntries :: (Name -> Bool) -> Imports -> Imports
pruneImportEntries reaches imports =
  Imports
    { importHeaders = kept (importHeaders imports),
      importSynonyms = kept (importSynonyms imports),
      importAxioms = kept (importAxioms imports),
      importBinders = kept (importBinders imports),
      importConRepresentations = kept (importConRepresentations imports),
      importConStrictFields = MonoidMap.filterKeys reaches (importConStrictFields imports),
      importDataCons = kept (importDataCons imports),
      importStrictParameters = kept (importStrictParameters imports),
      importFamilies = kept (importFamilies imports)
    }
  where
    kept :: Map Name a -> Map Name a
    kept = Map.filterWithKey (\name _ -> reaches name)

-- | Remove every rewrite rule from a program.
--
-- Use this function only on a whole program after its last pass. Then no
-- pass can fire a rule, but each rule that stays keeps the values of its
-- right-hand side, and 'pruneProgram' cannot remove them. A module must
-- keep its rules, because the modules that import it can fire them.
dropRules :: Program -> Program
dropRules program = program {programDecls = filter (not . isRule) (programDecls program)}
  where
    isRule decl =
      case decl of
        DeclRule {} -> True
        _ -> False

binderReferences :: Binder -> Set Name
binderReferences = typeReferences . binderType

-- | The top-level value at the head of a rule's left-hand side.
ruleHead :: RuleDecl -> Maybe Name
ruleHead declaration = go (ruleLhs declaration)
  where
    go expr =
      case expr of
        ExVar name | OriginTop {} <- nameOrigin name -> Just name
        ExApp function _ -> go function
        ExTyApp function _ -> go function
        ExCast inner _ -> go inner
        ExPack _ _ inner -> go inner
        _ -> Nothing

-- | The values of the foreign exports of a program. C code calls them, so a
-- whole program keeps them as it keeps its entry.
foreignExportNames :: Program -> [Name]
foreignExportNames program =
  [ valName declaration
  | DeclVal declaration <- programDecls program,
    ExForeignCall call _ _ <- [valBody declaration],
    CCall specification <- [foreignCallConvention call],
    ccallTarget specification == CCallExport
  ]
