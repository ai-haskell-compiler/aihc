{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The warnings that the resolver finds after it resolves a module.
--
-- The resolver gives these warnings:
--
-- * @-Wunused-top-binds@, @-Wunused-local-binds@ and
--   @-Wunused-pattern-binds@: the parts of @-Wunused-binds@.
-- * @-Wunused-imports@.
-- * @-Wduplicate-exports@.
--
-- The resolver monad finds the @-Wname-shadowing@ warnings, because they
-- need the scope at each binder.
module Aihc.Resolve.Warning
  ( WarningInput (..),
    moduleWarnings,
  )
where

import Aihc.Parser.Syntax
  ( ExportSpec (..),
    IEBundledMember (..),
    ImportDecl (..),
    ImportItem (..),
    ImportSpec (..),
    Name (..),
    SourceSpan,
    pattern SourceSpan,
  )
import Aihc.Resolve.Scope
import Aihc.Resolve.Span (peelExportSpecSpan, peelImportItemSpan)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse (Walkable, collectResolutions)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.Char (isAlpha)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | What the warnings of one module need.
data WarningInput = WarningInput
  { warningInputPackage :: Package,
    -- | The exports that the module can see. The imports name them.
    warningInputExports :: ModuleExports,
    warningInputImports :: [ImportDecl],
    -- | Whether the module has a @module M where@ head.
    warningInputHasHead :: Bool,
    -- | The resolved items of the export list, if the module has one.
    warningInputExportList :: Maybe [ResolvedExport],
    warningInputModule :: R.Module,
    -- | The declarations of each @let@ and @where@ group.
    warningInputLocalGroups :: [[R.Decl]],
    -- | The warnings that the resolver monad found.
    warningInputShadowing :: [ResolveWarning],
    -- | The entities that the Template Haskell splices of the module use.
    -- The compiler expanded the splices, thus the module does not have
    -- these uses.
    warningInputSpliceUses :: Set.Set Entity
  }

-- | All the warnings of a module, in source order.
moduleWarnings :: WarningInput -> [ResolveWarning]
moduleWarnings input =
  sortOn
    (fmap spanKey . resolveWarningSpan)
    ( warningInputShadowing input
        <> topLevelWarnings
        <> concatMap (unusedBindingWarnings "unused-local-binds" total Set.empty) (warningInputLocalGroups input)
        <> unusedImportWarnings input used
        <> duplicateExportWarnings (warningInputExportList input)
    )
  where
    modu = warningInputModule input
    total = occurrences (R.moduleDecls modu) <> occurrences (R.moduleHead modu)
    exported =
      Set.fromList
        [ entity
        | resolvedExport <- concat (warningInputExportList input),
          let scope = resolvedExportScope resolvedExport,
          entity <- Map.elems (exportedTerms scope) <> Map.elems (exportedTypes scope)
        ]
    used = Set.unions [MonoidMap.nonNullKeys total, exported, warningInputSpliceUses input]
    topLevelDecls = filter isTopLevelGroupDecl (R.moduleDecls modu)
    topLevelWarnings
      -- A module head without an export list exports each top-level
      -- binding. Thus no binding is unused.
      | warningInputHasHead input && isNothing (warningInputExportList input) =
          concatMap (unusedPatternBindWarnings "unused-pattern-binds") topLevelDecls
      | otherwise = unusedBindingWarnings "unused-top-binds" total roots topLevelDecls
    -- A module without a head is @module Main (main) where@. A binding
    -- that a splice uses is also a root: the splice ran, thus the use
    -- counts, as in GHC.
    roots
      | warningInputHasHead input = exported `Set.union` warningInputSpliceUses input
      | otherwise = Set.fromList [entity | decl <- topLevelDecls, Binder entity "main" _ <- declBinders decl] `Set.union` warningInputSpliceUses input

-- | The start of a span, to sort the warnings.
spanKey :: SourceSpan -> (Text, Int, Int)
spanKey (SourceSpan name startLine startCol _ _ _ _) = (T.pack (show name), startLine, startCol)

-- | The number of uses of each entity in a piece of syntax. The binder of
-- a declaration is one of them.
occurrences :: (Walkable a) => a -> MonoidMap Entity (Sum Int)
occurrences = occurrencesOf (const True)

-- | The number of uses of each entity that the function accepts.
occurrencesOf :: (Walkable a) => (Entity -> Bool) -> a -> MonoidMap Entity (Sum Int)
occurrencesOf accepts =
  MonoidMap.fromList . map (\entity -> (entity, 1)) . collectResolutions target
  where
    target result =
      case result of
        ResolutionOk resolved
          | accepts (resolutionTarget resolved) -> Just (resolutionTarget resolved)
        _ -> Nothing

-- | Whether a top-level declaration is a part of the binding group. A use
-- of a binding in a declaration of the group counts only when that
-- declaration is used. A use in another declaration, such as an instance,
-- always counts.
isTopLevelGroupDecl :: R.Decl -> Bool
isTopLevelGroupDecl decl =
  case peelDecl decl of
    R.DeclValue _ -> True
    R.DeclTypeSig {} -> True
    R.DeclFixity {} -> True
    R.DeclPragma {} -> True
    _ -> False

peelDecl :: R.Decl -> R.Decl
peelDecl decl =
  case decl of
    R.DeclSourceSpan _ inner -> peelDecl inner
    R.DeclError _ inner -> peelDecl inner
    _ -> decl

declSpan :: R.Decl -> Maybe SourceSpan
declSpan decl =
  case decl of
    R.DeclSourceSpan sourceSpan inner -> knownSourceSpan sourceSpan <|> declSpan inner
    R.DeclError _ inner -> declSpan inner
    _ -> Nothing

-- | A variable that a binding declares: its entity, its name, and its span.
data Binder = Binder !Entity !Text !(Maybe SourceSpan)

-- | The variables that a binding declaration declares. A variable of a
-- record pun is not here: a record wildcard makes puns, and GHC does not
-- give a warning for the variables of a wildcard.
declBinders :: R.Decl -> [Binder]
declBinders decl =
  case peelDecl decl of
    R.DeclValue (R.FunctionBind name _) -> mapMaybe binderOf [name]
    R.DeclValue (R.PatternBind _ pat _) -> mapMaybe binderOf (patternVariables False pat)
    _ -> []

binderOf :: R.UnqualifiedName -> Maybe Binder
binderOf name =
  case R.unqualifiedNameResolution name of
    Just (ResolutionOk resolved)
      -- A Template Haskell splice makes a name with an exact name or a
      -- unique. The user did not write such a binding.
      | Nothing <- R.unqualifiedNameExact name,
        not (T.isInfixOf "#u" text) ->
          Just (Binder (resolutionTarget resolved) text (resolutionSpan resolved <|> knownSourceSpan (R.unqualifiedNameSourceSpan name)))
    _ -> Nothing
  where
    text = R.unqualifiedNameText name

-- | The variables of a pattern. With 'True', the variables of record puns
-- are also in the list.
patternVariables :: Bool -> R.Pattern -> [R.UnqualifiedName]
patternVariables withPuns = go
  where
    go pat =
      case pat of
        R.PSourceSpan _ inner -> go inner
        R.PVar name -> [name]
        R.PTuple _ pats -> concatMap go pats
        R.PUnboxedSum _ _ inner -> go inner
        R.PList _ pats -> concatMap go pats
        R.PCon _ _ pats -> concatMap go pats
        R.PBuiltinCon _ _ pats -> concatMap go pats
        R.PInfix left _ right -> go left <> go right
        R.PView _ inner -> go inner
        R.PAs name inner -> name : go inner
        R.PStrict inner -> go inner
        R.PIrrefutable inner -> go inner
        R.PNPlusK _ name _ -> [name]
        R.PParen inner -> go inner
        R.PRecord _ fields _ ->
          concat [go (R.recordFieldValue field) | field <- fields, withPuns || not (R.recordFieldPun field)]
        R.PTypeSig inner _ -> go inner
        _ -> []

-- | Whether a pattern is a bang pattern, under parentheses and spans.
isBangPattern :: R.Pattern -> Bool
isBangPattern pat =
  case pat of
    R.PSourceSpan _ inner -> isBangPattern inner
    R.PParen inner -> isBangPattern inner
    R.PStrict _ -> True
    _ -> False

-- | The warnings of one binding group: each binder that nothing uses, and
-- each pattern binding without variables.
--
-- A binder is used when a declaration outside the group uses it, or when
-- it is a root. A binder is also used when a declaration of a used binder
-- uses it. Thus two bindings that only use each other are both unused, as
-- in GHC.
--
-- Each equation of a function is one declaration with the same binder. The
-- uses of all equations are the uses of the binder, and the binder gets at
-- most one warning, at its first equation.
unusedBindingWarnings :: Text -> MonoidMap Entity (Sum Int) -> Set.Set Entity -> [R.Decl] -> [ResolveWarning]
unusedBindingWarnings flag total roots decls =
  [ ResolveWarning flag sourceSpan ("Defined but not used: `" <> name <> "`")
  | Binder entity name sourceSpan <- binders,
    not (Set.member entity live),
    not (T.isPrefixOf "_" name)
  ]
    <> concatMap (unusedPatternBindWarnings "unused-pattern-binds") decls
  where
    -- The search reads only the uses of the binders of the group. A
    -- declaration has many other names, and a nested group is a part of
    -- each group around it. Thus the walk leaves out the other names.
    infos = [(declared, occurrencesOf (`Set.member` groupEntities) decl) | (declared, decl) <- declaredBinders]
    declaredBinders = [(declBinders decl, decl) | decl <- decls]
    groupEntities = Set.fromList [entity | Binder entity _ _ <- binders]
    binders = firstBinders Set.empty (concatMap fst declaredBinders)
    firstBinders _ [] = []
    firstBinders seen (binder@(Binder entity _ _) : rest)
      | Set.member entity seen = firstBinders seen rest
      | otherwise = binder : firstBinders (Set.insert entity seen) rest
    groupUses = mconcat (map snd infos)
    ownerUses = Map.fromListWith (<>) [(entity, uses) | (declared, uses) <- infos, Binder entity _ _ <- declared]
    external entity =
      Set.member entity roots
        || MonoidMap.get entity total > MonoidMap.get entity groupUses
    live = grow Set.empty [entity | Binder entity _ _ <- binders, external entity]
    grow seen [] = seen
    grow seen (entity : rest)
      | Set.member entity seen = grow seen rest
      | otherwise =
          case Map.lookup entity ownerUses of
            Just uses -> grow (Set.insert entity seen) (map fst (MonoidMap.toList uses) <> rest)
            Nothing -> grow seen rest

-- | A @-Wunused-pattern-binds@ warning for a pattern binding that binds no
-- variable, such as @_ = e@. A bang pattern forces its value, thus it gets
-- no warning.
unusedPatternBindWarnings :: Text -> R.Decl -> [ResolveWarning]
unusedPatternBindWarnings flag decl =
  case peelDecl decl of
    R.DeclValue (R.PatternBind _ pat _)
      | null (patternVariables True pat),
        not (isBangPattern pat) ->
          [ResolveWarning flag (declSpan decl) "This pattern-binding binds no variables."]
    _ -> []

-- | The @-Wunused-imports@ warnings. An import is used when the module uses
-- an entity that the import gives, or exports one. An item of an import
-- list is used in the same way. When no item of a list is used, the
-- warning is for the full import.
--
-- An import with an empty list, such as @import M ()@, only gives
-- instances, and it gets no warning. An entity that two imports give
-- makes both imports used. Thus the warning is only for an import that
-- gives no entity that the module uses.
--
-- An import with no source span gets no warning. The compiler added it,
-- for example for the Template Haskell quotes, and the user cannot remove
-- it.
unusedImportWarnings :: WarningInput -> Set.Set Entity -> [ResolveWarning]
unusedImportWarnings input used =
  concatMap check (filter (isJust . knownSourceSpan . importDeclSourceSpan) (warningInputImports input))
  where
    check importDecl =
      case importMatches (warningInputPackage input) (warningInputExports input) importDecl of
        [ImportMatch {importMatchScope = Just scope}] ->
          case importDeclSpec importDecl of
            Just ImportSpec {importSpecHiding = False, importSpecItems = []} -> []
            Just spec@ImportSpec {importSpecHiding = False, importSpecItems = items} ->
              let unusedItems = [item | item <- items, not (gives (Just spec {importSpecItems = [item]}) scope)]
               in if length unusedItems == length items
                    then [wholeImport importDecl]
                    else map (itemWarning importDecl) unusedItems
            spec
              | gives spec scope -> []
              | otherwise -> [wholeImport importDecl]
        _ -> []
    gives spec scope =
      let imported = filterImportSpec spec scope
       in any (`Set.member` used) (Map.elems (scopeTerms imported) <> Map.elems (scopeTypes imported))
    wholeImport importDecl =
      ResolveWarning
        "unused-imports"
        (knownSourceSpan (importDeclSourceSpan importDecl))
        ("The import of `" <> importDeclModule importDecl <> "` is redundant.")
    itemWarning importDecl item =
      ResolveWarning
        "unused-imports"
        (peelImportItemSpan item <|> knownSourceSpan (importDeclSourceSpan importDecl))
        ("The import of `" <> importItemText item <> "` from module `" <> importDeclModule importDecl <> "` is redundant.")

importItemText :: ImportItem -> Text
importItemText item =
  case item of
    ImportSourceSpan _ inner -> importItemText inner
    ImportItemVar _ name -> unqualifiedText name
    ImportItemAbs _ name -> unqualifiedText name
    ImportItemAll _ name -> unqualifiedText name <> "(..)"
    ImportItemWith _ name members -> unqualifiedText name <> "(" <> T.intercalate ", " (map memberText members) <> ")"
    ImportItemAllWith _ name _ _ -> unqualifiedText name <> "(..)"
  where
    unqualifiedText name = operatorText (unqualifiedNameOccurrence name)

-- | The @-Wduplicate-exports@ warnings: an entity that two items of the
-- export list export. As in GHC, two items can export one entity without a
-- warning in one case: neither item names the entity alone, and one item
-- does not name it explicitly. For example, two @module@ items that export
-- one entity get no warning.
duplicateExportWarnings :: Maybe [ResolvedExport] -> [ResolveWarning]
duplicateExportWarnings Nothing = []
duplicateExportWarnings (Just resolvedExports) =
  [ ResolveWarning
      "duplicate-exports"
      (peelExportSpecSpan later)
      ("`" <> name <> "` is exported by `" <> exportText first <> "` and `" <> exportText later <> "`.")
  | (EntityGlobal global, first : others) <- Map.toList byEntity,
    let name = operatorText (globalNameText global),
    later <- others,
    not (duplicateAllowed name first later)
  ]
  where
    byEntity =
      Map.map
        reverse
        ( Map.fromListWith
            (<>)
            [ (entity, [resolvedExportSpec resolvedExport])
            | resolvedExport <- resolvedExports,
              let scope = resolvedExportScope resolvedExport,
              entity <- Set.toList (Set.fromList (Map.elems (exportedTerms scope) <> Map.elems (exportedTypes scope)))
            ]
        )

-- | Whether two export items can both export the entity with the name.
duplicateAllowed :: Text -> ExportSpec -> ExportSpec -> Bool
duplicateAllowed name first later =
  not (single first || single later || (explicit first && explicit later))
  where
    single spec =
      case peelExport spec of
        ExportVar {} -> True
        ExportAbs {} -> True
        _ -> False
    explicit spec =
      case peelExport spec of
        ExportModule {} -> False
        ExportAll _ _ itemName -> operatorText (nameText itemName) == name
        _ -> True

peelExport :: ExportSpec -> ExportSpec
peelExport spec =
  case spec of
    ExportSourceSpan _ inner -> peelExport inner
    _ -> spec

exportText :: ExportSpec -> Text
exportText spec =
  case peelExport spec of
    ExportModule _ moduleName -> "module " <> moduleName
    ExportVar _ _ name -> qualifiedText name
    ExportAbs _ _ name -> qualifiedText name
    ExportAll _ _ name -> qualifiedText name <> "(..)"
    ExportWith _ _ name members -> qualifiedText name <> "(" <> T.intercalate ", " (map memberText members) <> ")"
    ExportWithAll _ _ name _ _ -> qualifiedText name <> "(..)"
    ExportSourceSpan _ inner -> exportText inner
  where
    qualifiedText name = maybe "" (<> ".") (nameQualifier name) <> operatorText (nameOccurrence name)

memberText :: IEBundledMember -> Text
memberText member = operatorText (nameOccurrence (ieBundledMemberName member))

-- | Put an operator name in parentheses, as an import or export item has it.
operatorText :: Text -> Text
operatorText text =
  case T.uncons text of
    Just (first, _)
      | not (isAlpha first || first == '_') -> "(" <> text <> ")"
    _ -> text
