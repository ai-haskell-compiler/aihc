-- |
-- Module      : Aihc.Cli.Warning
-- Description : Stored warnings and the warning flags
--
-- A unit of a local package writes each warning that the compiler finds to
-- a file in the build directory. The file does not depend on the warning
-- flags. Thus a change of the flags does not compile a unit again: the
-- report reads the file and applies the flags.
module Aihc.Cli.Warning
  ( Warning (..),
    WarningFile (..),
    StoredSourceImport (..),
    sourceImportWarnings,
    WarningSetting (..),
    WarningOptions (..),
    WarningAction (..),
    defaultWarningOptions,
    parseWarningSetting,
    warningAction,
    reportAction,
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborText, expectArray, getText, (<*!>))
import Aihc.Resolve (Exports, GlobalName (..), PackageId (..), ResolutionNamespace (..), SourceImport (..), SourceImportNames (..), SourceImportUse (..), SourceLocation (..), requiredBootFileFlag, sourceImportConflicts)
import Control.Monad ((<$!>))
import Data.List (foldl', stripPrefix)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | A warning of one unit, as the build directory keeps it.
data Warning = Warning
  { -- | The name of the GHC warning flag that controls the warning,
    -- without @-W@. A warning with no flag is not in a warning group.
    warningFlag :: !(Maybe Text),
    warningLocation :: !(Maybe SourceLocation),
    -- | The label of the unit, for a warning without a location.
    warningUnit :: !Text,
    warningMessage :: !Text,
    -- | The options of the @OPTIONS_GHC@ pragmas of the module that are
    -- for warnings. See 'reportAction'.
    warningModuleOptions :: ![Text]
  }
  deriving (Eq, Show)

-- | A SOURCE import of a module, as the build directory keeps it. The unit
-- of the module cannot see the real module of the import. The report
-- compares the import with the exports of the real module. Thus, a change of
-- the real module does not compile the unit again.
data StoredSourceImport = StoredSourceImport
  { -- | The label of the unit of the importer.
    storedSourceImportUnit :: !Text,
    -- | The same as 'warningModuleOptions'.
    storedSourceImportOptions :: ![Text],
    storedSourceImport :: !(SourceImport (Maybe SourceLocation))
  }
  deriving (Eq, Show)

-- | The warnings for a SOURCE import. The first argument is what the real
-- module of the import exports.
sourceImportWarnings :: Exports -> StoredSourceImport -> [Warning]
sourceImportWarnings exports stored =
  [ Warning (Just requiredBootFileFlag) at (storedSourceImportUnit stored) message (storedSourceImportOptions stored)
  | (at, message) <- sourceImportConflicts exports (storedSourceImport stored)
  ]

-- | The warnings of one unit, and the SOURCE imports that can give more
-- warnings.
data WarningFile = WarningFile ![Warning] ![StoredSourceImport]
  deriving (Eq, Show)

instance Cbor WarningFile where
  toCbor (WarningFile warnings imports) =
    cborArray 3 <> cborText "aihc-warnings-4" <> toCbor warnings <> toCbor imports
  fromCbor = do
    expectArray 3
    "aihc-warnings-4" <- getText
    WarningFile <$!> fromCbor <*!> fromCbor

instance Cbor StoredSourceImport where
  toCbor (StoredSourceImport unit options (SourceImport name names uses)) =
    cborArray 6
      <> toCbor unit
      <> toCbor options
      <> toCbor name
      <> toCbor onlyMembers
      <> toCbor parents
      <> toCbor (map StoredUse uses)
    where
      (onlyMembers, parents) =
        case names of
          SourceImportExceptMembers types -> (False, types)
          SourceImportOnlyMembers types -> (True, types)
  fromCbor = do
    expectArray 6
    unit <- fromCbor
    options <- fromCbor
    name <- fromCbor
    onlyMembers <- fromCbor
    parents <- fromCbor
    uses <- fromCbor
    pure $!
      StoredSourceImport unit options $!
        SourceImport name ((if onlyMembers then SourceImportOnlyMembers else SourceImportExceptMembers) parents) [use | StoredUse use <- uses]

newtype StoredUse = StoredUse (SourceImportUse (Maybe SourceLocation))

-- | The use of a name. The namespace of an entity is not always the
-- namespace of the use: a constructor of a @type data@ declaration is a type
-- name with an entity of the term namespace.
instance Cbor StoredUse where
  toCbor (StoredUse (SourceImportUse name isType (GlobalName entityName (PackageId package) modu namespace) at)) =
    cborArray 7
      <> toCbor name
      <> toCbor isType
      <> toCbor entityName
      <> toCbor package
      <> toCbor modu
      <> toCbor (namespace == ResolutionNamespaceType)
      <> toCbor (StoredLocation <$> at)
  fromCbor = do
    expectArray 7
    name <- fromCbor
    isType <- fromCbor
    entityName <- fromCbor
    package <- fromCbor
    modu <- fromCbor
    entityIsType <- fromCbor
    at <- fmap storedLocation <$!> fromCbor
    pure $! StoredUse (SourceImportUse name isType (GlobalName entityName (PackageId package) modu (if entityIsType then ResolutionNamespaceType else ResolutionNamespaceTerm)) at)

instance Cbor Warning where
  toCbor warning =
    cborArray 5
      <> toCbor (warningFlag warning)
      <> toCbor (StoredLocation <$> warningLocation warning)
      <> toCbor (warningUnit warning)
      <> toCbor (warningMessage warning)
      <> toCbor (warningModuleOptions warning)
  fromCbor = do
    expectArray 5
    Warning
      <$!> fromCbor
        <*!> (fmap storedLocation <$!> fromCbor)
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor

newtype StoredLocation = StoredLocation {storedLocation :: SourceLocation}

instance Cbor StoredLocation where
  toCbor (StoredLocation (SourceLocation name startLine startCol endLine endCol)) =
    cborArray 5
      <> toCbor name
      <> toCbor startLine
      <> toCbor startCol
      <> toCbor endLine
      <> toCbor endCol
  fromCbor = do
    expectArray 5
    fmap StoredLocation $
      SourceLocation
        <$!> fromCbor
          <*!> fromCbor
          <*!> fromCbor
          <*!> fromCbor
          <*!> fromCbor

-- | One warning flag of the command line, with its @-W@ removed.
data WarningSetting
  = -- | @-Wname@: show the warnings of a flag or of a group.
    WarningEnable !Text
  | -- | @-Wno-name@: hide the warnings of a flag or of a group.
    WarningDisable !Text
  | -- | @-Werror@: each warning that the report shows is an error.
    WarningErrorAll
  | -- | @-Wwarn@ and @-Wno-error@: no warning is an error.
    WarningNoErrorAll
  | -- | @-Werror=name@: show the warnings of a flag or of a group, as errors.
    WarningError !Text
  | -- | @-Wwarn=name@ and @-Wno-error=name@: the warnings of a flag or of a
    -- group are not errors.
    WarningNoError !Text
  deriving (Eq, Show)

-- | The warning flags of a build, in the order of the command line. A later
-- flag overrides an earlier one.
newtype WarningOptions = WarningOptions [WarningSetting]
  deriving (Eq, Show)

-- | No flags: the report shows the warnings that GHC shows by default.
defaultWarningOptions :: WarningOptions
defaultWarningOptions = WarningOptions []

-- | Read the text that follows @-W@ on the command line.
parseWarningSetting :: String -> WarningSetting
parseWarningSetting text
  | text == "error" = WarningErrorAll
  | text == "warn" || text == "no-error" = WarningNoErrorAll
  | Just name <- stripPrefix "error=" text = WarningError (T.pack name)
  | Just name <- stripPrefix "warn=" text = WarningNoError (T.pack name)
  | Just name <- stripPrefix "no-error=" text = WarningNoError (T.pack name)
  | Just name <- stripPrefix "no-" text = WarningDisable (T.pack name)
  | otherwise = WarningEnable (T.pack text)

-- | Read an option of an @OPTIONS_GHC@ pragma. The result is 'Nothing' for
-- an option that is not for warnings.
moduleWarningSetting :: Text -> Maybe WarningSetting
moduleWarningSetting option =
  case T.unpack option of
    "-w" -> Just (parseWarningSetting "no-everything")
    "-W" -> Just (parseWarningSetting "extra")
    text
      | Just name <- stripPrefix "-fno-warn-" text -> Just (parseWarningSetting ("no-" <> name))
      | Just name <- stripPrefix "-fwarn-" text -> Just (parseWarningSetting name)
      | otherwise -> parseWarningSetting <$> stripPrefix "-W" text

-- | What the report does with a warning.
data WarningAction
  = WarningHidden
  | WarningShown
  | -- | The report shows the warning as an error, and the build fails.
    WarningFatal
  deriving (Eq, Ord, Show)

-- | The warning groups of GHC. Each group contains the groups before it.
data WarningGroup
  = GroupDefault
  | GroupExtra
  | GroupAll
  | GroupEverything
  deriving (Eq, Ord, Show)

-- | The smallest group of each flag that the compiler gives to a warning.
-- A flag that is not in the table is in the default group.
flagGroup :: Text -> WarningGroup
flagGroup flag = fromMaybe GroupDefault (lookup flag groups)
  where
    groups =
      [ ("deriving-defaults", GroupDefault),
        ("duplicate-exports", GroupDefault),
        ("missing-methods", GroupDefault),
        ("operator-whitespace-ext-conflict", GroupDefault),
        ("required-boot-file", GroupDefault),
        ("incomplete-patterns", GroupAll),
        ("missing-signatures", GroupAll),
        ("name-shadowing", GroupAll),
        ("unused-imports", GroupAll),
        ("unused-local-binds", GroupAll),
        ("unused-pattern-binds", GroupAll),
        ("unused-top-binds", GroupAll)
      ]

-- | The flags that a flag name of the command line also controls, as in
-- GHC. For example, @-Wunused-binds@ controls @-Wunused-top-binds@.
flagParent :: Text -> Maybe Text
flagParent flag = lookup flag parents
  where
    parents =
      [ ("unused-local-binds", "unused-binds"),
        ("unused-pattern-binds", "unused-binds"),
        ("unused-top-binds", "unused-binds")
      ]

groupOfName :: Text -> Maybe WarningGroup
groupOfName name =
  lookup
    name
    [ ("default", GroupDefault),
      ("extra", GroupExtra),
      ("all", GroupAll),
      ("everything", GroupEverything)
    ]

-- | Whether a flag name or a group name of the command line applies to a
-- warning. Only the group @everything@ applies to a warning with no flag.
covers :: Text -> Maybe Text -> Bool
covers name flag =
  case (groupOfName name, flag) of
    (Just GroupEverything, _) -> True
    (Just group, Just flag') -> flagGroup flag' <= group
    (Nothing, Just flag') -> name == flag' || flagParent flag' == Just name
    (_, Nothing) -> False

-- | What the report does with a stored warning. As in GHC, the options of
-- the module come after the options of the command line. But they cannot
-- show more warnings or make more errors than the command line does: AIHC
-- does not give the same warnings as GHC, so a @-Werror@ of a module could
-- stop the build of a package that is correct with GHC.
reportAction :: WarningOptions -> Warning -> WarningAction
reportAction options@(WarningOptions settings) warning =
  min
    (warningAction options (warningFlag warning))
    (warningAction (WarningOptions (settings <> mapMaybe moduleWarningSetting (warningModuleOptions warning))) (warningFlag warning))

-- | Apply the warning flags to a warning with the given flag.
warningAction :: WarningOptions -> Maybe Text -> WarningAction
warningAction (WarningOptions settings) flag =
  case foldl' step (maybe True ((== GroupDefault) . flagGroup) flag, False) settings of
    (False, _) -> WarningHidden
    (True, False) -> WarningShown
    (True, True) -> WarningFatal
  where
    -- With no flags, the report shows the warnings of the default group
    -- and the warnings with no flag.
    step (shown, fatal) setting =
      case setting of
        WarningEnable name | covers name flag -> (True, fatal)
        WarningDisable name | covers name flag -> (False, fatal)
        WarningErrorAll -> (shown, True)
        WarningNoErrorAll -> (shown, False)
        WarningError name | covers name flag -> (True, True)
        WarningNoError name | covers name flag -> (shown, False)
        _ -> (shown, fatal)
