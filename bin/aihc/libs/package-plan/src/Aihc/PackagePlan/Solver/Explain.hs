-- | The explanation of a failure.
module Aihc.PackagePlan.Solver.Explain
  ( Dependent (..),
    Proof (..),
    SolveFailure (..),
    renderSolveFailure,
    UnsupportedDependency (..),
    renderDependents,
  )
where

import Aihc.Hackage.Package
  ( FlagAssignment,
    FlagName,
    PackageName,
    Version,
    VersionRange,
    anyVersion,
    showVersion,
    showVersionRange,
    unFlagAssignment,
    unFlagName,
    unPackageName,
  )
import Aihc.PackagePlan.Solver.Term (Incompat (..), Kind (..), Term (..), Var (..), flagOff, flagOn, isFailure)
import Aihc.PackagePlan.Solver.Types (IncompatId)
import Control.Monad.Trans.State.Strict (execState, get, gets, put)
import Data.Char (toUpper)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (intercalate)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | Who demanded a range of a package.
data Dependent
  = DependentRoot
  | DependentConstraint
  | DependentPackage !PackageName !Version !FlagAssignment
  deriving (Eq, Show)

-- | The incompatibilities a failed solve derived, and the one that shows
-- that no plan exists.
data Proof = Proof
  { proofIncompatibilities :: !(IntMap Incompat),
    proofRoot :: !IncompatId,
    -- | The versions of every package the proof mentions, in increasing
    -- order, so that a set of versions renders as a range.
    proofUniverses :: !(Map PackageName [Version])
  }
  deriving (Eq, Show)

data SolveFailure
  = -- | The derivation of an incompatibility that no plan satisfies.
    NoSolution !Proof
  | -- | The search stopped at the conflict limit; the proof is of the
    -- last conflict it saw.
    ConflictLimit !Int !Proof
  | -- | The plan has packages that aihc cannot build.
    NeedsUnsupported ![UnsupportedDependency]
  deriving (Eq, Show)

-- | The failure as an explanation a user can act on: the chain of facts
-- from the cabal files to the incompatibility that no plan satisfies.
renderSolveFailure :: SolveFailure -> String
renderSolveFailure failure =
  intercalate "\n" $
    case failure of
      NoSolution proof -> explain proof
      ConflictLimit limit proof ->
        ("Gave up after " <> show limit <> " conflicts; the last conflict was:") : explain proof
      NeedsUnsupported unsupported ->
        "The plan needs packages that aihc cannot build:" : concatMap renderUnsupported unsupported
  where
    renderUnsupported dependency =
      ("  " <> unPackageName (unsupportedPackage dependency) <> ": " <> unsupportedReason dependency <> ".")
        : case unsupportedPath dependency of
          [] -> ["    You asked for it directly."]
          path ->
            [ "    Dependency chain: "
                <> intercalate " -> " ([unPackageName name <> "-" <> showVersion version | (name, version) <- path] <> [unPackageName (unsupportedPackage dependency)])
            ]

-- | A package that aihc cannot build and that a plan needs.
data UnsupportedDependency = UnsupportedDependency
  { unsupportedPackage :: !PackageName,
    unsupportedReason :: !String,
    -- | A chain of dependencies to the package, from a root or goal to the
    -- release that depends on the package. It is empty when the package is
    -- a root or goal.
    unsupportedPath :: ![(PackageName, Version)]
  }
  deriving (Eq, Show)

-- | The packages that demanded a range of a goal, each with its range.
renderDependents :: [(Dependent, VersionRange)] -> String
renderDependents dependents =
  intercalate ", " [renderDependent dependent <> rangeSuffix range | (dependent, range) <- dependents]
  where
    rangeSuffix range
      | range == anyVersion = ""
      | otherwise = " (" <> showVersionRange range <> ")"
    renderDependent dependent =
      case dependent of
        DependentRoot -> "the root"
        DependentConstraint -> "a constraint"
        DependentPackage name version flags -> renderCandidateName name version flags

renderCandidateName :: PackageName -> Version -> FlagAssignment -> String
renderCandidateName name version flags =
  unPackageName name
    <> "-"
    <> showVersion version
    <> concat [" " <> (if value then "+" else "-") <> unFlagName flag | (flag, value) <- unFlagAssignment flags]

-- | Write the derivation of the proof's incompatibility, as Dart's @pub@
-- does: one line per derived incompatibility, with the external facts
-- inline, and a number for a derived incompatibility that two derivations
-- share.
explain :: Proof -> [String]
explain proof =
  case incKind rootInc of
    KindDerived _ _ -> reverse (writerLines (execState (visit (proofRoot proof) False) (Writer [] IntMap.empty 1)))
    _ -> [capitalise (external rootInc) <> "."]
  where
    rootInc = incompat (proofRoot proof)
    incompat incId = proofIncompatibilities proof IntMap.! incId

    -- How many derivations use each derived incompatibility.
    uses :: MonoidMap Int (Sum Int)
    uses = countUses MonoidMap.empty (proofRoot proof)
    countUses counts incId
      | MonoidMap.nonNullKey incId counts = counted
      | KindDerived left right <- incKind (incompat incId) =
          countUses (countUses counted left) right
      | otherwise = counts
      where
        counted = MonoidMap.adjust (+ 1) incId counts

    isDerived incId = case incKind (incompat incId) of
      KindDerived _ _ -> True
      _ -> False

    -- A derived incompatibility whose two causes are external.
    isSingleLine incId = case incKind (incompat incId) of
      KindDerived left right -> not (isDerived left) && not (isDerived right)
      _ -> False

    conclusionOf incId =
      let inc = incompat incId
       in if isFailure inc then "no plan exists" else describe proof inc

    numberOf incId = gets (IntMap.lookup incId . writerNumbers)

    visit incId isConclusion =
      case incKind (incompat incId) of
        KindDerived left right -> visitDerived incId isConclusion left right (conclusionOf incId)
        _ -> write incId isConclusion (capitalise (external (incompat incId)) <> ".")

    visitDerived incId isConclusion left right conclusion =
      case (isDerived left, isDerived right) of
        (False, False) ->
          write incId isConclusion ("Because " <> external (incompat left) <> " and " <> external (incompat right) <> ", " <> conclusion <> ".")
        (True, True) -> do
          leftNumber <- numberOf left
          rightNumber <- numberOf right
          case (leftNumber, rightNumber) of
            (Just a, Just b) ->
              write incId isConclusion ("Because " <> describe proof (incompat left) <> " (" <> show a <> ") and " <> describe proof (incompat right) <> " (" <> show b <> "), " <> conclusion <> ".")
            (Just a, Nothing) -> do
              visit right False
              write incId isConclusion ("And because " <> describe proof (incompat left) <> " (" <> show a <> "), " <> conclusion <> ".")
            (Nothing, Just b) -> do
              visit left False
              write incId isConclusion ("And because " <> describe proof (incompat right) <> " (" <> show b <> "), " <> conclusion <> ".")
            (Nothing, Nothing)
              | isSingleLine left -> do
                  visit right False
                  visit left False
                  write incId isConclusion ("Thus, " <> conclusion <> ".")
              | isSingleLine right -> do
                  visit left False
                  visit right False
                  write incId isConclusion ("Thus, " <> conclusion <> ".")
              | otherwise -> do
                  visit left True
                  visit right False
                  number <- numberOf left
                  write incId isConclusion ("And because " <> describe proof (incompat left) <> maybe "" (\n -> " (" <> show n <> ")") number <> ", " <> conclusion <> ".")
        (True, False) -> derivedAndExternal incId isConclusion left right conclusion
        (False, True) -> derivedAndExternal incId isConclusion right left conclusion

    derivedAndExternal incId isConclusion derived ext conclusion = do
      number <- numberOf derived
      case number of
        Just n ->
          write incId isConclusion ("Because " <> external (incompat ext) <> " and " <> describe proof (incompat derived) <> " (" <> show n <> "), " <> conclusion <> ".")
        Nothing ->
          -- A chain of one derived and one external cause reads as one
          -- line per step; the step before is folded into this line when
          -- it has no number of its own.
          case incKind (incompat derived) of
            KindDerived a b
              | isDerived a,
                not (isDerived b),
                MonoidMap.get derived uses < 2 -> do
                  visit a False
                  write incId isConclusion ("And because " <> external (incompat b) <> " and " <> external (incompat ext) <> ", " <> conclusion <> ".")
              | isDerived b,
                not (isDerived a),
                MonoidMap.get derived uses < 2 -> do
                  visit b False
                  write incId isConclusion ("And because " <> external (incompat a) <> " and " <> external (incompat ext) <> ", " <> conclusion <> ".")
            _ -> do
              visit derived False
              write incId isConclusion ("And because " <> external (incompat ext) <> ", " <> conclusion <> ".")

    write incId isConclusion line = do
      writer <- get
      let numbered = isConclusion || MonoidMap.get incId uses > 1
          number = writerNext writer
      put
        writer
          { writerLines = (if numbered then line <> " (" <> show number <> ")" else line) : writerLines writer,
            writerNumbers = if numbered then IntMap.insert incId number (writerNumbers writer) else writerNumbers writer,
            writerNext = if numbered then number + 1 else number
          }

    external inc =
      case incKind inc of
        KindRoot -> "the root must be in the plan"
        KindRootNeeds dependency range unknown -> "the root needs " <> dependencyText dependency range <> noneSuffix inc dependency unknown
        KindConstraint dependency range -> "a constraint needs " <> dependencyText dependency range
        KindDependency dependency range unknown -> dependentsText inc <> " needs " <> dependencyText dependency range <> noneSuffix inc dependency unknown
        KindFlag _ flag -> dependentsText inc <> " has the automatic flag " <> unFlagName flag
        KindUnbuildable _ -> dependentsText inc <> " has a library that is not buildable on the target"
        KindDerived _ _ -> describe proof inc

    dependencyText dependency range
      | range == anyVersion = unPackageName dependency
      | otherwise = unPackageName dependency <> " " <> showVersionRange range

    noneSuffix inc dependency unknown
      | unknown = ", which is an unknown package"
      | MonoidMap.nonNullKey (VarPackage dependency) (incTerms inc) = ""
      | otherwise = ", which no version of " <> unPackageName dependency <> " satisfies"

    -- The package and the flags of a dependency incompatibility.
    dependentsText inc =
      unwords
        ( [renderPositive proof var versions | (var@(VarPackage _), Positive versions) <- MonoidMap.toList (incTerms inc)]
            <> [(if versions == Set.singleton flagOn then "+" else "-") <> unFlagName flag | (VarFlag _ flag, Positive versions) <- MonoidMap.toList (incTerms inc)]
        )

data Writer = Writer
  { writerLines :: ![String],
    writerNumbers :: !(IntMap Int),
    writerNext :: !Int
  }

capitalise :: String -> String
capitalise [] = []
capitalise (c : rest) = toUpper c : rest

-- | A derived incompatibility as a sentence about its terms.
describe :: Proof -> Incompat -> String
describe proof inc =
  case (positives, negatives) of
    ([], []) -> "no plan exists"
    ([(VarRoot, _)], []) -> "no plan exists"
    ([positive], []) -> renderPos positive <> " is forbidden"
    ([], [negative]) -> renderNeg negative <> " is required"
    ([positive], [negative]) -> renderPos positive <> " requires " <> renderNeg negative
    ([first, second], []) -> renderPos first <> " is incompatible with " <> renderPos second
    (_, []) -> "one of " <> intercalate ", " (map renderPos positives) <> " must be false"
    ([], _) -> "one of " <> intercalate ", " (map renderNeg negatives) <> " must be true"
    _ -> "if " <> intercalate " and " (map renderPos positives) <> " then " <> intercalate " or " (map renderNeg negatives)
  where
    positives = [(var, versions) | (var, Positive versions) <- MonoidMap.toList (incTerms inc)]
    negatives = [(var, versions) | (var, Negative versions) <- MonoidMap.toList (incTerms inc)]
    renderPos = uncurry (renderPositive proof)
    renderNeg = uncurry (renderNegative proof)

-- | A positive term: the variable takes one of the versions.
renderPositive :: Proof -> Var -> Set Version -> String
renderPositive proof var versions =
  case var of
    VarRoot -> "the root"
    VarFlag name flag -> renderFlag name flag versions
    VarPackage name
      | Set.size versions > 1, Just universe <- Map.lookup name (proofUniverses proof), Set.fromList universe == versions -> "every version of " <> unPackageName name
      | otherwise -> renderPackageSet proof name versions

-- | A negative term as the thing it requires when negated.
renderNegative :: Proof -> Var -> Set Version -> String
renderNegative proof var versions =
  case var of
    VarRoot -> "the root"
    VarFlag name flag -> renderFlag name flag versions
    VarPackage name
      | Set.size versions > 1, Just universe <- Map.lookup name (proofUniverses proof), Set.fromList universe == versions -> unPackageName name
      | otherwise -> renderPackageSet proof name versions

renderFlag :: PackageName -> FlagName -> Set Version -> String
renderFlag name flag versions
  | versions == Set.singleton flagOn = unPackageName name <> " +" <> unFlagName flag
  | versions == Set.singleton flagOff = unPackageName name <> " -" <> unFlagName flag
  | otherwise = "the flag " <> unFlagName flag <> " of " <> unPackageName name

-- | A package at one version, or with a range over its known versions.
renderPackageSet :: Proof -> PackageName -> Set Version -> String
renderPackageSet proof name versions =
  case Set.toAscList versions of
    [version] -> unPackageName name <> "-" <> showVersion version
    _ -> unPackageName name <> " " <> renderVersionSet (Map.findWithDefault (Set.toAscList versions) name (proofUniverses proof)) versions

-- | A set of versions as a union of ranges over the known versions, so
-- that consecutive known versions join into one range.
renderVersionSet :: [Version] -> Set Version -> String
renderVersionSet universe versions =
  intercalate " || " (map run (runs universe) <> ["==" <> showVersion version | version <- Set.toAscList versions, version `notElem` universe])
  where
    runs [] = []
    runs (version : rest)
      | Set.member version versions =
          let (inside, outside) = span (`Set.member` versions) rest
           in (version : inside) : runs outside
      | otherwise = runs rest
    run inside =
      case (inside, reverse inside) of
        ([version], _) -> "==" <> showVersion version
        (first : _, final : _) -> ">=" <> showVersion first <> " && <=" <> showVersion final
        _ -> ""
