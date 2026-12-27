-- | Constraint representation for the OutsideIn(X) solver.
--
-- The internal constraint language is richer than just 'Pred' because
-- OutsideIn(X) needs implications.
module Aihc.Tc.Constraint
  ( -- * Constraint flavors
    CtFlavor (..),

    -- * Constraint origins
    CtOrigin (..),
    CtProvenance (..),
    EqProvenance (..),
    TypeOrigin (..),
    TypeRole (..),
    TypeTrace (..),

    -- * Constraints
    Ct (..),
    mkWantedCt,
    applyValueArguments,
    mkWantedEqCt,
    ctEqProvenance,

    -- * Implications
    Implication (..),
    ImplicationStatus (..),
    TcLevel (..),

    -- * Wanted constraints
    WantedConstraints (..),
    simpleWanteds,
    simpleWanted,
    implicationWanteds,
    traverseSimpleWanteds,
    allWantedCts,
  )
where

import Aihc.Parser.Syntax (SourceSpan)
import Aihc.Tc.Evidence (EvVar)
import Aihc.Tc.Types
import Data.Text (Text)

-- | The flavor of a constraint.
data CtFlavor
  = -- | Given: from GADT match, user annotation, or superclass.
    Given
  | -- | Wanted: must be solved to typecheck the program.
    Wanted
  | -- | Derived: inferred, no evidence needed.
    Derived
  deriving (Eq, Show)

-- | The origin of a constraint, for error reporting.
--
-- Every constraint carries origin data so that error messages can explain
-- where the constraint came from.
data CtOrigin
  = OccurrenceOf !Text
  | AppOrigin !(Maybe SourceSpan)
  | LambdaOrigin !(Maybe SourceSpan)
  | LetOrigin !(Maybe SourceSpan)
  | LitOrigin !(Maybe SourceSpan)
  | SigOrigin !(Maybe SourceSpan)
  | CaseBranchOrigin !(Maybe SourceSpan)
  | InstOrigin !Text
  | UnifyOrigin !(Maybe SourceSpan)
  | -- | A use of an implicit parameter such as @?x@.
    ImplicitParamOrigin !Text
  deriving (Eq, Show)

-- | The diagnostic role a type played in an equality.
data TypeRole
  = ActualType
  | ExpectedType
  | RequiredType
  | InferredType
  deriving (Eq, Show)

-- | Where one side of a type constraint came from.
data TypeOrigin
  = UnknownTypeOrigin
  | ExpressionTypeOrigin !(Maybe SourceSpan)
  | ListElementTypeOrigin !(Maybe SourceSpan)
  | TypeSignatureOrigin !Text !(Maybe SourceSpan)
  | ConstraintTypeOrigin !CtOrigin
  deriving (Eq, Show)

-- | A type plus the diagnostic role and source of that type information.
data TypeTrace = TypeTrace
  { typeTraceType :: !TcType,
    typeTraceRole :: !TypeRole,
    typeTraceOrigin :: !TypeOrigin
  }
  deriving (Eq, Show)

-- | Expected-vs-actual provenance for an equality constraint.
data EqProvenance = EqProvenance
  { eqActualTrace :: !TypeTrace,
    eqExpectedTrace :: !TypeTrace,
    eqContextOrigins :: ![TypeOrigin],
    eqPrimarySpan :: !(Maybe SourceSpan)
  }
  deriving (Eq, Show)

-- | Diagnostic provenance carried by a constraint.
data CtProvenance
  = FromCtOrigin !CtOrigin
  | FromEqProvenance !EqProvenance
  deriving (Eq, Show)

-- | A constraint to be solved.
data Ct = Ct
  { ctPred :: !Pred,
    ctFlavor :: !CtFlavor,
    ctEvVar :: !EvVar,
    ctOrigin :: !CtOrigin,
    ctProvenance :: !CtProvenance,
    ctLoc :: !(Maybe SourceSpan),
    -- | The givens of the pattern branches that a wanted leaves because it
    -- waits for a meta variable of an enclosing scope. The solver of that
    -- scope uses them when the variable gets its solution.
    ctBranchGivens :: ![Ct],
    -- | The skolems of the pattern branches that a wanted with a skolem
    -- leaves. The solver of the enclosing scope must not give a meta
    -- variable of that scope a type that names one of them.
    ctBranchSkolems :: ![TyVarId],
    -- | The meta variables of the enclosing scope that must not get one of
    -- the 'ctBranchSkolems'.
    ctBranchOuterMetas :: ![Unique],
    -- | The predicate as the constraint was made, before the solver
    -- zonked or rewrote it. A meta variable in it keeps its kind, and the
    -- kind can tell more than its solution does: the solution @(:~~:)
    -- Int@ of @f :: Type -> Type@ does not keep the kind of its next
    -- argument.
    ctWrittenPred :: !Pred,
    -- | The number of value arguments that the occurrence must still get
    -- before it reaches the context that this wanted comes from. The
    -- number is zero for each other wanted.
    --
    -- A signature keeps its nested contexts in prenex form. With @via ::
    -- T -> forall a. C a => a -> Int@, the scheme of @via@ is @forall a. C
    -- a => T -> a -> Int@. The occurrence @via@ without an argument gives
    -- the wanted @C a0@ with the number one. GHC does not instantiate the
    -- nested quantifier there, thus the monomorphism restriction does not
    -- apply to this wanted.
    ctNestedDepth :: !Int
  }
  deriving (Show)

-- | Decrease the nested depth of each simple wanted by the number of value
-- arguments that its expression gets (see 'ctNestedDepth').
applyValueArguments :: Int -> WantedConstraints -> WantedConstraints
applyValueArguments count wanteds
  | count <= 0 = wanteds
  | otherwise = wanteds {wcSimple = map reach (wcSimple wanteds)}
  where
    reach ct
      | ctNestedDepth ct == 0 = ct
      | otherwise = ct {ctNestedDepth = max 0 (ctNestedDepth ct - count)}

-- | Create a wanted constraint.
mkWantedCt :: Pred -> EvVar -> CtOrigin -> Maybe SourceSpan -> Ct
mkWantedCt p ev orig loc =
  Ct
    { ctPred = p,
      ctFlavor = Wanted,
      ctEvVar = ev,
      ctOrigin = orig,
      ctProvenance = FromCtOrigin orig,
      ctLoc = loc,
      ctBranchGivens = [],
      ctBranchSkolems = [],
      ctBranchOuterMetas = [],
      ctWrittenPred = p,
      ctNestedDepth = 0
    }

-- | Create a wanted equality constraint with expected-vs-actual diagnostic
-- provenance. The solver may reorient or decompose the predicate, but the
-- provenance keeps the source-facing roles stable for error reporting.
mkWantedEqCt :: TypeTrace -> TypeTrace -> EvVar -> CtOrigin -> Maybe SourceSpan -> Ct
mkWantedEqCt actual expected ev orig loc =
  Ct
    { ctPred = EqPred (typeTraceType actual) (typeTraceType expected),
      ctFlavor = Wanted,
      ctEvVar = ev,
      ctOrigin = orig,
      ctProvenance =
        FromEqProvenance
          EqProvenance
            { eqActualTrace = actual,
              eqExpectedTrace = expected,
              eqContextOrigins = [],
              eqPrimarySpan = loc
            },
      ctLoc = loc,
      ctBranchGivens = [],
      ctBranchSkolems = [],
      ctBranchOuterMetas = [],
      ctWrittenPred = EqPred (typeTraceType actual) (typeTraceType expected),
      ctNestedDepth = 0
    }

ctEqProvenance :: Ct -> Maybe EqProvenance
ctEqProvenance ct =
  case ctProvenance ct of
    FromEqProvenance provenance -> Just provenance
    FromCtOrigin {} -> Nothing

-- | An implication constraint.
--
-- This is one of the most important data types in the whole design.
-- It represents branch-local reasoning scoped inside implications,
-- which is the heart of OutsideIn(X).
data Implication = Implication
  { -- | The level of the scope of the implication. It is larger than the
    -- level of each meta variable of an enclosing scope. Its skolems have
    -- this level (see 'Aihc.Tc.Monad.setSkolemLevel').
    implLevel :: !TcLevel,
    -- | Skolem type variables introduced by this implication.
    implSkolems :: ![TyVarId],
    -- | Given constraints (from GADT match, etc.).
    implGivens :: ![Ct],
    -- | Wanted constraints to solve under this implication. They can hold
    -- the implications of inner branches.
    implWanted :: !WantedConstraints,
    -- | Whether the solver solved all the wanteds of the implication.
    implStatus :: !ImplicationStatus,
    -- | The location of the branch that gives the implication.
    implSpan :: !(Maybe SourceSpan)
  }
  deriving (Show)

-- | The result of the solve of an implication.
data ImplicationStatus
  = -- | The solver did not solve the implication, or some wanteds stay.
    Unsolved
  | -- | The solver solved all the wanteds of the implication.
    Solved
  deriving (Eq, Show)

-- | The depth of a scope that can quantify meta-variables. The top of a
-- module group has level 0. A binding group that generalization can
-- quantify gets the next level, as in GHC. A pattern branch also gets the
-- next level, and its implication has that level. Each meta-variable has
-- the level of the scope that allocated it. A meta-variable of a smaller
-- level than the current scope belongs to an enclosing scope, and the
-- current scope cannot quantify it. See 'Aihc.Tc.Monad.pushTcLevel'.
newtype TcLevel = TcLevel Int
  deriving (Eq, Ord, Show)

-- | The wanted constraints of a part of a program: the simple wanteds and
-- the implications of its pattern branches.
data WantedConstraints = WantedConstraints
  { -- | The wanteds with no givens of their own.
    wcSimple :: ![Ct],
    -- | The implications of the branches. The solver of the enclosing
    -- scope solves each of them with its givens.
    wcImplications :: ![Implication]
  }
  deriving (Show)

instance Semigroup WantedConstraints where
  WantedConstraints simple implications <> WantedConstraints simple' implications' =
    WantedConstraints (append simple simple') (append implications implications')
    where
      -- The right list is often empty, and the left list is then the
      -- result. The usual append makes a copy of it.
      append left right =
        case right of
          [] -> left
          _ : _ -> left <> right

instance Monoid WantedConstraints where
  mempty = WantedConstraints [] []

-- | Wanted constraints with only simple wanteds.
simpleWanteds :: [Ct] -> WantedConstraints
simpleWanteds constraints = WantedConstraints constraints []

-- | Wanted constraints with one simple wanted.
simpleWanted :: Ct -> WantedConstraints
simpleWanted constraint = simpleWanteds [constraint]

-- | Wanted constraints with only implications.
implicationWanteds :: [Implication] -> WantedConstraints
implicationWanteds = WantedConstraints []

-- | All the wanteds, with the wanteds of each implication. Use it only to
-- read the predicates: a wanted of an implication needs its givens.
allWantedCts :: WantedConstraints -> [Ct]
allWantedCts (WantedConstraints simple implications) =
  simple <> concatMap (allWantedCts . implWanted) implications

-- | Change the simple wanteds with an action and keep the implications.
traverseSimpleWanteds :: (Functor f) => ([Ct] -> f [Ct]) -> WantedConstraints -> f WantedConstraints
traverseSimpleWanteds change wanteds = (\simple -> wanteds {wcSimple = simple}) <$> change (wcSimple wanteds)
