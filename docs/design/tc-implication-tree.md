# A nested implication tree for the type checker

This note is step 3 of `docs/design/tc-hackage-failures-dec21.md`.
It gives the current flow of the pattern branches, the target structure, and the order of the changes.

## 1. The current flow

### 1.1 Each branch is solved at once

`PatternBranch.solvePatternBranch` makes one `Implication` for each branch.
It solves the implication at once with `solveWithImpls [] [implication]`.
The enclosing scope does not see the implication.

Some wanteds of the branch cannot be solved at that time.
They wait for a meta variable of the enclosing scope.
These wanteds leave the branch as flat `Ct` values, with copies of the branch facts:

- `ctBranchGivens`: the givens of the branch.
- `ctBranchSkolems`: the skolems of the branch that the enclosing scope must not give to a meta variable.
- `ctBranchOuterMetas`: the meta variables of the enclosing scope that must not get one of these skolems.

### 1.2 Each solver step must know these copies

The copies make the solver of the enclosing scope do the work of the branch again:

- `Solve.addWork` puts an equality with branch givens after the other equalities.
- `Solve.processEq` and `solveWantedWithGivens` keep a failed equality when a branch given waits for a meta variable.
- `Solve.improveWithBranchGivens`, `instanceDependencyEqualities` and `partitionProgress` read `ctBranchGivens`.
- `Solve/Equality.hs` checks `ctBranchSkolems` against `ctBranchOuterMetas` before a unification.
- `Bind.proveBranchEqualities` and `solveKeepingOuterMetas` solve branch equalities in a trial, then undo the trial if an outer meta variable changed.

### 1.3 The branch decides which wanteds leave

`solvePatternBranch` decides which wanteds leave before it solves.
It uses three sets of outer meta variables: the result type, the monomorphic local binders, and the lambda and case binders.
Each set has its own rule, and each rule comes from a Hackage defect (#4403, #4405, #4418, #4429).

### 1.4 The top-level equations use another path

`Decl.tcMatchEquation` returns `Implication` values to the binding group.
`Solve.solveLoop` solves each one with `solveImplication`.
Before step 1, an implication had no nested implications.
Before step 2, an implication had no level and no status.

## 2. The target structure

The target follows GHC.

### 2.1 Wanted constraints

```haskell
data WantedConstraints = WantedConstraints
  { wcSimple :: [Ct],
    wcImplications :: [Implication]
  }

data Implication = Implication
  { implLevel :: TcLevel,
    implSkolems :: [TyVarId],
    implGivens :: [Ct],
    implWanted :: WantedConstraints,
    implStatus :: ImplicationStatus,
    implSpan :: Maybe SourceSpan
  }

data ImplicationStatus = Unsolved | Solved | Insoluble
```

A branch returns its implication to the enclosing scope.
The enclosing scope does not solve it at once.
The wanteds stay inside the implication, so they need no copies of its givens.

### 2.2 Untouchable meta variables

A meta variable is untouchable in an implication if:

- its level is lower than the level of the implication, and
- the implication or an implication between them has a given equality.

The solver does not solve an untouchable meta variable in the implication.
Another branch, or the enclosing scope, solves it.
Then the solver solves the implication again.
This one rule replaces the three sets of section 1.3.

### 2.3 The solve of the tree

The solver solves the simple wanteds first.
Then it solves each implication, with its givens in scope, from the outer to the inner implications.
If a solve gives a meta variable a solution, the solver solves the tree again.
It stops when no solve changes a meta variable.

The binding group and the top level solve their trees.
Generalization uses the residual tree.
A residual implication with an outer meta variable stops the quantification of that meta variable.
A wanted that mentions no skolem below the binding group is an exception.
As in GHC, the group can abstract over it, if the implications around it give no outer equality.
Thus `p x (C c) = show x ++ show c` gets a type with the constraint `Show a` for `x`.
An instance reduces a wanted that mentions such a skolem, if the givens solve each part with the skolem.
Thus `p x (C c) = show (x, c)` gets the same constraint, for a local binding and for a top-level binding.

At the top level of a binding, no scope can fix an untouchable meta variable.
Thus the solver solves the residual implications again, with each meta variable touchable.
GHC does the same.
If a skolem leaves its implication through such a solution, the solver reports an escape.

A given between two skolems of one kind rewrites the skolem of the deeper level to the other one, as in GHC.
Then a meta variable of the enclosing scope can get the skolem of that scope.
A given can also rewrite an untouchable meta variable, as in GHC.

### 2.4 The status

A given that cannot be true makes the implication `Insoluble`.
An example is `'Nothing ~ 'Just a`.
The solver does not report the wanteds of an insoluble implication, as GHC does.
This corrects T1.

## 3. The size of the change

- About 160 functions in `Generate` return `[Ct]`.
  Each one that contains a branch must return `WantedConstraints`.
- The solver must solve a tree, with levels and untouchable meta variables.
- The branch rules of section 1.3 go, and the fields of section 1.1 go.
- Each GADT fixture of the tc and FC tests checks the result.
  A change in the order of solves can change which branch fixes a meta variable.

## 4. The order of the changes

Each step is one PR.
Each `refactor` step keeps all tests and the package results the same.

1. `refactor(tc)`: add `WantedConstraints`.
   The generation functions return it.
   `Implication` holds nested wanteds, and `solveImplication` solves them.
   The branches still solve at once, so `wcImplications` stays empty below the top-level equations.
   Some functions change only the simple wanteds and keep the implications as they are.
   Step 3 must put these implications under the correct givens:
   - `finishHigherRankArgument` (the skolems and the givens of a higher-rank argument).
   - `solveWithSigGivens` (the context of a local signature).
2. `refactor(tc)`: give `Implication` a level and a status.
   Each branch, and each top-level equation, is checked at a level of its own.
   The implication of the branch has that level.
   `solveImplication` returns the implication with its residual wanteds and its status.
   The solver does not use the level yet.
   Step 3 must solve each implication at its level.
3. `refactor(tc)`: a branch returns its implication.
   The enclosing scope solves the tree, with the untouchable rule.
   The eager unifier also obeys the untouchable rule.
   A residual implication stays in the inert set, and the solver solves it again when a meta variable gets a solution.
   The solver does the escape check of each implication.
   This step changes the result of one FC fixture.
   The PR gives the reason.
4. `refactor(tc)`: remove `ctBranchGivens`, `ctBranchSkolems` and `ctBranchOuterMetas`.
   After step 3, `implicationResiduals` gives these fields to the wanteds of a residual implication at the top level.
   The consumers of the residual wanteds must use the residual implications.
   Then the fields and the rules of section 1.3 go.
5. `fix(tc)`: an insoluble given makes the implication `Insoluble` (T1).

## 5. A smaller option for T1

T1 does not need the tree.
`solveImplication` can test whether a canonical given equality has two different constructors.
Then it drops the wanteds of that implication.
This is a small `fix(tc)`, and it can come before step 1.
