# Changelog for aihc-tc

## 0.10.0

- Use `aihc-resolve` 0.7.2.
- Use `TcModuleIdentity` in place of a pair of texts for the identity of a module.
  This change breaks the interface.
- Remove functions that had no user, for example `familyEquationRightKind` and `runtimeRepOfTypeInEnv`.
  This change breaks the interface.
- Add `DerivingTables`. It selects the derived instances that are tables.
- Add `comparedInstanceFacts`, `renderTcErrorKind`, and functions that go through the parts of a type.
- Give an error for instances of an open type family that conflict.
- Do not use an instance for a constraint when a given constraint can match it later.
- Find the phantom role of a parameter that a field uses only below a function type.
- Solve a `Coercible` constraint for a newtype with kind variables in more programs.
- Reduce each constraint one time before the defaulting rules.
- Search each predicate of a `deriving` clause one time.
- Decrease the time of the solver and of the type interfaces.

## 0.9.0

- Use `aihc-resolve` 0.7.1.
- Remove `setTypeFamilyInstances` from `Aihc.Tc.Monad`.
  This change breaks the interface.
- Add `FamilyEquationIndex` and `factEnvFamilyEquations`.
  They give the equations of a type family without a search through all the equations.
- Stop the search for a `Coercible` constraint when a recursive newtype grows.
- Decrease the time for each module and for each given constraint.

## 0.8.0

- Use `aihc-parser` 12.0.0.0 and `aihc-resolve` 0.7.0.
  This change breaks the interface.
- Keep the position of a required type argument in the binder of the type scheme.
  `tvRequiredSlot` and `schemeRequiredTypeArguments` replace `RequiredTypeArgument` and its table in `TcInterface`.
  This change breaks the interface.
- Record in a `TypeScheme` how many value arguments come before each predicate.
- Add `InstanceFacts`. A unit can start from the instances of a unit below it.
- Accept required type arguments of data constructors and class methods, and after a value argument.
- Accept a function type and a kind signature as a required type argument.
- Bind type variables in a lambda that has a type of higher rank.
- Accept an invisible binder in the head of a `data`, `newtype`, or `class` declaration.
- Give an error for an `exists` type. The type checker does not support this type.
- Rewrite a class constraint with the given equalities before the search for an instance.
  Before, the type checker could select an incorrect instance.
- Correct type checks that did not stop with a cyclic given equality.
- Do not apply the monomorphism restriction to the context of a nested `forall`.
- Decrease the time of modules with many given equalities or many functional dependencies.

## 0.7.0

- Use `aihc-resolve` 0.6.0.
- Add the coercion form `KindCo`.
  It proves that the kinds of two equal types are equal.
- Record in a `TyVarId` if the binder is visible.
- Add the required type arguments of functions to `TcInterface`.
  `tcInterfaceFromLists` has a new parameter.
  These three changes break the interface.
- Accept required type arguments at a call and type abstractions in the equations of a function.
- Use the given equalities of a GADT match in a record update.
- Correct many defects of kinds, type families, transform statements, and local types.
  Most of them come from packages on Hackage.
- Reject some incorrect programs that the type checker accepted before.

## 0.6.0

- Use `aihc-parser` 11.0.0.0 and `aihc-resolve` 0.5.0.
  A `SourceSpan` now contains byte offsets of the source text.
  This change breaks the interface.
- Add the check for incomplete patterns.
- Accept a class parameter that has a `forall` kind.
- Accept type literals in the kinds of type constructors.
- Improve an injective type family through an inner family.
- Cast a dictionary that a wanted equality rewrites.
- Correct many defects of kinds and type families.
  Most of them come from `singletons-base` and `free-foil`.
- Keep private values out of the type interface.
- Decrease the memory allocation of the type checker.

## 0.5.0

- Use `aihc-parser` 10.0.0.0 and `aihc-resolve` 0.4.0.
  This change breaks the interface.
- Replace `TcEtaExpansion` and `TcEtaArgument` with `TcWrapped` and `TcWrapper`.
- Solve each pattern branch as an implication, and give each implication and each meta variable a level.
- Make the type checker faster and decrease its memory allocation.
- Make less code for the derived instances of `Generic`, `Data`, and `Read`.
- Correct many defects of type families, functional dependencies, `Coercible`, kinds, and given equalities.
  Most of them come from packages on Stackage and from `ghc-lib-parser`.
- In a standalone deriving declaration, ignore the constructors that cannot have the type of the instance head.
- Reject a constructor pattern with a wrong argument count.
- Keep the diagnostics that come before an abort.

## 0.4.1

- Use `aihc-resolve` 0.3.9.
- Type `f $ x` as the application `f x`, as GHC does.
  Thus, the argument can have an unlifted type.
- Reduce the type families in the kind arguments of a type.

## 0.4.0

- Use `aihc-resolve` 0.3.8.
- Count the invisible kind arguments of the class in the instance head when the instance termination check runs, as GHC does.
- Look through parentheses at the head of a type synonym application.
- Compare type literals and kinded type constructors in a pattern binding signature.
- Give a missing record field the error call `recConError` with the source location of the construction.

## 0.3.8

- The version of `aihc-tc` is now the same as the version of `aihc`.
- Use `aihc-resolve` 0.3.8.
- Add the declaration validity checks that GHC makes, in the new module `Aihc.Tc.Validity`.
- Correct type checker defects that the Hackage survey found.
- In a GADT, use the new universal variable in the kind of a later index.
- Keep a parameter representational when the context of a qualified field does not use it.

## 0.2.0.0

- Use `aihc-parser` 9.0.0.0 and `aihc-resolve` 0.2.0.0.
  The type checker syntax has the new constructors `POr` and `CmdArrForm`.
  This change breaks the interface.
- Reject these programs, as GHC does:
  - a newtype constructor with a strictness annotation, a context, an existential variable, or a refined result type,
  - a superclass cycle without `UndecidableSuperClasses`,
  - an unsaturated type family argument,
  - a type family application in an instance head.
- Accept stock deriving of `Eq`, `Ord`, `Show`, and `Read` for a data declaration with no constructors.
- Give the alias of an as-pattern its type before the check of the inner pattern.

## 0.1.0.0

- First release.
- The interface can change before version 1.0.0.0.
- A change that breaks the interface increases the second version number.
