# Changelog for aihc-tc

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
