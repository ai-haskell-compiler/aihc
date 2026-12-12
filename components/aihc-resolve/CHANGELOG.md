# Changelog for aihc-resolve

## 0.2.0.0

- Use `aihc-parser` 9.0.0.0.
  The resolver syntax has the new constructors `POr` and `CmdArrForm`.
  This change breaks the interface.
- The resolver gives an "unhandled syntax" error for or-patterns and for the control operator form of arrow notation.
- Remove the false warnings that the resolver gave for the `aihc` sources.
- Bind the elements of infix patterns and record patterns from left to right.
  A later view pattern sees the variables of an earlier element.
- The alias of an as-pattern is in scope in its inner pattern.

## 0.1.0.0

- First release.
- The interface can change before version 1.0.0.0.
- A change that breaks the interface increases the second version number.
