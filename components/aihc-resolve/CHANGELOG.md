# Changelog for aihc-resolve

## 0.7.2

- Add `sharedModuleExports`.
- Export the data family that the head of a data instance names, and not a class with the same name.
- Keep each field of two imports that share an export alias.
- Decrease the time of name resolution.

## 0.7.1

- Do not export a term that has the name of an associated type when an export item names its class.
- Import and hide a class method that has the same name as an associated type of its class.
- Decrease the time of name resolution.

## 0.7.0

- Use `aihc-parser` 12.0.0.0.
  This change breaks the interface.
- Bind the variables of an `exists` type.
  The resolved syntax tree has the new constructor `TExists`.
  This change breaks the interface.
- Add `ExportTables`, `exportsTables`, and `exportsFromTables`.
  They give the exports of a module as maps.
- Make fewer objects during name resolution.
- Make the exports of a module much faster to compute when the module has many imports and many export items.
- Do not record a term as a method of a class only because the class has a method with the same name.
- Add `withQuoteExpansion`. It gives the expression that replaces an expression quote.
  The resolver then resolves the new expression at the place of the quote.
  Thus, a module with quotes is resolved one time.
- Do not give an exported operator the fixity of a different imported operator with the same name.
- Do not give an exported constructor the record fields of a different imported constructor with the same name.

## 0.6.0

- Add the warning `required-boot-file` for a boot file that a compiler cannot ignore.
  The resolver gives the warnings for the fixities.
  For the names, give each `resolvedModuleSourceImports` and the exports of the real module to `sourceImportConflicts`.
  `ResolvedModule` has a new field.
  This change breaks the interface.
- Export the fields of a record pattern synonym.
- Give each local variable of a declaration its own number.

## 0.5.0

- Use `aihc-parser` 11.0.0.0.
  A `SourceSpan` now contains byte offsets of the source text.
  This change breaks the interface.
- Add `Aihc.Resolve.Location`.
  Its type `ModuleSource` changes a `SourceSpan` to a file name, a line, and a column.
- Give an error for a fractional literal with an exponent above 100000.
  Before, the parser gave this error.
- Correct defects of exports and names in packages that did not build.
- Decrease the memory allocation of the warnings for unused bindings.

## 0.4.0

- Use `aihc-parser` 10.0.0.0.
  This change breaks the interface.
- Add `modulesExporting`.
  It gives the modules that export a top-level entity.
- Make name resolution faster.
- Give a type operator a fixity of its own namespace.
- Bind the wildcard fields that two imports give for one constructor.
- Permit a closed local binding, and a local variable in a splice, in the operand of a static form.
- Resolve a splice constructor name in a type to the constructor.

## 0.3.9

- Add `prepareUnitWithAliases`.
  It prepares a unit whose package gives other names to some of its modules.
- An export item `T(f)` without the constructor of `T` keeps the field `f` as a field of its constructor.
  Thus, an import item `T(..)` in a different module gets the field.

## 0.3.8

- The version of `aihc-resolve` is now the same as the version of `aihc`.
- Give each import item only the fields of its own type.
- Do not select one of two field-only labels in a record update.
- Export the family of a data instance from a module without an export list.
- Bind a top-level binder from `newName` by its occurrence name.
- Resolve a declaration quote that has a data family.
  The family name is a local binder of the quote.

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
