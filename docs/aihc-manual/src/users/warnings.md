# Warnings

A warning tells you about code that compiles but is possibly incorrect.
AIHC uses the warning flag names of GHC.
One flag, `required-boot-file`, is not in GHC.

## Which packages give warnings

AIHC shows warnings only for local packages.
A local package is a directory with a `.cabal` file, a package of `cabal.project`, or a main module.

AIHC shows no warnings for a package from Hackage.
You cannot change the code of such a package, so its warnings do not help you.

AIHC generates an entry module for each executable.
AIHC shows no warnings for this module, because you cannot change it.

## How a warning looks

Each warning has a location, the name of its flag, a message, and the source line.

```text
src/Demo.hs:13:15: warning: [-Woperator-whitespace-ext-conflict] The prefix operator `$` starts ...
```

The name in the brackets is the flag that controls the warning.
Some warnings have no flag.
AIHC shows them by default.
Only the group `everything` controls them, thus `-Wno-everything` hides them.

## Select the warnings

The commands `aihc build`, `aihc install`, `aihc run`, and `aihc test` accept the `-W` options.

| Option | Meaning |
| --- | --- |
| `-WNAME` | Show the warnings of the flag or the group `NAME`. |
| `-Wno-NAME` | Hide the warnings of the flag or the group `NAME`. |
| `-Werror` | Make each warning that AIHC shows an error. |
| `-Werror=NAME` | Show the warnings of `NAME`, and make them errors. |
| `-Wwarn`, `-Wno-error` | Make no warning an error. |
| `-Wwarn=NAME`, `-Wno-error=NAME` | Do not make the warnings of `NAME` errors. |
| `-w` | Hide all warnings. This option is the same as `-Wno-everything`. |

AIHC reads the options from left to right.
If two options disagree, the option on the right has priority.

```bash
aihc build ./my-package -Wall -Wno-deriving-defaults
```

```bash
aihc build ./my-package -Werror -Wwarn=missing-methods
```

If an error comes from a warning, the build fails.
The message names the flag and the option that made it an error.

```text
src/Demo.hs:10:13: error: [-Wderiving-defaults, -Werror=deriving-defaults] ...
```

## Warning options of a module

AIHC also reads the `-W` options and the option `-w` in the `OPTIONS_GHC` pragmas of a module.
AIHC applies them to the warnings of this module, after the options of the command line.

```haskell
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
```

These options can hide a warning, and they can stop a warning from being an error.
They cannot show a warning that the command line hides.
They also cannot make a warning an error.
Thus a pragma with `-Werror` does not stop a build.

GHC also accepts options in a pragma that show more warnings or make them errors.
AIHC is different here because it does not give exactly the same warnings as GHC.
A `-Werror` in a pragma could stop the build of a module that has no warnings with GHC.

A parser from Happy has the option `-w` in such a pragma, so AIHC shows no warnings for it.

## Warning groups

A group name selects many flags at one time.
Each group contains the groups above it in this table.

| Group | Content |
| --- | --- |
| `default` | The warnings with a flag that AIHC shows when you give no `-W` option. |
| `extra` | The `default` group and the warnings of `-Wextra` in GHC. |
| `all` | The `extra` group and the warnings of `-Wall` in GHC. |
| `everything` | Each warning, with or without a flag. |

Some flag names select other flags.
`-Wunused-binds` selects `unused-top-binds`, `unused-local-binds`, and `unused-pattern-binds`, as in GHC.

```bash
aihc build ./my-package -Wunused-binds -Wunused-imports
```

## Warning flags

AIHC gives these warnings at this time.

| Flag | Group | AIHC gives the warning when |
| --- | --- | --- |
| `deriving-defaults` | `default` | A `deriving` clause of a `newtype` has no strategy, and `DeriveAnyClass` and `GeneralizedNewtypeDeriving` are on at the same time. |
| `duplicate-exports` | `default` | Two items of an export list export the same entity. Two `module` items that export the same entity give no warning. |
| `missing-methods` | `default` | An instance declaration does not define a class method that has no default. |
| `operator-whitespace-ext-conflict` | `default` | A prefix `$x` or `$$x` occurs while `TemplateHaskell` and `TemplateHaskellQuotes` are off, or a prefix `%x` occurs while `LinearTypes` is off. |
| `required-boot-file` | `default` | A program needs a `.hs-boot` file for its meaning, not only for an import cycle. See [Necessary boot files](#necessary-boot-files). |
| `incomplete-patterns` | `all` | A value exists that no clause of a match accepts. See [Incomplete patterns](#incomplete-patterns). |
| `missing-signatures` | `all` | A top-level binding has no type signature. The message gives the type that AIHC infers. |
| `name-shadowing` | `all` | A local binder has the same name as a local binder, a top-level binding, or an unqualified import that is in scope. |
| `unused-imports` | `all` | An import, or an item of an import list, gives no entity that the module uses or exports. |
| `unused-local-binds` | `all` | The code does not use a binding of a `let` or `where` group. |
| `unused-pattern-binds` | `all` | A pattern binding, such as `_ = e`, binds no variable. |
| `unused-top-binds` | `all` | The module does not export a top-level binding, and the code does not use it. |
| No flag | Only `everything` | An `UNPACK` pragma has no effect, or AIHC cannot derive an instance that the code requests. AIHC shows these warnings by default. |

AIHC does not give the other warnings of GHC at this time.
If you give the name of such a flag, AIHC accepts the option, and the option has no effect.

A name that starts with an underscore, such as `_unused`, gives no `unused-*-binds` warning and no `name-shadowing` warning.

AIHC finds a binding unused when only unused bindings use it.
Thus two bindings that only use each other are both unused.

If two imports give the same entity, AIHC uses both imports.
Thus AIHC gives `unused-imports` only for an import that gives no used entity.
GHC can give a warning for one of the two imports.

## Necessary boot files

An import with a `SOURCE` pragma sees the `.hs-boot` file of a module, and not the module.
A boot file must agree with its module, but GHC does not find all differences.
A program can then depend on a difference.
Such a program does not compile, or has a different meaning, if a tool ignores the boot files.

The flag `required-boot-file` controls the warnings for two differences:

- The boot file gives an operator a different fixity from its module.
  An operator without a fixity declaration has the fixity `infixl 9`.
  The warning is at the operator in the boot file.
  To remove the warning, copy the fixity declaration of the module to the boot file.
- The module exports a name that the boot file does not have, and an importer uses this name for a different entity.
  If the import sees the full module, the name is ambiguous.
  The warning is at the first use of the name in the importer.
  To remove the warning, add an import list to the `SOURCE` import, or use a qualified name.

```haskell
-- Pretty.hs
infixl 6 <+>

-- Pretty.hs-boot has no fixity declaration, thus <+> is infixl 9 for a SOURCE import.
(<+>) :: Doc -> Doc -> Doc
```

A boot file usually exports fewer names than its module.
This difference alone gives no warning.

The check has these limits:

- If an importer exports `module M` for a `SOURCE` import of `M`, AIHC does not examine the modules that import this importer.
- AIHC does not compare the names that `RebindableSyntax` takes from the scope.

## Incomplete patterns

The flag `incomplete-patterns` controls the check of these matches:

- The equations of a function, and the clauses of `case`, `\case`, and `\cases`.
- The guards of an equation, a clause, or a pattern binding.
- The guards of a multi-way `if`.

The message gives a maximum of four examples of values that no clause accepts.
AIHC uses the location that GHC uses.

As GHC does, the check uses these facts:

- The type of the matched value. For example, some constructors of a GADT are not possible for a type.
- The clauses of the matches around a match. An inner match does not have to repeat an outer clause.
- The patterns of a lambda expression and of a `do` statement, for the code after them.
- The bindings of the `where` clause of the match, such as `otherwise = True`. The check does not use the bindings of a `let` expression.
- The strict fields of a constructor, and the types that have no value.
- The `COMPLETE` pragmas of the module and of each module that it imports, directly or indirectly.

AIHC gives a warning only if it is sure that the value is possible.
Thus these limits can hide a warning, but they cannot cause a false warning:

- The check follows a maximum of 30 different cases for each match. GHC has the same default limit.
- If AIHC cannot decide if a constructor is possible for a type, it gives no warning for that constructor.
  For example, this occurs for a type family that AIHC cannot reduce.
  It also occurs for a constructor with a class context, if a superclass of the class is a type equality.
- The flags `-Wincomplete-uni-patterns` and `-Woverlapping-patterns` of GHC have no effect at this time.
  Thus AIHC gives no warning for the pattern of a lambda expression or of a pattern binding.

## Warnings and the build cache

AIHC always finds all warnings of a local package, and it keeps them with the compiled modules.
The `-W` options only select which of these warnings AIHC shows.

Thus these statements are true:

- A change of the `-W` options does not compile a module again.
- AIHC shows the warnings of a module again when it uses the module from the cache.
- A build that fails because of `-Werror` keeps its compiled modules.
  Remove `-Werror`, and the next build uses them.

## Limits

- AIHC does not read warning options from the `ghc-options` field of a `.cabal` file.
- AIHC shows the warnings of the C preprocessor each time. The `-W` options do not control them.
