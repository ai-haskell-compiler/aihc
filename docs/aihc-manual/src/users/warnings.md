# Warnings

A warning tells you about code that compiles but is possibly incorrect.
AIHC uses the warning flag names of GHC.

## Which packages give warnings

AIHC shows warnings only for local packages.
A local package is a directory with a `.cabal` file, a package of `cabal.project`, or a main module.

AIHC shows no warnings for a package from Hackage.
You cannot change the code of such a package, so its warnings do not help you.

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

## Warning groups

A group name selects many flags at one time.
Each group contains the groups above it in this table.

| Group | Content |
| --- | --- |
| `default` | The warnings with a flag that AIHC shows when you give no `-W` option. |
| `extra` | The `default` group and the warnings of `-Wextra` in GHC. |
| `all` | The `extra` group and the warnings of `-Wall` in GHC. |
| `everything` | Each warning, with or without a flag. |

!!! note
    At this time, each warning flag of AIHC is in the `default` group.
    Thus `-Wextra` and `-Wall` show the same warnings as no option.

## Warning flags

AIHC gives these warnings at this time.

| Flag | Group | AIHC gives the warning when |
| --- | --- | --- |
| `deriving-defaults` | `default` | A `deriving` clause of a `newtype` has no strategy, and `DeriveAnyClass` and `GeneralizedNewtypeDeriving` are on at the same time. |
| `missing-methods` | `default` | An instance declaration does not define a class method that has no default. |
| `operator-whitespace-ext-conflict` | `default` | A prefix `$x` or `$$x` occurs while `TemplateHaskell` and `TemplateHaskellQuotes` are off, or a prefix `%x` occurs while `LinearTypes` is off. |
| No flag | Only `everything` | An `UNPACK` pragma has no effect, or AIHC cannot derive an instance that the code requests. AIHC shows these warnings by default. |

AIHC does not give the other warnings of GHC at this time.
If you give the name of such a flag, AIHC accepts the option, and the option has no effect.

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
- AIHC does not read warning options from an `OPTIONS_GHC` pragma.
- AIHC shows the warnings of the C preprocessor each time. The `-W` options do not control them.
