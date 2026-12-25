# Test runner for aihc project
# See https://just.systems for Just documentation

# The released aihc of the dev shell builds and tests the project. At -O0,
# the compiler under test is 10 to 20 times slower, so the tests use -O1.
# Each command uses the same flags, so the commands share the build root.
# The core libraries with test suites have no aihc.lock, so the test
# commands do not give --locked.
# -Wall -Werror makes each warning of the local packages an error.
# AIHC_SPEC_PARTS=on runs the aihc spec suite in two processes, so that the
# suite uses more of the cores (see bin/aihc/test/Spec.hs).
aihc_warnings := "-Wall -Werror"
aihc_test := "nix develop --quiet --command aihc test all -O1 " + aihc_warnings + " --test-option=--hide-successes"

# Run all tests with hidden successes (1000 Hedgehog tests per property)
test:
  TASTY_HEDGEHOG_TESTS=1000 TASTY_HEDGEHOG_SHRINKS=10000 AIHC_SPEC_PARTS=on {{aihc_test}}

# Replay a specific Hedgehog test case
# Usage: just replay "<replay-string>"
# The token skips to the case number of the failure. If the case number is
# more than the test count, Hedgehog runs no case and the property passes.
# Thus, give the largest test count of the recipes below.
replay ARGUMENT:
  TASTY_HEDGEHOG_TESTS=10000 {{aihc_test}} --test-option=--pattern --test-option=properties --test-option='--hedgehog-replay={{ARGUMENT}}'

# Run Hedgehog with 10000 tests in a loop until failure
hedgehog:
  while true; do just hedgehog1 || break; done

hedgehog1:
  TASTY_HEDGEHOG_TESTS=10000 TASTY_HEDGEHOG_SHRINKS=1000000 {{aihc_test}}

# Auto-format Nix, Cabal, and C files (Nix and Cabal files come from scripts/repository-files.sh, so other worktrees and the benchmarks submodule are excluded)
fmt:
  nix develop --quiet --command bash -c 'set -o pipefail; scripts/repository-files.sh "*.nix" | xargs -0 -r alejandra || exit 1; scripts/repository-files.sh "*.cabal" | xargs -0 -r -n 1 cabal-gild --mode format --io || exit 1; find components tooling bin core-libs scripts test -type f \( -name "*.c" -o -name "*.h" \) -not -path "*/dist-newstyle/*" -not -path "*/.aihc-target/*" -not -path "*/test/Test/Fixtures/*" -not -path "*/generated/*" -print0 | xargs -0 -r clang-format -i'

# Run full CI check: format, C lint, the warnings of the core libraries, then tests
# The manual is not part of this check. CI builds it with `scripts/ci-aihc-tests.sh`.
check:
  nix build .#aihc-grammars --no-link
  nix build .#vscode-lir --no-link
  nix develop --quiet --command bash -c 'set -o pipefail; scripts/repository-files.sh "*.cabal" | xargs -0 -r -n 1 cabal-gild --mode check --input'
  nix develop --quiet --command bash -c 'find components tooling bin core-libs scripts test -type f \( -name "*.c" -o -name "*.h" \) -not -path "*/dist-newstyle/*" -not -path "*/.aihc-target/*" -not -path "*/test/Test/Fixtures/*" -not -path "*/generated/*" -print0 | xargs -0 -r clang-format --dry-run --Werror'
  nix develop --quiet --command scripts/clang-tidy-all.sh
  nix develop --quiet --command scripts/update-wit-bindings.sh --check
  just core-libs-warnings
  just core-libs-test
  TASTY_HEDGEHOG_TESTS=1000 AIHC_SPEC_PARTS=on {{aihc_test}}

# Build aihc from this checkout. Then compile each core library with it, with -Wall -Werror.
# The core libraries work only with the aihc of this checkout, not with the released aihc.
core-libs-warnings:
  nix develop --quiet --command bash -c 'set -euo pipefail; aihc build aihc --locked -O1 {{aihc_warnings}} --executable aihc -o .aihc-target/core-libs-warnings/bin >&2; scripts/check-core-libs-warnings.sh .aihc-target/core-libs-warnings/bin/aihc'

# Test aihc-template-haskell with the aihc of this checkout. Run `just core-libs-warnings` first, because it builds that aihc.
core-libs-test:
  AIHC_CORE_LIBS_ROOT="$PWD" nix develop --quiet --command .aihc-target/core-libs-warnings/bin/aihc test core-libs/aihc-template-haskell -O1 --store .aihc-target/core-libs-test/store --build-root .aihc-target/core-libs-test/build

# Preview the manual at http://127.0.0.1:8000/.
docs: docs-examples
  AIHC_HIGHLIGHT="$(nix build --no-link --print-out-paths .#aihc-grammars)/bin/aihc-highlight" nix develop --quiet --command bash -c 'cd docs/aihc-manual && mkdocs serve'

# Compile the pipeline examples of the manual with the local compiler.
docs-examples:
  just aihc-dev pipeline-examples docs/aihc-manual/pipeline-examples --output docs/aihc-manual/generated

# Build aihc-dev with the aihc of the dev shell, then run it with ARGS.
# Usage: just aihc-dev fuzz replay "<property>" "<seed>"
[positional-arguments]
aihc-dev *ARGS:
  nix develop --quiet --command bash -c 'set -euo pipefail; aihc build aihc-dev --locked -O1 {{aihc_warnings}} --executable aihc-dev -o .aihc-target/bin >&2; exec .aihc-target/bin/aihc-dev "$@"' aihc-dev "$@"

# Build the microhs-self-compile benchmark at -O2 and print the time of each step of its link.
# Without COMPILER, build the aihc of this checkout at -O1 and use it.
# Usage: just bench-o2 [COMPILER]
[positional-arguments]
bench-o2 *COMPILER:
  nix develop --quiet --command scripts/bench-o2.sh "$@"

# Compile each package of a Stackage snapshot with the aihc of this checkout at -O2.
# The script posts a summary to issue #4305. Give --help to see the options.
# Usage: just stackage [--snapshot lts-25] [-j N] [--packages NAME...] [--no-post]
[positional-arguments]
stackage *ARGS:
  nix develop .#stackage --quiet --command python3 scripts/stackage-build.py "$@"

# Regenerate the committed Unicode tables from pinned UCD inputs.
generate-unicode:
  nix run .#generate-unicode

# Verify that the committed Unicode tables match the generator and pinned UCD.
check-unicode:
  nix run .#check-unicode
