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

# The tasty pattern of the tests that `just check` runs. It leaves out the
# groups that build, link, and run many programs, and the other slowest tests.
# CI runs all tests: see scripts/ci-aihc-tests.sh. `just test` does too.
# The spec group is out as a whole. If one of its tests runs, the group makes
# its seeded stores first, and that takes longer than its fast tests.
fast_tests := '!($2 == "spec" || $4 == "optimizer growth" || $4 == "native runtime" || $4 == "generational collector fuzz" || $4 == "callback source fixtures" || /heap snapshots through Lir/ || /programs through Lir/ || /cull keeps each edge/)'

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

# Run the local check: format, C lint, the warnings of the core libraries, then the fast tests
# CI also runs the slow tests. Use `just test` to run all tests locally.
# The manual is not part of this check. CI builds it with `scripts/ci-aihc-tests.sh`.
check:
  nix build .#aihc-grammars --no-link
  nix build .#vscode-lir --no-link
  nix develop --quiet --command bash -c 'set -o pipefail; scripts/repository-files.sh "*.cabal" | xargs -0 -r -n 1 cabal-gild --mode check --input'
  nix develop --quiet --command bash -c 'find components tooling bin core-libs scripts test -type f \( -name "*.c" -o -name "*.h" \) -not -path "*/dist-newstyle/*" -not -path "*/.aihc-target/*" -not -path "*/test/Test/Fixtures/*" -not -path "*/generated/*" -print0 | xargs -0 -r clang-format --dry-run --Werror'
  nix develop --quiet --command scripts/clang-tidy-all.sh
  nix develop --quiet --command scripts/update-wit-bindings.sh --check
  just core-libs-warnings
  TASTY_HEDGEHOG_TESTS=1000 {{aihc_test}} --test-option=--pattern --test-option='{{fast_tests}}'

# Build aihc from this checkout. Then compile each core library with it, with -Wall -Werror.
# Then run the test suite of aihc-heap, which is not a package of cabal.project.
# The core libraries work only with the aihc of this checkout, not with the released aihc.
core-libs-warnings:
  nix develop --quiet --command bash -c 'set -euo pipefail; aihc build aihc --locked -O1 {{aihc_warnings}} --executable aihc -o .aihc-target/core-libs-warnings/bin >&2; scripts/check-core-libs-warnings.sh .aihc-target/core-libs-warnings/bin/aihc; AIHC_CORE_LIBS_ROOT="$PWD" .aihc-target/core-libs-warnings/bin/aihc test core-libs/aihc-heap --ignore-project --lint --store .aihc-target/core-libs-tests/store --build-root .aihc-target/core-libs-tests/build'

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

# Print if the work tree is better than REFERENCE for the optimization level LEVEL.
# LEVEL is O0, O1, O2, Os, or all. Use `all` only as the last check of the work.
# The default REFERENCE is the merge base of HEAD and origin/main.
# docs/optimization-levels.md gives the score and the rule.
# Usage: just opt-score LEVEL [REFERENCE] [--nix-build] [--quick] [--bench ID] [--markdown]
[positional-arguments]
opt-score *ARGS:
  scripts/opt-score.sh "$@"

# Compile each package of a Stackage snapshot with the aihc of this checkout at -O2.
# The script posts a summary to issue #4305. Give --help to see the options.
# Usage: just stackage [--snapshot lts-25] [-j N] [--packages NAME...] [--no-post]
#
# With a command, build aihc-dev and run `aihc-dev stackage COMMAND`, the
# benchmark of docs/stackage-benchmark.md. The two forms use the
# shell with the preprocessors and the C libraries of the packages.
# Usage: just stackage prepare|parse|resolve|typecheck|desugar|optimize|codegen [ARGS]
[positional-arguments]
stackage *ARGS:
  #!/usr/bin/env bash
  set -euo pipefail
  case "${1:-}" in
    "" | -*) exec nix develop .#stackage --quiet --command python3 scripts/stackage-build.py "$@" ;;
  esac
  nix develop --quiet --command aihc build aihc-dev --locked -O1 {{aihc_warnings}} --executable aihc-dev -o .aihc-target/bin >&2
  exec nix develop .#stackage --quiet --command .aihc-target/bin/aihc-dev stackage "$@"

# Download the published corpus of `just stackage prepare`, or publish the corpus of this checkout to R2.
# Usage: just stackage-corpus download|publish [SNAPSHOT]
[positional-arguments]
stackage-corpus *ARGS:
  nix develop .#stackage --quiet --command scripts/stackage-corpus.sh "$@"

# Compare the parser, name resolution, and the type checker of released versions of AIHC.
# Get the corpus with `just stackage-corpus download` first. Give --help to see the options.
# Usage: just stackage-releases [RELEASE...] [--package NAME...] [--rounds N]
[positional-arguments]
stackage-releases *ARGS:
  nix develop .#stackage --quiet --command python3 scripts/stackage-releases.py "$@"

# Regenerate the committed Unicode tables from pinned UCD inputs.
generate-unicode:
  nix run .#generate-unicode

# Verify that the committed Unicode tables match the generator and pinned UCD.
check-unicode:
  nix run .#check-unicode
