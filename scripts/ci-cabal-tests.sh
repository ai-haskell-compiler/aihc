#!/usr/bin/env bash
# Build aihc with Cabal and run the checks that need the compiler that GHC
# builds: the aihc and aihc-play test suites, the install of the other core
# libraries, and the manual.
#
# CI runs this script in the `ci` dev shell:
#
#   nix develop .#ci --command scripts/ci-cabal-tests.sh [--build-only]
#
# With --build-only, the script only builds. CI uses it to save the build
# cache on main.
#
# AIHC_CI_CACHE is the directory of the Cabal store and the build directory.
# Keep this directory between runs. Then Cabal and GHC compile only the
# modules that a change affects.
set -euo pipefail

cache="${AIHC_CI_CACHE:-$PWD/.ci-cache}"
threads="${AIHC_CI_TEST_THREADS:-$(getconf _NPROCESSORS_ONLN)}"
build_only=false
if [ "${1:-}" = "--build-only" ]; then
  build_only=true
fi
mkdir -p "$cache"
cache="$(cd "$cache" && pwd)"
export CABAL_DIR="$cache/cabal"

# Use the same flags for each Cabal command. A different flag configures
# the packages again.
cabal_flags=(--builddir "$cache/dist-newstyle" --ghc-options=-Werror)

case "$(uname -sm)" in
"Linux x86_64") target=linux-amd64 ;;
"Darwin arm64") target=apple-arm64 ;;
*) target=llvm ;;
esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

summary() {
  if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
    echo "$1" >>"$GITHUB_STEP_SUMMARY"
  fi
}

summary "### Cabal build and tests"
summary ""
summary "| Step | Seconds |"
summary "| --- | --- |"

# Run one step and write its duration.
step() {
  local name="$1"
  shift
  local start=$SECONDS
  local result=0
  echo "::group::$name"
  "$@" || result=$?
  echo "::endgroup::"
  echo "$name: $((SECONDS - start)) s"
  summary "| $name | $((SECONDS - start)) |"
  return "$result"
}

step "Update the package index" cabal update
# `tests: True` in cabal.project adds the test suites to the targets.
step "Build aihc and aihc-play" cabal build -v1 "${cabal_flags[@]}" aihc aihc-play
if [ "$build_only" = true ]; then
  exit 0
fi

aihc="$(cabal list-bin -v0 "${cabal_flags[@]}" aihc:exe:aihc)"
aihc_dev="$(cabal list-bin -v0 "${cabal_flags[@]}" aihc:exe:aihc-dev)"

# Install the core libraries that the tests do not install. The install
# lints each module, and the checks find the expected outputs.
install_core_libraries() {
  local store="$work/store"
  local library
  export GHCRTS="-N4 -A64m"
  for library in aihc-template-haskell aihc-heap; do
    "$aihc" install "core-libs/$library" --store "$store" --immutable --keep-core --lint --target "$target"
  done
  test -n "$(find "$store" -path '*/Language/Haskell/TH/core.fc' -print -quit)"
  test -n "$(find "$store" -path '*/GHC/Internal/TH/Syntax/GHC.Internal.TH.Syntax.o' -print -quit)"
  test -s "$(find "$store" -path '*/lib/libaihc-template-haskell.a' -print -quit)"
  test -n "$(find "$store" -path '*/GHC/Exts/Heap/core.fc' -print -quit)"
  test -s "$(find "$store" -path '*/lib/libaihc-heap.a' -print -quit)"
  test -z "$(find "$store" -type f -name 'core.bad' -print -quit)"
}

# Compile the pipeline examples and build the manual. The build fails on
# each warning.
build_manual() {
  cp -R docs/aihc-manual "$work/manual"
  rm -rf "$work/manual/generated"
  "$aihc_dev" pipeline-examples docs/aihc-manual/pipeline-examples --output "$work/manual/generated"
  (cd "$work/manual" && mkdocs build --strict --config-file mkdocs.yml --site-dir "$work/site")
}

# These two steps do not use Cabal, so they run at the same time as the
# aihc tests. Two Cabal commands must not use one build directory at a time.
start=$SECONDS
install_core_libraries >"$work/core-libraries.log" 2>&1 &
core_libraries_pid=$!
build_manual >"$work/manual.log" 2>&1 &
manual_pid=$!

status=0
test_flags=(
  --test-show-details=direct
  --test-options="--hide-successes --hide-progress --ansi-tricks false --num-threads $threads +RTS -N$threads -A64m -RTS"
)
step "Run the aihc tests" cabal test -v1 "${cabal_flags[@]}" aihc "${test_flags[@]}" || status=1

# Wait for one background step and show its log.
finish() {
  local name="$1" pid="$2" log="$3"
  local result=0
  wait "$pid" || result=$?
  echo "::group::$name"
  cat "$log"
  echo "::endgroup::"
  if [ "$result" -ne 0 ]; then
    echo "::error::$name failed."
  fi
  return "$result"
}

finish "Install the other core libraries" "$core_libraries_pid" "$work/core-libraries.log" || status=1
finish "Build the manual" "$manual_pid" "$work/manual.log" || status=1
summary "| Core libraries and manual, at the same time as the aihc tests | $((SECONDS - start)) |"

# The aihc-play tests read the bundle of a store with aihc-base. The core
# library install above put aihc-base in its store.
export AIHC_PLAY_STORE="$work/store"
step "Run the aihc-play tests" cabal test -v1 "${cabal_flags[@]}" aihc-play "${test_flags[@]}" || status=1

exit "$status"
