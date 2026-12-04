#!/usr/bin/env bash
# Build aihc with Cabal and run the checks that need the compiler that GHC
# builds: the aihc and aihc-play test suites, the install of the other core
# libraries, and the manual.
#
# CI runs this script in the `ci` dev shell:
#
#   nix develop .#ci --command scripts/ci-cabal-tests.sh build [BUNDLE]
#   nix develop .#ci --command scripts/ci-cabal-tests.sh shard NAME BUNDLE
#   nix develop .#ci --command scripts/ci-cabal-tests.sh all
#
# `build` builds aihc and aihc-play. With BUNDLE, it also copies the
# executables that the shards use to the directory BUNDLE.
# `shard` runs one part of the checks with the executables in BUNDLE.
# The shards are the names in the list `shards` below.
# `all` builds and then runs all shards, one after the other.
#
# AIHC_CI_CACHE is the directory of the Cabal store and the build directory.
# Keep this directory between runs. Then Cabal and GHC compile only the
# modules that a change affects.
set -euo pipefail

shards=(cli-build cli-engine cli-install compiler grin other)

cache="${AIHC_CI_CACHE:-$PWD/.ci-cache}"
threads="${AIHC_CI_TEST_THREADS:-$(getconf _NPROCESSORS_ONLN)}"
root="$PWD"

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

summary_header() {
  summary "### $1"
  summary ""
  summary "| Step | Seconds |"
  summary "| --- | --- |"
}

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
  if [ "$result" -ne 0 ]; then
    echo "::error::$name failed."
  fi
  return "$result"
}

# The executables that the shards use. A bundle names each one with dashes.
executables=(
  "aihc:exe:aihc"
  "aihc:exe:aihc-dev"
  "aihc:test:spec"
  "aihc:test:dev-spec"
  "aihc-play:test:spec"
)

bundle_name() {
  echo "${1//:/-}"
}

build() {
  local bundle="${1:-}"
  mkdir -p "$cache"
  cache="$(cd "$cache" && pwd)"
  export CABAL_DIR="$cache/cabal"
  # Use the same flags for each Cabal command. A different flag configures
  # the packages again.
  local cabal_flags=(--builddir "$cache/dist-newstyle" --ghc-options=-Werror)
  summary_header "Cabal build"
  step "Update the package index" cabal update
  # `tests: True` in cabal.project adds the test suites to the targets.
  step "Build aihc and aihc-play" cabal build -v1 "${cabal_flags[@]}" aihc aihc-play
  if [ -n "$bundle" ]; then
    mkdir -p "$bundle"
    local component
    for component in "${executables[@]}"; do
      cp "$(cabal list-bin -v0 "${cabal_flags[@]}" "$component")" "$bundle/$(bundle_name "$component")"
    done
    du -sh "$bundle"
  fi
}

# Run one test executable from its package directory. The suites find the
# repository root and their fixtures from there.
run_suite() {
  local bundle="$1" component="$2" directory="$3"
  shift 3
  local executable
  executable="$bundle/$(bundle_name "$component")"
  (cd "$root/$directory" && "$executable" --hide-successes --hide-progress --ansi-tricks false \
    --num-threads "$threads" "$@" +RTS "-N$threads" -A64m -RTS)
}

# Install the core libraries that the tests do not install. The install
# lints each module, and the checks find the expected outputs. The store
# gets aihc-base too, and the aihc-play tests use it.
install_core_libraries() {
  local aihc="$1" store="$2"
  local library
  # `step` runs this function in a condition, where `set -e` has no effect.
  # Thus, each command returns on a failure.
  for library in aihc-template-haskell aihc-heap; do
    GHCRTS="-N$threads -A64m" "$aihc" install "core-libs/$library" --store "$store" --immutable --keep-core --lint --target "$target" || return 1
  done
  test -n "$(find "$store" -path '*/Language/Haskell/TH/core.fc' -print -quit)" || return 1
  test -n "$(find "$store" -path '*/GHC/Internal/TH/Syntax/GHC.Internal.TH.Syntax.o' -print -quit)" || return 1
  test -s "$(find "$store" -path '*/lib/libaihc-template-haskell.a' -print -quit)" || return 1
  test -n "$(find "$store" -path '*/GHC/Exts/Heap/core.fc' -print -quit)" || return 1
  test -s "$(find "$store" -path '*/lib/libaihc-heap.a' -print -quit)" || return 1
  test -z "$(find "$store" -type f -name 'core.bad' -print -quit)"
}

# Compile the pipeline examples and build the manual. The build fails on
# each warning.
build_manual() {
  local aihc_dev="$1"
  cp -R docs/aihc-manual "$work/manual"
  rm -rf "$work/manual/generated"
  "$aihc_dev" pipeline-examples docs/aihc-manual/pipeline-examples --output "$work/manual/generated"
  (cd "$work/manual" && mkdocs build --strict --config-file mkdocs.yml --site-dir "$work/site")
}

# Each pattern selects one part of the aihc spec suite. Together, the
# patterns select each test exactly one time, also a test in a new group.
# The patterns are awk expressions for tasty, not shell expressions.
# shellcheck disable=SC2016
spec_pattern() {
  case "$1" in
  cli-build) echo '$2 == "spec" && $4 == "build"' ;;
  cli-engine) echo '$2 == "spec" && $4 == "install" && $5 == "engine"' ;;
  cli-install) echo '$2 == "spec" && $4 != "build" && !($4 == "install" && $5 == "engine")' ;;
  compiler) echo '$2 != "spec" && $2 != "grin-spec"' ;;
  grin) echo '$2 == "grin-spec"' ;;
  *) return 1 ;;
  esac
}

shard() {
  local name="$1" bundle="$2"
  bundle="$(cd "$bundle" && pwd)"
  # The executables read the data files of aihc from the source tree.
  export aihc_datadir="$root/bin/aihc"
  summary_header "Cabal tests: $name"
  local pattern status=0
  if pattern="$(spec_pattern "$name")"; then
    step "Run the aihc tests ($name)" run_suite "$bundle" aihc:test:spec bin/aihc --pattern "$pattern" || status=1
    return "$status"
  fi
  if [ "$name" != other ]; then
    echo "Unknown shard: $name" >&2
    return 2
  fi
  # The manual does not need the other steps, so it runs at the same time.
  build_manual "$bundle/aihc-exe-aihc-dev" >"$work/manual.log" 2>&1 &
  local manual_pid=$!
  step "Run the aihc dev tests" run_suite "$bundle" aihc:test:dev-spec bin/aihc || status=1
  step "Install the other core libraries" install_core_libraries "$bundle/aihc-exe-aihc" "$work/store" || status=1
  # The aihc-play tests read the bundle of a store with aihc-base.
  export AIHC_PLAY_STORE="$work/store"
  step "Run the aihc-play tests" run_suite "$bundle" aihc-play:test:spec bin/aihc-play || status=1
  local result=0
  wait "$manual_pid" || result=$?
  echo "::group::Build the manual"
  cat "$work/manual.log"
  echo "::endgroup::"
  if [ "$result" -ne 0 ]; then
    echo "::error::Build the manual failed."
    status=1
  fi
  return "$status"
}

command="${1:-all}"
case "$command" in
build)
  build "${2:-}"
  ;;
shard)
  shard "$2" "$3"
  ;;
all)
  build "$work/bundle"
  status=0
  for name in "${shards[@]}"; do
    shard "$name" "$work/bundle" || status=1
  done
  exit "$status"
  ;;
*)
  echo "Unknown command: $command" >&2
  exit 2
  ;;
esac
