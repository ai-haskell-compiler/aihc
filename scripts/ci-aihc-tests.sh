#!/usr/bin/env bash
# Build aihc with the released aihc and run the checks that need the
# compiler that the release builds: the aihc, aihc-dev, and aihc-play test
# suites, the install of the other core libraries, the warnings of the core
# libraries, the self-compile, and the manual. GHC and Cabal are not used.
#
# CI runs this script in the `ci` dev shell:
#
#   nix develop .#ci --command scripts/ci-aihc-tests.sh build [BUNDLE]
#   nix develop .#ci --command scripts/ci-aihc-tests.sh shard NAME BUNDLE
#   nix develop .#ci --command scripts/ci-aihc-tests.sh all
#   nix develop .#ci --command scripts/ci-aihc-tests.sh manual SITE
#   nix develop .#linux-arm64 --command scripts/ci-aihc-tests.sh arm64-build BUNDLE ARM64-BUNDLE
#   nix develop .#ci --command scripts/ci-aihc-tests.sh arm64-tests ARM64-BUNDLE
#
# `build` builds aihc, aihc-dev, and the test suites of aihc, aihc-dev, and
# aihc-play.
# With BUNDLE, it also copies the executables that the shards use to the
# directory BUNDLE.
# `shard` runs one part of the checks with the executables in BUNDLE.
# The shards are the names in the list `shards` below.
# `all` builds and then runs all shards, one after the other.
# `manual` builds aihc-dev and then the manual in the directory SITE.
# `arm64-build` compiles aihc and its spec test suite for linux-arm64 on an
# AMD64 host. It uses the aihc in BUNDLE, and it writes to ARM64-BUNDLE. The
# host must run ARM64 programs: see scripts/register-qemu-arm64.sh.
# `arm64-tests` runs the tests of the linux-arm64 target on an ARM64 Linux
# host with the executables in ARM64-BUNDLE.
#
# AIHC_CI_COMPILER is the aihc executable that builds. If it is empty, the
# released aihc of the dev shell builds.
#
# AIHC_CI_CACHE is the directory of the aihc store, the build root, and the
# aihc cache of Hackage releases. The R2 build cache of aihc gives the
# compiled units of the local packages. Thus the released aihc compiles only
# the modules that a change affects.
set -euo pipefail

shards=(cli-build-1 cli-build-2 cli-splice cli-engine cli-install compiler grin self-compile other)

cache="${AIHC_CI_CACHE:-$PWD/.ci-cache}"
threads="${AIHC_CI_TEST_THREADS:-$(getconf _NPROCESSORS_ONLN)}"
root="$PWD"

case "$(uname -sm)" in
"Linux x86_64") target=linux-amd64 ;;
"Linux aarch64") target=linux-arm64 ;;
"Darwin arm64") target=apple-arm64 ;;
*)
  echo "aihc has no native target for this host." >&2
  exit 1
  ;;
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

# The executables that the shards use, as PACKAGE:KIND:NAME. A bundle names
# each one with dashes.
executables=(
  "aihc:exe:aihc"
  "aihc-dev:exe:aihc-dev"
  "aihc:test:spec"
  "aihc-dev:test:spec"
  "aihc:test:hackage-spec"
  "aihc:test:hackage-fetch-spec"
  "aihc:test:package-plan-spec"
  "aihc:test:json-spec"
  "aihc:test:fuzz-spec"
  "aihc-play:test:spec"
)

bundle_name() {
  echo "${1//:/-}"
}

# The build root of all aihc commands. aihc reuses the local packages
# between the commands, because the locks of aihc, aihc-dev, and aihc-play
# have the same versions. Keep the three locks the same: with other
# versions, each command compiles the local packages again over the output
# of the other.
build_root() {
  echo "$cache/build"
}

# The file that the released aihc writes for a component. Each build root
# has one directory for the target triple, for example amd64-linux-gnu.
component_path() {
  local package kind name root pattern
  IFS=: read -r package kind name <<<"$1"
  case "$kind" in
  exe)
    root="$(build_root)"
    pattern="*/bin/$name"
    ;;
  test)
    root="$(build_root)"
    pattern="*/test-bin/$package/$name"
    ;;
  esac
  find "$root" -mindepth 3 -maxdepth 4 -type f -path "$pattern" -print -quit
}

# `aihc test` builds each test suite of a package and then runs it. With
# --list-tests, each suite writes only the names of its tests and runs none.
# The names go to a file, because the list is long.
build_test_suites() {
  local package="$1"
  shift
  # `step` runs this function in a condition, where `set -e` has no effect.
  # Thus, the command returns on a failure. Without the return, a test suite
  # that does not compile leaves the executable of an earlier build in the
  # build root, and the shards run that executable.
  aihc test "$package" "$@" --build-root "$(build_root)" \
    --test-option=--list-tests >"$work/$package-tests.txt" || return 1
  wc -l "$work/$package-tests.txt"
}

# Set the cache and the options of the aihc commands that build with the
# store and the build root in the cache.
prepare_build() {
  if [ -n "${AIHC_CI_COMPILER:-}" ]; then
    mkdir -p "$work/compiler"
    install -m 755 "$AIHC_CI_COMPILER" "$work/compiler/aihc"
    export PATH="$work/compiler:$PATH"
  fi
  aihc --version
  mkdir -p "$cache"
  cache="$(cd "$cache" && pwd)"
  # The aihc cache keeps the Hackage releases of the lock.
  export XDG_CACHE_HOME="$cache/xdg"
  # Use the same options for each aihc command. Then the commands share the
  # store and the build root.
  # AIHC_CI_OPTIMIZATION is the optimization level. The tests run the
  # compiler that this build makes, and at -O0 that compiler is 10 to 20
  # times slower than at -O1.
  # -Wall -Werror makes each warning of the local packages an error. The
  # warning options do not change the compiled modules. Thus the commands
  # still share the store and the build root.
  # The released aihc runs on one capability by default. +RTS -N gives it
  # all processors. GHCRTS does not change the default.
  aihc_flags=(--locked --target "$target" --store "$cache/store" -O "${AIHC_CI_OPTIMIZATION:-1}" -Wall -Werror +RTS -N -RTS)
}

build() {
  local bundle="${1:-}"
  prepare_build
  summary_header "aihc build"
  local package
  for package in aihc aihc-dev; do
    step "Build $package" aihc build "$package" "${aihc_flags[@]}" --build-root "$(build_root)"
  done
  for package in aihc aihc-dev aihc-play; do
    step "Build the $package test suites" build_test_suites "$package" "${aihc_flags[@]}"
  done
  if [ -n "$bundle" ]; then
    mkdir -p "$bundle"
    local component
    for component in "${executables[@]}"; do
      cp "$(component_path "$component")" "$bundle/$(bundle_name "$component")"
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
  # The released aihc cannot run this suite, because the core libraries work
  # only with the aihc of the same checkout.
  GHCRTS="-N$threads -A64m" "$aihc" test core-libs/aihc-heap --ignore-project --lint --store "$store" --build-root "$store-heap-test" --target "$target" || return 1
  test -z "$(find "$store" -type f -name 'core.bad' -print -quit)"
}

# Compile aihc and all its dependencies with the aihc of this build. The
# released aihc makes that compiler. Thus the build job does not find a
# program in aihc or in a dependency that only the new compiler rejects.
#
# The level is -O0, because it is the fastest. The Self-Compile workflow
# checks a self-compile at -O2 each day. The caches are off and the store is
# new. Thus the new compiler compiles each module. For the same reason, the
# dependencies also have the level 0 and not their default level.
self_compile() {
  local aihc="$1" directory="$2"
  # `step` runs this function in a condition, where `set -e` has no effect.
  # Thus, each command returns on a failure.
  AIHC_CACHE=off "$aihc" build exe:aihc --locked --target "$target" -O 0 --dependency-optimization 0 \
    --store "$directory/store" --build-root "$directory/build" -o "$directory/bin" \
    +RTS "-N$threads" -RTS || return 1
  # The compiler that the new aihc made must start.
  "$directory/bin/aihc" --version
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
# The build tests are the longest part. Thus two shards divide them by the
# first letter of the test or group name, and a new test goes into one of
# them automatically. The second part has the longest test ("reuses the
# modules that import a store package"). The first part has the two tests
# that make their own --lto stores.
# shellcheck disable=SC2016
spec_pattern() {
  case "$1" in
  cli-build-1) echo '$2 == "spec" && $4 == "build" && $5 != "splices" && $5 < "r"' ;;
  cli-build-2) echo '$2 == "spec" && $4 == "build" && $5 != "splices" && $5 >= "r"' ;;
  cli-splice) echo '$2 == "spec" && $4 == "build" && $5 == "splices"' ;;
  cli-engine) echo '$2 == "spec" && $4 == "install" && $5 == "engine"' ;;
  cli-install) echo '$2 == "spec" && $4 != "build" && !($4 == "install" && $5 == "engine")' ;;
  compiler) echo '$2 != "spec" && $2 != "grin-spec"' ;;
  grin) echo '$2 == "grin-spec"' ;;
  *) return 1 ;;
  esac
}

# Build aihc-dev with the store and the build root in the cache, and then
# build the manual with it in the directory SITE. The released aihc
# compiles only the modules that changed after the build of the cache. The
# documentation workflows use this command.
manual() {
  local site="$1"
  prepare_build
  summary_header "aihc manual"
  step "Build aihc-dev" aihc build aihc-dev "${aihc_flags[@]}" --build-root "$(build_root)" || return 1
  local aihc_dev
  aihc_dev="$(component_path aihc-dev:exe:aihc-dev)"
  # aihc-dev reads the core libraries and the runtime files of aihc from the
  # source tree.
  export AIHC_CORE_LIBS_ROOT="$root"
  step "Build the manual" build_manual "$aihc_dev" || return 1
  rm -rf "$site"
  cp -R "$work/site" "$site"
}

shard() {
  local name="$1" bundle="$2"
  bundle="$(cd "$bundle" && pwd)"
  # The executables read the core libraries and the runtime files of aihc
  # from the source tree.
  export AIHC_CORE_LIBS_ROOT="$root"
  summary_header "aihc tests: $name"
  local pattern status=0
  if pattern="$(spec_pattern "$name")"; then
    step "Run the aihc tests ($name)" run_suite "$bundle" aihc:test:spec bin/aihc --pattern "$pattern" || status=1
    return "$status"
  fi
  if [ "$name" = self-compile ]; then
    # Use the Hackage downloads of the build job.
    mkdir -p "$cache"
    XDG_CACHE_HOME="$(cd "$cache" && pwd)/xdg"
    export XDG_CACHE_HOME
    step "Compile aihc with the aihc of this build" self_compile "$bundle/aihc-exe-aihc" "$work/self-compile" || status=1
    return "$status"
  fi
  if [ "$name" != other ]; then
    echo "Unknown shard: $name" >&2
    return 2
  fi
  # The manual does not need the other steps, so it runs at the same time.
  build_manual "$bundle/aihc-dev-exe-aihc-dev" >"$work/manual.log" 2>&1 &
  local manual_pid=$!
  step "Run the aihc dev tests" run_suite "$bundle" aihc-dev:test:spec bin/aihc-dev || status=1
  # The test suites of the hackage, hackage-fetch, package-plan, json, and
  # fuzz libraries.
  local library
  for library in hackage hackage-fetch package-plan json fuzz; do
    step "Run the aihc $library tests" run_suite "$bundle" "aihc:test:$library-spec" bin/aihc || status=1
  done
  step "Install the other core libraries" install_core_libraries "$bundle/aihc-exe-aihc" "$work/store" || status=1
  # The aihc of this build compiles each core library with -Wall -Werror.
  # The released aihc does not, because the core libraries work only with
  # the aihc of the same checkout.
  step "Check the warnings of the core libraries" scripts/check-core-libs-warnings.sh "$bundle/aihc-exe-aihc" \
    --target "$target" --store "$work/warnings-store" --build-root "$work/warnings-build" || status=1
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

# No release has an aihc for linux-arm64, so the aihc of this build compiles
# the executables on an AMD64 host. The caches are off, because the compiler
# is new in each run. The level is -O0, because it is the fastest.
arm64_build() {
  local bundle="$1" output="$2"
  mkdir -p "$output" "$cache"
  bundle="$(cd "$bundle" && pwd)"
  output="$(cd "$output" && pwd)"
  cache="$(cd "$cache" && pwd)"
  # Use the Hackage downloads of the build job.
  export XDG_CACHE_HOME="$cache/xdg"
  export AIHC_CORE_LIBS_ROOT="$root"
  export AIHC_CACHE=off
  local aihc="$bundle/aihc-exe-aihc"
  local flags=(--locked --target linux-arm64 --store "$work/store" --build-root "$work/build" -O 0 +RTS "-N$threads" -RTS)
  summary_header "aihc build (linux-arm64)"
  step "Compile aihc" "$aihc" build exe:aihc "${flags[@]}" -o "$output"
  # `aihc test` also runs the suite. QEMU lists the names of the tests.
  step "Compile the spec test suite" "$aihc" test aihc:test:spec "${flags[@]}" --test-option=--list-tests >"$work/spec-tests.txt"
  wc -l "$work/spec-tests.txt"
  cp "$work"/build/*/test-bin/aihc/spec "$output/aihc-test-spec"
  ls -l "$output"
}

# The executables name the C library that the AMD64 host used for the link.
# Give them the same libraries of this host.
use_host_libraries() {
  local loader libraries
  loader="$(cat "$NIX_CC/nix-support/dynamic-linker")"
  libraries="$(dirname "$loader"):$(dirname "$("$CC" -print-file-name=libstdc++.so.6)"):$LIBRARY_PATH"
  patchelf --set-interpreter "$loader" --set-rpath "$libraries" "$@"
}

# Compile one example to a link bundle, as the cross-examples packages of
# Nix do. See scripts/link-and-run-example-bundles.sh for the files.
compile_example() {
  local aihc="$1" store="$2" bundles="$3" name="$4"
  local bundle="$bundles/$name"
  mkdir -p "$bundle"
  cp -R "examples/$name" "$bundle/example"
  if "$aihc" build "examples/$name/Main.hs" --source-dir "examples/$name" --target "$target" \
    --store "$store" --build-root "$bundle/build" --no-link --output "$bundle/link" >"$bundle/compile.log" 2>&1; then
    echo ok >"$bundle/status"
  else
    echo compile-failed >"$bundle/status"
    cat "$bundle/compile.log"
  fi
  rm -rf "$bundle/build"
}

# Compile the examples with the aihc for this host, and then link and run
# them. Four examples use Hackage packages, and this function skips them.
# The sources of aihc use the same packages.
run_examples() {
  local aihc="$1" store="$2" bundles="$work/examples"
  mkdir -p "$bundles"
  echo "$target" >"$bundles/target"
  local example name
  for example in examples/*/; do
    name="$(basename "$example")"
    case "$name" in
    bytestring | containers | pretty | text) continue ;;
    esac
    while [ "$(jobs -rp | wc -l)" -ge "$threads" ]; do
      wait -n || return 1
    done
    compile_example "$aihc" "$store" "$bundles" "$name" &
  done
  wait || return 1
  scripts/link-and-run-example-bundles.sh "$bundles" "$work/example-results" || {
    find "$work/example-results" \( -name '*.diff' -o -name link.log \) -size +0 -exec tail -n +1 {} +
    return 1
  }
}

arm64_tests() {
  local bundle="$1" status=0
  bundle="$(cd "$bundle" && pwd)"
  export AIHC_CORE_LIBS_ROOT="$root"
  summary_header "aihc tests (linux-arm64)"
  use_host_libraries "$bundle/aihc" "$bundle/aihc-test-spec"
  "$bundle/aihc" --version
  # The fixtures of the target, the runtime tests, and the loader of the
  # repl. The other shards run the tests that do not depend on the target.
  # shellcheck disable=SC2016
  step "Run the linux-arm64 tests" run_suite "$bundle" aihc:test:spec bin/aihc \
    --pattern '$4 == "aihc-linux-arm64" || $2 == "native-spec" || /in one native engine/' || status=1
  step "Install aihc-base" "$bundle/aihc" install core-libs/aihc-base --store "$work/store" --immutable --lint --target "$target" \
    +RTS "-N$threads" -RTS || return 1
  step "Run the examples" run_examples "$bundle/aihc" "$work/store" || status=1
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
manual)
  manual "$2"
  ;;
arm64-build)
  arm64_build "$2" "$3"
  ;;
arm64-tests)
  arm64_tests "$2"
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
