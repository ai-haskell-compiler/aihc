#!/usr/bin/env bash
# Compile each core library with -Wall -Werror and generate no code.
#
# Usage: scripts/check-core-libs-warnings.sh AIHC [ARGS...]
#
# AIHC is an aihc executable that this checkout built. Do not give the
# released aihc. The core libraries of this checkout are guaranteed to work
# only with the aihc of this checkout. Thus the script does not use the aihc
# on PATH, which is the released aihc in the development shell.
#
# A build of a project package gets the core libraries as standins, and
# aihc shows no warnings for a standin. `aihc install DIR` makes the
# library in DIR a local package. Thus aihc shows its warnings.
#
# Run the script from the directory that holds core-libs. AIHC reads the
# core libraries from that directory. AIHC_CORE_LIBS_ROOT can give another
# directory.
#
# The other arguments go to each `aihc install` command, for example --store
# and --build-root. Without them, the store and the build root are in
# .aihc-target/core-libs-warnings. The libraries then do not go into the
# default store. The script makes that store again on each run. Thus the
# store has only the entries of the given aihc and of the present sources.
# The aihc-play tests read that store.
#
# Each library and its dependencies have the level 0. Thus the store has one
# entry for each library, and no library compiles two times.
set -euo pipefail

if [ "$#" -eq 0 ]; then
  echo "Usage: $0 AIHC [ARGS...]" >&2
  echo "Give an aihc executable that this checkout built." >&2
  exit 2
fi
aihc="$1"
shift

if [ ! -d core-libs ]; then
  echo "Run $0 from the directory that holds core-libs." >&2
  exit 2
fi
export AIHC_CORE_LIBS_ROOT="${AIHC_CORE_LIBS_ROOT:-$PWD}"

if [ "$#" -eq 0 ]; then
  root=.aihc-target/core-libs-warnings
  rm -rf "$root/store"
  set -- --store "$root/store" --build-root "$root/build"
fi

status=0
for directory in core-libs/*/; do
  library="$(basename "$directory")"
  # aihc-data has the runtime files of the compiler. It is not a package.
  [ -f "$directory/$library.cabal" ] || continue
  echo "Check the warnings of $library"
  "$aihc" install "core-libs/$library" --no-code -O0 --dependency-optimization 0 -Wall -Werror "$@" || status=1
done
exit "$status"
