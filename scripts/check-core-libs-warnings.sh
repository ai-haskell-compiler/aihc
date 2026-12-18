#!/usr/bin/env bash
# Compile each core library with -Wall -Werror and generate no code.
#
# A build of a project package gets the core libraries as standins, and
# aihc shows no warnings for a standin. `aihc install DIR` makes the
# library in DIR a local package. Thus aihc shows its warnings.
#
# The arguments go to each `aihc install` command, for example --store and
# --build-root. Without arguments, the store and the build root are in
# .aihc-target/core-libs-warnings. The libraries then do not go into the
# default store.
set -euo pipefail

if [ "$#" -eq 0 ]; then
  root=.aihc-target/core-libs-warnings
  set -- --store "$root/store" --build-root "$root/build"
fi

# The released aihc has its own copy of each core library. Without this
# variable, the check of aihc-base uses the aihc-prim of the release and
# not the aihc-prim of this checkout. Then a change that moves a name from
# one core library to another fails the check.
export AIHC_CORE_LIBS_ROOT="${AIHC_CORE_LIBS_ROOT:-$PWD}"

status=0
for directory in core-libs/*/; do
  library="$(basename "$directory")"
  # aihc-data has the runtime files of the compiler. It is not a package.
  [ -f "$directory/$library.cabal" ] || continue
  echo "Check the warnings of $library"
  aihc install "core-libs/$library" --no-code -O0 -Wall -Werror "$@" || status=1
done
exit "$status"
