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
#
# aihc 0.3.6 gives false unused-binds warnings for a function with more
# than one equation. Remove the two -Wno options when aihc-release.nix
# gives a release with the correction.
set -euo pipefail

if [ "$#" -eq 0 ]; then
  root=.aihc-target/core-libs-warnings
  set -- --store "$root/store" --build-root "$root/build"
fi

status=0
for directory in core-libs/*/; do
  library="$(basename "$directory")"
  echo "Check the warnings of $library"
  aihc install "core-libs/$library" --no-code -O0 \
    -Wall -Werror -Wno-unused-top-binds -Wno-unused-local-binds "$@" || status=1
done
exit "$status"
