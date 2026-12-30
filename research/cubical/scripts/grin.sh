#!/usr/bin/env bash
# Make a GRIN program from each test in `tests/accept` that has a `run` command.
# Run it with the GRIN interpreter and as native code. Then compare the two
# outputs with the output of `run`.
#
# The script `check.sh` must run first, because it builds the checker. The first
# build of the driver takes some minutes, because it builds the compiler.
#
# The programs stay in the directory `.aihc-target/cubical` of the repository.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"
output="$repository/.aihc-target/cubical"
library=(library/prelude.cub library/quotient.cub library/partial.cub)

nix develop --quiet "$repository" --command \
  aihc build driver --project-file driver/cabal.project -O1 -Wall -Werror --executable aihc-cubical-driver -o "$bin"

mkdir -p "$output"
programs=()
for test in $(grep -l "^run " tests/accept/*.cub tests/blackhole/*.cub); do
  program="$output/$(basename "$test" .cub)"
  if [[ $test == tests/accept/* ]]; then
    "$bin/aihc-cubical" --run "${library[@]}" "$test" >"$program.out"
  else
    rm -f "$program.out"
  fi
  "$bin/aihc-cubical" --grin "${library[@]}" "$test" >"$program.grin"
  programs+=("$program.grin")
done
nix develop --quiet "$repository" --command "$bin/aihc-cubical-driver" build "$output" "${programs[@]}"

# This program must print no result, and its error must be about a blackhole. A
# blackhole is a thunk that needs its own value.
stops_without_result() {
  [ -z "$("$@" 2>"$output/error")" ] && grep -qi blackhole "$output/error"
}

failed=0
for grin in "${programs[@]}"; do
  program="${grin%.grin}"
  if [ ! -e "$program.out" ]; then
    if ! stops_without_result "$bin/aihc-cubical-driver" interpret "$grin" || ! stops_without_result "$program"; then
      echo "$program: the program does not stop because of a blackhole."
      failed=1
    fi
    continue
  fi
  if ! diff -u "$program.out" <("$bin/aihc-cubical-driver" interpret "$grin"); then
    echo "$grin: the output of the GRIN interpreter is different."
    failed=1
  fi
  if ! diff -u "$program.out" <("$program"); then
    echo "$program: the output of the native program is different."
    failed=1
  fi
done
if [ "$failed" -eq 0 ]; then echo "All GRIN programs are correct."; fi
exit "$failed"
