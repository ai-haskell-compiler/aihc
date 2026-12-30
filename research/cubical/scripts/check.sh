#!/usr/bin/env bash
# Build the checker with the released aihc, and check the library. Then compare
# the output for each test with the file `.out` beside the test. A test in
# `tests/accept` must have exit code 0, and a test in `tests/reject` must have
# exit code 1.
#
# Usage: scripts/check.sh [--update]
# With --update, write the output to the files `.out`, and do not compare it.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"

nix develop --quiet "$repository" --command \
  aihc build checker --ignore-project -O1 -Wall -Werror --executable aihc-cubical -o "$bin"
library=(library/prelude.cub library/quotient.cub)
"$bin/aihc-cubical" "${library[@]}"

failed=0
for test in tests/accept/*.cub tests/reject/*.cub; do
  expected_code=0
  if [[ $test == tests/reject/* ]]; then expected_code=1; fi
  code=0
  output=$("$bin/aihc-cubical" "${library[@]}" "$test" 2>&1) || code=$?
  if [ "$code" -ne "$expected_code" ]; then
    echo "$test: the exit code is $code, but the test expects $expected_code."
    echo "$output"
    failed=1
  elif [ "${1:-}" = --update ]; then
    echo "$output" >"${test%.cub}.out"
  elif ! diff -u "${test%.cub}.out" <(echo "$output"); then
    echo "$test: the output is different."
    failed=1
  fi
done
if [ "$failed" -eq 0 ]; then echo "All tests are correct."; fi
exit "$failed"
