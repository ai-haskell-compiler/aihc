#!/usr/bin/env bash
# Measure the cost of univalent code, and print a table. The programs are in the
# directory `cost`. For each program, the script makes native code for the usual
# form and for the univalent form, with 1, 256, and 1,024 steps.
#
# - "Bytes" is the allocated memory for each step.
# - "Time" is the time for 1,024 steps, less the time for 1 step. It is the
#   shortest time of 9 runs. A difference of less than 0.5 ms is not reliable.
#
# The two forms must print the same result. If they do not, the script stops.
#
# The scripts `check.sh` and `grin.sh` must run first, because they build the
# checker and the driver.
#
# Usage: scripts/cost.sh [CCTT REPOSITORY]
# CCTT is the executable of `cctt`, and REPOSITORY is its source directory. Then
# the table also has the time of `cctt`, with a limit of 10 s and 4 GB.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"
output="$repository/.aihc-target/cubical-cost"
library=(library/prelude.cub library/quotient.cub library/partial.cub)
programs=(plain vector list lines leftChain rightChain reversed circle)
export LC_ALL=C.UTF-8

# The number 2^$1 as an expression of the language.
power() {
  local number="(suc zero)"
  for _ in $(seq "$1"); do number="(double $number)"; done
  echo "$number"
}

rm -rf "$output"
mkdir -p "$output"
for form in Usual Univalent; do
  for program in "${programs[@]}"; do
    for exponent in 0 8 10; do
      name="$program$form$exponent"
      cat cost/programs.cub - >"$output/$name.cub" <<<"run $program$form $(power "$exponent")"
      "$bin/aihc-cubical" --grin "${library[@]}" "$output/$name.cub" >"$output/$name.grin"
    done
  done
done
# Each of three processes makes one size. Thus the processes have equal work.
for exponent in 0 8 10; do
  nix develop --quiet "$repository" --command "$bin/aihc-cubical-driver" build "$output" "$output"/*[a-z]"$exponent.grin" &
done
wait

allocated() {
  AIHC_RTS_STATS="$output/statistics" "$output/$1" >/dev/null
  grep -o '"allocated_bytes": [0-9]*' "$output/statistics" | grep -o '[0-9]*$'
}

# The shortest time of 9 runs, in microseconds.
shortest() {
  for _ in $(seq 9); do
    local start end
    start=$(date +%s%N)
    "$output/$1" >/dev/null
    end=$(date +%s%N)
    echo $(((end - start) / 1000))
  done | sort -n | head -1
}

per_step() {
  echo $((($(allocated "$1$2") - $(allocated "${1}0")) / (2 ** $2 - 1)))
}

cctt_time() {
  cp "$2"/tests/bench/{basics,bool}.cctt "$output"
  cat cost/programs.cctt - >"$output/programs.cctt" <<<"result : Bool := $3 $(power 10);"
  { (ulimit -v 4000000 && timeout 10 "$1" "$output/programs.cctt" nf result 2>/dev/null) || true; } | sed -n 's/^Normalized in \(.*\)s$/\1/p' | awk '{printf "%.1f ms", $1 * 1000; found = 1} END {if (!found) print "No result"}'
}

echo "| Program | Usual, bytes | Univalent, bytes at 256 steps | At 1,024 steps | Time | Time of \`cctt\` |"
echo "| --- | ---: | ---: | ---: | ---: | ---: |"
for program in "${programs[@]}"; do
  for exponent in 0 8 10; do
    if [ "$("$output/${program}Usual$exponent")" != "$("$output/${program}Univalent$exponent")" ]; then
      echo "$program: the results for 2^$exponent steps are different." >&2
      exit 1
    fi
  done
  time=$(($(shortest "${program}Univalent10") - $(shortest "${program}Univalent0")))
  other="Not measured"
  if [ $# -eq 2 ]; then other=$(cctt_time "$1" "$2" "$program"); fi
  echo "| \`$program\` | $(per_step "${program}Usual" 10) | $(per_step "${program}Univalent" 8) | $(per_step "${program}Univalent" 10) | $(awk "BEGIN {if ($time < 500) print \"< 0.5 ms\"; else printf \"%.1f ms\", $time / 1000}") | $other |"
done
