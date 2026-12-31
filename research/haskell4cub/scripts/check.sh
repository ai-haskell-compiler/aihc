#!/usr/bin/env bash
# Check the proofs, and compare the output of the machine with `machine.out`.
# Then build the program in `fold-build/` with the released aihc, and compare
# its output at -O0 and at -O1.
#
# First, build the checker with `research/cubical/scripts/check.sh`.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"
library=("$repository"/research/cubical/library/{prelude,quotient,partial}.cub)

"$bin/aihc-cubical" "${library[@]}" model.cub rules.cub
diff -u machine.out <("$bin/aihc-cubical" "${library[@]}" machine.cub)

for level in O0 O1; do
  nix develop --quiet "$repository" --command \
    aihc build fold-build --ignore-project "-$level" -Wall -Werror \
    --executable fold-build -o "$bin/fold-build-$level"
  diff -u "fold-build/$level.out" <("$bin/fold-build-$level/fold-build")
done
echo "All results are correct."
