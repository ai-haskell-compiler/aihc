#!/usr/bin/env bash
# Check all proofs, write the Haskell for `Queue.agda`, and build the package
# with the released aihc. Then compare the output of the tests with
# `package/tests/Test.out`.
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/agda.bash

(cd agda && agda Laws.agda && agda Plain.agda)

# `--safe` refuses all axioms, but it also refuses the pragmas for Haskell. Thus
# check a copy without these pragmas.
mkdir -p "$work/safe"
for module in Queue Laws; do
  sed -E '/^\{-# (FOREIGN|COMPILE) /d; 1s/ #-\}/ --safe #-}/' "agda/$module.agda" >"$work/safe/$module.agda"
done
(cd "$work/safe" && agda Laws.agda)

rm -rf "$work/generated"
(cd agda && agda --compile --no-main --ghc-dont-call-ghc --compile-dir="$work/generated" Queue.agda >/dev/null)

nix develop --quiet "$repository" --command \
  aihc build package --ignore-project -O1 -w --lint --executable queue-test -o "$work/bin"
diff -u package/tests/Test.out <("$work/bin/queue-test")
echo "All tests are correct."
