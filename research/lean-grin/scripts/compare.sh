#!/usr/bin/env bash
# Run the Haskell simplifier on the test inputs, and write the inputs and the
# results as Lean files. Then `scripts/lean.sh` compares them with Lean.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)

# The Haskell module exports one function only. The copy exports all.
mkdir -p tests/driver/autogen
awk '
  /^module Aihc.Grin.Simplify$/ { print "module SimplifyUnderTest where"; skip = 1; next }
  skip && /^where$/ { skip = 0; next }
  !skip { print }
' "$repository/bin/aihc/compiler/grin/src/Aihc/Grin/Simplify.hs" >tests/driver/autogen/SimplifyUnderTest.hs

nix develop --quiet "$repository" --command \
  aihc build tests/driver --ignore-project -O1 --executable aihc-lean-compare -o "$repository/.aihc-target/bin"
"$repository/.aihc-target/bin/aihc-lean-compare" tests/Compare \
  "$repository/bin/aihc/compiler/grin/test/Test/Fixtures/grin-simplify" tests/driver/programs
