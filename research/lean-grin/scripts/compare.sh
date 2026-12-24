#!/usr/bin/env bash
# Run the Haskell simplifier and the Haskell interpreter on the test inputs, and
# write the inputs and the results as Lean files. Then `scripts/lean.sh` compares them with Lean.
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

# The interpreter uses three functions of a module that needs the type checker.
mkdir -p tests/driver/autogen/Aihc/Fc
{
  echo "module Aihc.Fc.Fold where"
  echo "import Data.Bits (setBit, shiftL, shiftR, testBit, (.&.), (.|.))"
  awk '
    /^(depositBits|extractBits|reverseBits) ::/ { keep = 1 }
    /^$/ { keep = 0 }
    keep || /^$/ { print }
  ' "$repository/bin/aihc/compiler/fc/src/Aihc/Fc/Fold.hs"
} | cat -s >tests/driver/autogen/Aihc/Fc/Fold.hs

nix develop --quiet "$repository" --command \
  aihc build tests/driver --ignore-project -O0 --executable aihc-lean-compare -o "$repository/.aihc-target/bin"
"$repository/.aihc-target/bin/aihc-lean-compare" tests/Compare \
  "$repository/bin/aihc/compiler/grin/test/Test/Fixtures/grin-simplify" tests/driver/programs
