#!/usr/bin/env bash
# The full check, as CI would run it:
#   1. Translate the simplifier from the surface syntax to Lean.
#   2. Translate the whole program from System FC to Lean.
#   3. Run the Haskell simplifier and the Haskell interpreter on the test inputs.
#   4. Lean accepts the model, the proofs, and the tests.
set -euo pipefail
cd "$(dirname "$0")"
./regenerate.sh
./whole.sh
./compare.sh
./lean.sh
