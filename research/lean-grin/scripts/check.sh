#!/usr/bin/env bash
# The full check, as CI would run it:
#   1. Translate the whole program from System FC to Lean.
#   2. Run the Haskell simplifier and the Haskell interpreter on the test inputs.
#   3. Lean accepts the model, the proofs, and the tests.
set -euo pipefail
cd "$(dirname "$0")"
./whole.sh
./compare.sh
./lean.sh
