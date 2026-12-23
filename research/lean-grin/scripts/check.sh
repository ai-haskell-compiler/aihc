#!/usr/bin/env bash
# The full check, as CI would run it:
#   1. The generated files are equal to a new translation.
#   2. The test data is equal to new results of the Haskell simplifier.
#   3. Lean accepts the model, the proofs, and the tests.
set -euo pipefail
cd "$(dirname "$0")"
./regenerate.sh --check
./compare.sh
git diff --exit-code -- ../tests/Compare
./lean.sh
