#!/usr/bin/env bash
# Check all Lean files with the Lean of the pinned nixpkgs. Give the names of
# Lake targets to check fewer files. The scripts `regenerate.sh`,
# `whole.sh`, and `compare.sh` must run first, because they write a part of the files.
set -euo pipefail
cd "$(dirname "$0")/.."
if [ ! -d generated ] || [ ! -d whole ] || [ ! -f tests/Compare/Fixtures.lean ]; then
  echo "The generated files are missing. Run scripts/check.sh." >&2
  exit 1
fi
exec nix shell --inputs-from "$(git rev-parse --show-toplevel)" nixpkgs#lean4 --command lake build "$@"
