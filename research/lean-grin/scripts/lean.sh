#!/usr/bin/env bash
# Check all Lean files with the Lean of the pinned nixpkgs. Give the names of
# Lake targets to check fewer files.
set -euo pipefail
cd "$(dirname "$0")/.."
exec nix shell --inputs-from "$(git rev-parse --show-toplevel)" nixpkgs#lean4 --command lake build "$@"
