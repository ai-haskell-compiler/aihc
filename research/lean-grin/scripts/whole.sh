#!/usr/bin/env bash
# Translate the simplifier with all its library code to Lean, and write the
# result to `whole`. The repository does not have these files.
#
# The input is the System FC of each module of the program and of its packages.
# With `--lto`, the compiler writes these files before it optimizes the
# program. Thus a change of the optimizer does not change the Lean code.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"
build="$repository/.aihc-target/lean-grin"

develop() {
  nix develop --quiet "$repository" --command "$@"
}

# The translator reads the System FC format of this checkout. The released
# aihc can write an older format, thus the aihc of this checkout makes the
# files.
(cd "$repository" && develop aihc build aihc --locked -O1 --executable aihc -o "$bin")
develop aihc build source/fc-translator --project-file cabal.project -O1 --executable aihc-fc-lean -o "$bin"

# With `-O0`, the derived instances read their fields from tables. The code of
# an optimized compiler does not have these tables, thus the level is `-O1`.
# An old store can have a second version of a module, thus the store is new.
rm -rf "$build"
develop "$bin/aihc" build source/program --ignore-project -O1 --lto --no-link --keep-core \
  --store "$build/store" --build-root "$build/program" --executable aihc-grin-program

rm -rf .lake/whole
mkdir -p .lake/whole
find "$build" -name core.fc -not -path "*/lto/*" -print0 | sort -z |
  xargs -0 "$bin/aihc-fc-lean" .lake/whole source/program/lean-settings.txt

rm -rf whole
mv .lake/whole whole
