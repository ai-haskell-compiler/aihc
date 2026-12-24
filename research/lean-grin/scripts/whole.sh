#!/usr/bin/env bash
# Translate the simplifier with all its library code to Lean, and write the
# result to `whole`. The input is the System FC program that the linker of the
# compiler makes. The repository does not have these files.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"

develop() {
  nix develop --quiet "$repository" --command "$@"
}

# With `-O0`, no optimization changes the program.
develop aihc build source/program --ignore-project -O0 --lto --keep-core --executable aihc-grin-program -o "$bin"
develop aihc build source/fc-translator --project-file cabal.project -O1 --executable aihc-fc-lean -o "$bin"

cores=(source/program/.aihc-target/*/exe/aihc-grin-program/lto/program/core.fc)
if [ "${#cores[@]}" -ne 1 ] || [ ! -f "${cores[0]}" ]; then
  echo "Expected one core.fc, but found: ${cores[*]}" >&2
  exit 1
fi

rm -rf .lake/whole
mkdir -p .lake/whole
"$bin/aihc-fc-lean" "${cores[0]}" .lake/whole source/program/lean-settings.txt

rm -rf whole
mv .lake/whole whole
