#!/usr/bin/env bash
# Translate the GRIN simplifier to Lean, and write the result to `generated`.
#
# With `--check`, the script fails when a file in `generated` is not equal to
# the new translation.
set -euo pipefail
cd "$(dirname "$0")/.."
repository=$(git rev-parse --show-toplevel)
bin="$repository/.aihc-target/bin"

develop() {
  nix develop --quiet "$repository" --command "$@"
}

develop aihc build source/translator --project-file cabal.project -O1 --executable aihc-lean -o "$bin"

# The translator checks each dependency of the slice from its source. The plan
# gives the dependencies in order.
packages=()
while IFS=$'\t' read -r name version origin _; do
  case "$origin" in
  core) packages+=("$repository/core-libs/$name") ;;
  hackage*) packages+=("$name-$version") ;;
  esac
done < <(develop aihc plan source/slice --ignore-project)

rm -rf .lake/generated
mkdir -p .lake/generated
develop "$bin/aihc-lean" .lake/generated "${packages[@]}" source/slice

if [ "${1:-}" = "--check" ]; then
  diff -r generated .lake/generated
else
  rm -rf generated
  cp -r .lake/generated generated
fi
