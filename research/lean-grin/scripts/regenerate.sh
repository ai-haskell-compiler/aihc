#!/usr/bin/env bash
# Translate the GRIN simplifier to Lean, and write the result to `generated`.
# The repository does not have these files.
#
# The translator does not support the present `aihc-base`, whose modules are in
# `aihc-internal`. No proof uses its result. `whole.sh` replaces this script.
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

rm -rf generated
mv .lake/generated generated
