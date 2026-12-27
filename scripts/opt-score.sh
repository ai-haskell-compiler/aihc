#!/usr/bin/env bash
# Print, for each optimization level, if the compiler of this work tree is
# better than the compiler of a reference commit. docs/optimization-levels.md
# gives the score and the rule.
#
# Usage: scripts/opt-score.sh [REFERENCE] [OPTIONS]
#
# REFERENCE is a commit, a branch, or a tag. The default is origin/main.
# OPTIONS go to `aihc-bench score` of the benchmarks submodule, for example
# --level O0, --bench ID, --markdown, or --json.
set -euo pipefail

root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
reference=origin/main
if [ $# -gt 0 ] && [[ $1 != -* ]]; then
  reference=$1
  shift
fi

# Keep the commit of a submodule that is already there. A developer can have
# a newer one.
if [ ! -x "$root/benchmarks/bench" ]; then
  git -C "$root" submodule update --init benchmarks
fi

exec "$root/benchmarks/bench" score "$reference" --worktree "$root" --aihc-repo "$root" "$@"
