#!/usr/bin/env bash
# Print, for each optimization level, if the compiler of this work tree is
# better than the compiler of a reference commit. docs/optimization-levels.md
# gives the score and the rule.
#
# Usage: scripts/opt-score.sh [REFERENCE] [--nix-build] [OPTIONS]
#
# REFERENCE is a commit, a branch, or a tag. The default is the merge base
# of HEAD and origin/main. That commit stays the same while you work on a
# branch, thus the command can use its stored baseline again.
#
# The script builds the compiler of the work tree with the aihc of the
# development shell. This build is incremental. With --nix-build, Nix builds
# the compiler from the tracked files, which takes longer.
#
# OPTIONS go to `aihc-bench score` of the benchmarks submodule, for example
# --level O0, --bench ID, --markdown, or --json.
set -euo pipefail

root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)

reference=
if [ $# -gt 0 ] && [[ $1 != -* ]]; then
  reference=$1
  shift
fi
nix_build=false
options=()
for argument in "$@"; do
  if [ "$argument" = --nix-build ]; then
    nix_build=true
  else
    options+=("$argument")
  fi
done
if [ -z "$reference" ]; then
  reference=$(git -C "$root" merge-base HEAD origin/main)
fi

# Keep the commit of a submodule that has the score command. A developer can
# have a newer one. Get the commit of this checkout in all other cases.
if [ ! -f "$root/benchmarks/aihc_bench/score.py" ]; then
  git -C "$root" submodule update --init benchmarks
fi

if [ "$nix_build" = false ]; then
  echo "Build the aihc of this work tree at -O1" >&2
  (cd "$root" && nix develop --quiet --command aihc build aihc --locked -O1 --executable aihc -o .aihc-target/bin) >&2
  options+=(--compiler "$root/.aihc-target/bin/aihc")
fi

exec "$root/benchmarks/bench" score "$reference" --worktree "$root" --aihc-repo "$root" ${options[@]+"${options[@]}"}
