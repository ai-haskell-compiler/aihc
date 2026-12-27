#!/usr/bin/env bash
# Print, for each optimization level, if the compiler of this work tree is
# better than the compiler of a reference commit. docs/optimization-levels.md
# gives the score and the rule.
#
# Usage: scripts/opt-score.sh LEVEL [REFERENCE] [--nix-build] [OPTIONS]
#
# LEVEL is O0, O1, O2, or Os: the level whose plan you change. LEVEL can
# also be `all`. Use `all` one time at the end of the work, to see that no
# other level became worse.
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
# --quick, --bench ID, --markdown, or --json. --quick measures 4 benchmarks
# with low noise. Use it while you look for a good change.
set -euo pipefail

root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)

options=()
case "${1:-}" in
O0 | O1 | O2 | Os) options+=(--level "$1") ;;
all) options+=(--level O0 --level O1 --level O2 --level Os) ;;
*)
  echo "Usage: scripts/opt-score.sh LEVEL [REFERENCE] [--nix-build] [OPTIONS]" >&2
  echo "LEVEL is O0, O1, O2, Os, or all." >&2
  exit 2
  ;;
esac
shift

reference=
if [ $# -gt 0 ] && [[ $1 != -* ]]; then
  reference=$1
  shift
fi
nix_build=false
for argument in "$@"; do
  if [ "$argument" = --nix-build ]; then
    nix_build=true
  else
    options+=("$argument")
  fi
done
if [ -z "$reference" ]; then
  # An old origin/main gives a merge base that is before the start of the
  # branch. Then the score also contains the changes of other commits.
  if ! git -C "$root" fetch --quiet origin main; then
    echo "opt-score: cannot fetch origin/main. The reference can be too old." >&2
  fi
  reference=$(git -C "$root" merge-base HEAD origin/main)
fi
echo "opt-score: the reference is $(git -C "$root" log -1 --format='%h %s' "$reference")" >&2
echo "opt-score: $(git -C "$root" rev-list --count "$reference..HEAD") commits are between the reference and HEAD" >&2

# Keep the commit of a submodule that contains the commit of this checkout. A
# developer can have a newer one. Get the commit of this checkout in all other
# cases, because an older score command measures in a different way.
pinned=$(git -C "$root" ls-files --stage benchmarks | cut -d ' ' -f 2)
if [ ! -f "$root/benchmarks/aihc_bench/score.py" ] ||
  ! git -C "$root/benchmarks" merge-base --is-ancestor "$pinned" HEAD 2>/dev/null; then
  git -C "$root" submodule update --init benchmarks
fi

if [ "$nix_build" = false ]; then
  echo "Build the aihc of this work tree at -O1" >&2
  (cd "$root" && nix develop --quiet --command aihc build aihc --locked -O1 --executable aihc -o .aihc-target/bin) >&2
  options+=(--compiler "$root/.aihc-target/bin/aihc")
fi

exec "$root/benchmarks/bench" score "$reference" --worktree "$root" --aihc-repo "$root" "${options[@]}"
