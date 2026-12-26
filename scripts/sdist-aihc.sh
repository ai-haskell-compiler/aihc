#!/usr/bin/env bash
# Make the source archive of the aihc package for a release on Hackage.
#
# The archive must contain the core-libs sources, because a build from the
# archive puts them into the executable. The extra-source-files field of
# aihc.cabal names these files by their type. `cabal sdist` does not fail
# when a file has a type that the field does not name. Thus, always use this
# script to make the archive, and do not run `cabal sdist` directly.
#
# The script makes the archive and then compares the core-libs files in the
# archive with the files in the repository. It also runs `cabal check` on the
# contents of the archive. Hackage does the same, and it rejects an archive
# that does not have each source directory.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/sdist-aihc.sh [--output DIRECTORY]

  --output DIRECTORY  Write the archive to DIRECTORY (default:
                      dist-newstyle/sdist)
USAGE
}

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
output="$repo_root/dist-newstyle/sdist"

while [ "$#" -gt 0 ]; do
	case "$1" in
	--output)
		output="${2:?--output needs a directory}"
		shift 2
		;;
	--help)
		usage
		exit 0
		;;
	*)
		usage >&2
		exit 2
		;;
	esac
done

for tool in cabal tar diff; do
	if ! command -v "$tool" >/dev/null; then
		echo "sdist-aihc: $tool is not on PATH." >&2
		exit 1
	fi
done

mkdir -p "$output"
output="$(cd "$output" && pwd)"
cd "$repo_root"

version="$(sed -n 's/^version:[[:space:]]*//p' bin/aihc/aihc.cabal)"
archive="$output/aihc-$version.tar.gz"

rm -f "$archive"
cabal sdist aihc --output-directory "$output"

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
tar -xzf "$archive" -C "$work"
# A name that starts with a dot is not a source.
if ! diff -r -x '.*' core-libs "$work/aihc-$version/libs/package-plan/core-libs" >&2; then
	echo "sdist-aihc: $archive does not contain the same core-libs sources as the repository. Compare the extra-source-files field of bin/aihc/aihc.cabal." >&2
	rm -f "$archive"
	exit 1
fi
if ! (cd "$work/aihc-$version" && cabal check >&2); then
	echo "sdist-aihc: Hackage does not accept the contents of $archive." >&2
	rm -f "$archive"
	exit 1
fi
echo "sdist-aihc: wrote $archive" >&2
