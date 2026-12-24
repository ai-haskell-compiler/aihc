#!/usr/bin/env bash
# Make the source archive of the aihc package for a release on Hackage.
#
# The archive must contain the C file with the core-libs sources of this
# commit. The file is not in the repository. `cabal sdist` fails when the
# file is not present, but it accepts a file from an older commit. Thus,
# always use this script to make the archive, and do not run `cabal sdist`
# directly.
#
# The script writes the C file again, makes the archive, and then compares
# the file in the archive with the file that it wrote. It also runs
# `cabal check` on the contents of the archive. Hackage does the same, and
# it rejects an archive that does not have each source directory.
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

for tool in cabal tar cmp; do
	if ! command -v "$tool" >/dev/null; then
		echo "sdist-aihc: $tool is not on PATH." >&2
		exit 1
	fi
done

mkdir -p "$output"
output="$(cd "$output" && pwd)"
cd "$repo_root"

generated="bin/aihc/libs/package-plan/cbits/generated/core_libs.c"
version="$(sed -n 's/^version:[[:space:]]*//p' bin/aihc/aihc.cabal)"
archive="$output/aihc-$version.tar.gz"

scripts/embed-core-libs.sh
rm -f "$archive"
cabal sdist aihc --output-directory "$output"

if ! tar -xzOf "$archive" "aihc-$version/libs/package-plan/cbits/generated/core_libs.c" | cmp -s - "$generated"; then
	echo "sdist-aihc: $archive does not contain the core-libs sources of this commit." >&2
	rm -f "$archive"
	exit 1
fi

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
tar -xzf "$archive" -C "$work"
if ! (cd "$work/aihc-$version" && cabal check >&2); then
	echo "sdist-aihc: Hackage does not accept the contents of $archive." >&2
	rm -f "$archive"
	exit 1
fi
echo "sdist-aihc: wrote $archive" >&2
