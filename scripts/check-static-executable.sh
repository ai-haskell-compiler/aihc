#!/usr/bin/env bash
# Make sure that a Linux release executable of aihc runs without Nix. Thus
# it must have no program interpreter and no shared library. Run this script
# outside Nix, so that the run of the executable is a real test. In a GitHub
# workflow, the script writes the type of the file to the step summary.
set -euo pipefail

if [ "$#" -ne 1 ]; then
	echo "Usage: scripts/check-static-executable.sh FILE" >&2
	exit 2
fi

file="$1"
chmod +x "$file"
echo "- Executable: $(file -b "$file")" >>"${GITHUB_STEP_SUMMARY:-/dev/stdout}"

status=0
if readelf -l "$file" | grep -q INTERP; then
	echo "::error::The executable has a program interpreter."
	status=1
fi
if readelf -d "$file" | grep -q NEEDED; then
	echo "::error::The executable loads shared libraries: $(readelf -d "$file" | grep NEEDED | tr -s ' ')"
	status=1
fi
env -i "$file" --help >/dev/null || {
	echo "::error::The executable does not run outside Nix."
	status=1
}
exit "$status"
