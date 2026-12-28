#!/usr/bin/env bash
# Measure the -O2 compile time of the microhs-self-compile benchmark.
#
# The -O2 link of this benchmark has the same hot steps as the -O2
# self-compile of aihc, but it takes some minutes and not more than an hour.
# The script prints the time of each step of the link: the FC passes, the
# GRIN lowering, the points-to analysis and its rewrites, the object, and
# the native link. If the compiler prints the live heap after a step, the
# script prints it too.
#
# This is not a test. The times change from one machine to a different
# machine, and from one run to the next run.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/bench-o2.sh [COMPILER]

  COMPILER  Use this aihc executable. If you do not give it, the script
            builds the aihc of this checkout at -O1 to .aihc-target/bin/aihc.

The benchmark is the mhs executable of the MicroHs package from Hackage.
The microhs-package output of the flake of the benchmarks submodule has the
sources. If the submodule is absent or too old, the script updates it.

The script copies the sources to .aihc-target/bench/microhs-self-compile and
builds mhs there at -O2. It does not use the freeze file of the benchmark,
because that file pins old core libraries. A local compiler finds core-libs/
from the current directory, and the copy is under the checkout, so the build
finds them.

The script writes the log of the build, with a timestamp on each line, to
.aihc-target/bench/microhs-self-compile.log.
USAGE
}

case "${1:-}" in
-h | --help)
	usage
	exit 0
	;;
esac
if [ "$#" -gt 1 ]; then
	usage >&2
	exit 2
fi

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$root"

if [ "$#" -eq 1 ]; then
	compiler="$(realpath "$1")"
else
	echo "Build the aihc of this checkout at -O1" >&2
	aihc build aihc --locked -O1 --executable aihc -o .aihc-target/bin >&2
	compiler="$root/.aihc-target/bin/aihc"
fi
if [ ! -x "$compiler" ]; then
	echo "The compiler is not an executable: $compiler" >&2
	exit 1
fi

# Keep the commit of a submodule that contains the commit of this checkout. A
# developer can have a newer one. Get the commit of this checkout in all other
# cases, because an older flake does not have the package.
pinned="$(git ls-files --stage benchmarks | cut -d ' ' -f 2)"
if [ ! -f benchmarks/flake.nix ] ||
	! git -C benchmarks merge-base --is-ancestor "$pinned" HEAD 2>/dev/null; then
	git submodule update --init benchmarks
fi
echo "Get the MicroHs sources from the benchmarks flake" >&2
source_dir="$(nix build --no-link --print-out-paths "$root/benchmarks#microhs-package")"

bench_root="$root/.aihc-target/bench"
work="$bench_root/microhs-self-compile"
log="$bench_root/microhs-self-compile.log"
rm -rf "$work"
mkdir -p "$bench_root"
cp -R "$source_dir" "$work"
# The files of the Nix store are read-only, and aihc writes beside them.
chmod -R u+w "$work"

echo "Build mhs of MicroHs at -O2 with $compiler" >&2
# Each line of the log starts with the time at which the build wrote it.
# A compiler without the LTO lines of --print-timings has only these times.
# The target is the directory, because aihc gets a package name from Hackage.
status=0
(cd "$work" && "$compiler" build . --ignore-project --executable mhs -O2 -v --print-timings -o out 2>&1) |
	while IFS= read -r line; do
		printf '%s %s\n' "$EPOCHREALTIME" "$line"
	done >"$log" || status=$?
printf '%s %s\n' "$EPOCHREALTIME" "bench-o2: the build ended" >>"$log"
if [ "$status" -ne 0 ]; then
	tail -n 40 "$log" >&2
	echo "The build failed. See $log." >&2
	exit "$status"
fi

# Print the table. If the compiler printed the LTO times, use them.
# Otherwise, calculate each time from the timestamps of the -v lines.
awk '
function seconds(text, value) {
	value = text + 0
	if (text ~ /min$/) return value * 60
	if (text ~ /ms$/) return value / 1000
	if (text ~ /µs$/) return value / 1000000
	if (text ~ /ns$/) return value / 1000000000
	return value
}
function row(label, value, live) {
	if (live == "") printf "%-40s %10.3f s\n", label, value
	else printf "%-40s %10.3f s %12s MiB live\n", label, value, live
}
{
	time = $1
	sub(/^[^ ]* /, "")
	line = $0
	last = time
}
line ~ /^LTO .*: / || line ~ /^link (native link|total): / {
	label = line
	sub(/: [^:]*$/, "", label)
	value = line
	sub(/^.*: /, "", value)
	live = ""
	if (value ~ / \(live heap [0-9.]+ MiB\)$/) {
		live = value
		sub(/^.* \(live heap /, "", live)
		sub(/ MiB\)$/, "", live)
		sub(/ \(live heap .*$/, "", value)
	}
	reported[++reports] = label
	reportedValue[reports] = seconds(value)
	reportedLive[reports] = live
	next
}
line ~ /^Merge System FC: / {
	start = previous
	inLto = 1
	stepStart = time
	previous = time
	next
}
inLto && line ~ / FC: program, size / {
	name = line
	sub(/ FC: program, size .*$/, "", name)
	passes[++passCount] = name
	passTime[passCount] = time - stepStart
	stepStart = time
}
inLto && line ~ /^Lower GRIN: program/ {
	pruneTime = time - stepStart
	grinStart = time
}
inLto && line ~ /^points-to GRIN: program, analysis / {
	analysisText = line
	sub(/^.*, analysis /, "", analysisText)
	sub(/ \(.*$/, "", analysisText)
	rewriteText = line
	sub(/^.*\), rewrites /, "", rewriteText)
	sub(/ \(.*$/, "", rewriteText)
	analysis = seconds(analysisText)
	rewrites = seconds(rewriteText)
	pointsToEnd = time
}
inLto && line ~ /^Write object: program/ {
	objectEnd = time
}
{ previous = time }
END {
	if (reports > 0) {
		print "Times that the compiler printed:"
		for (i = 1; i <= reports; i++) row(reported[i], reportedValue[i], reportedLive[i])
		exit 0
	}
	if (!inLto) {
		print "The log has no LTO link. See the log." > "/dev/stderr"
		exit 1
	}
	print "Times from the timestamps of the log:"
	for (i = 1; i <= passCount; i++) row("FC pass " passes[i], passTime[i])
	row("prune FC", pruneTime)
	if (pointsToEnd) {
		row("GRIN lowering", pointsToEnd - grinStart - analysis - rewrites)
		row("points-to analysis", analysis)
		row("points-to rewrites", rewrites)
		row("write object (and the rest of GRIN)", objectEnd - pointsToEnd)
	} else {
		row("GRIN lowering and write object", objectEnd - grinStart)
	}
	row("native link", last - objectEnd)
	row("link total", last - start)
}
' "$log"
