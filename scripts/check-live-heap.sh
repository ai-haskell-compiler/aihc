#!/usr/bin/env bash
# Check the live heap that `aihc build --print-timings` prints after each
# phase of a whole-program compile.
#
# Each line "LTO <phase>: <time> (live heap <n> MiB)" gives the live heap
# after the phase. The script writes a Markdown table of these lines to
# standard output. It fails when a figure is above its limit:
#
#   FC_LIMIT   applies to the System FC phases: the read and merge, each
#              pass, and the prune. A pass driver that keeps the state of
#              earlier passes makes these figures large.
#   LIMIT      applies to all phases.
#
# A build with --verbose evaluates the program after each pass for its size
# report. Then an unevaluated part of a pass state stays in the heap until
# the passes end, if the driver does not evaluate the state completely.
# Thus give the build --verbose too.
#
# Exit status: 0 when each figure is in its limit, 1 when a figure is above
# its limit, 2 for wrong arguments, and 3 when the log has no live heap. A
# compiler gives no live heap when its core libraries cannot do a full
# collection: performMajorGC does nothing in aihc 0.3.7 and earlier.
set -euo pipefail

usage() {
	echo "Usage: scripts/check-live-heap.sh LOG FC_LIMIT_MIB LIMIT_MIB" >&2
}

if [ "$#" -ne 3 ]; then
	usage
	exit 2
fi
log="$1"
fc_limit="$2"
limit="$3"

awk -v fc_limit="$fc_limit" -v limit="$limit" '
/^LTO .*: .* \(live heap [0-9.]+ MiB\)$/ {
	phase = $0
	sub(/^LTO /, "", phase)
	sub(/: [^:]*$/, "", phase)
	time = $0
	sub(/^.*: /, "", time)
	sub(/ \(live heap .*$/, "", time)
	live = $0
	sub(/^.* \(live heap /, "", live)
	sub(/ MiB\)$/, "", live)
	live += 0
	fc = phase ~ /^(read and merge FC|FC pass |prune FC)/
	rows[++count] = "| " phase " | " time " | " sprintf("%.1f", live) " MiB |"
	if (live > largest) {
		largest = live
		largestPhase = phase
	}
	if (fc && live > fcLargest) {
		fcLargest = live
		fcLargestPhase = phase
	}
}
END {
	if (count == 0) {
		print "The log has no live heap. Give the build --print-timings, and use a compiler whose core libraries can do a full collection." > "/dev/stderr"
		exit 3
	}
	print "| Phase | Time | Live heap |"
	print "| --- | --- | --- |"
	for (i = 1; i <= count; i++) print rows[i]
	print ""
	printf "The largest live heap of a System FC phase is %.1f MiB, after %s. The limit is %s MiB.\n", fcLargest, fcLargestPhase, fc_limit
	printf "The largest live heap of a phase is %.1f MiB, after %s. The limit is %s MiB.\n", largest, largestPhase, limit
	failed = 0
	if (fcLargest > fc_limit + 0) {
		printf "::error::The live heap after the phase %s is %.1f MiB. The limit of the System FC phases is %s MiB.\n", fcLargestPhase, fcLargest, fc_limit > "/dev/stderr"
		failed = 1
	}
	if (largest > limit + 0) {
		printf "::error::The live heap after the phase %s is %.1f MiB. The limit is %s MiB.\n", largestPhase, largest, limit > "/dev/stderr"
		failed = 1
	}
	exit failed
}
' "$log"
