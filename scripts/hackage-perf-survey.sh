#!/usr/bin/env bash
# Measure the compile speed of aihc for the Hackage packages that compile
# with aihc in docs/hackage-survey.md, and write the results to
# docs/hackage-perf-survey.md. The unit of size is the lexer token, so a
# package that compiles slower than the other packages is easy to see. The
# aihc of the survey is the aihc of this checkout. The released aihc builds
# it.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/hackage-perf-survey.sh [OPTION]... [PACKAGE]...

  --output FILE   Read the performance survey from FILE and write it back
                  (default: docs/hackage-perf-survey.md)
  --survey FILE   Take the packages from the Hackage survey FILE
                  (default: docs/hackage-survey.md)
  --count N       Measure N packages of the Hackage survey that compile
                  with aihc and are not in the performance survey
                  (default: 10). PACKAGE arguments replace this list.
                  A PACKAGE is a name. The Hackage survey gives the version.
  -O LEVEL        Compile at optimization level LEVEL: 0, 1, 2 or s
                  (default: 1)
  --store DIR     Use DIR as the aihc package store (default: the default
                  store of aihc, ~/.cache/aihc/store)
  --log-dir DIR   Keep the logs and the timing reports in DIR
  --timeout SECONDS
                  Stop one compile after SECONDS (default: 1800)
  --min-tokens N  Only a unit with N tokens or more can be the slowest unit
                  of a package. Only a package with N tokens or more is in
                  the medians and in the lists of slow packages and slow
                  units (default: 1000)
  --recheck       Measure again the packages that are in the performance
                  survey. PACKAGE arguments select the packages. Without
                  them, the script selects N packages at random, where N is
                  the --count value.
  --help          Show this message

The released aihc is taken from $AIHC, and defaults to `aihc` on PATH. The
script builds the aihc of this checkout with `$AIHC build exe:aihc --locked -O1`.
For each package, the script first installs the package and its
dependencies. Then it measures one more install of only the package:

  AIHC_CACHE=off AIHC_RTS_STATS=FILE \
    aihc +RTS -N1 $AIHC_RTS -RTS install NAME-VERSION --reinstall \
    -O LEVEL --timing-report FILE

The timing report gives the time of each compiler stage for each unit. A
unit is a strongly connected group of modules. With one capability, the
report measures the CPU time of aihc and of the C compilers that it runs.
Thus the load of other processes on the machine does not change the
times. The runtime statistics give the
allocation and the peak heap of the process.
USAGE
}

output="docs/hackage-perf-survey.md"
survey="docs/hackage-survey.md"
count="10"
level="1"
store=""
log_dir=""
compile_timeout="1800"
min_unit_tokens="1000"
recheck="no"
requested=()

while [ "$#" -gt 0 ]; do
	case "$1" in
	--output)
		output="${2:?--output needs a file}"
		shift 2
		;;
	--survey)
		survey="${2:?--survey needs a file}"
		shift 2
		;;
	--count)
		count="${2:?--count needs a number}"
		shift 2
		;;
	-O)
		level="${2:?-O needs a level}"
		shift 2
		;;
	-O?*)
		level="${1#-O}"
		shift
		;;
	--store)
		store="${2:?--store needs a directory}"
		shift 2
		;;
	--log-dir)
		log_dir="${2:?--log-dir needs a directory}"
		shift 2
		;;
	--timeout)
		compile_timeout="${2:?--timeout needs a number of seconds}"
		shift 2
		;;
	--min-tokens)
		min_unit_tokens="${2:?--min-tokens needs a number}"
		shift 2
		;;
	--recheck)
		recheck="yes"
		shift
		;;
	--help)
		usage
		exit 0
		;;
	--)
		shift
		requested+=("$@")
		break
		;;
	-*)
		usage >&2
		exit 2
		;;
	*)
		requested+=("$1")
		shift
		;;
	esac
done

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$repo_root"

if [ ! -f flake.nix ]; then
	echo "Run this script from inside the repository." >&2
	exit 1
fi
if [ ! -f "$survey" ]; then
	echo "The Hackage survey $survey does not exist." >&2
	exit 1
fi

aihc="${AIHC:-aihc}"

work_directory="$(mktemp -d)"
trap 'rm -rf "$work_directory"' EXIT
if [ -z "$log_dir" ]; then
	log_dir="$work_directory/logs"
fi
mkdir -p "$log_dir"
store_options=()
if [ -n "$store" ]; then
	mkdir -p "$store"
	store_options=(--store "$store")
fi

# The packages of the Hackage survey that compile with aihc, as
# "name version" lines.
candidates="$work_directory/candidates.tsv"
awk '
	/^## / { in_table = ($0 ~ /^## Packages that compile with GHC/); next }
	in_table && /^\|/ {
		n = split($0, cell, "|")
		name = cell[2]; version = cell[3]; result = cell[4]
		gsub(/^[ \t]+|[ \t]+$/, "", name)
		gsub(/^[ \t]+|[ \t]+$/, "", version)
		gsub(/^[ \t]+|[ \t]+$/, "", result)
		if (name != "Package" && name !~ /^-+$/ && result == "pass") {
			print name "\t" version
		}
	}
' "$survey" >"$candidates"

# The rows of the performance survey, as tab separated lines with the
# columns of the table.
rows="$work_directory/rows.tsv"
: >"$rows"
if [ -f "$output" ]; then
	awk '
		/^## / { in_table = ($0 ~ /^## Packages$/); next }
		in_table && /^\|/ {
			gsub(/\\\|/, "\001")
			n = split($0, cell, "|")
			name = cell[2]
			gsub(/^[ \t]+|[ \t]+$/, "", name)
			if (name == "Package" || name ~ /^-+$/) {
				next
			}
			line = ""
			for (i = 2; i < n; i++) {
				value = cell[i]
				gsub(/^[ \t]+|[ \t]+$/, "", value)
				gsub(/\001/, "\\|", value)
				line = line (i > 2 ? "\t" : "") value
			}
			print line
		}
	' "$output" >"$rows"
fi

is_measured() {
	cut -f1 "$rows" | grep -Fxq -- "$1"
}

version_of() {
	awk -F'\t' -v name="$1" '$1 == name { print $2; exit }' "$candidates"
}

# The packages to measure, as "name-version".
packages=()
if [ "${#requested[@]}" -gt 0 ]; then
	for name in "${requested[@]}"; do
		version="$(version_of "$name")"
		if [ -z "$version" ]; then
			echo "$name does not compile with aihc in $survey, so the script skips it."
			continue
		fi
		if [ "$recheck" = "no" ] && is_measured "$name"; then
			echo "Skipping $name, which is in $output. Use --recheck to measure it again."
			continue
		fi
		packages+=("$name-$version")
	done
elif [ "$recheck" = "yes" ]; then
	while read -r name; do
		version="$(version_of "$name")"
		if [ -n "$version" ]; then
			packages+=("$name-$version")
		fi
	done < <(cut -f1 "$rows" | shuf -n "$count")
else
	while IFS=$'\t' read -r name version; do
		if [ "${#packages[@]}" -ge "$count" ]; then
			break
		fi
		if ! is_measured "$name"; then
			packages+=("$name-$version")
		fi
	done <"$candidates"
fi

if [ "${#packages[@]}" -eq 0 ]; then
	echo "No packages to measure."
	exit 0
fi

# Build the aihc of this checkout one time, at optimization level 1 as a
# release is. The script runs the executable directly and not with
# `aihc run`. Then the runtime statistics come from the compile only, and
# not from the released aihc too.
echo "Building the aihc of this checkout with $aihc..."
build_log="$log_dir/aihc-build.log"
if ! "$aihc" build exe:aihc --locked -O1 >"$build_log" 2>&1; then
	echo "Failed to build the aihc of this checkout. The last lines of the log:" >&2
	tail -n 20 "$build_log" | sed 's/^/  /' >&2
	exit 1
fi
checkout_aihc="$(sed -n 's/^executable: //p' "$build_log" | tail -n 1)"
if [ ! -x "$checkout_aihc" ]; then
	echo "The build of aihc gave no executable. See $build_log." >&2
	exit 1
fi
commit="$(git rev-parse --short HEAD)"
if [ -n "$(git status --porcelain --untracked-files=no)" ]; then
	commit="$commit+"
fi
host="$(uname -s)-$(uname -m)"

# The extra runtime options of $AIHC_RTS go to the measured compile.
aihc_rts=(+RTS -N1)
if [ -n "${AIHC_RTS:-}" ]; then
	read -r -a extra_rts <<<"$AIHC_RTS"
	aihc_rts+=("${extra_rts[@]}")
fi
aihc_rts+=(-RTS)

run_with_timeout() {
	if command -v timeout >/dev/null 2>&1; then
		timeout "$compile_timeout" "$@"
	else
		"$@"
	fi
}

# One short line that tells why a compile failed. The line goes in a
# Markdown table, so a "|" is escaped.
failure_reason() {
	local status="$1" log="$2" reason
	if [ "$status" -eq 124 ]; then
		echo "timed out after $compile_timeout seconds"
		return
	fi
	reason="$(grep -m1 -i 'error' "$log" || tail -n 1 "$log" || true)"
	reason="${reason//$'\t'/ }"
	reason="${reason//|/\\|}"
	echo "${reason:0:200}"
}

# Print the JSON number of the member $1 of the file $2, or nothing.
json_number() {
	grep -o "\"$1\": *[0-9]*" "$2" | grep -o '[0-9]*$' || true
}

# Set the row of the package: remove the old row and add the new one.
set_row() {
	local name="$1"
	awk -F'\t' -v name="$name" '$1 != name' "$rows" >"$rows.new"
	mv "$rows.new" "$rows"
	local IFS=$'\t'
	echo "$*" >>"$rows"
}

# Read the timing report $1 of the package $2 (NAME-VERSION) and print one
# tab separated line: tokens, total ms, frontend ms, backend ms, slowest
# unit, its tokens/ms. Only the units of the package and of its executables
# count. The report gives "exe" as the package of an executable unit.
# The stages of the frontend are parse, splice, resolve and type-check. The
# other stages are the backend. The tokens are the tokens of the units that
# did all of their frontend work. The slowest unit is the unit with the
# lowest throughput of the units that have at least $min_unit_tokens
# tokens. A smaller unit gets most of its time from fixed costs. When no
# unit is large enough, the largest unit is the slowest unit.
read_report() {
	awk -v min_tokens="$min_unit_tokens" -v package="$2" '
		/^# / {
			section = substr($0, 3)
			next
		}
		/^#/ || /^$/ { next }
		$1 == "ktok_per_s" || $1 == "stage" { header = 1; next }
		section == "Summary" { next }
		{
			# The columns: ktok_per_s slowdown excess_ms time_ms tokens
			# bytes modules package unit.
			time = $4; tokens = $5; unit = $9
			if ($8 != package && $8 != "exe") {
				next
			}
			if (section == "total") {
				total_tokens += tokens
				total_ms += time
				rate = tokens / (time > 0 ? time : 0.001)
				if (tokens >= min_tokens && (best == "" || rate < best_rate)) {
					best = unit; best_rate = rate
				}
				if (tokens > largest_tokens) {
					largest = unit; largest_tokens = tokens; largest_rate = rate
				}
			} else if (section == "parse" || section == "splice" || section == "resolve" || section == "type-check") {
				frontend_ms += time
			} else {
				backend_ms += time
			}
		}
		END {
			if (best == "") {
				best = largest; best_rate = largest_rate
			}
			printf "%d\t%.3f\t%.3f\t%.3f\t%s\t%.3f\n", total_tokens, total_ms, frontend_ms, backend_ms, best, best_rate
		}
	' "$1"
}

# Thousands of tokens for each second, from tokens and milliseconds.
ktok_per_s() {
	awk -v tokens="$1" -v ms="$2" 'BEGIN { if (ms > 0) printf "%.1f", tokens / ms; else print "-" }'
}

# Run one measured compile: aihc with the arguments after the first three.
# The output goes to $1.measure and is added to the log $1. The timing
# report goes to $2 and the runtime statistics go to $3.
measure_run() {
	local log="$1" report="$2" stats="$3" status=0
	shift 3
	rm -f "$report" "$stats"
	AIHC_CACHE=off AIHC_CACHE_REMOTE="" AIHC_RTS_STATS="$stats" \
		run_with_timeout "$checkout_aihc" "${aihc_rts[@]}" "$@" --ignore-project \
		"${store_options[@]}" -O "$level" --timing-report "$report" \
		>"$log.measure" 2>&1 || status=$?
	cat "$log.measure" >>"$log"
	return "$status"
}

measure_package() {
	local package="$1" name version log report stats status
	name="$(sed -E 's/-[0-9]+(\.[0-9]+)*$//' <<<"$package")"
	version="${package#"$name"-}"
	log="$log_dir/$name.log"
	report="$log_dir/$name.timing.txt"
	stats="$log_dir/$name.stats.json"
	rm -f "$report" "$stats"

	echo "Installing $package and its dependencies"
	status=0
	run_with_timeout "$checkout_aihc" install "$package" --ignore-project \
		"${store_options[@]}" -O "$level" >"$log" 2>&1 || status=$?
	if [ "$status" -ne 0 ]; then
		echo "  failed, last lines of the log:"
		tail -n 10 "$log" | sed 's/^/  /'
		set_row "$name" "$version" - - - - - - - - "$commit" "$host" "install: $(failure_reason "$status" "$log")"
		return
	fi

	echo "Measuring $package"
	measure_run "$log" "$report" "$stats" install "$package" --reinstall || status=$?

	# The install builds the library of the package. A package with no
	# library has only executables, and `aihc build` builds them. The
	# first build puts the dependencies of the executables in the store.
	# The measured build starts in an empty build root.
	if [ "$status" -eq 0 ] && grep -q "^build  $package (no modules)" "$log.measure"; then
		echo "Building the executables of $package and their dependencies"
		run_with_timeout "$checkout_aihc" build "$package" --ignore-project \
			"${store_options[@]}" -O "$level" --build-root "$work_directory/warm-$name" \
			>>"$log" 2>&1 || status=$?
		rm -rf "$work_directory/warm-$name"
		if [ "$status" -ne 0 ]; then
			echo "  failed, last lines of the log:"
			tail -n 10 "$log" | sed 's/^/  /'
			set_row "$name" "$version" - - - - - - - - "$commit" "$host" "build: $(failure_reason "$status" "$log")"
			return
		fi
		echo "Measuring the executables of $package"
		measure_run "$log" "$report" "$stats" build "$package" --build-root "$work_directory/measure-$name" || status=$?
		rm -rf "$work_directory/measure-$name"
	fi
	if [ "$status" -ne 0 ] || [ ! -s "$report" ]; then
		echo "  failed, last lines of the log:"
		tail -n 10 "$log" | sed 's/^/  /'
		set_row "$name" "$version" - - - - - - - - "$commit" "$host" "measure: $(failure_reason "$status" "$log")"
		return
	fi

	local tokens total_ms frontend_ms backend_ms unit unit_rate allocated peak
	IFS=$'\t' read -r tokens total_ms frontend_ms backend_ms unit unit_rate < <(read_report "$report" "$package")
	if [ "$tokens" -eq 0 ]; then
		set_row "$name" "$version" - - - - - - - - "$commit" "$host" "measure: the timing report has no unit"
		return
	fi
	allocated="$(json_number allocated_bytes "$stats")"
	peak="$(json_number peak_heap_bytes "$stats")"
	local alloc_per_token="-" peak_mb="-"
	if [ -n "$allocated" ]; then
		alloc_per_token="$(awk -v a="$allocated" -v t="$tokens" 'BEGIN { printf "%.0f", a / t }')"
	fi
	if [ -n "$peak" ]; then
		peak_mb="$(awk -v p="$peak" 'BEGIN { printf "%.0f", p / 1048576 }')"
	fi
	# The unit name joins the module names with "+". A long name is cut.
	if [ "${#unit}" -gt 60 ]; then
		unit="${unit:0:57}..."
	fi
	set_row "$name" "$version" "$tokens" \
		"$(ktok_per_s "$tokens" "$total_ms")" \
		"$(ktok_per_s "$tokens" "$frontend_ms")" \
		"$(ktok_per_s "$tokens" "$backend_ms")" \
		"\`$unit\`" \
		"$(awk -v r="$unit_rate" 'BEGIN { printf "%.1f", r }')" \
		"$alloc_per_token" "$peak_mb" "$commit" "$host" ""
	echo "  $tokens tokens, $(ktok_per_s "$tokens" "$total_ms") ktok/s"
}

# The median of the numbers on the standard input, or "-".
median() {
	sort -g | awk '{ value[NR] = $1 } END {
		if (NR == 0) { print "-"; exit }
		if (NR % 2) printf "%.1f", value[(NR + 1) / 2]
		else printf "%.1f", (value[NR / 2] + value[NR / 2 + 1]) / 2
	}'
}

# Sort the rows by package name and write the survey file.
write_survey() {
	sort -t$'\t' -k1,1 -o "$rows" "$rows"
	local measured failed median_rate median_unit_rate
	measured="$(awk -F'\t' '$3 != "-"' "$rows" | wc -l | tr -d ' ')"
	failed="$(awk -F'\t' '$3 == "-"' "$rows" | wc -l | tr -d ' ')"
	# A package with few tokens gets most of its time from fixed costs, so
	# the medians and the lists use only the larger packages.
	local large="$work_directory/large.tsv"
	awk -F'\t' -v min="$min_unit_tokens" '$3 != "-" && $3 >= min' "$rows" >"$large"
	median_rate="$(cut -f4 "$large" | median)"
	median_unit_rate="$(cut -f8 "$large" | median)"

	mkdir -p "$(dirname "$output")"
	{
		cat <<-'HEADER'
	# Hackage performance survey

	This file gives the compile speed of aihc for the Hackage packages that
	compile with aihc in `docs/hackage-survey.md`.
	`scripts/hackage-perf-survey.sh` adds packages to the table below.
	The unit of size is the lexer token of the source after CPP. Comments and
	indentation are not tokens. The tokens that the layout rule inserts are
	not in the count. Thus a package that compiles slower than the other
	packages has a low number of tokens for each second.

	For each package, the script first installs the package and its
	dependencies. Then it measures one more install of only the package
	with `--reinstall`, with one capability (`+RTS -N1`), with no build
	cache, and with `--timing-report`. The default optimization level is 1.
	The install builds the library of a package and not its executables.
	For a package with no library, the script measures
	`aihc build NAME-VERSION` of its executables in an empty build root.

	The columns:

	- Tokens: the lexer tokens of the modules of the package.
	- ktok/s: thousands of tokens for each CPU second of the compile, from
	  the parse to the native code. The CPU time includes the C compilers
	  that aihc runs. The link is not part of it. With one capability, the
	  timing report measures CPU time. Thus other processes on the machine
	  do not change the result much. A slower processor, such as an
	  efficiency core, still gives a lower result.
	- Frontend ktok/s: the same for the parse, the splices, the name
	  resolution and the type check.
	- Backend ktok/s: the same for the desugar, the optimizer, GRIN and the
	  native code.
	- Slowest unit: the group of modules with the lowest throughput. Only a
	  group with 1000 tokens or more can be the slowest unit. A small group
	  gets most of its time from fixed costs.
	- Unit ktok/s: the throughput of the slowest unit.
	- Alloc B/tok: the bytes that the install process allocates for each
	  token.
	- Peak heap MB: the peak heap of the install process.
	- Commit and Host: the aihc commit and the machine of the measurement.
	  A `+` after the commit tells that the checkout had changes.

	Run the script with `nix run .#hackage-perf-survey`. Give the names of
	packages as arguments to measure those packages. To measure a package
	again, give the option `--recheck`. Use `--log-dir DIR` to keep the
	timing report of each package. The report gives the time of each stage
	for each group of modules.

	HEADER
		echo "## Summary"
		echo
		echo "- Packages measured: $measured"
		echo "- Packages that failed: $failed"
		echo "- Packages with fewer than $min_unit_tokens tokens: $(awk -F'\t' -v min="$min_unit_tokens" '$3 != "-" && $3 < min' "$rows" | wc -l | tr -d ' ')"
		echo
		echo "A package with fewer than $min_unit_tokens tokens gets most of its time from fixed"
		echo "costs. Thus the medians and the lists below do not use these packages."
		echo
		echo "- Median ktok/s: $median_rate"
		echo "- Median ktok/s of the slowest units: $median_unit_rate"
		echo
		echo "The packages with less than a third of the median ktok/s:"
		echo
		awk -F'\t' -v m="$median_rate" 'm != "-" && $4 < m / 3 { print "- " $1 ": " $4 " ktok/s"; found = 1 }
			END { if (!found) print "- None" }' "$large"
		echo
		echo "The slowest units with less than a third of the median ktok/s of the slowest units:"
		echo
		awk -F'\t' -v m="$median_unit_rate" 'm != "-" && $8 < m / 3 { print "- " $1 ": " $7 " at " $8 " ktok/s"; found = 1 }
			END { if (!found) print "- None" }' "$large"
		echo
		echo "## Packages"
		echo
		echo "| Package | Version | Tokens | ktok/s | Frontend ktok/s | Backend ktok/s | Slowest unit | Unit ktok/s | Alloc B/tok | Peak heap MB | Commit | Host | Error |"
		echo "| ------- | ------- | -----: | -----: | --------------: | -------------: | ------------ | ----------: | ----------: | -----------: | ------ | ---- | ----- |"
		awk -F'\t' '{
			line = "|"
			for (i = 1; i <= 13; i++) line = line " " $i " |"
			gsub(/  \|/, " |", line)
			print line
		}' "$rows"
	} >"$output"
}

# The file is written after each package, so a stopped run keeps its results.
for package in "${packages[@]}"; do
	measure_package "$package"
	write_survey
done

echo "Wrote $output."
