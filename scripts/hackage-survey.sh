#!/usr/bin/env bash
# Add new Hackage packages to the survey of docs/hackage-survey.md. The script
# compiles each new package with GHC first. If GHC compiles it, the script
# compiles it with aihc too. Then, the script runs the test suites of the
# package with GHC, and with aihc when they pass with GHC. The aihc of the
# survey is the aihc of this checkout. The released aihc builds it and runs
# it with `aihc run exe:aihc`.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/hackage-survey.sh [OPTION]... [PACKAGE]...

  --output FILE   Read the survey from FILE and write it back
                  (default: docs/hackage-survey.md)
  --count N       Survey the N most downloaded Hackage packages that are not
                  in the survey (default: 10). PACKAGE arguments replace this
                  list. A PACKAGE is a name or NAME-VERSION.
  --target TARGET Compile with aihc for TARGET (default: the native backend
                  of the host, the default target of aihc)
  -O LEVEL        Compile with aihc at optimization level LEVEL: 0, 1, 2 or s
                  (default: 1, the default level of cabal)
  --store DIR     Use DIR as the aihc package store. The build cache of
                  aihc is in the store. (default: the default store of
                  aihc, ~/.cache/aihc/store)
  --log-dir DIR   Keep the GHC and aihc logs of each package in DIR
  --timeout SECONDS
                  Stop one compile after SECONDS (default: 1800)
  --no-tests      Do not run the test suites of the packages
  --tests-only    Do not survey new packages. Run the test suites of the
                  packages that compile with aihc and have no test result.
                  --count and PACKAGE arguments select these packages.
  --recheck       Do not survey new packages. Compile N packages of the GHC
                  table again at their recorded versions, where N is the
                  --count value. The script selects the packages at random.
                  PACKAGE arguments select the packages instead. The script
                  compiles them only with aihc, because GHC compiled them
                  before. It runs the test suites only of the packages with
                  a test result, and only with aihc. It does not run them
                  when they failed with GHC. A row changes when a result or
                  the error text changes.
  --recheck-failures
                  Do the same as --recheck, but select only the packages
                  of the GHC table that failed with aihc: the AIHC value
                  or the Tests value is "fail".
  --changes FILE  With --recheck or --recheck-failures, write a Markdown
                  list of the changed rows to FILE
  --help          Show this message

The released aihc is taken from $AIHC, and defaults to `aihc` on PATH. The
script runs `$AIHC run exe:aihc --locked -- install ...` to compile a package
and `$AIHC run exe:aihc --locked -- test ...` to run its test suites. Thus the
released aihc builds the aihc of this checkout and runs it. The aihc of this
checkout gets the runtime options of $AIHC_RTS. GHC and cabal are taken from
PATH. The survey file has two tables. The first table lists the packages
that compile with GHC, with the aihc result and the test result. The second
table lists the packages that do not compile with GHC, with one line of the
error. A package that is in a table is not compiled again.

The test result is one of these values:
  pass      All test suites pass with GHC and with aihc.
  fail      All test suites pass with GHC, and a test suite fails with aihc.
  ghc fail  A test suite fails with GHC, so aihc does not run them.
  none      The package has no test suite.
  -         The script did not run the test suites.
USAGE
}

output=""
count="10"
# Without --target, aihc uses its default target: the native backend of the
# host.
target_options=()
# GHC compiles with the default level of cabal, -O1. Use the same level, so
# that the two compilers get the same work.
level="1"
store=""
log_dir=""
compile_timeout="1800"
run_tests="yes"
tests_only="no"
recheck="no"
# With --recheck-failures, select only the rows that failed with aihc.
recheck_failures="no"
# With --recheck, the GHC test result of the old row: pass or fail.
recheck_ghc_tests="pass"
changes_file=""
requested=()

while [ "$#" -gt 0 ]; do
	case "$1" in
	--output)
		output="${2:?--output needs a file}"
		shift 2
		;;
	--count)
		count="${2:?--count needs a number}"
		shift 2
		;;
	--target)
		target_options=(--target "${2:?--target needs a target}")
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
	--no-tests)
		run_tests="no"
		shift
		;;
	--tests-only)
		tests_only="yes"
		shift
		;;
	--recheck)
		recheck="yes"
		shift
		;;
	--recheck-failures)
		recheck="yes"
		recheck_failures="yes"
		shift
		;;
	--changes)
		changes_file="${2:?--changes needs a file}"
		shift 2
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

aihc="${AIHC:-aihc}"
output="${output:-docs/hackage-survey.md}"

work_directory="$(mktemp -d)"
trap 'rm -rf "$work_directory"' EXIT

sources="$work_directory/sources"
mkdir -p "$sources"
if [ -z "$log_dir" ]; then
	log_dir="$work_directory/logs"
fi
mkdir -p "$log_dir"
# Without --store, aihc uses its default store and the build cache in it.
# Thus a survey uses the packages and the cache of the earlier builds.
store_options=()
if [ -n "$store" ]; then
	mkdir -p "$store"
	store_options=(--store "$store")
fi

# The rows of the two tables, as tab separated lines. The GHC table has the
# columns "name version aihc tests error". The other table has
# "name version error".
ghc_rows="$work_directory/ghc.tsv"
no_ghc_rows="$work_directory/no-ghc.tsv"
: >"$ghc_rows"
: >"$no_ghc_rows"

# Read the rows of each table of the survey. The heading before a table tells
# which table it is. The header row and its separator are not rows. An
# escaped "\|" in an error is not a column separator. A GHC table without a
# Tests column comes from an older script, and its rows get the test
# result "-".
if [ -f "$output" ]; then
	awk -v ghc="$ghc_rows" -v no_ghc="$no_ghc_rows" '
		function trim(s) {
			gsub(/^[ \t]+|[ \t]+$/, "", s)
			return s
		}
		# Split a table row at its "|" separators into column, and give the
		# number of fields. Column 2 is the first cell, as with -F.
		function split_row(row, column,    i, n) {
			gsub(/\\\|/, "\001", row)
			n = split(row, column, "|")
			for (i = 1; i <= n; i++) {
				gsub(/\001/, "\\|", column[i])
			}
			return n
		}
		/^## / {
			table = ""
			if ($0 ~ /do not compile with GHC/) {
				table = no_ghc
			} else if ($0 ~ /compile with GHC/) {
				table = ghc
			}
			next
		}
		/^\|/ && table != "" {
			n = split_row($0, cell)
			name = trim(cell[2])
			if (name == "Package" || name ~ /^-+$/) {
				next
			}
			if (table == ghc && n >= 7) {
				print name "\t" trim(cell[3]) "\t" trim(cell[4]) "\t" trim(cell[5]) "\t" trim(cell[6]) >>table
			} else if (table == ghc) {
				print name "\t" trim(cell[3]) "\t" trim(cell[4]) "\t-\t" trim(cell[5]) >>table
			} else {
				print name "\t" trim(cell[3]) "\t" trim(cell[4]) >>table
			}
		}
	' "$output"
fi

is_known() {
	cut -f1 "$ghc_rows" "$no_ghc_rows" | grep -Fxq -- "$1"
}

# The packages that come with GHC and that cabal cannot build again. A survey
# of them tells nothing, so the download list skips them.
ghc_only_packages=" base ghc ghc-bignum ghc-boot ghc-boot-th ghc-experimental ghc-heap ghc-internal ghc-prim ghci integer-gmp rts system-cxx-std-lib template-haskell "

# The packages to survey, one "name" or "name-version" per line.
packages=()
# With --recheck, the old rows of the selected packages, in the columns of
# the GHC table.
recheck_rows="$work_directory/recheck.tsv"
: >"$recheck_rows"
if [ "$recheck" = "yes" ]; then
	if [ "$tests_only" = "yes" ]; then
		echo "--recheck, --recheck-failures and --tests-only do not agree." >&2
		exit 2
	fi
	if [ "${#requested[@]}" -gt 0 ]; then
		for package in "${requested[@]}"; do
			name="$(sed -E 's/-[0-9]+(\.[0-9]+)*$//' <<<"$package")"
			if ! awk -F'\t' -v name="$name" '$1 == name { found = 1; print } END { exit !found }' \
				"$ghc_rows" >>"$recheck_rows"; then
				echo "$name is not in the GHC table of $output." >&2
				exit 2
			fi
		done
	elif [ "$recheck_failures" = "yes" ]; then
		awk -F'\t' '$3 == "fail" || $4 == "fail"' "$ghc_rows" | shuf -n "$count" >"$recheck_rows"
	else
		shuf -n "$count" "$ghc_rows" >"$recheck_rows"
	fi
	while IFS=$'\t' read -r name version _; do
		packages+=("$name-$version")
	done <"$recheck_rows"
elif [ "$tests_only" = "yes" ]; then
	if [ "$run_tests" = "no" ]; then
		echo "--tests-only and --no-tests do not agree." >&2
		exit 2
	fi
	# The packages that compile with aihc and have no test result. A
	# PACKAGE argument selects its row. The table gives the version.
	while IFS=$'\t' read -r name version aihc_status tests _; do
		if [ "${#requested[@]}" -eq 0 ] && [ "${#packages[@]}" -ge "$count" ]; then
			break
		fi
		if [ "$aihc_status" != "pass" ] || [ "$tests" != "-" ]; then
			continue
		fi
		if [ "${#requested[@]}" -gt 0 ]; then
			selected="no"
			for package in "${requested[@]}"; do
				if [ "$(sed -E 's/-[0-9]+(\.[0-9]+)*$//' <<<"$package")" = "$name" ]; then
					selected="yes"
				fi
			done
			if [ "$selected" = "no" ]; then
				continue
			fi
		fi
		packages+=("$name-$version")
	done <"$ghc_rows"
elif [ "${#requested[@]}" -gt 0 ]; then
	for package in "${requested[@]}"; do
		name="$(sed -E 's/-[0-9]+(\.[0-9]+)*$//' <<<"$package")"
		if is_known "$name"; then
			echo "Skipping $name, which is in $output."
			continue
		fi
		packages+=("$package")
	done
else
	echo "Asking Hackage for the download list..."
	download_list="$work_directory/top.json"
	curl --fail --silent --show-error --location --retry 5 --retry-all-errors \
		--header 'Accept: application/json' \
		--output "$download_list" \
		"https://hackage.haskell.org/packages/top"
	# The list is sorted by downloads. Each entry has a "packageName" field.
	while read -r name && [ "${#packages[@]}" -lt "$count" ]; do
		case "$ghc_only_packages" in
		*" $name "*) continue ;;
		esac
		if is_known "$name"; then
			continue
		fi
		packages+=("$name")
	done < <(grep -o '"packageName":"[^"]*"' "$download_list" | cut -d'"' -f4)
fi

if [ "${#packages[@]}" -eq 0 ]; then
	if [ "$tests_only" = "yes" ]; then
		echo "No packages without a test result to test."
		exit 0
	fi
	if [ "$recheck" = "yes" ]; then
		echo "No packages to check again."
		exit 0
	fi
	echo "No new packages to survey."
	exit 0
fi

# The command that runs the aihc of this checkout. Put the arguments of aihc
# after it. The released aihc builds it from the working tree and runs it.
# The runtime options of $AIHC_RTS go to the aihc of this checkout only, and
# not to the released aihc or to the test suites. aihc finds its core
# libraries from the repository root.
aihc_rts=()
if [ -n "${AIHC_RTS:-}" ]; then
	read -r -a aihc_rts <<<"$AIHC_RTS"
	aihc_rts=(+RTS "${aihc_rts[@]}" -RTS)
fi
checkout_aihc=("$aihc" run exe:aihc --locked -- "${aihc_rts[@]}")

# Build the aihc of this checkout one time before the survey. Then, each
# compile below finds the build in the cache. If the build fails, no result
# of the survey tells about the packages, so the script stops.
echo "Building the aihc of this checkout with $aihc..."
if ! "${checkout_aihc[@]}" --help >"$log_dir/aihc-build.log" 2>&1; then
	echo "Failed to build the aihc of this checkout. The last lines of the log:" >&2
	tail -n 20 "$log_dir/aihc-build.log" | sed 's/^/  /' >&2
	exit 1
fi

# The directory where aihc keeps the Hackage sources it downloads.
hackage_cache="${XDG_CACHE_HOME:-$HOME/.cache}/aihc/hackage"

run_with_timeout() {
	if command -v timeout >/dev/null 2>&1; then
		timeout "$compile_timeout" "$@"
	else
		"$@"
	fi
}

# One short line that tells why a compile failed: the first error line of the
# log, or else the last line of the log. GHC puts the message on the line
# after "error:", so that line is added when the error line has no message.
# The line goes in a Markdown table, so a "|" is escaped and a tab becomes a
# space. A path into the Hackage cache of aihc loses its prefix.
failure_reason() {
	local status="$1"
	local log="$2"
	local reason conflict
	if [ "$status" -eq 124 ]; then
		echo "timed out after $compile_timeout seconds"
		return
	fi
	reason="$(
		awk '
			more && /[^[:space:]]/ {
				line = $0
				gsub(/^[ \t]+|[ \t]+$/, "", line)
				print " " line
				exit
			}
			/[Ee]rror:/ && !found {
				found = 1
				line = $0
				gsub(/^[ \t]+|[ \t]+$/, "", line)
				printf "%s", line
				# The message is on the next line when nothing but an
				# error code follows "error:".
				rest = line
				sub(/^.*[Ee]rror:/, "", rest)
				gsub(/^[ \t]+|[ \t]+$/, "", rest)
				if (rest == "" || rest ~ /^\[[^]]*\]$/) {
					more = 1
				}
			}
			END { if (found && !more) print "" }
		' "$log"
	)"
	# A cabal solver failure names the conflict some lines after the error.
	case "$reason" in
	*"Could not resolve dependencies:")
		conflict="$(grep -m1 -o '(conflict: [^)]*)' "$log" || true)"
		reason="$reason${conflict:+ $conflict}"
		;;
	esac
	if [ -z "$reason" ]; then
		reason="$(grep -m1 '^aihc: ' "$log" | sed -e 's/^aihc: //' -e 's/^user error (//' || true)"
	fi
	if [ -z "$reason" ]; then
		reason="$(grep -v '^[[:space:]]*$' "$log" | tail -n 1 || true)"
	fi
	reason="$(printf '%s' "$reason" | sed -e "s#$work_directory/##g" -e "s#$hackage_cache/##g" | tr '\t' ' ' | cut -c1-160 | sed 's/|/\\|/g')"
	echo "${reason:--}"
}

echo "Updating the cabal package index..."
cabal update -v0

# The packages that stay installed, with the packages they depend on. cabal
# cannot build the runtime and template-haskell from source, and a source copy
# of a dependency of template-haskell conflicts with its installed copy.
pinned_seed=" base ghc-bignum ghc-internal ghc-prim integer-gmp rts system-cxx-std-lib template-haskell ghc-boot-th "

# Print the names of the installed packages that the packages in $1 depend on,
# including $1 itself. The names are separated by spaces.
installed_closure() {
	local queue seen=" " name dep
	read -r -a queue <<<"$1"
	while [ "${#queue[@]}" -gt 0 ]; do
		name="${queue[0]}"
		queue=("${queue[@]:1}")
		case "$seen" in
		*" $name "*) continue ;;
		esac
		seen="$seen$name "
		# A dependency has the form NAME-VERSION-HASH. The hash is removed.
		for dep in $(ghc-pkg field "$name" depends --simple-output 2>/dev/null |
			tr ' ' '\n' | sed -E 's/-[0-9][0-9.]*(-[0-9a-f]+)?$//'); do
			queue+=("$dep")
		done
	done
	echo "$seen"
}

# With --recheck, the script does not use GHC, so it needs no constraints.
shipped_constraints=()
if [ "$recheck" = "no" ]; then
	pinned="$(installed_closure "$pinned_seed")"

	# The constraints that make cabal build each other library shipped with GHC
	# from its Hackage source, for example text, time and containers. Without
	# them, cabal prefers the installed copy, for example containers-0.7, even
	# when a package allows a newer one.
	while read -r name; do
		case "$pinned" in
		*" $name "*) continue ;;
		esac
		shipped_constraints+=("--constraint=any.$name source")
	done < <(ghc-pkg list --global --simple-output --names-only | tr ' ' '\n')
	if [ "${#shipped_constraints[@]}" -eq 0 ]; then
		echo "Found no shipped libraries to build from source." >&2
		exit 1
	fi
fi

# Put a row in the GHC table in place of the old row of the same package.
# The arguments are the columns: name, version, aihc, tests and error.
set_ghc_row() {
	awk -F'\t' -v name="$1" '$1 != name' "$ghc_rows" >"$ghc_rows.new"
	mv "$ghc_rows.new" "$ghc_rows"
	printf '%s\t%s\t%s\t%s\t%s\n' "$@" >>"$ghc_rows"
}

# Tell whether the Cabal file in the directory $1 has a test suite.
has_test_suite() {
	grep -Eqi '^[[:space:]]*test-suite[[:space:]]' "$1"/*.cabal
}

# One short line that tells why the test suites failed with aihc. When a test
# suite ran and failed, the line names it. Otherwise, the build failed, and the
# line is the reason of failure_reason.
test_failure_reason() {
	local status="$1"
	local log="$2"
	local line
	if [ "$status" -ne 124 ]; then
		line="$(grep -m1 -E '^Test suite .*: FAIL' "$log" || true)"
		if [ -n "$line" ]; then
			printf '%s\n' "$line" | cut -c1-160 | sed 's/|/\\|/g'
			return
		fi
	fi
	failure_reason "$status" "$log"
}

# Run the test suites of a package with GHC and then with aihc. The
# arguments are the name, the version and the source directory. The function
# sets tests to the test result and test_error to the reason of a failure
# with aihc. aihc runs the test suites only when they pass with GHC, because
# a failure with GHC does not tell about aihc.
test_package() {
	local name="$1"
	local version="$2"
	local source_directory="$3"
	local status ghc_test_log aihc_test_log
	tests="-"
	test_error=""
	if [ "$run_tests" = "no" ]; then
		return
	fi
	if ! has_test_suite "$source_directory"; then
		echo "  $name-$version has no test suite"
		tests="none"
		return
	fi
	ghc_test_log="$log_dir/$name.ghc-test.log"
	aihc_test_log="$log_dir/$name.aihc-test.log"

	# With --recheck, the old row gives the GHC test result.
	if [ "$recheck" = "yes" ]; then
		if [ "$recheck_ghc_tests" = "fail" ]; then
			echo "  the test suites of $name-$version failed with GHC before, so aihc does not run them"
			tests="ghc fail"
			return
		fi
	else
		echo "Running the test suites of $name-$version with GHC"
		status=0
		(cd "$source_directory" && run_with_timeout cabal test -v1 \
			--enable-tests --disable-benchmarks --disable-documentation \
			"${shipped_constraints[@]}") \
			>"$ghc_test_log" 2>&1 || status=$?
		if [ "$status" -ne 0 ]; then
			echo "  failed, last lines of the log:"
			tail -n 10 "$ghc_test_log" | sed 's/^/  /'
			tests="ghc fail"
			return
		fi
		echo "  ok"
	fi

	echo "Running the test suites of $name-$version with aihc"
	status=0
	run_with_timeout "${checkout_aihc[@]}" test "$source_directory" --ignore-project \
		"${store_options[@]}" --lint "${target_options[@]}" -O "$level" \
		>"$aihc_test_log" 2>&1 || status=$?
	if [ "$status" -eq 0 ]; then
		echo "  ok"
		tests="pass"
	else
		echo "  failed, last lines of the log:"
		tail -n 10 "$aihc_test_log" | sed 's/^/  /'
		tests="fail"
		test_error="$(test_failure_reason "$status" "$aihc_test_log")"
	fi
}

# Compile one package with GHC and then with aihc, run its test suites, and
# add its row to the table that gives its result. With --tests-only, the
# package is in the GHC table, and only its test result changes.
survey_package() {
	local package="$1"
	local name version status source_directory ghc_log aihc_log
	name="$(sed -E 's/-[0-9]+(\.[0-9]+)*$//' <<<"$package")"
	ghc_log="$log_dir/$name.ghc.log"
	aihc_log="$log_dir/$name.aihc.log"
	: >"$ghc_log"

	echo "Fetching $package"
	if ! cabal get "$package" --destdir "$sources" >>"$ghc_log" 2>&1; then
		echo "  failed to fetch:"
		tail -n 5 "$ghc_log" | sed 's/^/  /'
		if [ "$tests_only" = "no" ]; then
			printf '%s\t%s\t%s\n' "$name" "-" "$(failure_reason 1 "$ghc_log")" >>"$no_ghc_rows"
		fi
		return
	fi
	source_directory="$(find "$sources" -mindepth 1 -maxdepth 1 -type d -name "$name-[0-9]*" | head -n 1)"
	if [ -z "$source_directory" ]; then
		echo "  failed to fetch: no $name directory after cabal get"
		if [ "$tests_only" = "no" ]; then
			printf '%s\t%s\t%s\n' "$name" "-" "no $name directory after cabal get" >>"$no_ghc_rows"
		fi
		return
	fi
	version="${source_directory##*/"$name"-}"

	if [ "$tests_only" = "yes" ]; then
		test_package "$name" "$version" "$source_directory"
		set_ghc_row "$name" "$version" "pass" "$tests" "$test_error"
		rm -rf "$source_directory"
		return
	fi

	# With --recheck, the package is in the GHC table, so GHC compiled it
	# before.
	if [ "$recheck" = "no" ]; then
		echo "Compiling $name-$version with GHC"
		status=0
		(cd "$source_directory" && run_with_timeout cabal build -v1 \
			--disable-tests --disable-benchmarks --disable-documentation \
			"${shipped_constraints[@]}") \
			>>"$ghc_log" 2>&1 || status=$?
		if [ "$status" -ne 0 ]; then
			echo "  failed, last lines of the log:"
			tail -n 10 "$ghc_log" | sed 's/^/  /'
			printf '%s\t%s\t%s\n' "$name" "$version" "$(failure_reason "$status" "$ghc_log")" >>"$no_ghc_rows"
			rm -rf "$source_directory"
			return
		fi
		echo "  ok"
	fi

	echo "Compiling $name-$version with aihc"
	status=0
	# The option --ignore-project keeps aihc from the cabal.project and
	# aihc.lock of this repository.
	run_with_timeout "${checkout_aihc[@]}" install "$name-$version" --ignore-project \
		"${store_options[@]}" --lint "${target_options[@]}" -O "$level" \
		>"$aihc_log" 2>&1 || status=$?
	if [ "$status" -ne 0 ]; then
		echo "  failed, last lines of the log:"
		tail -n 10 "$aihc_log" | sed 's/^/  /'
		set_ghc_row "$name" "$version" "fail" "-" "$(failure_reason "$status" "$aihc_log")"
		rm -rf "$source_directory"
		return
	fi
	echo "  ok"

	test_package "$name" "$version" "$source_directory"
	set_ghc_row "$name" "$version" "pass" "$tests" "$test_error"
	rm -rf "$source_directory"
}

# Sort the rows of each table by package name and write the survey file.
write_survey() {
	local name version aihc_status tests error
	sort -t$'\t' -k1,1 -o "$ghc_rows" "$ghc_rows"
	sort -t$'\t' -k1,1 -o "$no_ghc_rows" "$no_ghc_rows"

	ghc_count="$(wc -l <"$ghc_rows" | tr -d ' ')"
	aihc_count="$(awk -F'\t' '$3 == "pass"' "$ghc_rows" | wc -l | tr -d ' ')"
	no_ghc_count="$(wc -l <"$no_ghc_rows" | tr -d ' ')"
	test_pass_count="$(awk -F'\t' '$4 == "pass"' "$ghc_rows" | wc -l | tr -d ' ')"
	test_fail_count="$(awk -F'\t' '$4 == "fail"' "$ghc_rows" | wc -l | tr -d ' ')"
	test_ghc_fail_count="$(awk -F'\t' '$4 == "ghc fail"' "$ghc_rows" | wc -l | tr -d ' ')"

	mkdir -p "$(dirname "$output")"
	{
		cat <<-'HEADER'
	# Hackage survey

	This file tells which Hackage packages compile with GHC and with aihc.
	`scripts/hackage-survey.sh` adds packages to the two tables below.
	On each run, the script takes the most downloaded Hackage packages that are
	not in the tables. For each new package, the script compiles the latest
	release with `cabal build` and GHC. If GHC compiles it, the script compiles
	the same release with `aihc install NAME-VERSION --lint`. Then, the script
	runs the test suites of the release with `cabal test`. If they pass with
	GHC, the script runs them with `aihc test DIR --lint`. Both compilers use
	optimization level 1: cabal gives `-O1` to GHC, and the script gives `-O 1`
	to aihc. The option `-O LEVEL` sets a different level for aihc. The aihc
	of these commands is the aihc of the checkout. The released aihc runs it with
	`aihc run exe:aihc`.

	The Tests column gives one of these values:

	- `pass`: all test suites pass with GHC and with aihc.
	- `fail`: all test suites pass with GHC, and a test suite fails with aihc.
	- `ghc fail`: a test suite fails with GHC, and aihc does not run them.
	- `none`: the package has no test suite.
	- `-`: the script did not run the test suites.

	Run the script with `nix run .#hackage-survey`. Give the names of packages
	as arguments to survey those packages instead of the download list.
	The script does not compile a package that is in a table again. To compile
	a package again, remove its row. To run only the test suites of the
	packages with the Tests value `-`, give the option `--tests-only`. To
	compile again the packages that failed with aihc, give the option
	`--recheck-failures`.

	HEADER
		echo "## Summary"
		echo
		echo "- Packages that compile with GHC: $ghc_count"
		echo "- Packages that compile with aihc: $aihc_count"
		echo "- Packages that do not compile with GHC: $no_ghc_count"
		echo "- Packages whose test suites pass with aihc: $test_pass_count"
		echo "- Packages whose test suites fail with aihc: $test_fail_count"
		echo "- Packages whose test suites fail with GHC: $test_ghc_fail_count"
		echo
		echo "## Packages that compile with GHC"
		echo
		echo "| Package | Version | AIHC | Tests | Error |"
		echo "| ------- | ------- | ---- | ----- | ----- |"
		while IFS=$'\t' read -r name version aihc_status tests error; do
			echo "| $name | $version | $aihc_status | $tests | $error |"
		done <"$ghc_rows"
		echo
		echo "## Packages that do not compile with GHC"
		echo
		echo "| Package | Version | Error |"
		echo "| ------- | ------- | ----- |"
		while IFS=$'\t' read -r name version error; do
			echo "| $name | $version | $error |"
		done <"$no_ghc_rows"
	} >"$output"
}

# Print the row of the package $1 in the form "table: columns". The table
# is "ghc" or "no-ghc". Print nothing when the package has no row.
row_of() {
	awk -F'\t' -v name="$1" '$1 == name { print "ghc: " $0 }' "$ghc_rows"
	awk -F'\t' -v name="$1" '$1 == name { print "no-ghc: " $0 }' "$no_ghc_rows"
}

# Compile one package of the GHC table again with aihc. The arguments are the
# columns of its old row. The package is in the GHC table, so GHC compiled it
# before, and the script does not compile it with GHC again. The test suites
# run only when the old row has a test result. They run only with aihc, and
# only when they passed with GHC before. The new row replaces the old row.
# A change of the aihc result, the test result or the error text is a change.
recheck_package() {
	local name="$1" version="$2" old_aihc="$3" old_tests="$4" old_error="$5"
	local saved_run_tests="$run_tests" new_row old_row change new_aihc new_tests new_error
	awk -F'\t' -v name="$name" '$1 != name' "$ghc_rows" >"$ghc_rows.new"
	mv "$ghc_rows.new" "$ghc_rows"
	if [ "$old_tests" = "-" ]; then
		run_tests="no"
	fi
	recheck_ghc_tests="pass"
	if [ "$old_tests" = "ghc fail" ]; then
		recheck_ghc_tests="fail"
	fi
	survey_package "$name-$version"
	run_tests="$saved_run_tests"

	new_row="$(row_of "$name")"
	old_row="ghc: $(printf '%s\t%s\t%s\t%s\t%s' "$name" "$version" "$old_aihc" "$old_tests" "$old_error")"
	if [ "$new_row" = "$old_row" ]; then
		echo "  $name-$version: no change"
		return
	fi
	case "$new_row" in
	"ghc: "*)
		IFS=$'\t' read -r _ _ new_aihc new_tests new_error <<<"${new_row#ghc: }"
		if [ "$new_aihc" = "$old_aihc" ] && [ "$new_tests" = "$old_tests" ]; then
			change="error \`$old_error\` -> \`$new_error\`"
			new_error=""
		else
			change="aihc \`$old_aihc\` -> \`$new_aihc\`, tests \`$old_tests\` -> \`$new_tests\`"
		fi
		;;
	"no-ghc: "*)
		IFS=$'\t' read -r _ _ new_error <<<"${new_row#no-ghc: }"
		change="the package is in the table of packages that do not compile with GHC now"
		;;
	*)
		new_error=""
		change="the package has no row now"
		;;
	esac
	echo "  $name-$version: CHANGED: $change"
	if [ -n "$changes_file" ]; then
		# shellcheck disable=SC2016 # The backticks are Markdown.
		printf -- '- `%s-%s`: %s%s\n' "$name" "$version" "$change" "${new_error:+ (\`$new_error\`)}" >>"$changes_file"
	fi
}

if [ -n "$changes_file" ]; then
	: >"$changes_file"
fi

# The file is written after each package, so a stopped run keeps its results.
if [ "$recheck" = "yes" ]; then
	# The rows come on file descriptor 3, because cabal and aihc can read
	# the standard input.
	while IFS=$'\t' read -r -u 3 name version aihc_status tests error; do
		recheck_package "$name" "$version" "$aihc_status" "$tests" "$error"
		write_survey
	done 3<"$recheck_rows"
else
	for package in "${packages[@]}"; do
		survey_package "$package"
		write_survey
	done
fi

echo "Wrote $output. GHC pass: $ghc_count. aihc pass: $aihc_count. GHC fail: $no_ghc_count. Tests pass with aihc: $test_pass_count."
