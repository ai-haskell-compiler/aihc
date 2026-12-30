#!/usr/bin/env bash
# Check that an AMD64 executable runs on each AMD64 processor.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/check-portable-executable.sh AIHC

  AIHC    The static AMD64 Linux executable of a portable aihc

The script disassembles the Haskell code and the runtime in AIHC. It fails
when it finds an instruction that is not in the baseline of AMD64. Then it
builds a program with AIHC on a processor that has only the baseline, and
runs the program there. QEMU emulates this processor.
USAGE
}

if [ "$#" -ne 1 ] || [ "$1" = --help ]; then
	usage
	[ "$#" -eq 1 ] && exit 0
	exit 2
fi
case "$1" in
/*) aihc="$1" ;;
*) aihc="$PWD/$1" ;;
esac

# The instructions of AVX, FMA3, BMI1, BMI2, LZCNT, POPCNT, and SSE4.2.
# tzcnt is not in the list: an older processor runs it as bsf, and Clang
# uses it in baseline code only where the two results are the same.
#
# The check does not read the C libraries. For example, zstd and crypton
# have functions for modern processors, which they select at run time. In a
# whole-program build, the symbols of the Haskell code have no name. This
# code is one range, from the first symbol without a name to main. The
# functions of the runtime have the prefix aihc_.
modern='(v[a-z0-9]+|mulx|pdep|pext|shlx|shrx|sarx|rorx|andn|bzhi|blsr|blsi|blsmsk|bextr|lzcnt|popcnt|crc32)[bwlq]?'
range="$(nm --numeric-sort "$aihc" | awk '
	$2 ~ /^[tT]$/ && NF == 2 && first == "" { first = $1 }
	$3 == "main" { last = $1 }
	END { print first, last }
')"
read -r first last <<<"$range"
if [ -z "$first" ] || [ -z "$last" ] || [[ ! "$first" < "$last" ]]; then
	echo "The check cannot find the Haskell code in $aihc." >&2
	exit 1
fi
found="$(
	{
		objdump --disassemble --no-show-raw-insn --start-address="0x$first" --stop-address="0x$last" "$aihc" |
			awk '$1 ~ /^[0-9a-f]+:$/ { print "Haskell", $1, $2 }' ||
			exit 1
		objdump --disassemble --no-show-raw-insn --start-address="0x$last" "$aihc" |
			awk '/^[0-9a-f]+ </ { name = $2 } name ~ /^<aihc_/ && $1 ~ /^[0-9a-f]+:$/ { print name, $1, $2 }'
	} | awk -v modern="^$modern\$" '
		{ total[$1 == "Haskell" ? "Haskell" : "runtime"] += 1 }
		$3 ~ modern && $3 !~ /^ver[rw]$/ { print }
		END { if (total["Haskell"] == 0 || total["runtime"] == 0) print "One of the two parts has no instructions." }
	'
)"
if [ -n "$found" ]; then
	echo "$aihc has instructions that an older processor does not have:" >&2
	head -n 40 <<<"$found" >&2
	echo "The number of these instructions is $(wc -l <<<"$found")." >&2
	exit 1
fi
echo "The Haskell code and the runtime have no instruction of a modern processor."

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cd "$work"
unset AIHC_CORE_LIBS_ROOT
cat >Main.hs <<'HASKELL'
module Main (main) where

import Data.Bits (countLeadingZeros, countTrailingZeros, popCount, rotateL)

main :: IO ()
main = do
  value <- fmap read getLine :: IO Int
  print (popCount value, countLeadingZeros value, countTrailingZeros value, rotateL value 7)
  print (product [1 .. toInteger value])
HASKELL
build=(build Main.hs --store "$work/store" --build-root "$work/build")

# The core libraries take most of the time. Thus the host runs the first
# build, and QEMU runs the second build of the changed program.
"$aihc" "${build[@]}" --output "$work/first"
echo "  print (value * value)" >>Main.hs
qemu-x86_64 -cpu qemu64 "$aihc" "${build[@]}" --output "$work/program"
qemu-x86_64 -cpu qemu64 "$work/program" <<<"24" >output
diff - output <<'OUTPUT'
(2,59,3,3072)
620448401733239439360000
576
OUTPUT
echo "aihc and its program run on the qemu64 processor."
