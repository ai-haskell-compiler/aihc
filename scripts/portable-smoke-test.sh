#!/usr/bin/env bash
# Test the portable x86-64 executable of aihc on an emulated processor.
#
# The default processor has only the first x86-64 instruction set: no
# SSE4.2, no POPCNT, no AVX, and no BMI2. An instruction that the processor
# does not have stops the program. The processors of the test machines have
# these instructions, so a run without the emulator does not find an error.
#
# The machine itself installs the core libraries, because the emulator is
# slow. Then the emulated aihc compiles a program with these libraries, and
# the emulated program runs. The program multiplies and divides large
# Integer values, because the runtime has a mulx kernel for them.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/portable-smoke-test.sh --aihc FILE [--cpu MODEL]

  --aihc FILE  The portable release executable
  --cpu MODEL  The processor model of qemu-x86_64 (default: qemu64)
  --help       Show this message
USAGE
}

aihc=""
cpu="qemu64"

while [ "$#" -gt 0 ]; do
	case "$1" in
	--aihc)
		aihc="${2:?--aihc needs a file}"
		shift 2
		;;
	--cpu)
		cpu="${2:?--cpu needs a model}"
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

if [ -z "$aihc" ]; then
	usage >&2
	exit 2
fi
case "$aihc" in
/*) ;;
*) aihc="$PWD/$aihc" ;;
esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

# A release must not read the checkout.
unset AIHC_CORE_LIBS_ROOT
cd "$work"

cat >Main.hs <<'HASKELL'
module Main (main) where

main :: IO ()
main = do
  let factorial = product [1 .. 200 :: Integer]
      power = 3 ^ (2000 :: Int) * 7 ^ (1500 :: Int) :: Integer
  print (factorial `mod` 1000000007)
  print (power `div` 3 ^ (1999 :: Int) == 3 * 7 ^ (1500 :: Int))
HASKELL
printf '722479105\nTrue\n' >expected

# Run aihc after the given command, and compare the output of the program.
check() {
	local name="$1"
	shift
	"$@" "$aihc" build Main.hs \
		--target llvm \
		--store "$work/store" \
		--build-root "$work/build-$name" \
		--output "$work/$name"
	"$@" "$work/$name" >"$work/$name.stdout"
	if ! diff expected "$work/$name.stdout" >&2; then
		echo "The program does not give the expected output ($name)." >&2
		exit 1
	fi
	echo "The program gives the expected output ($name)."
}

echo "Installing the core libraries and building the program"
check machine env

echo "Building and running the program on the emulated processor $cpu"
check emulator qemu-x86_64 -cpu "$cpu"
