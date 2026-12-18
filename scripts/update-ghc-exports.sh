#!/usr/bin/env bash
# Write the exports that GHC gives for the modules of the core libraries.
#
# A test of the aihc spec suite compares these files with the exports of
# the core libraries. A core library must not export a name that GHC does
# not export. Otherwise, a program can compile with aihc and fail with GHC.
#
# Each core library is a standin for one or more GHC packages. The script
# looks for each exposed module of the core library in these GHC packages,
# in the given order. The emulated GHC release of
# bin/aihc/libs/hackage/src/Aihc/Hackage/Release.hs sets the GHC version.
# When that release changes, change ghc_attribute and run this script again.
set -euo pipefail

ghc_attribute="nixpkgs#haskell.compiler.ghc9124"
output=bin/aihc/test/Test/Fixtures/ghc-exports
work="$(mktemp -d)"
trap 'rm -r "$work"' EXIT

# The exposed and the reexported modules of a cabal file.
modules() {
  awk '
    /^  (exposed|reexported)-modules:/ { listing = 1; next }
    listing && /^ +[A-Z]/ { gsub(",", "", $1); print $1; next }
    listing && !/^ *$/ { listing = 0 }
  ' "$1" | sort -u
}

for library in aihc-prim aihc-base aihc-internal aihc-template-haskell; do
  modules "core-libs/$library/$library.cabal" > "$work/$library.modules"
done

nix shell "$ghc_attribute" --command bash -c '
  set -euo pipefail
  work="$1"
  output="$2"
  shift 2
  ghc -package ghc -package exceptions -O0 -outputdir "$work" -o "$work/dump" scripts/ghc-exports/Dump.hs >/dev/null
  libdir="$(ghc --print-libdir)"
  mkdir -p "$output"
  while [ "$#" -gt 0 ]; do
    library="$1"
    packages="$2"
    shift 2
    mapfile -t names < "$work/$library.modules"
    echo "Write the GHC exports for $library from $packages"
    "$work/dump" "$libdir" "$packages" "${names[@]}" > "$output/$library.txt"
  done
' update-ghc-exports "$work" "$output" \
  aihc-prim ghc-prim \
  aihc-base base,ghc-bignum,ghc-experimental,ghc-internal \
  aihc-internal ghc-internal \
  aihc-template-haskell template-haskell
