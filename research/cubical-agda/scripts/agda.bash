# Source this file. It gets Agda and its cubical library from the nixpkgs of the
# flake, and it defines the function `agda`. The variable `work` is the
# directory for all output.
repository=$(git rev-parse --show-toplevel)
work="$repository/.aihc-target/cubical-agda"
mkdir -p "$work/data"

from_nixpkgs() { nix build --no-link --print-out-paths --inputs-from "$repository" "nixpkgs#$1"; }
agda_program="$(from_nixpkgs haskellPackages.Agda.bin)/bin/agda"
echo "$(from_nixpkgs agdaPackages.cubical)/cubical.agda-lib" >"$work/libraries"

# Agda writes interface files beside its own library, thus this library must be
# in a directory that Agda can change.
export LC_ALL=C.UTF-8 Agda_datadir="$work/data"
[ -d "$work/data/lib" ] || "$agda_program" --setup >/dev/null

agda() { "$agda_program" --library-file="$work/libraries" --library=cubical-0.9 --include-path=. "$@"; }
