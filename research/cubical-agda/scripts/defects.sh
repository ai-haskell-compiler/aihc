#!/usr/bin/env bash
# Put defects into each version of the queue, and show which method finds them.
# Then compare the table with `scripts/defects.out`. Run `scripts/check.sh` first,
# because it writes the Haskell for `Queue.agda`.
#
# Each defect has a `sed` program for the Haskell version and one for the two
# Agda versions. If a defect obeys the constructor `move`, its program also
# gives the correct clause for `move`. Then `Queue.agda` alone accepts it.
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/agda.bash
root=$PWD
# Use the released aihc of the development environment.
[ -n "${IN_NIX_SHELL:-}" ] || exec nix develop --quiet "$repository" --command "$root/scripts/defects.sh"
defects="$work/defects"
rm -rf "$defects"
mkdir -p "$defects"

# Build the dependencies one time, before the builds that run at the same time.
aihc build package --ignore-project -O1 -w --only-dependencies --executable queue-test >/dev/null

# The first argument is the name of the log. The other ones are the command.
result() { if "${@:2}" >"log-$1" 2>&1; then echo "Not found"; else echo "Found"; fi; }

defect() {
  local name=$1 haskell=$2 agda_code=$3 directory="$defects/${1// /-}"
  mkdir -p "$directory"
  cp "$root"/agda/*.agda "$directory"
  cp -r "$root/package" "$directory"
  cd "$directory"
  sed -i -E "$haskell" package/tests/PlainQueue.hs
  sed -i -E "$agda_code" Queue.agda Plain.agda
  # The defect must be in all versions.
  for file in Queue.agda Plain.agda; do ! cmp -s "$file" "$root/agda/$file" || exit 1; done
  ! cmp -s package/tests/PlainQueue.hs "$root/package/tests/PlainQueue.hs" || exit 1
  # The copy is three directories lower than the package.
  sed -i "s|\.\./\.\./\.\./\.aihc-target/cubical-agda/generated|$work/generated|" package/cubical-agda-queue.cabal
  aihc build package --ignore-project -O1 -w --executable queue-test --build-root build -o bin >log-build 2>&1
  echo "| $name | $(result tests bin/queue-test) | $(result Plain agda Plain.agda) | $(result Queue agda Queue.agda) | $(result Laws agda Laws.agda) |" >row
}

defects() {
  defect "1. A new element goes to the front" \
    's/= Pair front \(x : back\)/= Pair (x : front) back/' \
    's/(enqueue x \(pair front back\) *=).*/\1 pair (x ∷ front) back/
     s/= enqueue-move x front y back i/= move (x ∷ front) y back i/' &
  defect "2. A new element is lost" \
    's/= Pair front \(x : back\)/= Pair front back/' \
    's/(enqueue x \(pair front back\) *=).*/\1 pair front back/
     s/= enqueue-move x front y back i/= move front y back i/' &
  defect "3. The back list is not reversed" \
    's/uncons \(reverse back\)/uncons back/' \
    's/uncons \(reverse back\)/uncons back/' &
  defect "4. The back list is lost" \
    's/Just \(x, Pair front back\)/Just (x, Pair front [])/' \
    's/just \(x , pair front back\)/just (x , pair front [])/' &
  defect "5. The queue looks empty too early" \
    's/= uncons \(reverse back\)/= Nothing/' \
    's/= uncons \(reverse back\)/= nothing/' &
  defect "6. The order is wrong after 1,000 elements" \
    's/^enqueue x .*/enqueue x (Pair front back)\n  | null (drop 1000 back) = Pair front (x : back)\n  | otherwise = Pair (front ++ back) [x]/' \
    's/^enqueue : .*/open import Agda.Builtin.Nat using (Nat; suc; zero)\n\nchoose : Nat → List A → B → B → B\nchoose n       []       few many = few\nchoose zero    (_ ∷ _)  few many = many\nchoose (suc n) (_ ∷ xs) few many = choose n xs few many\n\n&/
     s/(enqueue x \(pair front back\) *=).*/\1 choose 1000 back (pair front (x ∷ back)) (pair (front ++ back) (x ∷ []))/' &
  defect "7. A new function sees only the front list" \
    's/^(module PlainQueue \(Queue, )/\1isEmpty, /; $a isEmpty :: Queue a -> Bool\nisEmpty (Pair front _) = null front' \
    's/^toList : .*/open import Agda.Builtin.Bool\n\nisEmpty : Queue A → Bool\nisEmpty (pair [] _) = true\nisEmpty (pair (_ ∷ _) _) = false\n\n&/' &
  wait
}
defects

table() {
  echo "| Defect | Property tests | Plain proofs | \`Queue.agda\` | \`Laws.agda\` |"
  echo "| --- | --- | --- | --- | --- |"
  cat "$defects"/*/row
}
table
diff -u scripts/defects.out <(table)
