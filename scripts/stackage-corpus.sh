#!/usr/bin/env bash
# Publish the corpus of `aihc-dev stackage prepare` to R2, or download it.
#
# Usage: scripts/stackage-corpus.sh download|publish [SNAPSHOT]
#
# SNAPSHOT is the name that you give to `prepare`. The default is lts-25.
# A published archive has the SHA-256 of its contents in its name, thus it
# never changes. The small file SNAPSHOT.latest names the newest archive.
#
# All platforms use one corpus: the text for AMD64 Linux.
#
# `publish` needs AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, and
# AWS_ENDPOINT_URL. `download` needs no credentials.
set -euo pipefail
command=${1:-}
snapshot=${2:-lts-25}
state=${AIHC_STACKAGE_STATE:-.aihc-target/stackage-bench}
bucket=${AIHC_STACKAGE_BUCKET:-aihc-cache}
public_url=${AIHC_STACKAGE_URL:-https://aihc-cache.aihc.app}
# All platforms use the corpus of AMD64 Linux.
prefix="stackage-corpus/x86_64-linux"

fail() {
  echo "$1" >&2
  exit 1
}

put() {
  # The configuration comes from a pipe, thus `ps` does not show the key.
  curl --fail --silent --show-error --retry 3 --aws-sigv4 "aws:amz:auto:s3" \
    --config <(printf 'user = "%s:%s"\n' "$AWS_ACCESS_KEY_ID" "$AWS_SECRET_ACCESS_KEY") \
    --header "Cache-Control: $3" --upload-file "$1" --output /dev/null \
    "${AWS_ENDPOINT_URL%/}/$bucket/$prefix/$2"
}

mkdir -p "$state"
temporary=$(mktemp -d "$state/.corpus.XXXXXX")
trap 'rm -rf "$temporary"' EXIT

case "$command" in
  publish)
    [[ "$(uname -sm)" == "Linux x86_64" ]] || fail "Publish the corpus from AMD64 Linux. Other hosts cannot make all of it."
    : "${AWS_ACCESS_KEY_ID:?}" "${AWS_SECRET_ACCESS_KEY:?}" "${AWS_ENDPOINT_URL:?}"
    [[ -f "$state/$snapshot.name" ]] || fail "The snapshot $snapshot is not prepared."
    name=$(cat "$state/$snapshot.name")
    [[ -f "$state/$name/corpus.tsv" ]] || fail "The snapshot $name is not prepared."
    # The directory `flat` lets a later `prepare` continue from this corpus.
    # The build output, the interfaces, and the known failures stay here.
    tar -C "$state" --sort=name --owner=0 --group=0 --numeric-owner --mtime=@0 \
      --exclude="$name/flat/.build" --exclude="$name/flat/.partial" \
      -cf - "$name"/{corpus.tsv,snapshot.yaml,global-hints.yaml,text,flat} |
      zstd -q -T0 -15 --long=27 -o "$temporary/archive"
    sum=$(sha256sum "$temporary/archive" | cut -d ' ' -f 1)
    archive="$name-${sum:0:16}.tar.zst"
    put "$temporary/archive" "$archive" "public, max-age=31536000, immutable"
    # The archive must be there before a file names it.
    printf '%s %s %s\n' "$name" "$archive" "$sum" >"$temporary/latest"
    put "$temporary/latest" "$snapshot.latest" "no-cache"
    echo "Corpus: ${public_url%/}/$prefix/$archive"
    ;;
  download)
    curl --fail --silent --show-error --location --retry 3 --output "$temporary/latest" \
      "${public_url%/}/$prefix/$snapshot.latest" ||
      fail "There is no published corpus of $snapshot. Run 'just stackage prepare' on AMD64 Linux."
    read -r name archive sum <"$temporary/latest"
    [[ "$name" =~ ^[a-z0-9.-]+$ && "$archive" =~ ^[a-z0-9.-]+$ ]] || fail "The file $snapshot.latest is not correct."
    [[ ! -e "$state/$name" ]] || fail "$state/$name is already there. Delete it to download the corpus again."
    curl --fail --silent --show-error --location --retry 3 --output "$temporary/archive" \
      "${public_url%/}/$prefix/$archive"
    echo "$sum  $temporary/archive" | sha256sum --check --quiet
    mkdir "$temporary/new"
    zstd -q -d -c --long=27 "$temporary/archive" | tar -C "$temporary/new" -xf -
    mv "$temporary/new/$name" "$state/$name"
    printf '%s' "$name" >"$state/$snapshot.name"
    echo "Corpus: $state/$name"
    ;;
  *) fail "Usage: scripts/stackage-corpus.sh download|publish [SNAPSHOT]" ;;
esac
