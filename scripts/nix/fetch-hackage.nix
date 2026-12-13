# Fixed-output fetchers for files from Hackage.
#
# Do not use `pkgs.fetchurl` or `pkgs.fetchzip` for Hackage. After a failed
# attempt, their builder keeps the partial file and tries to continue it with
# a `Range` request. Hackage ignores `Range` and sends the full file with
# status 200. Thus curl stops with error 33 on each retry, and one stream
# reset makes the fetch fail (issue #4199). This fetcher deletes the partial
# file and starts each attempt again from the first byte.
#
# The derivation names and output hashes are the same as those of
# `pkgs.fetchurl` and `pkgs.fetchzip`. Thus the store paths do not change.
{pkgs}: let
  inherit (pkgs) lib;

  attempts = 5;

  fetch = {
    name,
    url,
    outputHashMode,
    outputHash,
    postFetch ? "",
  }:
    pkgs.stdenvNoCC.mkDerivation {
      inherit name url outputHashMode outputHash postFetch;
      outputHashAlgo =
        if lib.hasPrefix "sha256-" outputHash
        then null
        else "sha256";
      nativeBuildInputs = [pkgs.curl];
      SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
      impureEnvVars = lib.fetchers.proxyImpureEnvVars;
      preferLocalBuild = true;
      buildCommand = ''
        downloadedFile="$TMPDIR/download"
        attempt=1
        while true; do
          echo "trying $url (attempt $attempt of ${toString attempts})"
          rm -f "$downloadedFile"
          if curl --location --max-redirs 20 --fail --connect-timeout 15 \
            --output "$downloadedFile" "$url"; then
            break
          fi
          if [ "$attempt" -ge ${toString attempts} ]; then
            echo "error: cannot download $url" >&2
            exit 1
          fi
          sleep $((attempt * 2))
          attempt=$((attempt + 1))
        done
        runHook postFetch
      '';
    };
in {
  # One file, as `pkgs.fetchurl` gives it. Give `hash` as an SRI hash or
  # `sha256` as a base-32 or base-16 hash.
  file = {
    url,
    name ? baseNameOf url,
    hash ? null,
    sha256 ? null,
  }:
    fetch {
      inherit name url;
      outputHashMode = "flat";
      outputHash =
        if hash != null
        then hash
        else sha256;
      postFetch = ''
        mv "$downloadedFile" "$out"
      '';
    };

  # The unpacked contents of the one top directory of a tar archive, as
  # `pkgs.fetchzip` gives them.
  unpacked = {
    url,
    hash,
    name ? "source",
  }:
    fetch {
      inherit name url;
      outputHashMode = "recursive";
      outputHash = hash;
      postFetch = ''
        unpackDir="$TMPDIR/unpack"
        mkdir "$unpackDir"
        tar -xzf "$downloadedFile" -C "$unpackDir"
        chmod -R +w "$unpackDir"
        if [ "$(ls -A "$unpackDir" | wc -l)" != 1 ]; then
          echo "error: $url must contain one top directory" >&2
          exit 1
        fi
        mv "$unpackDir/$(ls -A "$unpackDir")" "$out"
        chmod 755 "$out"
      '';
    };
}
