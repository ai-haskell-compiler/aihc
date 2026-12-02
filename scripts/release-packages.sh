#!/usr/bin/env bash
# Make the Debian and RPM packages of aihc from a compressed Linux release
# executable.
# packaging/nfpm.yaml gives the contents and the dependencies of the
# packages. The packages contain the same executable as the release file.
set -euo pipefail

usage() {
	cat <<'USAGE'
Usage: scripts/release-packages.sh --binary FILE --version VERSION --output DIR

  --binary FILE      The compressed release executable aihc-VERSION-linux-ARCH.gz
  --version VERSION  The release version, for example 0.3.0 or 0.3.0-abc1234
  --output DIR       Write the .deb and .rpm files to DIR
  --help             Show this message
USAGE
}

binary=""
version=""
output=""

while [ "$#" -gt 0 ]; do
	case "$1" in
	--binary)
		binary="${2:?--binary needs a file}"
		shift 2
		;;
	--version)
		version="${2:?--version needs a version}"
		shift 2
		;;
	--output)
		output="${2:?--output needs a directory}"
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

if [ -z "$binary" ] || [ -z "$version" ] || [ -z "$output" ]; then
	usage >&2
	exit 2
fi

repo_root="$(cd "$(dirname "$0")/.." && pwd)"
case "$(basename "$binary")" in
aihc-"$version"-linux-amd64.gz) arch=amd64 ;;
*)
	echo "The file $binary is not aihc-$version-linux-amd64.gz." >&2
	exit 1
	;;
esac

work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
gzip -d -c "$binary" >"$work/aihc"
chmod 755 "$work/aihc"
cp "$repo_root/LICENSE" "$work/LICENSE"

mkdir -p "$output"
export AIHC_PACKAGE_ARCH="$arch"
export AIHC_PACKAGE_VERSION="$version"
output="$(cd "$output" && pwd)"
cd "$work"
for packager in deb rpm; do
	nfpm package \
		--config "$repo_root/packaging/nfpm.yaml" \
		--packager "$packager" \
		--target "$output"
done
