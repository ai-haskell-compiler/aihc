#!/usr/bin/env bash
# Let the kernel of this AMD64 Linux host run ARM64 Linux programs with QEMU.
# The script needs root permissions, and the change stays until a restart.
#
# Usage: nix develop .#linux-arm64 --command scripts/register-qemu-arm64.sh
set -euo pipefail

registry=/proc/sys/fs/binfmt_misc
qemu="$(readlink -f "$(command -v qemu-aarch64)")"
as_root=()
if [ "$(id -u)" -ne 0 ]; then
  as_root=(sudo)
fi

if [ ! -e "$registry/register" ]; then
  "${as_root[@]}" mount -t binfmt_misc none "$registry"
fi
if [ -e "$registry/qemu-aarch64" ]; then
  echo "The kernel already has a qemu-aarch64 entry."
  exit 0
fi
# The magic bytes are the start of an ELF executable for machine 183. The
# last mask byte pair accepts position-independent and fixed executables.
# The F flag opens QEMU now, so that a sandbox does not need its path.
magic='\x7fELF\x02\x01\x01\x00\x00\x00\x00\x00\x00\x00\x00\x00\x02\x00\xb7\x00'
mask='\xff\xff\xff\xff\xff\xff\xff\x00\xff\xff\xff\xff\xff\xff\xff\xff\xfe\xff\xff\xff'
printf '%s' ":qemu-aarch64:M::$magic:$mask:$qemu:F" | "${as_root[@]}" tee "$registry/register" >/dev/null
