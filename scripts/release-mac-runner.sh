#!/usr/bin/env bash
# Run one job of the Release workflow on this Mac, in a temporary macOS
# virtual machine.
#
# GitHub sometimes has no free macOS runner, and then it cancels the job. The
# script makes a virtual machine, registers a runner in it, and sets the
# repository variable RELEASE_MACOS_RUNNER to the label of the runner. The
# Release workflow sends its macOS job to that label. Without the variable, the
# job uses a runner of GitHub. The runner takes only one job. Then the script
# deletes the variable, the runner, and the virtual machine.
#
# The repository is public, and a pull request can ask for any label. Thus the
# label is random, and the script deletes the variable when the job starts.
# The virtual machine gets no login of this Mac and none of its directories,
# but it can connect to the local network.
#
# macOS has bash 3.2, so the script does not use newer features.
set -euo pipefail

repository="ai-haskell-compiler/aihc"
variable="RELEASE_MACOS_RUNNER"
image="ghcr.io/cirruslabs/macos-sequoia-base:latest"
# The disk of the image has a fixed size of 50 GB, which the script does not
# increase. macOS uses about half of it. The rest is the storage of the job.
minimum_free_gib=10
memory_gib=12
cpus=""
delete_image=0

usage() {
	cat <<'USAGE'
Usage: scripts/release-mac-runner.sh [OPTION]...

  --cpu N      Give N processors to the virtual machine (default: all)
  --memory GIB Give GIB of memory to the virtual machine (default: 12)
  --delete-image
               Also delete the downloaded image at the end
  --help       Show this message

The script needs a Mac with Apple silicon and macOS 14 or later, and these
tools:

  tart  brew install openai/tools/tart
  gh    brew install gh, with the login of an administrator of the repository

The first run downloads an image of about 24 GiB, which Tart keeps in ~/.tart.
The virtual machine has a disk of 50 GB. It uses the storage of the Mac only
for the data that it writes, and the script deletes it at the end.
Start the Release workflow when the script tells you. Do not start it before,
because the workflow selects the runner at its start. To stop, press Ctrl-C.
USAGE
}

fail() {
	echo "error: $*" >&2
	exit 1
}

while [ "$#" -gt 0 ]; do
	case "$1" in
	--cpu)
		cpus="${2:?--cpu needs a number}"
		shift 2
		;;
	--memory)
		memory_gib="${2:?--memory needs a number}"
		shift 2
		;;
	--delete-image)
		delete_image=1
		shift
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

[ "$(uname -s)-$(uname -m)" = Darwin-arm64 ] || fail "The script needs a Mac with Apple silicon."
for tool in tart gh; do
	command -v "$tool" >/dev/null || fail "$tool is not installed. See --help."
done
[ "$(gh api "repos/$repository" --jq .permissions.admin)" = true ] ||
	fail "The login of gh is not an administrator of $repository."
host_memory_gib=$(($(sysctl -n hw.memsize) / 1024 / 1024 / 1024))
[ "$((memory_gib + 4))" -le "$host_memory_gib" ] ||
	fail "This Mac has $host_memory_gib GiB of memory. Keep 4 GiB for macOS, and give less with --memory."
if gh api "repos/$repository/actions/variables/$variable" >/dev/null 2>&1; then
	fail "The variable $variable exists. If no other copy of this script runs, delete it: gh variable delete $variable --repo $repository"
fi

name="aihc-release-$(openssl rand -hex 8)"
runner_id=""
variable_set=0
vm_process=""
runner_process=""

delete_variable() {
	[ "$variable_set" -eq 1 ] || return 0
	if gh api -X DELETE "repos/$repository/actions/variables/$variable" >/dev/null; then
		variable_set=0
	else
		echo "warning: Delete the variable $variable. If it stays, the next release waits for this runner." >&2
	fi
}

cleanup() {
	status=$?
	trap - EXIT
	trap '' INT TERM HUP
	set +e
	echo "Delete the runner and the virtual machine."
	delete_variable
	# GitHub removes the runner itself after its job. Then this call fails.
	[ -z "$runner_id" ] || gh api -X DELETE "repos/$repository/actions/runners/$runner_id" >/dev/null 2>&1
	[ -z "$runner_process" ] || kill "$runner_process" 2>/dev/null
	if [ -n "$vm_process" ]; then
		tart stop "$name" >/dev/null 2>&1
		wait "$vm_process" 2>/dev/null
	fi
	if tart get "$name" >/dev/null 2>&1; then
		tart delete "$name" || echo "warning: Delete the virtual machine: tart delete $name" >&2
	fi
	[ "$delete_image" -eq 0 ] || tart delete "$image"
	exit "$status"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM HUP

echo "Make the virtual machine $name."
# Without this variable, Tart can delete other images to make space.
export TART_NO_AUTO_PRUNE=1
tart clone "$image" "$name"
tart set "$name" --cpu "${cpus:-$(sysctl -n hw.ncpu)}" --memory "$((memory_gib * 1024))"
# caffeinate keeps the Mac awake while the virtual machine runs.
caffeinate -ims tart run "$name" --no-graphics --no-audio &
vm_process=$!

echo "Wait for the start of macOS."
attempts=0
until tart exec "$name" /usr/bin/true >/dev/null 2>&1; do
	kill -0 "$vm_process" 2>/dev/null || fail "The virtual machine stopped."
	attempts=$((attempts + 1))
	[ "$attempts" -lt 60 ] || fail "The virtual machine did not start in 5 minutes."
	sleep 5
done
free_gib=$(tart exec "$name" /bin/df -g /System/Volumes/Data | awk 'NR == 2 {print $4}')
echo "The virtual machine has $free_gib GiB of free storage."
[ "$free_gib" -ge "$minimum_free_gib" ] || fail "The job needs $minimum_free_gib GiB of free storage."

# This configuration is only for one runner and one job. It goes through the
# standard input, so it is not in the process list. No login of gh goes into
# the virtual machine.
registration=$(gh api -X POST "repos/$repository/actions/runners/generate-jitconfig" \
	-f name="$name" -F runner_group_id=1 -f "labels[]=$name" -f work_folder=_work \
	--jq '"\(.runner.id) \(.encoded_jit_config)"')
runner_id="${registration%% *}"
# shellcheck disable=SC2016 # The shell in the virtual machine expands this.
tart exec -i "$name" /bin/bash -lc \
	'read -r configuration && cd ~/actions-runner && exec ./run.sh --jitconfig "$configuration"' \
	<<<"${registration#* }" &
runner_process=$!
unset registration

runner_state() {
	gh api "repos/$repository/actions/runners/$runner_id" --jq '"\(.status) \(.busy)"' 2>/dev/null || true
}

attempts=0
until case "$(runner_state)" in online*) true ;; *) false ;; esac do
	kill -0 "$runner_process" 2>/dev/null || fail "The runner stopped."
	attempts=$((attempts + 1))
	[ "$attempts" -lt 60 ] || fail "The runner did not connect to GitHub in 5 minutes."
	sleep 5
done

variable_set=1
gh api -X POST "repos/$repository/actions/variables" -f name="$variable" -f value="$name" >/dev/null
cat <<MESSAGE

The runner is ready. Start the Release workflow now, for example with:

  gh workflow run release.yml --repo $repository --ref main -F draft-release=true

Keep this script in operation until the macOS job ends.

MESSAGE

while kill -0 "$runner_process" 2>/dev/null; do
	if [ "$variable_set" -eq 1 ] && [ "$(runner_state)" = "online true" ]; then
		echo "The job started."
		delete_variable
	fi
	sleep 10
done
wait "$runner_process"
echo "The runner completed its job. See the result on GitHub."
