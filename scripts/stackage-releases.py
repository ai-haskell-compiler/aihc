"""Compare the speed of the front end of released versions of AIHC.

Usage: just stackage-releases [RELEASE ...] [--package NAME ...] [--rounds N]

Each release gets the `aihc-dev stackage` command of a fixed commit of main,
with the patches in scripts/stackage-releases. One aihc builds all of them.
Thus a difference of the results is a difference of the source code of the
front end. docs/stackage-benchmark.md gives the details.
"""

import argparse
import hashlib
import os
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
PATCHES = ROOT / "scripts/stackage-releases"
WORK = ROOT / ".aihc-target/stackage-releases"

# The commit of main with the files of the tool that the patches change.
HARNESS = "55e03eecb34aade947b785a5851feabc0a843411"
HARNESS_FILES = [f"bin/aihc-dev/src/Aihc/Dev/{name}" for name in ("Stackage.hs", "Stackage/Corpus.hs", "Stackage/Measure.hs", "Stackage/Report.hs")]

OLD = ["harness", "command-line"]
RELEASES = {
    "1.0.0": OLD + ["1.0"],
    "1.0.1": OLD + ["1.0"],
    "1.0.2": OLD + ["1.0", "1.0.2"],
    "1.1.0": OLD + ["1.1"],
    "1.2.0": OLD + ["1.2"],
    "1.3.0": ["harness", "1.3"],
}
# The name for the checkout of this script. It needs no patch.
CHECKOUT = "checkout"

# The packages below these ones are also in the run.
DEFAULT_PACKAGES = ["aeson", "lens", "servant-server", "conduit", "mtl", "megaparsec", "vector"]

# The columns of the costs in the events file.
COSTS = ["parse", "read source", "parse imports", "resolve", "prepare package", "read interfaces", "write interfaces", "typecheck", "read interfaces", "write interfaces"]
# The checkout writes the costs of the later phases after these columns. The
# releases do not have them.
LATER_COSTS = 6
PARSE, RESOLVE, TYPECHECK, TYPECHECK_READ, TYPECHECK_WRITE = 0, 3, 7, 8, 9


def run(*command, cwd=ROOT, env=None, log=None):
    """Run a command. With a log file, the terminal shows only a failure."""
    environment = {**os.environ, **(env or {})}
    if log is None:
        subprocess.run([str(part) for part in command], cwd=cwd, env=environment, check=True)
        return
    with open(log, "w") as output:
        result = subprocess.run([str(part) for part in command], cwd=cwd, env=environment, stdout=output, stderr=subprocess.STDOUT)
    if result.returncode != 0:
        tail = "\n".join(Path(log).read_text(errors="replace").splitlines()[-25:])
        sys.exit(f"{tail}\n'{command[0]}' failed. The full log is {log}.")


def source_of(release):
    return ROOT if release == CHECKOUT else WORK / release / "source"


def make_source(release):
    """Make a worktree of the tag, with the tool. Keep a complete worktree."""
    source = source_of(release)
    stamp = WORK / release / "source.stamp"
    patches = [PATCHES / f"{name}.patch" for name in RELEASES[release]]
    wanted = HARNESS + "".join(path.read_text() for path in patches)
    if source.exists() and stamp.exists() and stamp.read_text() == wanted:
        return
    tag = f"v{release}"
    # A shallow clone has no tags and no old commits.
    if subprocess.run(["git", "cat-file", "-e", f"{tag}^{{commit}}"], cwd=ROOT, stderr=subprocess.DEVNULL).returncode != 0:
        run("git", "fetch", "--quiet", "--depth=1", "origin", "tag", tag, "--no-tags")
    if subprocess.run(["git", "cat-file", "-e", f"{HARNESS}^{{commit}}"], cwd=ROOT, stderr=subprocess.DEVNULL).returncode != 0:
        run("git", "fetch", "--quiet", "origin", "main")
    stamp.unlink(missing_ok=True)
    if not source.exists():
        run("git", "worktree", "prune")
        run("git", "worktree", "add", "--quiet", "--detach", source, tag)
    run("git", "reset", "--quiet", "--hard", tag, cwd=source)
    run("git", "checkout", "--quiet", HARNESS, "--", *HARNESS_FILES, cwd=source)
    for patch in patches:
        run("git", "apply", patch, cwd=source)
    stamp.write_text(wanted)


def build(release):
    """Build the aihc-dev of a release. All releases use the same compiler and the same options."""
    print(f"Build aihc-dev of {release}", flush=True)
    output = WORK / release / "bin"
    run("aihc", "build", "aihc-dev", "--locked", "-O1", "--executable", "aihc-dev", "-o", output, cwd=source_of(release), log=WORK / release / "build.log")
    return output / "aihc-dev"


def blocks(index):
    """The lines of each package of a corpus index, in the order of the file."""
    packages = {}
    lines = []
    with open(index, encoding="utf-8") as file:
        for line in file:
            if line.startswith("P\t"):
                lines = packages[line.split("\t")[1]] = []
            lines.append(line)
    return packages


def is_core(package):
    return package.startswith("aihc-")


def make_core(release, prepare, corpus):
    """Preprocess the core libraries of a release. The checkout does this for all releases."""
    # The packages of the corpus are for AMD64 Linux, on each host.
    root = WORK / release / "core-linux-amd64"
    directory = root / corpus.name
    stamp = WORK / release / "core.stamp"
    # The corpus gives the hidden names that the core libraries must export.
    wanted = hashlib.sha256((corpus / "corpus.tsv").read_bytes()).hexdigest()
    # A release does not change, but the checkout can change.
    if release != CHECKOUT and (directory / "corpus.tsv").exists() and stamp.exists() and stamp.read_text() == wanted:
        return directory
    stamp.unlink(missing_ok=True)
    print(f"Prepare the core libraries of {release}", flush=True)
    directory.mkdir(parents=True, exist_ok=True)
    shutil.copy(corpus / "global-hints.yaml", directory)
    # `prepare` always adds the core libraries, but a snapshot must have a
    # package. Thus keep only one small package.
    snapshot = (corpus / "snapshot.yaml").read_text(encoding="utf-8").splitlines(keepends=True)
    kept, section, wanted = [], None, False
    for line in snapshot:
        if line[0].isalpha():
            section = line.split(":")[0]
        elif section == "packages":
            if line.startswith("- "):
                wanted = line.startswith("- hackage: void-")
            if not wanted:
                continue
        kept.append(line)
    (directory / "snapshot.yaml").write_text("".join(kept), encoding="utf-8")
    source = source_of(release)
    run(prepare, "stackage", "prepare", "--no-flatten", "--hidden-names", corpus, "--target", "linux-amd64", "--snapshot", corpus.name, "--state", root, cwd=source, env={"AIHC_CORE_LIBS_ROOT": str(source)}, log=WORK / release / "core.log")
    stamp.write_text(wanted)
    return directory


def make_state(release, core, corpus):
    """The common corpus, but with the core libraries of the release."""
    state = WORK / release / "state" / corpus.name
    state.mkdir(parents=True, exist_ok=True)
    for name, target in (("text", corpus / "text"), ("core", core / "text")):
        link = state / name
        link.unlink(missing_ok=True)
        link.symlink_to(target)
    own = {name: lines for name, lines in blocks(core / "corpus.tsv").items() if is_core(name)}
    # The core libraries come first, because their order is different in each
    # release and no other package is below them.
    with open(state / "corpus.tsv", "w", encoding="utf-8") as index:
        for lines in own.values():
            index.writelines(line.replace("\ttext/", "\tcore/") for line in lines)
        for name, lines in blocks(corpus / "corpus.tsv").items():
            if not is_core(name):
                index.writelines(lines)
    # A failure of an earlier corpus or build must not hide a module.
    (state / "failures.tsv").unlink(missing_ok=True)
    return state


def read_events(path):
    """The results of the module groups, and the numbers of failed and skipped modules."""
    done, failed, skipped, ended = {}, 0, 0, False
    with open(path, encoding="utf-8") as file:
        for line in file:
            kind, *fields = line.rstrip("\n").split("\t")
            if kind == "package":
                # The run started this package again.
                done = {key: value for key, value in done.items() if key[0] != fields[0]}
            elif kind == "done":
                package, unit, modules, size, tokens, *costs = fields
                if len(costs) not in (len(COSTS), len(COSTS) + LATER_COSTS):
                    sys.exit(f"{path} has a different format. Change COSTS of {Path(__file__).name}.")
                done[package, unit] = (int(modules), int(size), int(tokens), [int(cost) for cost in costs])
            elif kind == "failed":
                failed += int(fields[2])
            elif kind == "skipped":
                skipped += int(fields[1])
            elif kind == "end":
                ended = True
    return done, failed, skipped, ended


def report(results):
    """Compare the module groups that all runs completed.

    `results` has a list of events files, one for each round, for each release.
    """
    runs = {release: [read_events(path) for path in paths] for release, paths in results.items()}
    everything = [done for rounds in runs.values() for done, _, _, _ in rounds]
    # The text of the core libraries is different in each release.
    common = [key for key in everything[0] if not is_core(key[0]) and all(key in done and done[key][:3] == everything[0][key][:3] for done in everything)]
    if not common:
        sys.exit("No module group passed in all releases.")
    modules, size, tokens = (sum(everything[0][key][column] for key in common) for column in range(3))
    print(f"\nCommon to all releases: {len({package for package, _ in common})} packages, {modules:,} modules, {size / 1e6:.2f} MB, {tokens:,} tokens.")
    print("The times are CPU seconds, the best round of each phase. The core libraries are not in the times.\n")
    print("| Release | parse | resolve | typecheck | (read) | (write) | parse ktoks/s | resolve ktoks/s | typecheck ktoks/s | failed | left out |")
    print("| --- |" + " ---: |" * 10)
    for release, rounds in runs.items():
        totals = [[sum(done[key][3][column] for key in common) / 1e9 for column in range(len(COSTS))] for done, _, _, _ in rounds]
        best = [min(column) for column in zip(*totals)]
        times = [best[column] for column in (PARSE, RESOLVE, TYPECHECK, TYPECHECK_READ, TYPECHECK_WRITE)]
        speeds = [f"{tokens / time / 1e3:,.0f}" if time > 0 else "-" for time in times[:3]]
        cells = [f"{time:.2f}" for time in times] + speeds + [str(max(failed for _, failed, _, _ in rounds)), str(max(skipped for _, _, skipped, _ in rounds))]
        note = "" if all(ended for _, _, _, ended in rounds) else " (time limit)"
        print(f"| {release}{note} | " + " | ".join(cells) + " |")


def main():
    parser = argparse.ArgumentParser(description="Compare the parser, name resolution, and the type checker of released versions of AIHC.")
    parser.add_argument("releases", nargs="*", metavar="RELEASE", help=f"a release ({', '.join(RELEASES)}) or '{CHECKOUT}' (default: all)")
    parser.add_argument("--phase", choices=["parse", "resolve", "typecheck"], default="typecheck", help="the last phase of the run (default: typecheck)")
    parser.add_argument("--package", action="append", metavar="NAME", help="measure NAME and the packages below it. Use the option again to add a package")
    parser.add_argument("--all-packages", action="store_true", help="measure the full snapshot")
    parser.add_argument("--rounds", type=int, default=2, metavar="N", help="measure each release N times (default: 2)")
    parser.add_argument("--timeout", type=float, default=30, metavar="MINUTES", help="the time limit of one run (default: 30)")
    parser.add_argument("--snapshot", default="lts-25", help="the snapshot of the corpus (default: lts-25)")
    options = parser.parse_args()
    releases = list(dict.fromkeys(options.releases)) or [*RELEASES, CHECKOUT]
    unknown = [release for release in releases if release != CHECKOUT and release not in RELEASES]
    if unknown:
        parser.error(f"unknown release: {', '.join(unknown)}")
    if options.rounds < 1:
        parser.error("--rounds must be 1 or more")

    corpora = Path(os.environ.get("AIHC_STACKAGE_STATE", ROOT / ".aihc-target/stackage-bench")).resolve()
    alias = corpora / f"{options.snapshot}.name"
    corpus = corpora / (alias.read_text().strip() if alias.exists() else options.snapshot)
    if not (corpus / "corpus.tsv").exists():
        sys.exit("There is no corpus. Run 'just stackage-corpus download' first.")

    WORK.mkdir(parents=True, exist_ok=True)
    for release in {*releases, CHECKOUT}:
        (WORK / release).mkdir(exist_ok=True)
    # The checkout prepares the core libraries of all releases.
    programs = {CHECKOUT: build(CHECKOUT)}
    states = {}
    for release in releases:
        if release != CHECKOUT:
            make_source(release)
            programs[release] = build(release)
        states[release] = make_state(release, make_core(release, programs[CHECKOUT], corpus), corpus)

    packages = [] if options.all_packages else options.package or DEFAULT_PACKAGES
    selection = [argument for package in packages for argument in ("--package", package)]
    results = {release: [] for release in releases}
    # The releases take turns. Thus a slow time of the machine does not
    # change the results of only one release.
    for number in range(1, options.rounds + 1):
        for release in releases:
            print(f"Measure {release}, round {number} of {options.rounds}", flush=True)
            state = states[release]
            run(programs[release], "stackage", options.phase, "--snapshot", corpus.name, "--state", state.parent, "--timeout", options.timeout, *selection, log=WORK / release / f"run-{number}.log")
            events = WORK / release / f"events-{number}.tsv"
            shutil.copy(state / "run/events.tsv", events)
            results[release].append(events)
    report(results)


if __name__ == "__main__":
    main()
