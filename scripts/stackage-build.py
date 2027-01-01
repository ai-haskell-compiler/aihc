#!/usr/bin/env python3
"""Compile each package of a Stackage snapshot with the aihc of this checkout.

The script does these steps:

1. It gets the snapshot file and the boot package versions of its GHC.
2. It builds the aihc of the working tree at -O2 with the released aihc.
   It copies the executable and core-libs/ to a directory of their own.
   Thus, a change to the working tree during a run has no effect on the run.
3. It solves the plan of each package with `aihc plan`. Each command gets one
   `--constraint` for each version and each flag of the snapshot, and one for
   each boot package of its GHC.
4. It installs the packages with `aihc install` in dependency order. Many
   packages compile at the same time. A package starts only when each
   snapshot package of its plan is in the store. Thus, no package compiles
   two times. When a dependency fails, the package is "blocked".
5. It writes a Markdown summary and puts it as a comment on a GitHub issue.

The run directory keeps the plans and the results. If you start the same run
again, the script continues from the results. The aihc store and the shared
build cache keep the compiled packages.

Run the script in the shell `nix develop .#stackage`. This shell has the
system C libraries that Stackage packages need. `just stackage` does this.
"""

from __future__ import annotations

import argparse
import concurrent.futures as cf
import datetime as dt
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import threading
import time
import urllib.request
from dataclasses import dataclass, field
from pathlib import Path

REPO = Path(__file__).resolve().parent.parent

# aihc supplies these boot packages itself, so the script does not pin them.
# Each name that starts with "ghc" is also in this group.
UNPINNED_BOOT = {"base", "template-haskell", "Win32", "rts", "integer-gmp", "system-cxx-std-lib"}

# The variables that give the C headers, the C libraries and the pkg-config
# modules of the stackage shell.
SHELL_VARIABLES = ("CPATH", "LIBRARY_PATH", "PKG_CONFIG_PATH")

# The final statuses of a package.
INSTALLED = {"ok", "nolib"}
FAILED = {"fail", "timeout"}
FINAL = INSTALLED | FAILED | {"blocked", "noplan"}

# A GitHub comment can have a maximum of 65536 characters.
COMMENT_LIMIT = 65000


# --------------------------------------------------------------------------
# Snapshot


@dataclass
class Snapshot:
    name: str
    ghc: str
    packages: dict[str, str]  # name -> version
    flags: dict[str, dict[str, bool]]
    boot: dict[str, str] = field(default_factory=dict)  # pinned boot packages


def open_url(url: str):
    # stackage.org refuses the default user agent of urllib.
    request = urllib.request.Request(url, headers={"User-Agent": "aihc-stackage-build"})
    return urllib.request.urlopen(request, timeout=60)


def fetch(url: str, path: Path) -> str:
    """Give the text at URL. Keep a copy in PATH, and use the copy if it exists."""
    if path.exists():
        return path.read_text()
    with open_url(url) as response:
        text = response.read().decode()
    path.parent.mkdir(parents=True, exist_ok=True)
    temporary = path.with_suffix(".tmp")
    temporary.write_text(text)
    temporary.replace(path)
    return text


def resolve_snapshot_name(name: str) -> str:
    """Change "nightly" or "lts" to the name of the latest snapshot."""
    if name not in ("nightly", "lts") and not re.fullmatch(r"lts-\d+", name):
        return name
    with open_url(f"https://www.stackage.org/{name}") as response:
        return response.geturl().rstrip("/").rsplit("/", 1)[-1]


def snapshot_url(name: str) -> str:
    base = "https://raw.githubusercontent.com/commercialhaskell/stackage-snapshots/master"
    if m := re.fullmatch(r"nightly-(\d{4})-(\d{2})-(\d{2})", name):
        return f"{base}/nightly/{m[1]}/{int(m[2])}/{int(m[3])}.yaml"
    if m := re.fullmatch(r"lts-(\d+)\.(\d+)", name):
        return f"{base}/lts/{m[1]}/{m[2]}.yaml"
    sys.exit(f"Unknown snapshot name: {name}. Give nightly-YYYY-MM-DD or lts-X.Y.")


def parse_snapshot(name: str, text: str) -> Snapshot:
    """Read the packages, the flags and the compiler of a snapshot file.

    The file has a simple form, so the script does not need a YAML library.
    """
    packages: dict[str, str] = {}
    flags: dict[str, dict[str, bool]] = {}
    ghc = ""
    section = ""
    flag_package = ""
    for line in text.splitlines():
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        if not line.startswith((" ", "-")):
            section = line.split(":", 1)[0]
            continue
        if section == "packages" and (m := re.match(r"- hackage: ([^@\s]+)", line)):
            pm = re.fullmatch(r"(.+)-([0-9][0-9.]*)", m[1])
            if pm:
                packages[pm[1]] = pm[2]
        elif section == "flags":
            if m := re.fullmatch(r"  (\S+):\s*", line):
                flag_package = m[1]
                flags[flag_package] = {}
            elif m := re.fullmatch(r"    (\S+):\s*(true|false)\s*", line):
                flags[flag_package][m[1]] = m[2] == "true"
        elif section == "resolver" and (m := re.fullmatch(r"\s+compiler:\s*ghc-(\S+)\s*", line)):
            ghc = m[1]
    if not packages or not ghc:
        sys.exit(f"Could not read the packages and the compiler of {name}.")
    return Snapshot(name, ghc, packages, flags)


def parse_global_hints(text: str, ghc: str) -> dict[str, str]:
    """Give the boot package versions of GHC from global-hints.yaml."""
    versions: dict[str, str] = {}
    inside = False
    for line in text.splitlines():
        if not line.startswith(" "):
            inside = line.strip() == f"ghc-{ghc}:"
            continue
        if inside and (m := re.fullmatch(r"\s+(\S+):\s*'?([0-9.]+)'?\s*", line)):
            versions[m[1]] = m[2]
    if not versions:
        sys.exit(f"global-hints.yaml has no boot packages for GHC {ghc}.")
    return versions


def load_snapshot(name: str, state: Path) -> Snapshot:
    cache = state / "snapshots"
    snapshot = parse_snapshot(name, fetch(snapshot_url(name), cache / f"{name}.yaml"))
    hints_url = "https://raw.githubusercontent.com/commercialhaskell/stackage-content/master/stack/global-hints.yaml"
    hints = parse_global_hints(fetch(hints_url, cache / f"global-hints-{name}.yaml"), snapshot.ghc)
    snapshot.boot = {
        boot: version
        for boot, version in hints.items()
        if boot not in UNPINNED_BOOT and not boot.startswith("ghc") and boot not in snapshot.packages
    }
    return snapshot


def constraint_options(snapshot: Snapshot) -> list[str]:
    options: list[str] = []
    for name, version in sorted({**snapshot.packages, **snapshot.boot}.items()):
        options += ["--constraint", f"{name} =={version}"]
    for name, settings in sorted(snapshot.flags.items()):
        for flag, on in sorted(settings.items()):
            options += ["--constraint", f"{name} {'+' if on else '-'}{flag}"]
    return options


# --------------------------------------------------------------------------
# The compiler


# The parts of the checkout that the aihc executable and its core libraries
# come from. Their hash is the identity of the compiler.
COMPILER_SOURCES = ["bin", "components", "core-libs", "tooling", "cabal.project", "aihc.lock"]


@dataclass
class Compiler:
    executable: Path
    core_libs_root: Path
    identity: str  # the value of AIHC_COMPILER_IDENTITY
    commit: str
    dirty: bool

    @property
    def short(self) -> str:
        return self.identity[:12]


def git(*arguments: str) -> str:
    return subprocess.run(["git", "-C", str(REPO), *arguments], check=True, capture_output=True, text=True).stdout


def tree_files(*paths: str) -> list[str]:
    """The files of the working tree under PATHS that git does not ignore."""
    files = [f for f in git("ls-files", "-z", "-co", "--exclude-standard", "--", *paths).split("\0") if f]
    return sorted(f for f in set(files) if (REPO / f).is_file())


def prepare_compiler(args: argparse.Namespace, state: Path, display: Display) -> Compiler:
    """Build the aihc of the working tree at -O2, and copy it with its core libraries.

    aihc gives each store package a key that includes the identity of the
    compiler. By default, the identity is the hash of the executable. Two
    links of the same sources can give different bytes, so the script sets
    the identity to the hash of the sources. Then a new link of the same
    sources uses the packages that are in the store.
    """
    digest = hashlib.sha256()
    if args.compiler:
        executable = Path(args.compiler).resolve()
        digest.update(executable.read_bytes())
    else:
        version = subprocess.run([args.released_aihc, "--version"], capture_output=True, text=True).stdout
        digest.update(b"-O2\0" + version.encode())
        for f in tree_files(*COMPILER_SOURCES):
            digest.update(f.encode() + b"\0" + hashlib.sha256((REPO / f).read_bytes()).digest())
    identity = digest.hexdigest()
    directory = state / "compilers" / identity[:12]

    if args.compiler:
        pass
    elif (directory / "complete").exists():
        executable = directory / "bin" / "aihc"
    else:
        build = state / "build"
        log = state / "compiler-build.log"
        command = [args.released_aihc, "build", "aihc:exe:aihc", "--locked", "-O2", "-w", "-o", str(build)]
        display.event(f"Building the aihc of this checkout at -O2 (log: {log})")
        with log.open("w") as out:
            status = subprocess.run(command, cwd=REPO, stdout=out, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL).returncode
        if status != 0:
            sys.stderr.write("".join(log.read_text().splitlines(True)[-20:]))
            sys.exit(f"The build of aihc failed. See {log}.")
        executable = build / "aihc"

    if not (directory / "complete").exists():
        shutil.rmtree(directory, ignore_errors=True)
        (directory / "bin").mkdir(parents=True)
        shutil.copy2(executable, directory / "bin" / "aihc")
        for f in tree_files("core-libs"):
            (directory / f).parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(REPO / f, directory / f)
        (directory / "complete").touch()

    commit = git("rev-parse", "HEAD").strip()
    dirty = bool(git("status", "--porcelain", "--untracked-files=no", "--", "bin", "components", "core-libs", "tooling").strip())
    if args.compiler:
        commit, dirty = "unknown", False
    return Compiler(directory / "bin" / "aihc", directory, identity, commit, dirty)


# --------------------------------------------------------------------------
# Commands


class Children:
    """The process groups of the running commands. An interrupt stops them."""

    def __init__(self) -> None:
        self.lock = threading.Lock()
        self.groups: set[int] = set()
        self.stopping = False

    def run(self, command: list[str], log: Path, timeout: float, stdout: Path | None = None, **kwargs) -> tuple[int | None, float]:
        """Run COMMAND with its output in LOG. Give the exit code (None on a timeout) and the time.

        With STDOUT, the standard output goes to that file, and only the
        standard error goes to LOG.
        """
        start = time.monotonic()
        with log.open("w") as out, (stdout or Path(os.devnull)).open("w") as standard_output:
            with self.lock:
                if self.stopping:
                    raise KeyboardInterrupt
                process = subprocess.Popen(
                    command,
                    stdout=standard_output if stdout else out,
                    stderr=out if stdout else subprocess.STDOUT,
                    stdin=subprocess.DEVNULL,
                    start_new_session=True,
                    **kwargs,
                )
                self.groups.add(process.pid)
            try:
                code: int | None = process.wait(timeout=timeout)
            except subprocess.TimeoutExpired:
                kill_group(process)
                code = None
            finally:
                with self.lock:
                    self.groups.discard(process.pid)
        return code, time.monotonic() - start

    def stop_all(self) -> None:
        with self.lock:
            self.stopping = True
            groups = list(self.groups)
        for group in groups:
            try:
                os.killpg(group, signal.SIGTERM)
            except ProcessLookupError:
                pass


def kill_group(process: subprocess.Popen) -> None:
    for sig in (signal.SIGTERM, signal.SIGKILL):
        try:
            os.killpg(process.pid, sig)
        except ProcessLookupError:
            return
        try:
            process.wait(timeout=10)
            return
        except subprocess.TimeoutExpired:
            continue


def failure_reason(log: Path) -> str:
    """Give one short line that tells why a command failed.

    The line is the first error line of the log, or the first "aihc:" line,
    or the last line of the log. When nothing follows "error:", the line
    after it is added.
    """
    lines = log.read_text(errors="replace").splitlines()
    reason = ""
    for i, line in enumerate(lines):
        if re.search(r"[Ee]rror:", line):
            reason = line.strip()
            rest = re.sub(r"^.*[Ee]rror:", "", reason).strip()
            if not rest or re.fullmatch(r"\[[^]]*\]", rest):
                following = next((l.strip() for l in lines[i + 1 :] if l.strip()), "")
                reason = f"{reason} {following}".strip()
            break
    if not reason:
        index = next((i for i, l in enumerate(lines) if l.startswith("aihc: ")), None)
        if index is not None:
            reason = re.sub(r"^user error \(", "", lines[index][len("aihc: ") :])
            # A message that ends with a colon continues on the next line.
            if reason.endswith(":") and index + 1 < len(lines):
                reason = f"{reason} {lines[index + 1].strip()}"
    if not reason:
        reason = next((l.strip() for l in reversed(lines) if l.strip()), "-")
    reason = reason.replace(str(Path.home()), "~").replace("\t", " ")
    return reason[:200]


# --------------------------------------------------------------------------
# The run


@dataclass
class Plan:
    ok: bool
    closure: dict[str, list[str]]  # name -> [version, source] of each package of the plan
    error: str = ""


class Run:
    def __init__(self, args: argparse.Namespace, snapshot: Snapshot, compiler: Compiler, directory: Path, display: Display):
        self.args = args
        self.snapshot = snapshot
        self.compiler = compiler
        self.directory = directory
        self.display = display
        self.children = Children()
        self.constraints = constraint_options(snapshot)
        self.versions = {**snapshot.packages, **snapshot.boot}
        self.environment = {**os.environ, "AIHC_CORE_LIBS_ROOT": str(compiler.core_libs_root)}
        if not args.compiler:
            self.environment["AIHC_COMPILER_IDENTITY"] = compiler.identity
        self.work = directory / "work"
        for sub in ("plans", "logs", "work"):
            (directory / sub).mkdir(parents=True, exist_ok=True)

        self.status: dict[str, str] = {}
        self.plans: dict[str, Plan] = {}
        self.results: dict[str, dict] = {}  # the final results of the earlier sessions and of this one
        self.dependents: dict[str, int] = {}
        self.extras_built: set[str] = set()  # packages outside the node set that are in the store
        self.claims: dict[str, str] = {}  # extra package -> the package that builds it now
        self.started = time.monotonic()
        self.finished_here = 0
        self.interrupted = False

        results = directory / "results.jsonl"
        if results.exists():
            for line in results.read_text().splitlines():
                record = json.loads(line)
                self.results[record["name"]] = record
        if args.retry_failed:
            self.results = {n: r for n, r in self.results.items() if r["status"] not in FAILED}
        self.results_file = results.open("a")

    def package(self, name: str) -> str:
        return f"{name}-{self.versions[name]}"

    # ---- jobs that run on the pool threads

    def plan_job(self, name: str) -> Plan:
        cache = self.directory / "plans" / f"{self.package(name)}.json"
        if cache.exists() and not self.args.replan:
            data = json.loads(cache.read_text())
            return Plan(data["ok"], data["closure"], data["error"])
        log = self.directory / "logs" / f"{self.package(name)}.plan.log"
        out = self.directory / "logs" / f"{self.package(name)}.plan.out"
        command = [
            str(self.compiler.executable), "plan", self.package(name), "--ignore-project",
            "--unsafe-allow-known-bad-libraries", *self.constraints,
        ]  # fmt: skip
        # The plan goes to the standard output and the progress goes to the
        # standard error, so they go to two files.
        code, _ = self.children.run(command, log, 900, stdout=out, cwd=self.work, env=self.environment)
        if self.children.stopping:
            raise KeyboardInterrupt
        closure: dict[str, list[str]] = {}
        for line in out.read_text().splitlines():
            fields = line.split("\t")
            if len(fields) == 4:
                closure[fields[0]] = [fields[1], fields[2]]
        if code == 0 and name in closure:
            plan = Plan(True, closure)
        elif code is None:
            plan = Plan(False, {}, "the plan timed out after 900 s")
        else:
            combined = self.directory / "logs" / f"{self.package(name)}.plan.all"
            combined.write_text(log.read_text(errors="replace") + out.read_text(errors="replace"))
            plan = Plan(False, {}, failure_reason(combined))
        cache.write_text(json.dumps({"ok": plan.ok, "closure": plan.closure, "error": plan.error}))
        return plan

    def build_job(self, name: str) -> dict:
        package = self.package(name)
        log = self.directory / "logs" / f"{package}.log"
        command = [
            str(self.compiler.executable), "install", package, "--ignore-project", "-w",
            "--unsafe-allow-known-bad-libraries", "-O", self.args.level, *self.constraints,
        ]  # fmt: skip
        if self.args.level == "0":
            # By default, the dependencies of a package at level 0 have the
            # level 1. Each package is also installed on its own, thus it
            # would compile two times.
            command += ["--dependency-optimization", "0"]
        if self.args.store:
            command += ["--store", self.args.store]
        code, seconds = self.children.run(command, log, self.args.timeout, cwd=self.work, env=self.environment)
        if self.children.stopping:
            raise KeyboardInterrupt
        text = log.read_text(errors="replace")
        if code == 0:
            nolib = re.search(rf"^build\s+{re.escape(package)} \(no modules\)", text, re.M)
            return {"status": "nolib" if nolib else "ok", "seconds": round(seconds)}
        if code is None:
            built = re.findall(r"^built\s+(\S+)", text, re.M)
            reason = f"timeout after {self.args.timeout} s (last finished: {built[-1] if built else 'none'})"
            return {"status": "timeout", "reason": reason, "seconds": round(seconds)}
        return {"status": "fail", "reason": failure_reason(log), "seconds": round(seconds)}

    # ---- the scheduler

    def node_deps(self, name: str) -> list[str]:
        return [d for d in self.plans[name].closure if d != name and d in self.status]

    def extras(self, name: str) -> list[str]:
        """The packages of the plan that have no build of their own: the core libraries,
        the packages outside the snapshot, and the packages without a plan."""
        return [
            d
            for d, (_, source) in self.plans[name].closure.items()
            if d != name and (d not in self.status or self.status[d] == "noplan") and d not in self.extras_built
        ]

    def record(self, name: str, result: dict) -> None:
        result = {"name": name, "version": self.versions[name], **result, "time": dt.datetime.now(dt.UTC).isoformat()}
        self.results[name] = result
        self.results_file.write(json.dumps(result) + "\n")
        self.results_file.flush()

    def schedule(self, builds: dict[cf.Future, str], pool: cf.Executor) -> bool:
        """Start the packages that are ready. Mark the blocked packages. Give True on a change."""
        changed = True
        any_change = False
        while changed:
            changed = False
            ready = [n for n, s in self.status.items() if s == "planned"]
            ready.sort(key=lambda n: -self.dependents.get(n, 0))
            for name in ready:
                deps = self.node_deps(name)
                if any(self.status[d] in FAILED or self.status[d] == "blocked" for d in deps):
                    self.status[name] = "blocked"
                    changed = any_change = True
                    continue
                if any(self.status[d] not in INSTALLED and self.status[d] != "noplan" for d in deps):
                    continue
                if len(builds) >= self.args.jobs:
                    continue
                extras = self.extras(name)
                if any(x in self.claims for x in extras):
                    continue
                for x in extras:
                    self.claims[x] = name
                self.status[name] = "running"
                builds[pool.submit(self.build_job, name)] = name
                any_change = True
        return any_change

    def break_cycle(self, builds: dict[cf.Future, str], pool: cf.Executor) -> None:
        """Start one package that waits for a package that waits for it.

        A plan includes the dependencies of the executables, so two plans can
        name each other. Then neither package can start first.
        """
        waiting = [n for n, s in self.status.items() if s == "planned"]
        if not waiting:
            return
        name = min(waiting, key=lambda n: sum(self.status[d] == "planned" for d in self.node_deps(n)))
        self.status[name] = "running"
        builds[pool.submit(self.build_job, name)] = name

    def counts(self) -> dict[str, int]:
        counts: dict[str, int] = {}
        for s in self.status.values():
            counts[s] = counts.get(s, 0) + 1
        return counts

    def status_line(self) -> str:
        c = self.counts()
        total = len(self.status)
        planned = total - c.get("unplanned", 0) - c.get("planning", 0)
        final = sum(c.get(s, 0) for s in FINAL)
        left = total - final
        elapsed = time.monotonic() - self.started
        parts = [
            f"{fmt_duration(elapsed)}",
            f"plan {planned}/{total}",
            f"ok {c.get('ok', 0) + c.get('nolib', 0)}  fail {c.get('fail', 0)}  timeout {c.get('timeout', 0)}  "
            f"blocked {c.get('blocked', 0)}  no plan {c.get('noplan', 0)}",
            f"running {c.get('running', 0)}  left {left}",
        ]
        if self.finished_here >= 20 and left:
            parts.append(f"~{fmt_duration(elapsed / self.finished_here * left)} to go")
        return " | ".join(parts)

    def execute(self, names: list[str]) -> None:
        for name in names:
            self.status[name] = "unplanned"
        plan_pool = cf.ThreadPoolExecutor(self.args.plan_jobs)
        build_pool = cf.ThreadPoolExecutor(self.args.jobs)
        plans: dict[cf.Future, str] = {}
        builds: dict[cf.Future, str] = {}
        try:
            while True:
                for name in [n for n, s in self.status.items() if s == "unplanned"]:
                    # The first plan asks Hackage for each package of the
                    # constraints. It runs alone, so that the other plans
                    # find the answers in the cache of aihc.
                    if len(plans) >= (self.args.plan_jobs * 2 if self.plans else 1):
                        break
                    self.status[name] = "planning"
                    plans[plan_pool.submit(self.plan_job, name)] = name
                self.schedule(builds, build_pool)
                if not plans and not builds:
                    if all(s in FINAL for s in self.status.values()):
                        break
                    self.break_cycle(builds, build_pool)
                self.display.status(self.status_line())
                done, _ = cf.wait([*plans, *builds], timeout=1, return_when=cf.FIRST_COMPLETED)
                for future in done:
                    if future in plans:
                        self.finish_plan(plans.pop(future), future.result())
                    else:
                        self.finish_build(builds.pop(future), future.result())
        except KeyboardInterrupt:
            self.interrupted = True
            self.children.stop_all()
            self.display.event("Interrupted. The script stopped the running commands.")
        finally:
            plan_pool.shutdown(wait=True, cancel_futures=True)
            build_pool.shutdown(wait=True, cancel_futures=True)
            self.display.status(self.status_line())
            self.display.done()

    def finish_plan(self, name: str, plan: Plan) -> None:
        self.plans[name] = plan
        if not plan.ok:
            self.status[name] = "noplan"
            self.display.verbose(f"NO PLAN  {self.package(name)}: {plan.error}")
            return
        for dep in plan.closure:
            if dep != name and dep in self.versions:
                self.dependents[dep] = self.dependents.get(dep, 0) + 1
                if dep not in self.status:  # with --packages, add the dependencies to the run
                    self.status[dep] = "unplanned"
        previous = self.results.get(name)
        self.status[name] = previous["status"] if previous else "planned"

    def finish_build(self, name: str, result: dict) -> None:
        self.status[name] = result["status"]
        self.finished_here += 1
        self.record(name, result)
        # An extra package is in the store when the build installed it, or
        # when the log does not name it (the store had it before). A failed
        # build can install some of its extra packages.
        log = (self.directory / "logs" / f"{self.package(name)}.log").read_text(errors="replace")
        mine = [x for x, owner in self.claims.items() if owner == name]
        for x in mine:
            del self.claims[x]
            package = f"{x}-{self.plans[name].closure[x][0]}"
            if (
                result["status"] in INSTALLED
                or re.search(rf"^built\s+{re.escape(package)}\b", log, re.M)
                or package not in log
            ):
                self.extras_built.add(x)
        line = f"{result['status'].upper():8} {self.package(name)} ({fmt_duration(result['seconds'])})"
        if result["status"] in FAILED:
            self.display.event(f"{line}: {result['reason']}")
        else:
            self.display.verbose(line)


def fmt_duration(seconds: float) -> str:
    seconds = int(seconds)
    if seconds < 3600:
        return f"{seconds // 60}:{seconds % 60:02d}"
    return f"{seconds // 3600}h{seconds % 3600 // 60:02d}m"


# --------------------------------------------------------------------------
# The terminal


class Display:
    """One status line at the bottom, and one line above it for each failure."""

    def __init__(self, verbose: bool) -> None:
        self.tty = sys.stdout.isatty()
        self.verbose_events = verbose
        self.last = ""
        self.last_print = 0.0

    def width(self) -> int:
        return shutil.get_terminal_size((120, 20)).columns - 1

    def status(self, text: str) -> None:
        self.last = text
        if self.tty:
            sys.stdout.write("\r\x1b[2K" + text[: self.width()])
            sys.stdout.flush()
        elif time.monotonic() - self.last_print >= 60:
            print(text, flush=True)
            self.last_print = time.monotonic()

    def event(self, text: str) -> None:
        if self.tty:
            sys.stdout.write("\r\x1b[2K" + text[: self.width()] + "\n" + self.last[: self.width()])
            sys.stdout.flush()
        else:
            print(text, flush=True)

    def verbose(self, text: str) -> None:
        if self.verbose_events:
            self.event(text)

    def done(self) -> None:
        if self.tty:
            sys.stdout.write("\r\x1b[2K" + self.last + "\n")
            sys.stdout.flush()
        else:
            print(self.last, flush=True)


# --------------------------------------------------------------------------
# The summary


def md_code(text: str) -> str:
    text = text.replace("|", "\\|").replace("`", "'")
    return f"`{text}`"


def previous_results(state: Path, current: Path) -> tuple[str, dict[str, dict]] | None:
    """The results of the latest complete run that is not this run."""
    candidates = []
    for meta in state.glob("runs/*/*/meta.json"):
        if meta.parent == current:
            continue
        data = json.loads(meta.read_text())
        if data.get("complete"):
            candidates.append((data.get("finished", ""), meta.parent, data))
    if not candidates:
        return None
    _, directory, data = max(candidates, key=lambda c: c[0])
    results: dict[str, dict] = {}
    for line in (directory / "results.jsonl").read_text().splitlines():
        record = json.loads(line)
        results[record["name"]] = record
    for plan_file in (directory / "plans").glob("*.json"):
        if not json.loads(plan_file.read_text())["ok"]:
            name = re.fullmatch(r"(.+)-[0-9][0-9.]*", plan_file.stem)[1]
            results.setdefault(name, {"status": "noplan"})
    label = f"{data['snapshot']}, aihc {data['commit'][:9]}{' with local changes' if data.get('dirty') else ''}"
    return label, results


def summary(run: Run, state: Path, row_limit: int) -> str:
    snapshot, compiler, status = run.snapshot, run.compiler, run.status
    c = run.counts()
    names = sorted(status, key=str.lower)
    in_snapshot = sum(1 for n in status if n in snapshot.packages)
    failed = [n for n in names if status[n] in FAILED]
    blocked = [n for n in names if status[n] == "blocked"]

    # The failed packages in the plan of each blocked package.
    blocked_by: dict[str, int] = {n: 0 for n in failed}
    for n in blocked:
        for d in run.plans[n].closure:
            if d in blocked_by:
                blocked_by[d] += 1

    # The packages that plans use and that are not in the snapshot.
    outside: dict[str, set[str]] = {}
    users: dict[str, int] = {}
    for n, plan in run.plans.items():
        for d, (version, source) in plan.closure.items():
            if d not in run.versions and source != "core":
                outside.setdefault(d, set()).add(version)
                users[d] = users.get(d, 0) + 1

    commit = compiler.commit[:9] + (" with local changes" if compiler.dirty else "")
    lines = [
        f"## Stackage run: `{snapshot.name}`",
        "",
        "### Method",
        "",
        f"- Snapshot: `{snapshot.name}` (GHC {snapshot.ghc}). It has {len(snapshot.packages)} packages.",
        f"- Compiler: aihc at commit {commit}, compiled with `-O2`. Compiler identity: `{compiler.short}`.",
        f"- For each package, the script runs `aihc install NAME-VERSION --ignore-project -w "
        f"--unsafe-allow-known-bad-libraries -O {run.args.level}`.",
        f"- The script gives each version and each flag of the snapshot as a `--constraint` option. "
        f"It also pins {len(snapshot.boot)} boot packages to the versions of GHC {snapshot.ghc}.",
        "- A package starts only after each snapshot package of its plan is installed. "
        "If a dependency fails, the script does not compile the package. The package is then \"blocked\".",
        f"- Jobs: {run.args.jobs}. Time limit: {run.args.timeout} s for each package.",
    ]
    if run.interrupted:
        lines.append("- The run did not finish. The numbers are not complete.")
    lines += [
        "",
        "### Status",
        "",
        "| Result | Packages |",
        "| --- | ---: |",
        f"| Installed | {c.get('ok', 0)} |",
        f"| Installed, no library | {c.get('nolib', 0)} |",
        f"| Failed | {c.get('fail', 0)} |",
        f"| Timeout | {c.get('timeout', 0)} |",
        f"| Blocked by a failed dependency | {c.get('blocked', 0)} |",
        f"| No plan | {c.get('noplan', 0)} |",
    ]
    not_done = len(status) - sum(c.get(s, 0) for s in FINAL)
    if not_done:
        lines.append(f"| Not done | {not_done} |")
    lines += [f"| Total | {len(status)} |", ""]
    if len(status) != in_snapshot:
        lines += [f"The total includes {len(status) - in_snapshot} boot packages.", ""]

    previous = previous_results(state, run.directory)
    if previous:
        label, old = previous
        now_ok = [n for n in names if status[n] in INSTALLED and n in old and old[n]["status"] not in INSTALLED]
        now_bad = [n for n in names if status[n] in FAILED | {"blocked", "noplan"} and n in old and old[n]["status"] in INSTALLED]
        lines += ["### Changes from the previous run", "", f"The previous run is {label}.", ""]
        lines.append(f"- Packages that now install: {len(now_ok)}")
        lines.append(f"- Packages that installed before and now do not install: {len(now_bad)}")
        if now_bad:
            lines += ["", "| Package | Result | First error |", "| --- | --- | --- |"]
            for n in now_bad[:row_limit]:
                reason = run.results.get(n, {}).get("reason") or run.plans[n].error or "-"
                lines.append(f"| `{run.package(n)}` | {status[n]} | {md_code(reason)} |")
        if now_ok:
            lines += ["", "<details><summary>Packages that now install</summary>", ""]
            lines.append(", ".join(f"`{run.package(n)}`" for n in now_ok[: row_limit * 4]))
            lines += ["", "</details>"]
        lines.append("")

    failed.sort(key=lambda n: (-blocked_by[n], n.lower()))
    lines += [
        "### Packages that fail",
        "",
        "The number of blocked packages is the number of packages that have this package in their plan.",
        "",
        "| Package | Blocked packages | Result | First error |",
        "| --- | ---: | --- | --- |",
    ]
    for n in failed[:row_limit]:
        lines.append(f"| `{run.package(n)}` | {blocked_by[n]} | {status[n]} | {md_code(run.results[n].get('reason', '-'))} |")
    if not failed:
        lines = lines[:-6] + ["### Packages that fail", "", "No package fails."]
    if len(failed) > row_limit:
        lines.append(f"\nThe table shows {row_limit} of {len(failed)} packages.")
    lines.append("")

    noplan = [n for n in names if status[n] == "noplan"]
    if noplan:
        lines += [
            "<details><summary>Packages without a plan</summary>",
            "",
            "| Package | Error |",
            "| --- | --- |",
        ]
        for n in noplan[:row_limit]:
            lines.append(f"| `{run.package(n)}` | {md_code(run.plans[n].error)} |")
        if len(noplan) > row_limit:
            lines.append(f"\nThe table shows {row_limit} of {len(noplan)} packages.")
        lines += ["", "</details>", ""]

    if outside:
        lines += [
            "<details><summary>Packages in the plans that are not in the snapshot</summary>",
            "",
            "These packages are not core libraries of aihc. The count is the number of plans that use the package.",
            "",
        ]
        for d in sorted(outside, key=lambda d: -users[d])[:row_limit]:
            lines.append(f"- `{d}` {', '.join(sorted(outside[d]))} ({users[d]})")
        lines += ["", "</details>", ""]
    return "\n".join(lines)


def write_summary(run: Run, state: Path) -> Path:
    for limit in (1000, 400, 200, 100, 50, 20):
        text = summary(run, state, limit)
        if len(text) <= COMMENT_LIMIT:
            break
    path = run.directory / "summary.md"
    path.write_text(text)
    (run.directory / "summary-full.md").write_text(summary(run, state, 1_000_000))
    return path


# --------------------------------------------------------------------------
# Main


def main() -> None:
    cpus = os.cpu_count() or 2
    parser = argparse.ArgumentParser(
        description="Compile each package of a Stackage snapshot with the aihc of this checkout.",
    )
    parser.add_argument("--snapshot", default="lts-25", help="nightly, lts, lts-X, nightly-YYYY-MM-DD or lts-X.Y (default: %(default)s, the latest LTS 25 snapshot)")
    parser.add_argument("-j", "--jobs", type=int, default=max(1, cpus // 2), help="packages that compile at the same time (default: %(default)s)")
    parser.add_argument("--plan-jobs", type=int, default=8, help="plans that the script solves at the same time (default: %(default)s)")
    parser.add_argument("-O", dest="level", default="1", choices=["0", "1", "2", "s"], help="optimization level of the packages (default: %(default)s)")
    parser.add_argument("--timeout", type=int, default=900, help="time limit in seconds for each package (default: %(default)s)")
    parser.add_argument("--store", help="the aihc store (default: the default store of aihc)")
    parser.add_argument("--state-dir", default=str(REPO / ".aihc-target" / "stackage"), help="the directory of the runs (default: %(default)s)")
    parser.add_argument("--compiler", help="use this aihc executable, and do not build the aihc of this checkout")
    parser.add_argument("--released-aihc", default=os.environ.get("AIHC", "aihc"), help="the aihc that builds the aihc of this checkout (default: $AIHC or aihc)")
    parser.add_argument("--packages", nargs="+", metavar="NAME", help="compile only these packages and their dependencies")
    parser.add_argument("--retry-failed", action="store_true", help="compile again the packages that failed or timed out in this run")
    parser.add_argument("--replan", action="store_true", help="solve the plans again, and do not use the plans of this run")
    parser.add_argument("--issue", type=int, default=4305, help="the GitHub issue of the summary (default: %(default)s)")
    post = parser.add_mutually_exclusive_group()
    post.add_argument("--post", action="store_true", help="post the summary also after --packages or an interrupt")
    post.add_argument("--no-post", action="store_true", help="do not post the summary")
    parser.add_argument("-v", "--verbose", action="store_true", help="show a line for each package, not only for each failure")
    args = parser.parse_args()
    # Outside the shell, many packages fail only because a C header or a C
    # library is missing. Thus, the results then do not show compiler defects.
    if os.environ.get("AIHC_STACKAGE_SHELL") != "1":
        sys.exit("Run the script in the shell `nix develop .#stackage`. `just stackage` does this.")

    display = Display(args.verbose)
    state = Path(args.state_dir).resolve()
    state.mkdir(parents=True, exist_ok=True)

    name = resolve_snapshot_name(args.snapshot)
    snapshot = load_snapshot(name, state)
    compiler = prepare_compiler(args, state, display)
    # The C libraries of the shell decide the result of many packages. Thus,
    # a run with a different shell gets its own directory, and it does not
    # continue from the results of the old shell.
    shell = hashlib.sha256("\0".join(os.environ.get(v, "") for v in SHELL_VARIABLES).encode()).hexdigest()[:8]
    directory = state / "runs" / name / f"{compiler.short}-O{args.level}-{shell}"
    run = Run(args, snapshot, compiler, directory, display)

    if args.packages:
        unknown = [p for p in args.packages if p not in run.versions]
        if unknown:
            sys.exit(f"Not in {name}: {', '.join(unknown)}")
        names = args.packages
    else:
        names = sorted(run.versions)

    display.event(
        f"{name}: {len(snapshot.packages)} packages and {len(snapshot.boot)} boot packages. "
        f"Compiler {compiler.short} ({compiler.commit[:9]}{', dirty' if compiler.dirty else ''}). "
        f"Jobs {args.jobs}. Run directory: {directory}"
    )
    started = dt.datetime.now(dt.UTC).isoformat()
    run.execute(names)

    complete = not run.interrupted and all(s in FINAL for s in run.status.values())
    meta = {
        "snapshot": name,
        "commit": compiler.commit,
        "dirty": compiler.dirty,
        "identity": compiler.identity,
        "level": args.level,
        "complete": complete and not args.packages,
        "started": started,
        "finished": dt.datetime.now(dt.UTC).isoformat(),
    }
    path = write_summary(run, state)
    (directory / "meta.json").write_text(json.dumps(meta, indent=2))
    print(f"Summary: {path}")

    should_post = not args.no_post and (args.post or (complete and not args.packages))
    if should_post:
        subprocess.run(["gh", "issue", "comment", str(args.issue), "--body-file", str(path)], cwd=REPO, check=True)
    elif not args.no_post:
        print("The script did not post the summary, because the run is not a complete run. Give --post to post it.")


if __name__ == "__main__":
    main()
