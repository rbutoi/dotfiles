#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# ///
"""Benchmark Emacs startup and restart time, and compare before/after a change.

    emacs_bench.py run                    # 10 timed starts (+1 discarded warmup)
    emacs_bench.py run --restart          # also time a real `restart-emacs`
    emacs_bench.py run --label baseline   # save as ~/.cache/emacs-bench/baseline.json
    emacs_bench.py profile                # where the time goes: files, hooks, packages,
                                          # subprocesses, elpaca's evals
    emacs_bench.py profile --functions elpaca   # ... and time every elpaca* function
    emacs_bench.py profile --restart      # ... and what shutdown does
    emacs_bench.py compare baseline after # per-metric diff, flagged if outside noise
    emacs_bench.py ab <worktree>/.config/emacs   # this config vs another, interleaved run by run
    emacs_bench.py list

To judge a change, put it in a worktree and `ab <worktree>/.config/emacs`:
interleaving the two configs run by run is what survives a busy machine
(back-to-back `run`s came out 137 ms apart on noise alone).  `run --label` and
`compare` are for a baseline kept over time.  Prefer a standard setting or
use-package keyword for the fix; what no option covers goes in
.config/emacs/lisp/init-perf.el, with the numbers.

What it measures
----------------
"startup" is Emacs's own start (`before-init-time`) to *idle*: every package
built, activated and hooked up (`elpaca-after-init-hook` done), the startup
hooks run, and the command loop reached. `emacs-init-time` (and the old
`use-package-verbose` message in init-emacs.el) stop at `after-init-hook`,
which is before elpaca has done most of its work, so they read a fraction of
what you wait for. It is split into early-init, init.el, elpaca, and the
startup hooks. "restart" is the time from calling `restart-emacs` to the new
process being idle, split into shutdown hooks, relaunch gap, and startup.

How it works
------------
It spawns a *new* GUI Emacs per run, with `EMACS_STARTUP_PROBE` pointing at a
byte-compiled copy of `.config/emacs/lisp/startup-probe.el`; early-init.el loads
that file only when the variable is set. The probe records timestamps, writes a
JSON file, and exits the process. Read its header for what it does to stay out
of the way.

Safety with a live Emacs: the script never touches an Emacs it did not start.
It launches with `open -n` (a new instance, never routed to a running one; the
default) or by exec'ing the binary directly, never `emacsclient`. The pids it
kills are read from files its own probe wrote, and any pid that was already
running when the script started is refused outright. The instances get their own
server socket, and exit with `kill-emacs-hook` emptied so state files (savehist,
recentf, frame geometry, treemacs) are not rewritten from a throwaway session.
The one exception is `--restart`, which has to run the real shutdown hooks;
the state files are snapshotted before and restored after.

Choices worth knowing
---------------------
- `--launch open` (default) uses `open -g -n`, which does not steal focus or
  raise a window over what you are doing, at the price of Launch Services
  overhead in the *wall* time. The headline numbers are measured inside Emacs
  from `before-init-time`, so they are unaffected; `launch` is reported
  separately. `--launch exec` measures the wall time from spawn exactly, but
  the window takes focus on every run. The environment is passed through either
  way, so PATH and friends match a shell launch.
- Run on an idle machine, with the live Emacs idle: it is not stopped, and an
  async native-compile or a busy daemon will show as noise. The `compare`
  verdict uses a Welch t-statistic so a difference inside the noise says so.
- The first start after a config change is slow (eln cache, disk cache); the
  warmup run absorbs that. `profile` adds advice to `load`, the startup hooks
  and (with --functions) every matching function, so its totals are inflated;
  use it to rank things, not to time them. That is also why only `run` and `ab`
  save results, and why profiling lives in `profile` alone.
- A --restart run waits for 3 idle seconds before restarting, past the
  config's `:defer` timers, so the shutdown measured is that of a session with
  everything loaded, not one cut short at the first idle.
- A file added to .config/emacs but not yet linked into ~ (`dotup`) is
  invisible to the instances, and if early-init.el requires it the config does
  not load at all, so the script refuses to start until it is linked.
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import math
import os
import re
import shutil
import signal
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PROBE = REPO / ".config/emacs/lisp/startup-probe.el"
RESULTS_DIR = Path.home() / ".cache" / "emacs-bench"
DEFAULT_APP = Path("/Applications/Emacs.app")
EMACS_DIR = Path.home() / ".config" / "emacs"
# dotfiler's CLI (AGENTS.md); not looked up on PATH, where `dot` may be Graphviz's
DOT = Path.home() / "dev/dotfiler/bin/dot"
# The one server socket the probe's `server-name` creates.
SOCKET = Path(os.environ.get("TMPDIR", "/tmp")) / f"emacs{os.getuid()}" / "emacs-bench"
# Files the real shutdown hooks rewrite; snapshotted around --restart runs.
STATE_GLOBS = ["var/*.el", "var/treemacs/**/*"]


def running_emacs() -> set[int]:
    """pids of every Emacs already running. These are never signalled."""
    out = subprocess.run(["ps", "-axo", "pid=,command="], capture_output=True, text=True).stdout
    return {int(pid) for pid, _, cmd in (line.strip().partition(" ") for line in out.splitlines())
            if "Emacs.app/Contents/MacOS/" in cmd}


def alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    return True


def stop(pid: int, protected: set[int]) -> None:
    """End a pid *we* started; refuse one that was running before us.

    SIGKILL, not SIGTERM: Emacs answers SIGTERM by running `kill-emacs-hook`,
    which would rewrite savehist/recentf/etc. from a throwaway session, and in
    an instance stopped early in startup aborted Emacs inside
    `elpaca--delete-stderr-file` (a crash report for nothing)."""
    if pid in protected:
        return
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        return
    end = time.time() + 3
    while time.time() < end and alive(pid):
        time.sleep(0.05)


def unlinked_config_files() -> list[str]:
    """Files dotfiler would still link into ~/.config/emacs: added to the repo,
    not yet `dotup`ed.  Asked of dot itself (a dry run, ~0.4 s) rather than
    worked out from `git ls-files`: dotfiler never links some files on purpose
    (readme.* among its defaults, plus .dotignore), and a check that expects
    them fails every run once the repo has one (.config/emacs/README.md did)."""
    if not DOT.exists():
        return []
    r = subprocess.run([str(DOT), "update", "--skip-pull", "--dry"], capture_output=True, text=True)
    out = re.sub(r"\x1b\[[0-9;]*m", "", r.stdout + r.stderr)  # dot logs to stderr, in colour
    return [m.group(1).removeprefix(str(Path.home()) + "/")
            for m in re.finditer(r"from\s+(\S+) to \S+ will be created", out)
            if m.group(1).startswith(f"{EMACS_DIR}/")]


def snapshot_state(emacs_dir: Path) -> dict[Path, bytes]:
    return {p: p.read_bytes() for g in STATE_GLOBS for p in emacs_dir.glob(g) if p.is_file()}


def restore_state(snap: dict[Path, bytes]) -> int:
    changed = [p for p, data in snap.items() if not p.exists() or p.read_bytes() != data]
    for p in changed:
        p.write_bytes(snap[p])
    return len(changed)


def read_json(path: Path) -> dict | None:
    try:
        return json.loads(path.read_text())
    except (FileNotFoundError, json.JSONDecodeError):
        return None


def read_float(path: Path) -> float | None:
    try:
        return float(path.read_text())
    except (FileNotFoundError, ValueError):
        return None


class Runner:
    def __init__(self, args: argparse.Namespace, profile: bool, init_dir: str | None,
                 like: Runner | None = None):
        """One config to start.  LIKE shares another runner's compiled probe and
        its list of Emacs processes to leave alone (`ab` builds two)."""
        self.init_dir = Path(init_dir).expanduser().resolve() if init_dir else None
        # The instances load ~/.config/emacs, so a file not linked there yet is
        # invisible to them; not a concern for another --init-dir.
        if not self.init_dir and (missing := unlinked_config_files()):
            sys.exit("emacs_bench: not linked into ~ yet, run `dotup` first:\n  " + "\n  ".join(missing))
        self.args = args
        self.profile = profile
        self.functions = getattr(args, "functions", None) or ""  # profile only
        self.app = Path(args.app)
        self.tmp = Path(tempfile.mkdtemp(prefix="emacs-bench-"))
        self.probe = like.probe if like else self.compile_probe()
        self.protected = like.protected if like else running_emacs()
        self.current: set[int] = set()  # pids of the run in flight, for cleanup

    @property
    def config_dir(self) -> Path:
        return self.init_dir or EMACS_DIR

    @property
    def git_dir(self) -> Path:
        # ~/.config/emacs is a directory of links, not a checkout: its source is here
        return self.init_dir or REPO / ".config/emacs"

    def compile_probe(self) -> Path:
        """Byte-compile the probe into the temp dir: interpreted, its timing
        advice would inflate exactly the calls it measures."""
        src = self.tmp / PROBE.name
        shutil.copy(PROBE, src)
        subprocess.run([str(self.app / "Contents/MacOS/Emacs"), "-Q", "--batch",
                        "-f", "batch-byte-compile", str(src)], capture_output=True)
        elc = src.with_suffix(".elc")
        return elc if elc.exists() else src

    def launch(self, prefix: Path, restart: bool) -> float:
        env = dict(os.environ,
                   EMACS_STARTUP_PROBE=str(self.probe),
                   EMACS_BENCH_OUT=str(prefix),
                   EMACS_BENCH_PROFILE="1" if self.profile else "0",
                   EMACS_BENCH_FUNCTIONS=self.functions,
                   EMACS_BENCH_RESTART="1" if restart else "0")
        log = f"{prefix}.log"
        t0 = time.time()
        if self.args.launch == "open":
            cmd = ["open", "-g", "-n", "-a", str(self.app), "--stdout", log, "--stderr", log]
            for k, v in env.items():
                cmd += ["--env", f"{k}={v}"]
            subprocess.run(cmd + ["--args", *self.emacs_args()], check=True, env=env)
        else:
            with open(log, "w") as f:
                subprocess.Popen([str(self.app / "Contents/MacOS/Emacs"), *self.emacs_args()], env=env,
                                 stdout=f, stderr=f, start_new_session=True)
        return t0

    def emacs_args(self) -> list[str]:
        # `restart-emacs' re-executes with the same arguments, so a restart
        # stays on the same config directory.
        return ["--init-directory", str(self.init_dir)] if self.init_dir else []

    def one(self, i: int, restart: bool) -> dict | None:
        prefix = self.tmp / f"run{i}"
        result_file = Path(f"{prefix}.{'b' if restart else 'a'}.json")
        error_file = Path(f"{prefix}.error")
        t0 = self.launch(prefix, restart)
        deadline = t0 + self.args.timeout
        pid = None
        result = None
        while time.time() < deadline:
            if result := read_json(result_file):
                self.current.add(result["pid"])
                break
            if error_file.exists():
                print(f"  run {i}: the config failed to load:\n{error_file.read_text()[-1500:]}",
                      file=sys.stderr)
                break
            if pid is None and (p := read_float(Path(f"{prefix}.pid"))):
                pid = int(p)
                self.current.add(pid)
            elif pid and not restart and not alive(pid):
                break
            time.sleep(0.05)
        self.stop_current()
        if not result:
            if not error_file.exists():
                log = Path(f"{prefix}.log")
                tail = log.read_text()[-800:] if log.exists() else ""
                print(f"  run {i}: no result within {self.args.timeout:.0f}s\n{tail}", file=sys.stderr)
            return None
        run = {"t0": t0, "a": read_json(Path(f"{prefix}.a.json")) if restart else result}
        if restart:
            kill = read_json(Path(f"{prefix}.kill.json")) or {}
            run.update(b=result,
                       restart_called=kill.get("restart-called"),
                       hooks_start=kill.get("hooks-start"),
                       hooks_end=kill.get("hooks-end"),
                       kill_hooks=kill.get("hooks", []), kill_loads=kill.get("loads", []),
                       kill_fns=kill.get("fns", []))
        return run

    def stop_current(self) -> None:
        for p in self.current:
            stop(p, self.protected)
        self.current.clear()
        SOCKET.unlink(missing_ok=True)

    def close(self) -> None:
        self.stop_current()
        shutil.rmtree(self.tmp, ignore_errors=True)


def run_tag(i: int, args: argparse.Namespace) -> str:
    return "warmup" if i < args.warmup else f"{i - args.warmup + 1}/{args.runs}"


def collect(runners: dict[str, Runner], args: argparse.Namespace, restart: bool,
            report=None) -> dict[str, list[dict]]:
    """Warmup runs, then timed runs, each runner in turn on every round (so two
    configs see the same load); returns the timed runs per runner.  With
    RESTART, state files the real shutdown rewrites are put back afterwards."""
    snaps = [snapshot_state(r.config_dir) for r in runners.values()] if restart else []
    runs: dict[str, list[dict]] = {tag: [] for tag in runners}
    try:
        for i in range(args.warmup + args.runs):
            done = {}
            for tag, runner in runners.items():
                if r := runner.one(i, restart):
                    done[tag] = r
                    if i >= args.warmup:
                        runs[tag].append(r)
            if report and done:
                report(run_tag(i, args), done)
    except KeyboardInterrupt:
        print("interrupted", file=sys.stderr)
    finally:
        for runner in runners.values():
            runner.close()
        if snaps:
            restored = sum(restore_state(snap) for snap in snaps)
            print(f"restored {restored} state file(s) rewritten by the real shutdown")
    return runs


def print_header(runner: Runner, args: argparse.Namespace, what: str) -> None:
    live = runner.protected
    print(f"emacs_bench: leaving {len(live)} running Emacs process(es) alone"
          + (f" (pids {', '.join(map(str, sorted(live)))})" if live else ""))
    print(f"load average {os.getloadavg()[0]:.2f}; launch={args.launch}; "
          f"{args.warmup} warmup + {args.runs} timed run(s){what}"
          + ("; with restart" if getattr(args, "restart", False) else ""))


def marks(r: dict) -> dict[str, float]:
    return {n: t for n, t in r["marks"]}


def metrics(run: dict) -> dict[str, float]:
    """Milliseconds for each phase of one run."""
    a = run["a"]
    m, b = marks(a), a["before-init"]
    out = {
        "startup": (m["idle"] - b) * 1000,
        "  early-init": (m["user-init-start"] - b) * 1000,
        "  init.el": (m["after-init"] - m["user-init-start"]) * 1000,
    }
    if "elpaca-ready" in m:
        out["  elpaca queues + its hooks"] = (m["elpaca-ready"] - m["after-init"]) * 1000
        out["  startup hooks, to idle"] = (m["idle"] - m["elpaca-ready"]) * 1000
    else:  # no elpaca: packages activate before init.el, hooks run after it
        out["  after-init to idle"] = (m["idle"] - m["after-init"]) * 1000
    out |= {
        "gc": a["gc-seconds"] * 1000,
        "launch (spawn -> before-init)": (b - run["t0"]) * 1000,
    }
    if (second := run.get("b")) and (called := run.get("restart_called")):
        idle = marks(second)["idle"]
        out["RESTART total"] = (idle - called) * 1000
        if run.get("hooks_start") and run.get("hooks_end"):
            out["  until shutdown hooks start"] = (run["hooks_start"] - called) * 1000
            out["  shutdown hooks"] = (run["hooks_end"] - run["hooks_start"]) * 1000
            out["  teardown + relaunch"] = (second["before-init"] - run["hooks_end"]) * 1000
            out["  startup (as above)"] = (idle - second["before-init"]) * 1000
    return out


def summarize(runs: list[dict]) -> dict[str, list[float]]:
    cols: dict[str, list[float]] = {}
    for run in runs:
        for k, v in metrics(run).items():
            cols.setdefault(k, []).append(v)
    return cols


def stats(xs: list[float]) -> dict[str, float]:
    return {
        "n": len(xs),
        "median": statistics.median(xs),
        "mean": statistics.fmean(xs),
        "sd": statistics.stdev(xs) if len(xs) > 1 else 0.0,
        "min": min(xs),
        "max": max(xs),
    }


def print_table(cols: dict[str, list[float]]) -> None:
    print(f"{'metric (ms)':36} {'median':>8} {'mean':>8} {'sd':>7} {'min':>8} {'max':>8}")
    for k, xs in cols.items():
        s = stats(xs)
        print(f"{k:36} {s['median']:8.0f} {s['mean']:8.0f} {s['sd']:7.0f} {s['min']:8.0f} {s['max']:8.0f}")


def print_fn_table(title: str, rows: list[list], limit: int) -> None:
    """rows: [name, calls, inclusive-seconds, self-seconds], as the probe reports them."""
    print(f"\n{title}")
    print(f"  {'self ms':>8} {'incl ms':>8} {'calls':>6}  function")
    for name, calls, incl, self_ in sorted(rows, key=lambda f: -f[3])[:limit]:
        print(f"  {self_ * 1000:8.1f} {incl * 1000:8.1f} {calls:6d}  {name}")


def git_info(where: Path) -> dict:
    """Revision of the config measured, dirty if anything under WHERE is."""
    def g(*a):
        return subprocess.run(["git", "-C", str(where), *a], capture_output=True, text=True).stdout.strip()
    return {"rev": g("rev-parse", "--short", "HEAD"),
            "dirty": bool(g("status", "--porcelain", "--", "."))}


def fmt_rev(git: dict) -> str:
    return git["rev"] + ("+dirty" if git["dirty"] else "")


def cmd_run(args: argparse.Namespace) -> int:
    runner = Runner(args, profile=False, init_dir=args.init_dir)
    print_header(runner, args, "")

    def report(tag: str, done: dict[str, dict]) -> None:
        ms = metrics(done[""])
        extra = f", restart {ms['RESTART total']:.0f} ms" if "RESTART total" in ms else ""
        print(f"  {tag:>7}: startup {ms['startup']:.0f} ms{extra}")

    runs = collect({"": runner}, args, args.restart, report)[""]
    if not runs:
        return 1
    cols = summarize(runs)
    print()
    print_table(cols)

    print_shutdown(runs, args)
    print_notes(runs)

    save_result(runner, cols, runs[0]["a"], args.label)
    return 0


def print_shutdown(runs: list[dict], args: argparse.Namespace, limit: int = 12) -> None:
    """What --restart runs recorded about shutdown: each kill-emacs-hook
    function, and in profile runs the functions and files it got to."""
    kill: dict[str, list[float]] = {}
    for r in runs:
        for fn, secs in r.get("kill_hooks", []):
            kill.setdefault(fn, []).append(secs * 1000)
    if kill:
        print("\nshutdown hook functions (kill-emacs-hook), median ms:")
        for fn, v in sorted(kill.items(), key=lambda x: -statistics.median(x[1]))[:limit]:
            print(f"  {statistics.median(v):8.1f}  {fn}")
    if kf := runs[0].get("kill_fns"):
        print_fn_table(f"functions starting with {getattr(args, 'functions', '')} called during shutdown,"
                       " first run:", kf, limit)
    if kl := runs[0].get("kill_loads"):
        print("\nfiles loaded during shutdown, first run, by self time:")
        for f, secs in sorted(kl, key=lambda x: -x[1])[:limit]:
            print(f"  {secs * 1000:8.1f}  {f[:100]}")


def timestamp() -> str:
    return f"{dt.datetime.now():%Y%m%d-%H%M%S}"


def save_result(runner: Runner, cols: dict[str, list[float]], first: dict, label: str | None) -> dict:
    """Save summarized metrics; FIRST is one run's probe result, for metadata."""
    git = git_info(runner.git_dir)
    label = label or f"{timestamp()}-{fmt_rev(git)}"
    RESULTS_DIR.mkdir(parents=True, exist_ok=True)
    out = RESULTS_DIR / f"{label}.json"
    result = {
        "label": label, "date": dt.datetime.now().isoformat(timespec="seconds"),
        "init_dir": str(runner.init_dir) if runner.init_dir else None,
        "emacs": first["emacs-version"], "git": git, "launch": runner.args.launch,
        "loadavg": os.getloadavg()[0],
        "metrics": cols,
    }
    out.write_text(json.dumps(result, indent=1))
    print(f"saved {out}")
    return result


def cmd_ab(args: argparse.Namespace) -> int:
    """Interleave two configs run by run (A B A B ...), so load drift over the
    minutes a benchmark takes lands on both alike.  Back-to-back `run`s on a
    busy machine came out 137 ms apart with 281 ms of spread."""
    a = Runner(args, profile=False, init_dir=args.init_dir)
    runners = {"A": a, "B": Runner(args, profile=False, init_dir=args.b, like=a)}
    for tag, r in runners.items():
        print(f"{tag}: {r.config_dir}")
    print_header(a, args, " each, interleaved")

    def report(tag: str, done: dict[str, dict]) -> None:
        print(f"  {tag:>7}: " + ", ".join(f"{t} {metrics(r)['startup']:.0f}" for t, r in done.items()) + " ms")

    runs = collect(runners, args, args.restart, report)
    if not (runs["A"] and runs["B"]):
        return 1
    base = args.label or f"{timestamp()}-ab"
    saved = [save_result(r, summarize(runs[t]), runs[t][0]["a"], f"{base}-{t}") for t, r in runners.items()]
    print()
    compare(*saved)
    return 0


def print_notes(runs: list[dict]) -> None:
    notes = set()
    for r in runs:
        notes.update(r["a"]["trouble"], r["a"]["swallowed"])
        notes.update(f"native-compiled during startup (no up-to-date eln): {f}"
                     for f in r["a"]["native-queued"])
    if notes:
        print("\nnotes:")
        for n in sorted(notes):
            print(f"  - {n[:160]}")


def median_by(items: list[tuple[str, float]], runs: int) -> list[tuple[str, float]]:
    """Median per name over runs (a name missing from a run counts as 0)."""
    by: dict[str, list[float]] = {}
    for k, v in items:
        by.setdefault(k, []).append(v)
    return [(k, statistics.median(v + [0.0] * (runs - len(v)))) for k, v in by.items()]


def cmd_profile(args: argparse.Namespace) -> int:
    runner = Runner(args, profile=True, init_dir=args.init_dir)
    print(f"emacs_bench: profiling with {args.runs} run(s); totals are inflated by the instrumentation")
    runs = collect({"": runner}, args, args.restart)[""]
    if not runs:
        return 1
    n = len(runs)
    print()
    print_table({k: v for k, v in summarize(runs).items() if not k.startswith("launch")})

    def top(title, rows):
        print(f"\n{title}")
        for name, secs in sorted(rows, key=lambda x: -x[1])[: args.top]:
            print(f"  {secs * 1000:8.1f} ms  {name}")

    cpu = statistics.median(r["a"]["cpu-seconds"] for r in runs)
    wall = statistics.median(marks(r["a"])["idle"] - r["a"]["before-init"] for r in runs)
    print(f"\nCPU time {cpu * 1000:.0f} ms of {wall * 1000:.0f} ms wall: "
          + ("CPU-bound" if cpu > 0.85 * wall else
             f"about {(wall - cpu) * 1000:.0f} ms is spent waiting (subprocesses, I/O, timers)"))
    if procs := runs[0]["a"]["procs"]:
        sync = sum(p[1] for p in procs if p[2] is True)
        print(f"\n{len(procs)} subprocess(es) started during startup in the first run"
              f" ({sync * 1000:.0f} ms in synchronous ones):")
        for cmd, secs, is_sync in procs[: args.top]:
            print(f"  {secs * 1000:8.1f} ms  {'sync ' if is_sync is True else 'async'}  {cmd}")
    if args.functions:
        rows: dict[str, list[list]] = {}
        for r in runs:
            for f in r["a"]["fns"]:
                rows.setdefault(f[0], []).append(f)
        med = [[name, fs[0][1], statistics.median(f[2] for f in fs), statistics.median(f[3] for f in fs)]
               for name, fs in rows.items()]
        print_fn_table(f"functions starting with {args.functions}, median of {n} run(s):", med, args.top)
    if evals := runs[0]["a"]["evals"]:
        print("\nforms elpaca evaluates (interpreted) in its queue finalizer, first run, slowest:")
        for label, secs, length in sorted(evals, key=lambda e: -e[1])[: args.top]:
            print(f"  {secs * 1000:8.1f} ms  ({length} subforms)  {label}")

    top("slowest files by self time (excludes files they load)",
        median_by([(l[0], l[1]) for r in runs for l in r["a"]["loads"]], n))
    top("slowest startup-hook functions (inclusive)",
        median_by([(f"{h[1]}  [{h[0]}]", h[2]) for r in runs for h in r["a"]["hooks"]], n))
    top("use-package declarations by time in :preface/:init/:config",
        median_by([(u[0], u[1]) for r in runs for u in r["a"]["use-package"]], n))
    print_shutdown(runs, args, args.top)
    print_notes(runs)
    return 0


def cmd_compare(args: argparse.Namespace) -> int:
    compare(json.loads((RESULTS_DIR / f"{args.a}.json").read_text()),
            json.loads((RESULTS_DIR / f"{args.b}.json").read_text()))
    return 0


def compare(a: dict, b: dict) -> None:
    for tag, d in (("A", a), ("B", b)):
        print(f"{tag} {d['label']}  ({fmt_rev(d['git'])}, load {d['loadavg']:.1f})")
    print(f"\n{'metric':36} {'A med':>8} {'B med':>8} {'diff':>8} {'%':>7}  verdict")
    for k, xa in a["metrics"].items():
        xb = b["metrics"].get(k)
        if not xb:
            continue
        sa, sb = stats(xa), stats(xb)
        diff = sb["median"] - sa["median"]
        se = math.sqrt(sa["sd"] ** 2 / sa["n"] + sb["sd"] ** 2 / sb["n"])
        t = abs(sb["mean"] - sa["mean"]) / se if se else float("inf")
        pct = diff / sa["median"] * 100 if sa["median"] else 0
        verdict = ("too few runs" if min(sa["n"], sb["n"]) < 2 else
                   "within noise" if t < 2 else "faster" if diff < 0 else "SLOWER")
        print(f"{k:36} {sa['median']:8.0f} {sb['median']:8.0f} {diff:+8.0f} {pct:+6.1f}%  {verdict}")


def cmd_list(_: argparse.Namespace) -> int:
    for p in sorted(RESULTS_DIR.glob("*.json")):
        d = json.loads(p.read_text())
        m = d["metrics"].get("startup", [0])
        print(f"{d['label']:40} {d['date']}  startup median {statistics.median(m):6.0f} ms  (n={len(m)})"
              + (f"  restart {statistics.median(d['metrics']['RESTART total']):.0f} ms"
                 if "RESTART total" in d["metrics"] else ""))
    return 0


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    sub = ap.add_subparsers(dest="cmd", required=True)

    def common(p, runs):
        p.add_argument("-n", "--runs", type=int, default=runs, help="timed runs (default %(default)s)")
        p.add_argument("--warmup", type=int, default=1, help="discarded runs first (default %(default)s)")
        p.add_argument("--app", default=str(DEFAULT_APP), help="Emacs.app bundle (default %(default)s)")
        p.add_argument("--launch", choices=["open", "exec"], default="open",
                       help="open: background, no focus steal (default); exec: exact wall time, steals focus")
        p.add_argument("--timeout", type=float, default=90, help="seconds to wait for a run")
        p.add_argument("--init-dir", metavar="DIR",
                       help="config directory to start (Emacs's --init-directory), e.g. a"
                            " worktree's .config/emacs; default ~/.config/emacs")

    p = sub.add_parser("run", help="time startup (and restart)")
    common(p, 10)
    p.add_argument("--restart", action="store_true", help="also time a real restart-emacs")
    p.add_argument("--label", help="name for the saved result (default: timestamp + git rev)")
    p.set_defaults(fn=cmd_run)

    p = sub.add_parser("profile", help="break startup down by file, hook and package")
    common(p, 3)
    p.add_argument("--top", type=int, default=20)
    p.add_argument("--functions", metavar="PREFIX[,PREFIX]",
                   help="time every function with these name prefixes, e.g. elpaca"
                        " (at startup, and in shutdown with --restart)")
    p.add_argument("--restart", action="store_true", help="also profile a real restart-emacs's shutdown")
    p.set_defaults(fn=cmd_profile)

    p = sub.add_parser("ab", help="time two configs interleaved run by run, then compare")
    common(p, 10)
    p.add_argument("b", metavar="B_INIT_DIR", help="config directory B (A is --init-dir, default ~/.config/emacs)")
    p.add_argument("--restart", action="store_true", help="also time a real restart-emacs")
    p.add_argument("--label", help="saved as LABEL-A and LABEL-B (default: timestamp)")
    p.set_defaults(fn=cmd_ab)

    p = sub.add_parser("compare", help="diff two saved results")
    p.add_argument("a")
    p.add_argument("b")
    p.set_defaults(fn=cmd_compare)

    p = sub.add_parser("list", help="saved results")
    p.set_defaults(fn=cmd_list)

    args = ap.parse_args()
    return args.fn(args)


if __name__ == "__main__":
    sys.exit(main())
