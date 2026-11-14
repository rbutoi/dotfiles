#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# ///
"""Benchmark Emacs startup and restart time, and compare before/after a change.

    emacs_bench.py run                    # 10 timed starts (+1 discarded warmup)
    emacs_bench.py run --restart          # also time a real `restart-emacs`
    emacs_bench.py run --label baseline   # save as ~/.cache/emacs-bench/baseline.json
    emacs_bench.py profile                # where the time goes: files, hooks, packages,
                                          # subprocesses, native compiles
    emacs_bench.py profile --functions elpaca   # ... and time every elpaca* function
    emacs_bench.py compare baseline after # per-metric diff, flagged if outside noise
    emacs_bench.py list

The loop for tuning the config: `run --label before`, change something,
`run --label after`, `compare before after`.

What it measures
----------------
"startup" is Emacs's own start (`before-init-time`) to *idle*: every package
built, activated and hooked up (`elpaca-after-init-hook` done), the startup
hooks run, and the command loop reached. `emacs-init-time` (and
the old `use-package-verbose` message in init-emacs.el) stop at
`after-init-hook`, which is before elpaca has done most of its work, so they
read a fraction of what you wait for. It is split into early-init, init.el,
elpaca, and the startup hooks. "restart" is the time from calling `restart-emacs` to the
new process being ready, split into shutdown hooks, relaunch gap, and startup.

How it works
------------
It spawns a *new* GUI Emacs per run, with `EMACS_STARTUP_PROBE` pointing at
`.config/emacs/lisp/startup-probe.el`; early-init.el loads that file only when
the variable is set. The probe records timestamps, writes a JSON file, and
exits the process. Read its header for what it does to stay out of the way.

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
  warmup run absorbs that. `profile` mode adds advice to `load` and the startup
  hooks, so its totals are inflated; use it to rank things, not to time them.
"""

from __future__ import annotations

import argparse
import datetime as dt
import json
import math
import os
import shutil
import signal
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

RESULTS_DIR = Path.home() / ".cache" / "emacs-bench"
DEFAULT_APP = Path("/Applications/Emacs.app")
EMACS_DIR = Path.home() / ".config" / "emacs"
# Files the real shutdown hooks rewrite; snapshotted around --restart runs.
STATE_GLOBS = ["var/*.el", "var/treemacs/**/*"]


def probe_path() -> Path:
    """lisp/startup-probe.el, found through this script's own symlink so it
    works whether or not `dotup` has linked the file into ~/.config/emacs."""
    repo = Path(__file__).resolve().parent.parent.parent
    for p in (repo / ".config/emacs/lisp/startup-probe.el", EMACS_DIR / "lisp/startup-probe.el"):
        if p.exists():
            return p
    sys.exit("emacs_bench: startup-probe.el not found")


def running_emacs() -> dict[int, str]:
    """pids of every Emacs already running. These are never signalled."""
    out = subprocess.run(["ps", "-axo", "pid=,command="], capture_output=True, text=True).stdout
    found = {}
    for line in out.splitlines():
        pid, _, cmd = line.strip().partition(" ")
        if "Emacs.app/Contents/MacOS/" in cmd and "emacs_bench" not in cmd:
            found[int(pid)] = cmd[:100]
    return found


def alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def stop(pid: int, protected: set[int]) -> None:
    """End a pid *we* started; refuse one that was running before us.

    SIGKILL, not SIGTERM: Emacs answers SIGTERM by running `kill-emacs-hook`,
    which would rewrite savehist/recentf/etc. from a throwaway session, and in
    an instance stopped early in startup aborted Emacs inside
    `elpaca--delete-stderr-file` (a crash report for nothing)."""
    if pid in protected or not alive(pid):
        return
    try:
        os.kill(pid, signal.SIGKILL)
    except ProcessLookupError:
        return
    end = time.time() + 3
    while time.time() < end and alive(pid):
        time.sleep(0.05)


def unlinked_config_files() -> list[str]:
    """Files in the repo's .config/emacs with no counterpart in ~/.config/emacs.

    The instances load ~/.config/emacs, so a file added to the repo but not yet
    linked (`dotup`) is invisible to them; when early-init.el requires it, the
    config fails to load at all.  Checked before every run."""
    repo = Path(__file__).resolve().parent.parent.parent
    out = subprocess.run(
        ["git", "-C", str(repo), "ls-files", "--cached", "--others", "--exclude-standard",
         ".config/emacs"], capture_output=True, text=True).stdout.split()
    missing = []
    for rel in out:
        if (repo / rel).exists() and not (Path.home() / rel).exists():
            missing.append(rel)
    return missing


def snapshot_state() -> dict[Path, bytes]:
    snap = {}
    for g in STATE_GLOBS:
        for p in EMACS_DIR.glob(g):
            if p.is_file():
                snap[p] = p.read_bytes()
    return snap


def restore_state(snap: dict[Path, bytes]) -> int:
    n = 0
    for p, data in snap.items():
        if not p.exists() or p.read_bytes() != data:
            p.write_bytes(data)
            n += 1
    return n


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
    def __init__(self, args: argparse.Namespace, profile: bool):
        self.args = args
        self.profile = profile
        self.elp = getattr(args, "functions", None) or ""
        self.app = Path(args.app)
        self.probe = probe_path()
        if missing := unlinked_config_files():
            sys.exit("emacs_bench: not linked into ~ yet, run `dotup` first:\n  " + "\n  ".join(missing))
        self.tmp = Path(tempfile.mkdtemp(prefix="emacs-bench-"))
        self.protected = set(running_emacs())
        self.spawned: set[int] = set()

    def env(self, prefix: Path, restart: bool) -> dict[str, str]:
        e = dict(os.environ)
        e.update(
            EMACS_STARTUP_PROBE=str(self.probe),
            EMACS_BENCH_OUT=str(prefix),
            EMACS_BENCH_PROFILE="1" if self.profile else "0",
            EMACS_BENCH_ELP=self.elp,
            EMACS_BENCH_RESTART="1" if restart else "0",
        )
        return e

    def launch(self, prefix: Path, restart: bool) -> float:
        env = self.env(prefix, restart)
        log = f"{prefix}.log"
        t0 = time.time()
        if self.args.launch == "open":
            cmd = ["open", "-g", "-n", "-a", str(self.app), "--stdout", log, "--stderr", log]
            for k, v in env.items():
                cmd += ["--env", f"{k}={v}"]
            cmd += ["--args"]
            subprocess.run(cmd, check=True, env=env)
        else:
            with open(log, "w") as f:
                subprocess.Popen([str(self.app / "Contents/MacOS/Emacs")], env=env,
                                 stdout=f, stderr=f, start_new_session=True)
        return t0

    def one(self, i: int, restart: bool) -> dict | None:
        prefix = self.tmp / f"run{i}"
        want = "b" if restart else "a"
        t0 = self.launch(prefix, restart)
        deadline = t0 + self.args.timeout
        result = None
        while time.time() < deadline:
            result = read_json(Path(f"{prefix}.{want}.json"))
            if result:
                break
            err = Path(f"{prefix}.error")
            if err.exists():
                print(f"  run {i}: the config failed to load:\n{err.read_text()[-1500:]}", file=sys.stderr)
                break
            pid = read_float(Path(f"{prefix}.pid"))
            if pid and not alive(int(pid)) and not restart:
                break
            time.sleep(0.05)
        pid_a = read_float(Path(f"{prefix}.pid"))
        if pid_a:
            self.spawned.add(int(pid_a))
        if result:
            self.spawned.add(result["pid"])
        # Give it a moment to exit by itself, then stop only what we started.
        end = time.time() + 5
        while time.time() < end and any(alive(p) for p in self.spawned - self.protected):
            time.sleep(0.1)
        for p in self.spawned:
            stop(p, self.protected)
        self.spawned.clear()
        sock = Path(os.environ.get("TMPDIR", "/tmp")) / f"emacs{os.getuid()}" / "emacs-bench"
        sock.unlink(missing_ok=True)  # the one socket the probe's server-name makes
        if not result:
            log = Path(f"{prefix}.log")
            tail = log.read_text()[-800:] if log.exists() else ""
            print(f"  run {i}: no result within {self.args.timeout:.0f}s\n{tail}", file=sys.stderr)
            return None
        run = {"a": read_json(Path(f"{prefix}.a.json")), "b": None,
               "t0": t0, "launch": self.args.launch}
        if restart:
            run["b"] = result
            run["restart_called"] = read_float(Path(f"{prefix}.restart"))
            run["hooks_start"] = read_float(Path(f"{prefix}.hooks-start"))
            run["hooks_end"] = read_float(Path(f"{prefix}.hooks-end"))
            kh = read_json(Path(f"{prefix}.kill-hooks.json"))
            run["kill_hooks"] = kh["hooks"] if kh else []
            run["kill_loads"] = kh["loads"] if kh else []
            run["kill_fns"] = kh["fns"] if kh else []
        return run

    def cleanup(self):
        shutil.rmtree(self.tmp, ignore_errors=True)


def marks(r: dict) -> dict[str, float]:
    return {n: t for n, t in r["marks"]}


def metrics(run: dict) -> dict[str, float]:
    """Milliseconds for each phase of one run."""
    out: dict[str, float] = {}
    for stage, key in (("a", ""), ("b", "restart_")):
        r = run.get(stage)
        if not r:
            continue
        m = marks(r)
        b = r["before-init"]
        pre = key
        out[pre + "startup"] = (m["idle"] - b) * 1000
        out[pre + "  early-init"] = (m["user-init-start"] - b) * 1000
        out[pre + "  init.el"] = (m["after-init"] - m["user-init-start"]) * 1000
        out[pre + "  elpaca queues + its hooks"] = (m["elpaca-ready"] - m["after-init"]) * 1000
        out[pre + "  startup hooks, to idle"] = (m["idle"] - m["elpaca-ready"]) * 1000
        out[pre + "gc"] = r["gc-seconds"] * 1000
        if stage == "a":
            out["launch (spawn -> before-init)"] = (b - run["t0"]) * 1000
    if run.get("b") and run.get("restart_called"):
        b = run["b"]
        called = run["restart_called"]
        out["RESTART total"] = (marks(b)["idle"] - called) * 1000
        if run.get("hooks_start") and run.get("hooks_end"):
            out["  until shutdown hooks start"] = (run["hooks_start"] - called) * 1000
            out["  shutdown hooks"] = (run["hooks_end"] - run["hooks_start"]) * 1000
            out["  teardown + relaunch"] = (b["before-init"] - run["hooks_end"]) * 1000
            out["  startup (as above)"] = (marks(b)["idle"] - b["before-init"]) * 1000
    # restart_ rows duplicate the second process; keep only the headline
    return {k: v for k, v in out.items() if not k.startswith("restart_")}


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


def git_info() -> dict:
    repo = Path(__file__).resolve().parent.parent.parent
    def g(*a):
        return subprocess.run(["git", "-C", str(repo), *a], capture_output=True, text=True).stdout.strip()
    return {"rev": g("rev-parse", "--short", "HEAD"),
            "dirty": bool(g("status", "--porcelain", "--", ".config/emacs"))}


def default_label() -> str:
    g = git_info()
    return f"{dt.datetime.now():%Y%m%d-%H%M%S}-{g['rev']}{'+dirty' if g['dirty'] else ''}"


def cmd_run(args: argparse.Namespace) -> int:
    runner = Runner(args, profile=args.profile)
    live = runner.protected
    print(f"emacs_bench: leaving {len(live)} running Emacs process(es) alone"
          + (f" (pids {', '.join(map(str, sorted(live)))})" if live else ""))
    print(f"load average {os.getloadavg()[0]:.2f}; launch={args.launch}; "
          f"{args.warmup} warmup + {args.runs} timed run(s)" + ("; with restart" if args.restart else ""))
    snap = snapshot_state() if args.restart else {}
    runs: list[dict] = []
    try:
        for i in range(args.warmup + args.runs):
            tag = "warmup" if i < args.warmup else f"{i - args.warmup + 1}/{args.runs}"
            r = runner.one(i, args.restart)
            if r:
                ms = metrics(r)
                extra = f", restart {ms['RESTART total']:.0f} ms" if "RESTART total" in ms else ""
                print(f"  {tag:>7}: startup {ms['startup']:.0f} ms{extra}")
                if i >= args.warmup:
                    runs.append(r)
    except KeyboardInterrupt:
        print("interrupted", file=sys.stderr)
    finally:
        for p in runner.spawned:
            stop(p, runner.protected)
        if snap:
            n = restore_state(snap)
            print(f"restored {n} state file(s) rewritten by the real shutdown")
        runner.cleanup()
    if not runs:
        return 1
    first = runs[0]["a"]
    cols = summarize(runs)
    print()
    print_table(cols)
    notes = set()
    for r in runs:
        for k in ("trouble", "swallowed"):
            notes.update(r["a"][k])
        if r["a"]["async-native-compile"]:
            notes.add("native compilation ran during startup (eln cache was cold for some file)")
    kill: dict[str, list[float]] = {}
    for r in runs:
        for fn, secs in r.get("kill_hooks", []):
            kill.setdefault(fn, []).append(secs * 1000)
    if kill:
        print("\nshutdown hook functions (kill-emacs-hook), median ms:")
        for fn, v in sorted(kill.items(), key=lambda x: -statistics.median(x[1]))[:8]:
            print(f"  {statistics.median(v):8.1f}  {fn}")
    kf = [f for r in runs[:1] for f in r.get("kill_fns", [])]
    if kf:
        print(f"\nfunctions starting with {args.functions} called during shutdown, first run, by self time:")
        print(f"  {'self ms':>8} {'incl ms':>8} {'calls':>6}  function")
        for name, c, incl, self_ in sorted(kf, key=lambda f: -f[3])[:12]:
            print(f"  {self_ * 1000:8.1f} {incl * 1000:8.1f} {c:6d}  {name}")
    kl = [(f, secs * 1000) for r in runs[:1] for f, secs in r.get("kill_loads", [])]
    if kl:
        print("\nfiles loaded during shutdown, first run, by self time:")
        for f, ms in sorted(kl, key=lambda x: -x[1])[:12]:
            print(f"  {ms:8.1f}  {f[:100]}")
    if notes:
        print("\nnotes:")
        for n in sorted(notes):
            print(f"  - {n[:160]}")
    label = args.label or default_label()
    RESULTS_DIR.mkdir(parents=True, exist_ok=True)
    out = RESULTS_DIR / f"{label}.json"
    out.write_text(json.dumps({
        "label": label, "date": dt.datetime.now().isoformat(timespec="seconds"),
        "emacs": first["emacs-version"], "git": git_info(), "launch": args.launch,
        "window_system": first["window-system"], "loadavg": os.getloadavg()[0],
        "metrics": cols,
    }, indent=1))
    print(f"\nsaved {out}")
    return 0


def median_by(items: list[tuple[str, float]], runs: int) -> list[tuple[str, float]]:
    """Median per name over runs (a name missing from a run counts as 0)."""
    by: dict[str, list[float]] = {}
    for k, v in items:
        by.setdefault(k, []).append(v)
    return [(k, statistics.median(v + [0.0] * (runs - len(v)))) for k, v in by.items()]


def cmd_profile(args: argparse.Namespace) -> int:
    runner = Runner(args, profile=True)
    print(f"emacs_bench: profiling with {args.runs} run(s); totals are inflated by the instrumentation")
    runs = []
    try:
        for i in range(args.warmup + args.runs):
            r = runner.one(i, False)
            if r and i >= args.warmup:
                runs.append(r)
    finally:
        runner.cleanup()
    if not runs:
        return 1
    n = len(runs)
    print()
    print_table({k: v for k, v in summarize(runs).items() if not k.startswith(("launch", "RESTART"))})

    def top(title, rows, unit_ms=True):
        print(f"\n{title}")
        for name, secs in sorted(rows, key=lambda x: -x[1])[: args.top]:
            print(f"  {secs * 1000:8.1f} ms  {name}")

    cpu = statistics.median(r["a"]["cpu-seconds"] for r in runs)
    wall = statistics.median(marks(r["a"])["idle"] - r["a"]["before-init"] for r in runs)
    print(f"\nCPU time {cpu * 1000:.0f} ms of {wall * 1000:.0f} ms wall: "
          + ("CPU-bound" if cpu > 0.85 * wall else
             f"about {(wall - cpu) * 1000:.0f} ms is spent waiting (subprocesses, I/O, timers)"))
    procs = [p for r in runs[:1] for p in r["a"]["procs"]]
    if procs:
        sync = sum(p[1] for p in procs if p[2])
        print(f"\n{len(procs)} subprocess(es) started during startup in the first run"
              f" ({sync * 1000:.0f} ms in synchronous ones):")
        for cmd, secs, is_sync in procs[: args.top]:
            print(f"  {secs * 1000:8.1f} ms  {'sync ' if is_sync else 'async'}  {cmd}")
    log = [l for r in runs[:1] for l in r["a"]["native-log"]]
    if log:
        print("\nnative compilation during startup (first run):")
        for l in log:
            print(f"  {l[:140]}")
    if args.functions:
        rows: dict[str, list[tuple[float, float]]] = {}
        calls: dict[str, int] = {}
        for r in runs:
            for name, c, incl, self_ in r["a"]["elp"]:
                rows.setdefault(name, []).append((self_, incl))
                calls[name] = c
        print(f"\nfunctions starting with {args.functions}, by self time (median of {n} run(s)):")
        print(f"  {'self ms':>8} {'incl ms':>8} {'calls':>6}  function")
        for name, v in sorted(rows.items(), key=lambda x: -statistics.median(a for a, _ in x[1]))[: args.top]:
            print(f"  {statistics.median(a for a, _ in v) * 1000:8.1f} {statistics.median(b for _, b in v) * 1000:8.1f} {calls[name]:6d}  {name}")

    evals = [e for r in runs[:1] for e in r["a"].get("evals", [])]
    if evals:
        print("\nforms elpaca evaluates (interpreted) in its queue finalizer, first run, slowest:")
        for label, secs, length in sorted(evals, key=lambda e: -e[1])[: args.top]:
            print(f"  {secs * 1000:8.1f} ms  ({length} subforms)  {label}")

    top("slowest files by self time (excludes files they load)",
        median_by([(l[0], l[2]) for r in runs for l in r["a"]["loads"]], n))
    top("slowest startup-hook functions (inclusive)",
        median_by([(f"{h[1]}  [{h[0]}]", h[2]) for r in runs for h in r["a"]["hooks"]], n))
    top("use-package declarations by time in :preface/:init/:config",
        median_by([(u[0], u[1]) for r in runs for u in r["a"]["use-package"]], n))
    return 0


def cmd_compare(args: argparse.Namespace) -> int:
    a = json.loads((RESULTS_DIR / f"{args.a}.json").read_text())
    b = json.loads((RESULTS_DIR / f"{args.b}.json").read_text())
    print(f"A {a['label']}  ({a['git']['rev']}{'+dirty' if a['git']['dirty'] else ''}, load {a['loadavg']:.1f})")
    print(f"B {b['label']}  ({b['git']['rev']}{'+dirty' if b['git']['dirty'] else ''}, load {b['loadavg']:.1f})\n")
    print(f"{'metric':36} {'A med':>8} {'B med':>8} {'diff':>8} {'%':>7}  verdict")
    for k, xa in a["metrics"].items():
        xb = b["metrics"].get(k)
        if not xb:
            continue
        sa, sb = stats(xa), stats(xb)
        diff = sb["median"] - sa["median"]
        se = math.sqrt(sa["sd"] ** 2 / sa["n"] + sb["sd"] ** 2 / sb["n"])
        t = abs(sb["mean"] - sa["mean"]) / se if se else float("inf")
        pct = diff / sa["median"] * 100 if sa["median"] else 0
        verdict = "within noise" if t < 2 else ("faster" if diff < 0 else "SLOWER")
        print(f"{k:36} {sa['median']:8.0f} {sb['median']:8.0f} {diff:+8.0f} {pct:+6.1f}%  {verdict}")
    return 0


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

    p = sub.add_parser("run", help="time startup (and restart)")
    common(p, 10)
    p.add_argument("--restart", action="store_true", help="also time a real restart-emacs")
    p.add_argument("--label", help="name for the saved result (default: timestamp + git rev)")
    p.add_argument("--profile", action="store_true",
                   help="also load tracking (slower; for finding things, e.g. what shutdown loads)")
    p.add_argument("--functions", metavar="PREFIX[,PREFIX]",
                   help="with --profile: time functions with these prefixes, at startup and in shutdown")
    p.set_defaults(fn=cmd_run)

    p = sub.add_parser("profile", help="break startup down by file, hook and package")
    common(p, 3)
    p.add_argument("--top", type=int, default=20)
    p.add_argument("--functions", metavar="PREFIX[,PREFIX]",
                   help="time every function with these name prefixes, e.g. elpaca")
    p.set_defaults(fn=cmd_profile)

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
