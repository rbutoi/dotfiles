#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""
CPU Windows
===========
Who has been using the CPU over the last 1, 3, 5, 10 ... seconds, side by side.

Nothing built in answers this. `top -l 2 -s N` gives one window; `ps -o pcpu` is a
decayed lifetime average (it shows a process that was busy an hour ago and misses
one that started a minute ago); the load average is only 1/5/15 *minutes*. So this
takes a cumulative-CPU-time snapshot (`ps -o time`) once a second for as long as
the longest window, then diffs the newest snapshot against the one `w` seconds
earlier for each window. One sampling run yields every window, and the columns can
be compared directly: a process that is high in 1s but low in 10s is a spike, one
that is flat across all of them is sustained load.

Values are percent of ONE core (100 = a full core, 800 = eight busy cores),
the same unit as `top`.

By default rows are grouped by command name, not PID. That is deliberate: the
usual culprit is a swarm (a test runner relaunching headless browsers, a build
fanning out compilers), where each process is individually modest and only the sum
is the story. `--pids` gives the per-process view instead.

Limits, because a snapshot diff cannot see everything:

  - A process that started *and* exited between two snapshots is invisible, and
    so is the CPU a process used before it died inside the window. A fast churn
    of very short-lived children therefore undercounts; the `unaccounted` line
    compares the sum of what was seen against the machine-wide busy figure from
    `top`, so a large gap says "look for churn".
  - A PID that appears partway through a window is credited with all of its CPU
    time so far, since it can only have used it inside the window.
  - `ps` reports CPU time at 10 ms resolution, so the 1s column is coarse for
    small values.

macOS only, and it exits early anywhere else rather than print wrong numbers.
Both probes are BSD-flavoured: procps `ps` on Linux prints `time` in whole
seconds, which would zero out every short window, and Linux `top` takes
different flags (`-b -n 2 -d N`) and words its summary differently. A Linux port
would read `utime`+`stime` from /proc/<pid>/stat and the busy figure from
/proc/stat, instead of patching these two calls.

Usage:
    cpu_windows.py                  # windows 1,3,5,10; top 15 command groups
    cpu_windows.py -w 2,10,30 -n 25
    cpu_windows.py --pids           # per process instead of per command
"""
import argparse
import os
import re
import subprocess
import sys
import time

TIME_RE = re.compile(r"\s*(\d+)\s+(\d+)\s+(\S+)\s+(.*)")


def parse_cputime(s: str) -> float:
    """`[dd-]hh:mm:ss.cc` or `mm:ss.cc` -> seconds."""
    days = 0
    if "-" in s:
        d, s = s.split("-", 1)
        days = int(d)
    parts = [float(x) for x in s.split(":")]
    while len(parts) < 3:
        parts.insert(0, 0.0)
    return days * 86400 + parts[0] * 3600 + parts[1] * 60 + parts[2]


def snapshot() -> dict[int, tuple[float, str]]:
    """pid -> (cumulative cpu seconds, command basename), minus this script.

    The measurement has to leave itself out: the concurrent `top` spends a burst
    of CPU on its first sample and otherwise tops its own table, and each `ps` is
    a fresh PID credited with all its CPU. Both are children of this process, so
    dropping our PID and anything whose parent is our PID removes the probe."""
    out = subprocess.run(
        ["ps", "-Ao", "pid=,ppid=,time=,comm="], capture_output=True, text=True, check=True
    ).stdout
    me = os.getpid()
    snap = {}
    for line in out.splitlines():
        m = TIME_RE.match(line)
        if m and me not in (int(m[1]), int(m[2])):
            # comm is a full path and may contain spaces ("Google Chrome Helper")
            snap[int(m[1])] = (parse_cputime(m[3]), m[4].rsplit("/", 1)[-1])
    return snap


def start_machine_busy(seconds: int) -> subprocess.Popen:
    """Start `top` sampling machine-wide CPU over the same span as the snapshots.

    It has to run *concurrently*: measured afterwards it covers a different
    stretch of time, and with bursty load the two figures disagree. The second
    `top` sample is the delta over the interval; the first is since boot."""
    return subprocess.Popen(
        ["top", "-l", "2", "-n", "0", "-s", str(seconds)],
        stdout=subprocess.PIPE, text=True,
    )


def machine_busy_pct(top: subprocess.Popen) -> float | None:
    """Non-idle CPU as percent of ONE core, from the finished `top` run."""
    idle = re.findall(r"CPU usage:.*?([\d.]+)% idle", top.communicate()[0])
    if not idle:
        return None
    return (100 - float(idle[-1])) * (os.cpu_count() or 1)


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("-w", "--windows", default="1,3,5,10",
                    help="comma-separated trailing windows in seconds (default 1,3,5,10)")
    ap.add_argument("-n", "--top", type=int, default=15, help="rows to show (default 15)")
    ap.add_argument("--pids", action="store_true", help="per process instead of per command")
    args = ap.parse_args()
    if sys.platform != "darwin":
        sys.exit(f"cpu_windows.py: macOS only (this is {sys.platform}); see the docstring")
    windows = sorted({int(w) for w in args.windows.split(",")})

    top = start_machine_busy(windows[-1])
    snaps = [(time.monotonic(), snapshot())]
    for _ in range(windows[-1]):
        time.sleep(1)
        snaps.append((time.monotonic(), snapshot()))
    end_t, end = snaps[-1]

    # key -> {window: pct}; key is the command name, or (pid, name) with --pids.
    rows: dict = {}
    counts: dict = {}
    totals = {w: 0.0 for w in windows}
    for w in windows:
        t0, start = snaps[len(snaps) - 1 - w]
        dt = end_t - t0
        for pid, (cpu, name) in end.items():
            before = start[pid][0] if pid in start else 0.0
            pct = max(cpu - before, 0.0) / dt * 100
            key = (pid, name) if args.pids else name
            rows.setdefault(key, {w2: 0.0 for w2 in windows})[w] += pct
            counts.setdefault(key, set()).add(pid)
            totals[w] += pct

    longest = windows[-1]
    ranked = sorted(rows.items(), key=lambda kv: -kv[1][longest])[: args.top]

    cols = "".join(f"{w}s%".rjust(8) for w in windows)
    label = "PID  COMMAND" if args.pids else "N    COMMAND"
    print(f"{'':>6}{cols}  {label}")
    for key, r in ranked:
        vals = "".join(f"{r[w]:8.0f}" for w in windows)
        if args.pids:
            pid, name = key
            print(f"{'':>6}{vals}  {pid:<6}{name}")
        else:
            print(f"{'':>6}{vals}  {len(counts[key]):<5}{key}")

    print(f"{'seen':>6}" + "".join(f"{totals[w]:8.0f}" for w in windows)
          + "  sum of all processes")
    busy = machine_busy_pct(top)
    if busy is not None:
        print(f"{'busy':>6}{'':>{8 * (len(windows) - 1)}}{busy:8.0f}"
              f"  machine-wide per `top` over {longest}s "
              f"({os.cpu_count()} cores = {100 * (os.cpu_count() or 1)} max)")
        gap = busy - totals[longest]
        if gap > 0.1 * busy:
            print(f"{'':>6}  ~{gap:.0f}% unaccounted: short-lived processes the "
                  "snapshots missed, or kernel time")


if __name__ == "__main__":
    main()
