#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""
rancher-idle-quit
=================
Quits Rancher Desktop once nothing has used it for a while, so its VM stops holding RAM (12 GB
here) for work that is not happening. Run by launchd every five minutes
(`dev.radu.rancher-idle-quit`). Starting it again is `rancher-ondemand.py`'s job: the first docker
client to connect after a quit brings it back.

    rancher-idle-quit.py              # one check; quits Rancher if it has been idle long enough
    rancher-idle-quit.py --dry-run    # report every signal and the idle clock, change nothing

What counts as "in use"
-----------------------
Rancher is idle only while ALL of these hold, and it is quit after `--idle-minutes` of them
holding at every check in a row:

  1. No docker CLI is running on the host (`docker`, `docker-compose`, `docker-buildx`, `nerdctl`).
     This is what catches a build in progress: a build leaves no container behind and no event
     until it finishes, but the client is alive the whole time.
  2. No workload container is running.
  3. No workload docker event since the previous check (a container that started and exited
     between two checks, an image pulled or tagged).
  4. The VM's 5-minute load average is below 1.0. A backstop for work no client or container
     shows, such as a build driven through the API by an editor.

A "workload" container is one that is not infrastructure Rancher keeps up on its own:

  * `io.kubernetes.pod.namespace=kube-system`: with Kubernetes enabled, eleven k3s system pods
    run forever. Counting them would mean `docker ps` is never empty and Rancher never idles.
    Pods in any other namespace are real work and do count.
  * `buildx_buildkit_*`: the builder daemons `docker buildx create` leaves running for good. A
    build that uses one is still caught by signal 1 and 4.

`kubectl` is deliberately not in signal 1: here it mostly talks to remote clusters.

Idle time is measured with CLOCK_UPTIME_RAW, which stops while the Mac sleeps. Wall-clock time
would count a closed lid as idleness, and the first check after waking would quit Rancher just
as someone opens a terminal to build. A reboot makes the stored value larger than the clock, and
that resets it.

Anything unexpected (daemon not answering, VM unreachable) counts as in use and resets the clock:
a Rancher that is still starting must not be shot, and a failure here must never cost anyone a
running build. The only action is `rdctl shutdown`, which stops the app and the VM cleanly.

State is `~/.local/state/rancher-idle-quit/state.json`. The log, written by launchd, only gets a
line when the state changes or Rancher is quit, so it reads as a timeline.
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import time
from datetime import datetime
from pathlib import Path

RD = Path.home() / ".rd"
DOCKER = RD / "bin" / "docker"
RDCTL = RD / "bin" / "rdctl"
# The real socket, never `ondemand.sock`: asking whether Rancher is idle must not start it.
DOCKER_HOST = f"unix://{RD}/docker.sock"
APP_PATTERN = r"Rancher Desktop\.app/Contents/MacOS/Rancher Desktop$"

CLIENTS = {"docker", "docker-compose", "docker-buildx", "nerdctl"}
INFRA_NAMESPACE = "kube-system"
INFRA_NAME_PREFIX = "buildx_buildkit_"
LOAD5_BUSY = 1.0
# dockerd keeps only a few hundred events in memory, and an hour is more than any gap between two
# checks that is not a sleep.
MAX_EVENT_LOOKBACK_S = 3600
DEFAULT_LOOKBACK_S = 300

STATE = Path.home() / ".local" / "state" / "rancher-idle-quit" / "state.json"


def log(msg: str) -> None:
    print(f"{datetime.now().isoformat(timespec='seconds')} {msg}", flush=True)


def run(cmd: list[str | Path], timeout: float) -> str | None:
    """Stdout of the command, or None if it failed, timed out or is missing."""
    env = {**os.environ, "DOCKER_HOST": DOCKER_HOST}
    try:
        p = subprocess.run(
            [str(c) for c in cmd], capture_output=True, text=True, timeout=timeout, env=env
        )
    except (subprocess.TimeoutExpired, OSError):
        return None
    return p.stdout if p.returncode == 0 else None


def app_running() -> bool:
    return run(["pgrep", "-f", APP_PATTERN], 10) is not None


def docker_clients() -> list[str]:
    """`pid name` for every docker CLI on the host."""
    out = run(["ps", "-axo", "pid=,comm="], 10) or ""
    found = []
    for line in out.splitlines():
        pid, _, comm = line.strip().partition(" ")
        if Path(comm.strip()).name in CLIENTS and int(pid) != os.getpid():
            found.append(f"{pid} {Path(comm.strip()).name}")
    return found


def is_infra(namespace: str, name: str) -> bool:
    return namespace == INFRA_NAMESPACE or name.startswith(INFRA_NAME_PREFIX)


def workload_containers() -> list[str] | None:
    """Names of running workload containers, or None if the daemon did not answer."""
    out = run(
        [DOCKER, "ps", "--format", '{{.Names}}\t{{.Label "io.kubernetes.pod.namespace"}}'], 20
    )
    if out is None:
        return None
    rows = [line.split("\t") for line in out.splitlines() if line]
    return [name for name, ns in rows if not is_infra(ns, name)]


def workload_events(since: int, until: int) -> list[str] | None:
    """`type action` of every non-infrastructure docker event in [since, until]."""
    out = run(
        [
            DOCKER, "events", "--since", str(since), "--until", str(until),
            "--format", "{{json .}}",
        ],
        60,
    )  # fmt: skip
    if out is None:
        return None
    events = []
    for line in out.splitlines():
        e = json.loads(line)
        attrs = e.get("Actor", {}).get("Attributes", {})
        if is_infra(attrs.get("io.kubernetes.pod.namespace", ""), attrs.get("name", "")):
            continue
        events.append(f"{e['Type']} {e['Action'].split(':')[0]}")
    return events


def vm_load5() -> float | None:
    out = run([RDCTL, "shell", "cat", "/proc/loadavg"], 30)
    try:
        return float(out.split()[1]) if out else None
    except (IndexError, ValueError):
        return None


def busy_reasons(since: int, until: int) -> list[str]:
    """Why Rancher is in use right now; empty when it is idle."""
    reasons = [f"docker client running: {c}" for c in docker_clients()]

    containers = workload_containers()
    if containers is None:
        # Nothing more can be learned, and a daemon that is not answering is probably starting.
        return [*reasons, "docker daemon not answering"]
    if containers:
        reasons.append(f"workload containers running: {', '.join(containers)}")

    events = workload_events(since, until)
    if events is None:
        reasons.append("docker events unreadable")
    elif events:
        reasons.append(f"{len(events)} docker events since last check: {', '.join(sorted(set(events)))}")

    load = vm_load5()
    if load is None:
        reasons.append("VM load unreadable")
    elif load >= LOAD5_BUSY:
        reasons.append(f"VM 5-minute load {load:.2f} >= {LOAD5_BUSY}")
    return reasons


def read_state(now_up: float) -> dict:
    try:
        state = json.loads(STATE.read_text())
    except (OSError, ValueError):
        return {}
    # A value ahead of the clock was written before a reboot, which restarts the clock.
    if state.get("idle_since", 0) > now_up:
        state.pop("idle_since")
    return state


def write_state(state: dict) -> None:
    STATE.parent.mkdir(parents=True, exist_ok=True)
    tmp = STATE.with_suffix(".tmp")
    tmp.write_text(json.dumps(state))
    tmp.replace(STATE)


def main() -> int:
    ap = argparse.ArgumentParser(description="Quit Rancher Desktop once it has been idle.")
    ap.add_argument("--idle-minutes", type=float, default=30, help="idle time before quitting (default 30)")
    ap.add_argument("--dry-run", action="store_true", help="report the signals and idle clock, change nothing")
    args = ap.parse_args()

    now_up = time.clock_gettime(time.CLOCK_UPTIME_RAW)
    now = int(time.time())

    if not app_running():
        if args.dry_run:
            print("Rancher Desktop is not running.")
        else:
            STATE.unlink(missing_ok=True)
        return 0

    state = read_state(now_up)
    since = max(state.get("last_check", now - DEFAULT_LOOKBACK_S), now - MAX_EVENT_LOOKBACK_S)
    reasons = busy_reasons(since, now)

    was_idle = "idle_since" in state
    idle_since = None if reasons else state.get("idle_since", now_up)
    idle_for = 0.0 if idle_since is None else now_up - idle_since
    due = idle_since is not None and idle_for >= args.idle_minutes * 60

    if args.dry_run:
        print("in use:" if reasons else "idle:", *(reasons or ["nothing uses Rancher"]), sep="\n  ")
        print(f"idle for {idle_for / 60:.1f} of {args.idle_minutes:g} minutes: "
              + ("would quit now" if due else "would leave it running"))  # fmt: skip
        return 0

    if due:
        log(f"idle for {idle_for / 60:.0f} minutes, running rdctl shutdown")
        ok = run([RDCTL, "shutdown"], 300) is not None
        log("Rancher Desktop shut down" if ok else "rdctl shutdown failed")
        STATE.unlink(missing_ok=True)
        return 0 if ok else 1

    if reasons and was_idle:
        log(f"in use again, idle clock reset: {'; '.join(reasons)}")
    elif not reasons and not was_idle:
        log(f"idle, quitting in {args.idle_minutes:g} minutes unless something uses it")
    new_state = {"last_check": now}
    if idle_since is not None:
        new_state["idle_since"] = idle_since
    write_state(new_state)
    return 0


if __name__ == "__main__":
    sys.exit(main())
