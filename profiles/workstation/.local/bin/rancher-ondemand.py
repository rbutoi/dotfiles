#!/usr/bin/python3
"""
rancher-ondemand
================
Starts Rancher Desktop the moment something talks to docker, and gets out of the way after.
launchd owns the socket `~/.rd/ondemand.sock` (`dev.radu.rancher-ondemand`) and runs this once
per accepted connection with the connection as stdin/stdout. `DOCKER_HOST` points at that socket
(`.config/fish/conf.d/docker.fish`), so every docker client reaches it, including the ones that
ignore `docker context` (act, testcontainers, editor plugins).

What one connection does:

  1. Ping the real daemon (`~/.rd/docker.sock`). If it answers, copy bytes both ways until it
     hangs up. That is all a warm connection costs: one process start and one `/_ping`.
  2. If it does not answer, start Rancher Desktop (hidden, in the background), wait until the
     daemon answers, then do step 1. The client sits in `connect` the whole time, so the first
     `docker ps` of the day just takes a minute. Nothing is printed: the client would read it as
     part of the HTTP stream.

It is a byte pipe and understands none of the protocol, so hijacked streams (`docker run -it`,
`exec`, `attach`, BuildKit's gRPC session) work as they do on the real socket. Each direction
passes a half-close on, because `echo x | docker run -i ... cat` depends on it.

Why a probe and not "does the socket connect": while Rancher boots, the forwarded socket accepts
connections before the daemon in the VM is up, and a client that gets through then is dropped.

`rancher-idle-quit.py` talks to the real socket, so checking whether Rancher is idle never
starts it. The flip side is that a tool polling docker every few minutes brings Rancher back
after each idle quit. The log names the process behind every cold start
(`~/Library/Logs/rancher-ondemand.log`), so such a tool is easy to find.

inetd-style launchd jobs get the connection as stderr too, so anything printed there reaches the
client. Logging therefore goes to the log file directly.

Standard library only and compatible with the system Python 3.9: launchd runs it with
`/usr/bin/python3`, since `uv run` would add half a second to every connection.
"""

from __future__ import annotations

import fcntl
import os
import socket
import subprocess
import sys
import threading
import time
from datetime import datetime

RD = os.path.expanduser("~/.rd")
UPSTREAM = f"{RD}/docker.sock"
LOCK = f"{RD}/ondemand.lock"
LOG = os.path.expanduser("~/Library/Logs/rancher-ondemand.log")
APP = "Rancher Desktop"
APP_PATTERN = r"Rancher Desktop\.app/Contents/MacOS/Rancher Desktop$"

# Cold start is about a minute; Kubernetes pods coming back make it longer.
START_TIMEOUT_S = 300
# Between two launches while waiting. `open` on an app that is still starting is harmless but
# pointless, and a Rancher that is shutting down needs a moment to exit before it can be started.
RELAUNCH_AFTER_S = 30
POLL_S = 2
SOL_LOCAL, LOCAL_PEERPID = 0, 2  # <sys/un.h>; not exported by Python's socket module


def log(msg: str) -> None:
    with open(LOG, "a") as f:
        f.write(f"{datetime.now().isoformat(timespec='seconds')} [{os.getpid()}] {msg}\n")


def ping() -> bool:
    """True if the daemon behind the real socket answers `GET /_ping`."""
    s = socket.socket(socket.AF_UNIX)
    s.settimeout(3)
    try:
        s.connect(UPSTREAM)
        s.sendall(b"GET /_ping HTTP/1.0\r\n\r\n")
        reply = b""
        while chunk := s.recv(512):
            reply += chunk
        return reply.startswith(b"HTTP/1.") and b" 200 " in reply.split(b"\r\n", 1)[0]
    except OSError:
        return False
    finally:
        s.close()


def sh(cmd: list[str]) -> subprocess.CompletedProcess:
    """Run a helper. Its stdin must not be fd 0, which is the client's connection."""
    return subprocess.run(cmd, stdin=subprocess.DEVNULL, capture_output=True, text=True)


def app_running() -> bool:
    return sh(["pgrep", "-f", APP_PATTERN]).returncode == 0


def launch_app() -> None:
    """Start Rancher Desktop unless it is running. Serialized, so a burst of connections that
    all find it down launches it once."""
    with open(LOCK, "w") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        if not app_running():
            # -g: stay in the background, -j: hidden. Rancher also starts without a window.
            sh(["open", "-g", "-j", "-a", APP])


def peer_description(client: socket.socket) -> str:
    """`pid command` of whoever connected, for the log."""
    try:
        pid = client.getsockopt(SOL_LOCAL, LOCAL_PEERPID)
        cmd = sh(["ps", "-o", "command=", "-p", str(pid)]).stdout.strip()
        return f"{pid} {cmd[:200]}"
    except OSError:
        return "unknown client"


def wait_for_daemon(client: socket.socket) -> bool:
    if ping():
        return True
    started = time.monotonic()
    log(f"daemon down, starting {APP} for: {peer_description(client)}")
    last_launch = -RELAUNCH_AFTER_S
    while time.monotonic() - started < START_TIMEOUT_S:
        now = time.monotonic() - started
        if now - last_launch >= RELAUNCH_AFTER_S and not app_running():
            launch_app()
            last_launch = now
        time.sleep(POLL_S)
        if ping():
            log(f"daemon up after {time.monotonic() - started:.0f}s")
            return True
    log(f"gave up after {START_TIMEOUT_S}s, daemon still down")
    return False


def pump(src: socket.socket, dst: socket.socket) -> None:
    """Copy until `src` closes, then pass the half-close on."""
    try:
        while chunk := src.recv(256 * 1024):
            dst.sendall(chunk)
    except OSError:
        pass
    finally:
        try:
            dst.shutdown(socket.SHUT_WR)
        except OSError:
            pass


def main() -> int:
    client = socket.socket(fileno=0)
    # fd 2 is the connection (see the docstring), so nothing may be printed to it.
    os.close(1)
    os.close(2)
    sys.stdout = sys.stderr = open(os.devnull, "w")

    try:
        if not wait_for_daemon(client):
            return 1
        up = socket.socket(socket.AF_UNIX)
        up.connect(UPSTREAM)
    except OSError as e:
        log(f"cannot reach the daemon: {e}")
        return 1

    threading.Thread(target=pump, args=(client, up), daemon=True).start()
    # The daemon hanging up ends the connection; the other direction is a daemon thread that
    # dies with the process, which is what closes the client's side.
    pump(up, client)
    return 0


if __name__ == "__main__":
    sys.exit(main())
