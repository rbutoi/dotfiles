"""Shared by display-font and rex-settings: finding the rex CLI, running a client action, and
reading the app's preferences. Standard library only, so any script can import it whatever its
own header declares (Python puts a script's directory first on sys.path).

A helper that needs a mapping keeps it in a .toml of the same name beside it. Shell helpers
do not import this module and repeat its CLI lookup.
"""

import os
import plistlib
import shutil
import subprocess
from functools import cache
from pathlib import Path

HOME = Path.home()
PREFS_DOMAIN = "com.superlogical.rex"
SOCKET = Path(os.environ.get("REX_SOCKET") or HOME / "Library/Application Support/rex/server.sock")
APP_REX = HOME / (
    "Library/Application Support/com.superlogical.rex/RexServer/Versions/Current"
    "/Rex Server.app/Contents/MacOS/rex"
)


@cache
def rex_bin() -> str:
    """The rex CLI: $REX_BIN, else `rex` on PATH, else the copy inside the app."""
    return os.environ.get("REX_BIN") or shutil.which("rex") or str(APP_REX)


def server_up() -> bool:
    return SOCKET.exists()


def rex_do(action: str, **args: object) -> tuple[bool, str]:
    """Run a client action, e.g. rex_do("client.setting.interface.appearance.tint", value=True).

    Returns (ok, stderr). Always pass `value` for a setting: a client setting action called
    without one does not report the current value, it moves to the next choice (or toggles),
    so a bare call is a write. Booleans go out as true/false, which the actions expect.
    --autostart=false so this never starts a Rex server by itself.
    """
    argv = [rex_bin(), "--autostart=false", "do", action]
    for key, value in args.items():
        text = str(value).lower() if isinstance(value, bool) else str(value)
        argv.append(f"{key}={text}")
    done = subprocess.run(argv, capture_output=True, text=True)
    return done.returncode == 0, done.stderr.strip()


def read_prefs() -> dict:
    """The app's preferences (macOS user defaults for its domain) as a dict."""
    exported = subprocess.run(
        ["defaults", "export", PREFS_DOMAIN, "-"], capture_output=True, check=True
    ).stdout
    return plistlib.loads(exported)
