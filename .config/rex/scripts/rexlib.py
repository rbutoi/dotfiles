"""Shared by the Rex helper scripts beside it (display-font, rex-settings): the pieces each
would otherwise copy, namely finding the `rex` CLI and telling the running app to do something.

Standard library only, so any script can import it whatever dependencies its own header
declares. Python puts a script's directory first on sys.path, so `import rexlib` works from a
sibling script without packaging.

Layout these helpers follow (config dir is ~/.config/rex):
  init.lua                what Rex reads: key bindings, actions, and which helpers it starts
  settings.toml           the app's Settings, as data; applied by scripts/rex-settings
  themes/                 colour files that rex-settings imports into the app
  scripts/                helpers, each opening with a design docstring
    rexlib.py             this module
    rex-settings          applies settings.toml and the theme files
    display-font[.toml]   text size per display; a loop Rex starts from init.lua
    claude-resume         bound by init.lua
    lowpower-cursor-shader.sh   a POSIX sh watcher run by a LaunchAgent; its plist names this
                          path, so after moving it run `lowpower-cursor-shader.sh install`
A helper that needs a mapping keeps it in a .toml of the same name beside it. Shell helpers
do not use this module and repeat its CLI lookup.
"""

import os
import shutil
import subprocess
from pathlib import Path

HOME = Path.home()
SOCKET = HOME / "Library/Application Support/rex/server.sock"
APP_REX = HOME / (
    "Library/Application Support/com.superlogical.rex/RexServer/Versions/Current"
    "/Rex Server.app/Contents/MacOS/rex"
)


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
