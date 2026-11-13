"""Process helpers, colours and small helpers shared by every module."""

import math
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path
from typing import NoReturn


# Everything slow is a subprocess, so threads are enough to overlap them.
POOL = ThreadPoolExecutor(max_workers=8)

TTY = sys.stdout.isatty()


def _c(code: str) -> str:
    return code if TTY else ""


RESET = _c("\033[0m")
BOLD = _c("\033[1m")
DIM = _c("\033[2m")
RED = _c("\033[31m")
GREEN = _c("\033[32m")
YELLOW = _c("\033[33m")
BLUE = _c("\033[34m")


def die(msg: str) -> NoReturn:
    print(f"{RED}git_prune_branches: {msg}{RESET}", file=sys.stderr)
    sys.exit(1)


def run(args: list[str], cwd: Path, check: bool = True, stdin: str | None = None) -> subprocess.CompletedProcess:
    p = subprocess.run(args, cwd=cwd, capture_output=True, text=True, input=stdin)
    if check and p.returncode != 0:
        die(f"{' '.join(args)} failed: {p.stderr.strip()}")
    return p


def chunks(items: list, size: int) -> list[list]:
    """`items` in near-equal chunks of at most `size`, so no one chunk is the straggler."""
    n = math.ceil(len(items) / size) if items else 0
    return [items[i::n] for i in range(n)]


def plural(n: int, noun: str) -> str:
    return f"{n} {noun}{'' if n == 1 else 's'}"


def span(seconds: int) -> str:
    """A length of time in its largest whole unit: "45 seconds", "30 minutes", "2 hours", "3 days"."""
    for unit, size in (("day", 86400), ("hour", 3600), ("minute", 60)):
        if seconds >= size:
            return plural(seconds // size, unit)
    return plural(seconds, "second")
