"""What removing a worktree would lose: uncommitted work, ignored files, processes inside it."""

import shutil
import subprocess
from fnmatch import fnmatch
from pathlib import Path

from .util import plural, run


# Basename globs for ignored files a build or install recreates. `.npmrc` and
# `.env*` are deliberately absent: those can hold a token that exists nowhere else.
REGENERABLE = (
    "node_modules", ".venv", "venv", "__pycache__", "*.pyc", ".pytest_cache", ".ruff_cache",
    ".mypy_cache", ".cache", "dist", "build", ".build", "out", "target", "bin", "temp", ".work",
    "coverage", ".next", ".turbo", "*.tsbuildinfo", ".DS_Store", "uv.lock",
    ".rush", "rush-logs", "cdk.out",
)


def cwd_holders() -> dict[str, list[str]] | None:
    """Process list per cwd; None when lsof is missing, which `in_use` reads as "in use"."""
    if not shutil.which("lsof"):
        return None
    p = subprocess.run(["lsof", "-w", "-a", "-d", "cwd", "-Fpcn"], capture_output=True, text=True)
    holders: dict[str, list[str]] = {str(Path.cwd().resolve()): ["this shell"]}
    pid = cmd = ""
    for line in p.stdout.splitlines():
        tag, val = line[:1], line[1:]
        if tag == "p":
            pid = val
        elif tag == "c":
            cmd = val
        elif tag == "n":
            holders.setdefault(val, []).append(f"{cmd}[{pid}]")
    return holders


def in_use(path: Path, holders: dict[str, list[str]] | None) -> list[str]:
    if holders is None:
        return ["unknown processes (no lsof to check)"]
    p = path.resolve()
    return [h for cwd, hs in holders.items() if Path(cwd).is_relative_to(p) for h in hs]


def unsaved(path: Path, extra: list[str]) -> tuple[str, str]:
    """What removing this worktree would lose: (uncommitted work, ignored files), "" for each that is empty."""
    # `matching` reports each ignored path at the level its pattern matched, so a
    # lone `.npmrc` shows as itself rather than as its untracked parent directory.
    raw = iter(run(["git", "status", "--porcelain", "-z", "--ignored=matching", "-uall"], path,
                   check=False).stdout.split("\0"))
    entries = []
    for e in raw:
        if e:
            entries.append(e)
            if "R" in e[:2] or "C" in e[:2]:
                next(raw, None)  # a rename or copy is followed by its original path
    changed = [e for e in entries if not e.startswith("!! ")]
    dirty = ""
    if changed:
        untracked = sum(e.startswith("?? ") for e in changed)
        tracked = len(changed) - untracked
        added = deleted = 0
        # Untracked files have no diff to count lines of; they are counted by file only.
        for line in run(["git", "diff", "HEAD", "--numstat"], path, check=False).stdout.splitlines():
            a, d, _ = line.split("\t", 2)
            if a != "-":  # binary files report "-"
                added, deleted = added + int(a), deleted + int(d)
        parts = ([f"{plural(tracked, 'file')} +{added} -{deleted}"] if tracked else []) + \
                ([f"{untracked} untracked"] if untracked else [])
        dirty = ", ".join(parts)
    precious = [p for p in (e[3:].rstrip("/") for e in entries if e.startswith("!! "))
                if not any(fnmatch(Path(p).name, g) for g in REGENERABLE)
                and not any(fnmatch(p, g) for g in extra)]
    more = f" and {len(precious) - 5} more" if len(precious) > 5 else ""
    return dirty, ", ".join(precious[:5]) + more
