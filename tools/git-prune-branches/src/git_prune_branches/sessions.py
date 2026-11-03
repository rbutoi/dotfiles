"""The Claude Code session behind a worktree or branch, traced through its transcripts."""

import json
import os
import re
import shutil
import subprocess
from dataclasses import dataclass
from functools import cache
from pathlib import Path

from .repo import Repo
from .util import POOL


CLAUDE_PROJECTS = Path(os.environ.get("CLAUDE_CONFIG_DIR") or Path.home() / ".claude") / "projects"


@dataclass
class Origin:
    sessions: list[tuple[str, str]]  # (id, title) of the newest few sessions behind a row
    total: int  # how many there are
    task: str = ""  # for a subagent, what it was asked to do, as its parent described it


@cache
def transcript_title(transcript: Path) -> str:
    """A session's title: the one the user gave it, else the generated one, else the start of its id."""
    # The title is a record repeated through the transcript, so the tail has the current one; a transcript
    # too short or too new to have it there is read whole.
    last: dict[str, str] = {}
    try:
        size = transcript.stat().st_size
        with open(transcript, "rb") as f:
            for start in (max(0, size - 262144), 0):
                f.seek(start)
                for line in f.read().decode(errors="replace").splitlines():
                    for kind in ("custom-title", "ai-title"):
                        if f'"type":"{kind}"' in line.replace('"type": "', '"type":"'):
                            last[kind] = line
                if last or start == 0:
                    break
    except OSError:
        pass
    for kind, key in (("custom-title", "customTitle"), ("ai-title", "aiTitle")):
        if kind in last:
            try:
                return json.loads(last[kind])[key]
            except (ValueError, KeyError):
                pass
    return transcript.stem[:8]


def project_dir(path: Path) -> Path:
    """Where Claude Code keeps the sessions started in `path`: its name with every character outside [A-Za-z0-9] a `-`."""
    return CLAUDE_PROJECTS / re.sub(r"[^a-zA-Z0-9]", "-", str(path))


def newest_first(transcripts) -> list[Path]:
    return sorted(transcripts, key=lambda t: t.stat().st_mtime, reverse=True)


Sessions = dict[str, set[Path]]  # a value found in transcripts, to the sessions whose records have it


def scan_transcripts(roots: list[Path], pattern: str) -> Sessions:
    """Each distinct value that the regex's group captures in records under `roots`, with the sessions it is in.

    One `rg` pass answers for every row at once; a pass per row would read the transcripts, hundreds of
    megabytes of them, once each. Needs `rg`, and finds nothing without it."""
    if not (rg := shutil.which("rg")) or not roots:
        return {}
    out = subprocess.run([rg, "-o", "-N", "--no-messages", "--with-filename", "--glob", "*.jsonl", "-r", "$1",
                          pattern, "--", *map(str, roots)], capture_output=True, text=True).stdout
    found: Sessions = {}
    # Every record repeats its pair; the set keeps one of each.
    for line in set(out.splitlines()):
        file, _, value = line.partition(":")
        path = Path(file)
        # A subagent's transcript is `<session>/subagents/agent-<id>.jsonl`; its session is the directory above.
        found.setdefault(value, set()).add(path.parent.parent.with_suffix(".jsonl") if "subagents" in path.parts else path)
    return found


def load_sessions(repo: Repo) -> tuple[Sessions, Sessions]:
    """(sessions by working directory, sessions by git branch) over the repo's projects, searched concurrently."""
    roots = [d for d in CLAUDE_PROJECTS.glob(f"{project_dir(repo.root).name}*") if d.is_dir()]
    by_cwd = POOL.submit(scan_transcripts, roots, r'"cwd":"([^"]*)"')
    by_branch = POOL.submit(scan_transcripts, roots, r'"gitBranch":"([^"]*)"')
    return by_cwd.result(), by_branch.result()


def agent_origin(name: str) -> Origin | None:
    """The session that spawned an `agent-<hex>` worktree or `worktree-agent-<hex>` branch, from the subagent's metadata."""
    m = re.fullmatch(r"(?:worktree-)?agent-([0-9a-f]+)", name)
    meta = next(CLAUDE_PROJECTS.glob(f"*/*/subagents/agent-{m[1]}.meta.json"), None) if m else None
    if not meta:
        return None
    session = meta.parent.parent
    try:
        task = json.loads(meta.read_text()).get("description", "")
    except (OSError, ValueError):
        task = ""
    return Origin([(session.name, transcript_title(session.with_suffix(".jsonl")))], 1, task)


def find_origin(sessions: tuple[Sessions, Sessions], path: Path | None, branch: str | None) -> Origin | None:
    """The Claude Code sessions behind a worktree (`path`) or a branch with none, if their transcripts remain."""
    for name in (path.name if path else "", branch or ""):
        if origin := agent_origin(name):
            return origin
    by_cwd, by_branch = sessions
    transcripts: list[Path] = []
    if path:
        own = project_dir(path)
        transcripts = newest_first(own.glob("*.jsonl")) if own.is_dir() else []
        if not transcripts:
            # Started from the repo itself and moved in (`EnterWorktree`): every record names its directory.
            transcripts = newest_first(set().union(*(files for cwd, files in by_cwd.items()
                                                     if cwd == str(path) or cwd.startswith(f"{path}/"))))
    elif branch:
        transcripts = newest_first(by_branch.get(branch, ()))
    return Origin([(t.stem, transcript_title(t)) for t in transcripts[:3]], len(transcripts)) if transcripts else None


def origin_notes(o: Origin) -> tuple[str, list[str]]:
    """(the row's one-line note, the lines `-v` adds) for a row's sessions."""
    note = f'session "{o.sessions[0][1]}"' + (f" +{o.total - 1} earlier" if o.total > 1 else "")
    more = ([f"task: {o.task}"] if o.task else []) + [f"claude --resume {o.sessions[0][0]}"] + \
        [f'earlier: "{title}" · {sid[:8]}' for sid, title in o.sessions[1:]]
    return note, more
