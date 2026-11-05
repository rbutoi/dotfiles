"""Slack as it stood at the last sync, which is what tells who moved, and the history of earlier ones."""

import json
import os
import time
from dataclasses import dataclass
from pathlib import Path

from .slack import Live
from .util import atomic_write


STATE_DIR = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local/state") / "slack-sections"


# Earlier snapshots kept in STATE_DIR/history/<domain>/, one per sync.
HISTORY_KEEP = 100


@dataclass
class Base:
    """Slack as it stood at the last successful pull or apply."""

    sections: dict[str, tuple[str, str]]  # custom section id -> (name, emoji)
    order: list[str]
    assign: dict[str, str]
    muted: set[str]
    names: dict[str, str]
    managed: set[str]  # custom section ids the file listed at that sync
    muted_listed: set[str]  # conversations the file's `muted` listed at that sync


def base_path(domain: str) -> Path:
    return STATE_DIR / f"{domain}.json"


def load_base(domain: str) -> Base | None:
    try:
        data = json.loads(base_path(domain).read_text())
    except FileNotFoundError:
        return None
    return Base(
        sections={k: (v[0], v[1]) for k, v in data["sections"].items()},
        order=data["order"],
        assign=data["assign"],
        muted=set(data["muted"]),
        names=data["names"],
        managed=set(data["managed"]),
        muted_listed=set(data.get("muted_listed", [])),
    )


def save_base(domain: str, live: Live, managed: set[str], muted_listed: set[str]) -> None:
    STATE_DIR.mkdir(parents=True, exist_ok=True)
    data = {
        "saved_at": time.strftime("%Y-%m-%dT%H:%M:%S%z"),
        "sections": {s.id: [s.name, s.emoji] for s in live.standard},
        "order": [s.id for s in live.standard],
        "assign": live.assignment,
        "muted": sorted(live.muted),
        "names": live.names,
        "managed": sorted(managed & {s.id for s in live.standard}),
        "muted_listed": sorted(muted_listed),
    }
    path = base_path(domain)
    if path.exists():
        # Keep earlier snapshots, so the sidebar as it stood before a run can
        # still be looked up after the run has overwritten the current one.
        history = STATE_DIR / "history" / domain
        history.mkdir(parents=True, exist_ok=True)
        stamp = time.strftime("%Y%m%dT%H%M%S", time.localtime(path.stat().st_mtime))
        os.replace(path, history / f"{stamp}.json")
        for old in sorted(history.glob("*.json"))[:-HISTORY_KEEP]:
            old.unlink()
    atomic_write(path, json.dumps(data, indent=1, sort_keys=True) + "\n")


def fact_status(desired: object, live: object, base: object, have_base: bool) -> str:
    """The table in the package docstring, for one fact."""
    if desired == live:
        return "same"
    if have_base and live != base:
        return "drift" if desired == base else "conflict"
    return "edit"
