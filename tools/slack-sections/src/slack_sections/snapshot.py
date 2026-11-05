"""Slack as it stood at the last sync, which is what tells who moved, and the history of earlier ones."""

import json
import os
import time
from dataclasses import dataclass
from pathlib import Path

from .slack import Live
from .util import MUTED, atomic_write


STATE_DIR = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local/state") / "slack-sections"


# Earlier snapshots kept in STATE_DIR/history/<domain>/, one per sync.
HISTORY_KEEP = 100


@dataclass
class Base:
    """Slack as it stood at the last successful pull or apply."""

    sections: dict[str, tuple[str, str]]  # custom section id -> (name, emoji)
    order: list[str]
    assign: dict[str, str]
    notify: dict[str, str]  # conversation -> its level
    names: dict[str, str]
    managed: set[str]  # custom section ids the file listed at that sync
    listed: dict[str, str]  # conversation -> level, for each one the file's level lists named at that sync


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
        # A snapshot from before levels recorded only which conversations were muted.
        notify=data.get("notify") or {c: MUTED for c in data.get("muted", [])},
        names=data["names"],
        managed=set(data["managed"]),
        listed=data.get("listed") or {c: MUTED for c in data.get("muted_listed", [])},
    )


def save_base(domain: str, live: Live, managed: set[str], listed: dict[str, str],
              held: list[tuple[str, str]] | None = None, previous: Base | None = None) -> None:
    """Record `live` as the new snapshot, except for the `held` facts (Slack-side
    changes apply left alone), which keep their value from `previous`. Recording those
    as they are in Slack would make the file look like the side that moved, so the
    next apply would undo them and pull would never write them to the file."""
    STATE_DIR.mkdir(parents=True, exist_ok=True)
    data = {
        "saved_at": time.strftime("%Y-%m-%dT%H:%M:%S%z"),
        "sections": {s.id: [s.name, s.emoji] for s in live.standard},
        "order": [s.id for s in live.standard],
        "assign": dict(live.assignment),  # a copy: held entries are written into it below
        "notify": dict(live.notify),  # a copy, like assign
        "names": live.names,
        "managed": sorted(managed & {s.id for s in live.standard}),
        "listed": listed,
    }
    if previous:
        for kind, key in held or []:
            if kind == "section" and key in previous.sections:
                data["sections"][key] = list(previous.sections[key])
            elif kind == "assign" and key in previous.assign:
                data["assign"][key] = previous.assign[key]
            elif kind == "order":
                data["order"] = previous.order
            elif kind == "notify":
                if key in previous.notify:
                    data["notify"][key] = previous.notify[key]
                else:
                    data["notify"].pop(key, None)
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


def merge_order(file_order: list[str], slack_order: list[str]) -> list[str]:
    """Slack's order for the sections it already has, with each section only the
    file has (one apply has yet to create) placed right after the section it
    follows in the file. This is how a reorder made in the app survives a run
    that also adds a section, in both directions."""
    merged = list(slack_order)
    for i, key in enumerate(file_order):
        if key in merged:
            continue
        before = next((k for k in reversed(file_order[:i]) if k in merged), None)
        merged.insert(merged.index(before) + 1 if before else 0, key)
    return merged
