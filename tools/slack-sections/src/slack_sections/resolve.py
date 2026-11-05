"""Turning the file's channel and section references into Slack IDs."""

from .config import Config, normalize_ref
from .slack import Live
from .snapshot import Base
from .util import ID_RE


def is_live_key(key: str) -> bool:
    """A section key naming a section that exists in Slack (see match_sections)."""
    return not key.startswith(("new:", "gone:"))


class Resolver:
    def __init__(self, live: Live, base: Base | None):
        self.live = live
        self.base_names = base.names if base else {}
        self.by_name = {n: i for i, n in live.names.items()}
        self.base_by_name = {n: i for i, n in self.base_names.items()}
        self.known = set(live.names) | {c for s in live.standard for c in s.channel_ids}

    def resolve(self, ref: str) -> str | None:
        """A ref you are in (or a DM in a section) -> its ID."""
        cid = self._cid(ref, self.by_name)
        return cid if cid in self.known else None

    def ids(self, refs: list[str]) -> set[str]:
        return {c for r in refs if (c := self.resolve(r))}

    def listed(self, levels: dict[str, list[str]]) -> dict[str, str]:
        """Each conversation the file's level lists name -> that list's level."""
        return {cid: level for level, refs in levels.items() for cid in self.ids(refs)}

    def without(self, refs: list[str], cid: str) -> list[str]:
        return [r for r in refs if self.resolve(r) != cid]

    @staticmethod
    def _cid(ref: str, by_name: dict[str, str]) -> str | None:
        r = normalize_ref(ref)
        return r if ID_RE.fullmatch(r) else by_name.get(r)

    def departed(self, ref: str) -> bool:
        """A ref to a conversation you were in at the last sync and are not now."""
        cid = self._cid(ref, self.base_by_name)
        return cid is not None and cid in self.base_names and cid not in self.known

    def label(self, cid: str) -> str:
        name = self.live.names.get(cid) or self.base_names.get(cid)
        if not name:
            return cid
        return name if cid in self.live.mpims else f"#{name}"


def match_sections(cfg: Config, live: Live, base: Base | None) -> list[str]:
    """Each config section's key: a live section ID, "new:<name>", or "gone:<id>"."""
    live_ids = {s.id for s in live.standard}
    keys = [""] * len(cfg.sections)
    used: set[str] = set()
    for i, cs in enumerate(cfg.sections):
        if cs.id and cs.id in live_ids:
            keys[i] = cs.id
            used.add(cs.id)
    for i, cs in enumerate(cfg.sections):
        if keys[i]:
            continue
        if cs.id and base and cs.id in base.sections:
            keys[i] = f"gone:{cs.id}"  # deleted in Slack since the last sync
            continue
        by_name = [s.id for s in live.standard if s.name == cs.name and s.id not in used]
        if len(by_name) == 1:
            keys[i] = by_name[0]
            used.add(by_name[0])
        else:
            keys[i] = f"new:{cs.name}"
    return keys
