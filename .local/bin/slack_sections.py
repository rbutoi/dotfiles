#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["tomlkit>=0.13", "truststore>=0.10"]
# ///
"""
Slack Sections
==============
Manage a Slack sidebar (custom sections, which channel sits in which section,
which channels are muted, which to leave) as a TOML file, and keep the file and
Slack converging on each other.

    slack_sections.py login myteam          # store a session token + cookie in the Keychain
    slack_sections.py pull                  # Slack -> TOML (shows the file diff, asks before writing)
    slack_sections.py plan                  # TOML -> Slack, printed only
    slack_sections.py apply                 # TOML -> Slack, after one yes to the whole plan

`apply` prints every change as a before -> after table, grouped by what kind of
change it is (sections, moves, mutes, leaves, deletes) with a count for each,
and changes nothing in Slack without a single yes to all of it. One question
over a table you can read, rather than a question per change: a run of prompts
trains you to answer `y` without reading, which is how a whole sidebar gets
muted by accident. `apply` refuses to run without a terminal to ask on.

The APIs
--------
Sections and muting have no public API. This uses the internal methods Slack's
own web client calls, which only answer a browser *session*: an `xoxc-` token
plus the `d` cookie it is bound to. Everything else (listing conversations,
leaving) is the public Web API, which accepts the same session.

    users.channelSections.list                    sections, their order, their channels
    users.channelSections.create                  name, emoji, [next_channel_section_id]
    users.channelSections.set                     channel_section_id, name, emoji, [next_...]
    users.channelSections.delete                  channel_section_id
    users.channelSections.channels.bulkUpdate     insert / remove: JSON [{channel_section_id, channel_ids}]
    users.prefs.get                               prefs.all_notifications_prefs (a JSON string)
    users.prefs.setNotifications                  name=muted, value, global=false, channel_id
    users.conversations, conversations.leave      public

Quirks that shape the code, as observed by other clients of these endpoints
(tammersaleh/slack-cli, Yannicked/NoSlacking, jacobwgillespie/slack-inbox):

  - `set` clears any key it is not sent, so name and emoji always travel together.
  - `create` answers invalid_arguments without an `emoji` key; an empty one is fine.
  - Emoji are bare names (`robot_face`), never `:robot_face:`. One wrapping pair of
    colons is stripped from the config so either spelling works.
  - Writes answer `{"ok": true}` whether or not anything changed, and `list` can lag
    a write. So `apply` re-reads Slack afterwards, retrying for a few seconds, and
    reports what has not shown up yet rather than trusting the write.
  - `list` paginates by cursor and has been seen returning the same sections with a
    fresh cursor forever; pages stop when one brings nothing new.
  - `bulkUpdate` refuses to insert into a built-in section (Channels, Direct
    messages, External connections, ...) with cannot_modify_special_sections,
    though a `remove` sent in the same call still takes effect.
    Those sections hold whatever no custom section claims, so moving a channel
    back to one is only a `remove` from the custom section holding it.
  - Section ordering via `next_channel_section_id` (a section sits directly above
    the one it names) is how the web client drags sections; nobody documents it,
    so `manage_order` is off unless the config turns it on, and the post-apply
    re-read is what says whether it took.

Credentials
-----------
The token and cookie together are the whole browser session: anything holding
them can act as you in that workspace, DMs included. They live only in the login
Keychain (service "slack-sections", accounts "<domain>:token" / "<domain>:cookie"),
are entered at `security`'s own hidden prompt so they never pass through argv or
shell history, and are never written to disk or printed. SLACK_SECTIONS_TOKEN and
SLACK_SECTIONS_COOKIE override the Keychain for a single run.

To find them, open https://app.slack.com/client in a browser signed in to the
workspace, then in devtools:

    token:   Console ->
             Object.values(JSON.parse(localStorage.localConfig_v2).teams)
                   .map(t => [t.domain, t.token])
             and take the xoxc- token for the workspace's domain
    cookie:  Application -> Cookies -> https://app.slack.com -> `d` (starts xoxd-).
             Devtools shows it %-escaped, and it must go out that way: its
             base64 `+`, `/` and `=` would otherwise be misread by Slack.
             Either form works here, because connect() re-escapes it, which
             also covers devtools' "show URL-decoded" checkbox being on.

A session token expires when Slack signs the browser session out; `invalid_auth`
means run `login` again.

TLS goes through `truststore`, i.e. the macOS keychain's trust settings, because
uv's bundled Python does not trust the corporate TLS-inspection root and fails
every request with CERTIFICATE_VERIFY_FAILED.

The file
--------
    workspace = "myteam.slack.com"
    manage_order = false     # true: [[section]] order is the sidebar order
    muted = ["github-status"]    # mute these, whatever their section says
    unmuted = []                 # unmute these, whatever their section says
    leave = ["triage-old-incident"]
    unsectioned = ["random"]     # Slack's built-in Channels section

    [[section]]
    id = "L0123ABCD"         # written by `pull`; leave it out for a new section
    name = "Bots and alerts"
    emoji = "robot_face"
    mute = true              # optional: mute (or with false, unmute) all of these
    channels = ["github-status", "C0B1USRTYKV"]

Channels are named without `#`, or by ID (which survives a rename and is the
only handle a DM has). A channel may appear in one place only.

What the file manages, and what it leaves alone:

  - Sections are matched to Slack by `id`, then by exact name. One with neither is
    created. A section Slack has that the file never listed is left alone; one the
    file *did* list at the last sync and no longer does is deleted (its channels fall
    back to Channels). Renaming is editing `name` under a kept `id`.
  - A channel listed under a section is moved there. A channel Slack has in a section
    the file manages, but which the file no longer lists anywhere, goes back to
    Channels. Channels in unmanaged sections stay put.
  - Muting is managed only where the file says something: `muted`/`unmuted`, or
    the `mute` of the section the file lists it in. A channel with neither is
    never muted or unmuted, with one exception: taking a channel out of `muted`
    unmutes it, rather than leaving it muted with nothing in the file saying so.
  - `leave` leaves channels you are in. Leaving is the one change you cannot undo
    from here (a private channel needs a re-invite), so it is offered one channel
    at a time, and a channel listed there is never moved or muted on the way out.
  - A channel shared with another organization (Slack Connect) always sits in
    Slack's External connections section, so its owner can tell at a glance
    that people outside the company read it. The file cannot place one in a
    section, and one found in a section the file manages is moved back. Its
    mute is managed like any other channel's.

Eventual consistency
--------------------
Both directions run against a snapshot of Slack as it stood at the last
successful pull or apply, kept in ${XDG_STATE_HOME:-~/.local/state}/slack-sections/<domain>.json.
Each sync moves the previous one to history/<domain>/<when it was taken>.json
beside it (the last 100 are kept), so what the sidebar looked like before a run,
mutes included, stays on record after the run.
That snapshot is what turns "the file and Slack disagree" into "who moved":

                         file == snapshot          file != snapshot
    Slack == snapshot    in sync                   you edited the file: apply pushes it
    Slack != snapshot    Slack changed: pull       both changed: a conflict; pull keeps
                         adopts it, apply leaves   the file's side and says so, apply
                         it alone (drift)          pushes the file's side

So `apply` never silently reverts something done in the Slack client since the
last sync (it reports it as drift and points at `pull`), and `pull` never
overwrites an edit you have not applied yet. Declining a change at the prompt
leaves the file ahead of Slack, and the next `apply` offers it again. Run
either in any order, as often as you like: each pass moves the two closer and
neither undoes the other's work.

A channel the snapshot never saw (one joined since the last sync) has no
Slack-side change to conflict with, so where the file puts it counts as an edit.

Without a snapshot (the first run), there is nothing to tell the sides apart:
`apply` treats every difference as an edit to push, and `pull` treats every
difference as Slack's, after asking whether to overwrite the file.

`pull` rewrites the file in place with tomlkit, so comments and key order in it
survive. A channel list it changes is rewritten whole, which drops comments
*inside* that one array; existing entries keep their order and new ones are
appended. It writes through a symlink to the real file (this lives in a dotfiles
repo), not over the link.
"""

from __future__ import annotations

import argparse
import difflib
import getpass
import json
import os
import re
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request
from dataclasses import dataclass, field
from functools import cached_property
from pathlib import Path
from typing import Any, NoReturn

import tomlkit
import truststore
from tomlkit.items import AoT, Table

truststore.inject_into_ssl()

KEYCHAIN_SERVICE = "slack-sections"
CONFIG_DIR = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config") / "slack-sections"
STATE_DIR = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local/state") / "slack-sections"

# The assignment of a channel that is in no custom section: Slack's built-in
# Channels section (or Direct messages, for a DM).
UNSECTIONED = "@unsectioned"
ID_RE = re.compile(r"[CDG][A-Z0-9]{8,}")
# How long `apply` waits for Slack's reads to catch up with its writes.
VERIFY_DELAYS = (0, 2, 5, 10)
# Earlier snapshots kept in STATE_DIR/history/<domain>/, one per sync.
HISTORY_KEEP = 100


def die(msg: str) -> NoReturn:
    print(f"slack_sections: {msg}", file=sys.stderr)
    sys.exit(1)


def normalize_domain(workspace: str) -> str:
    workspace = workspace.strip().removeprefix("https://").rstrip("/")
    return workspace if "." in workspace else f"{workspace}.slack.com"


def normalize_emoji(emoji: str) -> str:
    if len(emoji) >= 3 and emoji.startswith(":") and emoji.endswith(":"):
        return emoji[1:-1]
    return emoji


# --- Slack ---------------------------------------------------------------------


class SlackError(Exception):
    def __init__(self, method: str, error: str):
        super().__init__(f"{method}: {error}")
        self.error = error


class Slack:
    def __init__(self, domain: str, token: str, cookie: str):
        self.base = f"https://{domain}/api/"
        self.token = token
        self.cookie = cookie

    def call(self, method: str, **params: str) -> dict[str, Any]:
        body = urllib.parse.urlencode({"token": self.token, **params}).encode()
        for _ in range(6):
            request = urllib.request.Request(
                self.base + method,
                data=body,
                headers={
                    "Cookie": f"d={self.cookie}",
                    "Content-Type": "application/x-www-form-urlencoded",
                },
            )
            try:
                with urllib.request.urlopen(request, timeout=30) as response:
                    payload = json.load(response)
            except urllib.error.HTTPError as e:
                if e.code == 429:
                    time.sleep(int(e.headers.get("Retry-After") or 5))
                    continue
                raise SlackError(method, f"HTTP {e.code}") from e
            if payload.get("ok"):
                return payload
            if payload.get("error") == "ratelimited":
                time.sleep(5)
                continue
            raise SlackError(method, payload.get("error", "unknown_error"))
        raise SlackError(method, "ratelimited")


def keychain_get(account: str) -> str | None:
    result = subprocess.run(
        ["security", "find-generic-password", "-s", KEYCHAIN_SERVICE, "-a", account, "-w"],
        capture_output=True,
        text=True,
    )
    return result.stdout.strip() or None if result.returncode == 0 else None


def connect(domain: str) -> Slack:
    token = os.environ.get("SLACK_SECTIONS_TOKEN") or keychain_get(f"{domain}:token")
    cookie = os.environ.get("SLACK_SECTIONS_COOKIE") or keychain_get(f"{domain}:cookie")
    if not token or not cookie:
        die(f"no credentials for {domain}; run: slack_sections.py login {domain}")
    cookie = urllib.parse.quote(urllib.parse.unquote(cookie.strip()), safe="")
    return Slack(domain, token.strip(), cookie)


@dataclass
class Section:
    id: str
    name: str
    emoji: str
    type: str  # "standard" for custom sections; channels, direct_messages, stars, ...
    channel_ids: list[str]
    next_id: str


@dataclass
class Live:
    """Slack's side, read fresh."""

    sections: list[Section]  # sidebar order, top first
    names: dict[str, str]  # conversations you are in (channels, group DMs): id -> name
    mpims: set[str]
    muted: set[str]
    external: set[str]  # shared with another organization (Slack Connect)

    # A Live is never changed after fetch_live, so these are computed once.
    @cached_property
    def standard(self) -> list[Section]:
        return [s for s in self.sections if s.type == "standard"]

    @cached_property
    def by_id(self) -> dict[str, Section]:
        return {s.id: s for s in self.sections}

    def section(self, sid: str) -> Section | None:
        return self.by_id.get(sid)

    @cached_property
    def assignment(self) -> dict[str, str]:
        """Every known conversation -> the custom section holding it, or UNSECTIONED."""
        assign: dict[str, str] = {}
        for s in self.standard:
            for cid in s.channel_ids:
                assign.setdefault(cid, s.id)
        for cid in self.names:
            assign.setdefault(cid, UNSECTIONED)
        return assign



def sidebar_order(sections: list[Section]) -> list[Section]:
    """Follow the next_channel_section_id chain from the section nothing points at."""
    by_id = {s.id: s for s in sections}
    pointed_at = {s.next_id for s in sections}
    heads = [s for s in sections if s.id not in pointed_at]
    ordered: list[Section] = []
    seen: set[str] = set()
    node = heads[0] if heads else None
    while node and node.id not in seen:
        ordered.append(node)
        seen.add(node.id)
        node = by_id.get(node.next_id)
    return ordered + [s for s in sections if s.id not in seen]


def fetch_sections(slack: Slack) -> list[Section]:
    raw: dict[str, dict[str, Any]] = {}
    cursor = ""
    for _ in range(10):
        page = slack.call("users.channelSections.list", **({"cursor": cursor} if cursor else {}))
        fresh = [s for s in page.get("channel_sections", []) if s["channel_section_id"] not in raw]
        for s in fresh:
            raw[s["channel_section_id"]] = s
        cursor = page.get("cursor") or ""
        if not cursor or not fresh:
            break
    return sidebar_order(
        [
            Section(
                id=s["channel_section_id"],
                name=s.get("name") or "",
                emoji=s.get("emoji") or "",
                type=s.get("type") or "",
                channel_ids=list((s.get("channel_ids_page") or {}).get("channel_ids") or []),
                next_id=s.get("next_channel_section_id") or "",
            )
            for s in raw.values()
        ]
    )


def fetch_live(slack: Slack) -> Live:
    sections = fetch_sections(slack)
    names: dict[str, str] = {}
    mpims: set[str] = set()
    external: set[str] = set()
    cursor = ""
    while True:
        params = {"types": "public_channel,private_channel,mpim", "exclude_archived": "true", "limit": "1000"}
        if cursor:
            params["cursor"] = cursor
        page = slack.call("users.conversations", **params)
        for c in page.get("channels", []):
            names[c["id"]] = c.get("name") or c["id"]
            if c.get("is_mpim"):
                mpims.add(c["id"])
            if c.get("is_ext_shared") or c.get("is_pending_ext_shared"):
                external.add(c["id"])
        cursor = (page.get("response_metadata") or {}).get("next_cursor") or ""
        if not cursor:
            break

    prefs = slack.call("users.prefs.get").get("prefs", {}).get("all_notifications_prefs") or "{}"
    if isinstance(prefs, str):
        prefs = json.loads(prefs)
    muted = {cid for cid, p in (prefs.get("channels") or {}).items() if isinstance(p, dict) and p.get("muted")}
    return Live(sections=sections, names=names, mpims=mpims, muted=muted & set(names), external=external)


# --- snapshot ------------------------------------------------------------------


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


def atomic_write(path: Path, text: str) -> None:
    real = path.resolve()  # through the dotfiles symlink, so the link itself survives
    real.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=real.parent, prefix=f".{real.name}.")
    with os.fdopen(fd, "w") as f:
        f.write(text)
    os.replace(tmp, real)


def is_live_key(key: str) -> bool:
    """A section key naming a section that exists in Slack (see match_sections)."""
    return not key.startswith(("new:", "gone:"))


def fact_status(desired: object, live: object, base: object, have_base: bool) -> str:
    """The table in the module docstring, for one fact."""
    if desired == live:
        return "same"
    if have_base and live != base:
        return "drift" if desired == base else "conflict"
    return "edit"


# --- config --------------------------------------------------------------------


@dataclass
class CfgSection:
    id: str | None
    name: str
    emoji: str
    mute: bool | None
    refs: list[str]
    table: Table


@dataclass
class Config:
    path: Path
    doc: tomlkit.TOMLDocument
    domain: str
    manage_order: bool
    sections: list[CfgSection]
    unsectioned: list[str] | None
    muted: list[str]
    unmuted: list[str]
    leave: list[str]


def str_list(value: object, where: str) -> list[str]:
    if not isinstance(value, list) or not all(isinstance(v, str) for v in value):
        die(f"{where} must be a list of strings")
    return [str(v) for v in value]


def load_config(path: Path) -> Config:
    doc = tomlkit.parse(path.read_text())
    data = doc.unwrap()
    known = {"workspace", "manage_order", "muted", "unmuted", "leave", "unsectioned", "section"}
    for key in set(data) - known:
        print(f"warning: {path}: unknown key {key!r} ignored", file=sys.stderr)
    if not isinstance(data.get("workspace"), str):
        die(f"{path}: `workspace` (e.g. \"myteam.slack.com\") is required")
    sections: list[CfgSection] = []
    aot = doc.get("section")
    for i, table in enumerate(aot if isinstance(aot, AoT) else []):
        t = table.unwrap()
        if not isinstance(t.get("name"), str) or not t["name"]:
            die(f"{path}: section #{i + 1} has no name")
        if "mute" in t and not isinstance(t["mute"], bool):
            die(f"{path}: section {t['name']!r}: mute must be true or false")
        sections.append(
            CfgSection(
                id=t.get("id") or None,
                name=t["name"],
                emoji=normalize_emoji(str(t.get("emoji") or "")),
                mute=t.get("mute"),
                refs=str_list(t.get("channels", []), f"section {t['name']!r} channels"),
                table=table,
            )
        )
    cfg = Config(
        path=path,
        doc=doc,
        domain=normalize_domain(data["workspace"]),
        manage_order=bool(data.get("manage_order", False)),
        sections=sections,
        unsectioned=str_list(data["unsectioned"], "unsectioned") if "unsectioned" in data else None,
        muted=str_list(data.get("muted", []), "muted"),
        unmuted=str_list(data.get("unmuted", []), "unmuted"),
        leave=str_list(data.get("leave", []), "leave"),
    )
    validate(cfg)
    return cfg


def validate(cfg: Config) -> None:
    names = [s.name for s in cfg.sections]
    if dupes := {n for n in names if names.count(n) > 1}:
        die(f"{cfg.path}: duplicate section names: {', '.join(sorted(dupes))}")
    seen: dict[str, str] = {}
    places = [(f"section {s.name!r}", s.refs) for s in cfg.sections]
    places += [("unsectioned", cfg.unsectioned or []), ("leave", cfg.leave)]
    for where, refs in places:
        for ref in refs:
            key = normalize_ref(ref)
            if key in seen:
                die(f"{cfg.path}: {ref!r} is in both {seen[key]} and {where}")
            seen[key] = where
    if both := {normalize_ref(r) for r in cfg.muted} & {normalize_ref(r) for r in cfg.unmuted}:
        die(f"{cfg.path}: in both muted and unmuted: {', '.join(sorted(both))}")


def env_config_path() -> Path | None:
    env = os.environ.get("SLACK_SECTIONS_CONFIG")
    return Path(env).expanduser() if env else None


def default_config_path() -> Path:
    if env := env_config_path():
        return env
    found = sorted(CONFIG_DIR.glob("*.toml")) if CONFIG_DIR.is_dir() else []
    if len(found) == 1:
        return found[0]
    if not found:
        die(f"no config in {CONFIG_DIR}; pass --config, or run pull --workspace <domain> --config <path>")
    die(f"several configs in {CONFIG_DIR} ({', '.join(p.name for p in found)}); pass --config")


# --- resolution ----------------------------------------------------------------


def normalize_ref(ref: str) -> str:
    return ref.strip().lstrip("#")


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


@dataclass
class Desired:
    assign: dict[str, str]  # cid -> section key or UNSECTIONED
    mute: dict[str, bool]
    leave: list[str]
    warnings: list[str] = field(default_factory=list)


def wanted_mute(cid: str, section: str | None, policy: dict[str, bool], muted: set[str], unmuted: set[str],
                base: Base | None) -> bool | None:
    """What the file says a conversation's mute should be, or None when the file
    does not manage it. `section` is where the file puts it; plan and pull both
    decide mutes here so they cannot disagree."""
    if cid in muted:
        return True
    if cid in unmuted:
        return False
    if section in policy:
        return policy[section]
    if base and cid in base.muted_listed:
        return False  # taken out of `muted` since the last sync
    return None


def desired_state(cfg: Config, live: Live, base: Base | None, resolver: Resolver, keys: list[str]) -> Desired:
    warnings: list[str] = []

    def resolve_all(refs: list[str], where: str) -> list[str]:
        out = []
        for ref in refs:
            cid = resolver.resolve(ref)
            if cid:
                out.append(cid)
            elif resolver.departed(ref):
                warnings.append(f"{where}: you are no longer in {ref!r}; pull drops it")
            else:
                warnings.append(f"{where}: {ref!r} is not a conversation you are in (renamed?); skipped")
        return out

    # A conversation being left is neither moved nor muted on the way out.
    leave = [cid for cid in resolve_all(cfg.leave, "leave") if cid in live.names]
    leaving = set(leave)

    assign: dict[str, str] = {}
    for key, cs in zip(keys, cfg.sections):
        for cid in resolve_all(cs.refs, f"section {cs.name!r}"):
            if cid in live.external:
                warnings.append(f"section {cs.name!r}: {resolver.label(cid)} is shared with another organization, "
                                "so it stays in External connections; pull drops it from the file")
                continue
            assign[cid] = key
    for cid in resolve_all(cfg.unsectioned or [], "unsectioned"):
        assign[cid] = UNSECTIONED
    managed = set(filter(is_live_key, keys))
    for cid, sid in live.assignment.items():
        if cid not in assign and sid in managed and cid not in leaving:
            assign[cid] = UNSECTIONED  # dropped from a section the file manages

    # A section Slack deleted sets no mutes: pull drops it from the file.
    policy = {k: cs.mute for k, cs in zip(keys, cfg.sections) if cs.mute is not None and not k.startswith("gone:")}
    muted = set(resolve_all(cfg.muted, "muted"))
    unmuted = set(resolve_all(cfg.unmuted, "unmuted"))
    mute: dict[str, bool] = {}
    for cid in live.names:
        if cid not in leaving and (value := wanted_mute(cid, assign.get(cid), policy, muted, unmuted, base)) is not None:
            mute[cid] = value
    return Desired(assign, mute, leave, warnings)


# --- plan ----------------------------------------------------------------------


@dataclass
class Change:
    kind: str  # create, update, move, order, mute, leave, delete
    summary: str
    key: str = ""  # section key the change is about
    name: str = ""
    emoji: str = ""
    cids: list[str] = field(default_factory=list)
    value: bool = False
    order: list[str] = field(default_factory=list)
    rows: list[tuple[str, str, str]] = field(default_factory=list)  # (what, before, after), for the table


@dataclass
class Plan:
    changes: list[Change]
    drift: list[str]
    warnings: list[str]


def make_plan(cfg: Config, live: Live, base: Base | None) -> Plan:
    resolver = Resolver(live, base)
    keys = match_sections(cfg, live, base)
    want = desired_state(cfg, live, base, resolver, keys)
    have_base = base is not None
    b_sections = base.sections if base else {}
    b_assign = base.assign if base else {}
    changes: list[Change] = []
    drift: list[str] = []
    live_by_id = live.by_id

    def section_label(key: str) -> str:
        if key == UNSECTIONED:
            return "Channels (no section)"
        # The file's name, so a section being renamed reads the same in every line.
        if name := next((cs.name for k, cs in zip(keys, cfg.sections) if k == key), None):
            return name
        s = live_by_id.get(key)
        return s.name if s else key

    def place_label(cid: str, key: str) -> str:
        if key == UNSECTIONED and cid in live.external:
            return "External connections"
        return section_label(key)

    def shown(name: str, emoji: str) -> str:
        return f"{name!r}" + (f" :{emoji}:" if emoji else "")

    # sections: create and update
    for i, (key, cs) in enumerate(zip(keys, cfg.sections)):
        if key.startswith("gone:"):
            drift.append(f"section {cs.name!r} was deleted in Slack since the last sync; pull drops it")
        elif key.startswith("new:"):
            changes.append(Change("create", f"create section {cs.name!r}", key=key, name=cs.name, emoji=cs.emoji,
                                  rows=[("section", "(none)", shown(cs.name, cs.emoji))]))
        else:
            s = live_by_id[key]
            status = fact_status((cs.name, cs.emoji), (s.name, s.emoji), b_sections.get(key), have_base)
            if status == "drift":
                drift.append(f"section {cs.name!r}: renamed or re-emojied in Slack to {s.name!r} :{s.emoji}:")
            elif status != "same":
                what = f"rename {s.name!r} to {cs.name!r}" if s.name != cs.name else f"re-emoji {cs.name!r}"
                changes.append(Change("update", what, key=key, name=cs.name, emoji=cs.emoji,
                                      rows=[("section", shown(s.name, s.emoji), shown(cs.name, cs.emoji))]))

    # channels: one move per target section, which is one bulkUpdate call
    live_assign = live.assignment
    moves: dict[str, list[str]] = {}
    for cid, target in want.assign.items():
        if target.startswith("gone:"):
            continue
        current = live_assign.get(cid, UNSECTIONED)
        status = fact_status(target, current, b_assign.get(cid), cid in b_assign)
        if status == "drift":
            drift.append(f"{resolver.label(cid)} was moved in Slack to {section_label(current)!r}")
        elif status != "same":
            moves.setdefault(target, []).append(cid)
    order_of = {k: i for i, k in enumerate(keys)} | {UNSECTIONED: len(keys)}
    for target in sorted(moves, key=lambda k: order_of.get(k, len(keys))):
        cids = sorted(moves[target], key=resolver.label)
        rows = [(resolver.label(c), place_label(c, live_assign.get(c, UNSECTIONED)), place_label(c, target)) for c in cids]
        changes.append(Change("move", f"move {len(cids)} into {section_label(target)!r}", key=target, cids=cids,
                              rows=rows))

    # order
    if cfg.manage_order:
        wanted = [k for k in keys if not k.startswith("gone:")]
        existing = [k for k in wanted if k in live_by_id]
        existing_set = set(existing)
        current = [s.id for s in live.standard if s.id in existing_set]
        has_new = len(existing) != len(wanted)
        if current != existing or has_new:
            b_order = [k for k in (base.order if base else []) if k in existing_set]
            if fact_status(existing, current, b_order, have_base) == "drift" and not has_new:
                drift.append("sections were reordered in Slack; pull adopts the order")
            else:
                before = " > ".join(section_label(s.id) for s in live.standard)
                after = " > ".join(section_label(k) for k in wanted)
                changes.append(Change("order", "reorder sections", order=wanted,
                                      rows=[("top to bottom", before, after)]))

    # mutes: one change per (section, direction)
    b_muted = base.muted if base else set()
    b_names = base.names if base else {}
    groups: dict[tuple[str, bool], list[str]] = {}
    for cid, value in want.mute.items():
        current = cid in live.muted
        status = fact_status(value, current, (cid in b_muted) if cid in b_names else None, have_base and cid in b_names)
        if status == "drift":
            drift.append(f"{resolver.label(cid)} was {'muted' if current else 'unmuted'} in Slack")
        elif status != "same":
            section = want.assign.get(cid, live_assign.get(cid, UNSECTIONED))
            groups.setdefault((section, value), []).append(cid)
    for (section, value), cids in sorted(groups.items(), key=lambda kv: (order_of.get(kv[0][0], 0), not kv[0][1])):
        cids = sorted(cids, key=resolver.label)
        verb = "mute" if value else "unmute"
        was, now = ("unmuted", "MUTED") if value else ("muted", "unmuted")
        changes.append(Change("mute", f"{verb} {len(cids)} in {section_label(section)!r}", cids=cids, value=value,
                              rows=[(resolver.label(c), was, now) for c in cids]))

    # leave: one channel per change
    for cid in want.leave:
        changes.append(Change("leave", f"leave {resolver.label(cid)}", cids=[cid],
                              rows=[(resolver.label(cid), "member", "LEFT (a private channel needs a re-invite)")]))

    # delete: custom sections the file listed at the last sync and no longer does
    for s in live.standard:
        if base and s.id in base.managed and s.id not in keys:
            inside = ", ".join(resolver.label(c) for c in s.channel_ids) or "empty"
            changes.append(Change("delete", f"delete section {s.name!r}", key=s.id, name=s.name,
                                  rows=[(f"section {s.name!r}", f"holds: {inside}", "DELETED (its channels go to Channels)")]))

    return Plan(changes, drift, want.warnings)


def print_plan(plan: Plan, have_base: bool) -> None:
    for w in plan.warnings:
        print(f"warning: {w}")
    if plan.drift:
        print("\nChanged in Slack since the last sync (apply leaves these alone; pull adopts them):")
        for d in plan.drift:
            print(f"  ~ {d}")
    if not plan.changes:
        print("\nSlack already matches the file." if not plan.drift else "")
        return
    if not have_base:
        print("\n(No sync snapshot yet, so every difference is treated as a change to push.)")
    totals = []
    for kind, title in KIND_TITLES.items():
        rows = [r for c in plan.changes if c.kind == kind for r in c.rows]
        if not rows:
            continue
        totals.append(f"{title.lower()} {len(rows)}")
        print(f"\n{title} ({len(rows)})")
        what_w = min(max(len(r[0]) for r in rows), 48)
        before_w = min(max(len(r[1]) for r in rows), 40)
        for what, before, after in rows:
            if len(before) > 40:  # an order or a long section list: one line each
                print(f"  {what}\n    before: {before}\n    after:  {after}")
            else:
                print(f"  {what:<{what_w}}  {before:<{before_w}}  ->  {after}")
    print("\nIn all: " + ", ".join(totals))


# The table's groups, in the order apply runs them.
KIND_TITLES = {
    "create": "Sections created",
    "update": "Sections renamed or re-emojied",
    "move": "Channels moved",
    "order": "Section order",
    "mute": "Mutes changed",
    "leave": "Channels left",
    "delete": "Sections deleted",
}


# --- apply ---------------------------------------------------------------------


def order_moves(current: list[str], wanted: list[str]) -> list[tuple[str, str]]:
    """(section, the section to sit directly above) moves that put `wanted` in
    that relative order, leaving the last one where it is."""
    cur = list(current)
    moves = []
    for i in range(len(wanted) - 2, -1, -1):
        sid, nxt = wanted[i], wanted[i + 1]
        if cur.index(sid) < cur.index(nxt):
            continue
        cur.remove(sid)
        cur.insert(cur.index(nxt), sid)
        moves.append((sid, nxt))
    return moves


def execute(change: Change, slack: Slack, live: Live, created: dict[str, str]) -> None:
    def sid_of(key: str) -> str | None:
        return created.get(key) if key.startswith("new:") else key

    if change.kind == "create":
        resp = slack.call("users.channelSections.create", name=change.name, emoji=change.emoji)
        sid = resp.get("channel_section_id") or (resp.get("channel_section") or {}).get("channel_section_id")
        if not sid:
            raise SlackError("users.channelSections.create", "no channel_section_id in the response")
        created[change.key] = sid
    elif change.kind == "update":
        slack.call("users.channelSections.set", channel_section_id=change.key, name=change.name, emoji=change.emoji)
    elif change.kind == "move":
        current = live.assignment
        inserts: dict[str, list[str]] = {}
        removes: dict[str, list[str]] = {}
        for cid in change.cids:
            if change.key != UNSECTIONED:  # out of every custom section is the whole move otherwise
                target = sid_of(change.key)
                if not target:
                    raise SlackError("users.channelSections.channels.bulkUpdate", "its section was not created")
                inserts.setdefault(target, []).append(cid)
            source = current.get(cid, UNSECTIONED)
            if source != UNSECTIONED:
                removes.setdefault(source, []).append(cid)
        params = {"insert": json.dumps([{"channel_section_id": k, "channel_ids": v} for k, v in inserts.items()])}
        if removes:
            params["remove"] = json.dumps([{"channel_section_id": k, "channel_ids": v} for k, v in removes.items()])
        slack.call("users.channelSections.channels.bulkUpdate", **params)
    elif change.kind == "order":
        fresh = fetch_sections(slack)  # creates earlier in this run moved things
        wanted = [sid for k in change.order if (sid := sid_of(k))]
        by_id = {s.id: s for s in fresh}
        for sid, nxt in order_moves([s.id for s in fresh], wanted):
            s = by_id[sid]
            slack.call("users.channelSections.set", channel_section_id=sid, name=s.name, emoji=s.emoji,
                       next_channel_section_id=nxt)
    elif change.kind == "mute":
        for cid in change.cids:
            slack.call("users.prefs.setNotifications", name="muted", value="true" if change.value else "false",
                       channel_id=cid, **{"global": "false"})
    elif change.kind == "leave":
        slack.call("conversations.leave", channel=change.cids[0])
    elif change.kind == "delete":
        slack.call("users.channelSections.delete", channel_section_id=change.key)


def satisfied(change: Change, live: Live, created: dict[str, str]) -> bool:
    sid = created.get(change.key, change.key)
    section = live.section(sid)
    if change.kind == "create":
        return change.key in created and section is not None
    if change.kind == "update":
        return section is not None and (section.name, section.emoji) == (change.name, change.emoji)
    if change.kind == "move":
        target = UNSECTIONED if change.key == UNSECTIONED else sid
        return all(live.assignment.get(c, UNSECTIONED) == target for c in change.cids)
    if change.kind == "order":
        ids = [created.get(k, k) for k in change.order]
        id_set = set(ids)
        current = [s.id for s in live.sections if s.id in id_set]
        return current == ids
    if change.kind == "mute":
        return all((c in live.muted) == change.value for c in change.cids)
    if change.kind == "leave":
        return change.cids[0] not in live.names
    if change.kind == "delete":
        return section is None
    return True


def ask(prompt: str) -> str:
    try:
        return input(prompt).strip().lower()
    except EOFError:
        return "q"


def cmd_apply(cfg: Config, dry_run: bool) -> None:
    slack = connect(cfg.domain)
    base = load_base(cfg.domain)
    live = fetch_live(slack)
    plan = make_plan(cfg, live, base)
    print_plan(plan, base is not None)
    if dry_run or not plan.changes:
        return
    if not sys.stdin.isatty():
        die("apply asks before every change and needs a terminal; use plan to preview")

    if ask("\nMake all of the changes above in Slack? [y/N] ") != "y":
        print("Nothing was changed.")
        return

    created: dict[str, str] = {}
    done: list[Change] = []
    for change in plan.changes:
        try:
            execute(change, slack, live, created)
        except SlackError as e:
            print(f"  failed: {change.summary}: {e}")
            continue
        print(f"  done: {change.summary}")
        done.append(change)

    if not done:
        return
    pending = done
    for delay in VERIFY_DELAYS:
        time.sleep(delay)
        live = fetch_live(slack)
        pending = [c for c in done if not satisfied(c, live, created)]
        if not pending:
            break
    if pending:
        print(f"\nSlack does not show {len(pending)} applied change(s) yet; run plan again in a minute:")
        for c in pending:
            print(f"  - {c.summary}")
    else:
        print(f"\nAll {len(done)} applied change(s) show up in Slack.")
    keys = [created.get(k, k) for k in match_sections(cfg, live, base)]
    managed = set(filter(is_live_key, keys)) | (base.managed if base else set())
    save_base(cfg.domain, live, managed, Resolver(live, base).ids(cfg.muted))
    if created:
        print("New sections get an `id` in the file on the next pull.")


# --- pull ----------------------------------------------------------------------


def multiline(items: list[str]) -> Any:
    array = tomlkit.array()
    array.extend(items)
    return array.multiline(bool(items))


@dataclass
class ModelSection:
    key: str
    id: str | None
    name: str
    emoji: str
    mute: bool | None
    refs: list[str]
    table: Table | None


def render_fresh(domain: str, live: Live) -> str:
    doc = tomlkit.document()
    doc.add(tomlkit.comment(f"Slack sidebar for {domain}, managed by slack_sections.py (see its docstring)."))
    doc.add(tomlkit.comment("pull writes Slack's state here; edit, then apply."))
    doc.add("workspace", domain)
    doc.add("manage_order", False)
    resolver = Resolver(live, None)
    doc.add("muted", multiline(sorted(ref_for(c, resolver) for c in live.muted)))
    doc.add("unmuted", multiline([]))
    doc.add("leave", multiline([]))
    doc.add("unsectioned", multiline(sorted(live.names[c] for c, s in live.assignment.items()
                                            if s == UNSECTIONED and c not in live.mpims | live.external)))
    aot = tomlkit.aot()
    for s in live.standard:
        table = tomlkit.table()
        table.add("id", s.id)
        table.add("name", s.name)
        table.add("emoji", s.emoji)
        table.add("channels", multiline(sorted(ref_for(c, resolver) for c in s.channel_ids if c not in live.external)))
        aot.append(table)
    doc.add("section", aot)
    return tomlkit.dumps(doc)


def ref_for(cid: str, resolver: Resolver) -> str:
    name = resolver.live.names.get(cid)
    return name if name and cid not in resolver.live.mpims else cid


def cmd_pull(path: Path, workspace: str | None) -> None:
    if not path.exists():
        if not workspace:
            die(f"{path} does not exist; pass --workspace <domain> to create it from Slack")
        domain = normalize_domain(workspace)
        live = fetch_live(connect(domain))
        text = render_fresh(domain, live)
        print(text)
        if ask(f"write this to {path}? [y/N] ") == "y":
            atomic_write(path, text)
            save_base(domain, live, {s.id for s in live.standard}, set(live.muted))
            print(f"wrote {path}")
        return

    cfg = load_config(path)
    base = load_base(cfg.domain)
    live = fetch_live(connect(cfg.domain))
    resolver = Resolver(live, base)
    have_base = base is not None
    keys = match_sections(cfg, live, base)
    conflicts: list[str] = []
    notes: list[str] = []
    live_by_id = live.by_id

    model = [ModelSection(k, cs.id, cs.name, cs.emoji, cs.mute, list(cs.refs), cs.table)
             for k, cs in zip(keys, cfg.sections)]
    unsectioned = list(cfg.unsectioned) if cfg.unsectioned is not None else None
    muted, unmuted, leave = list(cfg.muted), list(cfg.unmuted), list(cfg.leave)

    # sections Slack deleted, sections Slack created, renames
    for m in list(model):
        if m.key.startswith("gone:"):
            model.remove(m)
            notes.append(f"section {m.name!r} was deleted in Slack; dropped (its channels follow Slack)")
    listed = {m.key for m in model}
    adopted: set[str] = set()
    for s in live.standard:
        if s.id not in listed and (base is None or s.id not in base.managed):
            model.append(ModelSection(s.id, s.id, s.name, s.emoji, None, [], None))
            adopted.add(s.id)
            notes.append(f"section {s.name!r} is new to the file; added")
    for m in model:
        s = live_by_id.get(m.key)
        if not s:
            continue
        m.id = s.id
        status = fact_status((m.name, m.emoji), (s.name, s.emoji), base.sections.get(s.id) if base else None, have_base)
        if status == "drift" or (status == "edit" and not have_base):
            m.name, m.emoji = s.name, s.emoji
        elif status == "conflict":
            conflicts.append(f"section {m.name!r}: Slack has {s.name!r} :{s.emoji}:; kept the file's")
    pending_delete = {s.id for s in live.standard if s.id not in {m.key for m in model}}

    # departures
    def drop_departed(refs: list[str], where: str) -> list[str]:
        kept = []
        for ref in refs:
            if resolver.resolve(ref) is None and resolver.departed(ref):
                notes.append(f"you left {ref!r}; dropped from {where}")
            else:
                kept.append(ref)
        return kept

    for m in model:
        m.refs = drop_departed(m.refs, f"section {m.name!r}")
    if unsectioned is not None:
        unsectioned = drop_departed(unsectioned, "unsectioned")
    muted, unmuted, leave = (drop_departed(x, w) for x, w in ((muted, "muted"), (unmuted, "unmuted"), (leave, "leave")))

    # assignments
    def where_listed(cid: str) -> str | None:
        for m in model:
            if any(resolver.resolve(r) == cid for r in m.refs):
                return m.key
        if unsectioned is not None and any(resolver.resolve(r) == cid for r in unsectioned):
            return UNSECTIONED
        return None

    def remove_everywhere(cid: str) -> None:
        nonlocal unsectioned
        for m in model:
            m.refs = resolver.without(m.refs, cid)
        if unsectioned is not None:
            unsectioned = resolver.without(unsectioned, cid)

    for cid in live.external:
        if where_listed(cid) is not None:
            remove_everywhere(cid)
            notes.append(f"{resolver.label(cid)} is shared with another organization; dropped (it stays in External connections)")

    managed_keys = {m.key for m in model}
    leaving = resolver.ids(leave)
    for cid, current in live.assignment.items():
        if cid in leaving or cid in live.external:
            continue
        listed_at = where_listed(cid)
        if listed_at is None and current in adopted:
            pass  # the whole section is new to the file: take its channels as they are
        elif listed_at is None and current in managed_keys:
            listed_at = UNSECTIONED  # dropped from a managed section in the file
        if listed_at is None and current == UNSECTIONED and (unsectioned is None or cid in live.mpims):
            continue
        # Judged against the snapshot only if it knew the channel: one joined
        # since the last sync has no Slack-side move to conflict with.
        b_assign = base.assign if base else {}
        status = "edit" if listed_at is None else fact_status(listed_at, current, b_assign.get(cid), cid in b_assign)
        if status == "same" or (status == "edit" and have_base and listed_at is not None):
            continue  # an edit in the file that apply has yet to push
        if status == "conflict":
            conflicts.append(f"{resolver.label(cid)}: Slack has it in another section; kept the file's")
            continue
        if current in pending_delete:
            continue
        remove_everywhere(cid)
        if current == UNSECTIONED:
            if unsectioned is not None:
                unsectioned.append(ref_for(cid, resolver))
        else:
            target = next(m for m in model if m.key == current)
            target.refs.append(ref_for(cid, resolver))

    # mutes
    policy = {m.key: m.mute for m in model if m.mute is not None}
    muted_ids, unmuted_ids = resolver.ids(muted), resolver.ids(unmuted)
    for cid in live.names:
        if cid in leaving:
            continue
        section = where_listed(cid)
        pol = policy.get(section) if section else None
        wanted = wanted_mute(cid, section, policy, muted_ids, unmuted_ids, base)
        current = cid in live.muted
        if wanted is None and not current:
            continue
        b = (cid in base.muted) if base and cid in base.names else None
        # Unmanaged and muted in Slack: nothing in the file to conflict with.
        status = "edit" if wanted is None else fact_status(wanted, current, b, have_base and b is not None)
        if status == "same" or (status == "edit" and have_base and wanted is not None and current == b):
            continue
        if status == "conflict":
            conflicts.append(f"{resolver.label(cid)}: {'muted' if current else 'unmuted'} in Slack; kept the file's")
            continue
        muted, unmuted = resolver.without(muted, cid), resolver.without(unmuted, cid)
        if pol != current and (current or pol is not None):
            (muted if current else unmuted).append(ref_for(cid, resolver))
        muted_ids, unmuted_ids = resolver.ids(muted), resolver.ids(unmuted)

    # order
    live_index = {s.id: i for i, s in enumerate(live.standard)}
    file_order = [m.key for m in model if m.key in live_index]
    slack_order = sorted(file_order, key=live_index.__getitem__)
    file_order_set = set(file_order)
    b_order = [k for k in (base.order if base else []) if k in file_order_set]
    if file_order != slack_order and (not have_base or file_order == b_order):
        model.sort(key=lambda m: live_index.get(m.key, len(live_index)))
        notes.append("sections reordered to match Slack")

    # write back into the tomlkit document
    doc = cfg.doc
    current_doc = doc.unwrap()
    for key, value in (("muted", muted), ("unmuted", unmuted), ("leave", leave)):
        if value != (current_doc.get(key) or []):
            doc[key] = multiline(value)
    if unsectioned is not None and unsectioned != cfg.unsectioned:
        doc["unsectioned"] = multiline(unsectioned)
    tables: list[Table] = []
    for m in model:
        table = m.table if m.table is not None else tomlkit.table()
        old = table.unwrap()
        if m.id and "id" not in old:
            first = tomlkit.table()  # so the id leads the table, as pull writes it
            first.add("id", m.id)
            for k in list(table.keys()):
                first.add(k, table.item(k))
            table = first
        elif m.id and old.get("id") != m.id:
            table["id"] = m.id
        if old.get("name") != m.name:
            table["name"] = m.name
        if normalize_emoji(str(old.get("emoji") or "")) != m.emoji:
            table["emoji"] = m.emoji
        if old.get("channels") != m.refs:
            table["channels"] = multiline(m.refs)
        tables.append(table)
    existing = doc.get("section")
    # Reassigning the array re-renders the blank lines between tables, so only
    # do it when a section was added, dropped, reordered or rebuilt.
    if not (isinstance(existing, AoT) and len(existing) == len(tables)
            and all(a is b for a, b in zip(existing, tables))):
        aot = tomlkit.aot()
        for table in tables:
            aot.append(table)
        if "section" in doc:
            doc["section"] = aot
        elif tables:
            doc.add("section", aot)

    managed_after = {m.key for m in model if m.key in live_index} | pending_delete
    muted_after = resolver.ids(muted)

    old_text = path.read_text()
    new_text = tomlkit.dumps(doc)
    for n in notes:
        print(f"  {n}")
    for c in conflicts:
        print(f"  conflict: {c}")
    if new_text == old_text:
        print("The file already matches Slack.")
        save_base(cfg.domain, live, managed_after, muted_after)
        return
    sys.stdout.writelines(difflib.unified_diff(old_text.splitlines(True), new_text.splitlines(True),
                                               str(path), f"{path} (from Slack)"))
    if not have_base:
        print("\nNo sync snapshot yet: everything that differs above is taken from Slack.")
    if ask(f"\nwrite {path}? [y/N] ") != "y":
        print("not written")
        return
    atomic_write(path, new_text)
    save_base(cfg.domain, live, managed_after, muted_after)
    print(f"wrote {path}")


# --- login ---------------------------------------------------------------------


def keychain_set(account: str, secret: str) -> None:
    # `security add-generic-password -w` with no value prompts for it, but that
    # prompt silently keeps only the first 128 characters, and a d cookie is
    # longer. Passing the value as an argument would put it in `ps`, so the
    # command goes to `security -i` on stdin instead.
    if not re.fullmatch(r"[A-Za-z0-9%._-]+", secret):
        die(f"{account}: unexpected characters; paste the value exactly as devtools shows it")
    command = f'add-generic-password -U -s {KEYCHAIN_SERVICE} -a "{account}" -w "{secret}"\n'
    subprocess.run(["security", "-i"], input=command, text=True, check=True, stdout=subprocess.DEVNULL)
    if keychain_get(account) != secret:
        die(f"{account}: the Keychain does not hold what was entered")


def cmd_login(domain: str) -> None:
    print(__doc__.split("To find them,")[1].split("A session token expires")[0].rstrip())
    for account, what, prefix in ((f"{domain}:token", "xoxc- token", "xoxc-"),
                                  (f"{domain}:cookie", "d cookie (xoxd-...)", "xoxd-")):
        secret = getpass.getpass(f"\n{what} for {domain} (input is hidden): ").strip()
        if account.endswith(":cookie"):
            secret = urllib.parse.quote(urllib.parse.unquote(secret), safe="")
        if not secret.startswith(prefix):
            die(f"that does not start with {prefix}")
        keychain_set(account, secret)
        print(f"stored ({len(secret)} characters)")
    who = connect(domain).call("auth.test")
    print(f"\nsigned in as {who.get('user')} on {who.get('team')} ({who.get('url')})")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[1], formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--config", type=Path, help=f"default: the only *.toml in {CONFIG_DIR}, or $SLACK_SECTIONS_CONFIG")
    sub = parser.add_subparsers(dest="cmd", required=True)
    login = sub.add_parser("login", help="store a session token and cookie in the Keychain")
    login.add_argument("workspace", nargs="?", help="e.g. myteam (default: the config's workspace)")
    pull = sub.add_parser("pull", help="update the file from Slack, asking before writing it")
    pull.add_argument("--workspace", help="needed only when creating the file")
    sub.add_parser("plan", help="show what apply would change")
    sub.add_parser("apply", help="change Slack to match the file, asking before each change")
    args = parser.parse_args()

    try:
        if args.cmd == "login":
            domain = normalize_domain(args.workspace) if args.workspace else load_config(
                args.config or default_config_path()).domain
            cmd_login(domain)
        elif args.cmd == "pull":
            path = args.config or env_config_path()
            if path is None and args.workspace:
                path = CONFIG_DIR / f"{normalize_domain(args.workspace).split('.')[0]}.toml"
            cmd_pull(path or default_config_path(), args.workspace)
        else:
            cmd_apply(load_config(args.config or default_config_path()), dry_run=args.cmd == "plan")
    except SlackError as e:
        hint = "; the session expired, run login again" if e.error in ("invalid_auth", "not_authed") else ""
        die(f"{e}{hint}")
    except KeyboardInterrupt:
        die("interrupted")


if __name__ == "__main__":
    main()
