"""Slack's side: the session-authenticated API client, its credentials, and reading the sidebar."""

import json
import os
import re
import subprocess
import time
import urllib.error
import urllib.parse
import urllib.request
from dataclasses import dataclass
from functools import cached_property
from typing import Any

import truststore

from .util import ALL_POSTS, JUST_MENTIONS, MUTED, UNSECTIONED, die

# The macOS keychain's trust settings, which include the corporate TLS-inspection root (see the package docstring).
truststore.inject_into_ssl()

KEYCHAIN_SERVICE = "slack-sections"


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
    notify: dict[str, str]  # conversation -> its level (ALL_POSTS, JUST_MENTIONS or MUTED)
    default_level: str  # the level of a conversation with no setting of its own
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
    default = level_of_desktop((prefs.get("global") or {}).get("global_desktop"), ALL_POSTS)
    channels = prefs.get("channels") or {}
    notify = {}
    for cid in names:
        p = channels.get(cid)
        p = p if isinstance(p, dict) else {}
        notify[cid] = MUTED if p.get("muted") else level_of_desktop(p.get("desktop"), default)
    return Live(sections=sections, names=names, mpims=mpims, notify=notify, default_level=default, external=external)


def level_of_desktop(desktop: object, default: str) -> str:
    """A `desktop` notification pref as a level. Slack's menu writes `everything`
    for All new posts and `mentions_dms` for Just mentions; an older client's
    `mention` or `nothing` notifies at most on mentions, so it reads as Just mentions."""
    if desktop in (None, "", "default"):
        return default
    return ALL_POSTS if desktop == "everything" else JUST_MENTIONS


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
