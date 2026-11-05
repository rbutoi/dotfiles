"""Making the planned changes in Slack, after one yes, and checking that they show up."""

import json
import sys
import time

from .config import Config
from .plan import Change, make_plan, print_plan
from .resolve import Resolver, is_live_key, match_sections
from .slack import Live, Slack, SlackError, connect, fetch_live, fetch_sections
from .snapshot import load_base, save_base
from .util import ALL_POSTS, MUTED, UNSECTIONED, ask, die


# How long `apply` waits for Slack's reads to catch up with its writes.
VERIFY_DELAYS = (0, 2, 5, 10)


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


def set_level(slack: Slack, cid: str, level: str, current: str | None) -> None:
    """Muting is its own pref (`muted`), on top of the desktop and mobile levels,
    which is how the menu's Mute and hide keeps the level to come back to. Slack
    refuses `default` for a level (internal_error), so All new posts is written as
    `everything` rather than as "follow the global setting"."""
    def pref(name: str, value: str) -> None:
        slack.call("users.prefs.setNotifications", name=name, value=value, channel_id=cid, **{"global": "false"})

    if level == MUTED:
        pref("muted", "true")
        return
    for name in ("desktop", "mobile"):
        pref(name, "everything" if level == ALL_POSTS else "mentions_dms")
    if current == MUTED:
        pref("muted", "false")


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
    elif change.kind == "notify":
        for cid in change.cids:
            set_level(slack, cid, change.level, live.notify.get(cid))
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
    if change.kind == "notify":
        return all(live.notify.get(c) == change.level for c in change.cids)
    if change.kind == "leave":
        return change.cids[0] not in live.names
    if change.kind == "delete":
        return section is None
    return True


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
    save_base(cfg.domain, live, managed, Resolver(live, base).listed(cfg.levels), plan.held, base)
    if created:
        print("New sections get an `id` in the file on the next pull.")
