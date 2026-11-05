"""What the file wants, the changes that get Slack there, and the before -> after table."""

from dataclasses import dataclass, field

from .config import Config
from .resolve import Resolver, is_live_key, match_sections
from .slack import Live
from .snapshot import Base, fact_status, merge_order
from .util import LEVEL_LABELS, LEVELS, UNSECTIONED


@dataclass
class Desired:
    assign: dict[str, str]  # cid -> section key or UNSECTIONED
    notify: dict[str, str]  # cid -> level, for each one the file manages
    leave: list[str]
    warnings: list[str] = field(default_factory=list)


def wanted_level(cid: str, section: str | None, policy: dict[str, str], listed: dict[str, str],
                 base: Base | None, default: str) -> str | None:
    """The level the file says a conversation should have, or None when the file
    does not manage it. `listed` maps each conversation in a top-level level list to
    that level, and `section` is where the file puts it. plan and pull both decide
    levels here so they cannot disagree."""
    if cid in listed:
        return listed[cid]
    if section in policy:
        return policy[section]
    if base and cid in base.listed:
        return default  # taken out of its level list since the last sync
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

    # A conversation being left is neither moved nor re-leveled on the way out.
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

    # A section Slack deleted sets no levels: pull drops it from the file.
    policy = {k: cs.notify for k, cs in zip(keys, cfg.sections) if cs.notify and not k.startswith("gone:")}
    listed = {cid: level for level, refs in cfg.levels.items() for cid in resolve_all(refs, level)}
    notify: dict[str, str] = {}
    for cid in live.names:
        level = wanted_level(cid, assign.get(cid), policy, listed, base, live.default_level)
        if cid not in leaving and level is not None:
            notify[cid] = level
    return Desired(assign, notify, leave, warnings)


@dataclass
class Change:
    kind: str  # create, update, move, order, notify, leave, delete
    summary: str
    key: str = ""  # section key the change is about
    name: str = ""
    emoji: str = ""
    cids: list[str] = field(default_factory=list)
    level: str = ""  # for a notify change
    order: list[str] = field(default_factory=list)
    rows: list[tuple[str, str, str]] = field(default_factory=list)  # (what, before, after), for the table


@dataclass
class Plan:
    changes: list[Change]
    drift: list[str]
    warnings: list[str]
    # The Slack-side changes behind `drift`, as (kind, key): apply keeps the snapshot's
    # old value for these when it saves, so a later pull still sees them as Slack's.
    held: list[tuple[str, str]] = field(default_factory=list)


def make_plan(cfg: Config, live: Live, base: Base | None) -> Plan:
    resolver = Resolver(live, base)
    keys = match_sections(cfg, live, base)
    want = desired_state(cfg, live, base, resolver, keys)
    have_base = base is not None
    b_sections = base.sections if base else {}
    b_assign = base.assign if base else {}
    changes: list[Change] = []
    drift: list[str] = []
    held: list[tuple[str, str]] = []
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
        if key == UNSECTIONED and (cid.startswith("D") or cid in live.mpims):
            return "Direct messages"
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
                held.append(("section", key))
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
            held.append(("assign", cid))
        elif status != "same":
            moves.setdefault(target, []).append(cid)
    order_of = {k: i for i, k in enumerate(keys)} | {UNSECTIONED: len(keys)}
    for target in sorted(moves, key=lambda k: order_of.get(k, len(keys))):
        cids = sorted(moves[target], key=resolver.label)
        rows = [(resolver.label(c), place_label(c, live_assign.get(c, UNSECTIONED)), place_label(c, target)) for c in cids]
        what = f"take {len(cids)} out of their sections" if target == UNSECTIONED else f"move {len(cids)} into {section_label(target)!r}"
        changes.append(Change("move", what, key=target, cids=cids,
                              rows=rows))

    # order
    if cfg.manage_order:
        wanted = [k for k in keys if not k.startswith("gone:")]
        existing = [k for k in wanted if k in live_by_id]
        existing_set = set(existing)
        current = [s.id for s in live.standard if s.id in existing_set]
        b_order = [k for k in (base.order if base else []) if k in existing_set]
        target = wanted
        if current != existing and fact_status(existing, current, b_order, have_base) == "drift":
            drift.append("sections were reordered in Slack; apply keeps that order, and pull writes it to the file")
            target = merge_order(wanted, current)  # only the new sections need placing
            held.append(("order", ""))
        if target != current:
            before = " > ".join(section_label(s.id) for s in live.standard)
            after = " > ".join(section_label(k) for k in target)
            changes.append(Change("order", "reorder sections", order=target,
                                  rows=[("top to bottom", before, after)]))

    # notification levels: one change per (section, level)
    b_notify = base.notify if base else {}
    groups: dict[tuple[str, str], list[str]] = {}
    for cid, level in want.notify.items():
        current = live.notify[cid]
        status = fact_status(level, current, b_notify.get(cid), cid in b_notify)
        if status == "drift":
            drift.append(f"{resolver.label(cid)} was set to {LEVEL_LABELS[current].lower()} in Slack")
            held.append(("notify", cid))
        elif status != "same":
            section = want.assign.get(cid, live_assign.get(cid, UNSECTIONED))
            groups.setdefault((section, level), []).append(cid)
    for (section, level), cids in sorted(groups.items(), key=lambda kv: (order_of.get(kv[0][0], 0), LEVELS.index(kv[0][1]))):
        cids = sorted(cids, key=resolver.label)
        changes.append(Change("notify", f"set {len(cids)} in {section_label(section)!r} to {LEVEL_LABELS[level].lower()}",
                              cids=cids, level=level,
                              rows=[(resolver.label(c), LEVEL_LABELS[live.notify[c]], LEVEL_LABELS[level]) for c in cids]))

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

    return Plan(changes, drift, want.warnings, held)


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
    "notify": "Notification levels changed",
    "leave": "Channels left",
    "delete": "Sections deleted",
}
