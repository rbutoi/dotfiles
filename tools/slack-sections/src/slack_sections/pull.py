"""Merging Slack's changes back into the file, comments and all."""

import difflib
import re
import sys
from dataclasses import dataclass
from pathlib import Path
from typing import Any

import tomlkit
from tomlkit.items import AoT, Comment, Table, Whitespace

from .config import load_config
from .plan import wanted_level
from .resolve import Resolver, match_sections
from .slack import Live, connect, fetch_live
from .snapshot import fact_status, load_base, merge_order, save_base
from .util import LEVEL_LABELS, LEVELS, UNSECTIONED, ask, atomic_write, die, normalize_domain, normalize_emoji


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
    notify: str | None
    refs: list[str]
    table: Table | None


def detach_leads(doc: tomlkit.TOMLDocument) -> dict[int, str]:
    """Take each [[section]]'s lead comments (the comment lines right above its
    header) out of the document, as text keyed by id() of the section's table.

    tomlkit keeps those lines at the end of the previous table, or of the top-level
    keys for the first section, so a reordered table would otherwise carry the next
    section's comment along with it. The first section's are blanked in place,
    because removing items from the document would shift its key index."""
    aot = doc.get("section")
    if not isinstance(aot, AoT):
        return {}
    leads: dict[int, str] = {}
    owners: list[Any] = [doc] + [t.value for t in aot.body[:-1]]
    for table, owner in zip(aot.body, owners):
        body = owner.body
        end = next(i for i, kv in enumerate(body) if kv[1] is aot) if owner is doc else len(body)
        start = end
        while start > 0 and body[start - 1][0] is None and isinstance(body[start - 1][1], (Comment, Whitespace)):
            start -= 1
        while start < end and not isinstance(body[start][1], Comment):
            start += 1  # the blank line before the comment stays where it is
        text = "".join(item.as_string() for _, item in body[start:end]).rstrip("\n")
        if text:
            leads[id(table)] = text + "\n"
        if owner is doc:
            for i in range(start, end):
                body[i] = (None, Whitespace(""))
        else:
            del body[start:end]
    return leads


def attach_leads(text: str, leads: list[str]) -> str:
    """Put each section's lead comments back right above its [[section]] header
    (the n-th header in `text` for the n-th lead), after one blank line."""
    lines = text.splitlines(keepends=True)
    headers = [i for i, line in enumerate(lines) if line.strip() == "[[section]]"]
    for i, lead in reversed(list(zip(headers, leads))):
        if not lead:
            continue
        while i > 0 and not lines[i - 1].strip():
            i -= 1
            del lines[i]
        lines[i:i] = (["\n"] if i > 0 else []) + [lead]
    return "".join(lines)


def render_fresh(domain: str, live: Live) -> str:
    doc = tomlkit.document()
    doc.add(tomlkit.comment(f"Slack sidebar for {domain}, managed by slack_sections.py (documented in tools/slack-sections in the dotfiles)."))
    doc.add(tomlkit.comment("pull writes Slack's state here; edit, then apply."))
    doc.add("workspace", domain)
    doc.add("manage_order", False)
    resolver = Resolver(live, None)
    for level in LEVELS:  # only what differs from the workspace default; the rest follow it
        doc.add(level, multiline(sorted(ref_for(c, resolver) for c, lvl in live.notify.items()
                                        if lvl == level != live.default_level)))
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
            save_base(domain, live, {s.id for s in live.standard},
                      {c: lvl for c, lvl in live.notify.items() if lvl != live.default_level})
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

    model = [ModelSection(k, cs.id, cs.name, cs.emoji, cs.notify, list(cs.refs), cs.table)
             for k, cs in zip(keys, cfg.sections)]
    unsectioned = list(cfg.unsectioned) if cfg.unsectioned is not None else None
    levels = {level: list(refs) for level, refs in cfg.levels.items()}
    leave = list(cfg.leave)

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
    levels = {level: drop_departed(refs, level) for level, refs in levels.items()}
    leave = drop_departed(leave, "leave")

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

    # notification levels
    policy = {m.key: m.notify for m in model if m.notify}
    listed = resolver.listed(levels)
    b_notify = base.notify if base else {}
    for cid in live.names:
        if cid in leaving:
            continue
        section = where_listed(cid)
        pol = policy.get(section) if section else None
        wanted = wanted_level(cid, section, policy, listed, base, live.default_level)
        current = live.notify[cid]
        if wanted is None and current == live.default_level:
            continue  # unmanaged and following the workspace default: nothing to write
        b = b_notify.get(cid)
        # Unmanaged but set in Slack: nothing in the file to conflict with.
        status = "edit" if wanted is None else fact_status(wanted, current, b, cid in b_notify)
        if status == "same" or (status == "edit" and have_base and wanted is not None and b in (None, current)):
            continue  # an edit in the file that apply has yet to push
        if status == "conflict":
            conflicts.append(f"{resolver.label(cid)}: {LEVEL_LABELS[current].lower()} in Slack; kept the file's")
            continue
        levels = {level: resolver.without(refs, cid) for level, refs in levels.items()}
        if current != pol and not (pol is None and current == live.default_level):
            levels[current].append(ref_for(cid, resolver))
        listed = resolver.listed(levels)

    # order
    live_index = {s.id: i for i, s in enumerate(live.standard)}
    file_order = [m.key for m in model if m.key in live_index]
    slack_order = sorted(file_order, key=live_index.__getitem__)
    # Whether the file's order was edited is judged on the sections it already had:
    # one this pull just added from Slack has no place in the file to compare.
    kept = [k for k in file_order if k not in adopted]
    kept_set = set(kept)
    b_order = [k for k in (base.order if base else []) if k in kept_set]
    if file_order != slack_order and (not have_base or kept == b_order):
        merged = merge_order([m.key for m in model], slack_order)
        model.sort(key=lambda m: merged.index(m.key))
        notes.append("sections reordered to match Slack")

    # write back into the tomlkit document
    doc = cfg.doc
    current_doc = doc.unwrap()
    for key, value in (*levels.items(), ("leave", leave)):
        if value != (current_doc.get(key) or []):
            # A list the file already has keeps its order, with additions at the end;
            # one this pull creates is written sorted.
            doc[key] = multiline(value if key in current_doc else sorted(value))
    if unsectioned is not None and unsectioned != cfg.unsectioned:
        doc["unsectioned"] = multiline(unsectioned)
    leads = detach_leads(doc)
    tables: list[Table] = []
    for m in model:
        table = m.table if m.table is not None else tomlkit.table()
        old = table.unwrap()
        if m.id and "id" not in old:
            first = tomlkit.table()  # so the id leads the table, as pull writes it
            first.add("id", m.id)
            for k, item in table.value.body:  # comments and blank lines too, not just the keys
                first.append(k, item)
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
    listed_after = resolver.listed(levels)

    old_text = path.read_text()
    new_text = attach_leads(tomlkit.dumps(doc), [leads.get(id(m.table), "") for m in model])
    if new_text != old_text:
        new_text = re.sub(r"\n{3,}", "\n\n", new_text)  # rebuilding the section array doubles blank lines
    for n in notes:
        print(f"  {n}")
    for c in conflicts:
        print(f"  conflict: {c}")
    if new_text == old_text:
        print("The file already matches Slack.")
        save_base(cfg.domain, live, managed_after, listed_after)
        return
    sys.stdout.writelines(difflib.unified_diff(old_text.splitlines(True), new_text.splitlines(True),
                                               str(path), f"{path} (from Slack)"))
    if not have_base:
        print("\nNo sync snapshot yet: everything that differs above is taken from Slack.")
    if ask(f"\nwrite {path}? [y/N] ") != "y":
        print("not written")
        return
    atomic_write(path, new_text)
    save_base(cfg.domain, live, managed_after, listed_after)
    print(f"wrote {path}")
