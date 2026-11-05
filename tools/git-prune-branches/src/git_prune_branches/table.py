"""The ruled table: columns sized to the terminal, one line per row, grouped by reason."""

import shutil
import textwrap
from dataclasses import dataclass, field
from datetime import datetime

from .plan import Branch, Plan
from .repo import Repo
from .sessions import Origin, find_origin, load_sessions, origin_notes
from .util import BLUE, BOLD, DIM, GREEN, POOL, RESET, TTY, plural


Cell = tuple[str, str]  # (visible text, text as printed), so escapes don't count toward width


def plain(text: str) -> Cell:
    return text, text


def date_cell(date: datetime | None) -> Cell:
    if date is None:
        return plain("")
    # The day stops mattering once it is a past year's.
    return plain(f"{date:%b} {date.day}" if date.year == datetime.now().year else f"{date:%b %Y}")


def pr_cell(pr: dict | None, parent: bool = False) -> Cell:
    """`#123`, with its state unless open; `↳ #123` for the open PR a test branch was cut from."""
    if not pr:
        return plain("")
    lead = "↳ " if parent else ""
    text = f"#{pr['number']}"
    state = "" if parent or pr.get("state", "OPEN") == "OPEN" else f" {pr['state'].lower()}"
    if not TTY:
        return plain(lead + text + state)
    # OSC-8 only renders on a terminal. ST-terminated (ESC \): ghostty ignores the BEL-terminated form.
    # Blue marks it as clickable, since terminals draw OSC-8 text like any other.
    return lead + text + state, f"{lead}\033]8;;{pr['url']}\033\\{BLUE}{text}{RESET}\033]8;;\033\\{state}"


@dataclass
class Row:
    date: datetime | None
    pr: Cell
    worktree: str
    branch: str
    notes: list[str]  # the row's note, as one line in the last column
    more: list[str] = field(default_factory=list)  # further notes, written out only under `-v`


def fit(text: str, width: int) -> str:
    return text if len(text) <= width else text[: width - 1] + "…"


def rule(prev: str, nxt: str, widths: list[int]) -> str:
    """A horizontal line between rows of kind "cols" (one cell per column) or "span" (one cell across).

    The table has no outer border, so a rule is bare: it crosses the column dividers and runs edge to edge."""
    cross = {(True, True): "┼", (True, False): "┴", (False, True): "┬", (False, False): "─"}[
        (prev == "cols", nxt == "cols")]
    inner = "─" * (sum(widths) + 3 * (len(widths) - 1) + 2) if cross == "─" else cross.join("─" * (w + 2) for w in widths)
    return f"{DIM}{inner}{RESET}"


def show(repo: Repo, p: Plan, verbose: bool) -> None:
    REMOVE, KEEP = 0, 1
    groups: dict[tuple[int, int, str], list[tuple[datetime | None, list[Row]]]] = {}

    def row(date: datetime | None, pr: Cell, worktree: str, branch: str, notes: list[str],
            more: list[str] | None = None) -> Row:
        return Row(date, pr, worktree, branch, [n for n in notes if n], [n for n in more or [] if n])

    def add(action: int, b: Branch, worktree: str, branch: str, origin: Origin | None, extra: str = "",
            companion: Branch | None = None) -> None:
        notes = [b.detail, extra]
        if verbose and b.pr:
            pr = b.pr
            notes.insert(0, f"{pr['title']}  +{pr['additions']} -{pr['deletions']} in {plural(pr['changedFiles'], 'file')}"
                            + ("" if TTY else f"  {pr['url']}"))
        more: list[str] = []
        if origin:
            note, more = origin_notes(origin)
            notes.append(note)
        rows = [row(b.date, pr_cell(b.parent_pr or b.pr, bool(b.parent_pr)), worktree, branch, notes, more)]
        if companion:
            rows.append(row(companion.date, pr_cell(companion.pr), "", companion.name, [companion.detail]))
        groups.setdefault((action, b.rank, b.group), []).append((b.date, rows))

    # A removed worktree's branch is listed on the worktree's row, and its leftover one right under.
    listed = {wt.branch for wt, _ in p.remove} | {c.name for c in p.companions.values()}
    # A test branch is the one kept branch worth flagging unasked.
    shown = [b for b in p.branches if b.name not in listed and (b.finished or verbose or b.parent_pr)]
    hidden = sum(b.name not in listed for b in p.branches) - len(shown)
    # The sessions behind each row, from two passes over the transcripts.
    targets = [(wt.path, wt.branch) for wt, _ in (*p.remove, *p.keep)] + [(None, b.name) for b in shown]
    sessions = load_sessions(repo)
    origins = dict(zip(targets, POOL.map(lambda t: find_origin(sessions, *t), targets)))

    for wt, b in p.remove:
        lost = p.ignored_lost.get(wt.path)
        c = p.companions.get(wt.path)
        add(REMOVE, b, wt.path.name, wt.branch or "(detached)", origins[(wt.path, wt.branch)],
            f"also deletes ignored files: {lost}" if lost else "", c)
    for wt, b in p.keep:
        add(KEEP, b, wt.path.name, wt.branch or "(detached)", origins[(wt.path, wt.branch)])
    for b in shown:
        add(REMOVE if b.finished else KEEP, b, "", b.name, origins[(None, b.name)])
    for line in p.stale:
        # `Removing worktrees/<name>: <why>`
        name, _, why = line.removeprefix("Removing worktrees/").partition(": ")
        groups.setdefault((REMOVE, 20, "Stale worktree registration"), []).append(
            (None, [row(None, plain(""), name, "", [why])]))

    sections = []
    for (action, _, group), entries in sorted(groups.items()):
        entries.sort(key=lambda e: e[0] or datetime.min, reverse=True)
        head = f"{GREEN}Remove{RESET}" if action == REMOVE else f"{DIM}Keep{RESET}"
        sections.append(((f"{'Remove' if action == REMOVE else 'Keep'}  {group} ({len(entries)})",
                          f"{head}  {BOLD}{group}{RESET} {DIM}({len(entries)}){RESET}"),
                         [r for _, rows in entries for r in rows]))

    if sections:
        rows = [r for _, rs in sections for r in rs]
        header = ["Date", "PR", "Worktree", "Branch"]
        widths = [max(len(header[0]), *(len(date_cell(r.date)[0]) for r in rows)),
                  max(len(header[1]), *(len(r.pr[0]) for r in rows)),
                  min(max(len(header[2]), *(len(r.worktree) for r in rows)), 24)]
        longest = max(len(header[3]), *(len(r.branch) for r in rows))
        notes_of = lambda r: " · ".join(r.notes)
        longest_note = 0 if verbose else min(max(len(notes_of(r)) for r in rows), 70)
        width = shutil.get_terminal_size((100, 24)).columns
        inline = False
        if longest_note:
            # Worktree, branch and note share what the terminal has left after the date and PR columns and
            # the rules. When they do not all fit, the note gives up room first, then the names, never
            # below a floor where a name is unreadable.
            sizes = [widths[2], min(longest, 44), longest_note]
            over = widths[0] + widths[1] + sum(sizes) + 3 * 4 + 2 - width
            for i, floor in ((2, 16), (1, 24), (0, 12), (2, 12), (1, 16)):
                cut = max(0, min(over, sizes[i] - floor))
                sizes[i] -= cut
                over -= cut
            if over <= 0:
                # Whatever is left over goes back to the branch name.
                sizes[1] = min(longest, sizes[1] - over)
                widths, inline = widths[:2] + sizes, True
                header.append("Note")
        if not inline:
            widths.append(max(16, min(width - sum(widths) - 3 * 3 - 2, longest)))
        # The table is as wide as the terminal. What the content does not need goes to the branch name
        # first, then to the last column (the note, or the branch again when there is no note).
        spare = width - (sum(widths) + 3 * (len(widths) - 1) + 2)
        if spare > 0:
            more = min(spare, longest - widths[3]) if inline else 0
            widths[3] += max(more, 0)
            widths[-1] += spare - max(more, 0)
        # A group heading spans the table, so a narrow table grows to fit the longest one.
        widths[-1] += max(0, max(len(title[0]) for title, _ in sections) - (sum(widths) + 3 * (len(widths) - 1)))

        def cols(cells: list[Cell]) -> str:
            parts = [shown + " " * (w - len(text)) for (text, shown), w in zip(cells, widths)]
            return " " + f" {DIM}│{RESET} ".join(parts)

        def span(cell: Cell) -> str:
            pad = " " * (sum(widths) + 3 * (len(widths) - 1) - len(cell[0]))
            return f" {cell[1]}{pad}"

        def dim(text: str) -> Cell:
            return text, f"{DIM}{text}{RESET}" if text else ""

        print(cols([plain(h) if not TTY else (h, f"{BOLD}{h}{RESET}") for h in header]))
        prev = "cols"
        for title, rs in sections:
            print(rule(prev, "span", widths))
            print(span(title))
            print(rule("span", "cols", widths))
            prev = "cols"
            for r in rs:
                first = [date_cell(r.date), r.pr, plain(fit(r.worktree, widths[2])), plain(fit(r.branch, widths[3]))]
                if inline:
                    print(cols(first + [dim(fit(notes_of(r), widths[4]))]))
                    continue
                print(cols(first))
                if verbose:
                    for line in (line for n in r.notes + r.more for line in
                                 textwrap.wrap(n, widths[3], max_lines=4, placeholder=" …")):
                        print(cols([plain(""), plain(""), plain(""), dim(line)]))
        if longest_note and not inline:
            print(f"{DIM}notes hidden, terminal too narrow for them; -v shows them{RESET}")
    if hidden:
        print(f"{DIM}{hidden} other {'branch' if hidden == 1 else 'branches'} kept (no worktree); -v lists them{RESET}")
