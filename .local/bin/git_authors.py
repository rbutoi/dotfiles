#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""
git_authors — who wrote a range of commits, by commit count and by lines
=========================================================================
A mini leaderboard of the authors in any revision range, by default the commits
the latest `git pull` brought in. The fish `git` wrapper in
.config/fish/functions/git.fish prints it under `git lgs` after a big pull; it is
just as usable by hand on a branch, a release or a month of history. One row per
author, busiest first:

    7 authors · 42 commits · +4.2k -1.9k
      Alice Smith       18 ████████   +1.2k   -300 ███
      Bob                9 ████       +2.8k  -1.2k ████████
      Carol              6 ███          +90    -40
      … 4 others         9              +120   -60

Two bars because "most commits" and "most code" are different answers: a
dependency bump is one commit and a refactor is many, and the rows are sorted by
commits while the second bar shows who actually moved the most lines. Each bar is
scaled to the largest value in its column, not to the total, so the leader always
fills it and a long tail stays readable.

It prints nothing unless the range is big enough to be worth summarising
(--min-commits, --min-authors), which is what lets the wrapper call it after every
pull. Run by hand with no thresholds, it always prints:

    git_authors.py                      # what the latest pull brought in
    git_authors.py main..HEAD
    git_authors.py --top 10 v1.2..v1.3
    git_authors.py -- origin/main --since='2 weeks ago'   # anything after -- goes to git log

The default range comes from the HEAD reflog, not ORIG_HEAD: an up-to-date pull
leaves ORIG_HEAD at some earlier, unrelated operation. A pull is the newest run of
consecutive reflog entries whose subject starts with "pull" (a fast-forward is one
entry, a rebase is a start, its picks and a finish), and the range is the entry
before that run up to the run's last entry. A pull with nothing new writes no
entry, so it leaves the previous pull as "the latest". Reflogs expire, and a fresh
clone has none, in which case the tool says so and asks for a range.

Design notes:
  * Merge commits are left out of the counts: they carry no lines (git log
    --numstat shows none without -m) and the pull's own merge would credit the
    person pulling. They still take part in colour assignment, see below.
  * Lines are added + deleted from --numstat, so a lockfile or generated file
    counts like any other. Binary files (shown as "-") count as zero.
  * Author names are %an, not %aN, to match `git lgs`, so the same person is the
    same colour in both. The colour is the one lgs's perl picks: djb2 of the name
    truncated to 16 columns into a 30-entry palette, linear-probed on a clash,
    assigned in log order. The log order and the merge commits matter for the
    probing, which is why this walks the same commits in the same order. Keep the
    palette and the hash in step with `alias.lgs` in .config/git/config.
"""

import argparse
import subprocess
import sys

# Same palette as alias.lgs: mid-tone 256-colour codes that avoid the cyan, yellow,
# green and red the other lgs columns use.
PALETTE = (
    33, 66, 71, 75, 99, 105, 108, 111, 114, 128, 132, 134, 137, 141, 143,
    147, 150, 156, 162, 168, 170, 173, 176, 180, 186, 203, 205, 209, 211, 215,
)  # fmt: skip
NAME_WIDTH = 16  # lgs's author column; git truncates a longer name to 14 + ".."
BAR_WIDTH = 8
RS, US = "\x1e", "\x1f"


def trunc(name: str) -> str:
    """The name as `%<(16,trunc)%an` shows it."""
    return name if len(name) <= NAME_WIDTH else name[: NAME_WIDTH - 2] + ".."


class Colours:
    """lgs's author colouring: djb2 into PALETTE, memoised, probing past a taken slot."""

    def __init__(self, enabled: bool) -> None:
        self.enabled = enabled
        self.seen: dict[str, int] = {}
        self.used: set[int] = set()

    def assign(self, name: str) -> None:
        key = trunc(name).rstrip(" ")
        if key in self.seen:
            return
        h = 5381
        for b in key.encode():
            h = (h * 33 + b) % 4294967291
        i, tries = h % len(PALETTE), 0
        while i in self.used and tries < len(PALETTE):
            i, tries = (i + 1) % len(PALETTE), tries + 1
        self.used.add(i)
        self.seen[key] = PALETTE[i]

    def paint(self, text: str, name: str) -> str:
        if not self.enabled:
            return text
        return f"\x1b[38;5;{self.seen[trunc(name).rstrip(' ')]}m{text}\x1b[0m"

    def sgr(self, code: str, text: str) -> str:
        return f"\x1b[{code}m{text}\x1b[0m" if self.enabled else text


class Stats:
    def __init__(self) -> None:
        self.commits = 0
        self.added = 0
        self.deleted = 0

    @property
    def churn(self) -> int:
        return self.added + self.deleted


def last_pull_range() -> str:
    """OLD..NEW for the newest pull in the HEAD reflog, see the module docstring."""
    out = subprocess.run(
        ["git", "reflog", "show", f"--format=%H{US}%gs", "HEAD"],
        capture_output=True, text=True, check=True,
    ).stdout  # fmt: skip
    entries = [line.split(US, 1) for line in out.splitlines() if US in line]  # newest first
    pulls = [i for i, (_, subject) in enumerate(entries) if subject.startswith("pull")]
    if not pulls:
        sys.exit("git_authors: no pull in the HEAD reflog; give a range such as OLD..NEW")
    newest = pulls[0]
    oldest = newest
    while oldest + 1 < len(entries) and entries[oldest + 1][1].startswith("pull"):
        oldest += 1
    if oldest + 1 >= len(entries):
        sys.exit("git_authors: the latest pull is the oldest reflog entry; give a range such as OLD..NEW")
    return f"{entries[oldest + 1][0]}..{entries[newest][0]}"


def collect(revs: list[str], colours: Colours) -> dict[str, Stats]:
    out = subprocess.run(
        ["git", "log", "--numstat", f"--format={RS}%an{US}%P", *revs],
        capture_output=True, text=True, check=True,
    ).stdout  # fmt: skip
    authors: dict[str, Stats] = {}
    for chunk in out.split(RS)[1:]:  # [0] is whatever precedes the first commit
        head, _, body = chunk.partition("\n")
        name, _, parents = head.partition(US)
        colours.assign(name)
        if len(parents.split()) > 1:
            continue
        s = authors.setdefault(name, Stats())
        s.commits += 1
        for line in body.splitlines():
            added, _, rest = line.partition("\t")
            deleted = rest.partition("\t")[0]
            if added.isdigit() and deleted.isdigit():
                s.added += int(added)
                s.deleted += int(deleted)
    return authors


def compact(n: int) -> str:
    if n < 1000:
        return str(n)
    if n < 10_000:
        return f"{n / 1000:.1f}k"
    if n < 1_000_000:
        return f"{n // 1000}k"
    return f"{n / 1_000_000:.1f}M"


def bar(value: int, top: int) -> str:
    if top <= 0 or value <= 0:
        return ""
    return "█" * max(1, round(BAR_WIDTH * value / top))


def render(authors: dict[str, Stats], top: int, c: Colours) -> str:
    ranked = sorted(authors.items(), key=lambda kv: (-kv[1].commits, -kv[1].churn, kv[0]))
    total = Stats()
    for _, s in ranked:
        total.commits += s.commits
        total.added += s.added
        total.deleted += s.deleted

    shown, rest = ranked[:top], ranked[top:]
    rows = [(trunc(n), n, s) for n, s in shown]
    other = Stats()
    for _, s in rest:
        other.commits += s.commits
        other.added += s.added
        other.deleted += s.deleted

    # Column widths come from every row printed, the folded "others" total included:
    # it is the largest number in the table as soon as there is a long tail.
    printed = [s for _, _, s in rows] + ([other] if rest else [])
    cw = max(len(str(s.commits)) for s in printed)
    aw = max(len(compact(s.added)) for s in printed) + 1
    dw = max(len(compact(s.deleted)) for s in printed) + 1
    max_commits = max(s.commits for _, s in ranked)
    max_churn = max(s.churn for _, s in ranked)

    head = (
        f"{len(ranked)} author{'s' if len(ranked) != 1 else ''} · {total.commits} commit{'s' if total.commits != 1 else ''} · "
        f"{c.sgr('32', '+' + compact(total.added))} {c.sgr('31', '-' + compact(total.deleted))}"
    )
    lines = [c.sgr("1", head)]

    def row(label: str, painted: str, s: Stats, cbar: str, lbar: str, name: str | None = None) -> str:
        pad = " " * (NAME_WIDTH - len(label))
        plus, minus = "+" + compact(s.added), "-" + compact(s.deleted)
        # Pad the bar before painting it: the escape codes of a painted string count
        # toward the field width, which would leave a short bar unpadded and shift
        # every column after it.
        cbar_text = cbar.ljust(BAR_WIDTH)
        if name is not None:
            cbar_text = c.paint(cbar_text, name)
        return (
            f"  {painted}{pad} {s.commits:>{cw}} {cbar_text}  "
            f"{c.sgr('32', plus.rjust(aw))} {c.sgr('31', minus.rjust(dw))}"
            + (f" {c.sgr('2', lbar)}" if lbar else "")
        )

    for label, name, s in rows:
        lines.append(
            row(label, c.paint(label, name), s,
                bar(s.commits, max_commits), bar(s.churn, max_churn), name)
        )  # fmt: skip
    if rest:
        label = f"… {len(rest)} other{'s' if len(rest) != 1 else ''}"
        lines.append(row(label, c.sgr("2", label), other, "", ""))
    return "\n".join(lines)


def main() -> int:
    p = argparse.ArgumentParser(description="Per-author commit and line summary of a git range.")
    p.add_argument(
        "revs", nargs="*", metavar="range",
        help="a revision range such as OLD..NEW, or any other `git log` revisions and "
        "options (put them after --); default: what the latest pull brought in",
    )  # fmt: skip
    p.add_argument("--min-commits", type=int, default=0, help="print nothing below this many commits")
    p.add_argument("--min-authors", type=int, default=0, help="print nothing below this many authors")
    p.add_argument("--top", type=int, default=10, help="authors to list before folding the rest (default 10)")
    p.add_argument("--color", choices=("auto", "always", "never"), default="auto", help="colour the output (default: when stdout is a terminal)")
    args = p.parse_args()

    colours = Colours(args.color == "always" or (args.color == "auto" and sys.stdout.isatty()))
    try:
        authors = collect(args.revs or [last_pull_range()], colours)
    except subprocess.CalledProcessError as e:
        sys.stderr.write(e.stderr)
        return e.returncode
    commits = sum(s.commits for s in authors.values())
    if not authors or commits < args.min_commits or len(authors) < args.min_authors:
        return 0
    print(render(authors, max(args.top, 1), colours))
    return 0


if __name__ == "__main__":
    sys.exit(main())
