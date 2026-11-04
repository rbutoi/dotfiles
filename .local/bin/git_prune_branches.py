#!/usr/bin/env -S uv run --script
# PYTHON_ARGCOMPLETE_OK
# /// script
# requires-python = ">=3.11"
# dependencies = ["argcomplete"]
# ///
"""
Git Prune Branches
==================
Remove the local branches and git worktrees in one repo whose work is finished,
including the `worktree-<name>` branches that `claude --worktree`, EnterWorktree
and the worktree hook create and nothing ever deletes.

Usage:
    git_prune_branches.py              # list what would go and why, then ask
    git_prune_branches.py --dry-run    # list only
    git_prune_branches.py --yes        # remove without asking
    git_prune_branches.py --no-fetch   # skip `git fetch --prune` first
    git_prune_branches.py --delete-ignored   # also remove worktrees holding ignored files
    git_prune_branches.py -v           # also list every branch that stays, with its reason

A branch is finished when nothing on it is left to come back for:

- its pull request is merged or closed, and the local tip is at or behind the
  PR's head, so every commit on it is preserved on the forge; or
- its tip is already in the default branch, which is what an untouched
  `worktree-*` branch looks like; or
- merging it into the default branch would change nothing (`git merge-tree`),
  which catches squash merges and work that landed under another branch name.

An open PR, or commits the default branch and every closed PR lack, keeps a
branch. A worktree is judged by the same rules applied to its HEAD (a detached
HEAD is a branch with no name and no PR), and goes only when it is also clean,
unlocked, and no process has its cwd inside it. A worktree that is kept keeps
its branch, which is how the main checkout's branch is protected.

`git worktree remove` deletes ignored files with the directory, and an ignored
file can be the only copy of something (a local `.env`, notes), so a worktree
with any ignored file is kept and the files are listed. The exception is
REGENERABLE below, names that a build or install puts back; a repo adds its own
path globs with `git config --add prunebranches.regenerable '<glob>'`.
`--delete-ignored` lifts the check for a worktree that is otherwise finished:
it is removed with its ignored files, which the list names beforehand. Uncommitted
or untracked files are never lifted; that reason carries a file count and +/-
line totals for the tracked changes.

Why not `gh poi`: it only looks at PR state, so it never removes the `worktree-*`
branches (they never had a PR), and it leaves the worktree registrations behind.
Why not `git branch --merged`: the repos this is for squash-merge, so a merged
branch is never an ancestor of main. Branches are deleted regardless of merge state
for the same reason, after the checks above, and only if the tip has not moved since.
Removal runs concurrently: the worktrees side by side (deleting a `node_modules` is the
slow part), then every branch in one `update-ref` transaction.

Every check is one git call for all branches (`for-each-ref` with ahead-behind,
`merge-tree --stdin`, `cat-file --batch-check`; git 2.41+). PRs are looked up by
the local branch names only, in GraphQL batches that run concurrently with each
other and with the fetch: `gh pr list --state all` pages through every PR in the
repo one page at a time, which took 13s on a repo with a few thousand. The PR
lookup needs `gh` and the network; without them only the PR-free rules apply,
which never remove work that exists only locally. jj repos are refused: use
`worktree-hook.py prune`.
"""

import argparse
import json
import math
import os
import re
import shutil
import subprocess
import sys
from concurrent.futures import Future, ThreadPoolExecutor, as_completed
from datetime import datetime
from dataclasses import dataclass, field
from fnmatch import fnmatch
from functools import cached_property
from pathlib import Path
from typing import NoReturn

# Basename globs for ignored files a build or install recreates. `.npmrc` and
# `.env*` are deliberately absent: those can hold a token that exists nowhere else.
REGENERABLE = (
    "node_modules", ".venv", "venv", "__pycache__", "*.pyc", ".pytest_cache", ".ruff_cache",
    ".mypy_cache", ".cache", "dist", "build", ".build", "out", "target", "bin", "temp", ".work",
    "coverage", ".next", ".turbo", "*.tsbuildinfo", ".DS_Store", "uv.lock",
    ".rush", "rush-logs", "cdk.out",
)

# Everything slow is a subprocess, so threads are enough to overlap them.
POOL = ThreadPoolExecutor(max_workers=8)

_TTY = sys.stdout.isatty()


def _c(code: str) -> str:
    return code if _TTY else ""


RESET = _c("\033[0m")
BOLD = _c("\033[1m")
DIM = _c("\033[2m")
RED = _c("\033[31m")
GREEN = _c("\033[32m")
YELLOW = _c("\033[33m")
BLUE = _c("\033[34m")


def die(msg: str) -> NoReturn:
    print(f"{RED}git_prune_branches: {msg}{RESET}", file=sys.stderr)
    sys.exit(1)


def run(args: list[str], cwd: Path, check: bool = True, stdin: str | None = None) -> subprocess.CompletedProcess:
    p = subprocess.run(args, cwd=cwd, capture_output=True, text=True, input=stdin)
    if check and p.returncode != 0:
        die(f"{' '.join(args)} failed: {p.stderr.strip()}")
    return p


def chunks(items: list, size: int) -> list[list]:
    """`items` in near-equal chunks of at most `size`, so no one chunk is the straggler."""
    n = math.ceil(len(items) / size) if items else 0
    return [items[i::n] for i in range(n)]


@dataclass
class Repo:
    root: Path
    default: str  # remote-tracking ref, e.g. origin/main

    def git(self, *args: str, check: bool = True, stdin: str | None = None) -> subprocess.CompletedProcess:
        return run(["git", *args], self.root, check, stdin)

    def out(self, *args: str) -> str:
        return self.git(*args).stdout.strip()

    @cached_property
    def default_tree(self) -> str:
        # First read after the fetch, so it is the tree the fetch moved the default to.
        return self.out("rev-parse", f"{self.default}^{{tree}}")

    def present(self, oids: set[str]) -> set[str]:
        """The subset of `oids` this clone has, in one `cat-file` call."""
        lines = self.git("cat-file", "--batch-check=%(objectname) %(objecttype)", stdin="\n".join(oids) + "\n",
                         check=False).stdout.splitlines()
        return {line.split()[0] for line in lines if line.endswith(" commit")}

    def behind(self, heads: set[str]) -> dict[str, set[str]]:
        """Per local branch, which of `heads` its tip is at or behind, in one `for-each-ref` call."""
        if not heads:
            return {}
        order = sorted(heads)
        fmt = "%(refname:short)" + "".join(f" %(ahead-behind:{h})" for h in order)
        result = {}
        for line in self.out("for-each-ref", f"--format={fmt}", "refs/heads/").splitlines():
            name, *counts = line.split(" ")
            result[name] = {h for h, ahead in zip(order, counts[::2]) if ahead == "0"}
        return result

    def absorbed(self, tips: set[str]) -> set[str]:
        """The tips whose merge into the default branch changes nothing."""
        def merge(batch: list[str]) -> set[str]:
            out = self.git("merge-tree", "--stdin", "--write-tree", "--name-only", "--no-messages",
                           stdin="".join(f"{self.default} {t}\n" for t in batch), check=False).stdout
            # Each record is `status NUL tree NUL [conflicted path NUL]... NUL`; status 1 is clean.
            records = [r.split("\0") for r in out.split("\0\0") if r]
            return {t for t, r in zip(batch, records) if r[0] == "1" and r[1] == self.default_tree}
        # One `merge-tree --stdin` runs its merges in sequence; four of them finish in about a third the time.
        return set().union(*POOL.map(merge, chunks(sorted(tips), math.ceil(len(tips) / 4) or 1)))


@dataclass
class Worktree:
    path: Path
    head: str
    branch: str | None
    locked: bool


@dataclass
class Branch:
    name: str  # "" for a detached HEAD
    tip: str
    ahead: int  # commits not in the default branch
    date: datetime  # the tip's commit date, which the lists are sorted by
    finished: bool = False
    reason: str = ""
    pr: dict | None = None  # the PR the verdict rests on, shown beside the name


@dataclass
class Plan:
    remove: list[tuple[Worktree, Branch]] = field(default_factory=list)
    keep: list[tuple[Worktree, Branch]] = field(default_factory=list)
    stale: list[str] = field(default_factory=list)  # registrations whose directory is gone
    branches: list[Branch] = field(default_factory=list)
    # A removed worktree's leftover `worktree-<name>` branch, listed with it rather than with the branches.
    companions: dict[Path, Branch] = field(default_factory=dict)
    # Ignored files in a worktree to remove that the removal deletes too (`--delete-ignored`), shown beside it.
    ignored_lost: dict[Path, str] = field(default_factory=dict)


def find_repo() -> Repo:
    here = Path.cwd()
    if shutil.which("jj") and run(["jj", "root"], here, check=False).returncode == 0:
        die("this is a jj repo; use ~/.claude/hooks/worktree-hook/worktree-hook.py prune")
    common = run(["git", "rev-parse", "--path-format=absolute", "--git-common-dir"], here).stdout.strip()
    # The main worktree owns the common dir; running everything from there means
    # removing the worktree this was started in cannot pull the cwd out from under git.
    root = Path(common).parent
    p = run(["git", "symbolic-ref", "--short", "refs/remotes/origin/HEAD"], root, check=False)
    if p.returncode == 0:
        return Repo(root, p.stdout.strip())
    for cand in ("origin/main", "origin/master", "main", "master"):
        if run(["git", "rev-parse", "--verify", "-q", cand], root, check=False).returncode == 0:
            return Repo(root, cand)
    die("cannot find the default branch; run `git remote set-head origin -a`")


def list_worktrees(repo: Repo) -> list[Worktree]:
    """Every worktree with a directory, main first; `git worktree prune` handles the rest."""
    trees = []
    for block in repo.out("worktree", "list", "--porcelain").split("\n\n"):
        cur = dict(line.partition(" ")[::2] for line in block.splitlines())
        if "prunable" not in cur:
            b = cur.get("branch")
            trees.append(Worktree(Path(cur["worktree"]), cur.get("HEAD", ""),
                                  b.removeprefix("refs/heads/") if b else None, "locked" in cur))
    return trees


PR_BATCH = 50  # most branch names per GraphQL request; the requests run concurrently

PrLookup = list[tuple[list[str], Future]]


def start_pr_lookup(repo: Repo) -> PrLookup:
    """Ask origin's GitHub repo for each local branch's PRs, one request per batch, without waiting."""
    url = repo.git("remote", "get-url", "origin", check=False).stdout.strip()
    # scp-style `git@host:owner/name.git` or `scheme://[user@]host[:port]/owner/name[.git]`.
    m = re.fullmatch(r"(?:\w+://)?(?:[^@/]+@)?([^/:]+)(?::\d+)?[:/]([^/]+)/(.+?)(?:\.git)?/?", url)
    if not shutil.which("gh") or not m or "github" not in m[1]:
        return []
    host, owner, name = m.groups()
    names = repo.out("for-each-ref", "--format=%(refname:short)", "refs/heads/").splitlines()
    lookups = []
    for batch in chunks(names, PR_BATCH):
        # A JSON string literal is a valid GraphQL one, so json.dumps quotes any branch name.
        fields = " ".join(
            f"b{j}: pullRequests(headRefName: {json.dumps(n)}, states: [OPEN, CLOSED, MERGED], first: 20)"
            " { nodes { number title state url headRefOid isCrossRepository changedFiles additions deletions } }" for j, n in enumerate(batch))
        query = f"query($owner: String!, $name: String!) {{ repository(owner: $owner, name: $name) {{ {fields} }} }}"
        args = ["gh", "api", "graphql", "--hostname", host, "-f", f"owner={owner}", "-f", f"name={name}",
                "-f", f"query={query}"]
        lookups.append((batch, POOL.submit(run, args, repo.root, False)))
    return lookups


def finish_pr_lookup(lookups: PrLookup) -> dict[str, list[dict]]:
    """Same-repo PRs by head branch name; a branch whose batch failed is judged as PR-less."""
    by_head: dict[str, list[dict]] = {}
    for batch, future in lookups:
        p = future.result()
        if p.returncode != 0:
            print(f"{YELLOW}PR lookup failed for {len(batch)} branch(es), judging them without PRs: "
                  f"{p.stderr.strip()}{RESET}")
            continue
        found = json.loads(p.stdout)["data"]["repository"]
        for j, name in enumerate(batch):
            by_head[name] = [pr for pr in found[f"b{j}"]["nodes"] if not pr["isCrossRepository"]]
    return by_head


def judge(repo: Repo, b: Branch, prs: list[dict], behind: set[str], absorbed: set[str]) -> None:
    if open_pr := next((p for p in prs if p["state"] == "OPEN"), None):
        b.pr, b.reason = open_pr, "PR is open"
        return
    for pr in prs:
        if pr["headRefOid"] == b.tip or pr["headRefOid"] in behind:
            b.pr, b.finished, b.reason = pr, True, "every commit is on the PR"
            return
    b.pr = max(prs, key=lambda p: p["number"]) if prs else None
    if b.ahead == 0:
        b.finished, b.reason = True, f"nothing beyond {repo.default}"
    elif b.tip in absorbed:
        b.finished, b.reason = True, f"changes already in {repo.default}"
    else:
        b.reason = f"{b.ahead} commit(s) not in {repo.default}" + (" or the PR" if prs else "")


def cwd_holders() -> dict[str, list[str]] | None:
    """Process list per cwd; None when lsof is missing, which `in_use` reads as "in use"."""
    if not shutil.which("lsof"):
        return None
    p = subprocess.run(["lsof", "-w", "-a", "-d", "cwd", "-Fpcn"], capture_output=True, text=True)
    holders: dict[str, list[str]] = {str(Path.cwd().resolve()): ["this shell"]}
    pid = cmd = ""
    for line in p.stdout.splitlines():
        tag, val = line[:1], line[1:]
        if tag == "p":
            pid = val
        elif tag == "c":
            cmd = val
        elif tag == "n":
            holders.setdefault(val, []).append(f"{cmd}[{pid}]")
    return holders


def in_use(path: Path, holders: dict[str, list[str]] | None) -> list[str]:
    if holders is None:
        return ["unknown processes (no lsof to check)"]
    p = path.resolve()
    return [h for cwd, hs in holders.items() if Path(cwd).is_relative_to(p) for h in hs]


def plural(n: int, noun: str) -> str:
    return f"{n} {noun}{'' if n == 1 else 's'}"


def unsaved(path: Path, extra: list[str]) -> tuple[str, str]:
    """What removing this worktree would lose: (uncommitted work, ignored files), "" for each that is empty."""
    # `matching` reports each ignored path at the level its pattern matched, so a
    # lone `.npmrc` shows as itself rather than as its untracked parent directory.
    raw = iter(run(["git", "status", "--porcelain", "-z", "--ignored=matching", "-uall"], path,
                   check=False).stdout.split("\0"))
    entries = []
    for e in raw:
        if e:
            entries.append(e)
            if "R" in e[:2] or "C" in e[:2]:
                next(raw, None)  # a rename or copy is followed by its original path
    changed = [e for e in entries if not e.startswith("!! ")]
    dirty = ""
    if changed:
        untracked = sum(e.startswith("?? ") for e in changed)
        tracked = len(changed) - untracked
        added = deleted = 0
        # Untracked files have no diff to count lines of; they are counted by file only.
        for line in run(["git", "diff", "HEAD", "--numstat"], path, check=False).stdout.splitlines():
            a, d, _ = line.split("\t", 2)
            if a != "-":  # binary files report "-"
                added, deleted = added + int(a), deleted + int(d)
        parts = ([f"{plural(tracked, 'file')} +{added} -{deleted}"] if tracked else []) + \
                ([f"{untracked} untracked"] if untracked else [])
        dirty = "uncommitted: " + ", ".join(parts)
    precious = [p for p in (e[3:].rstrip("/") for e in entries if e.startswith("!! "))
                if not any(fnmatch(Path(p).name, g) for g in REGENERABLE)
                and not any(fnmatch(p, g) for g in extra)]
    more = f" and {len(precious) - 5} more" if len(precious) > 5 else ""
    return dirty, ", ".join(precious[:5]) + more


def plan(repo: Repo, pr_lookup: PrLookup, holders: Future, delete_ignored: bool) -> Plan:
    # `worktree prune --verbose` reports on stderr.
    result = Plan(stale=repo.git("worktree", "prune", "--dry-run", "--verbose").stderr.splitlines())
    main, *others = list_worktrees(repo)

    branches: dict[str, Branch] = {}
    fmt = f"%(refname:short) %(objectname) %(committerdate:unix) %(ahead-behind:{repo.default})"
    for line in repo.out("for-each-ref", f"--format={fmt}", "refs/heads/").splitlines():
        name, tip, date, ahead, _ = line.rsplit(" ", 4)
        branches[name] = Branch(name, tip, int(ahead), datetime.fromtimestamp(int(date)))
    detached = {wt.path: Branch("", wt.head, int(repo.out("rev-list", "--count", f"{repo.default}..{wt.head}")),
                                datetime.fromtimestamp(int(repo.out("show", "-s", "--format=%ct", wt.head))))
                for wt in others if wt.branch is None}

    everything = [*branches.values(), *detached.values()]
    absorbed = repo.absorbed({b.tip for b in everything if b.ahead})
    prs = finish_pr_lookup(pr_lookup)
    behind = repo.behind(repo.present({pr["headRefOid"] for ps in prs.values() for pr in ps}))
    for b in everything:
        judge(repo, b, prs.get(b.name, []), behind.get(b.name, set()), absorbed)

    reasons: dict[Path, str] = {}
    for wt in others:
        b = branches[wt.branch] if wt.branch else detached[wt.path]
        if not b.finished:
            reasons[wt.path] = b.reason
        elif wt.locked:
            reasons[wt.path] = "locked"
        elif users := in_use(wt.path, holders.result()):
            reasons[wt.path] = "in use by " + ", ".join(users[:3])
    extra = repo.git("config", "--get-all", "prunebranches.regenerable", check=False).stdout.split()
    candidates = [wt.path for wt in others if wt.path not in reasons]
    for path, (dirty, ignored) in zip(candidates, POOL.map(lambda path: unsaved(path, extra), candidates)):
        reasons[path] = dirty  # uncommitted work is never removed, flag or not
        if ignored and not dirty:
            if delete_ignored:
                result.ignored_lost[path] = ignored
            else:
                reasons[path] = "ignored files: " + ignored

    # A kept worktree keeps its branch; the default branch is kept as if checked out.
    blocked = {repo.default.split("/", 1)[-1], main.branch}
    for wt in others:
        b = branches[wt.branch] if wt.branch else detached[wt.path]
        if reason := reasons[wt.path]:
            b.reason = reason
            result.keep.append((wt, b))
            blocked.add(wt.branch)
        else:
            result.remove.append((wt, b))

    # Newest first.
    result.branches = sorted((b for n, b in branches.items() if n not in blocked), key=lambda b: b.date, reverse=True)
    for trees in result.remove, result.keep:
        trees.sort(key=lambda t: t[1].date, reverse=True)
    # A worktree is created on `worktree-<name>`, which stays behind once it switches to a real branch.
    for wt, _ in result.remove:
        b = branches.get(f"worktree-{wt.path.name}")
        if b and b.finished and b.name not in blocked and b.name != wt.branch:
            result.companions[wt.path] = b
    return result


Cell = tuple[str, str]  # (visible text, text as printed), so escapes don't count toward width


def plain(text: str) -> Cell:
    return text, text


TITLE_WIDTH = 40


def date_cell(date: datetime) -> Cell:
    # The day stops mattering once it is a past year's.
    return plain(f"{date:%b} {date.day}" if date.year == datetime.now().year else f"{date:%b %Y}")


def pr_cells(pr: dict | None) -> list[Cell]:
    """The PR number, linked, its state, title and size; leading the row since branch names run long."""
    if not pr:
        return [plain(""), plain(""), plain(""), plain("")]
    if not _TTY:
        # OSC-8 only renders on a terminal; piped output gets the URL itself.
        link = plain(pr["url"])
    else:
        text = f"#{pr['number']}"
        # ST-terminated (ESC \): ghostty ignores the BEL-terminated OSC-8 form.
        # Blue marks it as clickable, since terminals draw OSC-8 text like any other.
        link = (text, f"\033]8;;{pr['url']}\033\\{BLUE}{text}{RESET}\033]8;;\033\\")
    title = pr["title"]
    if len(title) > TITLE_WIDTH:
        title = title[: TITLE_WIDTH - 1].rstrip() + "…"
    files = f"{pr['changedFiles']} file{'' if pr['changedFiles'] == 1 else 's'}"
    added, deleted = f"+{pr['additions']}", f"-{pr['deletions']}"
    size = (f"{files} {added} {deleted}", f"{files} {GREEN}{added}{RESET} {RED}{deleted}{RESET}")
    return [link, plain(pr["state"].lower()), plain(title), size]


def section(title: str, rows: list[list[Cell]], count: int | None = None, collapsed: bool = False) -> None:
    """Rows as aligned columns, the last (the reason) dimmed; a column empty in every row is dropped."""
    if not rows:
        return
    n = len(rows) if count is None else count
    print(f"{BOLD}{title} ({n}){RESET}" + (f"  {DIM}-v lists them{RESET}" if collapsed else ""))
    if collapsed:
        return
    widths = [max(len(row[i][0]) for row in rows) for i in range(len(rows[0]))]
    for row in rows:
        cols = [shown + " " * (w - len(text)) for (text, shown), w in zip(row, widths) if w]
        if widths[-1]:
            cols[-1] = f"{DIM}{row[-1][1]}{RESET}"
        print("  " + "  ".join(cols).rstrip())


def show(p: Plan, verbose: bool) -> None:
    def tree_rows(trees: list[tuple[Worktree, Branch]]) -> list[list[Cell]]:
        rows = []
        for wt, b in trees:
            reason = b.reason
            if lost := p.ignored_lost.get(wt.path):
                reason += f"; also deletes ignored files: {lost}"
            rows.append([date_cell(b.date), *pr_cells(b.pr), plain(wt.path.name), plain(wt.branch or "detached"),
                         plain(reason)])
            if c := p.companions.get(wt.path):
                rows.append([date_cell(c.date), *pr_cells(c.pr), plain(""), plain(c.name), plain(c.reason)])
        return rows

    paired = {c.name for c in p.companions.values()}

    def branch_rows(finished: bool) -> list[list[Cell]]:
        return [[date_cell(b.date), *pr_cells(b.pr), plain(b.name), plain(b.reason)]
                for b in p.branches if b.finished == finished and b.name not in paired]

    section("Worktrees to remove", tree_rows(p.remove), count=len(p.remove))
    section("Stale worktree registrations to prune", [[plain(line)] for line in p.stale])
    section("Branches to delete", branch_rows(True))
    # Kept worktrees are always listed: each one is a directory still on disk, and
    # the reason may name ignored files that only exist there.
    section("Worktrees kept", tree_rows(p.keep))
    section("Branches kept", branch_rows(False), collapsed=not verbose)


def apply(repo: Repo, p: Plan) -> int:
    failures = 0

    def fail(what: str, why: str) -> None:
        nonlocal failures
        failures += 1
        print(f"{RED}kept {what}: {why}{RESET}")

    doomed = [b for b in p.branches if b.finished]

    def remove(wt: Worktree) -> subprocess.CompletedProcess:
        # No --force: git refuses again if the tree got dirty after the check.
        return repo.git("worktree", "remove", str(wt.path), check=False)

    # Deleting a worktree's directory (`node_modules` and friends) is the slow part, and
    # each one is independent, so they run side by side and report as they finish.
    futures = {POOL.submit(remove, wt): wt for wt, _ in p.remove}
    for future in as_completed(futures):
        wt, r = futures[future], future.result()
        if r.returncode:
            fail(str(wt.path), r.stderr.strip())
            doomed = [b for b in doomed if b.name != wt.branch]
        else:
            print(f"{GREEN}removed{RESET} {wt.path}")
    repo.git("worktree", "prune")

    # `update-ref -d` is not stopped by a checkout the way `branch -D` is, so look again
    # for a branch some worktree has picked up since the plan.
    checked_out = {wt.branch for wt in list_worktrees(repo)}
    for b in doomed:
        if b.name in checked_out:
            fail(b.name, "it is checked out")
    doomed = [b for b in doomed if b.name not in checked_out]

    # One transaction deletes every branch whose tip is still the one that was checked, and
    # takes the ref locks once; a deletion per process spends its time on the lock.
    # The transaction is all or nothing, so if any tip moved, fall back to one at a time.
    def delete(branches: list[Branch]) -> subprocess.CompletedProcess:
        return repo.git("update-ref", "--stdin", check=False,
                        stdin="".join(f"delete refs/heads/{b.name} {b.tip}\n" for b in branches))

    if (r := delete(doomed)).returncode == 0:
        deleted = doomed
    else:
        deleted = []
        for b in doomed:
            if (r := delete([b])).returncode:
                fail(b.name, "it moved since the check" if repo.git("rev-parse", "--verify", "-q", f"refs/heads/{b.name}", check=False).stdout.strip()
                     != b.tip else r.stderr.strip())
            else:
                deleted.append(b)
    for b in deleted:
        # The tip is the undo: `git branch <name> <tip>` while the object is still around.
        print(f"{GREEN}deleted{RESET} {b.name} {DIM}(was {b.tip}){RESET}")
    return failures


def main() -> None:
    ap = argparse.ArgumentParser(description="Remove finished local branches and git worktrees.")
    ap.add_argument("--dry-run", action="store_true", help="list only")
    ap.add_argument("--yes", action="store_true", help="remove without asking")
    ap.add_argument("--no-fetch", action="store_true", help="skip git fetch --prune")
    ap.add_argument("--delete-ignored", "--delete-gitignored", action="store_true",
                    help="remove finished worktrees even if they hold ignored files that exist nowhere else")
    ap.add_argument("-v", "--verbose", action="store_true", help="list kept branches with reasons")
    if "_ARGCOMPLETE" in os.environ:
        # Tab completion re-runs the script with this set; `autocomplete` prints the
        # candidates and exits. Imported only here so a normal run never loads it.
        # ty checks outside the script's `uv run --script` environment, which is the only place argcomplete is installed.
        import argcomplete  # ty: ignore[unresolved-import]
        argcomplete.autocomplete(ap)
    args = ap.parse_args()

    repo = find_repo()
    # Neither waits on the fetch, so both run behind it.
    pr_lookup = start_pr_lookup(repo)
    holders = POOL.submit(cwd_holders)
    if not args.no_fetch:
        print(f"{DIM}fetching…{RESET}", flush=True)
        repo.git("fetch", "--prune", "--quiet", "origin", check=False)
    p = plan(repo, pr_lookup, holders, args.delete_ignored)
    show(p, args.verbose)
    n_branches = sum(b.finished for b in p.branches)
    if not (p.remove or p.stale or n_branches) or args.dry_run:
        return
    if not args.yes:
        if not sys.stdin.isatty():
            print(f"{DIM}no terminal to confirm on; rerun with --yes{RESET}")
            return
        if input(f"Remove {len(p.remove)} worktree(s) and {n_branches} branch(es)? [y/N] ").lower() != "y":
            return
    sys.exit(1 if apply(repo, p) else 0)


if __name__ == "__main__":
    os.environ.setdefault("GIT_TERMINAL_PROMPT", "0")
    main()
