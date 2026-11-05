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
  which catches squash merges and work that landed under another branch name; or
- every commit past the default branch also exists on a remote-tracking ref, by
  commit or by patch-id (`git patch-id --stable`), so it can be fetched back: a
  branch that was pushed, a stack whose commits live on its PRs' branches, a local
  copy that was rebased. A merge commit counts only when the remote has that very
  commit, since its conflict resolutions have no patch-id to match.

An open PR, or commits that exist only in this clone (not in the default branch,
not on a closed PR, not on any remote branch), keeps a branch. When some of
those commits match a remote branch's by author and date, the list says so: that is
the mark of a rebase whose conflicts changed the patch, usually scratch from an
earlier attempt, but nothing there proves the later version kept every change. A test branch, one named like `fix/tmp/...` or `...-tmp-...`, that is an open PR's branch plus
a throwaway commit is how a change gets its CI run before it is ready, and the next run reuses it,
so it is kept and flagged instead of judged by the rules above. Its PR is found by walking the
branch's first-parent commits below its own and asking which open PR's branch holds one.

A worktree is judged by the same rules applied to its HEAD (a detached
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
The output is one ruled table, rows grouped by what happens to them and why, sized to the
terminal (`COLUMNS` when piped). A worktree and its branch share a row, and a row is one line: its
note, if it has one, is the last column, cut with `…` where it does not fit. `-v` writes every note
out in full under its row, adds each PR's title and size, and lists the kept branches that have
no worktree.

Each row names the Claude Code session behind it when the transcript is still on disk, so a
leftover can be traced to the work it came from. A subagent's `agent-<hex>` worktree (and its
`worktree-agent-<hex>` branch) comes from the subagent's `.meta.json`, which sits in the session that
spawned it. Any other worktree comes from the sessions started inside it, which Claude keeps in a
project directory named for its path, or else from sessions of the repo's own project whose records
have it as their working directory. A branch with no worktree comes from the `gitBranch` its records
carry. The newest session shows, with a count of earlier ones; `-v` lists them with the
`claude --resume` command that reopens each. The searches need `rg`, so without it only the first two
kinds of match are found.

Removal runs concurrently: the worktrees side by side (deleting a `node_modules` is the
slow part), then every branch in one `update-ref` transaction.

Every check is one git call for all branches (`for-each-ref` with ahead-behind,
`merge-tree --stdin`, `cat-file --batch-check`, one `log | patch-id` pass; git 2.41+). PRs are looked up by
the local branch names only (plus one paged query for every open PR, made only when a test
branch exists), in GraphQL batches that run concurrently with each
other and with the fetch: `gh pr list --state all` pages through every PR in the
repo one page at a time, which took 13s on a repo with a few thousand. The PR
lookup needs `gh` and the network; without them only the PR-free rules apply,
which never remove work that exists only locally. The remote-branch rule is not one of them: a
pushed branch may have an open PR, so it needs that branch's PR lookup to have succeeded and
otherwise keeps the branch, saying why. A failed lookup of the open PRs likewise keeps every
test branch. jj repos are refused: use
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
import textwrap
from collections import Counter
from concurrent.futures import Future, ThreadPoolExecutor, as_completed
from datetime import datetime
from dataclasses import dataclass, field
from fnmatch import fnmatch
from functools import cache, cached_property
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

# A throwaway branch for running a PR's CI with a temporary change: `fix/tmp/x`, `fix/tmp-x`, `fix/PLA-1-tmp-x`.
TEST_BRANCH = re.compile(r"(^|[/-])tmp([/-]|$)")
TEST_DEPTH = 12  # commits below its own that are checked for the open PR a test branch was cut from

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

    def on_remote(self, tips: set[str]) -> tuple[set[str], dict[str, str]]:
        """(the tips whose every commit past the default branch is also on a remote-tracking ref,
        a note per other tip naming the remote branches its commits were rebased from)."""
        if not tips:
            return set(), {}
        ours = [*sorted(tips), f"^{self.default}", "--"]
        # Children before parents, so walking it backwards visits a commit after its parents.
        parents, author = {}, {}
        for line in self.out("log", "--topo-order", "--format=%H %ae %at %P", *ours).splitlines():
            c, email, when, *ps = line.split()
            parents[c], author[c] = ps, (email, when)
        # What the remote has that the default branch lacks, keyed by who wrote it and when.
        remote, remote_by_author = set(), {}
        for line in self.out("log", "--remotes=origin", "--format=%H %ae %at", *ours[len(tips):]).splitlines():
            c, *key = line.split()
            remote.add(c)
            remote_by_author[tuple(key)] = c
        # One pass fingerprints both sides. Empty commits have no patch-id and nothing to lose.
        with subprocess.Popen(["git", "log", "--no-merges", "--no-ext-diff", "-p", "--format=commit %H",
                               "--remotes=origin", *ours], cwd=self.root, stdout=subprocess.PIPE, text=True) as log:
            ids = subprocess.run(["git", "patch-id", "--stable"], cwd=self.root, stdin=log.stdout,
                                 capture_output=True, text=True).stdout
        patch = {c: p for p, c in (line.split() for line in ids.splitlines())}
        remote_patches = {patch[c] for c in remote if c in patch}
        on, safe = {}, {}
        for c in reversed(list(parents)):
            on[c] = c in remote or (len(parents[c]) < 2 and (c not in patch or patch[c] in remote_patches))
            # A parent outside `parents` is on the default branch's side.
            safe[c] = on[c] and all(safe.get(p, True) for p in parents[c])

        # A rebase keeps a commit's author and date but changes its patch whenever a conflict was resolved
        # or the base moved under it, so a local commit that matches a remote one on those, though not
        # on patch, is a rebased copy. Authorship can collide, so this only annotates; it never decides.
        notes = {}
        for tip in tips - {t for t in tips if safe.get(t)}:
            seen, stack, only_here, copies = set(), [tip], 0, []
            while stack:
                c = stack.pop()
                if c in seen or c not in parents:
                    continue
                seen.add(c)
                stack.extend(parents[c])
                if not on[c] and len(parents[c]) < 2:
                    if copy := remote_by_author.get(author[c]):
                        copies.append(copy)
                    else:
                        only_here += 1
            if copies:
                # A stack's commits sit on every branch above them, so name the branches that hold the most.
                tally = Counter(n for c in copies[:5] for n in self.out("branch", "-r", "--contains", c).split()
                                if n != "->" and not n.endswith("/HEAD"))
                total = len(copies) + only_here
                how = "all look" if not only_here else f"{len(copies)} look"
                notes[tip] = f"{total} unpushed, {how} rebased from {tally.most_common(1)[0][0]}"
        return {t for t in tips if safe.get(t)}, notes

    def test_parents(self, tips: dict[str, str], open_prs: dict[str, dict]) -> dict[str, dict]:
        """The open PR each test branch (name to tip) was cut from, for those that have one.

        A test branch is a PR's branch plus a commit or two that only exist to trigger CI, so an open PR's
        branch containing a commit below the branch's own names the PR. If the PR was rebased and
        force-pushed since, no branch contains that commit any more, but the rebased copy keeps its
        author and date, so a commit matching on those finds it. The PR comes back with `rebased` set."""
        def holders(commit: str, skip: str) -> list[dict]:
            held = self.out("for-each-ref", "--contains", commit, "--format=%(refname:short)",
                            "refs/remotes/origin/").split()
            return [open_prs[n] for n in (h.removeprefix("origin/") for h in held) if n in open_prs and n != skip]

        def below(name: str, tip: str) -> list[tuple[str, tuple[str, str]]]:
            """The commits under the branch's own, nearest first, with their author and date."""
            lines = self.out("log", "--first-parent", "-n", str(TEST_DEPTH + 1), "--format=%H %ae %at", tip,
                             f"^{self.default}").splitlines()
            return [(c, (e, t)) for c, e, t in (line.split() for line in lines[1:])]

        def contained(item: tuple[str, str]) -> dict | None:
            name, tip = item
            for c, _ in below(name, tip):
                # A stack's upper PRs contain the lower ones' commits; the lowest was opened first.
                if prs := holders(c, name):
                    return min(prs, key=lambda pr: pr["number"])
            return None

        found = {name: pr for (name, _), pr in zip(tips.items(), POOL.map(contained, tips.items())) if pr}
        missing = {n: t for n, t in tips.items() if n not in found}
        if missing:
            by_author: dict[tuple[str, str], list[str]] = {}
            for line in self.out("log", "--remotes=origin", "--format=%H %ae %at", f"^{self.default}").splitlines():
                c, e, t = line.split()
                by_author.setdefault((e, t), []).append(c)
            for name, tip in missing.items():
                for c, key in below(name, tip):
                    prs = [pr for copy in by_author.get(key, []) if copy != c for pr in holders(copy, name)]
                    if prs:
                        found[name] = {**min(prs, key=lambda pr: pr["number"]), "rebased": True}
                        break
        return found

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
    # What the table groups by: groups sort by rank, `group` is the heading, `detail` is the per-row remark.
    rank: int = 12
    group: str = ""
    detail: str = ""
    pr: dict | None = None  # the PR the verdict rests on, shown beside the name
    parent_pr: dict | None = None  # for a test branch, the open PR it was cut from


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


def github_origin(repo: Repo) -> tuple[str, str, str] | None:
    """(host, owner, name) of origin when `gh` can ask it about PRs."""
    url = repo.git("remote", "get-url", "origin", check=False).stdout.strip()
    # scp-style `git@host:owner/name.git` or `scheme://[user@]host[:port]/owner/name[.git]`.
    m = re.fullmatch(r"(?:\w+://)?(?:[^@/]+@)?([^/:]+)(?::\d+)?[:/]([^/]+)/(.+?)(?:\.git)?/?", url)
    if not shutil.which("gh") or not m or "github" not in m[1]:
        return None
    return m[1], m[2], m[3]


def start_pr_lookup(repo: Repo, names: list[str]) -> PrLookup:
    """Ask origin's GitHub repo for each local branch's PRs, one request per batch, without waiting."""
    if not (origin := github_origin(repo)):
        return []
    host, owner, name = origin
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


OPEN_PRS_QUERY = """query($owner: String!, $name: String!, $cursor: String) {
  repository(owner: $owner, name: $name) {
    pullRequests(states: OPEN, first: 100, after: $cursor) {
      pageInfo { hasNextPage endCursor }
      nodes { number title url headRefName isCrossRepository }
    }
  }
}"""


def fetch_open_prs(repo: Repo, origin: tuple[str, str, str]) -> dict[str, dict] | None:
    """Every open same-repo PR by head branch name, paged 100 at a time; None if the lookup fails."""
    host, owner, name = origin
    prs: dict[str, dict] = {}
    cursor = None
    while True:
        args = ["gh", "api", "graphql", "--hostname", host, "-f", f"owner={owner}", "-f", f"name={name}",
                "-f", f"query={OPEN_PRS_QUERY}", *(["-f", f"cursor={cursor}"] if cursor else [])]
        p = run(args, repo.root, False)
        if p.returncode != 0:
            print(f"{YELLOW}open PR lookup failed, keeping the test branches: {p.stderr.strip()}{RESET}", file=sys.stderr)
            return None
        page = json.loads(p.stdout)["data"]["repository"]["pullRequests"]
        prs.update({pr["headRefName"]: pr for pr in page["nodes"] if not pr["isCrossRepository"]})
        if not page["pageInfo"]["hasNextPage"]:
            return prs
        cursor = page["pageInfo"]["endCursor"]


def start_open_prs(repo: Repo, names: list[str]) -> Future | None:
    """The open PRs, fetched in the background, but only for a repo that has a test branch to place."""
    if not any(TEST_BRANCH.search(n) for n in names) or not (origin := github_origin(repo)):
        return None
    return POOL.submit(fetch_open_prs, repo, origin)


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


def judge(repo: Repo, b: Branch, prs: list[dict], behind: set[str], absorbed: set[str],
          preserved: set[str], rebased: dict[str, str], test_parent: dict[str, dict], pr_known: bool,
          tests_unknown: bool) -> None:
    def verdict(rank: int, group: str, detail: str = "", finished: bool = False) -> None:
        b.rank, b.group, b.detail, b.finished = rank, group, detail, finished

    if open_pr := next((p for p in prs if p["state"] == "OPEN"), None):
        b.pr = open_pr
        verdict(10, "PR is open")
        return
    if parent := test_parent.get(b.name):
        b.parent_pr = parent
        since = " (since rebased)" if parent.get("rebased") else ""
        verdict(11, "Test branch on top of an open PR", f"cut from {parent['headRefName']}{since}")
        return
    if tests_unknown and b.ahead and TEST_BRANCH.search(b.name):
        verdict(11, "Test branch; its open PR could not be looked up", "kept until the lookup works")
        return
    for pr in prs:
        if pr["headRefOid"] == b.tip or pr["headRefOid"] in behind:
            b.pr = pr
            verdict(0, "PR merged or closed; every commit is on it", finished=True)
            return
    b.pr = max(prs, key=lambda p: p["number"]) if prs else None
    if b.ahead == 0:
        verdict(1, f"Nothing beyond {repo.default}", finished=True)
    elif b.tip in absorbed:
        verdict(2, f"Changes already in {repo.default}", "squashed, or landed under another branch", finished=True)
    elif b.tip in preserved and pr_known:
        verdict(3, "Every commit is on a remote branch", finished=True)
    else:
        detail = f"{plural(b.ahead, 'commit')}" + (" beyond the PR" if prs else "")
        if b.tip in preserved:
            # Pushed work is safe, but a pushed branch may well have an open PR, which keeps it.
            detail += "; all pushed, but the PR lookup failed, so one may be open"
        verdict(12, f"Commits not in {repo.default}", detail + (f"; {rebased[b.tip]}" if b.tip in rebased else ""))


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


CLAUDE_PROJECTS = Path(os.environ.get("CLAUDE_CONFIG_DIR") or Path.home() / ".claude") / "projects"


@dataclass
class Origin:
    sessions: list[tuple[str, str]]  # (id, title) of the newest few sessions behind a row
    total: int  # how many there are
    task: str = ""  # for a subagent, what it was asked to do, as its parent described it


@cache
def transcript_title(transcript: Path) -> str:
    """A session's title: the one the user gave it, else the generated one, else the start of its id."""
    # The title is a record repeated through the transcript, so the tail has the current one; a transcript
    # too short or too new to have it there is read whole.
    last: dict[str, str] = {}
    try:
        size = transcript.stat().st_size
        with open(transcript, "rb") as f:
            for start in (max(0, size - 262144), 0):
                f.seek(start)
                for line in f.read().decode(errors="replace").splitlines():
                    for kind in ("custom-title", "ai-title"):
                        if f'"type":"{kind}"' in line.replace('"type": "', '"type":"'):
                            last[kind] = line
                if last or start == 0:
                    break
    except OSError:
        pass
    for kind, key in (("custom-title", "customTitle"), ("ai-title", "aiTitle")):
        if kind in last:
            try:
                return json.loads(last[kind])[key]
            except (ValueError, KeyError):
                pass
    return transcript.stem[:8]


def project_dir(path: Path) -> Path:
    """Where Claude Code keeps the sessions started in `path`: its name with every character outside [A-Za-z0-9] a `-`."""
    return CLAUDE_PROJECTS / re.sub(r"[^a-zA-Z0-9]", "-", str(path))


def newest_first(transcripts) -> list[Path]:
    return sorted(transcripts, key=lambda t: t.stat().st_mtime, reverse=True)


Sessions = dict[str, set[Path]]  # a value found in transcripts, to the sessions whose records have it


def scan_transcripts(roots: list[Path], pattern: str) -> Sessions:
    """Each distinct value that the regex's group captures in records under `roots`, with the sessions it is in.

    One `rg` pass answers for every row at once; a pass per row would read the transcripts, hundreds of
    megabytes of them, once each. Needs `rg`, and finds nothing without it."""
    if not (rg := shutil.which("rg")) or not roots:
        return {}
    out = subprocess.run([rg, "-o", "-N", "--no-messages", "--with-filename", "--glob", "*.jsonl", "-r", "$1",
                          pattern, "--", *map(str, roots)], capture_output=True, text=True).stdout
    found: Sessions = {}
    # Every record repeats its pair; the set keeps one of each.
    for line in set(out.splitlines()):
        file, _, value = line.partition(":")
        path = Path(file)
        # A subagent's transcript is `<session>/subagents/agent-<id>.jsonl`; its session is the directory above.
        found.setdefault(value, set()).add(path.parent.parent.with_suffix(".jsonl") if "subagents" in path.parts else path)
    return found


def load_sessions(repo: Repo) -> tuple[Sessions, Sessions]:
    """(sessions by working directory, sessions by git branch) over the repo's projects, searched concurrently."""
    roots = [d for d in CLAUDE_PROJECTS.glob(f"{project_dir(repo.root).name}*") if d.is_dir()]
    by_cwd = POOL.submit(scan_transcripts, roots, r'"cwd":"([^"]*)"')
    by_branch = POOL.submit(scan_transcripts, roots, r'"gitBranch":"([^"]*)"')
    return by_cwd.result(), by_branch.result()


def agent_origin(name: str) -> Origin | None:
    """The session that spawned an `agent-<hex>` worktree or `worktree-agent-<hex>` branch, from the subagent's metadata."""
    m = re.fullmatch(r"(?:worktree-)?agent-([0-9a-f]+)", name)
    meta = next(CLAUDE_PROJECTS.glob(f"*/*/subagents/agent-{m[1]}.meta.json"), None) if m else None
    if not meta:
        return None
    session = meta.parent.parent
    try:
        task = json.loads(meta.read_text()).get("description", "")
    except (OSError, ValueError):
        task = ""
    return Origin([(session.name, transcript_title(session.with_suffix(".jsonl")))], 1, task)


def find_origin(sessions: tuple[Sessions, Sessions], path: Path | None, branch: str | None) -> Origin | None:
    """The Claude Code sessions behind a worktree (`path`) or a branch with none, if their transcripts remain."""
    for name in (path.name if path else "", branch or ""):
        if origin := agent_origin(name):
            return origin
    by_cwd, by_branch = sessions
    transcripts: list[Path] = []
    if path:
        own = project_dir(path)
        transcripts = newest_first(own.glob("*.jsonl")) if own.is_dir() else []
        if not transcripts:
            # Started from the repo itself and moved in (`EnterWorktree`): every record names its directory.
            transcripts = newest_first(set().union(*(files for cwd, files in by_cwd.items()
                                                     if cwd == str(path) or cwd.startswith(f"{path}/"))))
    elif branch:
        transcripts = newest_first(by_branch.get(branch, ()))
    return Origin([(t.stem, transcript_title(t)) for t in transcripts[:3]], len(transcripts)) if transcripts else None


def origin_notes(o: Origin) -> tuple[str, list[str]]:
    """(the row's one-line note, the lines `-v` adds) for a row's sessions."""
    note = f'session "{o.sessions[0][1]}"' + (f" +{o.total - 1} earlier" if o.total > 1 else "")
    more = ([f"task: {o.task}"] if o.task else []) + [f"claude --resume {o.sessions[0][0]}"] + \
        [f'earlier: "{title}" · {sid[:8]}' for sid, title in o.sessions[1:]]
    return note, more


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
        dirty = ", ".join(parts)
    precious = [p for p in (e[3:].rstrip("/") for e in entries if e.startswith("!! "))
                if not any(fnmatch(Path(p).name, g) for g in REGENERABLE)
                and not any(fnmatch(p, g) for g in extra)]
    more = f" and {len(precious) - 5} more" if len(precious) > 5 else ""
    return dirty, ", ".join(precious[:5]) + more


def plan(repo: Repo, pr_lookup: PrLookup, holders: Future, delete_ignored: bool,
         open_prs: Future | None) -> Plan:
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
    ahead_tips = {b.tip for b in everything if b.ahead}
    on_remote = POOL.submit(repo.on_remote, ahead_tips)
    absorbed = repo.absorbed(ahead_tips)
    prs = finish_pr_lookup(pr_lookup)
    behind = repo.behind(repo.present({pr["headRefOid"] for ps in prs.values() for pr in ps}))
    preserved, rebased = on_remote.result()
    tests = {n: b.tip for n, b in branches.items() if TEST_BRANCH.search(n) and b.ahead}
    open_now = open_prs.result() if open_prs else None
    test_parent = repo.test_parents(tests, open_now) if tests and open_now is not None else {}
    tests_unknown = open_prs is not None and open_now is None
    for b in everything:
        # A branch whose PR lookup failed, or never ran, has an unknown PR; a detached HEAD has none.
        judge(repo, b, prs.get(b.name, []), behind.get(b.name, set()), absorbed, preserved, rebased, test_parent,
              pr_known=not b.name or b.name in prs, tests_unknown=tests_unknown)

    # Why a worktree stays, as the (rank, group, detail) of the table row it is listed under.
    reasons: dict[Path, tuple[int, str, str]] = {}
    for wt in others:
        b = branches[wt.branch] if wt.branch else detached[wt.path]
        if not b.finished:
            reasons[wt.path] = (b.rank, b.group, b.detail)
        elif wt.locked:
            reasons[wt.path] = (13, "Locked", "")
        elif users := in_use(wt.path, holders.result()):
            reasons[wt.path] = (14, "In use by a process", ", ".join(users[:3]))
    extra = repo.git("config", "--get-all", "prunebranches.regenerable", check=False).stdout.split()
    candidates = [wt.path for wt in others if wt.path not in reasons]
    for path, (dirty, ignored) in zip(candidates, POOL.map(lambda path: unsaved(path, extra), candidates)):
        if dirty:  # uncommitted work is never removed, flag or not
            reasons[path] = (15, "Uncommitted changes", dirty)
        elif ignored:
            if delete_ignored:
                result.ignored_lost[path] = ignored
            else:
                reasons[path] = (16, "Holds ignored files that exist nowhere else", ignored)

    # A kept worktree keeps its branch; the default branch is kept as if checked out.
    blocked = {repo.default.split("/", 1)[-1], main.branch}
    for wt in others:
        b = branches[wt.branch] if wt.branch else detached[wt.path]
        if reason := reasons.get(wt.path):
            b.rank, b.group, b.detail = reason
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
    if not _TTY:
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
                            + ("" if _TTY else f"  {pr['url']}"))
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

        print(cols([plain(h) if not _TTY else (h, f"{BOLD}{h}{RESET}") for h in header]))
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
    ap.add_argument("-v", "--verbose", action="store_true", help="write each note out in full under its row, with the PR's title, and list kept branches that have no worktree")
    if "_ARGCOMPLETE" in os.environ:
        # Tab completion re-runs the script with this set; `autocomplete` prints the
        # candidates and exits. Imported only here so a normal run never loads it.
        # ty checks outside the script's `uv run --script` environment, which is the only place argcomplete is installed.
        import argcomplete  # ty: ignore[unresolved-import]
        argcomplete.autocomplete(ap)
    args = ap.parse_args()

    repo = find_repo()
    # Neither waits on the fetch, so both run behind it.
    names = repo.out("for-each-ref", "--format=%(refname:short)", "refs/heads/").splitlines()
    pr_lookup = start_pr_lookup(repo, names)
    open_prs = start_open_prs(repo, names)
    holders = POOL.submit(cwd_holders)
    if not args.no_fetch:
        print(f"{DIM}fetching…{RESET}", flush=True)
        repo.git("fetch", "--prune", "--quiet", "origin", check=False)
    p = plan(repo, pr_lookup, holders, args.delete_ignored, open_prs)
    show(repo, p, args.verbose)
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
    try:
        main()
    except KeyboardInterrupt:
        # The terminal sent the interrupt to every git and gh child too. Python would otherwise wait
        # for the pool's queued lookups before exiting, so drop them and leave without the join.
        POOL.shutdown(wait=False, cancel_futures=True)
        print(f"\n{DIM}interrupted{RESET}", file=sys.stderr, flush=True)
        os._exit(130)
