"""Judging each branch and worktree: what stays, what goes, and the reason that groups the table."""

from concurrent.futures import Future
from dataclasses import dataclass, field
from datetime import datetime
from pathlib import Path

from .github import PrLookup, finish_pr_lookup
from .repo import TEST_BRANCH, Repo, Worktree, list_worktrees
from .util import POOL, plural
from .worktrees import in_use, unsaved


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


def judge(repo: Repo, b: Branch, prs: list[dict], behind: set[str], absorbed: set[str],
          preserved: set[str], rebased: dict[str, str], covered: dict[str, str], test_parent: dict[str, dict], pr_known: bool,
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
        verdict(3, "Every commit is on a remote branch or local main", finished=True)
    elif b.tip in covered and pr_known:
        verdict(4, "Every change is on a remote branch or local main", f"{covered[b.tip]} has what these commits changed", finished=True)
    else:
        detail = f"{plural(b.ahead, 'commit')}" + (" beyond the PR" if prs else "")
        if b.tip in preserved:
            # Work that landed elsewhere is safe, but a pushed branch may well have an open PR, which keeps it.
            detail += "; all on a remote branch or local main, but the PR lookup failed, so one may be open"
        elif b.tip in covered:
            detail += f"; {covered[b.tip]} has all of it, but the PR lookup failed, so one may be open"
        verdict(12, f"Commits not in {repo.default}", detail + (f"; {rebased[b.tip]}" if b.tip in rebased else ""))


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
    preserved, copies = on_remote.result()
    covered, gaps = repo.covered(copies)
    # What the list says about the copies: where they are, and for a tip that stays, how far off the closest is.
    rebased = {tip: "; ".join(filter(None, [r.note, r.newest, gaps.get(tip)])) for tip, r in copies.items()}
    tests = {n: b.tip for n, b in branches.items() if TEST_BRANCH.search(n) and b.ahead}
    open_now = open_prs.result() if open_prs else None
    test_parent = repo.test_parents(tests, open_now) if tests and open_now is not None else {}
    tests_unknown = open_prs is not None and open_now is None
    for b in everything:
        # A branch whose PR lookup failed has an unknown PR. A detached HEAD has none, and neither does a branch in
        # a repo with no lookup to make (origin is not on GitHub, or `gh` is missing): there is nothing to fail
        # there, so its PRs are known to be none, not unknown.
        judge(repo, b, prs.get(b.name, []), behind.get(b.name, set()), absorbed, preserved, rebased, covered, test_parent,
              pr_known=not b.name or not pr_lookup or b.name in prs, tests_unknown=tests_unknown)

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
