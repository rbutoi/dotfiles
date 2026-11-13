"""The git side: one repo's refs, commits and worktrees, asked about in as few git calls as possible."""

import math
import re
import shutil
import subprocess
from collections import Counter
from dataclasses import dataclass
from datetime import datetime
from functools import cached_property
from pathlib import Path

from .util import POOL, chunks, die, plural, run, span


# A throwaway branch for running a PR's CI with a temporary change: `fix/tmp/x`, `fix/tmp-x`, `fix/PLA-1-tmp-x`.
TEST_BRANCH = re.compile(r"(^|[/-])tmp([/-]|$)")
COPY_BRANCHES = 8  # remote branches a tip's rebased copies are tried against
TEST_DEPTH = 12  # commits below its own that are checked for the open PR a test branch was cut from


@dataclass
class Rebase:
    """A tip's unpushed commits that a remote branch has copies of by author and date, not by patch."""
    note: str  # "5 unpushed, all look rebased from origin/x"
    branches: list[str]  # the remote branches holding the copies, the one holding most first
    newest: str = ""  # "the copy there is 30 minutes newer (...)": the last copied commit here against its copy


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

    @cached_property
    def local_default(self) -> list[str]:
        """The local branch behind the default (`refs/heads/main` for origin/main), as a one-item list to splice into a
        rev list, or empty if there is none. Local `main` often runs ahead of `origin/main` for a while, and work that
        landed there is as safe as work on a remote branch: this is a branch, not something that gets pruned."""
        name = self.default.split("/", 1)[-1]
        ref = f"refs/heads/{name}"
        found = name != self.default and self.git("rev-parse", "--verify", "-q", ref, check=False).returncode == 0
        return [ref] if found else []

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

    def on_remote(self, tips: set[str]) -> tuple[set[str], dict[str, Rebase]]:
        """(the tips whose every commit past the default branch is also on a remote-tracking ref or the local
        default branch, for each other tip, the branches its commits were rebased from)."""
        if not tips:
            return set(), {}
        ours = [*sorted(tips), f"^{self.default}", "--"]
        # Children before parents, so walking it backwards visits a commit after its parents.
        parents, author, committed = {}, {}, {}
        for line in self.out("log", "--topo-order", "--format=%H %ae %at %ct %P", *ours).splitlines():
            c, email, when, ct, *ps = line.split()
            parents[c], author[c], committed[c] = ps, (email, when), int(ct)
        # What the remote has that the default branch lacks, keyed by who wrote it and when.
        remote, remote_by_author = set(), {}
        for line in self.out("log", "--remotes=origin", *self.local_default, "--format=%H %ae %at %ct",
                              *ours[len(tips):]).splitlines():
            c, email, when, ct = line.split()
            remote.add(c)
            remote_by_author[email, when] = c
            committed[c] = int(ct)
        # One pass fingerprints both sides. Empty commits have no patch-id and nothing to lose.
        with subprocess.Popen(["git", "log", "--no-merges", "--no-ext-diff", "-p", "--format=commit %H",
                               "--remotes=origin", *self.local_default, *ours], cwd=self.root,
                              stdout=subprocess.PIPE, text=True) as log:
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
            seen, stack, only_here, copies, pairs = set(), [tip], 0, [], []
            while stack:
                c = stack.pop()
                if c in seen or c not in parents:
                    continue
                seen.add(c)
                stack.extend(parents[c])
                if not on[c] and len(parents[c]) < 2:
                    if copy := remote_by_author.get(author[c]):
                        copies.append(copy)
                        pairs.append((c, copy))
                    else:
                        only_here += 1
            if copies:
                # A stack's commits sit on every branch above them, so name the branches that hold the most.
                tally = Counter(n for c in copies[:5]
                                for n in self.out("for-each-ref", "--contains", c, "--format=%(refname:short)",
                                                  "refs/remotes/origin/", *self.local_default).split()
                                if n != "origin" and not n.endswith("/HEAD"))
                total = len(copies) + only_here
                how = "all look" if not only_here else f"{len(copies)} look"
                # Author dates are equal by construction, so the committer dates are what say which copy is newer.
                mine, theirs = max(pairs, key=lambda p: committed[p[0]])
                stamp = lambda t: datetime.fromtimestamp(t).strftime("%b %d %H:%M")
                gap = committed[theirs] - committed[mine]
                newest = ("the copy there is " + span(gap) + " newer" if gap > 0 else
                          "this is " + span(-gap) + " newer than the copy there" if gap < 0 else
                          "same commit time as the copy there") + \
                         f" ({stamp(committed[mine])} here, {stamp(committed[theirs])} there)"
                notes[tip] = Rebase(f"{total} unpushed, {how} rebased from {tally.most_common(1)[0][0]}",
                                    [n for n, _ in tally.most_common(COPY_BRANCHES)], newest)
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

    def covered(self, rebased: dict[str, Rebase]) -> tuple[dict[str, str], dict[str, str]]:
        """Whether the remote branches holding a tip's rebased copies already have everything the tip changes.

        Author and date say a pushed commit is a copy of a local one; they cannot say the copy kept every
        change, since `--amend` and a conflicted rebase keep both too. So each tip is merged, in memory, into
        each branch that holds a copy: if that changes nothing, the branch has all of the tip's work, and
        the tip comes back in the first dict with that branch. This is the check `absorbed` makes against the
        default branch. A merge that does change something is a branch that lacks (or reworked) part of it;
        the second dict says how much, for the branch that comes closest: the files the merge would change,
        and how many of those conflict."""
        pairs = [(tip, b) for tip, r in rebased.items() for b in r.branches]
        if not pairs:
            return {}, {}
        trees = dict(zip(sorted({b for _, b in pairs}),
                         self.out("rev-parse", *(f"{b}^{{tree}}" for b in sorted({b for _, b in pairs}))).split()))

        def merge(batch: list[tuple[str, str]]) -> list[tuple[str, str, list[str]]]:
            out = self.git("merge-tree", "--stdin", "--write-tree", "--name-only", "--no-messages",
                           stdin="".join(f"{b} {tip}\n" for tip, b in batch), check=False).stdout
            records = [r.split("\0") for r in out.split("\0\0") if r]
            return [(r[0], r[1], [c for c in r[2:] if c]) for r in records]

        parts = chunks(pairs, math.ceil(len(pairs) / 4) or 1)
        results = {pair: m for part, ms in zip(parts, POOL.map(merge, parts)) for pair, m in zip(part, ms)}

        def changes(item: tuple[tuple[str, str], tuple[str, str, list[str]]]) -> int:
            (_, b), (_, tree, _) = item
            return len(self.out("diff", "--name-only", trees[b], tree).splitlines())

        files = dict(zip(results, POOL.map(changes, results.items())))
        covered, gaps = {}, {}
        for tip, r in rebased.items():
            tried = [(b, results[tip, b]) for b in r.branches if (tip, b) in results]
            if clean := next((b for b, (status, tree, _) in tried if status == "1" and tree == trees[b]), None):
                covered[tip] = clean
            elif tried:
                b, (status, _, conflicts) = min(tried, key=lambda x: (len(x[1][2]), files[tip, x[0]]))
                n, into = files[tip, b], "it" if b == r.branches[0] else b  # the note already names the first
                # A conflicted path can be one the merge leaves as the branch has it, so it is not always a changed file.
                gaps[tip] = f"merging into {into} changes {plural(n, 'file')}" + \
                            (f", {min(len(conflicts), n)} conflicting" if conflicts else "")
        return covered, gaps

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
