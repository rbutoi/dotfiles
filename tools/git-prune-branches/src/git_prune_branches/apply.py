"""Carrying out the plan: worktrees removed concurrently, branches deleted in one transaction."""

import subprocess
from concurrent.futures import as_completed

from .plan import Branch, Plan
from .repo import Repo, Worktree, list_worktrees
from .util import DIM, GREEN, POOL, RED, RESET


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
