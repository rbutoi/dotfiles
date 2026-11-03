"""Argument parsing and the order things happen in: start the lookups, fetch, plan, show, ask, apply."""

import argparse
import os
import sys

from .apply import apply
from .github import start_open_prs, start_pr_lookup
from .plan import plan
from .repo import find_repo
from .table import show
from .util import DIM, POOL, RESET
from .worktrees import cwd_holders


def parse_args() -> argparse.Namespace:
    ap = argparse.ArgumentParser(prog="git_prune_branches.py",
                                 description="Remove finished local branches and git worktrees.")
    ap.add_argument("--dry-run", action="store_true", help="list only")
    ap.add_argument("--yes", action="store_true", help="remove without asking")
    ap.add_argument("--no-fetch", action="store_true", help="skip git fetch --prune")
    ap.add_argument("--delete-ignored", "--delete-gitignored", action="store_true",
                    help="remove finished worktrees even if they hold ignored files that exist nowhere else")
    ap.add_argument("-v", "--verbose", action="store_true", help="write each note out in full under its row, with the PR's title, and list kept branches that have no worktree")
    if "_ARGCOMPLETE" in os.environ:
        # Tab completion re-runs the program with this set; `autocomplete` prints the candidates and exits.
        # Imported only here so a normal run never loads it.
        import argcomplete
        argcomplete.autocomplete(ap)
    return ap.parse_args()


def run_cli() -> int:
    args = parse_args()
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
        return 0
    if not args.yes:
        if not sys.stdin.isatty():
            print(f"{DIM}no terminal to confirm on; rerun with --yes{RESET}")
            return 0
        if input(f"Remove {len(p.remove)} worktree(s) and {n_branches} branch(es)? [y/N] ").lower() != "y":
            return 0
    return 1 if apply(repo, p) else 0


def main() -> None:
    os.environ.setdefault("GIT_TERMINAL_PROMPT", "0")
    try:
        sys.exit(run_cli())
    except KeyboardInterrupt:
        # The terminal sent the interrupt to every git and gh child too. Python would otherwise wait
        # for the pool's queued lookups before exiting, so drop them and leave without the join.
        POOL.shutdown(wait=False, cancel_futures=True)
        print(f"\n{DIM}interrupted{RESET}", file=sys.stderr, flush=True)
        os._exit(130)
