"""PR lookups through `gh api graphql`, started in the background so they overlap the fetch."""

import json
import re
import shutil
import sys
from concurrent.futures import Future

from .repo import TEST_BRANCH, Repo
from .util import POOL, RESET, YELLOW, chunks, run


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
