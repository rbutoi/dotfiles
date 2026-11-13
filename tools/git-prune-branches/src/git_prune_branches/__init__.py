"""Git Prune Branches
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
  copy that was rebased. The local branch behind the default (`main` for origin/main)
  counts as a remote here: it often runs ahead of origin for a while, and work that
  landed on it is not going anywhere. A merge commit counts only when the remote has
  that very commit, since its conflict resolutions have no patch-id to match; or
- merging it into a remote branch that holds copies of its commits (same author and
  date) changes nothing, so that branch already has all of its work. This is the
  squash check against a remote branch, and it covers what patch-ids cannot: a conflicted
  rebase or an amend changes a commit's patch, and the tip may also hold commits no
  remote branch has a copy of, but if the branch's content includes everything the tip adds,
  nothing is lost.

An open PR, or commits that exist only in this clone (not in the default branch,
not on a closed PR, not on any remote branch), keeps a branch. When some of
those commits match a remote branch's by author and date, the list says so, and how far
the closest branch is from having them (the files a merge into it would change, and how many
of those conflict). Author and date survive a rebase, a conflicted rebase and an `--amend`
alike, so a match alone proves nothing about content; the merge check above is what does. A test branch, one named like `fix/tmp/...` or `...-tmp-...`, that is an open PR's branch plus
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

Layout: a uv project (`tools/git-prune-branches` in the dotfiles repo, which `.dotignore` keeps out of
$HOME). `repo` is everything git, `github` the PR lookups, `plan` the verdicts, `worktrees` what a removal
would lose, `sessions` the Claude transcript search, `table` the output, `apply` the removal and `cli` the
arguments. `~/.local/bin/git_prune_branches.py` is a launcher that runs the project, so tab completion
and the old name keep working.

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
