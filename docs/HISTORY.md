# Commit history

A commit is one coherent step, not one prompt. Shape history at a boundary — a finished feature,
before a branch ships — or in a cleanup pass after a burst of agent work, never mid-change: a
rewrite changes the SHAs other sessions and branches build on. Propose the whole batch to the
user before touching history.

## What to shape

- Fold a later fix, rename or partial undo back into the commit for the feature it belongs to,
  and rewrite that commit's message for the final state, not the follow-up.
- Drop a pair that adds and removes the same thing after checking the diff across the pair is
  empty.
- A doc or matrix row goes with the feature that adds it. Separate features stay separate.
- Leave commits a person reviewed alone; only the unreviewed tail is free to rewrite.

## Verify

1. Record `OLD=$(git rev-parse HEAD)` and `OLD_TREE=$(git rev-parse HEAD^{tree})`, and branch
   `backup/<branch>-before-tidy` at `OLD`.
2. For a contiguous run, rebuild from the old trees so content cannot drift: each new commit's
   tree is `git rev-parse <old-last-of-run>^{tree}`, made with `git commit-tree`. For a reorder,
   resolve conflicts to the old files.
3. Assert each rebuilt commit's tree against the old one before moving the ref. Then prove the
   tip: `git diff --stat $OLD HEAD` is empty (or just the approved exception) and
   `git rev-parse HEAD^{tree}` matches `OLD_TREE` modulo that exception.
4. Move the branch with `git update-ref refs/heads/<branch> <new> $OLD` so the working tree is
   not touched; if the index still holds the old blob, `git add` the affected paths.
5. Push with `git push --force-with-lease=<branch>:<remote-sha> origin <branch>`. Keep the
   backup branch until the push is confirmed. Undo with `git reset --hard backup/...` or the
   reflog.
