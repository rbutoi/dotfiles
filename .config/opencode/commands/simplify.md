---
description: Review the session's changes in parallel, then apply the safe simplifications
---

The upstream Addy Osmani `code-simplification` skill is vendored at
`~/.config/opencode/generated/skills/code-simplification/SKILL.md`, pinned and
refreshed by `simplify-sync`, never fetched during a session. Read that file and
treat it as the standard; do not paraphrase it. If it is missing, stop and tell
the user to run `~/.config/opencode/scripts/simplify-sync`. Everything below is
the only addition: running it as parallel reviewers instead of one pass.

## Scope

Review what this session changed — the files you edited or wrote here — not the
whole working tree. `$ARGUMENTS` overrides that scope. If the session made no
edits, fall back to `git status --short` plus `git diff HEAD`. Include untracked
files that belong to the change, and give every reviewer the same diff.

A previous `/simplify` in this conversation narrows it to what changed since. The
last commit is the cleanest boundary, because `git diff HEAD` is exactly the work
since it.

If the change is under ~30 lines and at most two files, skip the subagents and
review it yourself against the upstream skill. The fan-out is for diffs big
enough to hide something.

## Review (parallel)

In one message, launch four `simplify-reviewer` subagents concurrently — not
sequentially.
Each reads the upstream skill file first, then applies it through one angle to
the full diff. Findings only (`file:line`, what is wrong, the fix); drop anything
they cannot verify.

- **Reuse** — new code duplicating an existing helper, or inline logic a nearby
  utility already covers. Name the helper.
- **Simplification** — derivable state, parameter sprawl, copy-paste variants,
  leaky abstractions, stringly-typed values, deep nesting/ternaries, comments
  that narrate the code.
- **Efficiency** — repeated work or I/O, N+1 loops, independent work run
  serially, new hot-path work, no-op updates, pre-checks that should just handle
  the error, unbounded memory.
- **Altitude** — symptom patched where the cause sits a layer down, special case
  added to shared code, a value hardcoded that belongs in config, a band-aid
  where the fix belongs upstream.

## Apply

Merge findings on the same line, then apply them the way the upstream skill says:
understand before deleting, preserve behavior, stay in the diff, one change at a
time with the project's checks after each. Revert a fix that breaks a check that
passed before it.

Skip findings that change behavior, reach well outside the diff, or are false
positives; note the skip rather than argue.

## Report

One short paragraph: what changed, what you skipped and why. Say so if the code
was already clean.
