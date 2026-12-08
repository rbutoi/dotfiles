# TODO: clean up the Claude Code config (delete this file when done)

A note for a later agent. Nothing below has been changed yet. The config picked up leftovers
from before the move to Rex, and the owner asked for them to be reviewed, not removed blind.

**Rules for whoever picks this up**

- Each item is a *candidate*. Check that nothing still references it (`rg` the name across
  `~/.claude/settings.json`, `~/dev/dotfiles`, `~/dev/private-dots`, fish config, tmux config)
  before deleting, and say what you found.
- Report findings to the owner before deleting anything outside this repo.
- `~/.claude/settings.json` is a symlink into `private-dots` (the live settings are not in this
  repo). Hook scripts are linked individually into `~/.claude/hooks/`. Commit edits in the repo
  that owns the real file, staging by path.
- This repo is public: keep employer and work-tooling names out of commits and docs. Anything
  that needs them goes in `private-dots`.
- When every box is ticked or struck out with a reason, delete this file.

## Done

- [x] `~/.claude/settings.json~`: deleted. It held only settings since removed on purpose.
- [x] The Claudoscope spool, install marker, backup and notify hook in `~/.claude/`: deleted. No
      process or registration used them, and the last event was from November.

## Left to the owner

- [ ] `~/Library/Application Support/Claudoscope` (about 10 MB) and
      `~/Library/HTTPStorages/com.claudoscope.app`: the app's own data, outside `~/.claude/`. The
      app no longer runs, so these can go too.

## Checked and kept

- The compiled supervisor in `~/.claude/hooks/` is live: `~/.claude.json` launches it for an MCP
  server and dozens of copies are running. Not cruft. A copy per session looks like a leak, so
  check that exited sessions don't leave theirs behind.
- The hook script registered under nearly every event hands each event to a daemon that is
  running. In use.
- `~/.claude/state` (holds a live file), `jobs` (Claude Code's own background jobs) and
  `scheduled-tasks` (one real task) are in use. `spares`, `ide` and `dev-mods` hold only empty
  directories; Claude Code recreates them, so there is nothing to gain.

## Still to do

- [ ] The temporary tmux flag-strip hook (`strip-work-settings-flag`; see the project memory in
      `~/.claude/projects/-Users-radu-dev-dotfiles/memory/`). Four `claude` processes still carry
      the flag it strips. Re-check with `ps -axo command | rg -- '--settings.*work-settings.json'`
      and remove the hook and its line in `.config/tmux/tmux.conf` once none do.
- [ ] Leftovers from the earlier terminal setup. Nothing is running Zellij, but
      `resurrect-resume.sh` and its SessionStart/SessionEnd registrations were added recently by
      another session, so ask the owner whether the Zellij pieces are still wanted before
      removing them. The tmux `claude-resume` script is the same question.
- [ ] Anything else found along the way: add it here.
