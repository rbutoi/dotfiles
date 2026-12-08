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

## Candidates (unverified)

- [ ] `~/.claude/settings.json~`: an old backup of the settings file from August. Compare with
      the live one and delete if it holds nothing the live one lacks.
- [ ] `~/.claude/.claudoscope-events/` (about 8,700 event files), `.claudoscope-notify-installed`,
      `.claudoscope-notify-backup-*/` and `hooks/claudoscope-notify.sh`. Find out whether
      anything still reads or writes them. The `settings.json` hooks listed no registration for
      the script, so it may be an orphan.
- [ ] A large (about 388 KB) compiled supervisor binary in `~/.claude/hooks/`. Check whether
      something launches it and whether it belongs in a hooks directory at all.
- [ ] One hook script that `settings.json` registers under nearly every event (about ten). Check
      whether whatever it feeds is still in use. Both are in the work overlay in `private-dots`,
      so keep the details there.
- [ ] The temporary tmux flag-strip hook (`strip-work-settings-flag`; see the project memory in
      `~/.claude/projects/-Users-radu-dev-dotfiles/memory/`). Remove it once no running `claude`
      process still has the settings flag it strips.
- [ ] `~/.claude/state`, `spares`, `ide`, `jobs`, `scheduled-tasks`, `dev-mods`: look at what is
      in each and whether anything uses it. Don't touch `projects`, `plans`, `history.jsonl` or
      `sessions` (conversation history).
- [ ] Leftovers from the earlier terminal setup: references to tmux or zellij in hooks
      (`resurrect-resume.sh`, `.config/tmux/scripts/claude-resume`) and in `settings.json`
      that Rex made redundant. Check each against how sessions are resumed today.
- [ ] Anything else found along the way: add it here.
