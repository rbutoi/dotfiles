# AGENTS.md

This file provides guidance to coding agents (Claude Code and any other tool following
the AGENTS.md convention) when working with code in this repository. `CLAUDE.md` is a
symlink to this file — edit this one.

## What this repo is

Personal dotfiles, linked into `$HOME` by [a fork of
`dotfiler`](https://github.com/svetlyak40wt/dotfiler) kept at `~/dev/dotfiler`. Two
*environments* overlay onto `$HOME`: this repo (`~/dev/dotfiles`, public) and
`~/dev/private-dots` (private sibling). Paths mirror `$HOME`, so `.config/git/config`
here is symlinked to `~/.config/git/config`.

Which repos are environments is declared in `~/.config/dotfiler/config.toml` — itself
tracked here at `.config/dotfiler/config.toml`, so the configuration is self-hosting —
plus `conf.d/*.toml` contributed by the private repo. This is why all three repos are
ordinary repos in `~/dev` rather than living inside the tool's checkout.

Nothing is built, compiled, or deployed. **The repo _is_ the live config** — editing a
tracked file takes effect immediately, with no install step. Only *adding, renaming, or
deleting* files needs a relink (`dotup`).

Current daily driver is macOS with fish; a large part of the tree is dormant Linux-era
config (see below).

Read [PHILOSOPHY.md](PHILOSOPHY.md) before adopting, replacing or porting a tool. Terminal
and multiplexer configs follow the shared bindings in [KEYS.md](KEYS.md); keep it in step.

## Commands

```fish
dotup                          # relink after add/rename/delete (dot update --skip-pull)
dot update --dry -v            # preview; -v is needed to see already-linked. --dry never pulls
dot update                     # git pull in every environment first, then relink; a repo with uncommitted edits is not pulled
dot status                     # per-environment git status
dot envs                       # resolved environments; --json for tooling
dot prune --dry                # links we own that the envs no longer offer

dot_adopt.py ~/.config/foo     # move an existing ~/ path into the repo, relink, stage
dot_adopt.py -n ~/.config/foo  # dry run; --env private-dots for the private repo

update_cached_confs.fish       # regenerate cached `brew shellenv` / `mise activate --shims` in fish conf.d

elpaca_update.py               # update all Elpaca packages in a headless Emacs, then offer to restart the live one
elpaca_update.py --restart now|never   # restart without asking / don't touch the running Emacs

emacs_bench.py run [--restart] --label X   # time startup (and a real restart-emacs) in fresh instances; the live Emacs is left alone
emacs_bench.py ab <worktree>/.config/emacs   # judge a change: this config vs another, interleaved run by run
emacs_bench.py profile [--functions elpaca] [--restart]   # where startup (and shutdown) time goes

git_authors.py [RANGE]        # per-author commits and lines for a range, default what the last pull brought in; `git pull` prints it after a big multi-author pull (thresholds: git_pull_summary_min_commits / _min_authors)

slack_sections.py login <workspace>    # Slack sidebar sections and notification levels as TOML; configs in ~/.config/slack-sections (private-dots)
slack_sections.py plan|apply|pull      # apply shows a before -> after table and asks once; pull asks before rewriting the file

typewhisper_settings.py plan|apply|pull   # TypeWhisper's engine, API-server prefs and settings backup (backup.json is in private-dots); a stopgap until app settings move to Nix

rex-settings apply|pull [--dry-run]   # Rex's app Settings vs .config/rex/settings.toml: apply makes the app match the file, pull makes the file match the app (scripts/ in .config/rex)
```

`dot` is `~/dev/dotfiler/bin/dot`; the tests for it are `uv run --with pytest pytest`
in that repo.

There is no CI or pre-commit config here, and one test suite: the worktree hook's
(`bats tests/` in `.claude/hooks/worktree-hook/`; real throwaway jj and git repos, about 30 seconds).
Everything else is checked by hand with the tools mise already installs:

| Language | Check |
| --- | --- |
| fish | `fish -n file.fish`, format with `fish_indent -w` |
| bash/sh | `shellcheck path` |
| Python (`.local/bin/*`) | `ty check path` — they're PEP 723 `uv run --script` files, run them directly |
| Python (`tools/*`) | `uv run ty check .` in the project directory |
| Python (`.claude/hooks/worktree-hook/`) | standard library only and 3.9-compatible — a hook runs with whichever `python3` is first on PATH, which can be the system one; test with `bats tests/` |
| Emacs Lisp | no batch harness; reload in a running Emacs |

## Live vs. dormant

- **Active:** `.config/{fish,git,mise,emacs,zed,tmux,rex,zellij,skhd,ghostty,gitu,opencode}`,
  `.local/bin/`, `Library/LaunchAgents/`, `.zshrc`, `.bashrc`.
- **Dormant:** the Linux desktop stack — `sway`, `i3blocks`, `polybar`, `waybar`, `rofi`,
  `wofi`, `xmonad`, `dunst`/`mako`, `pacman*`, `.config/systemd/`, `.mail/`, and most of
  `bin/`. Nearly all of it was last touched in a bulk 2023 import. Leave it alone unless
  the task is explicitly about it; don't sweep it into unrelated refactors.
- `.local/bin/` is where new tooling goes (macOS-era, `#!/usr/bin/env -S uv run --script`),
  but only what you'd type at a shell. `bin/` is the older Linux script collection, on
  `$PATH` via `~/bin`.
- **A helper whose only caller is one program's config lives beside that config**, not on
  `$PATH`, so it moves with the config it serves: `.config/tmux/scripts/` holds what
  `tmux.conf` binds (e.g. `claude-resume`, `prefix r`); `.config/rex/scripts/` is the same for Rex. Reference it by its full
  `~/.config/...` path. A launchd agent's program has no config dir of its own, so it goes in
  `~/.local/libexec/` and the plist names it by full path. Both keep one-purpose names off `$PATH`,
  which every shell and agent shares.
- `tools/` holds the uv projects behind the `.local/bin` commands that outgrew one file, split into
  modules. It is in `.dotignore`, so nothing there reaches `$HOME`. The command in `.local/bin` is a
  launcher that resolves its own symlink back into this repo and runs `uv run --project tools/<name>`;
  it stays a `.py` file so the command keeps its name, and one with tab completion carries the
  `PYTHON_ARGCOMPLETE_OK` marker so fish completion still finds it. Check a project with
  `uv run ty check .` from its directory, and run its `tests/`, if it has them, with `uv run pytest`.
- `dev.radu.rancher-ondemand` runs `~/.cargo/bin/rancher-ondemand`, the socket proxy that starts
  Rancher Desktop on the first docker connection and quits it when idle. It lives in its own repo
  ([rbutoi/rancher-ondemand](https://github.com/rbutoi/rancher-ondemand), checked out at
  `~/dev/rancher-ondemand`) and is installed with `cargo install --git
  https://github.com/rbutoi/rancher-ondemand`, so a new machine needs that once. After an update,
  `launchctl kickstart -k gui/$(id -u)/dev.radu.rancher-ondemand`. `rancher-ondemand --check` shows
  why Rancher would not be quit.

## Conventions that matter

**`.zshrc` and `.bashrc` are deliberately minimal, for agent safety.** fish is the real
shell; zsh/bash exist because other tooling — including agent Bash tools — spawns them
and sources these files. Anything clever there silently rewrites what an agent sees and
runs. So: no aliases or functions shadowing standard commands (`diff`, `ls`, `brew` must
be the real ones), nothing hitting the network, nothing printing at startup. The former
522- and 242-line versions are preserved *unsourced* at `.config/zsh/zshrc.legacy.zsh`
and `.config/bash/bashrc.legacy.bash`; port wanted bits to fish rather than restoring them.

**New shell code goes in fish.** `.config/fish/config.fish` for env/abbrs/aliases,
`functions/<name>.fish` for one autoloaded function per file (with `--description`),
`conf.d/` for early setup. Committed scripts with a bash/sh shebang stay POSIX/bash.

**Rex (`.config/rex/`): a key press must not wait on anything, and test without disturbing the user.**
A config action runs in the Rex server while the app waits for its answer to the key press. So a
key-bound action must not start a process (`uv` or Python per press lags) and must not call back into
the app with `client.perform`: the app does not answer until the key press is finished, so the call
times out (measured: every press hit a 300 ms cap) and with the default 10 s it freezes keyboard input.
Bind the app's own action with `rex.bind` (it takes args, such as `{ reset = true }`) instead.
`rex.call` to the server API is safe, and a block's own methods (`format`, `write`) go through
`block.method` with their arguments under `args`. `rex do` cannot show either problem, because there
the caller is the CLI and not the app; only a real key press can, so test one on a throwaway key with a
short `timeout_ms`. The Rex server's own PATH is only `/usr/bin:/bin:/usr/sbin:/sbin`, so anything
`rex.exec` starts finds `rex` and `uv` by path.
The user is usually working in Rex while you change it, so keep the disturbance down:
- Test in a throwaway session (`rex new scratch-test -- script`), never by splitting, typing into or
  closing the user's panes, and `rex kill` it afterwards. A script run inside that pane gets its own
  `REX_BLOCK`, so `rex do ACTION` there acts on the scratch pane. `rex do` cannot stand in for a key
  press when the action needs the app client (`ctx.client_id` is then the CLI's own).
- A setting action given no `value` cycles or toggles it, so probing one changes the app; pass the value
  you mean. Don't edit the app's own files (`Shortcuts/shortcuts.json`, the prefs plist) by hand.
- Reload with `rex config reload`, and look at `rex keymap` before and after a binding change.
- Say when a change needs the user to press a key or look at the window, since you cannot.

**Local inference infrastructure lives in `~/dev/infra`.**
That repo owns the Nix / Home Manager + `uv` + MLX / oMLX / BaseRT (`superfluid`) server stack,
per-host services, and `llmctl`. A host's URL, model and context window are written once, in its
`hosts/*.toml`; `llmctl clients` generates the file that opencode (a plugin) and pi (an extension)
read (see that repo's README).
`.config/aichat/config.yaml` can't read generated files, so its endpoints are copied by hand.
`service.json` (opencode's background-service password) lives in `private-dots`, not here.

Node programs started from fish get `NODE_OPTIONS=--dns-result-order=ipv4first` (`config.fish` says
why), which keeps the `.local` name fast. The opencode desktop app and its background service don't,
so if they are slow, use the Studio's Ethernet address (`192.168.1.39`, reserved in the router) in
their URL.

The Studio API key lives in `~/.config/infra/studio-key`, and clients read it by file: opencode's
desktop app and background service are not started from fish, so an environment variable would be
empty there and every request would fail with "Invalid or missing API key".

**Some config dirs are real directories in `$HOME`, not whole-dir symlinks.**
`.config/dotfiler/conf.d`, `.config/fish/conf.d`, `.config/fish/functions`, `.config/git`,
`.config/jj`, `.config/jj/conf.d`, `.config/mise/conf.d`, `.config/emacs`, `.config/zed`,
`.config/opencode`, `.config/typewhisper`, `.claude/hooks`, `.claude/skills`, `.gemini/antigravity-cli`, `.pi/agent/extensions`, and `.local/bin` are either written into
by tools (fisher, Emacs, Zed, opencode, pi) or merged across
multiple dotfiler environments (`dotfiles`, `profiles/*`, `private-dots`, `private-dots/work`), so
`dot` links tracked files *individually* and generated or local files sit beside them untracked.
Don't "fix" this into a directory symlink — that's what the `mkdir -p` loop in `bin/dot-bootstrap`
exists to prevent.

**Machine/role overlays live under `profiles/`** (ignored at the base repo root via `/profiles` in
`.dotignore`) and are enabled per host in `~/dev/private-dots/machines/<machine>.toml`:
`profiles/workstation` holds desktop/heavy CLI tools in `.config/mise/conf.d/workstation.toml`,
`profiles/laptop` holds laptop-specific fish inference routing (`conf.d/inference.fish`), and
`profiles/studio` holds Mac Studio inference settings (`conf.d/inference.fish`) without
overwriting `~/.config/opencode/service.json`.

**`.dotignore` says what must never be linked into `$HOME`.** Per-repo, merged over
dotfiler's built-in defaults; each line is an anchored case-insensitive regex matched
against the basename of each file and directory, so a directory takes its contents along (a regex, not a glob); a leading `/` matches the path from the repo root instead. Root-level `.md` files are there because
a `CLAUDE.md` at the `$HOME` root would be read as project instructions by any agent
session started there. Adding a pattern does not unlink anything already linked — the
file still exists here, so nothing dangles — so follow it with `dot prune`.

**Machine- and work-specific values live in `private-dots` and are included, never merged
into tracked files:** `.config/git/config` includes `~/.config/git/config.local`; Emacs `early-init.el`
does `(load "early-init-work.el" :noerror)`. Follow that pattern for anything host- or
employer-specific.

**This repo is public, so keep the employer and its internal tooling out of it.** That covers commit
messages, code comments, docs and file names, not only config values. State the neutral fact instead
(say "`core.hooksPath` is set system-wide in `/etc/gitconfig`", and leave out who set it or what tool
it belongs to). Before committing, scan the message and the diff for employer or work-tooling names.
Detail that needs them goes in `private-dots`.

**Two package managers, split by role:** mise (`.config/mise/config.toml`) owns CLI tool
versions; the Homebrew `.config/brewfile/Brewfile` owns GUI apps and system packages. A
tool referenced from fish config should be declared in one of them.

**Emacs:** elpaca + use-package with `use-package-always-defer t` and
`always-ensure t`; `init.el` is just an ordered list of `require`s for `lisp/init-*.el`
modules; no-littering redirects state into `var/` (which `.ignore` excludes from ripgrep).
`lisp/custom.el` is Emacs-written but tracked — `lisp/update_custom.el.py` regenerates its
footer mapping `custom-safe-themes` SHAs to the elpaca source files they came from.

**Commit messages:** `area: lowercase summary` (`fish:`, `git:`, `shells:`, `emacs:`),
occasionally conventional (`fix(scc-commits):`, `perf(...)`).

**Commit as you go.** The repo is the live config, so finished work left uncommitted just
sits in the working tree. Commit each logical change when it is done and verified, one area per
commit, without waiting to be asked. Stage by path (`git add <files you changed>`), never
`git add -A` or `commit -a`: other sessions and the user edit this tree at the same time, and
their in-progress files must not land in your commit.

This covers edits made through a symlink as well. A session running in another repo can change
`~/.claude/...` or `~/.config/...` and land the edit here without ever loading this file, so commit
it in this repo in the same session (`git -C ~/dev/dotfiles ...`).

**Comments carry the reasoning.** Configs and the `.local/bin` scripts document *why* a
choice was made — which upstream bug forced it, which obvious alternative was rejected and
what broke (see `.config/git/config`'s notes on
delta and difftastic, `prs-restale.fish` on OSC-8 links). Preserve and extend those notes
when you touch the code; new `.local/bin` scripts are expected to open with the same kind
of design docstring.

**Careful with stray files in the repo root:** `dot` will happily symlink one over its
real `$HOME` counterpart. `.gitignore` already blocks known offenders (`.zcompdump*`) — read its comments before adding files there.
