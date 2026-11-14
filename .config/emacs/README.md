# Emacs config: how it is put together, and why elpaca

A design record for this config, written after a day of measuring it (2026-11-13). It
covers how startup works, why packages come from [elpaca](https://github.com/progfolio/elpaca)
and not the built-in package.el, and what an actual attempt to switch found. Read this
before reopening the package-manager question; the answer depends on numbers that are
already here.

(dotfiler never links `readme.*`, so this file stays in the repo.)

## Layout

| File | Role |
| --- | --- |
| `early-init.el` | Benchmark probe hook, `early-init-work.el` (private-dots), eln-cache redirect, GC threshold, `init-perf`, elpaca bootstrap, theme, frame geometry |
| `init.el` | Nothing but an ordered list of `(require 'init-…)` |
| `lisp/init-*.el` | One module per area: emacs, fns, ui, buffers, completion, editing, programming, eglot, langs, vcs, ext |
| `lisp/init-elpaca.el` | elpaca's upstream installer snippet, verbatim |
| `lisp/init-perf.el` | **Every** startup/shutdown workaround, one documented section each, with its measured saving. Perf hacks go nowhere else |
| `lisp/custom.el` | Emacs-written but tracked; `update_custom.el.py` maps theme hashes to their source files |
| `lisp/startup-probe.el` | Loaded only when `EMACS_STARTUP_PROBE` is set, by `emacs_bench.py` |
| `lisp/elpaca-batch-update.el` | The batch side of `elpaca_update.py` |
| `var/` | All package state, via no-littering. Not tracked |
| `~/dev/private-dots/…/work.el`, `early-init-work.el` | Machine- and employer-specific bits, included, never merged in |

Conventions: `use-package-always-defer t` and `use-package-always-ensure t`, so every
package is lazy unless a form says otherwise. Global modes are switched on from
`elpaca-after-init-hook` (`:hook elpaca-after-init`), not from `:config`, which with
always-defer would never run.

## How a start actually runs

1. **early-init.el**: probe, private settings, eln-cache redirect (it has to come before
   anything compiled loads, or files get recompiled on every start), `init-perf`, then the
   elpaca bootstrap. The theme forms are here too, but under elpaca they only *queue*.
2. Frame creation. Packages aren't loaded yet.
3. **init.el**: the modules run their `use-package` forms, which also only queue:
   elpaca's use-package integration turns each form into a queued order.
4. **after-init-hook → `elpaca-process-queues`**: elpaca resolves each order's recipe,
   finds the already-built package, adds it to `load-path`, evaluates its autoloads and
   then the `use-package` body. This is where the theme loads, and so on.
5. **`elpaca-after-init-hook`**: the global modes (vertico, corfu, diff-hl, recentf,
   savehist, …). This, not elpaca itself, is most of the remaining startup time.
   treemacs opens from an idle timer 2 s later (init-editing.el), off the startup path.
6. `emacs-startup-hook`, `window-setup-hook`, then idle.

So under elpaca *nothing a package provides exists while init.el runs*. Order inside
init.el matters less than you'd think, and order relative to the queue matters more. Two
consequences already hit: the theme loads from the queue, after custom.el could have
replaced `custom-safe-themes` (hence `load-theme`'s `:no-confirm`); and
`eglot-typescript-preset`'s autoloads ran its setup immediately because
`after-init-time` was always set by then.

## Why elpaca

History: straight.el from 2022, with its version freezing, then elpaca from 2024-04
(built from scratch in a separate `--init-directory`, which is how such a switch should be
tried). What elpaca gives this setup:

- **Git checkouts of every package.** Each package is a repository in `elpaca/sources/`,
  so it can be read, patched, branched, or bisected in place.
- **Pinning.** elpaca has a lock file (`elpaca-lock-file`), and any recipe can pin a ref.
  Version control over packages mattered under straight and still does.
- **Fetches over git from GitHub.** Even GNU ELPA packages come from GitHub mirrors
  (emacsmirror and friends). On the work laptop that is the only thing that works: the VPN
  blocks elpa.gnu.org and elpa.nongnu.org, and its TLS-inspecting proxy re-signs
  certificates with a CA that Emacs's GnuTLS doesn't trust, while git (and curl) use the
  system keychain. elpaca works there with no extra configuration.
- **Upstream versions of everything**, including packages Emacs also ships (transient,
  which-key).
- **Asynchronous fetching and building**, in principle. In practice see below.

What it costs, and what was done about each:

- **Its own startup work.** The queues run on every start: recipe lookup and evaluation of
  every package's autoloads and use-package body as interpreted code. After tuning this is
  about 150 ms of elpaca's own time.
- **Recursive walks of big checkouts.** elpaca finds a package's main file by walking the
  checkout. cmake-mode lives inside CMake's 261 MB repository, so the walk took ~310 ms per
  start. Fixed by `init-perf.el` section 1 (`:main` for that package). track-changes used
  to come from a clone of all of Emacs; it's built in now.
- **State that can be corrupted** (2025-02: "annoying that elpaca has state that can be
  corrupted"). Its recipe menus are caches; when they go stale you get "Unable to determine
  recipe URL", fixed with `M-x elpaca-update-menus`.
- **Updates freeze Emacs.** `elpaca-pull-all` in the live session blocks it for the whole
  fetch and rebuild. Since 2026-10, `elpaca_update.py` runs the update in `emacs --batch`
  (`lisp/elpaca-batch-update.el` loads the real config to queue the packages) and then
  offers a restart through emacsclient. A restart is needed: with always-defer, rebuilt
  packages would otherwise lazy-load beside already-loaded old code.

## Performance

Tooling: `.local/bin/emacs_bench.py` spawns throwaway GUI instances (never touching the
running Emacs or daemon) with the probe loaded. It has `run [--restart]`, `profile`
(per-file, per-hook-member, per-use-package timings), `compare A B`, and `ab B_INIT_DIR`,
which alternates two configs run by run. Use `ab` for any comparison: back-to-back `run`s
drift with machine load (sd went to 281 ms once). Results live in `~/.cache/emacs-bench`.

Numbers, medians, M-series laptop, Emacs 31.1, ~130 packages, native compilation:

| | startup | restart |
| --- | --- | --- |
| before tuning | 1839 ms | 4538 ms |
| after `init-perf.el` (label perf-2) | 1102 ms | 1327 ms |

Where the savings came from: cmake-mode `:main` ~320 ms; auto-dark's AppleScript call to
System Events ~320 ms (first worked around, then auto-dark removed and the theme fixed);
eglot-typescript-preset set up on eglot's load instead of at startup ~360 ms; treemacs
writing its 68-byte state file plainly instead of visiting it as Org at quit ~2.1 s of
every restart (`init-perf.el`, the one workaround left). The eln-cache
redirect position in early-init.el also matters.

What's left is mostly the startup hook's members, which any package manager would pay:
diff-hl ~60 ms and about 25 global modes at 5–25 ms each. treemacs (~250–400 ms, much of
it waiting on its git-status script) opens from an idle timer 2 s after startup since
3b4a64d: startup 1043 -> 853 ms, restart 1328 -> 1163 ms. The floor, a near-empty config
with the probe, is about 265 ms startup / 459 ms restart, ~190 ms of which is frame and
early setup. Prefer a standard setting or use-package keyword for what comes next;
`init-perf.el` is for what no option covers. google-this and atomic-chrome now load 1 and 2 s after startup
(`:defer 1`/`:defer 2` in init-ext.el), but that saves only ~15 ms here (within noise):
elpaca's own recipe menus (elpaca-menu-melpa, elpaca-menu-elpa) require url, which brings
url, mailcap, auth-source and json with it, and treemacs loads eieio. Only google-this
itself and websocket move out of startup. Under elpaca that url stack can't be avoided.

## The package.el experiment (2026-11-13)

The question: Emacs 31 ships use-package and `:vc`, and package.el has package-quickstart.
Does elpaca still pay its way? Branch [`emacs-package-el`](https://github.com/rbutoi/dotfiles/tree/emacs-package-el)
(kept, not merged; [the whole switch as one diff](https://github.com/rbutoi/dotfiles/compare/143545a4c021ba6b17703d2bf8f90e7f0a7b4248...emacs-package-el))
replaces it with package.el + package-quickstart + package-vc.

What the switch involved (three commits, a modest diff):

- Packages activate from one precompiled quickstart file *between early-init.el and the
  first frame*, so use-package bodies run synchronously during init.el and every
  `elpaca-after-init` hook becomes plain `after-init`.
- The theme and auto-dark move to init-ui.el, because nothing is active in early-init yet
  and auto-dark needs the frame. Its first switch runs with `custom-safe-themes` bound to `t`,
  to keep the old behaviour described above.
- custom.el must load in early-init.el, before anything can install: installing saves
  `package-selected-packages` through Custom, which rewrites the whole file from what it
  has loaded.
- no-littering becomes `:demand t`. The `:ensure (:wait t)`, `(elpaca (transient))` and
  cmake `:main` workarounds disappear.
- `elpaca_update.py` becomes `emacs_package_update.py`, with the same design and flags:
  `package-upgrade-all` downloads synchronously and byte-compiles in-process, so it
  freezes the live Emacs exactly as `elpaca-pull-all` did.
- A new `init-perf.el` section: use-package's ensure check `require`s package.el on every
  call, ~140 ms at startup for nothing, so present packages are answered from
  `package-activated-list` or `load-path` instead.

Result (`emacs_bench.py ab`, 10 interleaved pairs with restart, labels ab-1-A/ab-1-B):

| | master (elpaca) | package.el | paired difference |
| --- | --- | --- | --- |
| startup | 1291 ms | 1348 ms | +29 ms, slower in 9/10 |
| restart | 1512 ms | 1637 ms | +92 ms, slower in 9/10 |
| early-init + init.el | 391 ms | 376 ms | level |
| init.el to idle | 895 ms | 967 ms | +70 ms |

**No speed gain.** elpaca's own overhead was already small after tuning, and the hook
members cost the same either way. The branch loses ~70 ms after init mostly because
libraries elpaca loaded for its own use (url via its MELPA/ELPA menus, auth-source, json)
are now first loaded by a hook member (google-this-mode 47 ms vs 3 ms; atomic-chrome 74 vs
17). The cost moved rather than disappeared.

That measurement predates the `:defer` change for those two (see Performance), which is
on master but not on the branch. On the branch nothing else requires url (load-history at
first idle: google-this is its only requirer; atomic-chrome brings websocket and json), so
the same two lines take the whole url stack plus websocket out of its startup, which
master can't do. That was estimated at 60–90 ms in the branch's favour, and then
measured (`ab -n 10 --restart`, labels ab-3-A/ab-3-B, branch plus the two lines):

| | master (elpaca) | package.el | paired difference |
| --- | --- | --- | --- |
| startup | 1056 ms | 1028 ms | −8 ms, faster in 7/10 |
| restart | 1315 ms | 1312 ms | +5 ms, faster in 5/10 |

**Level.** The estimate didn't hold; two large pairs (−98, −131 ms) pull the mean but
not the median. package.el front-loads less (early-init 162 vs 257 ms) and pays it back
in init.el (169 vs 80 ms), and the rest is the same packages' own startup either way.

What package.el would do better:
- **Readability, a little.** No bootstrap file, no elpaca-specific syntax, and init runs
  top to bottom with every package present, which is easier to reason about than queue
  order.
- **Less state, which heals itself.** elpa/ dirs, archive-contents, the quickstart file.
  Installs and deletes rebuild quickstart; a missing archive-contents is refetched by
  use-package; there are no recipe menus to go stale. Remaining traps: changing elpa/
  behind package.el's back leaves quickstart stale (`M-x package-quickstart-refresh`),
  and an interrupted unpack leaves a broken dir that counts as installed.
- **Built in**, maintained with Emacs.

What it would do worse:
- **Pinning.** No lock file. `package-pinned-packages` pins an archive, not a version.
  MELPA keeps only the latest tarball, so an old version can't be reinstalled later.
  Emacs 31's `package-retention-policy` keeps old versions for rollback, but that doesn't
  reproduce a setup. package-vc can pin a commit, per package.
- **The work laptop.** It needs `gnutls-trustfiles` pointed at the system CA bundle and a
  GitHub mirror of GNU and NonGNU ELPA (d12frosted/elpa-mirror) in `early-init-work.el`.
  Even then, spinner 1.7.4 (deadgrep's dependency) is signed with the expired 2019 GNU
  ELPA key and package.el refuses it.
- **Tarballs, not checkouts.** Hacking on a package means installing it with package-vc.
- **Older built-ins.** transient, which-key and lua-mode come from Emacs 31 rather than
  upstream.
- **Updates: no change.** It freezes the same way, so the batch updater stays either way.

**Decision: stay on elpaca.** The switch buys a little simplicity and a less fragile
cache, no measurable speed, and costs the lock file, git checkouts, and a
fiddly setup on the work laptop. That isn't enough to tip it. Reconsider if:
- elpaca's menu corruption becomes a regular annoyance;
- elpaca stops being maintained;
- or the work laptop's network stops blocking GNU ELPA.

The branch is ready for any of those. To measure it again:
1. check it out in a worktree: `git worktree add ../dotfiles-package-el emacs-package-el`;
2. give its google-this and atomic-chrome forms in init-ext.el master's `:defer 1` and
   `:defer 2` (ab-3 ran with them; the branch still has `:hook after-init`);
3. start it once, `emacs --init-directory ../dotfiles-package-el/.config/emacs`, so
   package.el installs its packages (on the work laptop, with the setup above);
4. `emacs_bench.py ab -n 10 --restart ../dotfiles-package-el/.config/emacs`.

One thing found along the way and fixed on master: `(load "early-init-work.el" :noerror)`
searched only `load-path`, which doesn't include the config dir, so the private early-init
file had never loaded. It's loaded by full path now.
