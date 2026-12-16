# Features by terminal

What each terminal here supports of the keys and capabilities the configs declare. The keys
and what they do are in [KEYS.md](KEYS.md); this is the grid, one row per binding or
capability and one column per terminal. Checked against the configs in this repo on
2026-12-08.

| Mark | Meaning |
| --- | --- |
| ✓ | bound or supported as the row says |
| ~ | supported but differently; the note under the table says how |
| – | not bound or not available |
| ? | not tested; nobody has confirmed it either way |
| in | none of the plain terminal's own: the multiplexer inside provides it |

Columns: **Rex**, **kitty**, **Zellij** (the same bindings in `zellij terminal`, which is a
terminal built around Zellij), **tmux**, **Ghostty** (a plain terminal, so a multiplexer
runs inside it).

The coding agent's keys in [KEYS.md](KEYS.md#coding-agents) are not a terminal capability,
so there is no row for them: OpenCode gets them from the environment fish exports, and
they work in every terminal above. Inside a multiplexer `ctrl+j` is the prefix, which is
why a newline in the prompt is `alt+enter` there.

## Prefix: ctrl+j

| Key | Does | Rex | kitty | Zellij | tmux | Ghostty |
| --- | --- | --- | --- | --- | --- | --- |
| `ctrl+j` | literal ctrl+j | ✓ | ✓ | ✓ | ✓ | in |
| `c` | new tab, same directory | ✓ | ✓ | ✓ | ✓ | in |
| `n` / `p` | next / previous tab | ✓ | ✓ | ✓ | ✓ | in |
| `l` | last tab | ~ | ✓ | ✓ | ✓ | in |
| `1`–`9` | go to tab N | ✓ | ✓ | ✓ | ✓ | in |
| `,` | rename tab | ✓ | ✓ | ✓ | ✓ | in |
| `k` | close tab | ✓ | ✓ | ✓ | ~ | in |
| `f` / `b` | next / previous pane | ✓ | ✓ | ✓ | ✓ | in |
| `L` | last pane | – | ✓ | ✓ | ✓ | in |
| `\` | split right | ✓ | ✓ | ✓ | ✓ | in |
| `-` / `_` | split down | ✓ | ✓ | ✓ | ~ | in |
| `z` | zoom pane | ✓ | ✓ | ✓ | ✓ | in |
| `x` | close pane | ✓ | ✓ | ✓ | ~ | in |
| `m` | floating terminal: open, hide, restore | ✓ | – | – | – | in |
| `"` | move pane to a new tab | ✓ | ✓ | ✓ | ✓ | in |
| `shift+1`–`9` | move pane to tab N | ✓ | – | – | ✓ | in |
| `shift+n` / `shift+p` | move pane to the next / previous tab | ✓ | – | – | – | – |
| `s` | previous session, else next | ✓ | ✓ | ✓ | ✓ | in |
| `w` | session picker | ✓ | ✓ | ✓ | ✓ | in |
| `ctrl+s` | make the pane a few rows high | ✓ | – | – | ✓ | in |
| `d` | detach | – | – | ✓ | ✓ | in |
| `space` / `[` | copy mode | ✓ | ~ | ~ | ✓ | in |
| `]` | paste | ✓ | ✓ | – | ✓ | in |
| `alt+1` / `alt+2` | even layouts | ✓ | ✓ | – | ✓ | in |
| `alt+3` to `alt+7` | main-pane, tiled and mirrored main-pane layouts | ✓ | – | – | ✓ | in |
| `r` | type and run the last `claude --resume` line | ✓ | – | – | ✓ | in |
| `ctrl+h` | fzf link picker for the pane | ✓ | – | – | ✓ | in |

## Without the prefix

| Key | Does | Rex | kitty | Zellij | tmux | Ghostty |
| --- | --- | --- | --- | --- | --- | --- |
| `ctrl+shift+arrows` | resize pane | ✓ | ✓ | ✓ | ✓ | in |
| `` ctrl+` `` | quick terminal over any app, from anywhere | ✓ | – | – | – | – |
| `cmd+d` | reaches the program (push-to-talk) | ? | ? | ? | ? | ? |
| `cmd+=` / `cmd+-` / `cmd+0` | text size of the whole terminal, bigger / smaller / default | ✓ | ~ | in | in | ✓ |
| `cmd+shift+=` / `cmd+shift+-` | text size of the whole terminal, in bigger steps | ✓ | – | – | – | – |
| `cmd+alt+=` / `cmd+alt+-` / `cmd+alt+0` | text size of the focused pane only | ✓ | – | in | in | – |
| `cmd+alt+shift+=` / `cmd+alt+shift+-` | text size of the focused pane only, in bigger steps | ✓ | – | – | – | – |

## Copy mode: Emacs keys

| Key | Does | Rex | kitty | Zellij | tmux |
| --- | --- | --- | --- | --- | --- |
| `ctrl+n` / `ctrl+p` | line down / up | ✓ | ~ | ✓ | ✓ |
| `alt+f` / `alt+b` | word forward / back | ✓ | ~ | – | ✓ |
| `ctrl+alt+f` / `ctrl+alt+b` | whole word | ✓ | ~ | – | ~ |
| `ctrl+v` / `alt+v` | page down / up | ✓ | ~ | ✓ | ✓ |
| `alt+<` / `alt+>` | top / bottom | ✓ | ~ | ✓ | ✓ |
| `ctrl+s` / `ctrl+r` | search forward / back | ✓ | ~ | ✓ | ✓ |
| `ctrl+space`, `alt+w` | mark, copy | ✓ | ~ | – | ✓ |

## Capabilities

| Capability | Rex | kitty | Zellij | tmux | Ghostty |
| --- | --- | --- | --- | --- | --- |
| Text size across displays (`display-font`) | ✓ | – | – | – | – |
| Sessions restored after a restart | ✓ | ~ | ✓ | ✓ | in |
| Resume Claude Code sessions after a restart | ✓ | – | ✓ | ✓ | in |

## Notes on the marks

- **Rex `l`**: goes back to the previous pane, in any tab, because Rex has no tab-only
  "last" action.
- **tmux `m`**: toggles mouse mode, not a floating terminal, so the same keys do different
  things there. kitty and Zellij leave `m` unbound.
- **tmux `k`, `x`**: ask before closing. **`_`** also gives the new pane all the height.
- **kitty copy mode**: `space`, `[` open the scrollback in Emacs, so the copy-mode keys there
  are Emacs's own, not bound by kitty.
- **Zellij copy mode**: scroll mode only scrolls and searches. Selecting is by mouse, and `e`
  opens the scrollback in the editor.
- **tmux `ctrl+alt+f` / `ctrl+alt+b`**: jump to the matching bracket. The tmux copy-mode keys
  are tmux's own Emacs table, not set in this repo.
- **`cmd+d`**: unbound in Rex (so it reaches the program) and in Ghostty, and unbound by
  default in kitty. Whether it actually arrives at Claude Code through each of Rex, tmux
  and Zellij needs the kitty keyboard protocol with Super passed through, and is untested.
- **Text size, `cmd+=` / `cmd+-` / `cmd+0`**: in Rex they step the default size every pane starts
  from, so the whole terminal zooms at once, and `cmd+0` puts back the size in
  `display-font.toml` (see below). The `cmd+alt` keys act on the focused pane, and with shift both
  take bigger steps; holding a text-size key repeats it at a steady pace. kitty binds `cmd+=` and
  `cmd+-` only (no reset). Ghostty's are its own defaults, not set here. Zellij and tmux have none:
  a multiplexer inside a terminal uses the terminal's.
- **Text size across displays**: font points are physical, so one size looks the same on any
  display, and `display-font.toml` gives one for all of them. macOS has no per-display font setting
  and Rex exposes no display information, so `.config/rex/scripts/display-font` sets that size again
  when the display Rex's window is on changes, undoing a size stepped by hand. One line in
  `.config/rex/appearance.lua` turns it on or off, and a `[sizes]` entry in the toml gives one
  display a size of its own. It ends with Rex's server, so no launchd job is involved. It is Rex
  only by design.
- **Sessions restored**: Rex through its resume rules (`claude` is a built-in rule), Zellij
  through its built-in resurrection, tmux through plugins. kitty only builds sessions from
  session files.
- **Resume Claude Code**: Rex and tmux bring a pane back as `claude --resume <id>`. Zellij
  does too, because Claude Code's `SessionStart` hook (`.claude/hooks/resurrect-resume.sh`)
  registers that command for the pane with `zellij action set-resurrect-command`, and
  `SessionEnd` clears it. Checked against `set-resurrect-command` in a throwaway session; a
  full restart and `zellij attach` has not been run yet.
- **Zellij `ctrl+shift+arrows` and `L`**: bound in the config, but not exercised in a
  running Zellij.

## The exit if Rex goes away

Zellij is the multiplexer and kitty the terminal to move to (PHILOSOPHY.md says why). Both have a
working config here, so leaving takes an afternoon.

- **Try Zellij:** `zellij attach -c <name>` inside any terminal, or `zellij terminal` for its built-in
  one. Ctrl j is the prefix, and `config.kdl` ends with the bindings left out until they are missed.
- **Terminal picks:** kitty is the everyday replacement (GPL, one long-time maintainer, active).
  `zellij terminal` is new: no GUI tabs or splits, no quick terminal, and desktop notifications only
  from Zellij.app, which Homebrew doesn't install. Alacritty lacks link previews and the quick
  terminal, WezTerm has had no stable release since early 2024, and iTerm2 is heavier than needed.
  Checked 2026-12-08.
- **Still untested:** a full restart followed by `zellij attach`, and the two bindings listed above.
