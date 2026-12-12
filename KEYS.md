# Keys

The bindings every multiplexer here follows, by hand (see
[PHILOSOPHY.md](PHILOSOPHY.md) for why they are not generated). Which terminals follow
each row, and where one differs, is in [FEATURES.md](FEATURES.md); update both when a
binding changes.

## Prefix: ctrl+j

| Key | Does |
| --- | --- |
| `ctrl+j` | send a literal ctrl+j |
| `c`, `ctrl+c` | new tab, in the current directory |
| `n` / `p`, and with ctrl | next / previous tab |
| `l`, `ctrl+l` | last tab |
| `1`–`9` | go to tab N |
| `,` | rename tab |
| `k` | close tab |
| `f` / `b`, and with ctrl | next / previous pane |
| `L` | last pane |
| `\` | split right |
| `-`, `_` | split down |
| `z`, `ctrl+z` | zoom pane |
| `x` | close pane |
| `m` | floating terminal: open one, then hide or restore it |
| `"` | move the pane to a new tab |
| `shift+1`–`9` | move the pane to tab N |
| `shift+n` / `shift+p` | move the pane to the next / previous tab, wrapping at the ends |
| `s` | previous session, or the next one (Rex steps over its quick terminal) |
| `w` | session picker |
| `ctrl+s` | make the pane a few rows high, to park a status pane |
| `d` | detach |
| `space`, `ctrl+space`, `[` | copy mode |
| `]`, `ctrl+]` | paste |
| `alt+1` / `alt+2` | even layout, side by side / stacked |
| `alt+3` / `alt+4` | main pane on top / on the left, the rest in a row / column beside it (tmux's 24 rows / 80 columns) |
| `alt+5` | tiled grid |
| `alt+6` / `alt+7` | `alt+3` / `alt+4` with the main pane at the bottom / on the right |
| `r` | type and run the last `claude --resume <id>` line from the pane's scrollback |
| `ctrl+h` | pick a link from the pane with fzf and open it (Rex also has `u`; `U` opens the newest) |

## Without the prefix

| Key | Does |
| --- | --- |
| `ctrl+shift+arrows` | resize pane |
| `` ctrl+` `` | quick terminal: a terminal over any app, shown or hidden from anywhere (Rex's own global key; the `~` key, without shift) |
| `cmd+d` | reaches the program: Claude Code's push-to-talk, hold to dictate; it never sends, Enter does (`voice.autoSubmit` is false) |
| `cmd+=` / `cmd+-` / `cmd+0` | text size of the whole terminal: bigger, smaller, back to the default |
| `cmd+alt+=` / `cmd+alt+-` / `cmd+alt+0` | text size of the focused pane only |

## Copy mode: Emacs keys

`ctrl+n` / `ctrl+p` line, `alt+f` / `alt+b` word, `ctrl+alt+f` / `ctrl+alt+b` whole word,
`ctrl+v` / `alt+v` page, `alt+<` / `alt+>` top and bottom, `ctrl+s` / `ctrl+r` search, `q`,
`esc` or `ctrl+g` to leave. Where copy mode can select, `ctrl+space` marks and `alt+w`
copies.

## Terminals

A terminal is either its own multiplexer or a plain one with a multiplexer inside, and
either way the keys above work in it:

- **Its own multiplexer** (Rex, kitty, `zellij terminal`): it binds the prefix keys
  itself. Don't run another multiplexer inside, or the outer one takes `ctrl+j` first.
- **Plain** (Ghostty): it binds none of the keys above, so `ctrl+j`, `ctrl+shift+arrows`
  and the Alt keys reach Zellij or tmux inside.

In each, both Option keys are Alt, and the look is the same: Ubuntu Mono 15, 0.9 opacity
with blur.
