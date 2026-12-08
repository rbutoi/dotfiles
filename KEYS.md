# Keys

The bindings every multiplexer here follows, by hand (see
[PHILOSOPHY.md](PHILOSOPHY.md) for why they are not generated). "Differs" names only the
tools that don't follow the row; [FEATURES.md](FEATURES.md) is the same, one column per terminal.

## Prefix: ctrl+j

| Key | Does | Differs |
| --- | --- | --- |
| `ctrl+j` | send a literal ctrl+j | |
| `c`, `ctrl+c` | new tab, in the current directory | |
| `n` / `p`, and with ctrl | next / previous tab | |
| `l`, `ctrl+l` | last tab | Rex: back to the previous pane, in any tab |
| `1`–`9` | go to tab N | |
| `,` | rename tab | |
| `k` | close tab | tmux asks first |
| `f` / `b`, and with ctrl | next / previous pane | |
| `L` | last pane | Rex: not bound |
| `\` | split right | |
| `-`, `_` | split down | tmux: `_` also gives the new pane all the height |
| `z`, `ctrl+z` | zoom pane | |
| `x` | close pane | tmux asks first |
| `"` | move the pane to a new tab | |
| `s`, `ctrl+s` | previous session, or the next one | |
| `w` | session picker | |
| `d` | detach | Rex, kitty: no detach |
| `space`, `ctrl+space`, `[` | copy mode | kitty: opens the scrollback in Emacs |
| `]`, `ctrl+]` | paste | Zellij: not bound; the terminal pastes |
| `alt+1` / `alt+2` | even layout, side by side / stacked | Zellij: not bound yet |
| `r` | type and run the last `claude --resume <id>` line from the pane's scrollback | Zellij, kitty: not bound |

## Without the prefix

| Key | Does | Differs |
| --- | --- | --- |
| `ctrl+shift+arrows` | resize pane | |
| `ctrl+shift+1`–`9` | move the pane to tab N | tmux: prefix and `shift+N` instead; Zellij, kitty: not bound |
| `cmd+d` | reaches the program: Claude Code's push-to-talk | |
| `cmd+=` / `cmd+-` / `cmd+0` | text size of every pane in the session: bigger, smaller, back to the default | kitty: `cmd+=` and `cmd+-` only, no reset |
| `cmd+alt+=` / `cmd+alt+-` / `cmd+alt+0` | text size of the focused pane only | Rex only |

## Copy mode: Emacs keys

`ctrl+n` / `ctrl+p` line, `alt+f` / `alt+b` word, `ctrl+alt+f` / `ctrl+alt+b` whole word
(tmux: matching bracket instead), `ctrl+v` / `alt+v` page, `alt+<` / `alt+>` top and bottom,
`ctrl+s` / `ctrl+r` search, `q`, `esc` or `ctrl+g` to leave (tmux: `ctrl+g` only clears
the selection). Where copy mode can select, `ctrl+space` marks and `alt+w` copies.
Zellij's copy mode only scrolls and searches; it selects with the mouse, and `e` opens
the scrollback in the editor.

## Terminals

A terminal is either its own multiplexer or a plain one with a multiplexer inside, and
either way the keys above work in it:

- **Its own multiplexer** (Rex, kitty, `zellij terminal`): it binds the prefix keys
  itself. Don't run another multiplexer inside, or the outer one takes `ctrl+j` first.
- **Plain** (Ghostty): it binds none of the keys above, so `ctrl+j`, `ctrl+shift+arrows`
  and the Alt keys reach Zellij or tmux inside.

In each, both Option keys are Alt, and the look is the same: Ubuntu Mono 15, 0.9 opacity
with blur.
