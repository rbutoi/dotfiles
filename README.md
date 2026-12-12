[docs/PHILOSOPHY.md](docs/PHILOSOPHY.md) explains what these dotfiles are aiming for.

### Install

Managed by [my fork of `dotfiler`](https://github.com/rbutoi/dotfiler),
which lives in `~/dev/dotfiler` alongside everything else. Environments are
declared in config rather than having to sit inside the tool's own checkout, so
this repo is just a repo:

```fish
git clone https://github.com/rbutoi/dotfiles.git ~/dev/dotfiles
git clone <the private one>                    ~/dev/private-dots
git clone https://github.com/rbutoi/dotfiler.git ~/dev/dotfiler

# Directories that Emacs, fisher, mise, opencode and Zed write into, or that
# multiple environments contribute to (such as ~/.claude/skills and
# ~/.config/mise/conf.d), must be real directories so `dot` links individual
# files into them instead of symlinking the whole directory.
#
# Machine manifests live in ~/dev/private-dots/machines/<machine>.toml and
# compose the base dotfiles with role/host profiles (profiles/workstation,
# profiles/laptop, profiles/studio) and optional work overlays.
#
# bin/dot-bootstrap creates those real directories, links the chosen machine's
# manifest to ~/.config/dotfiler/conf.d/machine.toml, and runs `dot update`.
~/dev/dotfiles/bin/dot-bootstrap <machine>   # e.g. work-laptop, mac-studio
```

Without a `<machine>` argument (or `private-dots`), `dot-bootstrap` links any
already-configured `machine.toml` or falls back to linking `dotfiles` (and
`private-dots` if present) directly.

Afterwards, `dotup` (see `.config/fish/config.fish`) is `dot update --skip-pull`.
