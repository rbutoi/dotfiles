# Deliberately (almost) empty: it shadows Homebrew's
# /opt/homebrew/share/fish/vendor_conf.d/mise-activate.fish. fish runs only the first
# conf.d file of a given name, and the user's conf.d comes before vendor dirs.
#
# That vendor hook runs `mise activate fish` (and so a full `mise hook-env`) in every
# fish, interactive or not, before config.fish, which then activates mise again in the
# mode it actually wants. The duplicate cost 60-100ms per new shell (most of the blank
# pause before the prompt in a fresh tmux pane), and it also ran in each background
# fish that fish-async-prompt spawns for the git segment. config.fish owns activation.
#
# Shadowing rather than `set -gx MISE_FISH_AUTO_ACTIVATE 0`: that variable would leak
# into every child process and change behaviour for anything else that reads it.
