# gh abbreviations. Git's come from the jhillyerd/plugin-git fisher plugin (see fish_plugins), a
# published set that follows oh-my-zsh's names. No such set exists for gh, so these are `gh` plus the
# subcommand initials, only for the ones that show up in shell history.
#
# Abbrs, not aliases: fish expands them on space/enter, so the real command stays on screen and in
# history, and fish-abbreviation-tips reminds us of one when we type the long form. Abbrs only expand
# when typed, never in scripts.
abbr -a ghpc gh pr checkout
abbr -a ghpv gh pr view
abbr -a ghrl gh run list
abbr -a ghrw gh run watch
abbr -a ghwr gh workflow run
