# Git and gh abbreviations: a short, curated slice of a published set, not a vocabulary of our own.
#
# The git names are the ones jhillyerd/plugin-git uses (which follow oh-my-zsh's git plugin), so
# `gsw` or `gds` mean the same thing in any write-up or on any other machine. The plugin itself
# defines ~190 abbrs, including a few unobvious ones (`gl` is pull, `gcount` is shortlog). Only the
# commands that show up in shell history are taken, with the plugin's expansions, minus its
# opinionated flags (it makes `gb` `git branch -vv`; here `gb` is plain `git branch`).
# To grow into more of the set, copy rows from the plugin's README table, which lists them all.
#
# These are abbrs, not aliases: fish expands them on space/enter, so the real command is
# on screen and in history. Abbrs only expand when typed, never in scripts.
#
# Left out on purpose: `git checkout` (use `gsw`/`gswc`; `switch` is what history shows), and jj,
# which has its own UX and no abbrs here.

# the command itself (`g` was once an alias for rg; search with `rg`, which is two letters already)
abbr -a g git

# add
abbr -a ga git add
abbr -a gaa git add --all

# branch
abbr -a gb git branch
abbr -a gbd git branch -d
abbr -a gbD git branch -D

# commit
abbr -a gc git commit -v

# clone
abbr -a gcl git clone

# diff
abbr -a gd git diff
abbr -a gds git diff --stat
abbr -a gdca git diff --cached

# fetch / pull / push
abbr -a gf git fetch
abbr -a gfa git fetch --all --prune
abbr -a gl git pull
abbr -a gp git push

# log (a bare `git log` has no short form in the set)
abbr -a glo git log --oneline --decorate
abbr -a glog git log --oneline --decorate --graph

# rebase / reset
abbr -a grb git rebase
abbr -a grbi git rebase --interactive
abbr -a grbc git rebase --continue
abbr -a grhh git reset HEAD --hard

# show / status
abbr -a gsh git show
abbr -a gst git status

# stash
abbr -a gsta git stash
abbr -a gstp git stash pop

# switch
abbr -a gsw git switch
abbr -a gswc git switch --create

# worktree
abbr -a gwt git worktree
abbr -a gwta git worktree add
abbr -a gwtls git worktree list

# gh: no published set exists. `gh` plus the subcommand initials, for the ones in history.
abbr -a ghpc gh pr checkout
abbr -a ghpv gh pr view
abbr -a ghrl gh run list
abbr -a ghrw gh run watch
abbr -a ghwr gh workflow run
