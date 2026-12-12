#########
# paths #
#########

# mise's shims are already on PATH for every fish: conf.d/mise-activate.fish holds
# the cached output of `mise activate fish --shims`. Interactive shells switch to
# PATH mode below.
set -l mise_data ~/.local/share/mise
set -q MISE_DATA_DIR; and set mise_data $MISE_DATA_DIR

fish_add_path -g ~/.local/bin

# where mise-man-sync mirrors man pages that mise ships outside any manN/ dir
if not contains ~/.local/share/man $MANPATH
    set -gx MANPATH ~/.local/share/man $MANPATH
end
contains -- '' $MANPATH; or set -gax MANPATH '' # empty entry = splice in the defaults

# set -gx GOPATH ~/.local/go
# fish_add_path -g $GOPATH/bin

set -gx RIPGREP_CONFIG_PATH ~/.config/ripgreprc

# OpenCode CLI settings the app must not own, layered over the app-written
# cli.json. OpenCode rewrites ~/.config/opencode/cli.json through a temp file and
# a rename, so a link there becomes a regular file the first time a setting
# changes in the TUI (measured 2026-12; upstream anomalyco/opencode#45067, its fix
# PR still open). That file is therefore app state and stays untracked, and the
# keys that belong in git -- the keybinds and the plugin list, neither of which
# the settings screen writes -- live in cli-overrides.json.
# OPENCODE_CLI_CONFIG_CONTENT merges it over cli.json: objects merge, arrays and
# scalars replace, and the environment wins while set, so a key the settings
# screen owns must not go in there or its TUI change would never take effect.
# Set before the interactive check below, so a TUI started from a script sees it
# too; only fish-launched shells get it, and the desktop app has no keybinds of
# its own.
#
# The bindings are Claude Code's: ctrl+p/ctrl+n walk history (which is why the
# palette moved to alt+x, M-x style), ctrl+o cycles transcript verbosity, ctrl+g
# opens the editor, ctrl+s stashes and alt+s pops. Rename is unbound rather than
# left on ctrl+r, because a key this shell has muscle memory for should not
# rename a session by accident.
set -l opencode_cli_overrides ~/.config/opencode/cli-overrides.json
if test -f $opencode_cli_overrides
    set -gx OPENCODE_CLI_CONFIG_CONTENT (cat $opencode_cli_overrides | string collect)
end

# pure options. Global, not universal: pure stores its defaults as universal
# variables, which a plain `set` would overwrite in fish_variables instead of keeping
# the choice here. Above the interactive check because fish-async-prompt renders the
# git segment in a non-interactive fish, which forwards none of these.
set -g pure_show_system_time true
set -g pure_show_numbered_git_indicator true

status is-interactive || exit

# # set fish_transient_prompt 1
# set -e fish_transient_prompt

# PATH mode for the shell I type into: each tool's install dir goes on PATH,
# re-evaluated at each prompt and cd (~8ms when nothing changed), so commands
# skip the shim's ~35ms of resolving the whole toolset on every call. Programs
# started from here (tmux, Claude Code) inherit those dirs. The shims stay
# behind them as a fallback for a dir an upgrade has since removed.
#
# Start from a clean slate. A shell started from an activated one (every tmux
# pane) inherits a __MISE_ORIG_PATH that already holds install dirs and the
# shims; mise rebuilds PATH from it on every cd, so the shims stayed ahead of
# most tools. Clearing the inherited state and every path under the mise data
# dir (a prefix match: nothing else lives there) gives mise a fresh login's
# start, and the shims re-added at the end stay behind the tools.
# activate_aggressive is not the fix: it would also put tools ahead of
# ~/.local/bin and Homebrew.
set -e __MISE_DIFF __MISE_SESSION __MISE_ORIG_PATH
set -gx PATH (string match -v -- "$mise_data/*" $PATH)
__mise_activate_cached # `mise activate fish | source`, without launching mise each time
fish_add_path --global --append --move --path $mise_data/shims

############
# shell UX #
############

set -g fish_greeting ''

# pure renders synchronously; fish-async-prompt runs its git segment in a
# background fish and repaints when it finishes, so the prompt appears at once
# in a large repo. This is the setup pure's own troubleshooting docs give.
set -g async_prompt_functions _pure_prompt_git

bind alt-k backward-kill-line # standard readline, better than default C-u
bind alt-shift-c capitalize-word # alt-c for new ghostty tab
bind alt-shift-g 'pr-open; commandline -f repaint' # open the branch's PR (the link in the prompt)

# fzf
set -gx FZF_DEFAULT_OPTS "--bind 'ctrl-v:page-down,alt-v:page-up'"
set -gx fzf_preview_dir_cmd eza --all --color=always
set -gx fzf_fd_opts --hidden
set -gx fzf_diff_highlighter delta --paging=never --width=20
# fzf-preview.sh is fzf's own previewer (bat for text, chafa/kitten for images). Homebrew's
# fzf formula installs it on PATH; mise's fzf and the release tarball don't, so fzf lives in
# the Brewfile and not in mise.
set -gx fzf_preview_file_cmd fzf-preview.sh

set fzf_history_time_format %a %b %d %H:%M:%S
fzf_configure_bindings --variables=\e\cv
bind \e\cr history-pager # keep original history search

set -gx EDITOR emacsclient -t
set -gx LESS -RMiF

# Node tries a .local name's addresses in resolver order, and macOS lists link-local IPv6
# (fe80::) before IPv4. Each address gets a 250 ms attempt (Node 20+), so even a dual-stack
# host costs about 500 ms per connection. IPv4 first avoids that for Node programs started
# from fish; the opencode desktop app and its background service don't inherit it.
if not string match -q -- '*--dns-result-order*' "$NODE_OPTIONS"
    set -gx NODE_OPTIONS (string trim -- "--dns-result-order=ipv4first $NODE_OPTIONS")
end

###########
# aliases #
###########

abbr -- - cd -
abbr s sudo
abbr chmox 'chmod +x'
alias .~ 'source ~/.config/fish/config.fish'
abbr tm 'tmux new -A -s auto'

# alias e 'TERM=xterm-256color _e -nw' # console
alias e '_e -nw' # console
alias ec '_e -nc' # graphical
alias en '_e -n' # existing

function md --description "Make directory and enter it"
    mkdir -p $argv[1] && cd $argv[1]
end

function waitpid --description "Wait for a specific PID to finish"
    # TODO: macos
    gtail --pid=$argv[1] -f /dev/null
end

alias clipcp fish_clipboard_copy

# git
abbr pr-sha gh-pr-commit

#####################
# modern UNIX tools #
#####################

alias ls 'eza --group-directories-first'
alias l 'ls --git-ignore'
alias ll 'ls -l --git --git-repos'
alias la 'ls -a'
alias lla 'll -a'
alias llr 'll --time-style=relative'
set -gx EZA_ICONS_AUTO

alias b bat
alias bp 'b -p'
set -gx BAT_STYLE changes,header,header-filename,header-filesize,snip,grid
# Use bat as MANPAGER (strips formatting codes then colorizes)
set -gx MANPAGER "sh -c 'sed -u -e \"s/\\x1B\[[0-9;]*m//g; s/.\\x08//g\" | bat -p -lman'"

alias psg procs
alias psgl 'procs --use-config large'

alias fd 'fd --no-ignore-vcs'

###

type -q paru && alias p paru

# dotfiler lives in ~/dev/dotfiler like any other repo; the environments it
# links from are declared in ~/.config/dotfiler/config.toml
test -d ~/dev/dotfiler && alias dotup '~/dev/dotfiler/bin/dot update --skip-pull'
