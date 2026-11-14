#########
# paths #
#########

# Shims for non-interactive fish (scripts, `fish -c`); interactive shells
# switch to PATH mode below. This line is exactly what `mise activate fish --shims`
# prints, written out because running mise to get it cost 13-50ms per shell (it is a
# large binary, and on this endpoint-scanned Mac exec time swings with system load).
fish_add_path --global --move --path ~/.local/share/mise/shims

fish_add_path -g ~/.local/bin

# where mise-man-sync mirrors man pages that mise ships outside any manN/ dir
if not contains ~/.local/share/man $MANPATH
    set -gx MANPATH ~/.local/share/man $MANPATH
end
contains -- '' $MANPATH; or set -gax MANPATH '' # empty entry = splice in the defaults

# set -gx GOPATH ~/.local/go
# fish_add_path -g $GOPATH/bin

set -gx RIPGREP_CONFIG_PATH ~/.config/ripgreprc

status is-interactive || exit

# # set fish_transient_prompt 1
# set -e fish_transient_prompt

# PATH mode for the shell I type into: each tool's install dir goes on PATH,
# re-evaluated at each prompt and cd (~8ms when nothing changed), so commands
# skip the shim's ~35ms of resolving the whole toolset on every call. Programs
# started from here (tmux, Claude Code) inherit those dirs. The shims stay
# behind them as a fallback for a dir an upgrade has since removed.
#
# Start from a clean slate first. A shell started from another activated shell
# (every tmux pane: the server keeps the env it was started with) inherits that
# parent's PATH, __MISE_DIFF and __MISE_ORIG_PATH, and the inherited "original"
# PATH already holds install dirs and the shims. mise then sees its dirs as in
# place and leaves the order alone, and on each later rebuild (a cd into a dir
# with different config) restores that polluted original, so the shims landed at
# PATH[9], ahead of most tools, and `node`, `rg`, ... all went through them.
# Dropping every mise dir and the inherited state gives mise the same start as a
# fresh login; the shims are re-added at the end, which mise's non-aggressive
# rebuild keeps behind the tools (checked across prompts and cds).
set -l mise_data ~/.local/share/mise
set -e __MISE_DIFF __MISE_SESSION __MISE_ORIG_PATH
set -gx PATH (string match -v -- "$mise_data/*" $PATH)
mise activate fish | source
fish_add_path --global --append --move --path $mise_data/shims

############
# shell UX #
############

set -g fish_greeting ''

set pure_show_system_time true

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

alias g rg
alias fd 'fd --no-ignore-vcs'

###

type -q paru && alias p paru

# dotfiler lives in ~/dev/dotfiler like any other repo; the environments it
# links from are declared in ~/.config/dotfiler/config.toml
test -d ~/dev/dotfiler && alias dotup '~/dev/dotfiler/bin/dot update --skip-pull'
