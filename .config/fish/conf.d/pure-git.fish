# pure's git segment, rebuilt on one `git status`, plus the branch's open GitHub PR:
# `main #123 Title…* ≡ ⇡`, with `#123 Title…` an OSC-8 link (title truncated to
# `pure_gh_pr_title_width` columns, default 40; 0 hides it). pure is a fisher plugin
# (untracked, replaced on update) and has no hook for extra segments, so this shadows
# its functions. A function defined here wins over the autoloaded file of the same
# name. When updating pure, check that the output still matches its own segment.

# pure asks git separately for each part. git on PATH here is a managed wrapper
# that adds ~11ms to every process, so this reads all of it from one `git status
# --porcelain=v2 --branch --show-stash`, which also fails outside a repo.
function _pure_prompt_git --description 'Print git repository information: branch name, dirty, stash, upstream ahead/behind'
    set --query pure_enable_git; and test "$pure_enable_git" != true; and return
    type -q --no-functions git; or return
    set --local st (command git status --porcelain=v2 --branch --show-stash --ignore-submodules 2>/dev/null); or return

    set --local branch (string replace -rf '^# branch\.head ' '' -- $st)
    set --local pr
    if test "$branch" = '(detached)'
        set branch (command git name-rev --name-only HEAD 2>/dev/null) # what pure shows
    else
        set pr (_pure_gh_pr $branch)
    end
    set --local out (_pure_set_color $pure_color_git_branch)"$branch"

    # ST (ESC \) terminates the link, not BEL: ghostty ignores the BEL-terminated form.
    if test (count $pr) -ge 2
        set --query pure_color_gh_pr; or set --local pure_color_gh_pr blue
        set --query pure_gh_pr_title_width; or set --local pure_gh_pr_title_width 40
        set --local label "#$pr[1]"
        if test -n "$pr[3]"; and test $pure_gh_pr_title_width -gt 0
            set label "$label "(string shorten --max $pure_gh_pr_title_width -- $pr[3])
        end
        set out "$out "(_pure_set_color $pure_color_gh_pr)\e']8;;'$pr[2]\e\\$label\e']8;;'\e\\
    end

    # Header lines start with `#`; any other line is a changed or untracked file.
    if string match -qv -- '#*' $st
        set out "$out"(_pure_set_color $pure_color_git_dirty)"$pure_symbol_git_dirty"
    end

    set --local stash (string match -rg '^# stash (\d+)$' -- $st)
    if test -n "$stash"
        set out "$out"(_pure_set_color $pure_color_git_stash)" $pure_symbol_git_stash"
        test "$pure_show_numbered_git_indicator" = true; and set out "$out$stash"
    end

    # No `branch.ab` line without an upstream.
    set --local pending
    set --local ab (string match -rg '^# branch\.ab \+(\d+) -(\d+)$' -- $st)
    if test -n "$ab[1]"; and test $ab[1] -gt 0
        set pending (_pure_set_color $pure_color_git_unpushed_commits)"$pure_symbol_git_unpushed_commits"
        test "$pure_show_numbered_git_indicator" = true; and set pending "$pending$ab[1]"
    end
    if test -n "$ab[2]"; and test $ab[2] -gt 0
        set pending "$pending"(_pure_set_color $pure_color_git_unpulled_commits)"$pure_symbol_git_unpulled_commits"
        test "$pure_show_numbered_git_indicator" = true; and set pending "$pending$ab[2]"
    end

    echo $out $pending
end

# pure's version strips only SGR color codes, so the URL inside an OSC-8 link
# would count towards the prompt width and needlessly shorten the directory.
# `string length --visible` skips every escape sequence.
function _pure_string_width --argument-names prompt
    string length --visible -- $prompt
end
