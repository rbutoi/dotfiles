# Show the branch's open GitHub PR next to it in pure's git segment: `main #123`,
# with `#123 Title…` an OSC-8 link (title truncated to `pure_gh_pr_title_width`
# columns, default 40; 0 hides it). pure is a fisher plugin (untracked, replaced on
# update) and has no hook for extra segments, so this shadows two of its
# functions. A function defined here wins over the autoloaded file of the same
# name. When updating pure, check that these still match the originals.

# Same as pure's, plus the PR. ST (ESC \) terminates the link, not BEL: ghostty
# ignores the BEL-terminated OSC-8 form.
function _pure_prompt_git_branch
    set --local git_branch (_pure_parse_git_branch)
    set --local git_branch_color (_pure_set_color $pure_color_git_branch)
    set --local out "$git_branch_color$git_branch"

    set --local pr (_pure_gh_pr)
    if test (count $pr) -ge 2
        set --query pure_color_gh_pr; or set --local pure_color_gh_pr blue
        set --local pr_color (_pure_set_color $pure_color_gh_pr)
        set --query pure_gh_pr_title_width; or set --local pure_gh_pr_title_width 40
        set --local label "#$pr[1]"
        # Entries cached before titles were stored have none; it appears on refresh.
        if test (count $pr) -ge 3; and test $pure_gh_pr_title_width -gt 0
            set label "$label "(string shorten --max $pure_gh_pr_title_width -- $pr[3])
        end
        set out "$out $pr_color"\e']8;;'$pr[2]\e\\$label\e']8;;'\e\\
    end

    echo $out
end

# pure's version strips only SGR color codes, so the URL inside an OSC-8 link
# would count towards the prompt width and needlessly shorten the directory.
# `string length --visible` skips every escape sequence.
function _pure_string_width --argument-names prompt
    string length --visible -- $prompt
end
