function git --wraps git --description "git, but a pull also lists the commits it brought in"
    # Stands in for a global post-merge hook: core.hooksPath is set system-wide
    # in /etc/gitconfig, so there is no user-level place to put one.
    #
    # This is a function and not an alias or abbreviation so that a plain
    # `git pull` is caught. It only affects interactive fish: scripts, agent
    # Bash tools and zsh/bash see the real git. `git -C dir pull` and other
    # forms with options before the subcommand pass through unchanged.
    #
    # The range is "HEAD before the pull".."HEAD" rather than ORIG_HEAD..HEAD:
    # a pull that is already up to date leaves ORIG_HEAD at an earlier,
    # unrelated operation, and the log would then show stale commits.
    #
    # A big pull from several people also gets git_authors.py's per-author
    # summary under the log. Both thresholds must be met, so a pile of your own
    # commits or a couple of someone else's stays quiet. Override them with
    # `set -g git_pull_summary_min_commits N` / `..._min_authors N` (a huge N
    # turns it off). The tool takes any range by hand and defaults to the latest
    # pull, so `git_authors.py` is the same summary on demand.
    if test "$argv[1]" != pull
        command git $argv
        return
    end
    set -l before (command git rev-parse --verify --quiet HEAD)
    command git $argv
    or return
    set -l after (command git rev-parse --verify --quiet HEAD)
    if test -n "$before" -a "$before" != "$after"
        command git lgs $before..$after
        set -q git_pull_summary_min_commits; or set -l git_pull_summary_min_commits 10
        set -q git_pull_summary_min_authors; or set -l git_pull_summary_min_authors 2
        git_authors.py --min-commits $git_pull_summary_min_commits \
            --min-authors $git_pull_summary_min_authors $before..$after
    end
end
