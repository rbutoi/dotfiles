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
    end
end
