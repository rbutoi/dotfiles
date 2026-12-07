function _pure_gh_pr --argument-names branch --description 'Open GitHub PR for the current branch, from a cache: prints number, URL, then title'
    # The prompt can't wait on the network (`gh` takes ~0.5s), so this only ever
    # reads a cache file. A stale or missing entry starts a detached `gh` that
    # rewrites it, and the PR shows up on the next prompt. Entries are keyed by
    # worktree + branch, so switching branches never shows another branch's PR.
    #
    # The cache file's mtime is its age. It is touched *before* the refresh starts
    # so the next prompt (and every other shell) sees a fresh entry and doesn't
    # start a second `gh`. If `gh` fails (offline, not logged in, not a GitHub
    # remote) the file keeps its previous content and is retried after the TTL.
    #
    # The prompt passes the branch it already read from `git status`; pr-open
    # passes nothing.
    type -q gh; or return 1
    test -n "$branch"; or set branch (command git symbolic-ref --short HEAD 2>/dev/null); or return 1
    set -l top (command git rev-parse --show-toplevel 2>/dev/null); or return 1

    set -l dir (set -q XDG_CACHE_HOME; and echo $XDG_CACHE_HOME; or echo $HOME/.cache)/fish/gh-pr
    set -l file $dir/(printf %s "$top:$branch" | cksum | string split -f1 ' ')

    # A known PR rarely changes under us; "no PR" is rechecked sooner so a PR
    # that was just opened appears within a couple of minutes.
    set -l ttl 120
    test -s $file; and set ttl 600

    if not test -e $file; or test (path mtime -R $file) -ge $ttl
        mkdir -p $dir; and touch $file
        # Open PRs only: `gh pr view` also returns merged/closed PRs, which would
        # keep a long-dead PR on a reused branch name. Redirect every fd: this
        # runs inside the async-prompt command substitution, which waits for EOF
        # on stdout and would hang until `gh` returns.
        command sh -c '
            out=$(gh pr list --head "$1" --state open --limit 1 --json number,url,title \
                --jq ".[0] | select(.) | \"\(.number)\t\(.url)\t\(.title)\"") || exit
            printf "%s" "$out" >"$2.$$" && mv "$2.$$" "$2"
        ' sh $branch $file >/dev/null 2>&1 </dev/null &
        disown
    end

    # Title last, and split at most twice, so a tab in it can't shift the fields.
    # PR titles are free text from other people: control characters (including
    # ESC, which could smuggle in terminal escape sequences) become spaces.
    test -s $file; or return 1
    set -l fields (string collect <$file | string trim | string split -m2 \t)
    test (count $fields) -ge 2; or return 1
    test (count $fields) -ge 3
    and set fields[3] (string replace -ra '[[:cntrl:]]' ' ' -- $fields[3] | string collect)
    printf '%s\n' $fields
end
