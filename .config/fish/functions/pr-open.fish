function pr-open --description "Open the current branch's PR in pr-tracker, or on GitHub if it isn't running"
    # The PR URL comes from the prompt's cache, so the common case is instant and
    # offline. On a miss (first visit to a branch, or a PR opened since) ask
    # GitHub directly; if there is none, gh's "no pull requests found" is the
    # answer.
    set -l url
    set -l pr (_pure_gh_pr)
    if test (count $pr) -ge 2
        set url $pr[2]
    else
        set url (gh pr view --json url --jq .url); or return 1
    end

    # pr-tracker (a local review app) addresses a PR as /#/<owner>/<repo>/pull/<n>,
    # the tail of the GitHub URL. Any HTTP response means something is serving;
    # connection refused fails immediately, so the probe costs nothing when it's down.
    set -q pr_tracker_url; or set -l pr_tracker_url http://localhost:5173
    if curl -s -o /dev/null --max-time 1 $pr_tracker_url
        set -l tail (string replace -rf '^https?://[^/]+/(.+/pull/\d+)$' '$1' -- $url)
        and set url $pr_tracker_url/#/$tail
    end
    open $url
end
