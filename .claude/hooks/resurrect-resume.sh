#!/bin/sh
# Teach the terminal multiplexer to bring this pane back as `claude --resume <id>`.
#
# `resurrect-resume.sh set` is registered under SessionStart and `clear` under SessionEnd,
# so while a conversation is open its pane resurrects into that conversation, and once it
# ends the pane goes back to its ordinary command instead of reopening a finished one.
# The hook input on stdin is JSON with `session_id` and `cwd`.
#
# Only Zellij has a way for a program to register this (`set-resurrect-command`); outside
# it the script does nothing. tmux gets the same result from the prefix `r` binding, which
# types the resume line the session printed on exit.
#
# `--cwd` is passed so a session started in a worktree resumes there: a conversation is
# found by the directory it ran in.

[ -n "$ZELLIJ" ] || exit 0

case "$1" in
set)
    input=$(cat)
    id=$(printf '%s' "$input" | jq -r '.session_id // empty')
    cwd=$(printf '%s' "$input" | jq -r '.cwd // empty')
    [ -n "$id" ] || exit 0
    if [ -n "$cwd" ]; then
        zellij action set-resurrect-command --cwd "$cwd" -- claude --resume "$id"
    else
        zellij action set-resurrect-command -- claude --resume "$id"
    fi
    ;;
clear)
    zellij action set-resurrect-command --clear
    ;;
esac
exit 0
