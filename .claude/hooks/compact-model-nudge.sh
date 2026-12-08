#!/bin/sh
# After a compaction on a top-tier model, remind the user that now is the cheap moment to drop
# to a smaller one.
#
# Registered under SessionStart with `"matcher": "compact"`, which fires once when an auto or
# manual compaction finishes. The context was just emptied, so a model switch costs no cache
# rewarm of a long history, and the follow-up tweaks after a big task are usually small and
# mechanical enough for Sonnet.
#
# Why SessionStart and not PostCompact: only SessionStart's stdin JSON carries `model`, and
# PostCompact discards `systemMessage`, so it has no way to speak to the user.
#
# Output goes to stderr with exit 2, the documented way for SessionStart to show text to the user
# alone. Stdout would be injected into the model's context instead, which we don't want. A hook
# cannot open a picker or change the model itself, so this is only a reminder to run `/model`.
#
# Fable is matched next to Opus. The subscription can't use Fable today, so that pattern never
# fires; it stays because it is harmless and covers the day access arrives.
#
# `model` can be absent from the input; then there is nothing to compare and the hook stays quiet.

model=$(jq -r '.model // empty' | tr '[:upper:]' '[:lower:]')

case "$model" in
*opus* | *fable*)
    printf 'Context was just compacted on %s. If what is left is smaller, mechanical follow-up, this is the moment to switch with /model (Sonnet).\n' "$model" >&2
    exit 2
    ;;
esac
exit 0
