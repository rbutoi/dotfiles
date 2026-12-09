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
# Output is a `systemMessage` JSON object on stdout with exit 0: SessionStart shows that text to the
# user alone. Plain stdout would be injected into the model's context instead, and the obvious
# alternative, stderr with exit 2, does reach the user but is labelled "hook failed" in the UI.
# A hook cannot open a picker or change the model itself, so this is only a reminder to run `/model`.
#
# `model` can be absent from the input; then there is nothing to compare and the hook stays quiet.

model=$(jq -r '.model // empty' | tr '[:upper:]' '[:lower:]')

case "$model" in
*opus* | *fable*)
    jq -nc --arg m "$model" '{systemMessage: "Context was just compacted on \($m). If what is left is smaller, mechanical follow-up, this is the moment to switch with /model (Sonnet)."}'
    ;;
esac
exit 0
