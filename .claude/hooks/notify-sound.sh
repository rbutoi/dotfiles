#!/usr/bin/env bash
# Claude Code `Notification` hook: choose the sound by what the notification is for.
#
# The built-in notification channel is set to "Disabled" (/config -> Notifications), so this hook is
# the only thing that makes noise. The built-in channel can't tell one notification from another:
# it plays the same sound for the whole turn finishing and for a background agent finishing. A hook
# receives `notification_type`, so it can.
#
#   idle_prompt                  the turn is over and Claude is waiting for you   -> loud
#   permission_prompt, ...       a prompt is blocking on you                       -> distinct
#   agent_completed, anything    a background agent finished, or something else    -> silent
#     else                       that doesn't need you
#
# `idle_prompt` is the same signal the built-in channel used (messageIdleNotifThresholdMs after a
# turn ends), and Claude Code raises it only when you aren't typing, no dialog is open and no
# background agent is still running. A `Stop` hook would fire at every turn end regardless, which
# is why this is a `Notification` hook and not a `Stop` one.
#
# Set CLAUDE_NOTIFY_DEBUG=1 to append each payload to ~/.cache/claude-notify-sound.log, to see which
# types fire for something you heard.
set -u

payload=$(cat)
type=$(printf '%s' "$payload" | jq -r '.notification_type // empty' 2>/dev/null)

if [ -n "${CLAUDE_NOTIFY_DEBUG:-}" ]; then
  mkdir -p ~/.cache
  printf '%s %s\n' "$(date +%T)" "$payload" >> ~/.cache/claude-notify-sound.log
fi

case "$type" in
  idle_prompt) sound=Glass ;;
  permission_prompt | worker_permission_prompt | elicitation_dialog | agent_needs_input) sound=Funk ;;
  *) exit 0 ;;
esac

# afplay blocks until the sound ends; detach so the hook returns at once.
afplay "/System/Library/Sounds/$sound.aiff" >/dev/null 2>&1 &
exit 0
