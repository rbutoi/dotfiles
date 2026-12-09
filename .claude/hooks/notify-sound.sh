#!/bin/sh
# Plays a macOS system sound by name: `notify-sound.sh Hero`.
#
# Registered once per sound under `Notification` in settings.json, with a `matcher` on the
# notification type, so the type-to-sound mapping lives next to the registration and this script
# only plays. Claude Code's own notification channel is set to "Disabled" (`preferredNotifChannel`)
# because it plays one sound for every type, a finished background agent included. Types with no
# matcher entry (`agent_completed` among them) stay silent.
#
# The matcher on `idle_prompt` is what makes "the whole turn finished" a sound of its own: Claude
# Code raises it only when you aren't typing, no dialog is open and no background agent is still
# running. A `Stop` hook would fire at every turn end regardless.
#
# Fallback only: `ccm` (registered on Stop, PermissionRequest and Elicitation) plays its own sounds
# and knows more, such as skipping the sound while you are looking at the pane and re-pinging. Both
# sounding at once is a double ding, so this script stays silent while ccm's daemon runs and plays
# only where ccm is absent or down (a remote workspace, a crashed daemon).
pgrep -qf 'ccm daemon' && exit 0

# afplay blocks until the sound ends; detach it so the hook returns at once.
afplay "/System/Library/Sounds/$1.aiff" >/dev/null 2>&1 &
