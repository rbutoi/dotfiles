#!/usr/bin/env bash
# Claude Code Stop hook: raise a desktop notification the moment Claude ends its
# turn, as an OSC 9 escape that the terminal (Ghostty here) turns into a
# notification.
#
# Why not the built-in one: Claude Code's "waiting for your input" notification
# only fires after the session has sat idle for messageIdleNotifThresholdMs
# (a minute by default), so it lands well after Claude actually stopped. Raise
# that threshold in ~/.claude.json so the two don't both fire. Permission
# prompts keep the built-in notification, which is already immediate.
#
# Why OSC 9 and not osascript: it works over ssh and in any terminal that speaks
# it, and the notification comes from the terminal app itself rather than from
# Script Editor.
#
# Where to write it: a hook's stdout goes to Claude Code, not the terminal, and
# hooks have no controlling terminal (/dev/tty fails with "device not
# configured"). So walk up the process tree to the first ancestor with a tty,
# which is the claude process, and write to that tty.
#
# tmux doesn't forward OSC 9 notifications (only OSC 9;4 progress), so inside
# tmux the sequence goes out as DCS passthrough, with every ESC doubled. That
# needs `allow-passthrough all` in tmux.conf; plain `on` drops passthrough from
# panes that aren't visible, which is exactly when the notification matters.

input=$(cat)
message=$(printf '%s' "$input" | jq -r '.message // empty' 2>/dev/null)
[ -n "$message" ] || message="Claude is waiting for your input"
# Control characters (BEL, ESC) in the body would end the escape early.
message=$(printf '%s' "$message" | tr -d '\000-\037\177')

pid=$PPID
tty=
while [ -n "$pid" ] && [ "$pid" -gt 1 ]; do
	tty=$(ps -o tty= -p "$pid" 2>/dev/null | tr -d ' ')
	case $tty in
	'' | '?' | '??') tty= ;;
	*) break ;;
	esac
	pid=$(ps -o ppid= -p "$pid" 2>/dev/null | tr -d ' ')
done
[ -n "$tty" ] && [ -w "/dev/$tty" ] || exit 0

if [ -n "$TMUX" ]; then
	# shellcheck disable=SC1003 # the trailing \\ is printf's backslash, closing ST
	printf '\033Ptmux;\033\033]9;%s\007\033\\' "$message" >"/dev/$tty"
else
	printf '\033]9;%s\007' "$message" >"/dev/$tty"
fi
exit 0
