# Log how long each new interactive shell took to reach its first prompt, to catch
# slow starts that never show up when timed on demand. One tab-separated line per
# shell in ~/.local/state/fish/startup.log:
#
#   time  pane_ms  config_ms  load  terminal  dir
#
# pane_ms runs from the Rex pane's creation (its id is a UUIDv7, which starts with a
# millisecond timestamp) to this file: Rex, /usr/bin/login and fish's own init. It is
# empty outside Rex, or when the pane is older than 30s (a shell started inside it).
# config_ms runs from here (the first conf.d file) to the first prompt event, before
# the prompt renders. load is the 1-minute load average.
status is-interactive; or return

set -g __startup_t0 (date +%s%N)

function __startup_log --on-event fish_prompt
    functions -e __startup_log
    set -l now (date '+%s%N %F %T' | string split -m1 ' ')
    set -l pane_ms
    if set -q REX_BLOCK
        set -l created (string split -f2 : $REX_BLOCK | string replace -a - '' | string sub -l 12)
        set -l age (math --scale 0 "$__startup_t0 / 1000000 - 0x$created")
        test $age -lt 30000; and set pane_ms $age
    end
    set -l term (set -q TMUX; and echo tmux; or echo $TERM_PROGRAM)
    string join \t -- $now[2] "$pane_ms" (math --scale 0 "($now[1] - $__startup_t0) / 1000000") \
        (string split ' ' -- (sysctl -n vm.loadavg))[2] "$term" (prompt_pwd) >>~/.local/state/fish/startup.log
    set -e __startup_t0
end
