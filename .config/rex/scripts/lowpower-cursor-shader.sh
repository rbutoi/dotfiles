#!/bin/sh
# lowpower-cursor-shader.sh: keep Rex's cursor shader off while macOS Low Power Mode is on.
#
# THE PROBLEM
#   Rex for Mac (1.0 preview) lags badly in Low Power Mode when a cursor shader is on
#   (Settings > Terminal > Cursor Shaders; `client.setting.terminal.cursor.shaders`, with
#   `client.setting.terminal.cursor.shader` picking the effect, "warp" in the report this
#   came from). Holding ctrl-a/ctrl-e at a shell prompt, or key repeat in general, runs
#   at a fraction of normal speed. Turning either Low Power Mode or the cursor shader
#   off removes the lag completely, so it is the shader's redraw load under the throttled
#   GPU/display, not the key bindings or the server (the server answered in ~30 ms).
#
#   Evidence from the machine it was found on (macOS 26.7.1, M5 Pro, built-in display):
#   a 3 s `sample` of Rex.app showed ~30% of main-thread time blocked in
#   -[CAMetalLayer nextDrawable] (via the display link), at ~8% CPU and ~30% GPU while idle.
#
# WHAT THIS DOES
#   Turns the shader off while Low Power Mode is on and back on when it ends. It only turns
#   the shader back on if it was the one that turned it off, so a shader you disabled
#   yourself stays disabled.
#
#   Nothing polls. `run` reconciles when one of two things happens:
#   - macOS posts the Low Power Mode notification (`notifyutil -w`), or
#   - the Rex app attaches to the server (a `client_joined` event of kind "app" from
#     `rex events --all`), which covers the app starting or restarting while the mode is
#     already on. CLI clients are ignored, because this script's own `rex do` calls join
#     as CLI clients and would otherwise retrigger it.
#   A reconcile compares the current mode with the current setting, so it is safe to run at
#   any time and any number of times.
#
#   Its life follows Rex's. The LaunchAgent runs it only while the server's socket file
#   exists (launchd `KeepAlive` > `PathState`), and `run` exits when the event stream ends,
#   which is when the server goes away. Nothing runs while Rex does not.
#
#   - Low Power Mode is read with `notifyutil -g com.apple.system.lowpowermode` (1 = on).
#   - The shader is switched with `rex do client.setting.terminal.cursor.shaders value=...`,
#     with --autostart=false so the watcher never starts a Rex server by itself.
#   - The current shader setting is read from the app's preference
#     `Workspace.cursorShadersEnabled` (domain com.superlogical.rex), which is an
#     implementation detail of the app and may change; if it cannot be read the watcher
#     does nothing rather than guess.
#   - A marker file records "the watcher turned the shader off":
#     $XDG_STATE_HOME/rex-lowpower-cursor-shader/shaders-disabled-by-watcher
#
# USAGE
#   lowpower-cursor-shader.sh install     write and load the LaunchAgent
#   lowpower-cursor-shader.sh uninstall   unload and remove it, restoring the shader if needed
#   lowpower-cursor-shader.sh run         the watch loop (what the LaunchAgent runs)
#   lowpower-cursor-shader.sh once [--lpm 0|1]   one reconcile, optionally pretending Low
#                                                Power Mode is 0 or 1 (for testing)
#   lowpower-cursor-shader.sh status      print the mode, the setting, the marker and the agent
#
# ENVIRONMENT
#   REX_BIN       path to the rex CLI (default: `rex` on PATH, else the app's
#                 RexServer/Versions/Current copy, which is what launchd sees)
#   REX_SOCKET    the server's socket file (default: ~/Library/Application Support/rex/server.sock)

set -u

LABEL=dev.radu.rex-lowpower-cursor-shader
LPM_KEY=com.apple.system.lowpowermode
SOCKET=${REX_SOCKET:-$HOME/Library/Application Support/rex/server.sock}
STATE_DIR=${XDG_STATE_HOME:-$HOME/.local/state}/rex-lowpower-cursor-shader
MARKER=$STATE_DIR/shaders-disabled-by-watcher
LOCK=$STATE_DIR/lock
PLIST=$HOME/Library/LaunchAgents/$LABEL.plist
LOG=$HOME/Library/Logs/$LABEL.log
PREF_DOMAIN=com.superlogical.rex
PREF_KEY=Workspace.cursorShadersEnabled

# The path the script was invoked by, not resolved, so a LaunchAgent keeps pointing at the
# symlink in $HOME and survives the repo moving. The plist names that path, so after the
# symlink itself moves, run `install` again.
case $0 in
  /*) SELF=$0 ;;
  *) SELF=$PWD/$0 ;;
esac

log() { printf '%s %s\n' "$(date '+%Y-%m-%d %H:%M:%S')" "$*" >&2; }

find_rex() {
  if [ -n "${REX_BIN:-}" ]; then
    printf '%s' "$REX_BIN"
  elif command -v rex >/dev/null 2>&1; then
    command -v rex
  else
    p="$HOME/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex"
    [ -x "$p" ] && printf '%s' "$p"
  fi
}

# Prints 1 or 0, or nothing when the mode cannot be read.
lpm_state() {
  notifyutil -g "$LPM_KEY" 2>/dev/null | awk 'NF { v = $NF } END { if (v == "0" || v == "1") print v }'
}

# Prints 1 or 0, or nothing when the setting cannot be read.
shaders_enabled() {
  v=$(defaults read "$PREF_DOMAIN" "$PREF_KEY" 2>/dev/null) || return 0
  case $v in 0 | 1) printf '%s' "$v" ;; esac
}

# set_shaders true|false: ask the app, then wait for the preference to show it took effect,
# so a call that reached no Rex app is not mistaken for success.
set_shaders() {
  rex=$(find_rex)
  [ -n "$rex" ] || return 1
  want=0
  [ "$1" = true ] && want=1
  "$rex" --autostart=false "do" client.setting.terminal.cursor.shaders value="$1" >/dev/null 2>&1 || return 1
  n=0
  while [ "$n" -lt 10 ]; do
    [ "$(shaders_enabled)" = "$want" ] && return 0
    sleep 0.2
    n=$((n + 1))
  done
  return 1
}

# reconcile 0|1: bring the shader in line with the Low Power Mode state. Prints nothing and
# changes nothing when the state is unknown, Rex is not running, or the shader is already
# where it should be.
reconcile() {
  case ${1:-} in
    1)
      [ -e "$MARKER" ] && return 0
      [ "$(shaders_enabled)" = 1 ] || return 0
      if set_shaders false; then
        mkdir -p "$STATE_DIR" && : >"$MARKER"
        log "low power mode on: cursor shaders turned off"
      fi
      ;;
    0)
      [ -e "$MARKER" ] || return 0
      if set_shaders true; then
        rm -f "$MARKER"
        log "low power mode off: cursor shaders turned back on"
      fi
      ;;
  esac
}

# The two event sources can fire together, so reconciles take turns. A lock older than a
# minute is left over from a killed run and is removed.
reconcile_now() {
  mkdir -p "$STATE_DIR"
  n=0
  until mkdir "$LOCK" 2>/dev/null; do
    find "$LOCK" -maxdepth 0 -mmin +1 -exec rmdir {} \; 2>/dev/null
    n=$((n + 1))
    [ "$n" -gt 100 ] && return 1
    sleep 0.2
  done
  reconcile "$(lpm_state)"
  rmdir "$LOCK"
}

run() {
  rex=$(find_rex)
  if [ -z "$rex" ]; then
    log "no rex CLI found"
    exit 1
  fi
  mkdir -p "$STATE_DIR"

  # Low Power Mode changes. The listener is a child, stopped with the script.
  (
    notifyutil -w "$LPM_KEY" | while IFS= read -r _; do
      reconcile_now
    done
  ) &
  listener=$!
  trap 'pkill -P "$listener" 2>/dev/null; kill "$listener" 2>/dev/null' EXIT
  trap 'exit 0' INT TERM

  log "watching low power mode and Rex app attaches"
  reconcile_now

  # The app attaching. This stream ends when the server goes away, which ends the script.
  "$rex" --autostart=false events --all --json 2>/dev/null | while IFS= read -r line; do
    case $line in
      *'"type":"client_joined"'*'"kind":"app"'*)
        # Give the app a moment to finish starting before it is sent a setting.
        sleep 2
        reconcile_now
        ;;
    esac
  done
  log "rex server is gone: exiting"
}

install() {
  mkdir -p "$(dirname "$PLIST")" "$(dirname "$LOG")"
  cat >"$PLIST" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key><string>$LABEL</string>
  <key>ProgramArguments</key>
  <array><string>/bin/sh</string><string>$SELF</string><string>run</string></array>
  <key>KeepAlive</key>
  <dict>
    <key>PathState</key>
    <dict><key>$SOCKET</key><true/></dict>
  </dict>
  <key>ThrottleInterval</key><integer>30</integer>
  <key>ProcessType</key><string>Background</string>
  <key>StandardErrorPath</key><string>$LOG</string>
  <key>StandardOutPath</key><string>$LOG</string>
</dict>
</plist>
EOF
  uid=$(id -u)
  launchctl bootout "gui/$uid/$LABEL" >/dev/null 2>&1
  launchctl bootstrap "gui/$uid" "$PLIST" && echo "loaded $LABEL (log: $LOG)"
}

uninstall() {
  launchctl bootout "gui/$(id -u)/$LABEL" >/dev/null 2>&1
  rm -f "$PLIST"
  if [ -e "$MARKER" ]; then
    reconcile 0
    [ -e "$MARKER" ] && echo "could not turn the shader back on: run" \
      "'rex do client.setting.terminal.cursor.shaders value=true' once Rex is running," \
      "then delete $MARKER"
  fi
  echo "removed $LABEL"
}

status() {
  printf 'low power mode : %s\n' "$(lpm_state)"
  printf 'cursor shaders : %s\n' "$(shaders_enabled)"
  if [ -e "$MARKER" ]; then
    echo "marker         : present (the watcher turned the shader off)"
  else
    echo "marker         : absent"
  fi
  if [ -S "$SOCKET" ]; then
    echo "rex server     : socket present"
  else
    echo "rex server     : no socket"
  fi
  if pid=$(launchctl print "gui/$(id -u)/$LABEL" 2>/dev/null | awk '/^[[:space:]]*pid = /{print $3}') && [ -n "$pid" ]; then
    echo "launch agent   : loaded, running (pid $pid)"
  elif launchctl print "gui/$(id -u)/$LABEL" >/dev/null 2>&1; then
    echo "launch agent   : loaded, not running"
  else
    echo "launch agent   : not loaded"
  fi
}

once() {
  lpm=
  if [ "${1:-}" = --lpm ]; then
    lpm=${2:-}
    case $lpm in 0 | 1) ;; *) echo "--lpm takes 0 or 1" >&2; exit 2 ;; esac
  else
    lpm=$(lpm_state)
  fi
  reconcile "$lpm"
}

case ${1:-} in
  run) run ;;
  once) shift; once "$@" ;;
  install) install ;;
  uninstall) uninstall ;;
  status) status ;;
  *) sed -n '2,/^$/p' "$SELF" | sed 's/^# \{0,1\}//' >&2; exit 2 ;;
esac
