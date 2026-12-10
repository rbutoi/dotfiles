-- zoom-tab-marker.lua: keep a "[Z] " prefix on a window's label exactly while the window is zoomed,
-- the way tmux flags a zoomed window with Z.
--
-- Why this is a script and not part of init.lua: a zoom ends without any key the config sees.
-- Moving focus to another pane ends it on the server (session.view's zoomed_block_id becomes nil),
-- so the label has to be reconciled on every layout change. The config can't hear events: rex.on
-- works only in a script run with `rex do`. So this runs as `rex do --all` under a LaunchAgent.
--
-- Each pass writes only the labels that disagree with the zoom. Those writes raise
-- session_view_changed again, but the second pass finds nothing to change, so it settles.
-- A window renamed while zoomed gets the marker back on its new name, and a window whose zoom
-- ends loses the marker, keeping the rest of the name.
--
-- Only zooms started by the zoom_pane_server action in init.lua (cmd+shift+enter) are known to show
-- up here, because that action zooms on the server. ctrl+j z still calls the app's own pane.zoom, so
-- it shows the marker only if the app reports that zoom to the server.
--
-- Labels that were already stale when this starts are cleared on the next layout change in their
-- session, not at start: Lua has no call here that lists the sessions.
--
-- The LaunchAgent is dev.radu.rex-zoom-tab-marker. Its plist is in ~/Library/LaunchAgents and is not
-- tracked in this repo. It runs `rex --autostart=false do --all` on this file, and launchd starts it
-- only while the server's socket exists, as lowpower-cursor-shader.sh does. Log:
-- ~/Library/Logs/dev.radu.rex-zoom-tab-marker.log.

local zoom_marker = "[Z] "

local function sync(session_id)
  local view, err = rex.session.view{ session_id = session_id }
  if err then return end -- the session may have been destroyed since the event
  for _, window in ipairs(view.windows) do
    local zoomed = window.zoomed_block_id ~= nil or window.tiled_zoomed_block_id ~= nil
    local label = window.label or ""
    local base = label:sub(1, #zoom_marker) == zoom_marker and label:sub(#zoom_marker + 1) or label
    local want = zoomed and (zoom_marker .. base) or base
    if want ~= label then
      rex.session.set_window_label{ session_id = session_id, window_id = window.window_id, label = want }
    end
  end
end

rex.on("session_view_changed", function(ctx)
  sync(ctx.session_id)
end)
