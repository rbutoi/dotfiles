-- zoom-tab-marker.lua: prefix a zoomed window's tab with "[Z] ", like tmux's Z flag. A tab shows the
-- window's label, or the focused pane's title when the label is empty.
--   - named window:   "[Z] name"; the name returns on unzoom.
--   - unnamed window (empty label, or "Window " and the last 8 characters of its ID): "[Z] <pane
--     title>", followed as the title changes; the label is cleared on unzoom so the tab follows the
--     title again. A restart mid-zoom keeps the text after the marker as the name.
-- A script, not part of init.lua: moving focus ends a zoom on the server with no key the config sees,
-- and rex.on works only under `rex do`. It runs as `rex --autostart=false do --all` under the
-- LaunchAgent dev.radu.rex-zoom-tab-marker (plist in ~/Library/LaunchAgents, not tracked here; log in
-- ~/Library/Logs), which launchd starts only while the server's socket exists, as
-- lowpower-cursor-shader.sh does. Each pass writes only labels that disagree, so the
-- session_view_changed its own writes raise settles.
-- Only the zoom_pane_server action in init.lua (cmd+shift+enter) is known to zoom on the server;
-- ctrl+j z calls the app's own pane.zoom and shows the marker only if the app reports that zoom.

local terminal = "com.superlogical.terminal"
local zoom_marker = "[Z]"
local following = {} -- window_id -> zoomed block, for zoomed windows whose tab shows the pane title

local function set_label(session_id, window_id, label)
  rex.session.set_window_label{ session_id = session_id, window_id = window_id, label = label }
end

-- Rex trims trailing spaces from a label, so an empty text stores "[Z]", not "[Z] ". Both the
-- written and the recognised form drop the space, or an empty pane title stacks a second marker.
local function mark(text)
  return ((zoom_marker .. " " .. text):gsub(" +$", ""))
end

local function pane_title(block_id)
  local reply = rex.block.call(terminal, "title", { block_id = block_id })
  return reply and reply.title or ""
end

rex.on("session_view_changed", function(ctx)
  local view, err = rex.session.view{ session_id = ctx.session_id }
  if err then return end -- the session may have been destroyed since the event
  for _, window in ipairs(view.windows) do
    local id, label = window.window_id, window.label or ""
    local marked = label == zoom_marker or label:sub(1, #zoom_marker + 1) == zoom_marker .. " "
    local name = marked and label:sub(#zoom_marker + 2) or label
    local unnamed = name == "" or name == "Window " .. id:sub(-8) or (marked and following[id] ~= nil)
    local block = window.tiled_zoomed_block_id or window.zoomed_block_id
    following[id] = block and unnamed and block or nil
    local want = label
    if block then
      want = mark(unnamed and pane_title(block) or name)
    elseif marked then
      want = unnamed and "" or name
    end
    if want ~= label then set_label(ctx.session_id, id, want) end
  end
end)

-- A title can change many times a second (a coding agent's working dots), so this touches only the
-- windows whose tab shows that pane's title, with no view call.
rex.on("terminal.title_changed", function(ctx, ev)
  for id, block in pairs(following) do
    if block == ctx.block_id then set_label(ctx.session_id, id, mark(ev.title)) end
  end
end)
