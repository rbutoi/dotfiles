-- watcher.lua: "[Z] name" on a zoomed window's tab, or "[Z] <pane title>" when it has no name (empty
-- label, or "Window " and the last 8 characters of its ID); undone on unzoom. See README.md. Each pass
-- writes only labels that disagree, so the session_view_changed its own writes raise settles.

local zoom_marker = "[Z]"
local following = {} -- window_id -> zoomed block, for zoomed windows whose tab shows the pane title

local function set_label(session_id, window_id, label)
  rex.session.set_window_label{ session_id = session_id, window_id = window_id, label = label }
end

-- Rex trims trailing spaces from a label, so an empty text stores "[Z]": write and read it without one.
local function mark(text)
  return ((zoom_marker .. " " .. text):gsub(" +$", ""))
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
      local reply = unnamed and rex.block.call("com.superlogical.terminal", "title", { block_id = block })
      want = mark(unnamed and (reply and reply.title or "") or name)
    elseif marked then
      want = unnamed and "" or name
    end
    if want ~= label then set_label(ctx.session_id, id, want) end
  end
end)

-- Titles change many times a second, so this touches only the windows showing this pane's title.
rex.on("terminal.title_changed", function(ctx, ev)
  for id, block in pairs(following) do
    if block == ctx.block_id then set_label(ctx.session_id, id, mark(ev.title)) end
  end
end)
