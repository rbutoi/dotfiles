-- tabs: prefix keys, and shift variants that move the focused pane between tabs.
local lib = require("lib")
local both, view_of = lib.both, lib.view

both("c", "client.tab.new")
both("n", "client.tab.next")
both("p", "client.tab.previous")
-- last tab: Rex has no tab-only "recent" action; navigate.back returns to the previous
-- pane, in any tab.
both("l", "client.navigate.back")
rex.bind("ctrl+j>,", "client.tab.rename")
for i = 1, 9 do
  rex.bind("ctrl+j>" .. i, "client.tab.goto", { index = i })
end
-- session.undo_close (shift+cmd+t) reopens a closed tab.
rex.bind("ctrl+j>k", "client.tab.close")

-- Move the focused pane into the tab at position `index` (1-based, in the session's tab
-- order), joining beside a pane already there. Does nothing if that tab doesn't exist or
-- the pane is already in it.
local function move_pane_to_index(ctx, index)
  local view = view_of(ctx)
  local target = view.windows[index]
  if not target then return end
  for _, layer in ipairs(target.layers) do
    for _, b in ipairs(layer.blocks) do
      if b.block_id == ctx.block_id then return end -- already in that tab
    end
  end
  local anchor = target.focused_block_id
  if not anchor then
    local layer = target.layers[1]
    anchor = layer and layer.blocks[1] and layer.blocks[1].block_id
  end
  if not anchor then error("tab " .. index .. " has no pane to join") end
  local _, merr = rex.session.move_block{
    session_id = ctx.session_id,
    block_id = ctx.block_id,
    anchor_block_id = anchor,
  }
  if merr then error(merr) end
end

-- prefix shift+N moves the focused pane into tab N, as in tmux.
lib.action("move_pane_to_tab", "Move Pane to Tab N",
  function(ctx, args) move_pane_to_index(ctx, args.index) end, { index = "integer" })
for i = 1, 9 do
  rex.bind("ctrl+j>shift+" .. i, "move_pane_to_tab", { index = i })
end

-- prefix shift+n / shift+p move the pane to the next / previous tab, wrapping at the ends,
-- so it works without knowing a tab number. Steps from the active tab, which is the one
-- holding the focused pane. A single-tab session does nothing.
local function tab_step(ctx, step)
  local view = view_of(ctx)
  local count = #view.windows
  if count < 2 then return end
  local current = 1
  for i, w in ipairs(view.windows) do
    if w.window_id == view.active_window_id then current = i end
  end
  local target = current + step
  if target > count then target = 1 elseif target < 1 then target = count end
  move_pane_to_index(ctx, target)
end
lib.action("move_pane_to_next_tab", "Move Pane to Next Tab", function(ctx) tab_step(ctx, 1) end)
lib.action("move_pane_to_previous_tab", "Move Pane to Previous Tab", function(ctx) tab_step(ctx, -1) end)
rex.bind("ctrl+j>shift+n", "move_pane_to_next_tab")
rex.bind("ctrl+j>shift+p", "move_pane_to_previous_tab")
