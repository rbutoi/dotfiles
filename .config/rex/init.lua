-- Rex config: Rex's defaults plus the shared bindings in KEYS.md.

-- prefix: ctrl+j; pressed twice it sends a literal ctrl+j
rex.bind("ctrl+j>ctrl+j", "pane.send_key", { key = "ctrl+j" })
rex.bind("ctrl+j>shift+r", "client.config.reload")

-- Binds a prefix key, and the same key with ctrl held, so ctrl need not be let go of
-- between the prefix and the key.
local function both(key, action, args)
  rex.bind("ctrl+j>" .. key, action, args)
  rex.bind("ctrl+j>ctrl+" .. key, action, args)
end

-- A block's own methods (format, write, size) go through block.method with their arguments
-- under `args`; passed flat they are silently dropped.
local function block_method(ctx, method, args)
  return rex.call("block.method", {
    session_id = ctx.session_id, block_id = ctx.block_id, method = method, args = args,
  })
end

-- tabs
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

-- panes
both("f", "pane.focus_next")
both("b", "pane.focus_previous")
-- TO REPORT UPSTREAM (Rex has no public tracker; use the Discord, whose invite is a signup form at
-- https://www.superlogical.com/rex/docs/community/discord, or email hello@superlogical.com):
--  - Holding cmd+] / cmd+[ repeats pane.focus_next / pane.focus_previous with no way to turn that
--    off in rex.bind, and a config action cannot wrap them: client.perform from a key press is
--    never answered by the app, so it times out (10 s by default, which freezes typing).
--  - A block method's arguments passed flat, such as `unwrap` to `format`, are dropped without an error.
rex.bind("ctrl+j>\\", "pane.split", { direction = "right" })
rex.bind("ctrl+j>-", "pane.split", { direction = "down" })
rex.bind("ctrl+j>shift+-", "pane.split", { direction = "down" })
rex.bind("ctrl+j>x", "pane.close")
both("z", "pane.zoom")
-- A [Z] in the tab of a zoomed pane (zoom-marker/README.md).
require("zoom-marker").setup{ enabled = true }
-- One key for a scratch terminal over the layout, like Zellij's ToggleFloatingPanes:
-- with no floating pane in the active tab it opens one, otherwise it hides or restores
-- it. Neither built-in is a toggle alone: pane.new_floating always makes another pane,
-- and pane.minimize_floating never makes one. Close a float for good with the pane
-- close key (ctrl+j x).
local function has_floating(view)
  for _, window in ipairs(view.windows) do
    if window.window_id == view.active_window_id then
      for _, layer in ipairs(window.layers) do
        if layer.kind == "floating" then return true end
      end
    end
  end
  return false
end
rex.action{
  name = "float_toggle",
  title = "Toggle Floating Terminal",
  run = function(ctx)
    local view, err = rex.session.view{ session_id = ctx.session_id }
    if err then error(err) end
    rex.client.queue(has_floating(view) and "pane.minimize_floating" or "pane.new_floating")
  end,
}
rex.bind("ctrl+j>m", "float_toggle")
rex.bind("ctrl+j>shift+'", "pane.move_to_new_tab")
-- Pane resize mode: ctrl+j e, then hjkl or the arrows for 4% a press, shift+hjkl for 15%.
-- hjkl are Vim's: all four directions sit on the home row with no modifier. The arrows are
-- there for ease, since they need no learning. The mode is exclusive, so the keys don't
-- reach the shell while it's on; Escape or ctrl+g leaves it.
rex.mode("resize", { exclusive = true })
rex.bind("ctrl+j>e", "client.mode.enter", { name = "resize" })
rex.bind("resize/h", "pane.resize", { direction = "left", amount = 4 })
rex.bind("resize/j", "pane.resize", { direction = "down", amount = 4 })
rex.bind("resize/k", "pane.resize", { direction = "up", amount = 4 })
rex.bind("resize/l", "pane.resize", { direction = "right", amount = 4 })
rex.bind("resize/left", "pane.resize", { direction = "left", amount = 4 })
rex.bind("resize/down", "pane.resize", { direction = "down", amount = 4 })
rex.bind("resize/up", "pane.resize", { direction = "up", amount = 4 })
rex.bind("resize/right", "pane.resize", { direction = "right", amount = 4 })
rex.bind("resize/shift+h", "pane.resize", { direction = "left", amount = 15 })
rex.bind("resize/shift+j", "pane.resize", { direction = "down", amount = 15 })
rex.bind("resize/shift+k", "pane.resize", { direction = "up", amount = 15 })
rex.bind("resize/shift+l", "pane.resize", { direction = "right", amount = 15 })
rex.bind("resize/=", "pane.balance")
rex.bind("resize/ctrl+g", "client.mode.exit")
-- cmd+d (Split Right by default) reaches the program instead; see KEYS.md.
rex.unbind("cmd+d")

-- text size: cmd+= / cmd+- step the size every pane starts from, so the whole terminal
-- zooms at once, one step per press (the setting action does not repeat while held). It
-- writes the default in Settings, so cmd+0 puts that default back from display-font.toml,
-- which is where the size per display is set. cmd+alt with the same keys uses Rex's own font
-- actions, which step only the focused pane. A loop over the panes cannot do the whole
-- terminal: those actions ignore the pane they are aimed at and always act on the focused one.
local size_setting = "client.setting.terminal.typography.size"
-- The helpers in scripts/ are uv scripts. Rex's own environment has no uv on its PATH, so
-- they run through mise's uv shim by path.
local home = os.getenv("HOME") or ""
local function uv_script(name, command)
  return { home .. "/.local/share/mise/shims/uv", "run", "--script", home .. "/.config/rex/scripts/" .. name, command }
end
rex.bind("cmd+=", size_setting, { increase = 1 })
rex.bind("cmd+shift+=", size_setting, { increase = 1 }) -- the "+" spelling of cmd+=
rex.bind("cmd+-", size_setting, { decrease = 1 })
-- cmd+0 sets the home monitor's size natively (display-font.toml has the sizes per display). The
-- setting's own reset goes to the app default of 12, and a process or a call back into the app per
-- press stalls typing (see AGENTS.md). The laptop panel's 15 is set by display-font when the display
-- changes, so there cmd+0 gives 14 until it is bound per display.
rex.bind("cmd+0", size_setting, { value = 14 })

rex.bind("cmd+alt+=", "client.font.increase")
rex.bind("cmd+alt+-", "client.font.decrease")
rex.bind("cmd+alt+0", "client.font.reset")

-- display-font sets the default size per display (display-font.toml), since Rex has no
-- display information of its own. Rex starts it here, detached because Rex would stop it
-- when the load ends, and it ends itself when the server's socket goes; a copy that is
-- already running makes a new one exit, so a reload leaves exactly one.
rex.exec.start(uv_script("display-font", "run"), { detach = true })

-- The app's Settings (interface style, tabs, themes) live in settings.toml; this applies them
-- from the command palette. Not bound to a key: it is for a new machine or after the app's
-- preferences were reset.
rex.action{
  name = "apply_settings",
  title = "Apply Settings from settings.toml",
  run = function()
    local res, err = rex.exec(uv_script("rex-settings", "apply"))
    if err then error(err) end
    if res.code ~= 0 then rex.log("warn", "apply_settings: " .. (res.stdout or "") .. (res.stderr or "failed")) end
  end,
}

-- sessions: prefix s cycles the sidebar, so with two it flips between them; prefix w (or
-- cmd+k) opens the picker. The quick terminal is a session of its own, but it has its own
-- toggle key and nothing to switch back to, so the cycle steps over it. The built-in
-- session.next cannot skip one, hence this action: it walks session.list (sidebar order)
-- from the current session and selects the next one that is not the quick terminal. The
-- picker still lists it. From inside the quick terminal the walk starts at its place in the
-- list, so the key leaves it for the session after it.
-- The app gives that session the fixed label "quick-terminal" when the quick terminal
-- shortcut first opens it (the string is in the app itself), and the match is on that label,
-- so renaming the session would make the cycle include it again.
local quick_terminal = "quick-terminal"
rex.action{
  name = "session_next",
  title = "Next Session, Skipping the Quick Terminal",
  run = function(ctx)
    local res, err = rex.call("session.list", {})
    if not res then error(err) end
    local sessions = res.sessions or {}
    local current
    for i, s in ipairs(sessions) do
      if s.session_id == ctx.session_id then current = i end
    end
    if not current then return end
    for step = 1, #sessions - 1 do
      local s = sessions[(current - 1 + step) % #sessions + 1]
      if s.label ~= quick_terminal then
        rex.client.queue("session.select", { session_id = s.session_id })
        return
      end
    end
  end,
}
-- Plain s only: prefix ctrl+s is pane_small, as in tmux.
rex.bind("ctrl+j>s", "session_next")
rex.bind("ctrl+j>w", "session.switch")

-- Move the focused pane into the tab at position `index` (1-based, in the session's
-- tab order), joining beside a pane already there. Does nothing if that tab doesn't
-- exist or the pane is already in it.
local function move_pane_to_index(ctx, index)
  local view, err = rex.session.view{ session_id = ctx.session_id }
  if not view then error(err) end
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
rex.action{
  name = "move_pane_to_tab",
  title = "Move Pane to Tab N",
  args = { index = "integer" },
  run = function(ctx, args) move_pane_to_index(ctx, args.index) end,
}
for i = 1, 9 do
  rex.bind("ctrl+j>shift+" .. i, "move_pane_to_tab", { index = i })
end

-- prefix shift+n / shift+p move the pane to the next / previous tab, wrapping at the
-- ends, so it works without knowing a tab number. Steps from the active tab, which is
-- the one holding the focused pane. A single-tab session does nothing.
local function tab_step(ctx, step)
  local view, err = rex.session.view{ session_id = ctx.session_id }
  if not view then error(err) end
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
rex.action{
  name = "move_pane_to_next_tab",
  title = "Move Pane to Next Tab",
  run = function(ctx) tab_step(ctx, 1) end,
}
rex.action{
  name = "move_pane_to_previous_tab",
  title = "Move Pane to Previous Tab",
  run = function(ctx) tab_step(ctx, -1) end,
}
rex.bind("ctrl+j>shift+n", "move_pane_to_next_tab")
rex.bind("ctrl+j>shift+p", "move_pane_to_previous_tab")

-- The tiled layer of the session view that holds the block.
local function tiled_layer_of(view, block_id)
  for _, win in ipairs(view.windows) do
    for _, layer in ipairs(win.layers) do
      if layer.kind == "tiled" then
        for _, b in ipairs(layer.blocks) do
          if b.block_id == block_id then return layer end
        end
      end
    end
  end
end

-- The splits from the layout's root down to the block, each with the side the block is on,
-- and the block's own node as `leaf`.
local function path_to(node, block_id, path)
  if not node.split then
    if node.block_id ~= block_id then return nil end
    path.leaf = node
    return path
  end
  local step = { node = node, in_before = true }
  path[#path + 1] = step
  if path_to(node.split.before, block_id, path) then return path end
  step.in_before = false
  if path_to(node.split.after, block_id, path) then return path end
  path[#path] = nil
end
local function first_block(node)
  while node.split do node = node.split.before end
  return node.block_id
end

-- Layouts, after tmux's select-layout (prefix alt+1 to alt+7). Rex has no preset layouts, and
-- pane.balance keeps the current nesting, so a layout is built from scratch: the first block
-- stays where it is, every other tiled block is moved beside one already placed (`moves`),
-- and then the borders are sized from the outermost in (`borders`). Evenly dividing a chain
-- nests it to the right (a | (b | (c | d))), so the border after block k of n gets
-- 1/(n-k+1) of what is left, which makes every block the same size.
local function chain(ids, direction, moves, borders)
  for i = 2, #ids do
    moves[#moves + 1] = { block = ids[i], anchor = ids[i - 1], direction = direction }
  end
  for k = 1, #ids - 1 do
    borders[#borders + 1] = {
      direction = direction, before = ids[k], after = ids[k + 1], ratio = 1 / (#ids - k + 1),
    }
  end
end

-- A `build(ids, moves, borders, cells)` function fills in the plan. `cells(direction)` is the
-- window's width ("horizontal") or height ("vertical") in cells, worked out from the pane's
-- own size and its share of the window, for layouts that fix a size in cells.
local function layout_action(build)
  return function(ctx)
    local view, err = rex.session.view{ session_id = ctx.session_id }
    if not view then error(err) end
    local layer = tiled_layer_of(view, ctx.block_id)
    if not layer or #layer.blocks < 2 then return end
    local ids = {}
    for i, b in ipairs(layer.blocks) do ids[i] = b.block_id end
    local function cells(direction)
      local size, serr = block_method(ctx, "size", {})
      if not size then error(serr) end
      local rect = path_to(layer.layout, ctx.block_id, {}).leaf.rect
      if direction == "horizontal" then return size.columns / rect[3] end
      return size.rows / rect[4]
    end
    local moves, borders = {}, {}
    build(ids, moves, borders, cells)
    for _, m in ipairs(moves) do
      local _, merr = rex.session.move_block{
        session_id = ctx.session_id,
        block_id = m.block,
        anchor_block_id = m.anchor,
        direction = m.direction,
        side = m.side,
      }
      if merr then error(merr) end
    end
    for _, b in ipairs(borders) do
      local _, rerr = rex.session.resize_pane{
        session_id = ctx.session_id,
        direction = b.direction,
        before_block_id = b.before,
        after_block_id = b.after,
        ratio = b.ratio,
      }
      if rerr then error(rerr) end
    end
  end
end

local function even_layout(direction)
  return layout_action(function(ids, moves, borders) chain(ids, direction, moves, borders) end)
end

-- One main pane (the first) and the rest in a row or a column beside it, at tmux's default
-- main-pane size of 80 columns or 24 rows. `border` is the direction of the border between
-- the main pane and the rest ("horizontal" puts the main pane on the left, "vertical" on top),
-- and `mirrored` puts it on the right or at the bottom instead.
local main_cells = { horizontal = 80, vertical = 24 }
local function main_layout(border, mirrored)
  local rest_direction = border == "horizontal" and "vertical" or "horizontal"
  return layout_action(function(ids, moves, borders, cells)
    local main, first = ids[1], ids[2]
    moves[1] = { block = first, anchor = main, direction = border, side = mirrored and "before" or "after" }
    local share = math.min(math.max(main_cells[border] / cells(border), 0.1), 0.9)
    if mirrored then
      borders[1] = { direction = border, before = first, after = main, ratio = 1 - share }
    else
      borders[1] = { direction = border, before = main, after = first, ratio = share }
    end
    chain({ table.unpack(ids, 2) }, rest_direction, moves, borders)
  end)
end

-- A grid with as many rows as columns, or one more row, as tmux's tiled layout: the first
-- block of each row is chained below the one before, and the rest of a row beside its first.
-- The row borders come after every border between rows, which are outer to them.
local tiled = layout_action(function(ids, moves, borders)
  local rows, columns = 1, 1
  while rows * columns < #ids do
    rows = rows + 1
    if rows * columns < #ids then columns = columns + 1 end
  end
  local rows_of_ids = {}
  local heads = {}
  for r = 1, rows do
    rows_of_ids[r] = { table.unpack(ids, (r - 1) * columns + 1, math.min(r * columns, #ids)) }
    heads[r] = rows_of_ids[r][1]
  end
  -- heads first, so each row's other blocks have somewhere to go; borders outermost first
  chain(heads, "vertical", moves, borders)
  for _, row in ipairs(rows_of_ids) do chain(row, "horizontal", moves, borders) end
end)

for key, layout in pairs{
  ["1"] = { "even_horizontal", "Even Layout, Side by Side", even_layout("horizontal") },
  ["2"] = { "even_vertical", "Even Layout, Stacked", even_layout("vertical") },
  ["3"] = { "main_horizontal", "Main Pane on Top", main_layout("vertical", false) },
  ["4"] = { "main_vertical", "Main Pane on the Left", main_layout("horizontal", false) },
  ["5"] = { "tiled", "Tiled Layout", tiled },
  ["6"] = { "main_horizontal_mirrored", "Main Pane at the Bottom", main_layout("vertical", true) },
  ["7"] = { "main_vertical_mirrored", "Main Pane on the Right", main_layout("horizontal", true) },
} do
  rex.action{ name = layout[1], title = layout[2], run = layout[3] }
  rex.bind("ctrl+j>alt+" .. key, layout[1])
end

-- prefix ctrl+s: make the pane a few rows high, to park a status or log pane out of the way
-- (tmux's `resize-pane -y 6`). Rex can only move a border to a ratio of its split, so the
-- pane's share is scaled by wanted rows / current rows (block `size`). The border moved is
-- the nearest vertical split above the pane, so a pane in a row with others shrinks with
-- them, and a pane in no vertical split is left alone. The window's other borders cost a
-- row or so each, so the result can be a row off.
local small_rows = 6
rex.action{
  name = "pane_small",
  title = "Shrink Pane to a Few Rows",
  run = function(ctx)
    local view, err = rex.session.view{ session_id = ctx.session_id }
    if not view then error(err) end
    local layer = tiled_layer_of(view, ctx.block_id)
    if not layer then return end
    local path = path_to(layer.layout, ctx.block_id, {})
    local step
    for i = #path, 1, -1 do
      if path[i].node.split.direction == "vertical" then step = path[i]; break end
    end
    if not step then return end
    local split = step.node.split
    local size, serr = block_method(ctx, "size", {})
    if not size then error(serr) end
    local share = step.in_before and split.ratio or 1 - split.ratio -- the pane's side now
    local want = math.min(math.max(share * small_rows / size.rows, 0.02), 0.98)
    local _, rerr = rex.session.resize_pane{
      session_id = ctx.session_id,
      direction = "vertical",
      before_block_id = first_block(split.before),
      after_block_id = first_block(split.after),
      ratio = step.in_before and want or 1 - want,
    }
    if rerr then error(rerr) end
  end,
}
rex.bind("ctrl+j>ctrl+s", "pane_small")

-- copy mode: prefix space or [, or Rex's shift+cmd+c
both("space", "pane.copy_mode.enter")
rex.bind("ctrl+j>[", "pane.copy_mode.enter")
both("]", "pane.paste")

-- prefix r: type and run the last `claude ... --resume <id>` line from the pane's scrollback.
-- Claude Code prints it on exit, with `--worktree "<name>"` when the session was started in one,
-- and that flag is needed to land in the right worktree, so the line is typed verbatim rather
-- than rebuilt from the id. The match is anchored on `claude` at the start of a line, so the
-- prompt echo of the launching command (`❯ claude --worktree ...`) is not picked up. A miss is
-- logged, since Rex's Lua has no on-screen message.
local uuid = string.rep("%x", 8) .. ("%-" .. string.rep("%x", 4)):rep(3) .. "%-" .. string.rep("%x", 12)
local resume_line = "^%s*(claude%s.-%-%-resume%s+" .. uuid .. ")%s*$"
rex.action{
  name = "claude_resume",
  title = "Resume the Claude Session Printed in This Pane",
  run = function(ctx)
    local screen, err = block_method(ctx, "format", { unwrap = true, trim = true })
    if err then return rex.log("warn", "claude_resume: " .. tostring(err)) end
    local last
    for line in (screen.content or ""):gmatch("[^\n]+") do
      last = line:match(resume_line) or last
    end
    if not last then
      return rex.log("warn", "claude_resume: no 'claude --resume' line in this pane's scrollback")
    end
    local _, werr = block_method(ctx, "write", { data = last .. "\r" }) -- \r is Enter
    if werr then rex.log("warn", "claude_resume: " .. tostring(werr)) end
  end,
}
both("r", "claude_resume") -- also ctrl+j ctrl+r, like the other prefix keys

-- prefix ctrl+h (tmux-fzf-links' key) or u: fzf picker over the links in the pane, and prefix U
-- opens the newest one without the picker. The plugin is a git clone, not tracked here:
--   git clone https://github.com/daehyeok/rex-fzf-links ~/.config/rex/plugins/rex-fzf-links
-- It needs fzf on the PATH the panes' shells have. Without the clone the keys are left unbound.
local fzf_links_ok, fzf_links = pcall(require, "plugins.rex-fzf-links")
if fzf_links_ok then
  fzf_links.setup({})
  both("u", "pick_link")
  rex.bind("ctrl+j>ctrl+h", "pick_link")
  rex.bind("ctrl+j>shift+u", "open_last_link")
else
  rex.log("warn", "rex-fzf-links did not load, so prefix u is unbound: " .. tostring(fzf_links))
end

-- Copy mode uses Emacs keys, with no vi keys. The built-in key mode is named "copy";
-- bindings written under any other name land in a mode nothing ever activates. Rex's
-- config bindings stack over the client's shipped vi defaults, so those are blocked key
-- by key: a blocked key does nothing in the mode.
local cm = "copy/"
rex.unbind{ mode = "copy" }
for _, key in ipairs{
  "h", "j", "k", "l", "w", "b", "e", "shift+w", "shift+b", "shift+e", "shift+6", "shift+4",
  "shift+h", "shift+m", "shift+l", "ctrl+u", "ctrl+d", "ctrl+y", "g", "shift+g",
  "shift+[", "shift+]", "v", "shift+v", "o", "y", "shift+d", "/", "shift+/",
  "f", "shift+f", "t", "shift+t", ";", ",",
  "0", "1", "2", "3", "4", "5", "6", "7", "8", "9",
} do
  rex.unbind(cm .. key)
end
local function move(key, to) rex.bind(cm .. key, "pane.copy_mode.move", { to = to }) end
move("ctrl+f", "right")
move("ctrl+b", "left")
move("ctrl+n", "down")
move("ctrl+p", "up")
move("ctrl+a", "line_start")
move("ctrl+e", "line_end")
-- alt+f / alt+b move by word as the shell does, and punctuation splits words; with ctrl the
-- unit is a whitespace-delimited word, so a path or an option takes one press.
move("alt+f", "word_end")
move("alt+b", "word_backward")
move("ctrl+alt+f", "big_word_end")
move("ctrl+alt+b", "big_word_backward")
move("ctrl+v", "page_down")
move("alt+v", "page_up")
move("alt+shift+,", "history_top")
move("alt+shift+.", "history_bottom")
move("alt+shift+[", "paragraph_backward")
move("alt+shift+]", "paragraph_forward")
rex.bind(cm .. "ctrl+space", "pane.copy_mode.select", { mode = "char" })
rex.bind(cm .. "alt+w", "pane.copy_mode.yank")
rex.bind(cm .. "ctrl+k", "pane.copy_mode.copy_to_line_end")
rex.bind(cm .. "ctrl+s", "pane.copy_mode.search", { direction = "forward" })
rex.bind(cm .. "ctrl+r", "pane.copy_mode.search", { direction = "backward" })
rex.bind(cm .. "ctrl+g", "pane.copy_mode.exit")
rex.bind(cm .. "ctrl+w", "pane.copy_mode.yank")
rex.bind(cm .. "n", "pane.copy_mode.search_again", { direction = "same" })
rex.bind(cm .. "shift+n", "pane.copy_mode.search_again", { direction = "opposite" })

-- Keys with no Emacs spelling that copy mode still takes.
move("left", "left")
move("right", "right")
move("up", "up")
move("down", "down")
move("home", "line_start")
move("end", "line_end")
move("pageup", "page_up")
move("pagedown", "page_down")
rex.bind(cm .. "esc", "pane.copy_mode.exit")
rex.bind(cm .. "q", "pane.copy_mode.exit")
-- enter confirms the search prompt, and the same keypress then reached this keymap, where
-- the yank binding ended copy mode right after every search. Yank with ctrl+w or alt+w.
rex.unbind(cm .. "enter")

-- Hosts: no `rex.host` is declared, because the one machine that would be a host, the Mac
-- Studio (ssh aliases `studio` and `studio-ts`), cannot run a Rex server yet. Upstream
-- documents `rex server install ssh://HOST` only for Linux with systemd (it sets up systemd
-- user units and lingering), and has no macOS server beyond the Rex app, so a declaration
-- would only show a host that is always down. Declare it here once upstream supports a Mac
-- as a host:
--   rex.host{ label = "studio", endpoints = { "ssh://studio", "ssh://studio-ts" } }
-- Declarations are read on every load; `rex hosts edit` on one stores a replacement that
-- shadows it. See https://www.superlogical.com/rex/docs/reference/cli (`rex server install`).

-- Personal bindings (ccm's popup, search and next) live in rex_specific.lua, which
-- the private dotfiles link in next to this file. It is optional.
local config_home = os.getenv("XDG_CONFIG_HOME") or (home .. "/.config")
local specific = config_home .. "/rex/rex_specific.lua"
local f = io.open(specific, "r")
if f then
  f:close()
  dofile(specific)
end
