-- Rex config. Stays close to Rex's defaults; only tmux habits are added.

-- tmux prefix: ctrl+j
rex.bind("ctrl+j>ctrl+j", "pane.send_key", { key = "ctrl+j" })
rex.bind("ctrl+j>shift+r", "client.config.reload")

-- tabs (tmux windows)
rex.bind("ctrl+j>c", "client.tab.new")
rex.bind("ctrl+j>ctrl+c", "client.tab.new")
rex.bind("ctrl+j>ctrl+n", "client.tab.next")
rex.bind("ctrl+j>ctrl+p", "client.tab.previous")
rex.bind("ctrl+j>l", "client.tab.recent")
rex.bind("ctrl+j>ctrl+l", "client.tab.recent")

-- panes
rex.bind("ctrl+j>f", "pane.focus_next")
rex.bind("ctrl+j>b", "pane.focus_previous")
rex.bind("ctrl+j>ctrl+f", "pane.focus_next")
rex.bind("ctrl+j>ctrl+b", "pane.focus_previous")
rex.bind("ctrl+j>shift+l", "pane.focus_recent.in_tab")
rex.bind("ctrl+j>\\", "pane.split", { direction = "right" })
rex.bind("ctrl+j>-", "pane.split", { direction = "down" })
rex.bind("ctrl+j>shift+-", "pane.split", { direction = "down" })
rex.bind("ctrl+j>ctrl+z", "pane.zoom")
rex.bind("ctrl+j>shift+'", "pane.move_to_new_tab")
rex.bind("ctrl+shift+left", "pane.resize", { amount = 4, direction = "left" })
rex.bind("ctrl+shift+right", "pane.resize", { amount = 4, direction = "right" })
rex.bind("ctrl+shift+up", "pane.resize", { amount = 4, direction = "up" })
rex.bind("ctrl+shift+down", "pane.resize", { amount = 4, direction = "down" })

-- ctrl+shift+N moves the focused pane into tab N (like tmux join-pane -t :N).
rex.action{
  name = "move_pane_to_tab",
  title = "Move Pane to Tab N",
  args = { index = "integer" },
  run = function(ctx, args)
    local view, err = rex.session.view{ session_id = ctx.session_id }
    if not view then error(err) end
    local target = view.windows[args.index]
    if not target then
      rex.client.queue("pane.move_to_new_tab", {})
      return
    end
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
    if not anchor then error("tab " .. args.index .. " has no pane to join") end
    local _, merr = rex.session.move_block{
      session_id = ctx.session_id,
      block_id = ctx.block_id,
      anchor_block_id = anchor,
    }
    if merr then error(merr) end
  end,
}
for i = 1, 9 do
  rex.bind("ctrl+shift+" .. i, "move_pane_to_tab", { index = i })
end

-- copy mode: ctrl+j space (as in tmux) or Rex's shift+cmd+c
rex.bind("ctrl+j>space", "pane.copy_mode.enter")
rex.bind("ctrl+j>ctrl+space", "pane.copy_mode.enter")

-- Copy mode follows tmux's emacs mode table (tmux.conf sets no mode-keys), with no vi
-- keys. Rex ships vi defaults (hjkl, v/y, w/b/e, g/G, counts, f/t, /), so the mode is
-- cleared first and everything it keeps is bound below.
rex.unbind{ mode = "copy_mode" }
local cm = "copy_mode/"
local function move(key, to) rex.bind(cm .. key, "pane.copy_mode.move", { to = to }) end
move("ctrl+f", "right")
move("ctrl+b", "left")
move("ctrl+n", "down")
move("ctrl+p", "up")
move("ctrl+a", "line_start")
move("ctrl+e", "line_end")
move("alt+f", "word_forward")
move("alt+b", "word_backward")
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
rex.bind(cm .. "n", "pane.copy_mode.search_again", { direction = "forward" })
rex.bind(cm .. "shift+n", "pane.copy_mode.search_again", { direction = "backward" })
move("ctrl+up", "scroll_up")
move("ctrl+down", "scroll_down")

-- Keys with no emacs spelling that tmux keeps in its emacs table.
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
rex.bind(cm .. "enter", "pane.copy_mode.yank")

-- Personal bindings (ccm's popup, search and next) live in rex_specific.lua, which
-- the private dotfiles link in next to this file. It is optional.
local config_home = os.getenv("XDG_CONFIG_HOME") or ((os.getenv("HOME") or "") .. "/.config")
local specific = config_home .. "/rex/rex_specific.lua"
local f = io.open(specific, "r")
if f then
  f:close()
  dofile(specific)
end
