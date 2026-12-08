-- Rex config. Stays close to Rex's defaults; only tmux habits are added.

-- tmux prefix: ctrl+j
rex.bind("ctrl+j>ctrl+j", "pane.send_key", { key = "ctrl+j" })
rex.bind("ctrl+j>shift+r", "client.config.reload")

-- tabs (tmux windows)
rex.bind("ctrl+j>c", "client.tab.new")
rex.bind("ctrl+j>ctrl+c", "client.tab.new")
rex.bind("ctrl+j>ctrl+n", "client.tab.next")
rex.bind("ctrl+j>ctrl+p", "client.tab.previous")
-- tmux last-window. Rex 1.0 has no tab-only "recent" action; navigate.back returns to the
-- previous pane in any tab, and repeating it keeps going back.
rex.bind("ctrl+j>l", "client.navigate.back")
rex.bind("ctrl+j>ctrl+l", "client.navigate.back")
-- tmux asks "kill-window? (y/n)" first; this closes at once instead. Rex 1.0 can reopen
-- the closed tab with session.undo_close (shift+cmd+t), but only when the server running
-- the session is a 1.0 one: a server left over from before the update does not offer it.
rex.bind("ctrl+j>k", "client.tab.close")

-- sessions. One key moves to the next session in the sidebar, so with two sessions it
-- goes straight to the other one. cmd+k (Change Session…) still opens the picker.
rex.bind("cmd+j", "session.next")

-- tmux prefix s. cmd+k lists every session and starts on the one you are in, so Return
-- changes nothing. This picker leaves the current session out, so Return takes the first
-- other one, and with a single other session there is nothing to pick: it goes there.
rex.action{
  name  = "switch_session",
  title = "Switch to Other Session",
  run   = function(ctx, args)
    local res, err = rex.call("session.list")
    if res == nil then error(err, 0) end
    local items = {}
    for _, s in ipairs(res.sessions) do
      if s.session_id ~= ctx.session_id then
        items[#items + 1] = { id = s.session_id, title = s.label or s.session_id, icon = "terminal" }
      end
    end
    if #items == 0 then return end
    local target = items[1].id
    if #items > 1 then
      target = rex.ui.pick{ title = "Switch session", items = items }
      if target == nil then return end
    end
    -- queue, not rex.client.perform: perform is not callable from an action in Rex
    -- 1.0.1-preview ("attempt to call a non-function object"). queue runs the client's own
    -- action once this one returns.
    rex.client.queue("session.select", { session_id = target })
  end,
}
rex.bind("ctrl+j>s", "switch_session")
rex.bind("ctrl+j>ctrl+s", "switch_session")

-- panes
rex.bind("ctrl+j>f", "pane.focus_next")
rex.bind("ctrl+j>b", "pane.focus_previous")
rex.bind("ctrl+j>ctrl+f", "pane.focus_next")
rex.bind("ctrl+j>ctrl+b", "pane.focus_previous")
rex.bind("ctrl+j>\\", "pane.split", { direction = "right" })
rex.bind("ctrl+j>-", "pane.split", { direction = "down" })
rex.bind("ctrl+j>shift+-", "pane.split", { direction = "down" })
rex.bind("ctrl+j>z", "pane.zoom")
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

-- tmux's even-horizontal / even-vertical layouts (prefix alt-1 / alt-2). Rex has no
-- preset layouts, and pane.balance keeps the current nesting, so every tiled block is
-- first chained beside its predecessor into a single row or column. The chain nests to
-- the right (a | (b | (c | d))), so the border after block k of n gets 1/(n-k+1) of
-- what is left, which makes every block the same size.
local function even_layout(direction)
  return function(ctx)
    local view, err = rex.session.view{ session_id = ctx.session_id }
    if not view then error(err) end
    local ids
    for _, win in ipairs(view.windows) do
      for _, layer in ipairs(win.layers) do
        if layer.kind == "tiled" then
          local found, list = false, {}
          for _, b in ipairs(layer.blocks) do
            list[#list + 1] = b.block_id
            if b.block_id == ctx.block_id then found = true end
          end
          if found then ids = list end
        end
      end
    end
    if not ids then return end
    for i = 2, #ids do
      local _, merr = rex.session.move_block{
        session_id = ctx.session_id,
        block_id = ids[i],
        anchor_block_id = ids[i - 1],
        direction = direction,
      }
      if merr then error(merr) end
    end
    for k = 1, #ids - 1 do
      local _, rerr = rex.session.resize_pane{
        session_id = ctx.session_id,
        direction = direction,
        before_block_id = ids[k],
        after_block_id = ids[k + 1],
        ratio = 1 / (#ids - k + 1),
      }
      if rerr then error(rerr) end
    end
  end
end
rex.action{ name = "even_horizontal", title = "Even Layout, Side by Side", run = even_layout("horizontal") }
rex.action{ name = "even_vertical", title = "Even Layout, Stacked", run = even_layout("vertical") }
rex.bind("ctrl+j>alt+1", "even_horizontal")
rex.bind("ctrl+j>alt+2", "even_vertical")

-- copy mode: ctrl+j space (as in tmux) or Rex's shift+cmd+c
rex.bind("ctrl+j>space", "pane.copy_mode.enter")
rex.bind("ctrl+j>ctrl+space", "pane.copy_mode.enter")
rex.bind("ctrl+j>]", "pane.paste")
rex.bind("ctrl+j>ctrl+]", "pane.paste")

-- Copy mode follows tmux's emacs mode table (tmux.conf sets no mode-keys), with no vi
-- keys. The built-in key mode is named "copy"; bindings written under any other name
-- (an earlier "copy_mode/" was one) land in a mode nothing ever activates. Rex's config
-- bindings stack over the client's shipped vi defaults, so those are blocked key by key:
-- a blocked key does nothing in the mode.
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
rex.bind(cm .. "n", "pane.copy_mode.search_again", { direction = "same" })
rex.bind(cm .. "shift+n", "pane.copy_mode.search_again", { direction = "opposite" })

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
-- enter confirms the search prompt, and the same keypress then reached this keymap, where
-- the yank binding ended copy mode right after every search. Yank with ctrl+w or alt+w.
rex.unbind(cm .. "enter")

-- Hosts: other Rex servers, reached with `rex -S LABEL ...`. A declaration here is read
-- on every load, so the list follows the repo instead of whatever `rex hosts add` stored.
-- (`rex hosts edit` on a declared host stores a replacement that shadows the declaration.)
-- Endpoints are tried in order; ssh://studio and ssh://studio-ts are the aliases in
-- ~/.ssh/config: the LAN name first, then the tailnet name, which ssh reaches through
-- the userspace tailscaled's SOCKS proxy when one is running. The Studio needs a Rex
-- server of its own (`rex server install ssh://studio`).
rex.host{
  label = "studio",
  endpoints = { "ssh://studio", "ssh://studio-ts" },
}

-- Personal bindings (ccm's popup, search and next) live in rex_specific.lua, which
-- the private dotfiles link in next to this file. It is optional.
local config_home = os.getenv("XDG_CONFIG_HOME") or ((os.getenv("HOME") or "") .. "/.config")
local specific = config_home .. "/rex/rex_specific.lua"
local f = io.open(specific, "r")
if f then
  f:close()
  dofile(specific)
end
