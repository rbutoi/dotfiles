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

-- emacs/readline keys in copy mode, on top of Rex's vi keys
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

-- ccm, the Claude Code session manager: Rex wiring.
--
-- Add it to your Rex config with:
--   ccm setup rex >> ~/.config/rex/init.lua
-- then run `rex config reload`, or press your reload key.
--
-- It adds three keys. Alt+Shift has no Rex defaults, so they are free unless you bound
-- them yourself:
--   Alt+Shift+J  the popup: every session, most urgent first. Enter goes to it.
--   Alt+Shift+K  the session that waited on you longest. Press again for the next.
--   Alt+Shift+F  search every transcript, ended sessions included.
--
-- Rex has no popup like tmux's, so the picker opens in a floating layer over the pane
-- you pressed the key in. The layer closes when ccm exits. `--pane` tells ccm which
-- pane that was, so it can send you back to it.
--
-- Rex does not tell ccm which session its app shows, so ccm plays a sound for every
-- finish in a Rex pane, even one you are looking at. Rex has no tab marks or status
-- line for ccm to write to.

local ccm = {
  -- Where the README's install puts the binary.
  bin = (os.getenv 'HOME' or '') .. '/.local/bin/ccm',
}

-- The id ccm gives a Rex pane. Rex ids hold colons, so a slash joins the two.
local function pane_id(ctx)
  return 'rex:' .. ctx.session_id .. '/' .. ctx.block_id
end

-- Rex runs the command through your login shell, so ccm finds `claude` and `fzf` on
-- the PATH your shell sets up.
local function popup(args)
  return function(ctx)
    local command = { ccm.bin }
    for _, a in ipairs(args) do
      table.insert(command, a)
    end
    table.insert(command, '--pane')
    table.insert(command, pane_id(ctx))
    local _, err = rex.session.new_layer {
      session_id = ctx.session_id,
      bounds = { 0.04, 0.05, 0.92, 0.88 },
      focus = true,
      layout = {
        block = {
          flavor = 'com.superlogical.terminal.shell',
          label = 'ccm',
          options = { command = command },
        },
      },
    }
    if err then
      error(err)
    end
  end
end

rex.action {
  name = 'ccm_popup',
  title = 'ccm: sessions',
  run = popup { 'popup' },
}

rex.action {
  name = 'ccm_find',
  title = 'ccm: search transcripts',
  run = popup { 'find' },
}

rex.action {
  name = 'ccm_next',
  title = 'ccm: next session waiting on me',
  run = function(ctx)
    -- The process ends with the action, so wait for it. `ccm next` takes a moment.
    local proc, err = rex.exec.start { ccm.bin, 'next', '--pane', pane_id(ctx) }
    if err then
      error(err)
    end
    proc:wait()
  end,
}

rex.bind('alt+shift+j', 'ccm_popup')
rex.bind('alt+shift+k', 'ccm_next')
rex.bind('alt+shift+f', 'ccm_find')
