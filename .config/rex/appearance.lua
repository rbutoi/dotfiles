-- text size: cmd+= / cmd+- step the size every pane starts from, so the whole terminal
-- zooms at once. It writes the default in Settings, so cmd+0 puts that default back from
-- display-font.toml, which is where the size is set. cmd+alt with the same keys steps only
-- the focused pane through Rex's own font actions. A loop over the panes cannot do the whole
-- terminal: those actions ignore the pane they are aimed at and always act on the focused one.
local lib = require("lib")
local size_setting = "client.setting.terminal.typography.size"
local big_step = 4

-- Zoom keys run through custom actions so holding one repeats. The built-in setting action
-- has no repeats flag, and the built-in font actions repeat at the OS key-repeat rate, which
-- is too fast for text size. repeats=true asks the app to call the action again while held;
-- os.clock spaces those repeats, while a quick new tap still takes effect at once. The action
-- queues the client action instead of calling the app, which would stall the key press (see
-- AGENTS.md): rex.client.queue is performed after the action returns.
local held_gap = 0.1 -- calls closer than this are one held key, not separate taps
local seconds_per_point = 0.08 -- a bigger step repeats less often, so zoom speed stays even
local function zoom(name, title, points, queue)
  local last_call, last_step = -math.huge, -math.huge
  local interval = seconds_per_point * points
  rex.action{
    name = name,
    title = title,
    repeats = true,
    run = function()
      local now = os.clock()
      local held = now - last_call < held_gap
      last_call = now
      if held and now - last_step < interval then return end
      last_step = now
      queue()
    end,
  }
end

local function whole_terminal(args)
  return function() rex.client.queue(size_setting, args) end
end
zoom("text_size_increase", "Increase Text Size", 1, whole_terminal{ increase = 1 })
zoom("text_size_decrease", "Decrease Text Size", 1, whole_terminal{ decrease = 1 })
zoom("text_size_increase_big", "Increase Text Size by 4", big_step, whole_terminal{ increase = big_step })
zoom("text_size_decrease_big", "Decrease Text Size by 4", big_step, whole_terminal{ decrease = big_step })
rex.bind("cmd+=", "text_size_increase")
rex.bind("cmd+-", "text_size_decrease")
rex.bind("cmd+shift+=", "text_size_increase_big") -- also the "+" spelling of cmd+=
rex.bind("cmd+shift+-", "text_size_decrease_big")

local function focused_pane(action, times)
  return function()
    for _ = 1, times do rex.client.queue(action) end
  end
end
zoom("pane_text_size_increase", "Increase Pane Text Size", 1,
  focused_pane("client.font.increase", 1))
zoom("pane_text_size_decrease", "Decrease Pane Text Size", 1,
  focused_pane("client.font.decrease", 1))
zoom("pane_text_size_increase_big", "Increase Pane Text Size by 4", big_step,
  focused_pane("client.font.increase", big_step))
zoom("pane_text_size_decrease_big", "Decrease Pane Text Size by 4", big_step,
  focused_pane("client.font.decrease", big_step))
rex.bind("cmd+alt+=", "pane_text_size_increase")
rex.bind("cmd+alt+-", "pane_text_size_decrease")
rex.bind("cmd+alt+shift+=", "pane_text_size_increase_big")
rex.bind("cmd+alt+shift+-", "pane_text_size_decrease_big")
rex.bind("cmd+alt+0", "client.font.reset")

-- cmd+0 sets the size natively, from display-font.toml's one size for every display. The
-- setting's own reset goes to the app default of 12, and a process or a call back into the app
-- per press stalls typing (see AGENTS.md), so this repeats that file's number. It must match
-- it when the size changes.
rex.bind("cmd+0", size_setting, { value = 14 })

-- display-font sets the default size per display (display-font.toml), since Rex has no
-- display information of its own. Both displays want one size today, so this is the line to
-- turn off if the helper earns nothing; `enabled = false` also stops the loop it is running.
require("display-font").setup{ enabled = false }

-- The app's Settings (interface style, tabs, themes) live in settings.toml; this applies them
-- from the command palette. Not bound to a key: it is for a new machine or after the app's
-- preferences were reset.
lib.action("apply_settings", "Apply Settings from settings.toml", function()
  local res, err = rex.exec(lib.uv_script("rex-settings", "apply"))
  if err then error(err) end
  if res.code ~= 0 then rex.log("warn", "apply_settings: " .. (res.stdout or "") .. (res.stderr or "failed")) end
end)
