-- text size: cmd+= / cmd+- step the size every pane starts from, so the whole terminal
-- zooms at once, one step per press (the setting action does not repeat while held). It
-- writes the default in Settings, so cmd+0 puts that default back from display-font.toml,
-- which is where the size is set. cmd+alt with the same keys uses Rex's own font
-- actions, which step only the focused pane. A loop over the panes cannot do the whole
-- terminal: those actions ignore the pane they are aimed at and always act on the focused one.
local lib = require("lib")
local size_setting = "client.setting.terminal.typography.size"
rex.bind("cmd+=", size_setting, { increase = 1 })
rex.bind("cmd+shift+=", size_setting, { increase = 1 }) -- the "+" spelling of cmd+=
rex.bind("cmd+-", size_setting, { decrease = 1 })
-- cmd+0 sets the size natively, from display-font.toml's one size for every display. The
-- setting's own reset goes to the app default of 12, and a process or a call back into the app
-- per press stalls typing (see AGENTS.md), so this repeats that file's number. It must match
-- it when the size changes.
rex.bind("cmd+0", size_setting, { value = 14 })

rex.bind("cmd+alt+=", "client.font.increase")
rex.bind("cmd+alt+-", "client.font.decrease")
rex.bind("cmd+alt+0", "client.font.reset")

-- display-font sets the default size per display (display-font.toml), since Rex has no
-- display information of its own. Both displays want one size today, so this is the line to
-- turn off if the helper earns nothing; `enabled = false` also stops the loop it is running.
require("display-font").setup{ enabled = true }

-- The app's Settings (interface style, tabs, themes) live in settings.toml; this applies them
-- from the command palette. Not bound to a key: it is for a new machine or after the app's
-- preferences were reset.
lib.action("apply_settings", "Apply Settings from settings.toml", function()
  local res, err = rex.exec(lib.uv_script("rex-settings", "apply"))
  if err then error(err) end
  if res.code ~= 0 then rex.log("warn", "apply_settings: " .. (res.stdout or "") .. (res.stderr or "failed")) end
end)
