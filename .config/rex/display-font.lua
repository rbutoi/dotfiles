-- display-font: Rex's text size per display, as macOS names them (scripts/display-font.toml).
-- See the header of scripts/display-font for why this needs a background loop, and
-- appearance.lua for the one line that turns it on or off.
local M = {}

local lib = require("lib")
local script = lib.script("display-font")

function M.setup(opts)
  -- A load that keeps it on starts a copy that exits at the lock the running one holds, so a
  -- reload changes nothing and does not apply the size over one stepped by hand (cmd+=).
  -- Turning it off kills that copy, or it would keep setting sizes behind a config that stopped
  -- asking for them.
  if opts and opts.enabled == false then
    rex.exec({ "/usr/bin/pkill", "-f", script .. " run" })
    return
  end
  -- Detached, or Rex stops it when the load ends; it exits when the server's socket goes.
  rex.exec.start(lib.uv_script("display-font", "run"), { detach = true })
end

return M
