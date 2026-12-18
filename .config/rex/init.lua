-- Rex config: Rex's defaults plus the shared bindings in docs/KEYS.md.

-- prefix: ctrl+j; pressed twice it sends a literal ctrl+j
rex.bind("ctrl+j>ctrl+j", "pane.send_key", { key = "ctrl+j" })
rex.bind("ctrl+j>shift+r", "client.config.reload")

-- The sections live in modules beside this file.
require("tabs")
require("panes")
require("appearance")
require("sessions")
require("layouts")
require("copy-mode")
require("integrations")
require("links")

local lib = require("lib")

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
local config_home = os.getenv("XDG_CONFIG_HOME") or (lib.home .. "/.config")
local specific = config_home .. "/rex/rex_specific.lua"
local f = io.open(specific, "r")
if f then
  f:close()
  dofile(specific)
end
