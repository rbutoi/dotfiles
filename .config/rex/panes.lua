-- panes: focus, split, close, zoom, a floating toggle, and resize mode.
local lib = require("lib")
local both, view_of = lib.both, lib.view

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
lib.action("float_toggle", "Toggle Floating Terminal", function(ctx)
  local view = view_of(ctx)
  rex.client.queue(has_floating(view) and "pane.minimize_floating" or "pane.new_floating")
end)
rex.bind("ctrl+j>m", "float_toggle")
rex.bind("ctrl+j>shift+'", "pane.move_to_new_tab")

-- Pane resize mode: ctrl+j e, then hjkl or the arrows for 4% a press, shift+hjkl for 15%.
-- hjkl are Vim's: all four directions sit on the home row with no modifier. The arrows are
-- there for ease, since they need no learning. The mode is exclusive, so the keys don't
-- reach the shell while it's on; Escape or ctrl+g leaves it.
rex.mode("resize", { exclusive = true })
rex.bind("ctrl+j>e", "client.mode.enter", { name = "resize" })
for key, direction in pairs{ h = "left", j = "down", k = "up", l = "right" } do
  rex.bind("resize/" .. key, "pane.resize", { direction = direction, amount = 4 })
  rex.bind("resize/shift+" .. key, "pane.resize", { direction = direction, amount = 15 })
end
for key, direction in pairs{ left = "left", down = "down", up = "up", right = "right" } do
  rex.bind("resize/" .. key, "pane.resize", { direction = direction, amount = 4 })
end
rex.bind("resize/=", "pane.balance")
rex.bind("resize/ctrl+g", "client.mode.exit")
-- cmd+d (Split Right by default) reaches the program instead; see docs/KEYS.md.
rex.unbind("cmd+d")
