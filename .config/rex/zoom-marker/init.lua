-- zoom-marker: a "[Z]" in the tab of a zoomed pane, like tmux. See README.md.
-- require("zoom-marker").setup{ enabled = true }  -- enabled = false stops it and frees the key

local M = {}

local home = os.getenv("HOME") or ""
local watcher = home .. "/.config/rex/zoom-marker/watcher.lua"
-- The server's own PATH has no rex on it, so the watcher runs the app's copy by path.
local app_rex = home .. "/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex"

function M.setup(opts)
  -- Stop the previous watcher: a reload leaves one running the current code, disabling leaves none.
  -- The command line is matched whole, so nothing else is touched.
  rex.exec({ "/usr/bin/pkill", "-f", "do --all " .. watcher })
  if opts and opts.enabled == false then return end
  -- Zooms on the server, where the watcher can see it; the app's own zoom key is not heard there.
  rex.action{
    name = "zoom_pane_server",
    title = "Zoom Pane (Server)",
    run = function(ctx)
      -- One pane has nothing to zoom to, unless it is already zoomed (the other panes closed) and
      -- needs the toggle to get out. Panes are counted across the layers, floating ones included.
      local view, verr = rex.session.view{ session_id = ctx.session_id }
      if verr then error(verr) end
      for _, window in ipairs(view.windows) do
        if window.window_id == view.active_window_id then
          local panes = 0
          for _, layer in ipairs(window.layers) do panes = panes + #(layer.blocks or {}) end
          if panes < 2 and not (window.zoomed_block_id or window.tiled_zoomed_block_id) then return end
        end
      end
      local _, err = rex.session.zoom_block{ session_id = ctx.session_id }
      if err then error(err) end
    end,
  }
  rex.bind("cmd+shift+enter", "zoom_pane_server")
  -- Detached, or Rex stops it when the load ends; it exits when the server's event stream does.
  rex.exec.start({ app_rex, "--autostart=false", "do", "--all", watcher }, { detach = true })
end

return M
