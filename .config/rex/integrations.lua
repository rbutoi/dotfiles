-- integrations: resume a Claude session from a pane, and pick links with fzf.
local lib = require("lib")
local both, block_method = lib.both, lib.block_method

-- prefix r: type and run the last `claude ... --resume <id>` line from the pane's scrollback.
-- Claude Code prints it on exit, with `--worktree "<name>"` when the session was started in one,
-- and that flag is needed to land in the right worktree, so the line is typed verbatim rather
-- than rebuilt from the id. The match is anchored on `claude` at the start of a line, so the
-- prompt echo of the launching command (`❯ claude --worktree ...`) is not picked up. A miss is
-- logged, since Rex's Lua has no on-screen message.
local uuid = string.rep("%x", 8) .. ("%-" .. string.rep("%x", 4)):rep(3) .. "%-" .. string.rep("%x", 12)
local resume_line = "^%s*(claude%s.-%-%-resume%s+" .. uuid .. ")%s*$"
lib.action("claude_resume", "Resume the Claude Session Printed in This Pane", function(ctx)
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
end)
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
