-- sessions: prefix s cycles the sidebar, so with two it flips between them; prefix w (or
-- cmd+k) opens the picker. The quick terminal is a session of its own, but it has its own
-- toggle key and nothing to switch back to, so the cycle steps over it. The built-in
-- session.next cannot skip one, hence this action: it walks session.list (sidebar order)
-- from the current session and selects the next one that is not the quick terminal. The
-- picker still lists it. From inside the quick terminal the walk starts at its place in the
-- list, so the key leaves it for the session after it.
-- The app gives that session the fixed label "quick-terminal" when the quick terminal
-- shortcut first opens it (the string is in the app itself), and the match is on that label,
-- so renaming the session would make the cycle include it again.
local lib = require("lib")
local quick_terminal = "quick-terminal"
lib.action("session_next", "Next Session, Skipping the Quick Terminal", function(ctx)
  local res, err = rex.call("session.list", {})
  if not res then error(err) end
  local sessions = res.sessions or {}
  local current
  for i, s in ipairs(sessions) do
    if s.session_id == ctx.session_id then current = i end
  end
  if not current then return end
  for step = 1, #sessions - 1 do
    local s = sessions[(current - 1 + step) % #sessions + 1]
    if s.label ~= quick_terminal then
      rex.client.queue("session.select", { session_id = s.session_id })
      return
    end
  end
end)
-- Plain s only: prefix ctrl+s is pane_small, as in tmux.
rex.bind("ctrl+j>s", "session_next")
rex.bind("ctrl+j>w", "session.switch")
