-- copy mode: prefix space or [, or Rex's shift+cmd+c; prefix ] pastes.
local lib = require("lib")
local both = lib.both

both("space", "pane.copy_mode.enter")
rex.bind("ctrl+j>[", "pane.copy_mode.enter")
both("]", "pane.paste")

-- Copy mode uses Emacs keys, with no vi keys. The built-in key mode is named "copy";
-- bindings written under any other name land in a mode nothing ever activates. Rex's
-- config bindings stack over the client's shipped vi defaults, so those are blocked key
-- by key: a blocked key does nothing in the mode.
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

-- alt+f / alt+b move by word as the shell does, and punctuation splits words; with ctrl the
-- unit is a whitespace-delimited word, so a path or an option takes one press. The last two
-- rows have no Emacs spelling.
for key, to in pairs{
  ["ctrl+f"] = "right", ["ctrl+b"] = "left", ["ctrl+n"] = "down", ["ctrl+p"] = "up",
  ["ctrl+a"] = "line_start", ["ctrl+e"] = "line_end",
  ["alt+f"] = "word_end", ["alt+b"] = "word_backward",
  ["ctrl+alt+f"] = "big_word_end", ["ctrl+alt+b"] = "big_word_backward",
  ["ctrl+v"] = "page_down", ["alt+v"] = "page_up",
  ["alt+shift+,"] = "history_top", ["alt+shift+."] = "history_bottom",
  ["alt+shift+["] = "paragraph_backward", ["alt+shift+]"] = "paragraph_forward",
  ["left"] = "left", ["right"] = "right", ["up"] = "up", ["down"] = "down",
  ["home"] = "line_start", ["end"] = "line_end",
  ["pageup"] = "page_up", ["pagedown"] = "page_down",
} do
  rex.bind(cm .. key, "pane.copy_mode.move", { to = to })
end

for _, key in ipairs{ "ctrl+g", "esc", "q" } do rex.bind(cm .. key, "pane.copy_mode.exit") end
rex.bind(cm .. "ctrl+space", "pane.copy_mode.select", { mode = "char" })
rex.bind(cm .. "ctrl+w", "pane.copy_mode.yank")
rex.bind(cm .. "alt+w", "pane.copy_mode.yank")
rex.bind(cm .. "ctrl+k", "pane.copy_mode.copy_to_line_end")
rex.bind(cm .. "ctrl+s", "pane.copy_mode.search", { direction = "forward" })
rex.bind(cm .. "ctrl+r", "pane.copy_mode.search", { direction = "backward" })
rex.bind(cm .. "n", "pane.copy_mode.search_again", { direction = "same" })
rex.bind(cm .. "shift+n", "pane.copy_mode.search_again", { direction = "opposite" })
-- enter confirms the search prompt, and the same keypress then reached this keymap, where
-- the yank binding ended copy mode right after every search. Yank with ctrl+w or alt+w.
rex.unbind(cm .. "enter")
