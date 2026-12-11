# zoom-marker

Rex has no zoom indicator in the tab bar, so this marks the tab of a zoomed pane with `[Z]`, the way
tmux flags a zoomed window with `Z`:

- a tab with its own name shows `[Z] name`;
- a tab with no name shows `[Z]` and the pane's title, and follows the title as it changes;
- unzooming, or moving focus to another pane (which also ends a zoom), takes the marker off.

## Use

In `init.lua`, then `rex config reload`:

```lua
require("zoom-marker").setup{ enabled = true }
```

`enabled = false` and a reload stops the watcher and gives the key back to Rex. `init.lua` here is the
module and `watcher.lua` is the script it starts.

## Why it needs a background process

- A zoom ends on the server when focus moves to another pane. No key press reaches the config then,
  so nothing in the config can remove the marker.
- The config cannot hear events: `rex.on` handlers work only in a script run with `rex do`. So
  `watcher.lua` runs as `rex --autostart=false do --all watcher.lua`, a process of its own that
  listens to every session and fixes labels on each layout change. `setup` starts it when the config
  loads (detached) and stops the old one first, so a reload leaves one. It ends when the server does.

## Limits

- Only the key bound here zooms on the server. Rex's own zoom shortcut (View > Pane > Restore Pane)
  and `pane.zoom` are the app's, and the server may not hear of them, so they may not show the marker.
- A zoom key in a window with one pane does nothing, since there is nothing to zoom to.
- If the watcher restarts while an unnamed tab is zoomed, the tab keeps the title it had as its name
  until you rename it.
- Errors are not logged. Run `rex --autostart=false do --all watcher.lua` in a terminal to see them.
