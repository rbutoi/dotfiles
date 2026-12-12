-- Shared helpers for the Rex config modules. Each require gets its own local scope,
-- so anything more than one module uses lives here.

local M = {}

M.home = os.getenv("HOME") or ""

-- Binds a prefix key, and the same key with ctrl held, so ctrl need not be let go of
-- between the prefix and the key.
function M.both(key, action, args)
  rex.bind("ctrl+j>" .. key, action, args)
  rex.bind("ctrl+j>ctrl+" .. key, action, args)
end

-- A block's own methods (format, write, size) go through block.method with their arguments
-- under `args`; passed flat they are silently dropped.
function M.block_method(ctx, method, args)
  return rex.call("block.method", {
    session_id = ctx.session_id, block_id = ctx.block_id, method = method, args = args,
  })
end

-- The session view an action works on, erroring if the call fails.
function M.view(ctx)
  local view, err = rex.session.view{ session_id = ctx.session_id }
  if not view then error(err) end
  return view
end

-- One line per action, instead of a rex.action table of the same three keys everywhere.
function M.action(name, title, run, args)
  rex.action{ name = name, title = title, run = run, args = args }
end

-- The helpers in scripts/ are uv scripts. Rex's own environment has no uv on its PATH, so
-- they run through mise's uv shim by path.
function M.script(name)
  return M.home .. "/.config/rex/scripts/" .. name
end

function M.uv_script(name, command)
  return { M.home .. "/.local/share/mise/shims/uv", "run", "--script", M.script(name), command }
end

-- The tiled layer of the session view that holds the block.
function M.tiled_layer_of(view, block_id)
  for _, win in ipairs(view.windows) do
    for _, layer in ipairs(win.layers) do
      if layer.kind == "tiled" then
        for _, b in ipairs(layer.blocks) do
          if b.block_id == block_id then return layer end
        end
      end
    end
  end
end

-- The splits from the layout's root down to the block, each with the side the block is on,
-- and the block's own node as `leaf`.
function M.path_to(node, block_id, path)
  if not node.split then
    if node.block_id ~= block_id then return nil end
    path.leaf = node
    return path
  end
  local step = { node = node, in_before = true }
  path[#path + 1] = step
  if M.path_to(node.split.before, block_id, path) then return path end
  step.in_before = false
  if M.path_to(node.split.after, block_id, path) then return path end
  path[#path] = nil
end

function M.first_block(node)
  while node.split do node = node.split.before end
  return node.block_id
end

return M
