-- layouts (prefix alt+1 to alt+7), and prefix ctrl+s to shrink a pane to a few rows.
local lib = require("lib")
local block_method, view_of = lib.block_method, lib.view
local tiled_layer_of, path_to, first_block = lib.tiled_layer_of, lib.path_to, lib.first_block

-- Layouts, after tmux's select-layout (prefix alt+1 to alt+7). Rex has no preset layouts, and
-- pane.balance keeps the current nesting, so a layout is built from scratch: the first block
-- stays where it is, every other tiled block is moved beside one already placed (`moves`),
-- and then the borders are sized from the outermost in (`borders`). Evenly dividing a chain
-- nests it to the right (a | (b | (c | d))), so the border after block k of n gets
-- 1/(n-k+1) of what is left, which makes every block the same size.
local function chain(ids, direction, moves, borders)
  for i = 2, #ids do
    moves[#moves + 1] = { block = ids[i], anchor = ids[i - 1], direction = direction }
  end
  for k = 1, #ids - 1 do
    borders[#borders + 1] = {
      direction = direction, before = ids[k], after = ids[k + 1], ratio = 1 / (#ids - k + 1),
    }
  end
end

-- A `build(ids, moves, borders, cells)` function fills in the plan. `cells(direction)` is the
-- window's width ("horizontal") or height ("vertical") in cells, worked out from the pane's
-- own size and its share of the window, for layouts that fix a size in cells.
local function layout_action(build)
  return function(ctx)
    local view = view_of(ctx)
    local layer = tiled_layer_of(view, ctx.block_id)
    if not layer or #layer.blocks < 2 then return end
    local ids = {}
    for i, b in ipairs(layer.blocks) do ids[i] = b.block_id end
    local function cells(direction)
      local size, serr = block_method(ctx, "size", {})
      if not size then error(serr) end
      local rect = path_to(layer.layout, ctx.block_id, {}).leaf.rect
      if direction == "horizontal" then return size.columns / rect[3] end
      return size.rows / rect[4]
    end
    local moves, borders = {}, {}
    build(ids, moves, borders, cells)
    for _, m in ipairs(moves) do
      local _, merr = rex.session.move_block{
        session_id = ctx.session_id,
        block_id = m.block,
        anchor_block_id = m.anchor,
        direction = m.direction,
        side = m.side,
      }
      if merr then error(merr) end
    end
    for _, b in ipairs(borders) do
      local _, rerr = rex.session.resize_pane{
        session_id = ctx.session_id,
        direction = b.direction,
        before_block_id = b.before,
        after_block_id = b.after,
        ratio = b.ratio,
      }
      if rerr then error(rerr) end
    end
  end
end

local function even_layout(direction)
  return layout_action(function(ids, moves, borders) chain(ids, direction, moves, borders) end)
end

-- One main pane (the first) and the rest in a row or a column beside it, at tmux's default
-- main-pane size of 80 columns or 24 rows. `border` is the direction of the border between
-- the main pane and the rest ("horizontal" puts the main pane on the left, "vertical" on top),
-- and `mirrored` puts it on the right or at the bottom instead.
local main_cells = { horizontal = 80, vertical = 24 }
local function main_layout(border, mirrored)
  local rest_direction = border == "horizontal" and "vertical" or "horizontal"
  return layout_action(function(ids, moves, borders, cells)
    local main, first = ids[1], ids[2]
    moves[1] = { block = first, anchor = main, direction = border, side = mirrored and "before" or "after" }
    local share = math.min(math.max(main_cells[border] / cells(border), 0.1), 0.9)
    if mirrored then
      borders[1] = { direction = border, before = first, after = main, ratio = 1 - share }
    else
      borders[1] = { direction = border, before = main, after = first, ratio = share }
    end
    chain({ table.unpack(ids, 2) }, rest_direction, moves, borders)
  end)
end

-- A grid with as many rows as columns, or one more row, as tmux's tiled layout: the first
-- block of each row is chained below the one before, and the rest of a row beside its first.
-- The row borders come after every border between rows, which are outer to them.
local tiled = layout_action(function(ids, moves, borders)
  local rows, columns = 1, 1
  while rows * columns < #ids do
    rows = rows + 1
    if rows * columns < #ids then columns = columns + 1 end
  end
  local rows_of_ids = {}
  local heads = {}
  for r = 1, rows do
    rows_of_ids[r] = { table.unpack(ids, (r - 1) * columns + 1, math.min(r * columns, #ids)) }
    heads[r] = rows_of_ids[r][1]
  end
  -- heads first, so each row's other blocks have somewhere to go; borders outermost first
  chain(heads, "vertical", moves, borders)
  for _, row in ipairs(rows_of_ids) do chain(row, "horizontal", moves, borders) end
end)

for key, layout in pairs{
  ["1"] = { "even_horizontal", "Even Layout, Side by Side", even_layout("horizontal") },
  ["2"] = { "even_vertical", "Even Layout, Stacked", even_layout("vertical") },
  ["3"] = { "main_horizontal", "Main Pane on Top", main_layout("vertical", false) },
  ["4"] = { "main_vertical", "Main Pane on the Left", main_layout("horizontal", false) },
  ["5"] = { "tiled", "Tiled Layout", tiled },
  ["6"] = { "main_horizontal_mirrored", "Main Pane at the Bottom", main_layout("vertical", true) },
  ["7"] = { "main_vertical_mirrored", "Main Pane on the Right", main_layout("horizontal", true) },
} do
  lib.action(layout[1], layout[2], layout[3])
  rex.bind("ctrl+j>alt+" .. key, layout[1])
end

-- prefix ctrl+s: make the pane a few rows high, to park a status or log pane out of the way
-- (tmux's `resize-pane -y 6`). Rex can only move a border to a ratio of its split, so the
-- pane's share is scaled by wanted rows / current rows (block `size`). The border moved is
-- the nearest vertical split above the pane, so a pane in a row with others shrinks with
-- them, and a pane in no vertical split is left alone. The window's other borders cost a
-- row or so each, so the result can be a row off.
local small_rows = 6
lib.action("pane_small", "Shrink Pane to a Few Rows", function(ctx)
  local view = view_of(ctx)
  local layer = tiled_layer_of(view, ctx.block_id)
  if not layer then return end
  local path = path_to(layer.layout, ctx.block_id, {})
  local step
  for i = #path, 1, -1 do
    if path[i].node.split.direction == "vertical" then step = path[i]; break end
  end
  if not step then return end
  local split = step.node.split
  local size, serr = block_method(ctx, "size", {})
  if not size then error(serr) end
  local share = step.in_before and split.ratio or 1 - split.ratio -- the pane's side now
  local want = math.min(math.max(share * small_rows / size.rows, 0.02), 0.98)
  local _, rerr = rex.session.resize_pane{
    session_id = ctx.session_id,
    direction = "vertical",
    before_block_id = first_block(split.before),
    after_block_id = first_block(split.after),
    ratio = step.in_before and want or 1 - want,
  }
  if rerr then error(rerr) end
end)
rex.bind("ctrl+j>ctrl+s", "pane_small")
