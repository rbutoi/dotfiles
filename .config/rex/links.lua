-- links: pick a link from the focused pane's scrollback in Rex's native picker.
-- The pane is read as HTML so OSC 8 hyperlinks keep their target while the
-- list shows the visible text; plain URLs and existing absolute paths are
-- found in the text too.
local lib = require("lib")

local TERMINAL = "com.superlogical.terminal"
local TAIL_BYTES = 900 * 1024
local MAX_ITEMS = 200

local function terminal_call(ctx, method, extra)
  local args = { block_id = ctx.block_id, session_id = ctx.session_id }
  for k, v in pairs(extra or {}) do args[k] = v end
  local r, err = rex.block.call(TERMINAL, method, args)
  if r ~= nil then return r, err end
  if tostring(err):find("not attached", 1, true) then
    pcall(rex.session.attach, { session_id = ctx.session_id })
    r, err = rex.block.call(TERMINAL, method, args)
    if r ~= nil then return r, err end
  end
  if not ctx.server then return r, err end
  local srv = rex.server(ctx.server)
  r, err = srv.block.call(TERMINAL, method, args)
  if r ~= nil then return r, err end
  pcall(srv.session.attach, { session_id = ctx.session_id })
  return srv.block.call(TERMINAL, method, args)
end

-- Returns the newest part of the pane's HTML, dropping a line cut by the
-- byte limit so the parser starts at a whole line.
local function read_tail(ctx)
  local function call(method, args) return terminal_call(ctx, method, args) end
  local r, err = call("format", {
    format = "html", trim = true, unwrap = true, max_bytes = 4096,
  })
  if not r then return nil, err end
  local content = r.content or ""
  if not r.id or r.eof then
    if #content <= TAIL_BYTES then return content end
    content = content:sub(-TAIL_BYTES - 1)
    return content:gsub("^[^\n]*\n", "")
  end
  local partial = r.total ~= nil and r.total > TAIL_BYTES
  local offset = partial and (r.total - TAIL_BYTES - 1) or #content
  local b, berr = call("blob_read", { id = r.id, offset = offset, max_bytes = 983040 })
  if not b then return nil, berr end
  local text = partial and (b.data or "") or (content .. (b.data or ""))
  if partial then text = text:gsub("^[^\n]*\n", "") end
  return text
end

local NAMED = { amp = "&", lt = "<", gt = ">", quot = '"', apos = "'", nbsp = "\194\160" }

local function utf8_char(cp)
  if cp < 0x80 then return string.char(cp) end
  if cp < 0x800 then return string.char(0xC0 + math.floor(cp / 0x40), 0x80 + cp % 0x40) end
  if cp < 0x10000 then
    return string.char(0xE0 + math.floor(cp / 0x1000), 0x80 + math.floor(cp / 0x40) % 0x40, 0x80 + cp % 0x40)
  end
  if cp <= 0x10FFFF then
    return string.char(0xF0 + math.floor(cp / 0x40000), 0x80 + math.floor(cp / 0x1000) % 0x40,
      0x80 + math.floor(cp / 0x40) % 0x40, 0x80 + cp % 0x40)
  end
end

local function unescape(s)
  return (s:gsub("&(#?[xX]?[%w]+);", function(body)
    local named = NAMED[body]
    if named then return named end
    if body:sub(1, 1) == "#" then
      local rest = body:sub(2)
      local cp = (rest:sub(1, 1):lower() == "x") and tonumber(rest:sub(2), 16) or tonumber(rest, 10)
      if cp and cp >= 0 then
        local ch = utf8_char(cp)
        if ch then return ch end
      end
    end
    return "&" .. body .. ";"
  end))
end

local function parse_html(raw)
  local text, anchors, active = {}, {}, {}
  local line = 1
  local function emit(s)
    if s == "" then return end
    text[#text + 1] = s
    for _, a in ipairs(active) do a.label[#a.label + 1] = s end
    local _, count = s:gsub("\n", "")
    line = line + count
  end
  local function close_anchor(a)
    if not a or not a.href or a.href == "" then return end
    local label = table.concat(a.label):gsub("%s+", " "):gsub("^%s+", ""):gsub("%s+$", "")
    if label ~= "" then anchors[#anchors + 1] = { label = label, href = a.href, line = a.line } end
  end
  local i, n = 1, #raw
  while i <= n do
    local lt = raw:find("<", i, true)
    if not lt then
      emit(unescape(raw:sub(i)))
      break
    end
    if lt > i then emit(unescape(raw:sub(i, lt - 1))) end
    local gt = raw:find(">", lt + 1, true)
    if not gt then
      emit(unescape(raw:sub(lt)))
      break
    end
    local tag = raw:sub(lt + 1, gt - 1)
    local lower = tag:lower()
    if lower:match("^%s*a%s*$") or lower:match("^%s*a[%s/]") then
      local href = tag:match('[hH][rR][eE][fF]%s*=%s*"([^"]*)"')
        or tag:match("[hH][rR][eE][fF]%s*=%s*'([^']*)'")
      active[#active + 1] = { href = href and unescape(href), label = {}, line = line }
    elseif lower:match("^%s*/%s*a%s*$") then
      close_anchor(table.remove(active))
    elseif lower:match("^%s*br%s*/?%s*$") then
      emit("\n")
    end
    i = gt + 1
  end
  for _, a in ipairs(active) do close_anchor(a) end
  return table.concat(text), anchors
end

local function percent_decode(s)
  return (s:gsub("%%(%x%x)", function(h) return string.char(tonumber(h, 16)) end))
end

local function existing_file(path)
  local f = io.open(path, "r")
  if f then
    f:close()
    return path
  end
end

local function classify_file(path)
  path = path:gsub(":%d+:%d+$", ""):gsub(":%d+$", "")
  return existing_file(path)
end

local function classify_href(href)
  local path = href:match("^[fF][iI][lL][eE]://[^/]*(/.*)$")
  if path then
    local file = classify_file(percent_decode(path))
    if file then return file, "file" end
    return nil
  end
  if href:match("^%a[%w+.-]*:") then return href, "url" end
end

local function trim_punct(tok)
  return (tok:gsub("^[%(%[{<'\"`]+", ""):gsub("[%.,;:!%?%)%]}>'\"`]+$", ""))
end

local function find_links(ctx)
  local raw, err = read_tail(ctx)
  if not raw then return nil, err end
  local plain, anchors = parse_html(raw)
  local candidates, seq = {}, 0

  for _, a in ipairs(anchors) do
    local target, kind = classify_href(a.href)
    if target then
      seq = seq + 1
      candidates[#candidates + 1] = { label = a.label, target = target, kind = kind, line = a.line, seq = seq }
    end
  end

  local lines = {}
  for line in (plain .. "\n"):gmatch("(.-)\r?\n") do lines[#lines + 1] = line end
  for i, line in ipairs(lines) do
    for tok in line:gmatch("%S+") do
      local s = tok:find("https?://")
      if s then
        local url = trim_punct(tok:sub(s))
        if #url > #"https://" then
          seq = seq + 1
          candidates[#candidates + 1] = { label = url, target = url, kind = "url", line = i, seq = seq }
        end
      else
        local t = trim_punct(tok)
        local path = t:match("^file://[^/]*(/.*)$")
        if path then path = percent_decode(path) end
        if not path and t:sub(1, 1) == "/" and t:sub(2, 2) ~= "/" and #t > 1 then path = t end
        if path then
          local file = classify_file(path)
          if file then
            seq = seq + 1
            candidates[#candidates + 1] = { label = file, target = file, kind = "file", line = i, seq = seq }
          end
        end
      end
    end
  end

  table.sort(candidates, function(a, b)
    if a.line ~= b.line then return a.line > b.line end
    return a.seq > b.seq
  end)
  local items, seen = {}, {}
  for _, item in ipairs(candidates) do
    if not seen[item.target] then
      seen[item.target] = true
      items[#items + 1] = item
      if #items >= MAX_ITEMS then break end
    end
  end
  return items
end

local function open_target(target)
  local r, err = rex.exec({ "open", target }, { timeout = 30 })
  if not r then return rex.log("warn", "links: " .. tostring(err)) end
  if not r.ok then
    local msg = (r.stderr or ""):gsub("^%d+%-%d+%-%d+ %d+:%d+:%d+ [%w%._%-]+: ", ""):gsub("%s+$", "")
    rex.log("warn", "links: open exited " .. tostring(r.code) .. (msg ~= "" and (": " .. msg) or ""))
  end
end

local function pick_link(ctx)
  local items, err = find_links(ctx)
  if not items then return rex.log("warn", "links: " .. tostring(err)) end
  if #items == 0 then return end
  local choices = {}
  for i, item in ipairs(items) do
    choices[i] = {
      id = tostring(i),
      title = item.label,
      subtitle = item.target ~= item.label and item.target or nil,
      icon = item.kind == "file" and "document" or "link",
    }
  end
  local id = rex.ui.pick{ title = "Links", placeholder = "Filter links", items = choices }
  local item = id and items[tonumber(id)]
  if item then open_target(item.target) end
end

local function open_last_link(ctx)
  local items, err = find_links(ctx)
  if not items then return rex.log("warn", "links: " .. tostring(err)) end
  if #items == 0 then return end
  open_target(items[1].target)
end

lib.action("pick_link", "Pick a Link in Pane", pick_link)
lib.action("open_last_link", "Open Newest Link in Pane", open_last_link)
lib.both("u", "pick_link")
rex.bind("ctrl+j>ctrl+h", "pick_link")
rex.bind("ctrl+j>shift+u", "open_last_link")

return { _find_links = find_links }
