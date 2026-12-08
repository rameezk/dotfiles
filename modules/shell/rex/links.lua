local terminal = "com.superlogical.terminal"

local url_pattern = "https?://[%w%-%._~:/%?#%[%]@!%$&'%(%)%*%+,;=%%]+"

local function fail(message)
  error(message, 0)
end

local function count(s, ch)
  local _, n = s:gsub("%" .. ch, "")
  return n
end

local function clean(url)
  while true do
    local last = url:sub(-1)
    if last:match("[%.,;:!%?'\"]") then
      url = url:sub(1, -2)
    elseif last == ")" and count(url, "(") < count(url, ")") then
      url = url:sub(1, -2)
    elseif last == "]" and count(url, "[") < count(url, "]") then
      url = url:sub(1, -2)
    else
      return url
    end
  end
end

local function screen_text(ctx)
  if ctx.block_id == nil then
    fail("No pane is focused")
  end
  local r, err = rex.call(terminal .. ".format", {
    session_id = ctx.session_id,
    block_id = ctx.block_id,
    trim = true,
    unwrap = true,
  })
  if r == nil then
    fail(err or "Could not read the pane")
  end
  return r.content or ""
end

local function urls(text)
  local found = {}
  for url in text:gmatch(url_pattern) do
    found[#found + 1] = clean(url)
  end
  local seen, out = {}, {}
  for i = #found, 1, -1 do
    local url = found[i]
    if not seen[url] and url:match("^https?://[^/]") then
      seen[url] = true
      out[#out + 1] = url
    end
  end
  return out
end

local function host(url)
  return url:match("^https?://([^/%?#]+)") or url
end

local function open(url)
  rex.client.queue("client.url.open", { url = url })
end

local function copy(url)
  local r, err = rex.exec({ "pbcopy" }, { stdin = url })
  if r == nil or not r.ok then
    fail(err or "Could not copy the link")
  end
end

local function pick(options)
  local choice, why, detail = rex.ui.pick(options)
  if choice == nil then
    if why == "failed" or why == "unsupported" then
      fail(detail or why)
    end
    return nil
  end
  return type(choice) == "table" and (choice.id or choice.text) or choice
end

rex.action{
  name = "links_open",
  title = "Links…",
  category = "Terminal",
  keywords = "url link open copy browser hint",
  run = function(ctx)
    local list = urls(screen_text(ctx))
    if #list == 0 then
      fail("No links in this pane")
    end
    local items = {}
    for _, url in ipairs(list) do
      items[#items + 1] = { id = url, title = url, subtitle = host(url), icon = "link" }
    end
    local url = pick{
      title = "Links in this pane",
      placeholder = "Filter links",
      items = items,
    }
    if url == nil then
      return
    end
    local action = pick{
      title = url,
      items = {
        { id = "open", title = "Open", subtitle = "In the browser" },
        { id = "copy", title = "Copy", subtitle = "To the clipboard" },
      },
    }
    if action == "open" then
      open(url)
    elseif action == "copy" then
      copy(url)
    end
  end,
}
