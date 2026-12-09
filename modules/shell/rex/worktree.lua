local terminal = "com.superlogical.terminal"
local shell = "com.superlogical.terminal.shell"

local function fail(message)
  error(message, 0)
end

local function git(cwd, ...)
  local r, err = rex.exec({ "git", ... }, { cwd = cwd, timeout = 30 })
  if r == nil then
    fail(err)
  end
  return r
end

local function git_ok(cwd, ...)
  local r = git(cwd, ...)
  if not r.ok then
    local message = (r.stderr ~= "" and r.stderr or r.stdout):gsub("%s+$", "")
    fail(message ~= "" and message or ("git " .. select(1, ...) .. " failed"))
  end
  return (r.stdout:gsub("%s+$", ""))
end

local function base(path)
  return path:match("([^/]+)/*$") or path
end

local function inside(path, folder)
  return path == folder or path:sub(1, #folder + 1) == folder .. "/"
end

local function url_path(url)
  local path = url:match("^file://[^/]*(/.*)$") or url
  return (path:gsub("%%(%x%x)", function(hex)
    return string.char(tonumber(hex, 16))
  end))
end

local function term_call(session_id, block_id, method)
  return rex.call(terminal .. "." .. method, { session_id = session_id, block_id = block_id })
end

local function block_pwd(session_id, block_id)
  local r = term_call(session_id, block_id, "pwd")
  if r == nil or r.pwd == nil or r.pwd == "" then
    return nil
  end
  return url_path(r.pwd)
end

local function focused_dir(ctx)
  if ctx.block_id == nil then
    fail("No pane is focused")
  end
  local dir = block_pwd(ctx.session_id, ctx.block_id)
  if dir == nil then
    fail("The focused pane has no folder")
  end
  return dir
end

local function parse_worktrees(text)
  local list, current = {}, nil
  for line in (text .. "\n"):gmatch("([^\n]*)\n") do
    local path = line:match("^worktree (.+)$")
    if path then
      current = { path = path }
      list[#list + 1] = current
    elseif current and line:match("^branch ") then
      current.branch = line:match("^branch refs/heads/(.+)$") or line:match("^branch (.+)$")
    elseif current and line == "detached" then
      current.detached = true
    elseif current and line == "bare" then
      current.bare = true
    end
  end
  local out = {}
  for _, w in ipairs(list) do
    if not w.bare then
      out[#out + 1] = w
    end
  end
  return out
end

local function repo(ctx)
  local dir = focused_dir(ctx)
  local top = git(dir, "rev-parse", "--show-toplevel")
  if not top.ok then
    fail("The focused pane is not in a git repository")
  end
  local common = git_ok(dir, "rev-parse", "--path-format=absolute", "--git-common-dir")
  local worktrees = parse_worktrees(git_ok(dir, "worktree", "list", "--porcelain"))
  return {
    session_id = ctx.session_id,
    current = top.stdout:gsub("%s+$", ""),
    root = common:gsub("/%.git/?$", ""),
    common = common,
    worktrees = worktrees,
  }
end

local function owner(path, worktrees)
  local best
  for _, w in ipairs(worktrees) do
    if inside(path, w.path) and (best == nil or #w.path > #best.path) then
      best = w
    end
  end
  return best
end

local function session_terminals(r)
  local out = {}
  local blocks = rex.session.list_blocks{ session_id = r.session_id }
  for _, b in ipairs(blocks and blocks.blocks or {}) do
    if b.creator_name == terminal then
      local dir = block_pwd(r.session_id, b.block_id)
      if dir then
        out[#out + 1] = { block_id = b.block_id, dir = dir }
      end
    end
  end
  return out
end

local function in_worktree(t, path, r)
  local w = owner(t.dir, r.worktrees)
  return w ~= nil and w.path == path
end

local function agent_working(path, r)
  for _, t in ipairs(session_terminals(r)) do
    if in_worktree(t, path, r) then
      local status = term_call(r.session_id, t.block_id, "program_status")
      for _, record in ipairs(status and status.records or {}) do
        if record.state == "working" then
          return true
        end
      end
    end
  end
  return false
end

local function dirty(path)
  return git_ok(path, "status", "--porcelain") ~= ""
end

local function session_label(path, r)
  if path == r.root then
    return base(r.root)
  end
  for _, w in ipairs(r.worktrees) do
    if w.path == path and w.branch then
      return base(r.root) .. "/" .. w.branch
    end
  end
  return base(r.root) .. "/" .. base(path)
end

local function find_session(path, r)
  for _, t in ipairs(session_terminals(r)) do
    if in_worktree(t, path, r) then
      return r.session_id
    end
  end
  local label = session_label(path, r)
  local sessions = rex.call("session.list", {})
  for _, s in ipairs(sessions and sessions.sessions or {}) do
    if s.label == label then
      return s.session_id
    end
  end
  return nil, label
end

local function open_worktree(path, r)
  local session_id, label = find_session(path, r)
  if session_id == nil then
    local created, err = rex.call("session.create", {
      label = label,
      initial_windows = {
        { layout = rex.layout.block{ flavor = shell, options = { cwd = path } } },
      },
    })
    if created == nil then
      fail(err)
    end
    session_id = created.session_id
  end
  rex.client.queue("session.select", { session_id = session_id })
end

local function default_branch(r)
  local head = git(r.root, "symbolic-ref", "--short", "refs/remotes/origin/HEAD")
  if head.ok then
    local name = head.stdout:gsub("%s+$", ""):gsub("^origin/", "")
    if git(r.root, "show-ref", "--verify", "--quiet", "refs/heads/" .. name).ok then
      return name
    end
    return head.stdout:gsub("%s+$", "")
  end
  for _, name in ipairs({ "main", "master" }) do
    if git(r.root, "show-ref", "--verify", "--quiet", "refs/heads/" .. name).ok then
      return name
    end
  end
  return "HEAD"
end

local function exclude_worktree_dir(r)
  local file = r.common .. "/info/exclude"
  local f = io.open(file, "r")
  local text = f and f:read("*a") or ""
  if f then
    f:close()
  end
  for line in (text .. "\n"):gmatch("([^\n]*)\n") do
    if line == ".worktree/" then
      return
    end
  end
  rex.exec({ "mkdir", "-p", r.common .. "/info" })
  f = io.open(file, "a")
  if f == nil then
    fail("Could not write " .. file)
  end
  if text ~= "" and text:sub(-1) ~= "\n" then
    f:write("\n")
  end
  f:write(".worktree/\n")
  f:close()
end

local function new_worktree(branch, r)
  branch = branch:gsub("^%s+", ""):gsub("%s+$", "")
  if branch == "" then
    fail("A branch name is needed")
  end
  for _, w in ipairs(r.worktrees) do
    if w.branch == branch then
      open_worktree(w.path, r)
      return
    end
  end
  git_ok(r.root, "check-ref-format", "--branch", branch)
  local path = r.root .. "/.worktree/" .. branch
  exclude_worktree_dir(r)
  if git(r.root, "show-ref", "--verify", "--quiet", "refs/heads/" .. branch).ok then
    git_ok(r.root, "worktree", "add", path, branch)
  else
    git_ok(r.root, "worktree", "add", "-b", branch, path, default_branch(r))
  end
  r.worktrees[#r.worktrees + 1] = { path = path, branch = branch }
  open_worktree(path, r)
end

local function local_branches(r)
  local out = {}
  local text = git_ok(r.current, "for-each-ref", "--sort=-committerdate", "--format=%(refname:short)", "refs/heads")
  for name in (text .. "\n"):gmatch("([^\n]*)\n") do
    if name ~= "" then
      out[#out + 1] = name
    end
  end
  return out
end

local function free_branches(r)
  local taken = {}
  for _, w in ipairs(r.worktrees) do
    if w.branch then
      taken[w.branch] = true
    end
  end
  local out = {}
  for _, name in ipairs(local_branches(r)) do
    if not taken[name] then
      out[#out + 1] = name
    end
  end
  return out
end

local function hunk(ctx, cwd, args)
  local command = { "hunk" }
  for _, a in ipairs(args) do
    command[#command + 1] = a
  end
  local _, err = rex.session.new_split{
    anchor_id = ctx.block_id,
    direction = "horizontal",
    side = "after",
    focus = true,
    layout = rex.layout.block{ flavor = shell, options = { cwd = cwd, command = command } },
  }
  if err ~= nil then
    fail(err)
  end
  rex.client.queue("pane.zoom", {})
end

local function switch_branch(branch, r)
  if dirty(r.current) then
    fail("This worktree has uncommitted changes. Make a new worktree for " .. branch .. " instead.")
  end
  if agent_working(r.current, r) then
    fail("An agent is working in this worktree. Make a new worktree for " .. branch .. " instead.")
  end
  git_ok(r.current, "switch", branch)
end

local function diff_branch(ctx, branch, r)
  local mb = git(r.current, "merge-base", "HEAD", branch)
  if not mb.ok then
    fail("No common history with " .. branch)
  end
  hunk(ctx, r.current, { "diff", (mb.stdout:gsub("%s+$", "")), branch })
end

local function pick(options)
  local choice, why, detail = rex.ui.pick(options)
  if choice == nil then
    if why == "failed" or why == "unsupported" then
      fail(detail or why)
    end
    return nil
  end
  return choice
end

rex.action{
  name = "worktree_new",
  title = "New Worktree…",
  category = "Git",
  keywords = "git worktree branch new create session",
  run = function(ctx)
    local r = repo(ctx)
    local choice = pick{
      title = "Branch for the new worktree",
      placeholder = "Type a new branch name, or pick one",
      confirm = "Create worktree",
      allow_other = true,
      items = free_branches(r),
    }
    if choice == nil then
      return
    end
    new_worktree(type(choice) == "table" and choice.text or choice, r)
  end,
}

rex.action{
  name = "worktree_branches",
  title = "Branches & Worktrees…",
  category = "Git",
  keywords = "git worktree branch switch diff session",
  run = function(ctx)
    local r = repo(ctx)
    local items = {}
    for _, w in ipairs(r.worktrees) do
      items[#items + 1] = {
        id = "worktree:" .. w.path,
        title = w.branch or (w.detached and "(detached)" or base(w.path)),
        subtitle = w.path,
        icon = "folder",
        detail = w.path == r.current and "current worktree" or "worktree",
      }
    end
    for _, name in ipairs(free_branches(r)) do
      items[#items + 1] = { id = "branch:" .. name, title = name, icon = "branch", detail = "branch" }
    end

    local choice = pick{ title = "Branches & worktrees", items = items }
    if choice == nil then
      return
    end

    local kind, value = choice:match("^(%a+):(.+)$")
    if kind == "worktree" then
      local action = pick{
        title = base(value),
        items = {
          { id = "open", title = "Open", subtitle = "Go to its session, or start one" },
          { id = "diff", title = "Diff", subtitle = "Uncommitted changes, in hunk" },
        },
      }
      if action == "open" then
        open_worktree(value, r)
      elseif action == "diff" then
        hunk(ctx, value, { "diff", "--watch" })
      end
    elseif kind == "branch" then
      local action = pick{
        title = value,
        items = {
          { id = "switch", title = "Switch here", subtitle = "git switch in " .. base(r.current) },
          { id = "new", title = "New worktree", subtitle = "Check it out in .worktree/" .. value },
          { id = "diff", title = "Diff vs current", subtitle = "Changes since the merge base, in hunk" },
        },
      }
      if action == "switch" then
        switch_branch(value, r)
      elseif action == "new" then
        new_worktree(value, r)
      elseif action == "diff" then
        diff_branch(ctx, value, r)
      end
    end
  end,
}

rex.action{
  name = "hunk_diff",
  title = "Diff in Hunk",
  category = "Git",
  keywords = "git diff hunk changes review",
  run = function(ctx)
    local r = repo(ctx)
    local path = r.current
    if #r.worktrees > 1 then
      local items = {}
      local function add(w)
        items[#items + 1] = {
          id = w.path,
          title = w.branch or (w.detached and "(detached)" or base(w.path)),
          subtitle = w.path,
          icon = "folder",
          detail = w.path == r.current and "current worktree" or (dirty(w.path) and "uncommitted changes" or "clean"),
        }
      end
      for _, w in ipairs(r.worktrees) do
        if w.path == r.current then
          add(w)
        end
      end
      for _, w in ipairs(r.worktrees) do
        if w.path ~= r.current then
          add(w)
        end
      end
      path = pick{ title = "Diff which worktree?", placeholder = "Filter worktrees", items = items }
      if path == nil then
        return
      end
      if type(path) == "table" then
        path = path.id
      end
    end
    hunk(ctx, path, { "diff", "--watch" })
  end,
}
