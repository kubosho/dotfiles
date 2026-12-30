local dir = debug.getinfo(1, "S").source:match("^@?(.*/)") or "./"
local show_window = dofile(dir .. "show-window.lua")

local function in_repository(dir)
  local process = rex.block.call("com.superlogical.terminal", "process", {})
  local cwd = process and process.foreground and process.foreground.cwd
  if not cwd then return false end

  -- Stop at the nearest Git or Jujutsu root, including nested repositories.
  local result = rex.exec({ "sh", "-c", [[
    while [ "$PWD" != / ]; do
      if [ -e .git ] || [ -d .jj ]; then
        test . -ef "$1"
        exit
      fi
      cd -P .. || exit 1
    done
    exit 1
  ]], "sh", dir }, { cwd = cwd })
  return result and result.ok
end

local function unused_session_label(base)
  local used = {}
  for _, session in ipairs(assert(rex.call("session.list", {})).sessions or {}) do
    used[session.label] = true
  end

  local label, number = base, 2
  while used[label] do
    label = base .. "-" .. number
    number = number + 1
  end
  return label
end

rex.action {
  name = "open_ghq_repository",
  title = "ghq: Open repository…",
  run = function(ctx)
    -- Load the mise shims from ~/.zshenv even when Rex starts from Finder.
    local result, err = rex.exec({ "zsh", "-c", "ghq list --full-path" })
    if not result or not result.ok then
      error("ghq list: " .. (err or result.stderr))
    end

    local items = {
      { id = "shell", title = "New shell session", subtitle = "~", icon = "terminal" },
    }
    for path in result.stdout:gmatch("[^\r\n]+") do
      local owner, repo = path:match("([^/]+)/([^/]+)$")
      table.insert(items, {
        id = path,
        title = owner .. "/" .. repo,
        subtitle = path,
        icon = "folder",
      })
    end

    local dir = rex.ui.pick {
      title = "Open repository or shell",
      placeholder = "Search by owner or repository",
      items = items,
    }
    if not dir then return end

    local is_shell = dir == "shell"
    if is_shell then dir = assert(os.getenv("HOME")) end

    local window = {
      layout = rex.layout.block {
        flavor = "com.superlogical.terminal.shell",
        options = { cwd = dir },
      },
    }
    local session_id, window_id
    if not is_shell and in_repository(dir) then
      session_id = ctx.session_id
      window_id = assert(rex.session.new_window(window)).window_id
    else
      local session = assert(rex.call("session.create", {
        label = not is_shell and unused_session_label(dir:match("[^/]+$")) or nil,
        initial_windows = { window },
      }))
      session_id = session.session_id
      window_id = session.initial_windows[1].window_id
    end
    show_window(session_id, window_id)
  end,
}
