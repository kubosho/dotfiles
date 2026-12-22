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
  run = function()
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

    if dir == "shell" then
      rex.client.queue("session.new")
      return
    end

    local window = {
      layout = rex.layout.block {
        flavor = "com.superlogical.terminal.shell",
        options = { cwd = dir },
      },
    }
    if in_repository(dir) then
      assert(rex.session.new_window(window))
    else
      local session = assert(rex.call("session.create", {
        label = unused_session_label(dir:match("[^/]+$")),
        initial_windows = { window },
      }))
      rex.client.queue("session.select", { session_id = session.session_id })
    end
  end,
}
