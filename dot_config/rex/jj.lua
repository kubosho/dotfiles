local dir = debug.getinfo(1, "S").source:match("^@?(.*/)") or "./"

local function jj(cwd, ...)
  local result, err = rex.exec({ "zsh", "-c", 'exec jj --color never "$@"', "jj", ... },
    { cwd = cwd, timeout = 120 })
  if not result or not result.ok then error(err or result.stderr) end
  return (result.stdout:gsub("\n$", ""))
end

rex.action {
  name = "new_jj_workspace",
  title = "Jujutsu: New workspace…",
  run = function(ctx)
    local process = assert(rex.block.call("com.superlogical.terminal", "process", {}))
    local cwd = assert(process.foreground and process.foreground.cwd, "No terminal directory")
    local root = jj(cwd, "workspace", "root")
    local revset = "@ | @- | trunk() | bookmarks()"
    local revisions = jj(root, "log", "--no-graph", "-r", revset, "-T", [[
      commit_id ++ " " ++ separate(" ",
        if(current_working_copy, "@"),
        if(self.contained_in("@-"), "@-"),
        change_id.short(7), bookmarks,
        if(description, description.first_line(), "(no description)")) ++ "\n"
    ]])
    local items = {}
    for id, title in revisions:gmatch("(%x+) ([^\n]+)") do
      table.insert(items, { id = id, title = title, subtitle = id:sub(1, 7) })
    end
    local revision = rex.ui.pick {
      title = "New Jujutsu workspace",
      placeholder = "Search revisions, bookmarks or summaries",
      items = items,
    }
    if not revision then return end

    local uuid = assert(rex.exec({ "uuidgen" }))
    assert(uuid.ok, uuid.stderr)
    local name = "rex-" .. revision:sub(1, 8) .. "-" .. uuid.stdout:sub(1, 8):lower()
    local path = root:match("(.+)/") .. "/" .. name
    jj(root, "workspace", "add", "--name", name, "-r", revision, path)
    local window = assert(rex.session.new_window {
      layout = rex.layout.block {
        flavor = "com.superlogical.terminal.shell",
        options = { cwd = path },
      },
    })

    -- Only rex do scripts receive window_closed. Keep watching after the action returns.
    -- rex is not on PATH when a keyboard shortcut runs this action.
    -- This directory is the REX_BIN_DIR value that Rex sets in its terminals.
    assert(rex.exec.start({
      "zsh", "-c",
      'exec "$HOME/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex" do "$@"',
      "rex", dir .. "jj-close.lua",
      "-s", ctx.session_id, "-b", window.block_ids[1],
      "window=" .. window.window_id, "path=" .. path, "name=" .. name,
    }, { detach = true }))
  end,
}
