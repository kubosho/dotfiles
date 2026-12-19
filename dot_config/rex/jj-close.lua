local args = rex.args
assert(rex.wait("window_closed", { window_id = args.window }))

-- Resolve the workspace again: it may have been renamed or removed while the tab was open.
local function jj(...)
  local result = assert(rex.exec({ "zsh", "-c", 'exec jj --color never "$@"', "jj", ... },
    { cwd = args.path, timeout = 120 }))
  assert(result.ok, result.stderr)
  return result.stdout
end

if jj("workspace", "list", "-T", "if(self.current_workspace(), name)") ~= args.name then return end
-- Ignored files such as .env are not included in Jujutsu's snapshot.
local clean = jj("log", "-r", "@", "--no-graph", "-T", 'if(empty, "yes")') == "yes"
local extra = rex.exec({ "git", "ls-files", "--others", "--directory", "--exclude=/.jj/" },
  { cwd = args.path })
if not clean or not extra or not extra.ok or extra.stdout ~= "" then
  local answer = rex.exec({ "osascript", "-e", [[
    on run argv
      display dialog ("変更があります。workspace を削除しますか？" & return & item 1 of argv) buttons {"残す", "削除"} default button "残す" cancel button "残す" with icon caution
    end run
  ]], args.path }, { timeout = 600 })
  if not answer or not answer.ok then return end
end
jj("workspace", "remove", args.name)
