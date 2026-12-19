-- Prefix ctrl+t, shared by tmux, Herdr and WezTerm. Pass it through on a double press.
rex.bind("ctrl+t>ctrl+t", "pane.send_key", { key = "ctrl+t" })

-- tmux (~/.tmux.conf)
rex.bind("ctrl+t>shift+\\", "pane.split", { direction = "right" })
rex.bind("ctrl+t>-", "pane.split", { direction = "down" })
rex.bind("ctrl+t>h", "pane.focus", { direction = "left" })
rex.bind("ctrl+t>j", "pane.focus", { direction = "down" })
rex.bind("ctrl+t>k", "pane.focus", { direction = "up" })
rex.bind("ctrl+t>l", "pane.focus", { direction = "right" })
rex.bind("ctrl+t>shift+h", "pane.resize", { amount = 5, direction = "left" })
rex.bind("ctrl+t>shift+j", "pane.resize", { amount = 5, direction = "down" })
rex.bind("ctrl+t>shift+k", "pane.resize", { amount = 5, direction = "up" })
rex.bind("ctrl+t>shift+l", "pane.resize", { amount = 5, direction = "right" })

-- tmux bind -r: Rex has no repeat timer, so the repeatable keys also live in mode "repeat".
rex.mode("repeat", { exclusive = true })
rex.bind("ctrl+t>r", "client.mode.enter", { name = "repeat" })
rex.bind("repeat/enter", "client.mode.exit")
rex.bind("repeat/escape", "client.mode.exit")
rex.bind("repeat/shift+h", "pane.resize", { amount = 5, direction = "left" })
rex.bind("repeat/shift+j", "pane.resize", { amount = 5, direction = "down" })
rex.bind("repeat/shift+k", "pane.resize", { amount = 5, direction = "up" })
rex.bind("repeat/shift+l", "pane.resize", { amount = 5, direction = "right" })

-- Ghostty (~/.config/ghostty/config)
rex.bind("cmd+0", "client.font.reset")

-- WezTerm (~/.config/wezterm/wezterm.lua)
rex.bind("ctrl+t>c", "client.tab.new")

local config_dir = debug.getinfo(1, "S").source:match("^@?(.*/)") or "./"
dofile(config_dir .. "ghq.lua")
rex.bind("cmd+n", "open_ghq_repository")

dofile(config_dir .. "jj.lua")
rex.bind("ctrl+cmd+n", "new_jj_workspace")
