-- Application bindings
local terminal = "uwsm-app -- xdg-terminal-exec"
local browser = "uwsm-app -- /usr/bin/ardia"
local file_manager = "uwsm-app -- nautilus --new-window"
local editor = "uwsm-app -- code"
local music = "uwsm-app -- spotify"
local music_tui = "uwsm-app -- xdg-terminal-exec cliamp"
local activity = "uwsm-app -- xdg-terminal-exec btop"
local docker = "uwsm-app -- xdg-terminal-exec lazydocker"
local obsidian = "uwsm-app -- obsidian"
local typora = "uwsm-app -- typora --enable-wayland-ime"
local bitwarden = "uwsm-app -- bitwarden-desktop"
local chatgpt = "uwsm-app -- zen-browser --new-window https://chatgpt.com"
local grok = "uwsm-app -- zen-browser --new-window https://grok.com"
local claude = "/home/vegi/.local/bin/ardia call littleArdia.open -p url=https://claude.com || uwsm-app -- /usr/bin/ardia https://claude.com"
local gmail = "uwsm-app -- zen-browser --new-window https://gmail.com"
local whatsapp = "uwsm-app -- zen-browser --new-window https://web.whatsapp.com/"

hl.bind("SUPER + ALT + RETURN", hl.dsp.exec_cmd("uwsm-app -- xdg-terminal-exec tmux new"), { desc = "Tmux" })
hl.bind("SUPER + RETURN", hl.dsp.exec_cmd(terminal), { desc = "Terminal" })
hl.on("workspace.created", function(ws)
    if ws and ws.name == "special:terminal" and ws.is_empty then
        hl.exec_cmd("kitty --class kitty-dropdown")
    end
end)
hl.bind("SUPER + GRAVE", hl.dsp.workspace.toggle_special("terminal"), { desc = "Dropdown terminal" })
hl.bind("SUPER + SHIFT + RETURN", hl.dsp.exec_cmd(browser), { desc = "Browser" })
hl.bind("SUPER + E", hl.dsp.exec_cmd(file_manager), { desc = "File manager" })
hl.bind("SUPER + ALT + SHIFT + F", hl.dsp.exec_cmd(file_manager), { desc = "File manager (new)" })
hl.bind("SUPER + SHIFT + B", hl.dsp.exec_cmd(browser), { desc = "Browser" })
hl.bind("SUPER + SHIFT + ALT + B", hl.dsp.exec_cmd(browser .. " --incognito"), { desc = "Browser (private)" })
hl.bind("SUPER + SHIFT + M", hl.dsp.exec_cmd(music), { desc = "Music" })
hl.bind("SUPER + SHIFT + ALT + M", hl.dsp.exec_cmd(music_tui), { desc = "Music TUI" })
hl.bind("SUPER + SHIFT + N", hl.dsp.exec_cmd(editor), { desc = "Editor" })
hl.bind("SUPER + SHIFT + T", hl.dsp.exec_cmd(activity), { desc = "Activity" })
hl.bind("SUPER + SHIFT + D", hl.dsp.exec_cmd(docker), { desc = "Docker" })
hl.bind("SUPER + SHIFT + O", hl.dsp.exec_cmd(obsidian), { desc = "Obsidian" })
hl.bind("SUPER + SHIFT + W", hl.dsp.exec_cmd(typora), { desc = "Typora" })
hl.bind("SUPER + SHIFT + SLASH", hl.dsp.exec_cmd(bitwarden), { desc = "Passwords" })

-- If your web app url contains #, type it as ## to prevent hyprland treating it as a comment
hl.bind("SUPER + SHIFT + A", hl.dsp.exec_cmd(chatgpt), { desc = "ChatGPT" })
hl.bind("SUPER + SHIFT + ALT + A", hl.dsp.exec_cmd(grok), { desc = "Grok" })
hl.bind("SUPER + SHIFT + ALT + C", hl.dsp.exec_cmd(claude), { desc = "Claude" })
hl.bind("SUPER + SHIFT + E", hl.dsp.exec_cmd(gmail), { desc = "Email" })
hl.bind("SUPER + SHIFT + ALT + G", hl.dsp.exec_cmd(whatsapp), { desc = "WhatsApp" })

-- Overwrite existing bindings, like putting Omarchy Menu on Super + Space
-- hl.unbind("SUPER + SPACE")
-- hl.bind("SUPER + SPACE", hl.dsp.exec_cmd("omarchy-menu"), { desc = "Omarchy menu" })

hl.bind("SUPER + SHIFT + S", hl.dsp.exec_cmd("noctalia msg screenshot-region"), { desc = "Screenshot" })

-- Launcher providers (quick access)
hl.bind("SUPER + CTRL + EQUAL", hl.dsp.exec_cmd("noctalia msg panel-open launcher /calc"), { desc = "Calculator" })
hl.bind("SUPER + CTRL + MINUS", hl.dsp.exec_cmd("noctalia msg panel-open launcher /emo"), { desc = "Emoji picker" })
hl.bind("SUPER + CTRL + SEMICOLON", hl.dsp.exec_cmd("noctalia msg panel-open launcher /session"), { desc = "Session menu" })
hl.bind("SUPER + CTRL + APOSTROPHE", hl.dsp.exec_cmd("noctalia msg panel-open launcher /wall"), { desc = "Wallpaper picker" })
hl.bind("SUPER + CTRL + BACKSLASH", hl.dsp.exec_cmd("noctalia msg panel-open launcher /win"), { desc = "Window switcher" })

-- Quick control center access
hl.bind("SUPER + CTRL + S", hl.dsp.exec_cmd("noctalia msg panel-open control-center"), { desc = "Control center" })
hl.bind("SUPER + CTRL + PERIOD", hl.dsp.exec_cmd("noctalia msg panel-open control-center network"), { desc = "Network settings" })
hl.bind("SUPER + CTRL + SLASH", hl.dsp.exec_cmd("noctalia msg panel-open control-center bluetooth"), { desc = "Bluetooth settings" })
