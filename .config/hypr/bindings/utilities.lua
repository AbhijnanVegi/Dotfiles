-- Menus
hl.bind("SUPER + SPACE", hl.dsp.exec_cmd("noctalia msg panel-open launcher"), { desc = "App launcher" })
hl.bind("SUPER + CTRL + E", hl.dsp.exec_cmd("noctalia msg panel-open launcher /emo"), { desc = "Emoji picker" })
hl.bind("SUPER + CTRL + C", hl.dsp.exec_cmd("noctalia msg screenshot-region"), { desc = "Region screenshot" })
hl.bind("SUPER + SHIFT + code:201", hl.dsp.exec_cmd("noctalia msg panel-open launcher"), { desc = "App launcher" })
hl.bind("SUPER + ESCAPE", hl.dsp.exec_cmd("noctalia msg panel-open session"), { desc = "Session menu" })
hl.bind("XF86PowerOff", hl.dsp.exec_cmd("noctalia msg panel-open session"), { desc = "Session menu" })
hl.bind("XF86Calculator", hl.dsp.exec_cmd("gnome-calculator"), { desc = "Calculator" })

-- Aesthetics
hl.bind("SUPER + SHIFT + SPACE", hl.dsp.exec_cmd("noctalia msg bar-toggle"), { desc = "Toggle bar" })
hl.bind("SUPER + CTRL + SPACE", hl.dsp.exec_cmd("noctalia msg settings-open"), { desc = "Theme selector" })
hl.bind("SUPER + SHIFT + CTRL + SPACE", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all colorPicker"), { desc = "Color picker" })
hl.bind("SUPER + BACKSPACE", hl.dsp.window.set_prop({ prop = "opaque", value = "toggle" }), { desc = "Toggle transparency" })
hl.bind("SUPER + SHIFT + BACKSPACE", function()
    local gaps = hl.get_config("general.gaps_in")
    local top = (type(gaps) == "table") and (gaps.top or gaps[1] or 0) or (tonumber(gaps) or 0)
    local has_gaps = top > 0
    hl.config({ general = { gaps_in = has_gaps and 0 or 5, gaps_out = has_gaps and 0 or 10 } })
end, { desc = "Toggle gaps" })
hl.bind("SUPER + CTRL + BACKSPACE", hl.dsp.exec_cmd("noctalia msg panel-open launcher /wall"), { desc = "Wallpaper picker" })

-- Notifications
hl.bind("SUPER + COMMA", hl.dsp.exec_cmd("noctalia msg notification-clear-active"), { desc = "Dismiss notification" })
hl.bind("SUPER + SHIFT + COMMA", hl.dsp.exec_cmd("noctalia msg notification-clear-active"), { desc = "Dismiss all notifications" })
hl.bind("SUPER + CTRL + COMMA", hl.dsp.exec_cmd("noctalia msg notification-dnd-toggle"), { desc = "Toggle do not disturb" })
hl.bind("SUPER + ALT + COMMA", hl.dsp.exec_cmd("noctalia msg notification-invoke-latest"), { desc = "Invoke notification" })
hl.bind("SUPER + SHIFT + ALT + COMMA", hl.dsp.exec_cmd("noctalia msg notification-show Notifications \"Notification history is in the bar\""), { desc = "Notification info" })

-- Toggles
hl.bind("SUPER + CTRL + I", function()
    hl.config({ misc = { disable_hyprland_logo = not hl.get_config("misc.disable_hyprland_logo") } })
end, { desc = "Toggle Hyprland logo" })
hl.bind("SUPER + CTRL + N", hl.dsp.exec_cmd("noctalia msg nightlight-force-toggle"), { desc = "Toggle night light" })

-- Captures
hl.bind("PRINT", hl.dsp.exec_cmd("noctalia msg screenshot-fullscreen"), { desc = "Fullscreen screenshot" })
hl.bind("ALT + PRINT", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all record"), { desc = "Screen record (region)" })
hl.bind("SUPER + PRINT", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all colorPicker"), { desc = "Color picker" })
hl.bind("SUPER + CTRL + PRINT", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all ocr"), { desc = "OCR" })

-- Reload
hl.bind("SUPER + CTRL + R", hl.dsp.exec_cmd("hyprctl reload"), { desc = "Reload config" })
hl.bind("SUPER + ALT + R", hl.dsp.exec_cmd("noctalia msg config-reload"), { desc = "Reload noctalia" })

-- Date/time & weather
hl.bind("SUPER + CTRL + ALT + T", hl.dsp.exec_cmd("notify-send -u low \"    $(date +\"%A %H:%M  ·  %d %B %Y  ·  Week %V\")\""), { desc = "Show date/time" })
hl.bind("SUPER + CTRL + ALT + W", hl.dsp.exec_cmd("noctalia msg panel-open control-center"), { desc = "Show weather (in control center)" })

-- Control panels
hl.bind("SUPER + CTRL + A", hl.dsp.exec_cmd("pavucontrol"), { desc = "Audio settings" })
hl.bind("SUPER + CTRL + B", hl.dsp.exec_cmd("xdg-terminal-exec bluetui"), { desc = "Bluetooth" })
hl.bind("SUPER + CTRL + W", hl.dsp.exec_cmd("xdg-terminal-exec nmtui"), { desc = "Network" })
hl.bind("SUPER + CTRL + T", hl.dsp.exec_cmd("xdg-terminal-exec btop"), { desc = "System monitor" })
hl.bind("SUPER + CTRL + Y", hl.dsp.exec_cmd("noctalia msg panel-open control-center system"), { desc = "System monitor (noctalia)" })

-- Zoom
hl.bind("SUPER + CTRL + Z", function()
    hl.config({ cursor = { zoom_factor = (hl.get_config("cursor.zoom_factor") or 1) + 1 } })
end, { desc = "Zoom in" })
hl.bind("SUPER + CTRL + ALT + Z", function()
    hl.config({ cursor = { zoom_factor = 1 } })
end, { desc = "Zoom reset" })

-- Lock system
hl.bind("SUPER + CTRL + L", hl.dsp.exec_cmd("loginctl lock-session"), { desc = "Lock screen" })

-- Noctalia plugins
hl.bind("SUPER + CTRL + F", hl.dsp.exec_cmd("noctalia msg panel-open launcher /fs"), { desc = "File search" })
hl.bind("SUPER + CTRL + K", hl.dsp.exec_cmd("noctalia msg panel-toggle kenn/keybind-cheatsheet:cheatsheet"), { desc = "Keybind cheatsheet" })
hl.bind("SUPER + CTRL + G", hl.dsp.exec_cmd("noctalia msg panel-toggle maddingo/hypr-layout-switcher:toggle"), { desc = "Layout switcher" })
hl.bind("SUPER + CTRL + P", hl.dsp.exec_cmd("noctalia msg panel-toggle icefish/phone-connect:details"), { desc = "Phone connect" })
hl.bind("SUPER + CTRL + U", hl.dsp.exec_cmd("noctalia msg panel-open launcher /win"), { desc = "Window switcher" })

-- Screen toolkit individual tools
hl.bind("SUPER + SHIFT + P", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all toggle"), { desc = "Screen toolkit panel" })
hl.bind("SUPER + SHIFT + C", hl.dsp.exec_cmd("noctalia msg screenshot-region"), { desc = "Region screenshot (toolkit)" })
hl.bind("SUPER + SHIFT + R", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all record"), { desc = "Screen record (toolkit)" })
hl.bind("SUPER + SHIFT + X", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all colorPicker"), { desc = "Color picker (toolkit)" })
hl.bind("SUPER + SHIFT + V", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all ocr"), { desc = "OCR (toolkit)" })
hl.bind("SUPER + SHIFT + Q", hl.dsp.exec_cmd("noctalia msg plugin alexander/screen-toolkit:service all qr"), { desc = "QR scanner (toolkit)" })
hl.bind("SUPER + SHIFT + Z", hl.dsp.exec_cmd("noctalia msg annotate"), { desc = "Annotate screen" })
