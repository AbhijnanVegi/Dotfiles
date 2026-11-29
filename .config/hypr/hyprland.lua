-- Hyprland Lua configuration
-- Learn how to configure Hyprland: https://wiki.hyprland.org/Configuring/

-- Source local config files
local home = os.getenv("HOME")
dofile(home .. "/.config/hypr/autostart.lua")
dofile(home .. "/.config/hypr/bindings/media.lua")
dofile(home .. "/.config/hypr/bindings/clipboard.lua")
dofile(home .. "/.config/hypr/bindings/tiling.lua")
dofile(home .. "/.config/hypr/bindings/utilities.lua")
dofile(home .. "/.config/hypr/bindings.lua")
dofile(home .. "/.config/hypr/envs.lua")
dofile(home .. "/.config/hypr/input.lua")
dofile(home .. "/.config/hypr/looknfeel.lua")
dofile(home .. "/.config/hypr/windows.lua")

-- Monitor configuration
dofile(home .. "/.config/hypr/monitors.lua")

-- Auto window & workspace session restore
dofile(home .. "/.config/hypr/session.lua")

-- Theme colors (optional - create your own or use a static one)
-- dofile(home .. "/.config/hypr/theme.lua")

-- Add any other personal Hyprland configuration below
-- hl.window_rule({ match = { class = "qemu" }, workspace = "5" })


-- For Noctalia Color templates
require("noctalia").apply_theme()

-- >>> HYPRLAND VISUAL EDITOR (HVE) <<<
pcall(function() dofile(os.getenv("HOME") .. "/.cache/noctalia/HVE/overlay.lua") end)
-- <<< HYPRLAND VISUAL EDITOR (HVE) <<<
