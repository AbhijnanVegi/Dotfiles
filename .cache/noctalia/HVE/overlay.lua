-- HVE Overlay — generado automáticamente
-- Cargar desde hyprland.lua:
--   pcall(function() dofile(os.getenv("HOME") .. "/.cache/noctalia/HVE/overlay.lua") end)


-- [MODULE: ANIMATIONS]
-- HVE Overlay — generado automáticamente
-- Cargar desde hyprland.lua con: dofile(os.getenv('HOME') .. '/.cache/noctalia/HVE/overlay.lua')

-- [ANIMATION: 16_dinamico.conf]
-- ------------------------------------------------------
-- ▄▀█ █▄░█ █ █▀▄▀█ ▄▀█ ▀█▀ █ █▀█ █▄░█
-- █▀█ █░▀█ █ █░▀░█ █▀█ ░█░ █ █▄█ █░▀█
-- 
-- ------------------------------------------------------
-- Optimized by NVL: Differentiated from "Inertia".
-- Focus on the variable rhythm and "breathing" of the windows.
-- ------------------------------------------------------
hl.curve("pulse", { type = "bezier", points = { {0.1, 0.9}, {0.1, 1.05} } })
hl.curve("quick", { type = "bezier", points = { {0.2, 1}, {0.2, 1} } })
hl.animation({ leaf = "windowsIn", enabled = true, speed = 6, bezier = "pulse", style = "slide" })
hl.animation({ leaf = "windowsOut", enabled = true, speed = 4, bezier = "quick", style = "slide" })
hl.animation({ leaf = "windowsMove", enabled = true, speed = 5, bezier = "pulse", style = "slide" })
hl.animation({ leaf = "fade", enabled = true, speed = 5, bezier = "pulse" })
hl.animation({ leaf = "layers", enabled = true, speed = 5, bezier = "pulse", style = "popin" })
hl.animation({ leaf = "workspaces", enabled = true, speed = 6, bezier = "pulse", style = "slidefade 40%" })

-- [MODULE: SHADERS]
-- HVE Overlay — generado automáticamente
-- Cargar desde hyprland.lua con: dofile(os.getenv('HOME') .. '/.cache/noctalia/HVE/overlay.lua')

-- [SHADER: 07_oled.frag]
hl.config({ decoration = { screen_shader = "/home/vegi/.local/state/noctalia/plugins/materialized/community/hyprland-visual-editor/assets/shaders/07_oled.frag" } })
