-- See https://wiki.hyprland.org/Configuring/Monitors/
-- List current monitors and resolutions possible: hyprctl monitors
-- Format: monitor = [port], resolution, position, scale

-- Optimized for retina-class 2x displays, like 13" 2.8K, 27" 5K, 32" 6K.
hl.env("GDK_SCALE", "1")
hl.monitor({ output = "DP-2", mode = "2560x1440@239.99", position = "auto", scale = 1, bitdepth = 10 })
hl.monitor({ output = "DP-1", mode = "highrr", position = "auto-left", scale = "auto" })

-- Pin workspaces 1-3 to DP-2 and 4-6 to DP-1; 7-10 remain movable
for i = 1, 3 do
    hl.workspace_rule({ workspace = tostring(i), monitor = "DP-2", default = (i == 1) })
end
for i = 4, 6 do
    hl.workspace_rule({ workspace = tostring(i), monitor = "DP-1", default = (i == 4) })
end

-- Good compromise for 27" or 32" 4K monitors (but fractional!)
-- hl.env("GDK_SCALE", "1.75")
-- hl.monitor({ output = "DP-2", mode = "preferred", position = "auto", scale = 1.666667 })

-- Straight 1x setup for low-resolution displays like 1080p or 1440p
-- hl.env("GDK_SCALE", "1")
-- hl.monitor({ output = "DP-2", mode = "preferred", position = "auto", scale = 1 })

-- Example for Framework 13 w/ 6K XDR Apple display
-- hl.monitor({ output = "DP-5", mode = "6016x3384@60", position = "auto", scale = 2 })
-- hl.monitor({ output = "eDP-1", mode = "2880x1920@120", position = "auto", scale = 2 })
