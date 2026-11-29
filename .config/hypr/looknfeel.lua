-- Refer to https://wiki.hypr.land/Configuring/Basics/Variables/
-- Variables
local activeBorderColor = "rgb(33ccff)"
local inactiveBorderColor = "rgba(595959aa)"

-- Bezier curves
hl.curve("easeOutQuint", { type = "bezier", points = { { 0.23, 1 }, { 0.32, 1 } } })
hl.curve("easeInOutCubic", { type = "bezier", points = { { 0.65, 0.05 }, { 0.36, 1 } } })
hl.curve("linear", { type = "bezier", points = { { 0, 0 }, { 1, 1 } } })
hl.curve("almostLinear", { type = "bezier", points = { { 0.5, 0.5 }, { 0.75, 1.0 } } })
hl.curve("quick", { type = "bezier", points = { { 0.15, 0 }, { 0.1, 1 } } })

-- https://wiki.hypr.land/Configuring/Basics/Variables/#general
hl.config({
    general = {
        gaps_in = 5,
        gaps_out = 10,
        border_size = 2,
        col = {
            active_border = activeBorderColor,
            inactive_border = inactiveBorderColor,
        },
        resize_on_border = false, -- Set to true to enable resizing windows by clicking and dragging on borders and gaps
        allow_tearing = false,    -- See https://wiki.hypr.land/Configuring/Advanced-and-Cool/Tearing/ before you turn this on
        layout = "dwindle",
    },

    -- https://wiki.hypr.land/Configuring/Basics/Variables/#decoration
    decoration = {
        rounding = 0,
        shadow = {
            enabled = true,
            range = 2,
            render_power = 3,
            color = "rgba(1a1a1aee)",
        },
        -- https://wiki.hypr.land/Configuring/Basics/Variables/#blur
        blur = {
            enabled = true,
            size = 2,
            passes = 2,
            special = true,
            brightness = 0.60,
            contrast = 0.75,
        },
    },

    -- https://wiki.hypr.land/Configuring/Basics/Variables/#group
    group = {
        col = {
            border_active = activeBorderColor,
            border_inactive = inactiveBorderColor,
            border_locked_active = activeBorderColor,
            border_locked_inactive = inactiveBorderColor,
        },
        groupbar = {
            font_size = 12,
            font_family = "monospace",
            font_weight_active = "ultraheavy",
            font_weight_inactive = "normal",
            indicator_height = 0,
            indicator_gap = 5,
            height = 22,
            gaps_in = 5,
            gaps_out = 0,
            text_color = "rgb(ffffff)",
            text_color_inactive = "rgba(ffffff90)",
            col = {
                active = "rgba(00000040)",
                inactive = "rgba(00000020)",
            },
            gradients = true,
            gradient_rounding = 0,
            gradient_round_only_edges = false,
        },
    },

    -- https://wiki.hypr.land/Configuring/Basics/Variables/#animations
    animations = {
        enabled = true,

        animation = {
            { leaf = "global", enabled = true, speed = 10, bezier = "default" },
            { leaf = "border", enabled = true, speed = 5.39, bezier = "easeOutQuint" },
            { leaf = "windows", enabled = true, speed = 3.79, bezier = "easeOutQuint" },
            { leaf = "windowsIn", enabled = true, speed = 4.1, bezier = "easeOutQuint", style = "popin 87%" },
            { leaf = "windowsOut", enabled = true, speed = 1.49, bezier = "linear", style = "popin 87%" },
            { leaf = "fadeIn", enabled = true, speed = 1.73, bezier = "almostLinear" },
            { leaf = "fadeOut", enabled = true, speed = 1.46, bezier = "almostLinear" },
            { leaf = "fade", enabled = true, speed = 3.03, bezier = "quick" },
            { leaf = "layers", enabled = true, speed = 3.81, bezier = "easeOutQuint" },
            { leaf = "layersIn", enabled = true, speed = 4, bezier = "easeOutQuint", style = "fade" },
            { leaf = "layersOut", enabled = true, speed = 1.5, bezier = "linear", style = "fade" },
            { leaf = "fadeLayersIn", enabled = true, speed = 1.79, bezier = "almostLinear" },
            { leaf = "fadeLayersOut", enabled = true, speed = 1.39, bezier = "almostLinear" },
            { leaf = "workspaces", enabled = true, speed = 0, bezier = "ease" },
            { leaf = "specialWorkspace", enabled = true, speed = 3, bezier = "easeOutQuint", style = "slidevert" },
        },
    },

    -- See https://wiki.hypr.land/Configuring/Layouts/Dwindle-Layout/ for more
    dwindle = {
        preserve_split = true,
        force_split = 2,
    },

    scrolling = {
        column_width = 0.49,
    },

    -- See https://wiki.hypr.land/Configuring/Layouts/Master-Layout/ for more
    master = {
        new_status = "master",
    },

    -- https://wiki.hypr.land/Configuring/Basics/Variables/#misc
    misc = {
        disable_hyprland_logo = true,
        disable_splash_rendering = true,
        disable_scale_notification = true,
        focus_on_activate = true,
        anr_missed_pings = 3,
        on_focus_under_fullscreen = 1,
    },

    -- https://wiki.hypr.land/Configuring/Basics/Variables/#cursor
    cursor = {
        hide_on_key_press = true,
        warp_on_change_workspace = 1,
    },

    -- Auto toggle scratchpad on switching workspace from scratchpad
    binds = {
        hide_special_on_workspace_change = true,
    },
})
