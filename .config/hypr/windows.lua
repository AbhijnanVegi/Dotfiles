-- See https://wiki.hypr.land/Configuring/Basics/Window-Rules/ for more

-- Hyprland 0.53+ syntax
hl.window_rule({ match = { class = ".*" }, suppress_event = "maximize" })

-- Tag all windows for default opacity (apps can override with -default-opacity tag)
hl.window_rule({ match = { class = ".*" }, tag = "+default-opacity" })

-- Fix some dragging issues with XWayland
hl.window_rule({ match = { class = "^$", title = "^$", xwayland = true, float = true, fullscreen = false, pin = false }, no_focus = true })

-- App-specific tweaks
-- Terminals
hl.window_rule({ match = { class = "(Alacritty|kitty|kitty-dropdown|com.mitchellh.ghostty|foot)" }, tag = "+terminal" })
hl.window_rule({ match = { tag = "terminal" }, tag = "-default-opacity" })
hl.window_rule({ match = { tag = "terminal" }, opacity = "0.985 0.96" })

-- Dropdown terminal
hl.window_rule({
    name = "dropdown-terminal",
    match = { class = "kitty-dropdown" },
    float = true,
    size = "75% 50%",
    move = "(monitor_w-window_w)/2 38",
    workspace = "special:terminal",
})

-- Browsers
hl.window_rule({ match = { class = "((google-)?[cC]hrom(e|ium)|[bB]rave-browser|[mM]icrosoft-edge|Vivaldi-stable|helium)" }, tag = "+chromium-based-browser" })
hl.window_rule({ match = { class = "([fF]irefox|zen|librewolf)" }, tag = "+firefox-based-browser" })
hl.window_rule({ match = { tag = "chromium-based-browser" }, tag = "-default-opacity" })
hl.window_rule({ match = { tag = "firefox-based-browser" }, tag = "-default-opacity" })

-- Video apps: remove chromium browser tag so they don't get opacity applied
hl.window_rule({ match = { class = "(chrome-youtube.com__-Default|chrome-app.zoom.us__wc_home-Default)" }, tag = "-chromium-based-browser" })
hl.window_rule({ match = { class = "(chrome-youtube.com__-Default|chrome-app.zoom.us__wc_home-Default)" }, tag = "-default-opacity" })

-- Force chromium-based browsers into a tile to deal with --app bug
hl.window_rule({ match = { tag = "chromium-based-browser" }, tile = true })

-- Only a subtle opacity change, but not for video sites
hl.window_rule({ match = { tag = "chromium-based-browser" }, opacity = "1.0 0.985" })
hl.window_rule({ match = { tag = "firefox-based-browser" }, opacity = "1.0 0.985" })

-- Hide the screen-sharing notification bar (the "Hide" button on it is broken on Wayland)
hl.window_rule({ match = { title = ".*is sharing.*" }, workspace = "special silent" })

-- Floating windows
hl.window_rule({ match = { tag = "floating-window" }, float = true })
hl.window_rule({ match = { tag = "floating-window" }, center = true })
hl.window_rule({ match = { tag = "floating-window" }, size = "875 600" })

hl.window_rule({ match = { class = "(btop|foot|imv|mpv|org.gnome.NautilusPreviewer|org.gnome.Evince|com.gabm.satty|sublime_text|DesktopEditors|org.gnome.Nautilus)", title = "^(Open.*Files?|Open [F|f]older.*|Save.*Files?|Save.*As|Save|All Files|.*wants to [open|save].*|[C|c]hoose.*)" }, tag = "+floating-window" })
hl.window_rule({ match = { class = "org.gnome.Calculator" }, float = true })

-- Bitwarden
hl.window_rule({ match = { class = "Bitwarden" }, float = true })
hl.window_rule({ match = { class = "Bitwarden" }, center = true })

-- No transparency on media windows
hl.window_rule({ match = { class = "^(zoom|vlc|mpv|org.kde.kdenlive|com.obsproject.Studio|com.github.PintaProject.Pinta|imv|org.gnome.NautilusPreviewer|com.stremio.stremio|stremio)$" }, tag = "-default-opacity" })
hl.window_rule({ match = { class = "^(zoom|vlc|mpv|org.kde.kdenlive|com.obsproject.Studio|com.github.PintaProject.Pinta|imv|org.gnome.NautilusPreviewer|com.stremio.stremio|stremio)$" }, opacity = "1 1" })

-- Popped window rounding
hl.window_rule({ match = { tag = "pop" }, rounding = 8 })

-- Prevent idle while open
hl.window_rule({ match = { tag = "noidle" }, idle_inhibit = "always" })

-- Apply default opacity after apps have had a chance to opt out
hl.window_rule({ match = { tag = "default-opacity" }, opacity = "0.985 0.96" })

-- Noctalia settings window
hl.window_rule({ match = { class = "dev.noctalia.Noctalia" }, float = true })
hl.window_rule({ match = { class = "dev.noctalia.Noctalia" }, size = "1080 920" })

-- Noctalia layer rules
local noctalia_ns = { "noctalia-bar-.*", "noctalia-notification", "noctalia-dock", "noctalia-panel", "noctalia-attached-panel", "noctalia-osd", "noctalia-window-switcher" }
for _, ns in ipairs(noctalia_ns) do
    hl.layer_rule({ match = { namespace = ns }, blur = true, ignore_alpha = 0.5, no_anim = true })
end

-- Disable layer animations on Noctalia screenshot and annotation overlays
local noctalia_capture_ns = { "noctalia-screenshot-region", "noctalia-annotate", "noctalia-screencopy", "noctalia-click-shield" }
for _, ns in ipairs(noctalia_capture_ns) do
    hl.layer_rule({ match = { namespace = ns }, no_anim = true })
end
