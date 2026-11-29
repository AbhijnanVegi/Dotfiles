-- Auto-save and auto-restore windows and workspaces across Hyprland sessions.
-- State is stored in ~/.local/state/hypr/session.json via ~/.config/hypr/scripts/session.py.

local home = os.getenv("HOME")
local session_script = home .. "/.config/hypr/scripts/session.py"
local shutting_down = false

local save_timer
save_timer = hl.timer(function()
    save_timer:set_enabled(false)
    if not shutting_down then
        hl.exec_cmd("python3 " .. string.format("%q", session_script) .. " save")
    end
end, { timeout = 1500, type = "repeat" })
save_timer:set_enabled(false)

local restore_timer = nil

local function schedule_save()
    if shutting_down then
        return
    end
    save_timer:set_enabled(false)
    save_timer:set_timeout(1500)
    save_timer:set_enabled(true)
end

-- Restore previous session shortly after startup (once monitors, Noctalia, and UWSM env are ready)
hl.on("hyprland.start", function()
    if restore_timer then
        restore_timer:set_enabled(false)
    end
    restore_timer = hl.timer(function()
        if not shutting_down then
            hl.exec_cmd("python3 " .. string.format("%q", session_script) .. " restore")
        end
    end, { timeout = 1800, type = "oneshot" })
end)

-- Debounced auto-save on window and workspace changes
local save_events = {
    "window.open",
    "window.close",
    "window.destroy",
    "window.move_to_workspace",
    "window.update_state",
    "window.fullscreen",
    "window.title",
    "workspace.active",
    "workspace.move_to_monitor",
    "monitor.layout_changed",
}

for _, event_name in ipairs(save_events) do
    hl.on(event_name, schedule_save)
end

-- Stop timers on shutdown/reload so teardown does not overwrite the saved session
hl.on("hyprland.shutdown", function()
    shutting_down = true
    save_timer:set_enabled(false)
    if restore_timer then
        restore_timer:set_enabled(false)
    end
end)

hl.on("config.unload", function()
    shutting_down = true
    save_timer:set_enabled(false)
    if restore_timer then
        restore_timer:set_enabled(false)
    end
end)

-- Optional manual keybinds (uncomment if desired):
-- hl.bind("SUPER + ALT + S", hl.dsp.exec_cmd("python3 " .. string.format("%q", session_script) .. " save --force"), { desc = "Save session" })
-- hl.bind("SUPER + ALT + R", hl.dsp.exec_cmd("python3 " .. string.format("%q", session_script) .. " restore --force"), { desc = "Restore session" })
