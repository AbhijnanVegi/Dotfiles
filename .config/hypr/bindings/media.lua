-- Multimedia keys for volume and media playback (with OSD)
local base = { locked = true, repeating = true }

local function desc(d)
    local t = {}
    for k, v in pairs(base) do t[k] = v end
    t.desc = d
    return t
end

-- Volume
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("noctalia msg volume-up 5"), desc("Volume up"))
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("noctalia msg volume-down 5"), desc("Volume down"))
hl.bind("XF86AudioMute", hl.dsp.exec_cmd("noctalia msg volume-mute"), desc("Mute toggle"))
hl.bind("XF86AudioMicMute", hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"), desc("Microphone mute"))

-- Precise 1% volume adjustments with Alt modifier
hl.bind("ALT + XF86AudioRaiseVolume", hl.dsp.exec_cmd("noctalia msg volume-up 1"), desc("Volume up 1%"))
hl.bind("ALT + XF86AudioLowerVolume", hl.dsp.exec_cmd("noctalia msg volume-down 1"), desc("Volume down 1%"))

-- Media player (requires playerctl)
hl.bind("XF86AudioNext", hl.dsp.exec_cmd("playerctl next"), desc("Media next"))
hl.bind("XF86AudioPause", hl.dsp.exec_cmd("playerctl play-pause"), desc("Media pause"))
hl.bind("XF86AudioPlay", hl.dsp.exec_cmd("playerctl play-pause"), desc("Media play/pause"))
hl.bind("XF86AudioPrev", hl.dsp.exec_cmd("playerctl previous"), desc("Media previous"))

-- Switch audio output with Super + Mute
hl.bind("SUPER + XF86AudioMute", hl.dsp.exec_cmd("wpctl set-default $(wpctl status | grep -A 10 'Sinks' | grep -v 'Sinks' | grep -v '└' | fuzzel -d | awk '{print $2}')"), desc("Switch audio output"))
