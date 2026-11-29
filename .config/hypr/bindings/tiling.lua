-- Close windows
hl.bind("SUPER + W", hl.dsp.window.close(), { desc = "Close window" })
hl.bind("CTRL + ALT + DELETE", hl.dsp.exec_cmd("hyprctl clients -j | jq -r '.[].address' | xargs -I {} hyprctl dispatch closewindow address:{}"), { desc = "Close all windows" })

-- Control tiling
hl.bind("SUPER + J", hl.dsp.layout("togglesplit"), { desc = "Toggle split" })
hl.bind("SUPER + P", hl.dsp.window.pseudo(), { desc = "Pseudo tile" })
hl.bind("SUPER + T", hl.dsp.window.float({ action = "toggle" }), { desc = "Toggle float" })
hl.bind("SUPER + F", hl.dsp.window.fullscreen({ action = "toggle" }), { desc = "Toggle fullscreen" })
hl.bind("SUPER + SHIFT + F", hl.dsp.window.fullscreen_state({ internal = 0, client = 2 }), { desc = "Maximize" })
hl.bind("SUPER + O", function()
    hl.dispatch(hl.dsp.window.float({ action = "toggle" }))
    hl.dispatch(hl.dsp.window.pin())
end, { desc = "Float and pin" })
hl.bind("SUPER + L", function()
    hl.config({ dwindle = { preserve_split = not hl.get_config("dwindle.preserve_split") } })
end, { desc = "Toggle preserve split" })

-- Move focus with SUPER + arrow keys
hl.bind("SUPER + LEFT", hl.dsp.focus({ direction = "l" }), { desc = "Focus left" })
hl.bind("SUPER + RIGHT", hl.dsp.focus({ direction = "r" }), { desc = "Focus right" })
hl.bind("SUPER + UP", hl.dsp.focus({ direction = "u" }), { desc = "Focus up" })
hl.bind("SUPER + DOWN", hl.dsp.focus({ direction = "d" }), { desc = "Focus down" })

-- Switch workspaces with SUPER + [1-9; 0]
local workspaces = { "code:10", "code:11", "code:12", "code:13", "code:14", "code:15", "code:16", "code:17", "code:18", "code:19" }
for i, ws in ipairs(workspaces) do
    hl.bind("SUPER + " .. ws, hl.dsp.focus({ workspace = i }), { desc = "Workspace " .. i })
end

-- Move active window to a workspace with SUPER + SHIFT + [1-9; 0]
for i, ws in ipairs(workspaces) do
    hl.bind("SUPER + SHIFT + " .. ws, hl.dsp.window.move({ workspace = i }), { desc = "Move to workspace " .. i })
end

-- Move active window silently to a workspace with SUPER + SHIFT + ALT + [1-9; 0]
for i, ws in ipairs(workspaces) do
    hl.bind("SUPER + SHIFT + ALT + " .. ws, hl.dsp.window.move({ workspace = i, follow = false }), { desc = "Move silently to workspace " .. i })
end

-- Control scratchpad
hl.bind("SUPER + MINUS", hl.dsp.workspace.toggle_special("scratchpad"), { desc = "Toggle scratchpad" })
hl.bind("SUPER + SHIFT + MINUS", hl.dsp.window.move({ workspace = "special:scratchpad", follow = false }), { desc = "Move to scratchpad" })

-- Jump back to the last workspace
hl.bind("SUPER + TAB", hl.dsp.focus({ workspace = "previous" }), { desc = "Former workspace" })

-- Cycle workspaces with SUPER + CTRL + arrow keys
hl.bind("SUPER + CTRL + LEFT", hl.dsp.focus({ workspace = "e-1" }), { desc = "Previous workspace" })
hl.bind("SUPER + CTRL + RIGHT", hl.dsp.focus({ workspace = "e+1" }), { desc = "Next workspace" })

-- Move workspaces to other monitors
hl.bind("SUPER + SHIFT + ALT + LEFT", hl.dsp.workspace.move({ monitor = "l" }), { desc = "Move workspace left" })
hl.bind("SUPER + SHIFT + ALT + RIGHT", hl.dsp.workspace.move({ monitor = "r" }), { desc = "Move workspace right" })
hl.bind("SUPER + SHIFT + ALT + UP", hl.dsp.workspace.move({ monitor = "u" }), { desc = "Move workspace up" })
hl.bind("SUPER + SHIFT + ALT + DOWN", hl.dsp.workspace.move({ monitor = "d" }), { desc = "Move workspace down" })

-- Swap active window with the one next to it with SUPER + SHIFT + arrow keys
hl.bind("SUPER + SHIFT + LEFT", hl.dsp.window.swap({ direction = "l" }), { desc = "Swap left" })
hl.bind("SUPER + SHIFT + RIGHT", hl.dsp.window.swap({ direction = "r" }), { desc = "Swap right" })
hl.bind("SUPER + SHIFT + UP", hl.dsp.window.swap({ direction = "u" }), { desc = "Swap up" })
hl.bind("SUPER + SHIFT + DOWN", hl.dsp.window.swap({ direction = "d" }), { desc = "Swap down" })

-- Cycle through applications on active workspace
hl.bind("ALT + TAB", hl.dsp.window.cycle_next(), { desc = "Next window" })
hl.bind("ALT + SHIFT + TAB", hl.dsp.window.cycle_next({ next = "prev" }), { desc = "Previous window" })

-- Cycle through monitors
hl.bind("CTRL + ALT + TAB", hl.dsp.focus({ monitor = "+" }), { desc = "Next monitor" })
hl.bind("CTRL + ALT + SHIFT + TAB", hl.dsp.focus({ monitor = "-" }), { desc = "Previous monitor" })

-- Resize active window
hl.bind("SUPER + CTRL + SHIFT + LEFT", hl.dsp.window.resize({ x = -100, y = 0 }), { desc = "Shrink width" })
hl.bind("SUPER + CTRL + SHIFT + RIGHT", hl.dsp.window.resize({ x = 100, y = 0 }), { desc = "Grow width" })
hl.bind("SUPER + CTRL + SHIFT + UP", hl.dsp.window.resize({ x = 0, y = -100 }), { desc = "Shrink height" })
hl.bind("SUPER + CTRL + SHIFT + DOWN", hl.dsp.window.resize({ x = 0, y = 100 }), { desc = "Grow height" })

-- Scroll through existing workspaces with SUPER + scroll
hl.bind("SUPER + mouse_down", hl.dsp.focus({ workspace = "e+1" }), { desc = "Next workspace" })
hl.bind("SUPER + mouse_up", hl.dsp.focus({ workspace = "e-1" }), { desc = "Previous workspace" })

-- Move/resize windows with mainMod + LMB/RMB and dragging
hl.bind("SUPER + mouse:272", hl.dsp.window.drag(), { desc = "Move window", mouse = true })
hl.bind("SUPER + mouse:273", hl.dsp.window.resize(), { desc = "Resize window", mouse = true })

-- Toggle groups
hl.bind("SUPER + G", hl.dsp.group.toggle(), { desc = "Toggle group" })
hl.bind("SUPER + ALT + G", hl.dsp.window.move({ out_of_group = true }), { desc = "Ungroup window" })

-- Join groups
hl.bind("SUPER + ALT + LEFT", hl.dsp.window.move({ into_group = "l" }), { desc = "Group left" })
hl.bind("SUPER + ALT + RIGHT", hl.dsp.window.move({ into_group = "r" }), { desc = "Group right" })
hl.bind("SUPER + ALT + UP", hl.dsp.window.move({ into_group = "u" }), { desc = "Group up" })
hl.bind("SUPER + ALT + DOWN", hl.dsp.window.move({ into_group = "d" }), { desc = "Group down" })

-- Navigate a single set of grouped windows
hl.bind("SUPER + ALT + TAB", hl.dsp.group.next(), { desc = "Next in group" })
hl.bind("SUPER + ALT + SHIFT + TAB", hl.dsp.group.prev(), { desc = "Previous in group" })

-- Scroll through a set of grouped windows with SUPER + ALT + scroll
hl.bind("SUPER + ALT + mouse_down", hl.dsp.group.next(), { desc = "Next in group" })
hl.bind("SUPER + ALT + mouse_up", hl.dsp.group.prev(), { desc = "Previous in group" })

-- Activate window in a group by number
local groupNums = { "code:10", "code:11", "code:12", "code:13", "code:14" }
for i, key in ipairs(groupNums) do
    hl.bind("SUPER + ALT + " .. key, hl.dsp.group.active({ index = i }), { desc = "Group member " .. i })
end

-- Toggle layout between dwindle and scrolling
hl.bind("SUPER + ALT + L", function()
    local next_layout = (hl.get_config("general.layout") == "dwindle") and "scrolling" or "dwindle"
    hl.config({ general = { layout = next_layout } })
end, { desc = "Toggle dwindle/scrolling layout" })
