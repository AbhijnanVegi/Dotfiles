-- Autostart applications
hl.on("hyprland.start", function()

    hl.exec_cmd("noctalia")
    hl.exec_cmd("uwsm-app -- fcitx5 --disable notificationitem")

    -- Slow app launch fix -- set systemd vars
    hl.exec_cmd("systemctl --user import-environment $(env | cut -d'=' -f 1)")
    hl.exec_cmd("dbus-update-activation-environment --systemd --all")
end)

-- Extra autostart processes (add your own below)
-- hl.exec_cmd("uwsm-app -- my-service")
