# Dotfiles

Desktop configuration for **Hyprland** (Lua config), **Noctalia**, and **UWSM**.

> [!NOTE]
> The previous **i3 / polybar / xmonad / dwm** setup is archived on the [`i3`](../../tree/i3) branch.

## What's Tracked

- **Hyprland (`.config/hypr/`):** Lua configuration (`hyprland.lua`, `autostart.lua`, `bindings.lua`, `bindings/*.lua`, `envs.lua`, `input.lua`, `looknfeel.lua`, `monitors.lua`, `noctalia.lua`, `session.lua`, `windows.lua`), window/workspace session restore (`scripts/session.py`), `hypridle.conf`, `hyprlock.conf`, `hyprsunset.conf`, `xdph.conf`, and `shaders/`.
- **Noctalia (`.config/noctalia/`, `.local/state/noctalia/`):** `config.toml`, `settings.toml` (bars, widgets, theme, nightlight, enabled plugins), and `state.toml`.
- **Session & Apps (`.config/uwsm/`, `.config/kitty/`, `.config/fuzzel/`, `.config/fcitx5/`, `.config/qt5ct/`, `.config/qt6ct/`, `.config/wayvnc/`, `.config/systemd/user/`, `.local/bin/`):** UWSM environment, Kitty & Fuzzel configs, fcitx5 layout, Qt palette files, `wayvnc` Tailscale VNC server + user service, Noctalia quiet-hours timer (`00:00–09:00`), `.XCompose`, `.bashrc`, `.bash_profile`, and `Pictures/Wallpapers/`.

## Install

```sh
git clone git@github.com:AbhijnanVegi/dotfiles.git ~/code/dotfiles
cd ~/code/dotfiles
chmod +x install.sh
./install.sh
```

`install.sh` backs up any existing targets to `~/.dotfiles-backup-<timestamp>/` and symlinks all tracked configs into `$HOME`.

## Key Dependencies

- **Compositor & session:** `hyprland`, `uwsm`, `xdg-desktop-portal-hyprland`, `hyprlock`, `hypridle`, `hyprsunset`, `hyprpicker`, `hypr-kdeconnect-fix-git`
- **Shell & bars:** `noctalia` (plus `cava` optional, `slurp`, `tesseract`, `zbar`, `qrencode`, `gpu-screen-recorder`/`wl-screenrec` for Screen Toolkit)
- **Apps & utilities:** `kitty`, `fuzzel`, `fcitx5`, `nautilus`, `playerctl`, `wl-clipboard`, `btop`, `bluetui`, `pavucontrol`, `CaskaydiaMono Nerd Font`
