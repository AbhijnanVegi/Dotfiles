#!/usr/bin/env bash
set -euo pipefail

REPO_DIR="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
BACKUP_DIR="$HOME/.dotfiles-backup-$(date +%Y%m%d-%H%M%S)"
backed_up=0

link_item() {
    local rel="$1"
    local src="$REPO_DIR/$rel"
    local dst="$HOME/$rel"

    mkdir -p "$(dirname "$dst")"

    if [[ -L "$dst" && "$(readlink -f "$dst")" == "$(readlink -f "$src")" ]]; then
        return 0
    fi

    if [[ -e "$dst" || -L "$dst" ]]; then
        mkdir -p "$(dirname "$BACKUP_DIR/$rel")"
        mv "$dst" "$BACKUP_DIR/$rel"
        backed_up=1
    fi

    ln -s "$src" "$dst"
    printf 'linked: %s -> %s\n' "$dst" "$src"
}

# Directory symlinks
for dir in \
    .config/hypr \
    .config/noctalia \
    .config/uwsm \
    .config/kitty \
    .config/fuzzel \
    .config/mpv \
    .config/qt5ct \
    .config/qt6ct \
    .config/wayvnc \
    Pictures/Wallpapers
do
    link_item "$dir"
done

# Individual file symlinks (keeps caches/runtime files out of git)
for file in \
    .config/fcitx5/profile \
    .config/fcitx5/conf/clipboard.conf \
    .config/fcitx5/conf/xcb.conf \
    .config/mimeapps.list \
    .config/systemd/user/noctalia-quiet-hours.service \
    .config/systemd/user/noctalia-quiet-hours.timer \
    .config/systemd/user/noctalia-quiet-hours-watch.service \
    .config/systemd/user/wayvnc.service \
    .local/bin/blank-displays \
    .local/bin/blank-dp1 \
    .local/bin/mpv \
    .local/bin/noctalia-quiet-hours \
    .local/share/applications/mpv.desktop \
    .local/state/noctalia/settings.toml \
    .local/state/noctalia/state.toml \
    .XCompose \
    .bashrc \
    .bash_profile
do
    link_item "$file"
done

if [[ "$backed_up" -eq 1 ]]; then
    printf 'Existing files backed up to %s\n' "$BACKUP_DIR"
fi

if command -v openssl >/dev/null 2>&1; then
    mkdir -p "$HOME/.local/share/wayvnc"
    chmod 700 "$HOME/.local/share/wayvnc"
    if [[ ! -f "$HOME/.local/share/wayvnc/tls_key.pem" ]]; then
        openssl req -x509 -newkey rsa:2048 -sha256 -days 3650 -nodes \
            -keyout "$HOME/.local/share/wayvnc/tls_key.pem" \
            -out "$HOME/.local/share/wayvnc/tls_cert.pem" \
            -subj "/CN=$(hostname)" >/dev/null 2>&1
        chmod 600 "$HOME/.local/share/wayvnc/tls_key.pem"
    fi
    if [[ ! -f "$HOME/.local/share/wayvnc/rsa_key.pem" ]]; then
        openssl genrsa -traditional -out "$HOME/.local/share/wayvnc/rsa_key.pem" 2048 >/dev/null 2>&1
        chmod 600 "$HOME/.local/share/wayvnc/rsa_key.pem"
    fi
fi

cat <<'EOF'

Done. Next on a fresh install:
  1. Reload Hyprland: hyprctl reload
  2. Sync Noctalia plugins (from settings.toml) and reload: noctalia msg config-reload
EOF
