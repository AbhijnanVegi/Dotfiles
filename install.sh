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
    .config/qt5ct \
    .config/qt6ct \
    Pictures/Wallpapers
do
    link_item "$dir"
done

# Individual file symlinks (keeps caches/runtime files out of git)
for file in \
    .config/fcitx5/profile \
    .config/fcitx5/conf/clipboard.conf \
    .config/fcitx5/conf/xcb.conf \
    .local/state/noctalia/settings.toml \
    .local/state/noctalia/state.toml \
    .cache/noctalia/HVE/hve_state.txt \
    .cache/noctalia/HVE/overlay.lua \
    .XCompose \
    .bashrc \
    .bash_profile
do
    link_item "$file"
done

if [[ "$backed_up" -eq 1 ]]; then
    printf 'Existing files backed up to %s\n' "$BACKUP_DIR"
fi

cat <<'EOF'

Done. Next on a fresh install:
  1. Reload Hyprland: hyprctl reload
  2. Sync Noctalia plugins (from settings.toml) and reload: noctalia msg config-reload
EOF
