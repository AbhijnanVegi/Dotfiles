#!/usr/bin/env python3
"""Automatic window and workspace session saver/restorer for Hyprland."""

from __future__ import annotations

import argparse
import configparser
import json
import os
import re
import shlex
import shutil
import socket
import subprocess
import sys
import time
from pathlib import Path
from typing import Any

STATE_DIR = Path(os.environ.get("XDG_STATE_HOME", Path.home() / ".local" / "state")) / "hypr"
SESSION_FILE = STATE_DIR / "session.json"
BACKUP_FILE = STATE_DIR / "session.prev.json"
LOCK_FILE = STATE_DIR / "restoring.lock"
DISABLED_FILE = STATE_DIR / "session-restore.disabled"
LOG_FILE = STATE_DIR / "session.log"
MAX_LOG_BYTES = 131072

RESTORE_LOCK_TTL_SEC = 30.0
RESTORE_TIMEOUT_SEC = 16.0
RESTORE_SETTLE_AFTER_EMPTY_SEC = 2.0

IGNORED_CLASSES = {
    "",
    "dev.noctalia.noctalia",
    "elephant",
    "fcitx",
    "hyprland-share-picker",
    "kitty-dropdown",
    "polkit-gnome-authentication-agent-1",
    "rofi",
    "walker",
    "wofi",
    "xdg-desktop-portal-gtk",
    "xdg-desktop-portal-hyprland",
    "yad",
    "zenity",
}

TERMINAL_CONFIG: dict[str, tuple[str, str]] = {
    "kitty": ("kitty", "--directory"),
    "alacritty": ("alacritty", "--working-directory"),
    "com.mitchellh.ghostty": ("ghostty", "--working-directory"),
    "foot": ("foot", "--working-directory"),
}

SHELL_NAMES = {"zsh", "bash", "fish", "sh", "nu", "dash", "ksh"}

SINGLE_INSTANCE_LAUNCHERS: dict[str, list[str]] = {
    "ardia": ["/usr/bin/ardia"],
    "bitwarden": ["bitwarden-desktop"],
    "brave-browser": ["brave"],
    "chromium": ["chromium"],
    "code": ["code"],
    "code-oss": ["code"],
    "codium": ["codium"],
    "com.stremio.stremio": ["stremio"],
    "discord": ["discord"],
    "firefox": ["firefox"],
    "google-chrome": ["google-chrome-stable"],
    "librewolf": ["librewolf"],
    "microsoft-edge": ["microsoft-edge-stable"],
    "obsidian": ["obsidian"],
    "spotify": ["spotify"],
    "stremio": ["stremio"],
    "vivaldi-stable": ["vivaldi-stable"],
    "zen": ["zen-browser"],
    "zen-browser": ["zen-browser"],
}

BINARY_ALIAS: dict[str, str] = {
    "chrome": "google-chrome-stable",
    "electron": "",
    "zen-bin": "zen-browser",
}


def log_event(message: str) -> None:
    try:
        STATE_DIR.mkdir(parents=True, exist_ok=True)
        if LOG_FILE.exists() and LOG_FILE.stat().st_size > MAX_LOG_BYTES:
            lines = LOG_FILE.read_text(encoding="utf-8", errors="replace").splitlines()
            LOG_FILE.write_text("\n".join(lines[-200:]) + "\n", encoding="utf-8")
        ts = time.strftime("%Y-%m-%d %H:%M:%S")
        with LOG_FILE.open("a", encoding="utf-8") as fh:
            fh.write(f"[{ts}] {message}\n")
    except OSError:
        pass


def run_cmd(args: list[str], check: bool = False) -> subprocess.CompletedProcess[str]:
    return subprocess.run(args, text=True, capture_output=True, check=check)


def lua_str(value: str) -> str:
    escaped = (
        value.replace("\\", "\\\\")
        .replace('"', '\\"')
        .replace("\n", "\\n")
        .replace("\r", "\\r")
        .replace("\t", "\\t")
    )
    return f'"{escaped}"'


def hyprctl_json(subcmd: str) -> Any:
    res = run_cmd(["hyprctl", "-j", subcmd])
    if res.returncode != 0 or not res.stdout.strip():
        return None
    return json.loads(res.stdout)


def hyprctl_eval(lua_code: str) -> bool:
    if not lua_code.strip():
        return True
    res = run_cmd(["hyprctl", "eval", lua_code])
    if res.returncode != 0:
        detail = (res.stderr or res.stdout or "").strip()
        log_event(f"hyprctl eval failed (rc={res.returncode}): {detail}")
        return False
    return True


def is_session_active() -> bool:
    """Return False when UWSM / Hyprland systemd session is shutting down."""
    if not shutil.which("systemctl"):
        return True
    for unit in ("wayland-wm@hyprland.desktop.service", "graphical-session.target"):
        res = run_cmd(["systemctl", "--user", "is-active", unit])
        state = res.stdout.strip()
        if state in {"deactivating", "inactive", "failed"}:
            return False
    return True


def is_restoring() -> bool:
    if not LOCK_FILE.exists():
        return False
    try:
        data = json.loads(LOCK_FILE.read_text(encoding="utf-8"))
        age = time.time() - float(data.get("started_at", 0))
        if age < RESTORE_LOCK_TTL_SEC:
            return True
    except (OSError, ValueError, TypeError):
        pass
    LOCK_FILE.unlink(missing_ok=True)
    return False


def write_lock() -> None:
    STATE_DIR.mkdir(parents=True, exist_ok=True)
    LOCK_FILE.write_text(
        json.dumps({"pid": os.getpid(), "started_at": time.time()}),
        encoding="utf-8",
    )


def clear_lock() -> None:
    LOCK_FILE.unlink(missing_ok=True)


def load_desktop_wmclass_map() -> dict[str, list[str]]:
    """Map lowercased StartupWMClass (and desktop stem) -> clean Exec argv."""
    mapping: dict[str, list[str]] = {}
    search_dirs = [
        Path("/usr/share/applications"),
        Path.home() / ".local" / "share" / "applications",
    ]
    field_code_re = re.compile(r"^%[a-zA-Z]$")
    for directory in search_dirs:
        if not directory.is_dir():
            continue
        for path in sorted(directory.glob("*.desktop")):
            cp = configparser.ConfigParser(interpolation=None)
            try:
                cp.read(path, encoding="utf-8")
            except (OSError, configparser.Error):
                continue
            if "Desktop Entry" not in cp:
                continue
            entry = cp["Desktop Entry"]
            exec_line = entry.get("Exec", "").strip()
            if not exec_line:
                continue
            try:
                tokens = [t for t in shlex.split(exec_line) if not field_code_re.match(t)]
            except ValueError:
                continue
            if not tokens:
                continue
            wm_class = entry.get("StartupWMClass", "").strip().lower()
            if wm_class:
                mapping[wm_class] = tokens
            mapping.setdefault(path.stem.lower(), tokens)
    return mapping


def read_proc_cmdline(pid: int) -> list[str]:
    try:
        raw = Path(f"/proc/{pid}/cmdline").read_bytes()
    except OSError:
        return []
    return [arg for arg in raw.decode("utf-8", errors="replace").split("\0") if arg]


def read_proc_cwd(pid: int) -> str | None:
    try:
        cwd = os.readlink(f"/proc/{pid}/cwd")
        return cwd if os.path.isdir(cwd) else None
    except OSError:
        return None


def build_proc_children_map() -> dict[int, list[tuple[int, str]]]:
    """Return {ppid: [(pid, comm), ...]} from /proc without spawning ps."""
    children: dict[int, list[tuple[int, str]]] = {}
    for entry in os.scandir("/proc"):
        if not entry.name.isdigit():
            continue
        pid = int(entry.name)
        try:
            stat_text = Path(f"/proc/{pid}/stat").read_text(encoding="utf-8", errors="replace")
            rparen = stat_text.rfind(")")
            if rparen == -1:
                continue
            comm = stat_text[stat_text.find("(") + 1 : rparen]
            rest = stat_text[rparen + 2 :].split()
            ppid = int(rest[1])
            children.setdefault(ppid, []).append((pid, comm))
        except (OSError, ValueError, IndexError):
            continue
    return children


def find_terminal_cwd(root_pid: int, children_map: dict[int, list[tuple[int, str]]]) -> str | None:
    """Find the active shell or foreground child working directory inside a terminal."""
    queue = [root_pid]
    visited = {root_pid}
    shell_candidates: list[int] = []
    other_candidates: list[int] = []

    while queue:
        cur = queue.pop(0)
        for child_pid, comm in children_map.get(cur, []):
            if child_pid in visited:
                continue
            visited.add(child_pid)
            if comm == "kitten":
                continue
            queue.append(child_pid)
            if comm in SHELL_NAMES:
                shell_candidates.append(child_pid)
            else:
                other_candidates.append(child_pid)

    for candidate in reversed(other_candidates + shell_candidates):
        cwd = read_proc_cwd(candidate)
        if cwd:
            return cwd
    return read_proc_cwd(root_pid)


def resolve_chromium_app_cmd(cmdline: list[str], cls_lower: str) -> list[str] | None:
    app_arg = next((a for a in cmdline if a.startswith("--app=")), None)
    if not app_arg:
        return None
    binary = Path(cmdline[0]).name if cmdline else ""
    if "ardia" in (cmdline[0] if cmdline else "").lower() or cls_lower.startswith("chrome-") and os.access("/usr/bin/ardia", os.X_OK):
        launcher = "/usr/bin/ardia"
    else:
        launcher = BINARY_ALIAS.get(binary, binary)
    if not launcher or not (os.path.isabs(launcher) and os.access(launcher, os.X_OK) or shutil.which(launcher)):
        return None
    extra = [a for a in cmdline[1:] if a.startswith("--class=") or a.startswith("--user-data-dir=")]
    return [launcher, app_arg, *extra]


def resolve_launch(
    client: dict[str, Any],
    desktop_map: dict[str, list[str]],
    children_map: dict[int, list[tuple[int, str]]],
) -> tuple[list[str], str | None, bool]:
    """Return (cmd_argv, cwd, single_instance)."""
    pid = int(client.get("pid") or 0)
    cls = (client.get("class") or "").strip()
    init_cls = (client.get("initialClass") or "").strip()
    cls_lower = cls.lower()
    init_lower = init_cls.lower()

    cmdline = read_proc_cmdline(pid) if pid > 0 else []
    cwd = read_proc_cwd(pid) if pid > 0 else None

    # 1. Terminals: preserve shell CWD and optional subcommand
    term_key = cls_lower if cls_lower in TERMINAL_CONFIG else (init_lower if init_lower in TERMINAL_CONFIG else None)
    if term_key:
        term_bin, dir_flag = TERMINAL_CONFIG[term_key]
        term_cwd = find_terminal_cwd(pid, children_map) or cwd
        cmd = [term_bin]
        if term_cwd:
            if term_key == "com.mitchellh.ghostty":
                cmd.append(f"{dir_flag}={term_cwd}")
            else:
                cmd.extend([dir_flag, term_cwd])
        # Preserve explicit command if launched as e.g. `kitty btop`
        if len(cmdline) > 1:
            skip_next = False
            extra_args: list[str] = []
            for arg in cmdline[1:]:
                if skip_next:
                    skip_next = False
                    continue
                if arg in {"--class", "--title", "--directory", "--working-directory", "-d"}:
                    skip_next = True
                    continue
                if arg.startswith(("--class=", "--title=", "--directory=", "--working-directory=")):
                    continue
                extra_args.append(arg)
            cmd.extend(extra_args)
        return cmd, term_cwd, False

    # 2. Chromium --app=... PWAs
    webapp_cmd = resolve_chromium_app_cmd(cmdline, cls_lower)
    if webapp_cmd:
        return webapp_cmd, cwd, False

    # 3. Known single-instance apps (browsers, editors, media)
    for key in (cls_lower, init_lower):
        if key in SINGLE_INSTANCE_LAUNCHERS:
            candidate = SINGLE_INSTANCE_LAUNCHERS[key]
            if shutil.which(candidate[0]):
                return candidate, cwd, True

    # 4. Ardia binary path check (when WMClass/title varies)
    if cmdline and "/ardia/" in cmdline[0] and os.access("/usr/bin/ardia", os.X_OK):
        return ["/usr/bin/ardia"], cwd, True

    # 5. Nautilus
    if cls_lower == "org.gnome.nautilus" and shutil.which("nautilus"):
        paths = [a for a in cmdline[1:] if not a.startswith("-")]
        return ["nautilus", "--new-window", *paths], cwd, False

    # 6. Typora
    if cls_lower == "typora" and shutil.which("typora"):
        files = [a for a in cmdline[1:] if not a.startswith("-")]
        return ["typora", "--enable-wayland-ime", *files], cwd, False

    # 6.5. Media players launched with file/URL arguments (avoid .desktop stripping args)
    if cls_lower in {"mpv", "vlc"} and len(cmdline) > 1 and shutil.which(Path(cmdline[0]).name):
        exe_name = Path(cmdline[0]).name
        resolved_args: list[str] = []
        for arg in cmdline[1:]:
            if not arg.startswith("-") and "://" not in arg and cwd and not os.path.isabs(arg):
                candidate_path = Path(cwd) / arg
                if candidate_path.exists():
                    resolved_args.append(str(candidate_path))
                    continue
            resolved_args.append(arg)
        return [exe_name, *resolved_args], cwd, False

    # 7. .desktop StartupWMClass lookup
    for key in (cls_lower, init_lower):
        if key in desktop_map:
            cmd = desktop_map[key]
            if shutil.which(cmd[0]) or os.path.isabs(cmd[0]):
                return cmd, cwd, False

    # 8. Raw cmdline fallback (strip internal chromium/electron flags)
    if cmdline:
        clean = [a for a in cmdline if not a.startswith("--type=")]
        exe_name = Path(clean[0]).name
        if shutil.which(exe_name):
            clean[0] = exe_name
            return clean, cwd, False
        if os.path.isabs(clean[0]) and os.access(clean[0], os.X_OK):
            return clean, cwd, False

    return [], cwd, False


def save_session(force: bool = False, allow_empty: bool = False) -> int:
    if not force:
        if not is_session_active():
            return 0
        if is_restoring():
            return 0

    clients = hyprctl_json("clients")
    workspaces = hyprctl_json("workspaces")
    monitors = hyprctl_json("monitors")
    active_ws = hyprctl_json("activeworkspace")
    if clients is None or workspaces is None or monitors is None:
        return 1

    monitor_by_id = {int(m["id"]): m["name"] for m in monitors if "id" in m and "name" in m}
    desktop_map = load_desktop_wmclass_map()
    children_map = build_proc_children_map()

    saved_windows: list[dict[str, Any]] = []
    pid_cmd_counts: dict[tuple[int, tuple[str, ...]], int] = {}

    for c in clients:
        if not c.get("mapped"):
            continue
        ws = c.get("workspace") or {}
        ws_id = int(ws.get("id") or 0)
        ws_name = str(ws.get("name") or ws_id)
        if ws_id <= 0 or ws_name.startswith("special:"):
            continue

        cls = str(c.get("class") or "")
        init_cls = str(c.get("initialClass") or "")
        if cls.lower() in IGNORED_CLASSES or init_cls.lower() in IGNORED_CLASSES:
            continue

        cmd, cwd, single_instance = resolve_launch(c, desktop_map, children_map)
        if not cmd:
            continue

        pid = int(c.get("pid") or 0)
        pid_key = (pid, tuple(cmd))
        pid_cmd_counts[pid_key] = pid_cmd_counts.get(pid_key, 0) + 1

        mon_id = c.get("monitor")
        mon_name = monitor_by_id.get(int(mon_id), "") if mon_id is not None else ""

        saved_windows.append(
            {
                "class": cls,
                "initialClass": init_cls,
                "title": str(c.get("title") or ""),
                "initialTitle": str(c.get("initialTitle") or ""),
                "workspaceId": ws_id,
                "workspaceName": ws_name,
                "monitor": mon_name,
                "floating": bool(c.get("floating")),
                "pinned": bool(c.get("pinned")),
                "fullscreen": int(c.get("fullscreen") or 0),
                "fullscreenClient": int(c.get("fullscreenClient") or 0),
                "at": c.get("at") or [0, 0],
                "size": c.get("size") or [0, 0],
                "focusHistoryID": int(c["focusHistoryID"]) if c.get("focusHistoryID") is not None else 9999,
                "cmd": cmd,
                "cwd": cwd,
                "singleInstance": single_instance,
                "_pid": pid,
            }
        )

    # Any PID that owns multiple windows sharing the same command must be launched once.
    for w in saved_windows:
        pid_key = (w.pop("_pid"), tuple(w["cmd"]))
        if pid_cmd_counts.get(pid_key, 0) > 1:
            w["singleInstance"] = True

    saved_windows.sort(key=lambda w: (w["workspaceId"], w["focusHistoryID"]))

    saved_workspaces = [
        {
            "id": int(ws["id"]),
            "name": str(ws.get("name") or ws["id"]),
            "monitor": str(ws.get("monitor") or ""),
        }
        for ws in workspaces
        if int(ws.get("id") or 0) > 0 and not str(ws.get("name") or "").startswith("special:")
    ]
    saved_workspaces.sort(key=lambda ws: ws["id"])

    saved_monitors = [
        {
            "name": str(m["name"]),
            "activeWorkspaceId": int((m.get("activeWorkspace") or {}).get("id") or 1),
            "focused": bool(m.get("focused")),
        }
        for m in monitors
        if not m.get("disabled") and m.get("name")
    ]

    if not saved_windows and not allow_empty and SESSION_FILE.exists():
        # Keep existing non-empty session if nothing restorable is currently open,
        # unless explicitly allowed. Still update workspaces if no windows were saved previously.
        try:
            existing = json.loads(SESSION_FILE.read_text(encoding="utf-8"))
            if existing.get("windows"):
                return 0
        except (OSError, ValueError):
            pass

    payload = {
        "version": 1,
        "savedAt": time.time(),
        "activeWorkspaceId": int(active_ws.get("id") or 1) if isinstance(active_ws, dict) else 1,
        "monitors": saved_monitors,
        "workspaces": saved_workspaces,
        "windows": saved_windows,
    }

    STATE_DIR.mkdir(parents=True, exist_ok=True)
    if SESSION_FILE.exists():
        try:
            existing = json.loads(SESSION_FILE.read_text(encoding="utf-8"))
            if existing.get("windows"):
                BACKUP_FILE.write_text(SESSION_FILE.read_text(encoding="utf-8"), encoding="utf-8")
        except (OSError, ValueError):
            pass

    tmp = SESSION_FILE.with_suffix(".tmp")
    tmp.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    tmp.replace(SESSION_FILE)
    return 0


def build_exec_command(cmd: list[str]) -> str:
    quoted = " ".join(shlex.quote(part) for part in cmd)
    if shutil.which("uwsm-app"):
        quoted = f"uwsm-app -- {quoted}"
    return quoted


def launch_window(cmd: list[str], win: dict[str, Any] | None = None) -> bool:
    cmd_str = build_exec_command(cmd)
    if win is None:
        return hyprctl_eval(f"hl.exec_cmd({lua_str(cmd_str)})")

    ws_id = int(win.get("workspaceId") or 1)
    rule_parts = [f"workspace = {lua_str(f'{ws_id} silent')}"]
    if win.get("floating"):
        w, h = win.get("size") or [0, 0]
        x, y = win.get("at") or [0, 0]
        rule_parts.append("float = true")
        if w > 0 and h > 0:
            rule_parts.append(f"size = {lua_str(f'{int(w)} {int(h)}')}")
        rule_parts.append(f"move = {lua_str(f'{int(x)} {int(y)}')}")
    return hyprctl_eval(f"hl.exec_cmd({lua_str(cmd_str)}, {{ {', '.join(rule_parts)} }})")


def title_score(saved_title: str, live_title: str) -> int:
    s = saved_title.strip().lower()
    l = live_title.strip().lower()
    if not s or not l:
        return 0
    if s == l:
        return 100
    # Ignore leading unread notification counts like "(2) WhatsApp - Ardia" vs "(1) WhatsApp - Ardia"
    s_clean = re.sub(r"^\(\d+\)\s*", "", s)
    l_clean = re.sub(r"^\(\d+\)\s*", "", l)
    if s_clean == l_clean and s_clean:
        return 95
    if s_clean in l_clean or l_clean in s_clean:
        return 75
    s_tokens = set(re.findall(r"\w{3,}", s_clean))
    l_tokens = set(re.findall(r"\w{3,}", l_clean))
    if not s_tokens or not l_tokens:
        return 0
    overlap = len(s_tokens & l_tokens)
    return overlap * 10


def class_key(entry: dict[str, Any]) -> str:
    return (entry.get("class") or entry.get("initialClass") or "").strip().lower()


def apply_window_state(addr: str, target: dict[str, Any], current: dict[str, Any]) -> None:
    lua_lines = [
        "local w",
        f"for _, item in ipairs(hl.get_windows()) do if item.address == {lua_str(addr)} then w = item; break end end",
        "if not w then return end",
    ]
    target_ws = int(target["workspaceId"])
    cur_ws = int((current.get("workspace") or {}).get("id") or 0)
    if target_ws > 0 and cur_ws != target_ws:
        lua_lines.append(f"hl.dispatch(hl.dsp.window.move({{ workspace = {target_ws}, follow = false, window = w }}))")

    want_float = bool(target.get("floating"))
    is_float = bool(current.get("floating"))
    if want_float and not is_float:
        lua_lines.append('hl.dispatch(hl.dsp.window.float({ action = "set", window = w }))')
    elif not want_float and is_float:
        lua_lines.append('hl.dispatch(hl.dsp.window.float({ action = "unset", window = w }))')

    if want_float:
        w, h = target.get("size") or [0, 0]
        x, y = target.get("at") or [0, 0]
        if w > 0 and h > 0:
            lua_lines.append(
                f"hl.dispatch(hl.dsp.window.resize({{ x = {int(w)}, y = {int(h)}, relative = false, window = w }}))"
            )
        lua_lines.append(
            f"hl.dispatch(hl.dsp.window.move({{ x = {int(x)}, y = {int(y)}, relative = false, window = w }}))"
        )

    want_pin = bool(target.get("pinned"))
    is_pin = bool(current.get("pinned"))
    if want_pin != is_pin:
        lua_lines.append("hl.dispatch(hl.dsp.window.pin({ window = w }))")

    fs = int(target.get("fullscreen") or 0)
    fs_client = int(target.get("fullscreenClient") or 0)
    cur_fs = int(current.get("fullscreen") or 0)
    if fs > 0 and cur_fs != fs:
        lua_lines.append(
            f'hl.dispatch(hl.dsp.window.fullscreen_state({{ internal = {fs}, client = {fs_client}, action = "set", window = w }}))'
        )
    elif fs == 0 and cur_fs > 0:
        lua_lines.append(
            'hl.dispatch(hl.dsp.window.fullscreen_state({ internal = 0, client = 0, action = "unset", window = w }))'
        )

    if len(lua_lines) > 3:
        hyprctl_eval("\n".join(lua_lines))


def open_event_socket() -> socket.socket | None:
    runtime = os.environ.get("XDG_RUNTIME_DIR")
    sig = os.environ.get("HYPRLAND_INSTANCE_SIGNATURE")
    if not runtime or not sig:
        return None
    sock_path = Path(runtime) / "hypr" / sig / ".socket2.sock"
    if not sock_path.exists():
        return None
    sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    sock.settimeout(0.25)
    try:
        sock.connect(str(sock_path))
        return sock
    except OSError:
        sock.close()
        return None


def drain_socket_events(sock: socket.socket | None) -> bool:
    """Wait briefly for window-related events; return True if any arrived."""
    if sock is None:
        time.sleep(0.25)
        return True
    try:
        data = sock.recv(4096)
        if not data:
            return False
        text = data.decode("utf-8", errors="replace")
        return any(
            line.startswith(("openwindow>>", "windowtitlev2>>", "windowtitle>>"))
            for line in text.splitlines()
        )
    except TimeoutError:
        return False
    except OSError:
        time.sleep(0.25)
        return True


def restore_session(force: bool = False) -> int:
    if not force and DISABLED_FILE.exists():
        return 0
    if not SESSION_FILE.exists():
        return 0
    if is_restoring() and not force:
        return 0

    try:
        session = json.loads(SESSION_FILE.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return 1

    windows: list[dict[str, Any]] = session.get("windows") or []
    workspaces: list[dict[str, Any]] = session.get("workspaces") or []
    monitors: list[dict[str, Any]] = session.get("monitors") or []
    if not windows and not workspaces:
        return 0

    live_monitors = hyprctl_json("monitors") or []
    connected_monitors = {m["name"] for m in live_monitors if not m.get("disabled") and m.get("name")}
    live_clients = hyprctl_json("clients") or []
    pre_existing_addrs = {c["address"] for c in live_clients if "address" in c}
    pre_existing_classes = {
        (c.get("class") or c.get("initialClass") or "").strip().lower()
        for c in live_clients
        if c.get("mapped")
    }

    write_lock()
    sock: socket.socket | None = None
    try:
        log_event(f"restore start: {len(windows)} windows, {len(workspaces)} workspaces (force={force})")

        def sync_workspace_monitors() -> None:
            ws_lua: list[str] = []
            for ws in workspaces:
                mon = ws.get("monitor") or ""
                ws_id = int(ws.get("id") or 0)
                if ws_id > 0 and mon in connected_monitors:
                    ws_lua.append(
                        f"local ws = hl.get_workspace({ws_id}); "
                        f"if ws then hl.dispatch(hl.dsp.workspace.move({{ workspace = ws, monitor = {lua_str(mon)} }})) end"
                    )
            if ws_lua:
                hyprctl_eval("\n".join(ws_lua))

        # 1. Restore workspace -> monitor assignments for already-existing workspaces
        sync_workspace_monitors()

        # 2. Launch windows & build pending placement list
        pending: list[dict[str, Any]] = []
        launched_single_keys: set[str] = set()

        for win in windows:
            cmd = win.get("cmd") or []
            if not cmd:
                continue
            cls_k = class_key(win)
            is_single = bool(win.get("singleInstance"))

            if is_single:
                # Skip launching if user already opened this single-instance app
                if not force and cls_k in pre_existing_classes:
                    continue
                pending.append(dict(win))
                launch_key = f"{cls_k}:{shlex.join(cmd)}"
                if launch_key not in launched_single_keys:
                    launched_single_keys.add(launch_key)
                    log_event(f"launch single-instance: {shlex.join(cmd)}")
                    launch_window(cmd)
            else:
                pending.append(dict(win))
                log_event(f"launch ws={win.get('workspaceId')}: {shlex.join(cmd)}")
                launch_window(cmd, win=win)

        # 3. Match newly opened windows and re-evaluate titles as single-instance apps load
        sock = open_event_socket()
        matched: dict[str, dict[str, Any]] = {}  # addr -> assigned target dict
        start_time = time.monotonic()
        empty_since: float | None = None

        while time.monotonic() - start_time < RESTORE_TIMEOUT_SEC:
            clients = hyprctl_json("clients") or []
            new_clients = [
                c
                for c in clients
                if c.get("mapped") and c.get("address") not in pre_existing_addrs
            ]

            # Match any newly appeared unmatched windows
            for c in new_clients:
                addr = c["address"]
                if addr in matched:
                    continue
                c_cls = (c.get("class") or "").strip().lower()
                c_init = (c.get("initialClass") or "").strip().lower()
                candidates = [
                    (idx, p)
                    for idx, p in enumerate(pending)
                    if class_key(p) in {c_cls, c_init}
                    or (p.get("initialClass") or "").strip().lower() in {c_cls, c_init}
                ]
                if not candidates:
                    continue

                c_title = str(c.get("title") or "")
                best_idx, best_target = max(
                    candidates,
                    key=lambda item: (title_score(item[1].get("title", ""), c_title), -item[0]),
                )
                pending.pop(best_idx)
                matched[addr] = best_target
                apply_window_state(addr, best_target, c)

            # Re-check single-instance multi-window title updates (e.g. browser windows
            # that opened as "New Tab" and updated page titles a moment later).
            client_by_addr = {c["address"]: c for c in new_clients}
            matched_addrs = [a for a in matched if a in client_by_addr and matched[a].get("singleInstance")]
            for i, addr_a in enumerate(matched_addrs):
                for addr_b in matched_addrs[i + 1 :]:
                    t_a = matched[addr_a]
                    t_b = matched[addr_b]
                    if class_key(t_a) != class_key(t_b):
                        continue
                    if int(t_a["workspaceId"]) == int(t_b["workspaceId"]):
                        continue
                    live_a = str(client_by_addr[addr_a].get("title") or "")
                    live_b = str(client_by_addr[addr_b].get("title") or "")
                    cur_score = title_score(t_a.get("title", ""), live_a) + title_score(t_b.get("title", ""), live_b)
                    swap_score = title_score(t_b.get("title", ""), live_a) + title_score(t_a.get("title", ""), live_b)
                    if swap_score > cur_score + 20:
                        matched[addr_a], matched[addr_b] = t_b, t_a
                        apply_window_state(addr_a, t_b, client_by_addr[addr_a])
                        apply_window_state(addr_b, t_a, client_by_addr[addr_b])

            if not pending:
                if empty_since is None:
                    empty_since = time.monotonic()
                elif time.monotonic() - empty_since >= RESTORE_SETTLE_AFTER_EMPTY_SEC:
                    break
            else:
                empty_since = None

            drain_socket_events(sock)

        # 4. Re-apply workspace -> monitor assignments & restore active workspaces / focus
        sync_workspace_monitors()
        focus_lua: list[str] = []
        focused_mon: str | None = None
        for mon in monitors:
            name = mon.get("name") or ""
            ws_id = int(mon.get("activeWorkspaceId") or 0)
            if name in connected_monitors and ws_id > 0:
                focus_lua.append(f"hl.dispatch(hl.dsp.focus({{ monitor = {lua_str(name)} }}))")
                focus_lua.append(f"hl.dispatch(hl.dsp.focus({{ workspace = {ws_id} }}))")
                if mon.get("focused"):
                    focused_mon = name
        if focused_mon:
            focus_lua.append(f"hl.dispatch(hl.dsp.focus({{ monitor = {lua_str(focused_mon)} }}))")
        elif session.get("activeWorkspaceId"):
            focus_lua.append(f"hl.dispatch(hl.dsp.focus({{ workspace = {int(session['activeWorkspaceId'])} }}))")
        if focus_lua:
            hyprctl_eval("\n".join(focus_lua))
        log_event(f"restore finished: matched={len(matched)}, remaining_pending={len(pending)}")
    finally:
        if sock is not None:
            sock.close()
        clear_lock()

    return 0


def cmd_status() -> int:
    enabled = not DISABLED_FILE.exists()
    print(f"Auto-restore: {'enabled' if enabled else 'disabled'}")
    if not SESSION_FILE.exists():
        print(f"Saved session: none ({SESSION_FILE})")
        return 0
    try:
        data = json.loads(SESSION_FILE.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        print(f"Saved session: unreadable ({exc})")
        return 1
    saved_at = time.strftime("%Y-%m-%d %H:%M:%S", time.localtime(float(data.get("savedAt") or 0)))
    windows = data.get("windows") or []
    workspaces = data.get("workspaces") or []
    print(f"Session file: {SESSION_FILE}")
    print(f"Last saved: {saved_at}")
    print(f"Workspaces: {len(workspaces)}, Windows: {len(windows)}")
    for w in windows:
        cmd_str = shlex.join(w.get("cmd") or [])
        print(f"  - [ws {w.get('workspaceId')}] {w.get('class')} ({w.get('title')[:48]}) -> {cmd_str}")
    return 0


def main() -> int:
    parser = argparse.ArgumentParser(description="Hyprland auto window and workspace session manager")
    sub = parser.add_subparsers(dest="action", required=True)

    p_save = sub.add_parser("save", help="Save current windows and workspaces")
    p_save.add_argument("--force", action="store_true", help="Ignore restore lock and session-active guard")
    p_save.add_argument("--allow-empty", action="store_true", help="Allow overwriting non-empty session with 0 windows")

    p_restore = sub.add_parser("restore", help="Restore saved windows and workspaces")
    p_restore.add_argument("--force", action="store_true", help="Restore even if disabled or lock exists")

    sub.add_parser("status", help="Show saved session summary")
    sub.add_parser("clear", help="Delete saved session files")
    sub.add_parser("enable", help="Enable auto-restore on startup")
    sub.add_parser("disable", help="Disable auto-restore on startup")
    sub.add_parser("toggle", help="Toggle auto-restore on startup")

    args = parser.parse_args()
    if args.action == "save":
        return save_session(force=args.force, allow_empty=args.allow_empty)
    if args.action == "restore":
        return restore_session(force=args.force)
    if args.action == "status":
        return cmd_status()
    if args.action == "clear":
        SESSION_FILE.unlink(missing_ok=True)
        BACKUP_FILE.unlink(missing_ok=True)
        print("Cleared saved Hyprland session.")
        return 0
    if args.action == "enable":
        DISABLED_FILE.unlink(missing_ok=True)
        print("Hyprland auto-restore enabled.")
        return 0
    if args.action == "disable":
        STATE_DIR.mkdir(parents=True, exist_ok=True)
        DISABLED_FILE.touch()
        print("Hyprland auto-restore disabled.")
        return 0
    if args.action == "toggle":
        if DISABLED_FILE.exists():
            DISABLED_FILE.unlink(missing_ok=True)
            print("Hyprland auto-restore enabled.")
        else:
            STATE_DIR.mkdir(parents=True, exist_ok=True)
            DISABLED_FILE.touch()
            print("Hyprland auto-restore disabled.")
        return 0
    return 1


if __name__ == "__main__":
    sys.exit(main())
