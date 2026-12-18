{
  lib,
  config,
  pkgs,
  ...
}:
let
  cfg = config.macos.window-management.aerospace;

  check-secure-input = pkgs.writeShellScriptBin "check-secure-input" ''
    pid=$(ioreg -l -w 0 | ${pkgs.gnugrep}/bin/grep -o 'kCGSSessionSecureInputPID"=[0-9]*' | head -1 | ${pkgs.gnugrep}/bin/grep -o '[0-9]*')

    if [ -z "$pid" ]; then
      echo "[ok] Secure Input is not active"
      exit 0
    fi

    proc=$(ps -p "$pid" -o comm= 2>/dev/null)

    if [ -z "$proc" ]; then
      echo "[!!] Secure Input is held by PID $pid, which is no longer running (orphaned lock)"
      echo
      echo "     Not clearable from the CLI. To fix:"
      echo "       1. Lock 1Password, then click into its field and unlock by typing"
      echo "          (steals the lock from the dead process and releases it cleanly)"
      echo "       2. If that fails: lock screen (ctrl+cmd+q) and back in, or log out"
      exit 1
    fi

    name=$(basename "$proc")

    if [ "$name" = loginwindow ]; then
      echo "[!!] Secure Input is held by loginwindow (PID $pid) - the macOS lock-screen leak"
      echo
      echo "     Not clearable from the CLI. To fix:"
      echo "       1. Lock 1Password, then click into its field and unlock by typing"
      echo "          (steals the lock from loginwindow and releases it cleanly)"
      echo "       2. If that fails: log out and back in"
      exit 1
    fi

    echo "[!!] Secure Input is held by: $name (PID $pid)"
    echo "     $proc"
    echo
    printf '     Quit %s to release Secure Input? [y/N] ' "$name"
    read -r answer
    case "$answer" in
      y | Y)
        kill "$pid"
        echo "[..] Sent quit to $name. Re-run 'check-secure-input' to confirm it cleared."
        ;;
      *)
        echo "[..] Left it running. Quit $name yourself to release Secure Input."
        ;;
    esac
  '';

  helium-profile = pkgs.writeShellScriptBin "helium-profile" ''
    name="$1"
    aerospace="/opt/homebrew/bin/aerospace"

    win=$("$aerospace" list-windows --all --format '%{window-id}|%{window-title}' \
      | ${pkgs.gnugrep}/bin/grep -F "Helium – $name" \
      | head -n1 | cut -d'|' -f1 | tr -d '[:space:]')
    if [ -n "$win" ]; then
      exec "$aerospace" focus --window-id "$win"
    fi

    state="$HOME/Library/Application Support/net.imput.helium/Local State"
    dir=$(${pkgs.jq}/bin/jq -r --arg n "$name" \
      '.profile.info_cache | to_entries[] | select(.value.name == $n) | .key' \
      "$state" | head -n1)
    if [ -z "$dir" ]; then
      dir="$name"
    fi
    exec /usr/bin/open -n -a /Applications/Helium.app --args --profile-directory="$dir"
  '';

  aerospace-center-toggle = pkgs.writeShellScriptBin "aerospace-center-toggle" ''
    set -euo pipefail

    aerospace=/opt/homebrew/bin/aerospace

    layout=$("$aerospace" list-windows --focused --format '%{window-layout}')

    if [ "$layout" = floating ]; then
      exec "$aerospace" layout tiling
    fi

    "$aerospace" layout floating

    exec /usr/bin/osascript -l JavaScript - > /dev/null <<'EOF'
    ObjC.import("AppKit");
    const maxWidth = 1920;
    const gap = 10;
    const proc = Application("System Events").processes.whose({ frontmost: true })[0];
    const win = proc.windows[0];
    const [wx, wy] = win.position();
    const [ww, wh] = win.size();
    const cx = wx + ww / 2;
    const cy = wy + wh / 2;
    const screens = $.NSScreen.screens;
    const primaryHeight = screens.objectAtIndex(0).frame.size.height;
    let target = null;
    for (let i = 0; i < screens.count; i++) {
      const s = screens.objectAtIndex(i);
      const f = s.frame;
      const top = primaryHeight - (f.origin.y + f.size.height);
      if (cx >= f.origin.x && cx < f.origin.x + f.size.width && cy >= top && cy < top + f.size.height) {
        target = s;
        break;
      }
    }
    if (!target) target = $.NSScreen.mainScreen;
    const v = target.visibleFrame;
    const vTop = primaryHeight - (v.origin.y + v.size.height);
    const width = Math.min(maxWidth, v.size.width - 2 * gap);
    const height = v.size.height - 2 * gap;
    win.position = [Math.round(v.origin.x + (v.size.width - width) / 2), Math.round(vTop + gap)];
    win.size = [Math.round(width), Math.round(height)];
    EOF
  '';
in
{
  options.macos.window-management.aerospace = {
    enable = lib.mkEnableOption "enable aerospace";
  };

  config = lib.mkIf cfg.enable {
    home.packages = [
      check-secure-input
      aerospace-center-toggle
    ];

    xdg.configFile."aerospace/aerospace.toml".onChange = ''
      if /usr/bin/pgrep -xq AeroSpace; then
        /opt/homebrew/bin/aerospace reload-config || true
      fi
    '';

    xdg.configFile."aerospace/aerospace.toml".text = # toml
      ''
        config-version = 2

        after-login-command = []
        after-startup-command = []

        start-at-login = true

        persistent-workspaces = ['1', '2', '3', '4', '5', '6', '7', '8', '9']

        enable-normalization-flatten-containers = true
        enable-normalization-opposite-orientation-for-nested-containers = true

        automatically-unhide-macos-hidden-apps = true

        accordion-padding = 30

        default-root-container-layout = 'tiles'
        default-root-container-orientation = 'auto'

        key-mapping.preset = 'qwerty'

        on-focused-monitor-changed = ['move-mouse monitor-lazy-center']
        on-focus-changed = 'move-mouse window-lazy-center'

        [gaps]
        inner.horizontal = 10
        inner.vertical =   10
        outer.left =       10
        outer.bottom =     10
        outer.top =        10
        outer.right =      10

        [workspace-to-monitor-force-assignment]
        8 = 'built-in'
        9 = 'built-in'

        [mode.main.binding]
        ctrl-alt-cmd-h = 'focus left'
        ctrl-alt-cmd-j = 'focus down'
        ctrl-alt-cmd-k = 'focus up'
        ctrl-alt-cmd-l = 'focus right'

        ctrl-alt-cmd-shift-h = 'move left'
        ctrl-alt-cmd-shift-j = 'move down'
        ctrl-alt-cmd-shift-k = 'move up'
        ctrl-alt-cmd-shift-l = 'move right'

        ctrl-alt-cmd-1 = 'workspace 1'
        ctrl-alt-cmd-2 = 'workspace 2'
        ctrl-alt-cmd-3 = 'workspace 3'
        ctrl-alt-cmd-4 = 'workspace 4'
        ctrl-alt-cmd-5 = 'workspace 5'
        ctrl-alt-cmd-6 = 'workspace 6'
        ctrl-alt-cmd-7 = 'workspace 7'
        ctrl-alt-cmd-8 = 'workspace 8'
        ctrl-alt-cmd-9 = 'workspace 9'

        ctrl-alt-cmd-shift-1 = 'move-node-to-workspace 1'
        ctrl-alt-cmd-shift-2 = 'move-node-to-workspace 2'
        ctrl-alt-cmd-shift-3 = 'move-node-to-workspace 3'
        ctrl-alt-cmd-shift-4 = 'move-node-to-workspace 4'
        ctrl-alt-cmd-shift-5 = 'move-node-to-workspace 5'
        ctrl-alt-cmd-shift-6 = 'move-node-to-workspace 6'
        ctrl-alt-cmd-shift-7 = 'move-node-to-workspace 7'
        ctrl-alt-cmd-shift-8 = 'move-node-to-workspace 8'
        ctrl-alt-cmd-shift-9 = 'move-node-to-workspace 9'

        ctrl-alt-cmd-g = 'workspace-back-and-forth'
        ctrl-alt-cmd-tab = 'move-workspace-to-monitor --wrap-around next'
        ctrl-alt-cmd-f = 'fullscreen'
        ctrl-alt-cmd-w = 'layout tiles accordion'
        ctrl-alt-cmd-p = 'exec-and-forget ${aerospace-center-toggle}/bin/aerospace-center-toggle'
        ctrl-alt-cmd-b = 'flatten-workspace-tree'
        ctrl-alt-cmd-minus = 'resize smart -50'
        ctrl-alt-cmd-equal = 'resize smart +50'
        ctrl-alt-cmd-0 = 'balance-sizes'
        ctrl-alt-cmd-slash = 'layout tiles horizontal vertical'
        ctrl-alt-cmd-semicolon = 'mode manage'
        ctrl-alt-cmd-space = 'mode launch'
        ctrl-alt-cmd-shift-f13 = 'exec-and-forget /usr/bin/shortcuts run "Toggle Key Lights"'
        ctrl-alt-cmd-shift-f14 = 'exec-and-forget open -a ScreenSaverEngine'

        [mode.manage.binding]
        ctrl-alt-cmd-h = ['join-with left', 'mode main']
        ctrl-alt-cmd-j = ['join-with down', 'mode main']
        ctrl-alt-cmd-k = ['join-with up', 'mode main']
        ctrl-alt-cmd-l = ['join-with right', 'mode main']
        r = ['reload-config', 'mode main']
        esc = 'mode main'

        [mode.launch.binding]
        a = ['exec-and-forget open -a Claude', 'mode main']
        b = 'mode browser'
        c = ['exec-and-forget open -a "Microsoft Teams"', 'mode main']
        e = ['exec-and-forget open -a "IntelliJ IDEA"', 'mode main']
        l = ['exec-and-forget open -a Todoist', 'mode main']
        n = ['exec-and-forget open -a Obsidian', 'mode main']
        o = ['exec-and-forget open -a "Microsoft Outlook"', 'mode main']
        s = ['exec-and-forget open -a Slack', 'mode main']
        t = ['exec-and-forget open -a Rex', 'mode main']
        esc = 'mode main'

        [mode.browser.binding]
        e = ['exec-and-forget ${helium-profile}/bin/helium-profile EE', 'mode main']
        p = ['exec-and-forget ${helium-profile}/bin/helium-profile Personal', 'mode main']
        esc = 'mode main'

        [[on-window-detected]]
        if.app-id = 'com.apple.systempreferences'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'com.1password.1password'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'org.pqrs.Karabiner-Elements.Settings'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'com.apple.calculator'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'com.apple.ActivityMonitor'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'com.microsoft.teams2'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'rocks.koreader'
        run = 'layout floating'

        [[on-window-detected]]
        if.app-id = 'net.imput.helium'
        run = 'layout tiling'

        [[on-window-detected]]
        if.app-id = 'dev.rameezkhan.hud'
        run = 'move-node-to-workspace 8'
      '';
  };
}
