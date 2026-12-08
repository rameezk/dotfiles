{
  pkgs,
  lib,
  config,
  ...
}:
let
  cfg = config.ai.claude;
  jq = lib.getExe pkgs.jq;

  pluginSettings = pkgs.writeText "claude-plugin-settings.json" (
    builtins.toJSON {
      env.CLAUDE_CODE_PLUGIN_DIRS = "${./mods/profile-band}";
    }
  );

  mergeSettings = dir: ''
    claudeDir="$HOME/${dir}"
    claudeSettings="$claudeDir/settings.json"
    claudeSettingsCurrent='{}'
    if [ -s "$claudeSettings" ]; then
      claudeSettingsCurrent="$(cat "$claudeSettings")"
    fi
    mkdir -p "$claudeDir"
    claudeSettingsTmp="$(mktemp "$claudeDir/.settings.json.XXXXXX")"
    if printf '%s' "$claudeSettingsCurrent" | ${jq} -s 'reduce .[] as $layer ({}; . * $layer)' - ${
      lib.escapeShellArgs ([ cfg.managedSettings ] ++ cfg.extraManagedSettings ++ [ pluginSettings ])
    } > "$claudeSettingsTmp"; then
      if ! cmp -s "$claudeSettingsTmp" "$claudeSettings"; then
        run chmod 644 "$claudeSettingsTmp"
        run mv "$claudeSettingsTmp" "$claudeSettings"
      fi
    else
      warnEcho "Could not merge managed Claude settings into $claudeSettings; leaving it unchanged"
    fi
    rm -f "$claudeSettingsTmp"
  '';
in
{
  options.ai.claude = {
    enable = lib.mkEnableOption "Claude Code managed user settings merged into each Claude config directory's settings.json";

    configDirs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ".claude" ];
      example = [
        ".claude"
        ".claude-work"
      ];
      description = "Claude Code config directories, relative to $HOME, that receive the managed settings, keybindings, instructions and skills. Extra entries are used via CLAUDE_CONFIG_DIR.";
    };

    managedSettings = lib.mkOption {
      type = lib.types.path;
      default = ./settings.json;
      description = "JSON file whose keys are deep-merged over each config directory's settings.json on activation. Keys not listed here stay under Claude Code's control.";
    };

    extraManagedSettings = lib.mkOption {
      type = lib.types.listOf lib.types.path;
      default = [ ];
      description = "Further JSON files deep-merged after managedSettings, in order, letting other modules contribute settings such as hooks.";
    };

    statusLineExtra = lib.mkOption {
      type = lib.types.lines;
      default = "";
      description = "Shell appended to the status line script. It runs with the status line JSON in $input.";
    };
  };

  config = lib.mkIf cfg.enable {
    verify.checks = map (dir: {
      type = "file";
      path = "~/${dir}/settings.json";
      desc = "claude code user settings (${dir})";
    }) cfg.configDirs;

    home.file = lib.mkMerge [
      (lib.genAttrs (map (dir: "${dir}/keybindings.json") cfg.configDirs) (_: {
        source = ./keybindings.json;
      }))
      {
        ".claude/statusline-command.sh" = {
          source = pkgs.writeText "statusline-command.sh" (
            builtins.readFile ./statusline-command.sh + cfg.statusLineExtra
          );
          force = true;
        };
      }
    ];

    home.activation.claudeSettings = lib.hm.dag.entryAfter [ "linkGeneration" ] (
      lib.concatMapStrings mergeSettings cfg.configDirs
    );
  };
}
