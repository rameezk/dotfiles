{
  pkgs,
  lib,
  config,
  ...
}:
let
  cfg = config.ai.claude;
  jq = lib.getExe pkgs.jq;
  json = pkgs.formats.json { };

  stateFile = dir: if dir == ".claude" then "$HOME/.claude.json" else "$HOME/${dir}/.claude.json";

  mcpServersFor =
    dir:
    json.generate "claude-mcp-servers.json" (
      lib.mapAttrs (_: server: removeAttrs server [ "configDirs" ]) (
        lib.filterAttrs (_: server: lib.elem dir server.configDirs) cfg.mcpServers
      )
    );

  mergeMcpServers = dir: ''
    claudeState="${stateFile dir}"
    claudeStateCurrent='{}'
    if [ -s "$claudeState" ]; then
      claudeStateCurrent="$(cat "$claudeState")"
    fi
    mkdir -p "$(dirname "$claudeState")"
    claudeStateTmp="$(mktemp "$claudeState.XXXXXX")"
    if printf '%s' "$claudeStateCurrent" | ${jq} --slurpfile servers ${mcpServersFor dir} '.mcpServers = $servers[0]' > "$claudeStateTmp"; then
      if ! cmp -s "$claudeStateTmp" "$claudeState"; then
        run chmod 600 "$claudeStateTmp"
        run mv "$claudeStateTmp" "$claudeState"
      fi
    else
      warnEcho "Could not set managed MCP servers in $claudeState; leaving it unchanged"
    fi
    rm -f "$claudeStateTmp"
  '';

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
      lib.escapeShellArgs ([ cfg.managedSettings ] ++ cfg.extraManagedSettings)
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

    mcpServers = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule {
          freeformType = json.type;
          options.configDirs = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = cfg.configDirs;
            defaultText = lib.literalExpression "config.ai.claude.configDirs";
            description = "Config directories whose Claude Code gets this server. The other attributes are the server's definition, as in `claude mcp add-json`.";
          };
        }
      );
      default = { };
      example = lib.literalExpression ''
        {
          context7 = {
            type = "stdio";
            command = lib.getExe pkgs.context7-mcp;
          };
        }
      '';
      description = "User-scope MCP servers. On activation they replace the mcpServers of each config directory's state file, so servers added with `claude mcp add -s user` are removed. Project-scope servers are not touched.";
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

    home.activation.claudeMcpServers = lib.hm.dag.entryAfter [ "linkGeneration" ] (
      lib.concatMapStrings mergeMcpServers cfg.configDirs
    );
  };
}
