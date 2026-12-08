{
  lib,
  config,
  pkgs,
  ...
}:

let
  cfg = config.terminal.rex;
  rexBin = "/opt/homebrew/bin/rex";
  luaFiles = [
    "init.lua"
    "worktree.lua"
    "links.lua"
  ];
in
{

  options.terminal.rex = {
    enable = lib.mkEnableOption "enable rex";

    configDir = lib.mkOption {
      type = lib.types.str;
      default = "${config.home.homeDirectory}/.config/dotfiles/modules/shell/rex";
      description = "Absolute path to the live directory whose Lua files are symlinked into ~/.config/rex.";
    };
  };

  config = lib.mkIf cfg.enable {

    verify.checks = [
      {
        type = "command";
        name = "rex";
        desc = "Rex terminal";
      }
      {
        type = "file";
        path = "~/.config/rex/init.lua";
        desc = "rex config";
      }
      {
        type = "file";
        path = "~/.claude/skills/rex/SKILL.md";
        desc = "rex agent skill";
      }
    ];

    xdg.configFile = lib.listToAttrs (
      map (
        file:
        lib.nameValuePair "rex/${file}" {
          source = config.lib.file.mkOutOfStoreSymlink "${cfg.configDir}/${file}";
        }
      ) luaFiles
    );

    home.activation.rexAgentSkill = lib.hm.dag.entryAfter [ "claudeSettings" ] (
      ''
        if [ -x ${rexBin} ]; then
          run ${rexBin} skill setup --session-naming=false > /dev/null
      ''
      + lib.concatMapStrings (dir: ''
        run env CLAUDE_CONFIG_DIR="$HOME/${dir}" ${rexBin} skill setup --agent claude --session-naming=false > /dev/null
      '') (lib.remove ".claude" config.ai.claude.configDirs)
      + ''
        fi
      ''
    );

    targets.darwin.defaults = lib.mkIf pkgs.stdenv.isDarwin {
      "com.superlogical.rex" = {
        "rex.agents.names-sessions" = false;
        "Workspace.hiddenPaneButtons" = [
          "close"
          "float"
          "minimize"
          "splitDown"
          "splitRight"
          "zoom"
        ];
      };
    };

    programs.fish.interactiveShellInit = lib.mkAfter ''
      if set -q REX_BIN_DIR
        fish_add_path --path --prepend --move $REX_BIN_DIR
      end
    '';
  };

}
