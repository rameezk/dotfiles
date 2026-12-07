{ lib, config, ... }:

let
  cfg = config.terminal.rex;
  rexBin = "/opt/homebrew/bin/rex";
in
{

  options.terminal.rex = {
    enable = lib.mkEnableOption "enable rex";

    configPath = lib.mkOption {
      type = lib.types.str;
      default = "${config.home.homeDirectory}/.config/dotfiles/modules/shell/rex/init.lua";
      description = "Absolute path to the live init.lua symlinked into ~/.config/rex.";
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

    xdg.configFile."rex/init.lua".source = config.lib.file.mkOutOfStoreSymlink cfg.configPath;

    home.activation.rexAgentSkill = lib.hm.dag.entryAfter [ "claudeSettings" ] (
      ''
        if [ -x ${rexBin} ]; then
          run ${rexBin} skill setup > /dev/null
      ''
      + lib.concatMapStrings (dir: ''
        run env CLAUDE_CONFIG_DIR="$HOME/${dir}" ${rexBin} skill setup --agent claude > /dev/null
      '') (lib.remove ".claude" config.ai.claude.configDirs)
      + ''
        fi
      ''
    );

    programs.fish.interactiveShellInit = lib.mkAfter ''
      if set -q REX_BIN_DIR
        fish_add_path --path --prepend --move $REX_BIN_DIR
      end
    '';
  };

}
