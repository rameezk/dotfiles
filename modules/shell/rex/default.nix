{ lib, config, ... }:

let
  cfg = config.terminal.rex;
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
    ];

    xdg.configFile."rex/init.lua".source = config.lib.file.mkOutOfStoreSymlink cfg.configPath;

    programs.fish.interactiveShellInit = lib.mkAfter ''
      if set -q REX_BIN_DIR
        fish_add_path --path --prepend --move $REX_BIN_DIR
      end
    '';
  };

}
