{
  lib,
  config,
  inputs,
  ...
}:
let
  cfg = config.ai.claude-skills.humanizer;
in
{
  options.ai.claude-skills.humanizer = {
    enable = lib.mkEnableOption "Claude Code humanizer skill (from blader/humanizer)";
  };

  config = lib.mkIf cfg.enable {
    home.file =
      lib.genAttrs (map (dir: "${dir}/skills/humanizer/SKILL.md") config.ai.claude.configDirs)
        (_: {
          source = "${inputs.humanizer-skill}/SKILL.md";
        });

    verify.checks = [
      {
        type = "file";
        path = "~/.claude/skills/humanizer/SKILL.md";
        desc = "claude humanizer skill files";
      }
    ];
  };
}
