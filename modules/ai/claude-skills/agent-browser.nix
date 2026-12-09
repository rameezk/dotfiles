{
  lib,
  config,
  pkgs,
  ...
}:
let
  cfg = config.ai.claude-skills.agent-browser;
in
{
  options.ai.claude-skills.agent-browser = {
    enable = lib.mkEnableOption "agent-browser CLI and its Claude Code skill (from vercel-labs/agent-browser)";
  };

  config = lib.mkIf cfg.enable {
    home.packages = [ pkgs.agent-browser ];

    home.file =
      lib.genAttrs (map (dir: "${dir}/skills/agent-browser") config.ai.claude.configDirs)
        (_: {
          source = "${pkgs.agent-browser}/skills/agent-browser";
        });

    verify.checks = [
      {
        type = "file";
        path = "~/.claude/skills/agent-browser/SKILL.md";
        desc = "claude agent-browser skill files";
      }
      {
        type = "command";
        name = "agent-browser";
        desc = "agent-browser CLI";
      }
    ];
  };
}
