{ lib, ... }:
{
  imports = [
    ./agent-browser.nix
    ./docx.nix
    ./drawio.nix
    ./herdr.nix
    ./humanizer.nix
    ./mermaid.nix
  ];

  options.ai.claude-skills = {
    enable = lib.mkEnableOption "install Claude Code skills from anthropics/skills";
  };
}
