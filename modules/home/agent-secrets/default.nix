{ config, pkgs, ... }:
let
  inherit (config.xdg) configHome;
in
{
  home = {
    packages = with pkgs; [
      aac
      # `aac listen` finds `bw` on PATH to read the vault.
      bitwarden-cli
    ];

    file = {
      "${configHome}/claude/skills/agent-secrets".source = ./skill;
      "${configHome}/claude-bh/skills/agent-secrets".source = ./skill;
      # Codex and OpenCode both discover user skills here.
      ".agents/skills/agent-secrets".source = ./skill;
    };
  };
}
