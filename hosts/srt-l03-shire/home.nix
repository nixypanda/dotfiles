{
  lib,
  pkgs,
  codect,
  co-installer,
  ...
}:
{
  home = {
    homeDirectory = "/Users/nixypanda";
    username = "nixypanda";
    stateVersion = "25.11";
    packages = with pkgs; [
      bitwarden-desktop
      nerd-fonts.hack
      # Mac-only; not expected to build on Linux.
      codect.packages.${pkgs.stdenv.hostPlatform.system}.default
      # Its LaunchAgent is managed by `co-installer setup`, not Home Manager.
      co-installer.packages.${pkgs.stdenv.hostPlatform.system}.default
    ];
  };

  nixpkgs.config = {
    allowUnfreePredicate =
      pkg:
      builtins.elem (lib.getName pkg) [
        "claude-code"
        "firefox-bin"
        "firefox-bin-unwrapped"
        "okta-browser-plugin"
        "ouch"
      ];
  };

  imports = [
    ../../modules/home/agent-secrets
    ../../modules/home/ax53.nix
    ../../modules/home/claude
    ../../modules/home/cli.nix
    ../../modules/home/codex.nix
    ../../modules/home/env.nix
    ../../modules/home/firefox
    ../../modules/home/git.nix
    ../../modules/home/hledger.nix
    ../../modules/home/hledger-sync
    ../../modules/home/homelab-backup
    ../../modules/home/nu
    ../../modules/home/nvim
    ../../modules/home/opencode
    ../../modules/home/programming.nix
    ../../modules/home/rex
    ../../modules/home/rumdl
    ../../modules/home/theme.nix
    ../../modules/home/vale
  ];

  xdg.configFile = {
    "nix/nix.conf".text = ''
      experimental-features = nix-command flakes
    '';
    # Unlike `bw`, the login keychain does not ask for a password on every run.
    # Create the item with `security add-generic-password -U -a admin -s ax53 -w`.
    "ax53/config.json".text = builtins.toJSON {
      password_command = [
        "/usr/bin/security"
        "find-generic-password"
        "-a"
        "admin"
        "-s"
        "ax53"
        "-w"
      ];
    };
  };
}
