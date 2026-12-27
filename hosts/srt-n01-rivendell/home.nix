{ osConfig, ... }:
{
  imports = [
    ../../modules/home/ax53.nix
    ../../modules/home/cli.nix
    ../../modules/home/env.nix
    ../../modules/home/git.nix
    ../../modules/home/hledger.nix
    ../../modules/home/nu
    ../../modules/home/nvim/minimal.nix
    ../../modules/home/theme.nix
  ];

  home = {
    homeDirectory = "/home/nixypanda";
    username = "nixypanda";
    stateVersion = "25.11";
  };

  xdg.configFile."ax53/config.json".text = builtins.toJSON {
    password_command = [
      "cat"
      osConfig.age.secrets.ax53Password.path
    ];
  };
}
