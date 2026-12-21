{
  lib,
  pkgs,
  colorscheme,
  ...
}:
{
  home.packages =
    with pkgs;
    [
      dig
      ouch-rar # unzip, py7zr
      qpdf
      kondo

      # Better alternatives
      bottom # top
      fd # find
      ripgrep # grep
      tokei # cloc, sloc, etc
      hyperfine # benchmarking (time)
      yazi

      # Structured data
      jc
      jaq # jq

      # Nix related
      nix-forecast
      age
      agenix

      # Document conversion
      pandoc
      msoffcrypto-tool
    ]
    ++ lib.optionals stdenv.hostPlatform.isDarwin [
      # Rivendell runs Home Manager as a NixOS module, so it needs no CLI.
      home-manager
      nowplaying-cli # Custom source tracks macOS 15.4+ compatibility fixes.
    ]
    ++ lib.optionals stdenv.hostPlatform.isLinux [
      # USB tooling
      usbutils
      usb-modeswitch
    ];

  programs = {
    carapace = {
      enable = true;

      enableNushellIntegration = true;
    };
    zoxide = {
      enable = true;
      enableNushellIntegration = true;
    };
    starship = {
      enable = true;
      enableNushellIntegration = true;
    };
    atuin = {
      enable = true;
      enableNushellIntegration = true;
      settings = {
        auto_sync = false;
        update_check = false;
        search_mode = "fuzzy";
        history_filter = [ "shit" ];
      };
    };
    bat = {
      enable = true;
      config = {
        theme-dark = "${colorscheme.bat-name-dark}";
        theme-light = "${colorscheme.bat-name-light}";
      };
    };
    direnv = {
      enable = true;
      enableNushellIntegration = true;
      nix-direnv.enable = true;
    };
  };
}
