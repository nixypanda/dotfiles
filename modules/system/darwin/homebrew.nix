# Homebrew casks shared by the Macs.
{
  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = true;
      cleanup = "zap";
      upgrade = true;
    };
    casks = [
      "google-chrome"
      "docker-desktop"
      "zoom"
      "protonvpn"
      "stremio"
      "steipete/tap/codexbar"
      "colemak-dh"
      "obsidian"
      "vorssaint"
    ];
    masApps = {
      Primuse = 6761675450;
      Xcode = 497799835;
    };
  };
}
