{
  config,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (paths) mediaRoot;
  torrentRoot = paths.downloads.torrents;
  inherit (import ../shared/lib.nix { inherit lib; }) mkBackgroundLimits;
  ports = config.homelab.services;
  mediaUnlinked = import ./media-unlinked.nix { inherit mediaRoot pkgs; };
in
{
  homelab.mediaServices = [
    "qbittorrent"
    "qui"
  ];

  age.secrets.qbittorrentPassword = {
    file = ../secrets/qbittorrent-password.age;
    group = "arr-secrets";
    mode = "0440";
    owner = "root";
  };

  nixarr.qbittorrent = {
    enable = true;
    openFirewall = true;
    webuiPort = ports.qbittorrent.webui;
    peerPort = ports.qbittorrent.peer;
    extraConfig = {
      BitTorrent = {
        "Session\\DefaultSavePath" = "${torrentRoot}/complete";
        "Session\\GlobalMaxRatio" = 2;
        "Session\\GlobalMaxSeedingMinutes" = 7 * 24 * 60;
        # Assumes imports finish before a limit is reached; anything not
        # imported by then is lost.
        "Session\\ShareLimitAction" = "RemoveWithContent";
        "Session\\ShareLimitsMode" = "MatchAny";
        "Session\\TempPath" = "${torrentRoot}/incomplete";
        "Session\\TempPathEnabled" = true;
      };
      LegalNotice.Accepted = true;
      Preferences = {
        "Downloads\\SavePath" = "${torrentRoot}/complete";
        "Downloads\\TempPath" = "${torrentRoot}/incomplete";
        "Downloads\\TempPathEnabled" = true;
        WebUI = {
          LocalHostAuth = false;
          # nixpkgs rewrites qBittorrent.conf on every start, so Web UI changes are lost.
          Username = "qbittorrent_admin";
          # One-way hash, safe in the Nix store. To regenerate it, see services/README.md.
          Password_PBKDF2 = "@ByteArray(oaZn1TWvluvmROj2WQSsbg==:ASs3XhI21VWkpP0EGEQRTBe97oJkUEvYkcS1zEiyuZb/+g7eZg3y+Q5LUzYsKwvlumNsj1lVWnHxL0Dosrc86w==)";
        };
      };
    };
  };

  # nixpkgs sets ProcSubset=pid, which hides the /proc entries Qt uses to detect a
  # stale lock file. After a crash or reboot, qBittorrent then assumes another
  # instance is running and exits 0, which Restart=on-failure ignores.
  systemd.services.qbittorrent.serviceConfig = {
    UMask = lib.mkForce "0002";
    PrivateUsers = lib.mkForce false;
    ProcSubset = lib.mkForce "all";

    Restart = "on-failure";
    RestartSec = 5;
  }
  // mkBackgroundLimits {
    memoryHigh = "1536M";
    memoryMax = "2G";
    slice = "background.slice";
  };

  # openFirewall only covers the Web UI.
  networking.firewall = {
    allowedTCPPorts = [ ports.qbittorrent.peer ];
    allowedUDPPorts = [ ports.qbittorrent.peer ];
  };

  environment.systemPackages = [ mediaUnlinked ];

  systemd.tmpfiles.rules = [
    "d ${torrentRoot} 2775 qbittorrent media - -"
    "d ${torrentRoot}/complete 2775 qbittorrent media - -"
    "d ${torrentRoot}/incomplete 2775 qbittorrent media - -"
  ];

  users.groups.arr-secrets = { };
}
