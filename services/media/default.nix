{
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (paths) mediaRoot;
  torrentRoot = paths.downloads.torrents;
  ports = homelab.services;
  mediaUnlinked = import ./media-unlinked.nix { inherit mediaRoot pkgs; };
in
{
  imports = [
    ./ferrofin.nix
    ./lidarr.nix
    ./octo.nix
    ./scryer.nix
    ./slskd.nix
  ];

  homelab.mediaServices = [
    "ferrofin"
    "lidarr"
    "octo"
    "octo-sonic"
    "octo-yt-dlp-shim"
    "prowlarr-sync-config"
    "qbittorrent"
    "qui"
    "scryer"
    "slskd"
  ];

  # The arr-secrets group has no login members; read the decrypted secret
  # with `sudo cat /run/agenix/qbittorrentPassword`.
  age.secrets.qbittorrentPassword = {
    file = ../secrets/qbittorrent-password.age;
    group = "arr-secrets";
    mode = "0440";
    owner = "root";
  };

  nixarr = {
    enable = true;
    mediaDir = mediaRoot;
    stateDir = paths.state.nixarr;
    mediaUsers = [ "nixypanda" ];

    prowlarr = {
      enable = true;
      openFirewall = true;
      port = ports.prowlarr.local;
      settings-sync.enable-nixarr-apps = false;
    };

    qbittorrent = {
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
            # The Web UI username is declared here so it survives restarts:
            # nixpkgs rewrites qBittorrent.conf on every service start, so a
            # change made in the Web UI would be lost.
            Username = "qbittorrent_admin";
            # qBittorrent stores the WebUI password in its PBKDF2 config format;
            # automation clients use the age-managed secret above. This hash is
            # a one-way hash, safe in the Nix store. Generate a new one from a
            # plaintext password (any machine, no Nix build needed):
            #   import hashlib, base64, os
            #   salt = os.urandom(16)
            #   dk = hashlib.pbkdf2_hmac("sha512", PASSWORD, salt, 100000)
            #   print(f"@ByteArray({base64.b64encode(salt).decode()}:{base64.b64encode(dk).decode()})")
            Password_PBKDF2 = "@ByteArray(oaZn1TWvluvmROj2WQSsbg==:ASs3XhI21VWkpP0EGEQRTBe97oJkUEvYkcS1zEiyuZb/+g7eZg3y+Q5LUzYsKwvlumNsj1lVWnHxL0Dosrc86w==)";
          };
        };
      };
    };
  };

  # DisabledForLocalAddresses skips the login for LAN clients and for tailnet
  # requests that go through Caddy, which forwards from 127.0.0.1. This is
  # intentional: Prowlarr is only reachable from the LAN and the tailnet, never
  # the public internet.
  services.prowlarr.settings = {
    auth.required = "DisabledForLocalAddresses";
    log.analyticsEnabled = false;
    update = {
      automatically = false;
      mechanism = "external";
    };
  };

  systemd.services = {
    # qBittorrent's single-instance guard (ApplicationInstanceManager) protects
    # a PID lock file. To recognise a stale lock left behind by a crashed or
    # rebooted instance, Qt's QLockFile compares the recorded PID against
    # /proc/<pid>/exe and checks /proc/sys/kernel/random/boot_id. The nixpkgs
    # qbittorrent module sets ProcSubset=pid, which hides both of those /proc
    # entries; Qt then cannot see that the PID was reused or that the host
    # rebooted, assumes another instance is still running, and exits 0 before
    # starting the session or WebUI. Because the exit is clean, Restart=
    # on-failure leaves the service dead. Restore the full /proc view so
    # stale-lock detection works again. (Disabling PrivateUsers earlier did not
    # help; the /proc subset was the real cause.)
    qbittorrent.serviceConfig = {
      UMask = lib.mkForce "0002";
      PrivateUsers = lib.mkForce false;
      ProcSubset = lib.mkForce "all";

      # Restart only on real failures; a clean exit here is the single-instance
      # guard giving up, not a healthy shutdown.
      Restart = "on-failure";
      RestartSec = 5;

      Slice = "background.slice";
      MemoryHigh = "1536M";
      MemoryMax = "2G";
    };

    prowlarr.serviceConfig = {
      Slice = "background.slice";
      MemoryHigh = "512M";
      MemoryMax = "1G";
    };
  };

  # openFirewall only covers the Web UI.
  networking.firewall = {
    allowedTCPPorts = [ ports.qbittorrent.peer ];
    allowedUDPPorts = [ ports.qbittorrent.peer ];
  };

  environment.systemPackages = [ mediaUnlinked ];

  systemd.tmpfiles.rules = [
    "d ${paths.mediaRoot}/library 2775 root media - -"
    "d ${paths.library.movies} 2775 root media - -"
    "d ${paths.library.shows} 2775 root media - -"
    "d ${paths.library.photos} 2775 root media - -"
    "d ${paths.library.anime} 2775 root media - -"
    "d ${torrentRoot} 2775 qbittorrent media - -"
    "d ${torrentRoot}/complete 2775 qbittorrent media - -"
    "d ${torrentRoot}/incomplete 2775 qbittorrent media - -"
  ];

  users = {
    groups = {
      arr-secrets = { };
      # Keep the shared media gid stable even if qBittorrent is disabled.
      media.gid = 169;
    };
    users = {
      ferrofin = {
        isSystemUser = true;
        group = "media";
        description = "Ferrofin media server";
      };
      scryer = {
        isSystemUser = true;
        group = "media";
        description = "Scryer media manager";
      };
    };
  };
}
