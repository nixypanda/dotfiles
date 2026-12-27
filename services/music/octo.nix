{
  config,
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (import ../shared/lib.nix { inherit lib; }) mkBackgroundLimits mkHardening;
  inherit (homelab) localUrl;
  ports = config.homelab.services;
  stateDir = paths.state.octo;
  shimStateDir = "/var/lib/octo-yt-dlp-shim";
  library = paths.library.octo;

  # Octo draws playlist covers with fonts from ~/.fonts or /usr/share/fonts.
  fonts = pkgs.symlinkJoin {
    name = "octo-fonts";
    paths = [
      pkgs.dejavu_fonts
      pkgs.noto-fonts-cjk-sans
      pkgs.noto-fonts-monochrome-emoji
    ];
  };

  # slskd and Octo share one login; Octo only reads it under its own names.
  start = pkgs.writeShellScript "octo-start" ''
    set -eu
    export Soulseek__Username="''${SLSKD_USERNAME:-}"
    export Soulseek__Password="''${SLSKD_PASSWORD:-}"
    unset SLSKD_USERNAME SLSKD_PASSWORD SLSKD_SLSK_USERNAME SLSKD_SLSK_PASSWORD
    exec ${lib.getExe pkgs.octo}
  '';

  hardening = mkHardening {
    addressFamilies = [
      "AF_INET"
      "AF_INET6"
      "AF_NETLINK"
      "AF_UNIX"
    ];
    privateDevices = true;
    removeIPC = true;
    restrictSUIDSGID = true;
  };
in
{
  homelab.mediaServices = [
    "octo"
    "octo-sonic"
    "octo-yt-dlp-shim"
  ];

  homelab.backups.octo = {
    label = "Octo";
    order = 60;
    sqlite = [
      {
        file = "${stateDir}/library.db";
        user = "octo";
        group = "media";
      }
      {
        file = "${stateDir}/accounts.db";
        user = "octo";
        group = "media";
      }
      {
        file = "${stateDir}/userdata.db";
        user = "octo";
        group = "media";
      }
    ];
    copyFiles =
      map
        (name: {
          file = "${stateDir}/${name}";
          destination = name;
          user = "octo";
          group = "media";
          mode = "0600";
          optional = true;
        })
        [
          "settings.json"
          "accounts.key"
          "family.key"
          "acoustid-link.json"
        ];
  };

  users.users.octo = {
    isSystemUser = true;
    group = "media";
    home = stateDir;
    createHome = false;
  };

  systemd.tmpfiles.rules = [
    "d ${stateDir} 0700 octo media - -"
    "L+ ${stateDir}/.fonts - - - - ${fonts}/share/fonts"
    "d ${library} 2775 octo media - -"
  ];

  systemd.services = {
    octo = {
      description = "Octo music server";
      wantedBy = [ "multi-user.target" ];
      wants = [
        "network-online.target"
        "octo-lidarr-setup.service"
        "octo-sonic.service"
        "octo-yt-dlp-shim.service"
      ];
      after = [
        "network-online.target"
        "octo-lidarr-setup.service"
        "octo-yt-dlp-shim.service"
        "slskd.service"
      ];

      environment = {
        HOME = stateDir;
        ASPNETCORE_URLS = localUrl ports.octo.local;
        OCTO_SETTINGS_PATH = "${stateDir}/settings.json";
        # Returns freed cover memory to the system (from upstream's unit).
        GLIBC_TUNABLES = "glibc.malloc.mmap_threshold=131072";
        SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
        TZ = config.time.timeZone;

        Server__Mode = "Octo";
        Library__DownloadPath = library;
        Subsonic__FolderStructure = "Organized";
        Subsonic__HeartDownloadSources__0__Source = "Soulseek";
        Subsonic__HeartDownloadSources__0__SongEnabled = "true";
        Subsonic__HeartDownloadSources__0__AlbumEnabled = "true";
        # Lidarr only fetches whole albums.
        Subsonic__HeartDownloadSources__1__Source = "Lidarr";
        Subsonic__HeartDownloadSources__1__SongEnabled = "false";
        Subsonic__HeartDownloadSources__1__AlbumEnabled = "true";
        Subsonic__HeartDownloadSources__2__Source = "YouTube";
        Subsonic__HeartDownloadSources__2__SongEnabled = "true";
        Subsonic__HeartDownloadSources__2__AlbumEnabled = "false";

        YouTube__ShimUrl = localUrl ports.octo.ytDlpShim;
        Soulseek__BaseUrl = localUrl ports.slskd.local;
        Lidarr__BaseUrl = localUrl ports.lidarr.local;
        Lidarr__RootFolderPath = library;

        Metadata__LyricsBesideDownloads = "true";
        RadioSources__SonicUrl = localUrl ports.octo.sonic;
        # Octo is updated through this flake.
        Updates__Check = "false";
      };

      serviceConfig =
        hardening
        // {
          User = "octo";
          Group = "media";
          UMask = "0002";
          WorkingDirectory = stateDir;
          ExecStart = start;
          EnvironmentFile = [
            config.age.secrets.slskdEnv.path
            "-/run/octo-lidarr/lidarr.env"
          ];
          # The dashboard restarts Octo by letting it exit cleanly.
          Restart = "always";
          RestartSec = 5;
          RestartPreventExitStatus = 78;
          ReadWritePaths = [
            stateDir
            library
          ];
        }
        // mkBackgroundLimits {
          memoryHigh = "1536M";
          memoryMax = "2G";
        };
    };

    octo-sonic = {
      description = "Octo's song analysis";
      wantedBy = [ "multi-user.target" ];

      environment = {
        LISTEN_ADDRESS = "127.0.0.1:${toString ports.octo.sonic}";
        MUSIC_ROOT = library;
      };

      serviceConfig =
        hardening
        // {
          User = "octo";
          Group = "media";
          ExecStart = lib.getExe pkgs.octo-sonic;
          Restart = "on-failure";
          RestartSec = 5;
          # Upstream's container limits: a long file is decoded whole in memory.
          CPUQuota = "100%";
        }
        // mkBackgroundLimits {
          memoryMax = "2G";
          slice = "background.slice";
        };
    };

    octo-yt-dlp-shim = {
      description = "Octo's yt-dlp shim";
      wantedBy = [ "multi-user.target" ];
      wants = [ "network-online.target" ];
      after = [ "network-online.target" ];

      environment = {
        DOWNLOAD_ROOT = library;
        META_DB_PATH = "${shimStateDir}/meta.db";
        XDG_CACHE_HOME = "/var/cache/octo-yt-dlp-shim";
        # A writable copy, so the shim can update yt-dlp when YouTube breaks it.
        YTDLP_PATH = "${shimStateDir}/bin/yt-dlp";
        SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
      };

      serviceConfig =
        hardening
        // {
          User = "octo";
          Group = "media";
          UMask = "0002";
          ExecStart = "${lib.getExe pkgs.octo-yt-dlp-shim} -b 127.0.0.1:${toString ports.octo.ytDlpShim}";
          StateDirectory = "octo-yt-dlp-shim";
          CacheDirectory = "octo-yt-dlp-shim";
          Restart = "on-failure";
          RestartSec = 5;
          ReadWritePaths = [ library ];
        }
        // mkBackgroundLimits {
          memoryHigh = "1536M";
          memoryMax = "2G";
          slice = "background.slice";
        };
    };
  };
}
