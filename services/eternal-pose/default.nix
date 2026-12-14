{
  config,
  eternal-pose,
  homelab,
  paths,
  pkgs,
  ...
}:

let
  ports = homelab.services.eternalPose;
  packages = eternal-pose.packages.${pkgs.stdenv.hostPlatform.system};

  package = pkgs.callPackage (eternal-pose + "/nix/package.nix") {
    backend = packages.backend;
    frontend = packages.frontend;
  };
in
{
  homelab.mediaServices = if config.services.eternal-pose.enable then [ "eternal-pose" ] else [ ];

  # Jellyfin API key created for the service; loaded by systemd as a
  # credential, never copied into the Nix store.
  age.secrets.eternalPoseJellyfinApiKey = {
    file = ../secrets/eternal-pose-jellyfin-api-key.age;
    owner = "root";
    mode = "0400";
  };

  services.eternal-pose = {
    enable = true;

    inherit package;

    # Shared group so imported files are readable by Ferrofin and the
    # series directory (which is setgid media) stays writable.
    extraGroups = [ "media" ];
    # ONE common parent of the library and downloads: separate bind
    # mounts break hardlinks with EXDEV (see docs/deployment.md).
    readWritePaths = [ paths.mediaRoot ];

    jellyfinApiKeyFile = config.age.secrets.eternalPoseJellyfinApiKey.path;
    qbittorrentPasswordFile = config.age.secrets.qbittorrentPassword.path;

    settings = {
      server.listen = "127.0.0.1:${toString ports.local}";
      log.level = "info";
      state.database = "/var/lib/eternal-pose/eternal-pose.db";
      catalog.base_url = "https://onepacerr.com";

      selection = {
        include_specials = true;
        skip_supplements = false;
        include = [ ];
        exclude = [ ];
      };

      # Mirrors OnePacerr's pipeline switches; live since the 2026-12-14 cutover.
      policy = {
        cut_preference = [
          "alternate"
          "extended"
        ];
        verify = "never";
        organize_present = false;
        refresh_metadata = "when-changed";
        mode = "live";
        retry_base_seconds = 30;
        retry_max_seconds = 3600;
        # Cheap with verify = "never" (well under a second) and the backstop
        # for spotting deleted files while the feed is quiet.
        full_check_interval_hours = 1;
      };

      library = {
        series_dir = "${paths.library.shows}/One Pace";
        series_name = "One Pace";
        filename_template = "{SERIES_NAME} - S{ARC}E{EPISODE} - {TITLE}";
        link = "hardlink";
        nfo = true;
        posters = "piratezekk";
        jellyfin.url = "http://127.0.0.1:${toString homelab.services.ferrofin.local}";
      };

      downloads = {
        enabled = true;
        import = true;
        qbittorrent = {
          url = "http://127.0.0.1:${toString homelab.services.qbittorrent.syncApi}";
          username = "qbittorrent_admin";
          # Keep OnePacerr's category so in-flight torrents are adopted.
          category = "onepacerr";
          completed_category = "completed";
          force_category = false;
          poll_seconds = 60;
          timeout_seconds = 10;
        };
      };
    };
  };
}
