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

  # nix/backend.nix builds from backend/ alone, but one test reads
  # ../frontend-web/tests/Fixtures.elm. Provide that file in the build
  # directory so the package's test suite can run unchanged.
  backend = packages.backend.overrideAttrs (old: {
    preCheck = (old.preCheck or "") + ''
      mkdir -p ../frontend-web/tests
      cp ${eternal-pose + "/frontend-web/tests/Fixtures.elm"} ../frontend-web/tests/Fixtures.elm
    '';
  });

  package = pkgs.callPackage (eternal-pose + "/nix/package.nix") {
    inherit backend;
    frontend = packages.frontend;
  };
in
{
  homelab.mediaServices = [ "eternal-pose" ];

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

      # Mirrors OnePacerr's pipeline switches; dry-run until the
      # parallel cutover is verified (docs/deployment.md runbook).
      policy = {
        cut_preference = [
          "alternate"
          "extended"
        ];
        verify = "never";
        organize_present = false;
        refresh_metadata = "when-changed";
        mode = "dry-run";
        retry_base_seconds = 30;
        retry_max_seconds = 3600;
        full_check_interval_hours = 24;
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
