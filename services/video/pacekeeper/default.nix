{
  config,
  pacekeeper,
  homelab,
  paths,
  pkgs,
  ...
}:

let
  ports = config.homelab.services.pacekeeper;
  packages = pacekeeper.packages.${pkgs.stdenv.hostPlatform.system};

  package = pkgs.callPackage (pacekeeper + "/nix/package.nix") {
    inherit (packages) backend frontend;
  };
in
{
  homelab.mediaServices = if config.services.pacekeeper.enable then [ "pacekeeper" ] else [ ];

  age.secrets.pacekeeperJellyfinApiKey = {
    file = ../../secrets/pacekeeper-jellyfin-api-key.age;
    owner = "root";
    mode = "0400";
  };

  services.pacekeeper = {
    enable = true;

    inherit package;

    # Keeps imports readable by Ferrofin and the setgid series directory writable.
    extraGroups = [ "media" ];
    # One common parent: separate bind mounts break hardlinks with EXDEV.
    readWritePaths = [ paths.mediaRoot ];

    jellyfinApiKeyFile = config.age.secrets.pacekeeperJellyfinApiKey.path;
    qbittorrentPasswordFile = config.age.secrets.qbittorrentPassword.path;

    settings = {
      server.listen = "127.0.0.1:${toString ports.local}";
      log.level = "info";
      state.database = "/var/lib/pacekeeper/pacekeeper.db";
      catalog.base_url = "https://onepacerr.com";

      selection = {
        include_specials = true;
        skip_supplements = false;
        include = [ ];
        exclude = [ ];
      };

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
        # Cheap with verify = "never", and catches deleted files while the feed is quiet.
        full_check_interval_hours = 1;
      };

      library = {
        series_dir = "${paths.library.shows}/One Pace";
        series_name = "One Pace";
        filename_template = "{SERIES_NAME} - S{ARC}E{EPISODE} - {TITLE}";
        link = "hardlink";
        nfo = true;
        posters = "piratezekk";
        jellyfin.url = homelab.localUrl config.homelab.services.ferrofin.local;
      };

      downloads = {
        enabled = true;
        import = true;
        qbittorrent = {
          url = homelab.localUrl config.homelab.services.qbittorrent.syncApi;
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
