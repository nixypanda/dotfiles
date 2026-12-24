{
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  ports = homelab.services;
in
{
  services.navidrome = {
    enable = true;
    settings = {
      Address = "127.0.0.1";
      Port = ports.navidrome.local;
      MusicFolder = "${paths.library.music}/_default";
      DataFolder = paths.state.navidrome;
      CacheFolder = "${paths.state.navidrome}/cache";
      EnableInsightsCollector = false;
    };
  };

  # The module creates the navidrome user (user == "navidrome"); add it to the
  # shared media group so beets-written library files stay readable/traversable.
  users.users.navidrome.extraGroups = [ "media" ];

  # The module binds only MusicFolder (_default); Soulbeet provisioned
  # per-user libraries at <music>/<username>, so bind the whole music root.
  # The reused DB also has a Youtube library at music-beets, bound read-only.
  systemd.services.navidrome.serviceConfig.BindReadOnlyPaths = [
    paths.library.music
    paths.library.musicBeets
  ];

  # mkForce: systemd's module sets a default PATH for every service, which
  # conflicts with a plain assignment.
  systemd.services.navidrome.environment.PATH = lib.mkForce (
    lib.makeBinPath [
      pkgs.ffmpeg
      pkgs.flac
    ]
  );
}
