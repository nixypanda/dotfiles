# The media disk's users, folders, and mount dependencies, shared by the books,
# music, video, and downloads services.
{ lib, paths, ... }:
{
  options.homelab.mediaServices = lib.mkOption {
    type = lib.types.listOf lib.types.str;
    default = [ ];
    description = "systemd services that need the media disk mounted.";
  };

  config = {
    nixarr = {
      enable = true;
      mediaDir = paths.mediaRoot;
      stateDir = paths.state.nixarr;
      mediaUsers = [ "nixypanda" ];
    };

    systemd.tmpfiles.rules = [
      "d ${paths.mediaRoot}/library 2775 root media - -"
      "d ${paths.library.movies} 2775 root media - -"
      "d ${paths.library.shows} 2775 root media - -"
      "d ${paths.library.photos} 2775 root media - -"
      "d ${paths.library.anime} 2775 root media - -"
    ];

    # Keep the shared media gid stable even if qBittorrent is disabled.
    users.groups.media.gid = 169;
  };
}
