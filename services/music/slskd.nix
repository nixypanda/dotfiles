{
  config,
  lib,
  paths,
  ...
}:

let
  inherit (import ../shared/lib.nix { inherit lib; }) mkBackgroundLimits;
  ports = config.homelab.services;
in
{
  homelab.mediaServices = [ "slskd" ];

  services.slskd = {
    enable = true;
    user = "slskd";
    group = "media";
    environmentFile = config.age.secrets.slskdEnv.path;
    openFirewall = true;
    settings = {
      # slskd otherwise listens on every interface.
      web.ip_address = "127.0.0.1";
      web.port = ports.slskd.local;
      soulseek.listen_port = ports.slskd.peer;
      # Octo only finds finished downloads inside its own library folder.
      directories.downloads = paths.library.octo;
      directories.incomplete = "${paths.downloads.slskd}/incomplete";
      shares.directories = [ paths.library.octo ];
      # Octo's working folders and partial files.
      shares.filters = [
        ''[\\/]\.octo-''
        ''\.octo-tmp$''
        ''\.part$''
        ''\.tmp$''
      ];
    };
  };

  systemd.services.slskd.serviceConfig = {
    # The module makes shares read-only, but this share is also the download
    # folder.
    ReadOnlyPaths = lib.mkForce [ ];
    # Lets Octo move and tag what slskd downloads.
    UMask = "0002";
  }
  // mkBackgroundLimits {
    memoryHigh = "1G";
    memoryMax = "1536M";
    slice = "background.slice";
  };

  age.secrets.slskdEnv = {
    file = ../secrets/slskd.env.age;
    owner = "root";
    group = "root";
    mode = "0400";
  };

  # Also declared by the module; tmpfiles needs it to exist.
  users.users.slskd = {
    isSystemUser = true;
    group = "media";
  };

  systemd.tmpfiles.rules = [
    "d ${paths.downloads.slskd} 2775 slskd media - -"
    "d ${paths.downloads.slskd}/incomplete 2775 slskd media - -"
  ];
}
