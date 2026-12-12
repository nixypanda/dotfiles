{
  config,
  homelab,
  paths,
  ...
}:

let
  ports = homelab.services;
in
{
  # CUTOVER (Change B): enabled at cutover as the sole Soulseek client
  # (Soulseek allows one session per username). Verify the web bind is
  # loopback-only (settings.web.ip_address below; slskd 0.26.2 otherwise
  # defaults the web listener to [::]).
  services.slskd = {
    enable = true;
    user = "slskd";
    group = "media";
    environmentFile = config.age.secrets.slskdEnv.path;
    openFirewall = true;
    settings = {
      web.ip_address = "127.0.0.1";
      web.port = ports.slskd.local;
      soulseek.listen_port = ports.slskd.peer;
      directories.downloads = paths.downloads.soulbeet;
      directories.incomplete = "${paths.downloads.soulbeet}/incomplete";
      shares.directories = [ paths.library.music ];
    };
  };

  age.secrets.slskdEnv = {
    file = ../secrets/slskd.env.age;
    owner = "root";
    group = "root";
    mode = "0400";
  };

  # The slskd module also creates this user while the service is enabled
  # (it is now), and the tmpfiles rules below reference it, so declare it
  # here too. Identical to the module's definition (group = cfg.group =
  # "media"), so the declarations merge.
  users.users.slskd = {
    isSystemUser = true;
    group = "media";
  };

  systemd.tmpfiles.rules = [
    "d ${paths.downloads.soulbeet} 2775 slskd media - -"
    "d ${paths.downloads.soulbeet}/incomplete 2775 slskd media - -"
  ];
}
