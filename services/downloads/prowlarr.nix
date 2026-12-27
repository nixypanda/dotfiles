{
  config,
  ...
}:
{
  homelab.mediaServices = [ "prowlarr-sync-config" ];

  nixarr.prowlarr = {
    enable = true;
    openFirewall = true;
    port = config.homelab.services.prowlarr.local;
    settings-sync.enable-nixarr-apps = false;
  };

  # Skips the login for LAN clients and for tailnet requests through Caddy, which
  # forwards from 127.0.0.1. Intentional: Prowlarr is never on the public internet.
  services.prowlarr.settings = {
    auth.required = "DisabledForLocalAddresses";
    log.analyticsEnabled = false;
    update = {
      automatically = false;
      mechanism = "external";
    };
  };

  systemd.services.prowlarr.serviceConfig = {
    Slice = "background.slice";
    MemoryHigh = "512M";
    MemoryMax = "1G";
  };
}
