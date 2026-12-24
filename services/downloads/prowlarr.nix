{ homelab, ... }:
{
  homelab.mediaServices = [ "prowlarr-sync-config" ];

  nixarr.prowlarr = {
    enable = true;
    openFirewall = true;
    port = homelab.services.prowlarr.local;
    settings-sync.enable-nixarr-apps = false;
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

  systemd.services.prowlarr.serviceConfig = {
    Slice = "background.slice";
    MemoryHigh = "512M";
    MemoryMax = "1G";
  };
}
