{
  config,
  lib,
  ...
}:
let
  inherit (import ../shared/lib.nix { inherit lib; }) mkBackgroundLimits;
in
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

  systemd.services.prowlarr.serviceConfig = mkBackgroundLimits {
    memoryHigh = "512M";
    memoryMax = "1G";
    slice = "background.slice";
  };
}
