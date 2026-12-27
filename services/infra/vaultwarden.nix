{
  config,
  homelab,
  ...
}:
let
  inherit (homelab) tailnetUrl;
  ports = config.homelab.services;
in
{
  services.vaultwarden = {
    enable = true;
    config = {
      DOMAIN = tailnetUrl ports.vaultwarden.tailnet;
      ROCKET_ADDRESS = "127.0.0.1";
      ROCKET_PORT = ports.vaultwarden.local;
      # Set to true only while registering a new account.
      SIGNUPS_ALLOWED = false;
      # Otherwise an organization invite can still register a new account.
      INVITATIONS_ALLOWED = false;
    };
  };
}
