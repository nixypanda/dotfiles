{
  config,
  ...
}:
{
  services.rex.loginServer = {
    enable = true;
    tailscaleServe = {
      enable = true;
      # Keep Caddy's HTTPS endpoint on port 443 available.
      httpsPort = config.homelab.services.rex.tailnet;
    };
    accounts.nixypanda.principals = [ "tailscale:nixypanda@github" ];
    defaults."tailscale:nixypanda@github" = "nixypanda";
  };
}
