{
  config,
  ...
}:
{
  services.stretchco = {
    enable = true;
    port = config.homelab.services.stretchco.local;
  };
}
