{ homelab, ... }:
{
  services.stretchco = {
    enable = true;
    port = homelab.services.stretchco.local;
  };
}
