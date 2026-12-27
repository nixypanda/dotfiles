{
  config,
  ...
}:
{
  homelab.backups.stretchco = {
    label = "StretchCo";
    order = 20;
    sqlite = [
      {
        file = "/var/lib/stretchco/stretchco.db";
        user = "stretchco";
      }
    ];
  };

  services.stretchco = {
    enable = true;
    port = config.homelab.services.stretchco.local;
  };
}
