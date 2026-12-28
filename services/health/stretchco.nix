{
  config,
  ...
}:
let
  inherit (config.services.stretchco) catalogDir;
in
{
  homelab.backups.stretchco = {
    label = "StretchCo";
    order = 20;
    # The exercise data and pictures are in no repository.
    paths = [ catalogDir ];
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
    # Lets `just publish-catalog` upload over SSH without sudo.
    catalogOwner = "nixypanda";
  };
}
