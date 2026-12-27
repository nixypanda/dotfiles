{
  config,
  lib,
  ...
}:

let
  homelab = import ./shared/homelab.nix;
in
{
  imports = [
    ./shared/media.nix
    ./shared/ports.nix
    ./shared/resources.nix

    ./books/bookorbit.nix

    ./music/lidarr.nix
    ./music/octo.nix
    ./music/slskd.nix

    ./video/ferrofin.nix
    ./video/pacekeeper
    ./video/scryer.nix
    ./video/stremio-debrief.nix

    ./downloads/prowlarr.nix
    ./downloads/qbittorrent.nix

    ./finance/hledger.nix

    ./health/babybuddy.nix
    ./health/calco.nix
    ./health/stretchco.nix

    ./home/home-assistant.nix

    ./infra/ax53.nix
    ./infra/backup.nix
    ./infra/dashboard
    ./infra/pihole.nix
    ./infra/reverse-proxy.nix
    ./infra/rex.nix
    ./infra/vaultwarden.nix
  ];

  config = {
    age.identityPaths = [
      "/etc/ssh/ssh_host_ed25519_key"
    ];

    _module.args = {
      inherit homelab;
      paths = import ./shared/paths.nix;
    };

    assertions = [
      {
        assertion =
          let
            ports = lib.collect builtins.isInt config.homelab.services ++ [ homelab.firewall.ssh ];
          in
          builtins.length ports == builtins.length (lib.unique ports);
        message = "The central homelab port registry contains a duplicate port.";
      }
    ];
  };
}
