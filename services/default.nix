{ lib, ... }:

let
  homelab = import ./homelab.nix;
  allRegisteredPorts = lib.collect builtins.isInt homelab;
in
{
  imports = [
    ./backup.nix
    ./bookorbit.nix
    ./calco.nix
    ./dashboard
    ./pacekeeper
    ./hledger.nix
    ./home-assistant.nix
    ./media
    ./pihole.nix
    ./resources.nix
    ./reverse-proxy.nix
    ./rex.nix
    ./stremio-debrief.nix
    ./stretchco.nix
    ./vaultwarden.nix
  ];

  options.homelab.mediaServices = lib.mkOption {
    type = lib.types.listOf lib.types.str;
    default = [ ];
    description = "systemd services that need the media disk mounted.";
  };

  config = {
    age.identityPaths = [
      "/etc/ssh/ssh_host_ed25519_key"
    ];

    _module.args = {
      inherit homelab;
      paths = import ./paths.nix;
    };

    assertions = [
      {
        assertion = builtins.length allRegisteredPorts == builtins.length (lib.unique allRegisteredPorts);
        message = "The central homelab port registry contains a duplicate port.";
      }
    ];
  };
}
