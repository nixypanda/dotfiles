{ lib, ... }:

let
  homelab = import ./homelab.nix;
  allRegisteredPorts = lib.collect builtins.isInt homelab;
in
{
  imports = [
    ./bookorbit.nix
    ./calco.nix
    ./dashboard.nix
    ./hledger.nix
    ./home-assistant.nix
    ./media
    ./onepacerr
    ./pihole.nix
    ./reverse-proxy.nix
    ./rex.nix
    ./soulsync.nix
    ./stremio-local-debrid.nix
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
