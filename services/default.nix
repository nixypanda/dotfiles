{ lib, ... }:

let
  homelab = import ./homelab.nix;
  allRegisteredPorts = lib.collect builtins.isInt homelab;
in
{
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
    ./secrets.nix
    ./stremio-local-debrid.nix
  ];
}
