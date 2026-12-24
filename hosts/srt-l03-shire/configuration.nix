{ ... }:
{
  imports = [
    ../../modules/system/darwin
  ];

  networking.hostName = "srt-l03-shire";

  # Determinate Nix manages the installation, which conflicts with nix-darwin's.
  nix.enable = false;
}
