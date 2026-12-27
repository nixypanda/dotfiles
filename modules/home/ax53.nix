{ ax53, pkgs, ... }:
{
  home.packages = [ ax53.packages.${pkgs.stdenv.hostPlatform.system}.default ];
}
