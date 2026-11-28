# Evaluate local package definitions against the locked nixpkgs input. Keeping
# the definitions local lets nix-update edit them without relying on its flake
# metadata snapshot (which newer Nix versions may not materialize in the store).
{
  system ? builtins.currentSystem,
}:
let
  flake = builtins.getFlake (toString ./.);
  pkgs = flake.inputs.nixpkgs.legacyPackages.${system};
in
{
  hledger-lsp = pkgs.callPackage ./pkgs/hledger-lsp.nix { };
  soulsync = pkgs.callPackage ./pkgs/soulsync { };
  # The lockfile generator only unpacks source and locates npm. Allow that
  # staging derivation on macOS without changing the deployed Linux package.
  onepacerr = (pkgs.callPackage ./pkgs/onepacerr { }).overrideAttrs (old: {
    meta = old.meta // {
      platforms = [ system ];
    };
  });
}
