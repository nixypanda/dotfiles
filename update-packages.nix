# Evaluate the local package overlay against the locked nixpkgs input. Importing
# the definitions from the working tree lets nix-update edit them without relying
# on its flake metadata snapshot (which newer Nix versions may not materialize in
# the store).
{
  system ? builtins.currentSystem,
}:
let
  flake = builtins.getFlake (toString ./.);
  pkgs = flake.inputs.nixpkgs.legacyPackages.${system}.extend (
    import ./pkgs {
      inherit (flake.inputs)
        nowplaying-cli-src
        ropify-src
        vim-dadbod-ssh-src
        tokyonight-merino-src
        ;
    }
  );
in
{
  inherit (pkgs) hledger-lsp soulsync;
  # The lockfile generator only unpacks source and locates npm. Allow that
  # staging derivation on macOS without changing the deployed Linux package.
  onepacerr = pkgs.onepacerr.overrideAttrs (old: {
    meta = old.meta // {
      platforms = [ system ];
    };
  });
}
