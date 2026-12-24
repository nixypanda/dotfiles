# Imports from the working tree so nix-update can edit the definitions without its
# flake metadata snapshot, which newer Nix versions may not put in the store.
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
  inherit (pkgs)
    aac
    hledger-lsp
    opencode
    ;
}
