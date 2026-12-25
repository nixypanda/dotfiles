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
        vim-dadbod-ssh-src
        tokyonight-merino-src
        ;
    }
  );
in
{
  inherit (pkgs)
    aac
    ferrofin
    hledger-lsp
    nowplaying-cli
    opencode
    scryer
    ;
}
