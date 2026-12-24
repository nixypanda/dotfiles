{ lib, pkgs, ... }:
{
  home.packages = with pkgs; [
    hledger
    hledger-ui
    # Collides with haskell-language-server over `lib/links/libHSbase64-*.dylib`.
    (lib.hiPrio hledger-web)
    paisa

    hledger-fmt
    hledger-lsp
  ];
}
