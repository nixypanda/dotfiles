# Overlay with every package this repository defines. Sources tracked as
# flake inputs are passed in by flake.nix.
{
  nowplaying-cli-src,
  ropify-src,
}:
final: _prev: {
  hledger-lsp = final.callPackage ./hledger-lsp.nix { };
  nowplaying-cli = final.callPackage ./nowplaying-cli.nix { src = nowplaying-cli-src; };
  onepacerr = final.callPackage ./onepacerr { };
  ropify = final.callPackage ./ropecli.nix { src = ropify-src; };
  soulsync = final.callPackage ./soulsync { };
}
