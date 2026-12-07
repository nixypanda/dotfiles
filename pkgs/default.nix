# Overlay with every package this repository defines. Sources tracked as
# flake inputs are passed in by flake.nix.
{
  nowplaying-cli-src,
  ropify-src,
  vim-dadbod-ssh-src,
  tokyonight-merino-src,
}:
final: prev: {
  ferrofin = final.callPackage ./ferrofin.nix { };
  hledger-lsp = final.callPackage ./hledger-lsp.nix { };
  nowplaying-cli = final.callPackage ./nowplaying-cli.nix { src = nowplaying-cli-src; };
  onepacerr = final.callPackage ./onepacerr { };
  ropify = final.callPackage ./ropify.nix { src = ropify-src; };
  scryer = final.callPackage ./scryer.nix { };
  soulsync = final.callPackage ./soulsync { };
  vimPlugins = prev.vimPlugins // {
    nvim-dadbod-ssh = prev.vimUtils.buildVimPlugin {
      pname = "nvim-dadbod-ssh";
      version = "custom";
      src = vim-dadbod-ssh-src;
    };
    tokyonight-merino-nvim = prev.vimUtils.buildVimPlugin {
      pname = "tokyonight-merino.nvim";
      version = "custom";
      src = tokyonight-merino-src;
    };
  };
}
