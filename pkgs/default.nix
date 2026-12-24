# Overlay with every package this repository defines. Sources tracked as
# flake inputs are passed in by flake.nix.
{
  nowplaying-cli-src,
  ropify-src,
  vim-dadbod-ssh-src,
  tokyonight-merino-src,
}:
final: prev: {
  aac = final.callPackage ./aac.nix { };
  # Pinned ahead of nixpkgs. Refresh with
  # curl -fsSL https://downloads.claude.ai/claude-code-releases/<version>/manifest.zst.json
  claude-code = prev.claude-code.override {
    manifest = final.lib.importJSON ./claude-code/manifest.zst.json;
  };
  ferrofin = final.callPackage ./ferrofin.nix { };
  hledger-lsp = final.callPackage ./hledger-lsp.nix { };
  octo = final.callPackage ./octo { };
  octo-sonic = final.callPackage ./octo/sonic.nix { };
  octo-yt-dlp-shim = final.callPackage ./octo/yt-dlp-shim.nix { };
  nowplaying-cli = final.callPackage ./nowplaying-cli.nix { src = nowplaying-cli-src; };
  # Pinned ahead of nixpkgs for `experimental.terminal-results` (2.6+).
  opencode = final.callPackage ./opencode.nix { };
  ropify = final.callPackage ./ropify.nix { src = ropify-src; };
  scryer = final.callPackage ./scryer.nix { };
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
