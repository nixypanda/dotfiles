{ pkgs, lib, ... }:
{
  programs.firefox = {
    enable = true;
    package = null;
    profiles = {
      default = {
        name = "privacy-friendly";
        settings = lib.mergeAttrsList [
          (import ./config/annoyances.nix)
          (import ./config/browser-features.nix)
          (import ./config/privacy.nix)
          (import ./config/tracking.nix)
          (import ./config/security.nix)
        ];
        extensions.packages = with pkgs.nur.repos.rycee.firefox-addons; [
          bitwarden
          clearurls
          darkreader
          facebook-container
          multi-account-containers
          okta-browser-plugin
          return-youtube-dislikes
          sponsorblock
          temporary-containers
          ublock-origin
          vimium
        ];
      };
    };
  };
}
