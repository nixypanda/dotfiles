{ lib, pkgs, ... }:
let
  isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
in
{
  home.packages = lib.optionals isDarwin (
    with pkgs;
    [
      difftastic
    ]
  );

  programs = {
    git = {
      enable = true;
      settings = {
        user.email = "edgers_rafter_5q@icloud.com";
        user.name = "nixypanda";
        pull.ff = "only";
        init.defaultBranch = "main";
        merge.conflictstyle = "diff3";
        core.editor = "vi";

        # Rewriting https://github.com/ to ssh lets `go get` fetch private repos, but
        # breaks cargo.
      }
      // lib.optionalAttrs isDarwin {
        http.sslCAInfo = "/etc/ssl/cert.pem";
      };
    };
    gh = {
      enable = true;
      settings.git_protocol = "ssh";
    };
  }
  // lib.optionalAttrs isDarwin {
    delta = {
      enable = true;
      enableGitIntegration = true;
      options = {
        features = "side-by-side line-numbers decorations";
        decorations = {
          commit-decoration-style = "bold yellow box ul";
          file-style = "bold yellow";
          file-decoration-style = "none";
        };
      };
    };
  };
}
