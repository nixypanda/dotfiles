{ pkgs, ... }:
let
  valeStyles = import ./vale-styles.nix { inherit pkgs; };
  # Vale neither searches ~/.config on macOS nor expands ~ in StylesPath, so
  # build the config with an absolute styles path and pass it explicitly.
  valeConfig = pkgs.runCommand "vale.ini" { } ''
    substitute ${./vale.ini} $out \
      --replace-fail "StylesPath = ~/.local/share/vale/styles" "StylesPath = ${valeStyles}"
  '';
  vale = pkgs.symlinkJoin {
    name = "vale-with-config";
    paths = [ pkgs.vale ];
    nativeBuildInputs = [ pkgs.makeWrapper ];
    postBuild = ''
      wrapProgram $out/bin/vale --add-flags "--config=${valeConfig}"
    '';
  };
in
{
  home.packages = [ vale ];
}
