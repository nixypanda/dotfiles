{ pkgs, ... }:
{
  # Kept as an installed command rather than a just recipe because it is
  # routinely run outside the dotfiles repo.
  home.packages = [
    (pkgs.writeShellApplication {
      name = "sync-hledger";
      # ssh deliberately comes from the system: macOS ssh understands
      # UseKeychain in ~/.ssh/config, while nixpkgs ssh rejects it.
      runtimeInputs = with pkgs; [
        git
        rsync
      ];
      text = builtins.readFile ./sync-hledger.sh;
    })
  ];
}
