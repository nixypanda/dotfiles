{ pkgs, ... }:
{
  # Not a just recipe because it is routinely run outside this repo.
  home.packages = [
    (pkgs.writeShellApplication {
      name = "sync-hledger";
      # No ssh here: nixpkgs' ssh rejects UseKeychain in ~/.ssh/config.
      runtimeInputs = with pkgs; [
        git
        rsync
      ];
      text = builtins.readFile ./sync-hledger.sh;
    })
  ];
}
