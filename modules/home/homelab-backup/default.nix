{
  config,
  lib,
  pkgs,
  ...
}:
let
  copyHomelabBackups = pkgs.writeShellApplication {
    name = "copy-homelab-backups";
    runtimeInputs = with pkgs; [
      age
      coreutils
      jq
      restic
    ];
    text = builtins.readFile ./copy-homelab-backups.sh;
  };
  logFile = "${config.home.homeDirectory}/Library/Logs/homelab-backup.log";
in
{
  home.packages = [ copyHomelabBackups ];

  launchd.agents.homelab-backup = {
    enable = true;
    config = {
      ProgramArguments = [ (lib.getExe copyHomelabBackups) ];
      RunAtLoad = true;
      # Several slots a day, because a run fails if the network is not up yet
      # after waking. launchd runs a slot missed during sleep on wake.
      StartCalendarInterval =
        map
          (hour: {
            Hour = hour;
            Minute = 0;
          })
          [
            10
            14
            18
            22
          ];
      ProcessType = "Background";
      StandardOutPath = logFile;
      StandardErrorPath = logFile;
    };
  };
}
