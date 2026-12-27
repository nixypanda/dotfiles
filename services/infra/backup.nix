# Local restic repository that modules/home/homelab-backup copies to iCloud.
{
  config,
  lib,
  paths,
  pkgs,
  ...
}:

let
  repository = "/var/backup/restic";
  dumpDir = "/var/lib/homelab-backup";
  homeAssistantDir = paths.state.homeAssistant;
  vaultwardenDir = "/var/lib/vaultwarden";
  statusFile = paths.backupStatus;

  # Shown on the dashboard. Keep in sync with the dumps and paths below.
  apps = [
    "CalCo"
    "StretchCo"
    "Baby Buddy"
    "Vaultwarden"
    "BookOrbit"
    "Octo"
    "Home Assistant"
  ];

  # Runs as the database's owner so SQLite never leaves root-owned WAL files.
  dumpSqlite = name: file: ''
    install -d -m 0700 -o ${name} -g ${name} ${dumpDir}/${name}
    setpriv --reuid=${name} --regid=${name} --init-groups \
      sqlite3 -bail /var/lib/${name}/${file} \
      ".timeout 30000" ".backup '${dumpDir}/${name}/${file}'"
  '';

  dumpOcto = file: ''
    setpriv --reuid=octo --regid=media --init-groups \
      sqlite3 -bail ${paths.state.octo}/${file} \
      ".timeout 30000" ".backup '${dumpDir}/octo/${file}'"
  '';
in
{
  age.secrets.resticPassword.file = ../secrets/restic-password.age;

  services.restic.backups.homelab = {
    inherit repository;
    initialize = true;
    passwordFile = config.age.secrets.resticPassword.path;
    timerConfig = {
      OnCalendar = "02:30";
      Persistent = true;
    };

    # Live database files are unsafe to copy, so back up dumps of them.
    backupPrepareCommand = ''
      #!${pkgs.runtimeShell}
      set -euo pipefail
      export PATH=${
        lib.makeBinPath [
          config.services.postgresql.package
          pkgs.coreutils
          pkgs.sqlite
          pkgs.util-linux
        ]
      }
      rm -rf ${dumpDir}
      install -d -m 0711 ${dumpDir}
      ${dumpSqlite "calco" "calco.db"}
      ${dumpSqlite "stretchco" "stretchco.db"}
      ${dumpSqlite "babybuddy" "db.sqlite3"}
      ${dumpSqlite "vaultwarden" "db.sqlite3"}
      install -d -m 0700 -o octo -g media ${dumpDir}/octo
      ${dumpOcto "library.db"}
      ${dumpOcto "accounts.db"}
      ${dumpOcto "userdata.db"}
      for file in settings.json accounts.key family.key acoustid-link.json; do
        if [ -f ${paths.state.octo}/$file ]; then
          install -m 0600 -o octo -g media ${paths.state.octo}/$file ${dumpDir}/octo/$file
        fi
      done
      install -d -m 0700 ${dumpDir}/bookorbit
      setpriv --reuid=postgres --regid=postgres --init-groups \
        pg_dump --format=custom bookorbit > ${dumpDir}/bookorbit/bookorbit.pgdump
    '';

    paths = [
      dumpDir
      homeAssistantDir
      "${paths.state.bookorbit}/data"
      "/var/lib/bookorbit/secrets"
      vaultwardenDir
      "/var/lib/babybuddy/media"
    ];

    extraBackupArgs = [ ''"--tag=${lib.concatStringsSep "," apps}"'' ];

    # Leaves out Home Assistant's sensor history, which would be most of the
    # backup; its devices, automations, and accounts live in .storage and YAML.
    exclude = [
      "${homeAssistantDir}/*.db*"
      "${homeAssistantDir}/*.log*"
      "${homeAssistantDir}/.cache"
      "${homeAssistantDir}/deps"
      "${homeAssistantDir}/tts"
      "__pycache__"
      "${vaultwardenDir}/db.sqlite3*"
      "${vaultwardenDir}/icon_cache"
      "${vaultwardenDir}/tmp"
    ];

    # Keep in sync with modules/home/homelab-backup.
    pruneOpts = [
      "--group-by host"
      "--keep-daily 2"
      "--keep-weekly 3"
      "--keep-monthly 3"
    ];
    runCheck = true;

    # wheel lets the Mac's SSH user read the (encrypted) repository.
    backupCleanupCommand = ''
      #!${pkgs.runtimeShell}
      set -eu
      rm -rf ${dumpDir}
      if [ -d ${repository} ]; then
        chgrp -R wheel ${repository}
        chmod -R g+rX ${repository}
      fi
      # In a condition so that a failure here never fails the backup.
      if mkdir -p ${dirOf statusFile} &&
        ${lib.getExe config.services.restic.backups.homelab.package} \
          snapshots --no-lock --json latest > ${statusFile}.tmp; then
        chmod 0644 ${statusFile}.tmp
        mv ${statusFile}.tmp ${statusFile}
      fi
    '';
  };
}
