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
  statusFile = paths.backupStatus;

  configuredBackups = lib.mapAttrsToList (
    name: entry: entry // { inherit name; }
  ) config.homelab.backups;
  enabledBackups = lib.filter (entry: entry.enable) configuredBackups;
  orderedBackups = lib.sort (
    a: b: if a.order != b.order then a.order < b.order else a.name < b.name
  ) enabledBackups;

  backupLabels = map (entry: entry.label) orderedBackups;
  backupTags = lib.concatStringsSep "," backupLabels;

  collectUnique = field: lib.unique (lib.concatMap (entry: entry.${field}) orderedBackups);

  globalExcludes = [ "__pycache__" ];
  backupPaths = lib.unique ([ dumpDir ] ++ collectUnique "paths");
  backupExcludes = lib.unique (globalExcludes ++ collectUnique "exclude");

  destinationName = item: if item.destination != null then item.destination else baseNameOf item.file;

  shellArg = lib.escapeShellArg;

  # SQLite dot commands accept double-quoted arguments with backslash escapes.
  sqliteDotArg = value: "\"${builtins.replaceStrings [ "\\" "\"" ] [ "\\\\" "\\\"" ] value}\"";

  entryDir = entry: "${dumpDir}/${entry.name}";

  # The assertion below requires all sqlite and copyFiles entries to share an owner.
  entryDirectory =
    entry:
    let
      owner =
        if entry.sqlite != [ ] then
          {
            inherit (builtins.head entry.sqlite) user group;
          }
        else if entry.copyFiles != [ ] then
          {
            inherit (builtins.head entry.copyFiles) user group;
          }
        else
          null;
    in
    if entry.sqlite != [ ] || entry.copyFiles != [ ] then
      ''
        install -d -m 0700 -o ${shellArg owner.user} -g ${shellArg owner.group} ${shellArg (entryDir entry)}
      ''
    else if entry.postgres != [ ] then
      ''
        install -d -m 0700 ${shellArg (entryDir entry)}
      ''
    else
      "";

  dumpSqlite =
    entry: db:
    let
      backupPath = "${entryDir entry}/${destinationName db}";
      backupCommand = ".backup ${sqliteDotArg backupPath}";
    in
    ''
      setpriv --reuid=${shellArg db.user} --regid=${shellArg db.group} --init-groups \
        sqlite3 -bail ${shellArg db.file} \
        ${shellArg ".timeout 30000"} ${shellArg backupCommand}
    '';

  dumpPostgres = entry: pg: ''
    setpriv --reuid=${shellArg pg.runAs} --regid=${shellArg pg.runAs} --init-groups \
      pg_dump --format=custom ${shellArg pg.database} > ${shellArg "${entryDir entry}/${pg.output}"}
  '';

  copyFile =
    entry: file:
    let
      copy = "install -m ${shellArg file.mode} -o ${shellArg file.user} -g ${shellArg file.group} ${shellArg file.file} ${shellArg "${entryDir entry}/${destinationName file}"}";
    in
    if file.optional then
      ''
        if [ -f ${shellArg file.file} ]; then
          ${copy}
        fi
      ''
    else
      "${copy}\n";

  labelPattern = "[A-Za-z0-9 _.-]+";
  entryOwners =
    entry:
    lib.unique (
      map (item: [
        item.user
        item.group
      ]) (entry.sqlite ++ entry.copyFiles)
    );

  prepareEntry =
    entry:
    lib.concatStringsSep "\n" (
      lib.optionals (entry.sqlite != [ ] || entry.postgres != [ ] || entry.copyFiles != [ ]) [
        (entryDirectory entry)
      ]
      ++ map (dumpSqlite entry) entry.sqlite
      ++ map (dumpPostgres entry) entry.postgres
      ++ map (copyFile entry) entry.copyFiles
    );
in
{
  options.homelab.backups = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule {
        options = {
          enable = lib.mkOption {
            type = lib.types.bool;
            default = true;
            description = "Whether this service contributes to the homelab restic backup.";
          };

          label = lib.mkOption {
            type = lib.types.str;
            description = "Dashboard label and restic snapshot tag for this backup entry.";
          };

          order = lib.mkOption {
            type = lib.types.int;
            default = 1000;
            description = "Ordering for backup preparation and snapshot tags (lower first).";
          };

          paths = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            description = "Paths restic includes for this service.";
          };

          exclude = lib.mkOption {
            type = lib.types.listOf lib.types.str;
            default = [ ];
            description = "Paths restic excludes for this service.";
          };

          sqlite = lib.mkOption {
            type = lib.types.listOf (
              lib.types.submodule (
                { config, ... }:
                {
                  options = {
                    file = lib.mkOption {
                      type = lib.types.str;
                      description = "Live SQLite database path.";
                    };
                    user = lib.mkOption {
                      type = lib.types.str;
                      description = "User that owns the database and runs sqlite3.";
                    };
                    group = lib.mkOption {
                      type = lib.types.str;
                      default = config.user;
                      description = "Group that owns the dump and database.";
                    };
                    destination = lib.mkOption {
                      type = lib.types.nullOr lib.types.str;
                      default = null;
                      description = "Dump filename under the backup entry; defaults to the source basename.";
                    };
                  };
                }
              )
            );
            default = [ ];
            description = "SQLite databases to dump with sqlite3 .backup.";
          };

          postgres = lib.mkOption {
            type = lib.types.listOf (
              lib.types.submodule (
                { config, ... }:
                {
                  options = {
                    database = lib.mkOption {
                      type = lib.types.str;
                      description = "PostgreSQL database to dump.";
                    };
                    runAs = lib.mkOption {
                      type = lib.types.str;
                      default = "postgres";
                      description = "User and group that runs pg_dump.";
                    };
                    output = lib.mkOption {
                      type = lib.types.str;
                      default = "${config.database}.pgdump";
                      description = "Dump filename under the backup entry.";
                    };
                  };
                }
              )
            );
            default = [ ];
            description = "PostgreSQL databases to dump in custom format.";
          };

          copyFiles = lib.mkOption {
            type = lib.types.listOf (
              lib.types.submodule {
                options = {
                  file = lib.mkOption {
                    type = lib.types.str;
                    description = "Source file path.";
                  };
                  destination = lib.mkOption {
                    type = lib.types.nullOr lib.types.str;
                    default = null;
                    description = "Destination filename under the backup entry; defaults to the source basename.";
                  };
                  user = lib.mkOption {
                    type = lib.types.str;
                    description = "Owner of the copied file.";
                  };
                  group = lib.mkOption {
                    type = lib.types.str;
                    description = "Group of the copied file.";
                  };
                  mode = lib.mkOption {
                    type = lib.types.str;
                    default = "0600";
                    description = "Mode of the copied file.";
                  };
                  optional = lib.mkOption {
                    type = lib.types.bool;
                    default = false;
                    description = "Skip the file when it is absent instead of failing the backup.";
                  };
                };
              }
            );
            default = [ ];
            description = "Individual files to copy into the dump directory.";
          };
        };
      }
    );
    default = { };
    description = "Backup contributions from homelab services.";
  };

  config = {
    assertions = [
      {
        assertion = builtins.all (entry: builtins.match labelPattern entry.label != null) enabledBackups;
        message = "homelab.backups.*.label must be non-empty and contain only letters, digits, spaces, '_', '-', or '.'.";
      }
      {
        assertion =
          let
            labels = map (entry: entry.label) enabledBackups;
          in
          builtins.length labels == builtins.length (lib.unique labels);
        message = "homelab.backups.*.label values must be unique among enabled entries.";
      }
      {
        assertion = builtins.all (entry: builtins.length (entryOwners entry) <= 1) enabledBackups;
        message = "homelab.backups.*: all sqlite and copyFiles items in one entry must share the same user and group.";
      }
    ];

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
        ${lib.concatStringsSep "\n" (map prepareEntry orderedBackups)}
      '';

      paths = backupPaths;

      # Tags come from enabled backup entries, in declared order.
      extraBackupArgs = lib.optionals (orderedBackups != [ ]) [
        ''"--tag=${backupTags}"''
      ];

      exclude = backupExcludes;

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
  };
}
