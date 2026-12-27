{
  config,
  lib,
  pkgs,
  ...
}:

let
  ports = config.homelab.services;
  dataDir = "/srv/hledger";
  journalsDir = "${dataDir}/journals";
  pricesDir = "${dataDir}/prices";
  paisaDir = "${dataDir}/paisa";
  hedgerDir = "${dataDir}/hedger";
  paisaCommand = "${pkgs.paisa}/bin/paisa --config ${paisaDir}/paisa-mine.yaml";

  mkLedger = name: label: {
    inherit label;
    journalPath = "${journalsDir}/main-${name}.journal";
    configPath = "${hedgerDir}/hedger-${name}.yaml";
  };
in
{
  services = {
    hedger = {
      openFirewall = false;
      instances.mine = {
        enable = true;
        hostName = "mine.hedger.internal";
        port = ports.hedger.local;
        defaultLedger = null;
        supplementaryGroups = [ "hledger" ];
        ledgers = lib.mapAttrs mkLedger {
          mine = "Mine";
          wife = "Wife";
          combined = "Combined";
        };
      };
    };

    nginx.defaultListen = [
      {
        addr = "127.0.0.1";
        port = ports.hedger.nginx;
      }
    ];
  };

  environment.systemPackages = [
    pkgs.hledger
    pkgs.paisa
  ];

  users = {
    groups = {
      hledger = { };
      paisa = { };
    };
    users = {
      hledger = {
        isSystemUser = true;
        group = "hledger";
        home = dataDir;
        useDefaultShell = true;
      };

      paisa = {
        isSystemUser = true;
        group = "paisa";
      };

      nixypanda.extraGroups = [ "hledger" ];
    };
  };

  systemd = {
    services.paisa-mine = {
      description = "Paisa web UI for mine";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      path = [ pkgs.hledger ];

      serviceConfig = {
        ExecStart = "${paisaCommand} serve --port ${toString ports.paisa.local}";
        # Run by sync-hledger, so that only this user writes the database.
        ExecReload = "${paisaCommand} update --journal";
        Restart = "always";
        WorkingDirectory = paisaDir;
        User = "paisa";
        Group = "paisa";
        SupplementaryGroups = [ "hledger" ];
        UMask = "0027";

        ProtectSystem = "strict";
        ReadWritePaths = [ paisaDir ];

        CapabilityBoundingSet = "";
        LockPersonality = true;
        NoNewPrivileges = true;
        PrivateDevices = true;
        PrivateTmp = true;
        ProtectClock = true;
        ProtectControlGroups = true;
        ProtectHome = true;
        ProtectHostname = true;
        ProtectKernelLogs = true;
        ProtectKernelModules = true;
        ProtectKernelTunables = true;
        RestrictAddressFamilies = [
          "AF_INET"
          "AF_INET6"
          "AF_UNIX"
        ];
        RestrictNamespaces = true;
        RestrictRealtime = true;
        RestrictSUIDSGID = true;
        SystemCallArchitectures = "native";
        IPAddressDeny = "any";
        IPAddressAllow = [
          "127.0.0.0/8"
          "::1"
        ];
      };
    };

    tmpfiles.rules = [
      "d ${dataDir} 2775 hledger hledger - -"
      "d ${journalsDir} 2775 hledger hledger - -"
      "d ${journalsDir}/years 2775 hledger hledger - -"
      "d ${pricesDir} 2775 hledger hledger - -"
      "d ${paisaDir} 2775 nixypanda hledger - -"
      "d ${hedgerDir} 2775 nixypanda hledger - -"
    ];
  };
}
